#!/usr/bin/env ruby
#
# Copyright (c) 2026-2027 uim Project https://github.com/uim/uim
#
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions
# are met:
#
# 1. Redistributions of source code must retain the above copyright
#    notice, this list of conditions and the following disclaimer.
# 2. Redistributions in binary form must reproduce the above copyright
#    notice, this list of conditions and the following disclaimer in the
#    documentation and/or other materials provided with the distribution.
# 3. Neither the name of authors nor the names of its contributors
#    may be used to endorse or promote products derived from this software
#    without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS
# IS'' AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
# THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
# PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR
# CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
# EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
# PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS;
# OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
# WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
# OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF
# ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

# A compositor that implements just enough of wl_compositor, wl_shm,
# wl_seat, zwp_input_method_v1 and zwp_input_panel_v1 to stand in for
# KWin and Weston, or of zwp_input_method_v2 and zwp_virtual_keyboard_v1
# to stand in for Sway. It hands uim-wayland one end of a socketpair in
# WAYLAND_SOCKET, activates a text field, grabs the keyboard and sends a
# key sequence.
#
# No display and no compositor are needed, so this runs unattended.
#
# The wire format is read out of the protocol descriptions that
# wayland-scanner uses, so nothing here has to be kept in step with
# them by hand.
#
# Set UIM_WAYLAND to the input method and run test/run.rb, and put
# UIM_WAYLAND_DEBUG or WAYLAND_DEBUG in the input method's environment
# to see what it makes of all this.

require "fileutils"
require "rexml/document"
require "socket"
require "tempfile"
require "tmpdir"
require "test/unit"

# The protocol descriptions, as wayland-scanner reads them.
module Wayland
  Argument = Struct.new(:name, :type, :interface)
  Message = Struct.new(:name, :opcode, :arguments, :destructor)
  Interface = Struct.new(:name, :requests, :events) do
    def request(opcode)
      requests[opcode]
    end

    def event(name)
      events.find {|event| event.name == name} or
        raise ArgumentError, "#{self.name} has no event #{name}"
    end
  end

  class Protocol
    def initialize(*paths)
      @interfaces = {}
      paths.each {|path| load(path)}
    end

    def [](name)
      @interfaces[name]
    end

    private
    def load(path)
      document = REXML::Document.new(File.read(path))
      document.elements.each("protocol/interface") do |element|
        name = element.attributes["name"]
        interface = Interface.new(name, [], [])
        @interfaces[name] = interface
        read_messages(element, "request", interface.requests)
        read_messages(element, "event", interface.events)
      end
    end

    def read_messages(element, kind, messages)
      element.elements.each(kind) do |element|
        arguments = []
        element.elements.each("arg") do |argument|
          arguments << Argument.new(argument.attributes["name"],
                                    argument.attributes["type"],
                                    argument.attributes["interface"])
        end
        messages << Message.new(element.attributes["name"],
                                messages.size,
                                arguments,
                                element.attributes["type"] == "destructor")
      end
    end
  end

  # One message is an object ID, a size and an opcode, then the
  # arguments. File descriptors travel beside the message, not in it.
  class Connection
    DISPLAY_ID = 1
    FIRST_SERVER_ID = 0xff000000

    attr_reader :protocol

    def initialize(socket, protocol)
      @socket = socket
      @protocol = protocol
      @objects = {DISPLAY_ID => "wl_display"}
      @versions = {}
      @buffer = +""
      @descriptors = []
      @next_server_id = FIRST_SERVER_ID
      @serial = 0
      @closed = false
    end

    def closed?
      @closed
    end

    def close
      return if @closed
      @closed = true
      @socket.close
    end

    def next_serial
      @serial += 1
    end

    def interface_of(id)
      @objects[id]
    end

    # The version an object was bound at, for globals.
    def version_of(id)
      @versions[id]
    end

    def register(id, interface)
      @objects[id] = interface
    end

    def create_object(interface)
      id = @next_server_id
      @next_server_id += 1
      register(id, interface)
      id
    end

    # Reads whatever has arrived and yields one decoded request at a
    # time as [id, interface, message, arguments].
    def each_request(timeout)
      return if @closed
      return unless IO.select([@socket], nil, nil, timeout)

      begin
        data, _, _, *controls = @socket.recvmsg(4096, 0, nil, scm_rights: true)
      rescue EOFError, Errno::ECONNRESET
        @closed = true
        return
      end
      if data.nil? or data.empty?
        @closed = true
        return
      end
      controls.each do |control|
        next unless control.cmsg_is?(:SOCKET, :RIGHTS)
        @descriptors.concat(control.unix_rights)
      end
      @buffer << data

      while (request = take_request)
        yield(*request)
      end
    end

    def send_event(id, event_name, *values, descriptor: nil)
      interface = @protocol[@objects.fetch(id)]
      event = interface.event(event_name)
      body = +""
      event.arguments.zip(values) do |argument, value|
        next if argument.type == "fd"
        body << encode(argument, value)
      end
      header = [id, ((body.bytesize + 8) << 16) | event.opcode].pack("VV")
      write(header + body, descriptor)
    end

    def delete_id(id)
      @objects.delete(id)
      send_event(DISPLAY_ID, "delete_id", id)
    end

    private
    def write(data, descriptor)
      if descriptor
        controls = [Socket::AncillaryData.unix_rights(descriptor)]
        @socket.sendmsg(data, 0, nil, *controls)
      else
        @socket.write(data)
      end
    end

    def take_request
      return nil if @buffer.bytesize < 8

      id, word = @buffer.unpack("VV")
      size = word >> 16
      return nil if @buffer.bytesize < size

      opcode = word & 0xffff
      body = @buffer.byteslice(8, size - 8)
      @buffer = @buffer.byteslice(size..) || +""

      interface_name = @objects[id]
      return [id, nil, nil, []] if interface_name.nil?

      interface = @protocol[interface_name]
      message = interface.request(opcode)
      [id, interface_name, message, decode(message, body)]
    end

    def decode(message, body)
      offset = 0
      message.arguments.collect do |argument|
        case argument.type
        when "int"
          value = body.unpack1("l<", offset: offset)
          offset += 4
        when "uint", "object"
          value = body.unpack1("V", offset: offset)
          offset += 4
        when "fixed"
          value = body.unpack1("l<", offset: offset) / 256.0
          offset += 4
        when "new_id"
          if argument.interface
            value = body.unpack1("V", offset: offset)
            offset += 4
            register(value, argument.interface)
          else
            # Only wl_registry.bind: the interface is named in the
            # message itself.
            length = body.unpack1("V", offset: offset)
            offset += 4
            name = body.byteslice(offset, length - 1)
            offset += padded(length)
            version = body.unpack1("V", offset: offset)
            offset += 4
            value = body.unpack1("V", offset: offset)
            offset += 4
            register(value, name)
            @versions[value] = version
          end
        when "string"
          length = body.unpack1("V", offset: offset)
          offset += 4
          if length.zero?
            value = nil
          else
            value = body.byteslice(offset, length - 1)
            value.force_encoding(Encoding::UTF_8)
          end
          offset += padded(length)
        when "array"
          length = body.unpack1("V", offset: offset)
          offset += 4
          value = body.byteslice(offset, length)
          offset += padded(length)
        when "fd"
          value = @descriptors.shift
        else
          raise "unknown argument type: #{argument.type}"
        end
        value
      end
    end

    def encode(argument, value)
      case argument.type
      when "int"
        [value].pack("l<")
      when "uint", "object", "new_id"
        [value].pack("V")
      when "fixed"
        [(value * 256).round].pack("l<")
      when "string"
        bytes = "#{value}\0".b
        [bytes.bytesize].pack("V") + bytes.ljust(padded(bytes.bytesize), "\0")
      when "array"
        [value.bytesize].pack("V") + value.ljust(padded(value.bytesize), "\0")
      else
        raise "cannot send argument type: #{argument.type}"
      end
    end

    def padded(size)
      (size + 3) & ~3
    end
  end
end

# The names the compositor and the test press keys by, and the states
# a key can be in.
module Keyboard
  # Linux evdev key codes, and the xkb ones are these plus 8.
  KEY_Q = 16
  KEY_LEFT_CONTROL = 29
  KEY_A = 30
  KEY_J = 36
  KEY_K = 37
  KEY_L = 38
  KEY_LEFT_SHIFT = 42
  KEY_RIGHT_SHIFT = 54
  KEY_KP_PLUS = 78

  RELEASED = 0
  PRESSED = 1
end

module Pointer
  BTN_LEFT = 0x110

  AXIS_VERTICAL_SCROLL = 0

  # A wheel notch, as KWin reports it.
  NOTCH = 15
end

# What zwp_text_input_v1 tells the input method about a field. Only
# the values the test sends are listed.
module ContentType
  PURPOSE_NORMAL = 0
  PURPOSE_PASSWORD = 8
  # zwp_text_input_v3 only. It is terminal in zwp_text_input_v1.
  PURPOSE_DATETIME_V3 = 12

  HINT_NONE = 0
  HINT_HIDDEN_TEXT = 0x40
end

class Compositor
  include Keyboard
  include Pointer

  # XKB numbers the real modifiers, so this doesn't depend on the keymap.
  MOD_CONTROL = 1 << 2

  # A keymap with only the keys the test presses. It is self contained,
  # so the machine running the test needs no keyboard descriptions of
  # its own.
  KEYMAP = <<~KEYMAP
    xkb_keymap {
      xkb_keycodes "uim-test" {
        minimum = 8;
        maximum = 255;
        <AD01> = #{KEY_Q + 8};
        <LCTL> = #{KEY_LEFT_CONTROL + 8};
        <AC01> = #{KEY_A + 8};
        <AC07> = #{KEY_J + 8};
        <AC08> = #{KEY_K + 8};
        <AC09> = #{KEY_L + 8};
        <LFSH> = #{KEY_LEFT_SHIFT + 8};
        <RTSH> = #{KEY_RIGHT_SHIFT + 8};
        <KPAD> = #{KEY_KP_PLUS + 8};
      };
      xkb_types "uim-test" {
        type "ONE_LEVEL" {
          modifiers = none;
          level_name[1] = "Any";
        };
        type "ALPHABETIC" {
          modifiers = Shift+Lock;
          map[Shift] = 2;
          map[Lock] = 2;
          level_name[1] = "Base";
          level_name[2] = "Caps";
        };
      };
      xkb_compatibility "uim-test" {
        interpret Control_L { action = SetMods(modifiers = Control); };
      };
      xkb_symbols "uim-test" {
        key <AD01> { type = "ALPHABETIC", [ a, A ] };
        key <LCTL> { type = "ONE_LEVEL", [ Control_L ] };
        key <AC01> { type = "ALPHABETIC", [ a, A ] };
        key <AC07> { type = "ALPHABETIC", [ j, J ] };
        key <AC08> { type = "ALPHABETIC", [ k, K ] };
        key <AC09> { type = "ALPHABETIC", [ l, L ] };
        key <LFSH> { type = "ONE_LEVEL", [ Shift_L ] };
        key <RTSH> { type = "ONE_LEVEL", [ Shift_R ] };
        key <KPAD> { type = "ONE_LEVEL", [ KP_Add ] };
        modifier_map Control { Control_L };
      };
    };
  KEYMAP

  COMMON_GLOBALS = {
    "wl_compositor" => 6,
    "wl_shm" => 1,
    "wl_seat" => 5,
  }
  V1_GLOBALS = {
    "zwp_input_method_v1" => 1,
    "zwp_input_panel_v1" => 1,
  }
  V2_GLOBALS = {
    "zwp_input_method_manager_v2" => 1,
    "zwp_virtual_keyboard_manager_v1" => 1,
  }
  GLOBALS = {
    v1: COMMON_GLOBALS.merge(V1_GLOBALS),
    v2: COMMON_GLOBALS.merge(V2_GLOBALS),
    both: COMMON_GLOBALS.merge(V1_GLOBALS).merge(V2_GLOBALS),
  }
  FRACTIONAL_SCALE_GLOBALS = {
    "wp_fractional_scale_manager_v1" => 1,
    "wp_viewporter" => 1,
  }
  CURSOR_SHAPE_GLOBALS = {
    "wp_cursor_shape_manager_v1" => 1,
  }

  CURSOR_SHAPE_DEFAULT = 1

  SEAT_CAPABILITY_POINTER = 1

  # How long to wait for uim-wayland to answer. It is generous because
  # it is only reached when something is wrong.
  TIMEOUT = 15

  attr_reader :forwarded_keys, :commits, :preedits, :overlay_panels
  attr_reader :input_popups
  attr_reader :deleted
  # zwp_input_method_v2 only: the serials of the commit requests, and
  # the number of done events sent.
  attr_reader :commit_serials, :done_count
  attr_reader :virtual_keyboard_keymaps
  # In surface coordinates. nil while the candidate window is hidden.
  attr_reader :candidate_window_size
  attr_reader :candidate_window_scale
  # In buffer pixels.
  attr_reader :candidate_window_buffer_size
  # [serial, shape] of each wp_cursor_shape_device_v1.set_shape, and the
  # serial of the last pointer enter.
  attr_reader :cursor_shapes, :pointer_enter_serial
  # The [red, green, blue] of the last candidate window drawn, just
  # inside its border.
  attr_reader :candidate_window_background

  # protocol is :v1, :v2 or :both, the input method protocols offered.
  # fractional_scale also offers wp_fractional_scale_manager_v1 and
  # wp_viewporter, and cursor_shape wp_cursor_shape_manager_v1.
  # user_scm is what the test adds to the configuration of uim.
  def initialize(default_im_name, environment={}, protocol: :v1,
                 fractional_scale: false, cursor_shape: false,
                 user_scm: "")
    @default_im_name = default_im_name
    @user_scm = user_scm
    @environment = environment
    @protocol = protocol
    @fractional_scale = fractional_scale
    @cursor_shape = cursor_shape
    @connection = nil
    @process_id = nil
    @scm_file = nil
    @runtime_dir = nil
    @helper_server = nil
    @keymap = nil
    @input_method = nil
    @context = nil
    @keyboard = nil
    @virtual_keyboard = nil
    @pointer = nil
    @pointer_inside = false
    @candidate_surface = nil
    @buffer_sizes = {}
    @pools = {}
    @buffer_pixels = {}
    @candidate_window_size = nil
    @candidate_window_scale = 1
    @candidate_window_buffer_size = nil
    # By surface.
    @fractional_scales = {}
    @viewports = {}
    # By viewport.
    @viewport_destinations = {}
    @cursor_shapes = []
    @pointer_enter_serial = nil
    @candidate_window_background = nil
    @compositor_version = nil
    @time = 1000

    @forwarded_keys = []
    @commits = []
    @preedits = []
    @deleted = []
    @overlay_panels = 0
    @input_popups = 0
    @commit_serials = []
    @done_count = 0
    @virtual_keyboard_keymaps = 0
  end

  # Runs uim-wayland and waits until it has taken the keyboard, which
  # is the point from which it can be typed into.
  def start
    program = ENV["UIM_WAYLAND"]
    raise("UIM_WAYLAND is not set") if program.nil?

    paths = protocol_paths
    missing = paths.find {|path| path.nil? or not File.exist?(path)}
    raise("#{missing.inspect} is missing") if missing

    @scm_file = user_scm_file
    start_helper_server
    ours, theirs = UNIXSocket.socketpair(Socket::SOCK_STREAM)
    environment = {
      "WAYLAND_SOCKET" => "3",
      "WAYLAND_DISPLAY" => nil,
      "LIBUIM_USER_SCM_FILE" => @scm_file.path,
      # Where uim-wayland looks for uim-helper-server.
      "XDG_RUNTIME_DIR" => @runtime_dir,
      # The desktop's settings stay out of the test.
      "GSETTINGS_BACKEND" => "memory",
    }.merge(@environment)
    @process_id = Process.spawn(environment, program, 3 => theirs)
    theirs.close
    @connection = Wayland::Connection.new(ours,
                                          Wayland::Protocol.new(*paths))

    wait_for {@keyboard}
    raise("uim-wayland didn't take the keyboard") if @keyboard.nil?
    send_modifiers(0)
  end

  def stop
    if @connection and not @connection.closed?
      deactivate
      @connection.close
    end
    if @process_id
      begin
        Process.kill(:TERM, @process_id)
      rescue Errno::ESRCH
      end
      Process.waitpid(@process_id)
    end
    @keymap&.close!
    @scm_file&.close!
    @helper_server&.close
    FileUtils.rm_rf(@runtime_dir) if @runtime_dir
    @pools.each_value(&:close)
    @buffer_pixels.each_value {|file, _offset, _stride| file.close}
  end

  def activated?
    not @input_method.nil?
  end

  def keyboard_grabbed?
    not @keyboard.nil?
  end

  # The text field loses the focus.
  def deactivate
    return if @input_method.nil?
    if @protocol == :v2
      @connection.send_event(@input_method, "deactivate")
      send_done
    elsif @context
      @connection.send_event(@input_method, "deactivate", @context)
    end
  end

  # Reads whatever uim-wayland has to say until the block is happy or
  # the time is up.
  def wait_for
    deadline = Time.now + TIMEOUT
    loop do
      break if yield
      break if @connection.closed?
      break if Time.now > deadline
      @connection.each_request(0.05) do |id, interface, message, arguments|
        handle(id, interface, message, arguments) unless message.nil?
      end
    end
  end

  def press(key)
    send_key(key, PRESSED)
  end

  def release(key)
    send_key(key, RELEASED)
  end

  def type(key)
    press(key)
    release(key)
  end

  # The application says what the field takes. The values are the
  # content_hint and content_purpose enums of zwp_text_input_v1, which
  # are the same as zwp_text_input_v3 for the ones used here.
  def send_content_type(hint, purpose)
    if @protocol == :v2
      @connection.send_event(@input_method, "content_type", hint, purpose)
      send_done
    else
      @connection.send_event(@context, "content_type", hint, purpose)
    end
  end

  # The application reports what is around its cursor, in bytes.
  def send_surrounding_text(text, cursor, anchor=cursor)
    if @protocol == :v2
      @connection.send_event(@input_method, "surrounding_text",
                             text, cursor, anchor)
      send_done
    else
      @connection.send_event(@context, "surrounding_text",
                             text, cursor, anchor)
    end
  end

  # zwp_input_method_v2 only: the text input state changes without new
  # surrounding text, which forgets it.
  def send_done
    @connection.send_event(@input_method, "done")
    @done_count += 1
  end

  # zwp_input_method_v2 only: another text field gets the focus. The
  # keys go to the keyboard grab taken for it.
  def activate_again
    keyboard = @keyboard
    @connection.send_event(@input_method, "activate")
    send_done
    wait_for {@keyboard and @keyboard != keyboard}
    raise("uim-wayland didn't take the keyboard again") if @keyboard.nil?
    send_modifiers(0)
  end

  # uim-wayland built against wayland older than 1.22 binds a lower
  # version.
  def preferred_buffer_scale_supported?
    (@compositor_version || 0) >= 6
  end

  # Asks for the candidate window to be drawn at SCALE / 120 with
  # wp_fractional_scale_v1.
  def prefer_fractional_scale(scale)
    wait_for {@candidate_surface and @fractional_scales[@candidate_surface]}
    @connection.send_event(@fractional_scales[@candidate_surface],
                           "preferred_scale", scale)
  end

  # Asks for the candidate window to be drawn at SCALE.
  def prefer_scale(scale)
    wait_for {@candidate_surface}
    @connection.send_event(@candidate_surface, "preferred_buffer_scale", scale)
  end

  # Left-clicks at a point of the candidate window.
  def click(x, y)
    enter_candidate_window(x, y)
    @connection.send_event(@pointer, "motion", @time, x, y)
    [PRESSED, RELEASED].each do |state|
      @time += 1
      @connection.send_event(@pointer, "button", @connection.next_serial,
                             @time, BTN_LEFT, state)
    end
  end

  # Moves the pointer onto the candidate window.
  def hover(x, y)
    enter_candidate_window(x, y)
  end

  # Scrolls over the candidate window. Positive is down.
  def scroll(amount)
    enter_candidate_window(1, 1)
    @time += 1
    @connection.send_event(@pointer, "axis", @time, AXIS_VERTICAL_SCROLL,
                           amount)
  end

  # SKK leaves the keyboard alone until Ctrl-j puts it into hiragana.
  def switch_to_hiragana
    send_modifiers(MOD_CONTROL)
    press(KEY_LEFT_CONTROL)
    type(KEY_J)
    release(KEY_LEFT_CONTROL)
    send_modifiers(0)
  end

  private
  # The pointer stays in the window from then on, as a real one would.
  def enter_candidate_window(x, y)
    raise("uim-wayland has no pointer") if @pointer.nil?
    return if @pointer_inside
    @pointer_enter_serial = @connection.next_serial
    @connection.send_event(@pointer, "enter", @pointer_enter_serial,
                           @candidate_surface, x, y)
    @pointer_inside = true
  end

  def protocol_paths
    core = ENV["WAYLAND_XML"] ||
           File.join(`pkg-config --variable=pkgdatadir wayland-scanner`.strip,
                     "wayland.xml")
    paths = [
      core,
      ENV["INPUT_METHOD_V1_XML"],
      ENV["INPUT_METHOD_V2_XML"],
      ENV["VIRTUAL_KEYBOARD_XML"],
    ]
    if @fractional_scale
      paths += [ENV["FRACTIONAL_SCALE_XML"], ENV["VIEWPORTER_XML"]]
    end
    paths << ENV["CURSOR_SHAPE_XML"] if @cursor_shape
    paths
  end

  # Scheme wants only the quote and the backslash escaped, and it wants
  # the bytes of a path as they are. Ruby's inspect and dump both turn
  # anything outside ASCII into \u escapes when the locale isn't UTF-8.
  def scheme_string(value)
    "\"#{value.gsub(/["\\]/) {|character| "\\#{character}"}}\""
  end

  # Listens in place of uim-helper-server. Otherwise uim-wayland would try
  # to start it and wait for seconds in each test.
  def start_helper_server
    @runtime_dir = Dir.mktmpdir("uim-wayland-test")
    helper_dir = File.join(@runtime_dir, "uim", "socket")
    # libuim wants these directories to be the user's only.
    FileUtils.mkdir_p(helper_dir, mode: 0700)
    @helper_server = UNIXServer.new(File.join(helper_dir, "uim-helper"))
  end

  # uim reads its configuration from this file: the input method the
  # test asks for, plus the one the test ships.
  def user_scm_file
    file = Tempfile.new("uim-wayland-test")
    ["surrounding-text.scm", "candidates.scm"].each do |im|
      file.puts("(load #{scheme_string(File.join(__dir__, im))})")
    end
    file.puts("(define default-im-name '#{@default_im_name})")
    file.puts(@user_scm)
    file.flush
    file
  end

  def handle(id, interface, message, arguments)
    case "#{interface}.#{message.name}"
    when "wl_display.sync"
      callback = arguments[0]
      @connection.send_event(callback, "done", @connection.next_serial)
      @connection.delete_id(callback)
    when "wl_display.get_registry"
      registry = arguments[0]
      globals = GLOBALS[@protocol]
      globals = globals.merge(FRACTIONAL_SCALE_GLOBALS) if @fractional_scale
      globals = globals.merge(CURSOR_SHAPE_GLOBALS) if @cursor_shape
      globals.each_with_index do |(global, version), index|
        @connection.send_event(registry, "global", index + 1, global, version)
      end
    when "wl_registry.bind"
      bound_id = arguments.last
      case @connection.interface_of(bound_id)
      when "zwp_input_method_v1"
        @input_method = bound_id
        activate
      when "wl_seat"
        @connection.send_event(bound_id, "capabilities",
                               SEAT_CAPABILITY_POINTER)
      when "wl_compositor"
        @compositor_version = @connection.version_of(bound_id)
      end
    when "wl_seat.get_pointer"
      @pointer = arguments[0]
    when "wl_shm_pool.create_buffer"
      buffer, offset, width, height, stride = arguments
      @buffer_sizes[buffer] = [width, height]
      # The pool may be destroyed before the buffer.
      @buffer_pixels[buffer] = [@pools[id].dup, offset, stride]
    when "wl_buffer.destroy"
      @buffer_pixels.delete(id)&.first&.close
    when "wl_shm.create_pool"
      @pools[arguments[0]] = arguments[1]
    when "wl_shm_pool.destroy"
      @pools.delete(id)&.close
    when "wl_surface.attach"
      buffer = arguments[0]
      if id == @candidate_surface
        if buffer.zero?
          @candidate_window_size = nil
          @candidate_window_buffer_size = nil
        else
          @candidate_window_buffer_size = @buffer_sizes[buffer]
          destination = @viewport_destinations[@viewports[id]]
          @candidate_window_size =
            destination || @buffer_sizes[buffer].collect do |size|
              size / @candidate_window_scale.to_f
            end
          @candidate_window_background = read_background(buffer)
        end
      end
      # A compositor releases the buffer once it has read it, and the
      # candidate window waits for that before it draws again.
      @connection.send_event(buffer, "release") unless buffer.zero?
    when "wp_fractional_scale_manager_v1.get_fractional_scale"
      @fractional_scales[arguments[1]] = arguments[0]
    when "wp_viewporter.get_viewport"
      @viewports[arguments[1]] = arguments[0]
    when "wp_viewport.set_destination"
      @viewport_destinations[id] = arguments
    when "wp_cursor_shape_device_v1.set_shape"
      @cursor_shapes << arguments
    when "wl_surface.set_buffer_scale"
      @candidate_window_scale = arguments[0] if id == @candidate_surface
    when "zwp_input_panel_v1.get_input_panel_surface"
      @candidate_surface = arguments[1]
    when "zwp_input_panel_surface_v1.set_overlay_panel"
      @overlay_panels += 1
    when "zwp_input_method_v2.get_input_popup_surface"
      @candidate_surface = arguments[1]
      @input_popups += 1
    when "zwp_input_method_context_v1.grab_keyboard"
      @keyboard = arguments[0]
      send_keymap
    when "zwp_input_method_context_v1.commit_string"
      @commits << arguments[1]
    when "zwp_input_method_context_v1.preedit_string"
      @preedits << arguments[1]
    when "zwp_input_method_context_v1.key"
      @forwarded_keys << [arguments[2], arguments[3]]
    when "zwp_input_method_context_v1.delete_surrounding_text"
      @deleted << [arguments[0], arguments[1]]
    when "zwp_input_method_manager_v2.get_input_method"
      @input_method = arguments[1]
      @connection.send_event(@input_method, "activate")
      send_done
    when "zwp_input_method_v2.grab_keyboard"
      @keyboard = arguments[0]
      send_keymap
    when "zwp_input_method_keyboard_grab_v2.release"
      @keyboard = nil
    when "zwp_input_method_v2.commit_string"
      @commits << arguments[0]
    when "zwp_input_method_v2.delete_surrounding_text"
      # As zwp_input_method_context_v1 does: the start relative to the
      # cursor and the length.
      @deleted << [-arguments[0], arguments[0] + arguments[1]]
    when "zwp_input_method_v2.set_preedit_string"
      @preedits << arguments[0]
    when "zwp_input_method_v2.commit"
      @commit_serials << arguments[0]
    when "zwp_virtual_keyboard_manager_v1.create_virtual_keyboard"
      @virtual_keyboard = arguments[1]
    when "zwp_virtual_keyboard_v1.keymap"
      arguments[1]&.close
      @virtual_keyboard_keymaps += 1
    when "zwp_virtual_keyboard_v1.key"
      @forwarded_keys << [arguments[1], arguments[2]]
    end

    @connection.delete_id(id) if message.destructor
  end

  def activate
    @context = @connection.create_object("zwp_input_method_context_v1")
    @connection.send_event(@input_method, "activate", @context)
    @connection.send_event(@context, "commit_state", 1)
  end

  # A pixel 2 pixels inside the top left corner, past the 1 pixel
  # border. The buffer is ARGB32 in the native byte order.
  def read_background(buffer)
    file, offset, stride = @buffer_pixels[buffer]
    pixel = file.pread(4, offset + stride * 2 + 4 * 2).unpack1("L")
    [(pixel >> 16) & 0xff, (pixel >> 8) & 0xff, pixel & 0xff]
  end

  def send_keymap
    @keymap = Tempfile.new("uim-wayland-test-keymap")
    @keymap.write(KEYMAP)
    @keymap.flush
    @connection.send_event(@keyboard, "keymap", 1, nil, KEYMAP.bytesize,
                           descriptor: @keymap.to_io)
  end

  def send_key(key, state)
    @time += 1
    @connection.send_event(@keyboard, "key", @connection.next_serial, @time,
                           key, state)
  end

  def send_modifiers(depressed)
    @connection.send_event(@keyboard, "modifiers", @connection.next_serial,
                           depressed, 0, 0, 0)
  end
end

# A field that takes no composed text gets the keys as they are.
module ContentTypeTests
  include ContentType
  include Keyboard

  def test_password_purpose_is_left_alone
    @compositor.send_content_type(HINT_NONE, PURPOSE_PASSWORD)
    @compositor.switch_to_hiragana
    @compositor.type(KEY_K)
    @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_K, PRESSED])}
    assert_equal([], @compositor.preedits)
  end

  def test_hidden_text_hint_is_left_alone
    @compositor.send_content_type(HINT_HIDDEN_TEXT, PURPOSE_NORMAL)
    @compositor.switch_to_hiragana
    @compositor.type(KEY_K)
    @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_K, PRESSED])}
    assert_equal([], @compositor.preedits)
  end

  def test_normal_purpose_still_composes
    @compositor.send_content_type(HINT_NONE, PURPOSE_NORMAL)
    @compositor.switch_to_hiragana
    @compositor.type(KEY_K)
    @compositor.wait_for {@compositor.preedits == ["k"]}
    assert_equal(["k"], @compositor.preedits)
  end

  # The key went to the application, so its release does too.
  def test_key_held_while_field_turns_normal
    @compositor.send_content_type(HINT_HIDDEN_TEXT, PURPOSE_NORMAL)
    @compositor.press(KEY_K)
    @compositor.send_content_type(HINT_NONE, PURPOSE_NORMAL)
    @compositor.release(KEY_K)
    forwarded_keys = [[KEY_K, PRESSED], [KEY_K, RELEASED]]
    @compositor.wait_for {@compositor.forwarded_keys == forwarded_keys}
    assert_equal(forwarded_keys, @compositor.forwarded_keys)
  end

  # The key went to the input method, so the application never sees
  # its release.
  def test_key_held_while_field_turns_hidden
    @compositor.switch_to_hiragana
    @compositor.press(KEY_K)
    @compositor.wait_for {@compositor.preedits == ["k"]}
    @compositor.send_content_type(HINT_HIDDEN_TEXT, PURPOSE_NORMAL)
    @compositor.release(KEY_K)
    @compositor.type(KEY_L)
    @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_L, RELEASED])}
    assert_equal([],
                 @compositor.forwarded_keys.select {|key, _| key == KEY_K})
  end
end

# The input method commits what it can see, so the commit says what
# the bridge handed to uim.
module SurroundingTextTests
  include Keyboard

  def test_whole_text
    @compositor.send_surrounding_text("hello world", 5)
    @compositor.type(KEY_A)
    @compositor.wait_for {@compositor.commits == ["[hello| world]"]}
    assert_equal(["[hello| world]"], @compositor.commits)
  end

  def test_line_before_the_cursor
    @compositor.send_surrounding_text("one\ntwo", 7)
    @compositor.type(KEY_J)
    @compositor.wait_for {@compositor.commits == ["[two|]"]}
    assert_equal(["[two|]"], @compositor.commits)
  end

  def test_selection
    @compositor.send_surrounding_text("hello world", 5, 0)
    @compositor.type(KEY_K)
    @compositor.wait_for {@compositor.commits == ["[|hello]"]}
    assert_equal(["[|hello]"], @compositor.commits)
  end

  def test_nothing_reported
    @compositor.type(KEY_A)
    @compositor.wait_for {@compositor.commits == ["[]"]}
    assert_equal(["[]"], @compositor.commits)
  end

  def test_delete
    @compositor.send_surrounding_text("hello", 5)
    @compositor.type(KEY_L)
    @compositor.wait_for {@compositor.deleted == [[-1, 1]]}
    assert_equal([[-1, 1]], @compositor.deleted)
  end
end

class UimWaylandTest < Test::Unit::TestCase
  include ContentType
  include Keyboard
  include Pointer

  # Hiragana ka. It is an escape because power_assert re-reads this
  # file to build its message, and a machine without a UTF-8 locale
  # can't read a source that isn't ASCII.
  KA = "\u304B"
  # Fullwidth plus sign.
  FULLWIDTH_PLUS = "\uFF0B"

  def default_im_name
    "skk"
  end

  def setup
    @compositor = Compositor.new(default_im_name, uim_wayland_environment,
                                 protocol: protocol,
                                 fractional_scale: fractional_scale?,
                                 cursor_shape: cursor_shape?,
                                 user_scm: user_scm)
    begin
      @compositor.start
      yield
    ensure
      @compositor.stop
    end
  end

  def uim_wayland_environment
    {}
  end

  def user_scm
    ""
  end

  def protocol
    :v1
  end

  def fractional_scale?
    false
  end

  def cursor_shape?
    false
  end

  def omit_unless_scale_supported
    return if @compositor.preferred_buffer_scale_supported?
    omit("uim-wayland doesn't support preferred_buffer_scale")
  end

  def test_input_method_activated
    assert do
      @compositor.activated?
    end
  end

  def test_unconsumed_key_is_forwarded
    # The input method is off, so uim doesn't consume this and the
    # compositor has to get it back to pass on to the application.
    @compositor.type(KEY_A)
    forwarded_keys = [[KEY_A, PRESSED], [KEY_A, RELEASED]]
    @compositor.wait_for {@compositor.forwarded_keys == forwarded_keys}
    assert_equal(forwarded_keys, @compositor.forwarded_keys)
  end

  def test_preedit
    @compositor.switch_to_hiragana
    @compositor.type(KEY_K)
    @compositor.wait_for {@compositor.preedits == ["k"]}
    assert_equal(["k"], @compositor.preedits)
  end

  def test_commit
    @compositor.switch_to_hiragana
    @compositor.type(KEY_K)
    @compositor.type(KEY_A)
    @compositor.wait_for {@compositor.commits == [KA]}
    assert_equal([KA], @compositor.commits)
  end

  # Keypad + is "+" for the input methods that don't tell the keypad
  # keys.
  def test_keypad_add
    @compositor.switch_to_hiragana
    @compositor.type(KEY_KP_PLUS)
    @compositor.wait_for {@compositor.commits == [FULLWIDTH_PLUS]}
    assert_equal([FULLWIDTH_PLUS], @compositor.commits)
  end

  def test_candidate_window_is_an_overlay_panel
    @compositor.wait_for {@compositor.overlay_panels == 1}
    assert_equal(1, @compositor.overlay_panels)
  end

  # Sway and other wlroots-based compositors.
  sub_test_case("zwp_input_method_v2") do
    def protocol
      :v2
    end

    def test_input_method_activated
      assert do
        @compositor.activated?
      end
    end

    def test_candidate_window_is_an_input_popup
      @compositor.wait_for {@compositor.input_popups == 1}
      assert_equal(1, @compositor.input_popups)
    end

    # It goes through the virtual keyboard, which has to know the keymap
    # first.
    def test_unconsumed_key_is_forwarded
      @compositor.type(KEY_A)
      forwarded_keys = [[KEY_A, PRESSED], [KEY_A, RELEASED]]
      @compositor.wait_for {@compositor.forwarded_keys == forwarded_keys}
      assert_equal([1, forwarded_keys],
                   [@compositor.virtual_keyboard_keymaps,
                    @compositor.forwarded_keys])
    end

    def test_preedit
      @compositor.switch_to_hiragana
      @compositor.type(KEY_K)
      @compositor.wait_for {@compositor.preedits == ["k"]}
      assert_equal(["k"], @compositor.preedits)
    end

    # A commit applies the text, and refers to the done events so far.
    def test_commit
      @compositor.switch_to_hiragana
      @compositor.type(KEY_K)
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.commits == [KA]}
      assert_equal([[KA], [@compositor.done_count]],
                   [@compositor.commits, @compositor.commit_serials.uniq])
    end

    # The preedit "k" is cleared by a commit without a preedit string:
    # set_preedit_string, commit_string and the commit that clears.
    def test_preedit_cleared_without_preedit_string
      @compositor.switch_to_hiragana
      @compositor.type(KEY_K)
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.commit_serials.size == 3}
      assert_equal([["k"], [KA]],
                   [@compositor.preedits, @compositor.commits])
    end

    # Its release would come after the grab is gone, so the application
    # would repeat it.
    def test_held_key_released_on_deactivation
      @compositor.press(KEY_A)
      @compositor.wait_for {@compositor.forwarded_keys == [[KEY_A, PRESSED]]}
      @compositor.deactivate
      forwarded_keys = [[KEY_A, PRESSED], [KEY_A, RELEASED]]
      @compositor.wait_for {@compositor.forwarded_keys == forwarded_keys}
      assert_equal(forwarded_keys, @compositor.forwarded_keys)
    end

    # The compositor sends the grab every key of the seat.
    def test_keyboard_released_on_deactivation
      @compositor.deactivate
      @compositor.wait_for {not @compositor.keyboard_grabbed?}
      assert do
        not @compositor.keyboard_grabbed?
      end
    end
  end

  # KWin and Weston start the input method themselves for
  # zwp_input_method_v1.
  sub_test_case("both protocols") do
    def protocol
      :both
    end

    def test_v1_is_used
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.forwarded_keys.size == 2}
      assert_equal(0, @compositor.virtual_keyboard_keymaps)
    end
  end

  sub_test_case("content type") do
    sub_test_case("zwp_input_method_v1") do
      include ContentTypeTests

      def test_preedit_is_dropped_when_field_turns_hidden
        @compositor.switch_to_hiragana
        @compositor.type(KEY_K)
        @compositor.wait_for {@compositor.preedits == ["k"]}
        @compositor.send_content_type(HINT_HIDDEN_TEXT, PURPOSE_NORMAL)
        @compositor.type(KEY_L)
        @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_L, PRESSED])}
        assert_equal(["k", ""], @compositor.preedits)
      end
    end

    sub_test_case("zwp_input_method_v2") do
      include ContentTypeTests

      def protocol
        :v2
      end

      # A commit without a preedit string clears the preedit.
      def test_preedit_is_dropped_when_field_turns_hidden
        @compositor.switch_to_hiragana
        @compositor.type(KEY_K)
        @compositor.wait_for {@compositor.preedits == ["k"]}
        n_commits = @compositor.commit_serials.size
        @compositor.send_content_type(HINT_HIDDEN_TEXT, PURPOSE_NORMAL)
        @compositor.type(KEY_L)
        @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_L, PRESSED])}
        assert_equal([["k"], n_commits + 1],
                     [@compositor.preedits, @compositor.commit_serials.size])
      end

      # zwp_text_input_v3 numbers the purposes differently.
      def test_datetime_purpose_is_left_alone
        @compositor.send_content_type(HINT_NONE, PURPOSE_DATETIME_V3)
        @compositor.switch_to_hiragana
        @compositor.type(KEY_K)
        @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_K, PRESSED])}
        assert_equal([], @compositor.preedits)
      end

      # The content type stays until it is changed.
      def test_kept_by_done_without_content_type
        @compositor.send_content_type(HINT_NONE, PURPOSE_PASSWORD)
        @compositor.send_done
        @compositor.switch_to_hiragana
        @compositor.type(KEY_K)
        @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_K, PRESSED])}
        assert_equal([], @compositor.preedits)
      end

      # The next text field starts with the normal purpose.
      def test_reset_by_activate
        @compositor.send_content_type(HINT_NONE, PURPOSE_PASSWORD)
        @compositor.activate_again
        @compositor.switch_to_hiragana
        @compositor.type(KEY_K)
        @compositor.wait_for {@compositor.preedits == ["k"]}
        assert_equal(["k"], @compositor.preedits)
      end
    end
  end

  sub_test_case("surrounding text") do
    def default_im_name
      "surrounding-text"
    end

    sub_test_case("zwp_input_method_v1") do
      include SurroundingTextTests

      # A deletion takes effect with the commit that follows it, so the
      # bridge sends an empty one of its own before uim commits.
      def test_delete_is_applied_by_a_commit
        @compositor.send_surrounding_text("hello", 5)
        @compositor.type(KEY_L)
        @compositor.wait_for {@compositor.commits == ["", "[deleted]"]}
        assert_equal(["", "[deleted]"], @compositor.commits)
      end
    end

    sub_test_case("zwp_input_method_v2") do
      include SurroundingTextTests

      def protocol
        :v2
      end

      # The surrounding text is applied only by the done that follows it.
      def test_forgotten_by_done_without_surrounding_text
        @compositor.send_surrounding_text("hello world", 5)
        @compositor.send_done
        @compositor.type(KEY_A)
        @compositor.wait_for {@compositor.commits == ["[]"]}
        assert_equal(["[]"], @compositor.commits)
      end
    end
  end

  # The input method commits the selected index.
  sub_test_case("candidate window pointer") do
    def default_im_name
      "candidates"
    end

    # candwin.c's layout: height = PADDING * 2 + row height * (PAGE_SIZE + 1).
    PADDING = 6
    ROW_GAP = 2
    PAGE_SIZE = 5

    def show_candidates
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.candidate_window_size}
      _width, height = @compositor.candidate_window_size
      @row_height = (height - PADDING * 2) / (PAGE_SIZE + 1.0)
    end

    def row_y(row)
      PADDING - ROW_GAP / 2 + @row_height * (row + 0.5)
    end

    def test_click_selects_candidate
      show_candidates
      @compositor.click(10, row_y(2))
      @compositor.wait_for {@compositor.commits == ["[2]"]}
      assert_equal(["[2]"], @compositor.commits)
    end

    # Pointer coordinates are in surface coordinates, not buffer ones.
    def test_click_at_scale_2
      omit_unless_scale_supported
      @compositor.prefer_scale(2)
      show_candidates
      @compositor.click(10, row_y(2))
      @compositor.wait_for {@compositor.commits == ["[2]"]}
      assert_equal(["[2]"], @compositor.commits)
    end

    def test_click_on_footer_selects_nothing
      show_candidates
      _width, height = @compositor.candidate_window_size
      @compositor.click(10, height - 2)
      # Waits for the click to be handled.
      @compositor.type(KEY_L)
      @compositor.wait_for {@compositor.forwarded_keys.include?([KEY_L, RELEASED])}
      assert_equal([], @compositor.commits)
    end

    # With nothing selected, the first candidate of the new page is.
    def test_scroll_turns_page
      show_candidates
      @compositor.scroll(NOTCH)
      @compositor.wait_for {@compositor.commits == ["[5]"]}
      assert_equal(["[5]"], @compositor.commits)
    end

    def test_each_notch_turns_one_page
      show_candidates
      @compositor.scroll(NOTCH)
      @compositor.wait_for {@compositor.commits == ["[5]"]}
      @compositor.scroll(NOTCH)
      @compositor.wait_for {@compositor.commits == ["[5]", "[10]"]}
      assert_equal(["[5]", "[10]"], @compositor.commits)
    end

    def test_click_after_scroll
      show_candidates
      @compositor.scroll(NOTCH)
      @compositor.wait_for {@compositor.commits == ["[5]"]}
      @compositor.click(10, row_y(1))
      @compositor.wait_for {@compositor.commits == ["[5]", "[6]"]}
      assert_equal(["[5]", "[6]"], @compositor.commits)
    end

    def test_scroll_up_wraps_to_last_page
      show_candidates
      @compositor.scroll(-NOTCH)
      @compositor.wait_for {@compositor.commits == ["[10]"]}
      assert_equal(["[10]"], @compositor.commits)
    end

    sub_test_case("zwp_input_method_v2") do
      def protocol
        :v2
      end

      def test_click_selects_candidate
        show_candidates
        @compositor.click(10, row_y(2))
        @compositor.wait_for {@compositor.commits == ["[2]"]}
        assert_equal(["[2]"], @compositor.commits)
      end
    end
  end

  sub_test_case("candidate window scale") do
    def default_im_name
      "candidates"
    end

    def show_candidates
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.candidate_window_size}
    end

    def test_scale
      omit_unless_scale_supported
      @compositor.prefer_scale(2)
      show_candidates
      assert_equal(2, @compositor.candidate_window_scale)
    end

    def test_redrawn_when_scale_changes
      omit_unless_scale_supported
      show_candidates
      @compositor.prefer_scale(2)
      @compositor.wait_for {@compositor.candidate_window_scale == 2}
      assert_equal(2, @compositor.candidate_window_scale)
    end
  end

  # The buffer is drawn at the fractional scale and the viewport
  # shrinks it back to the surface size.
  sub_test_case("candidate window fractional scale") do
    def setup
      if ENV.fetch("FRACTIONAL_SCALE_XML", "").empty?
        omit("uim-wayland is built without fractional-scale-v1")
      end
      super
    end

    def default_im_name
      "candidates"
    end

    def fractional_scale?
      true
    end

    def show_candidates
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.candidate_window_size}
    end

    def test_scale
      @compositor.prefer_fractional_scale(180)
      show_candidates
      width, height = @compositor.candidate_window_size
      assert_equal([(width * 1.5).round, (height * 1.5).round],
                   @compositor.candidate_window_buffer_size)
    end

    # The text is measured at the new scale, so the surface size may
    # change a little too.
    def test_redrawn_when_scale_changes
      show_candidates
      @compositor.prefer_fractional_scale(180)
      @compositor.wait_for do
        @compositor.candidate_window_buffer_size !=
          @compositor.candidate_window_size
      end
      width, height = @compositor.candidate_window_size
      assert_equal([(width * 1.5).round, (height * 1.5).round],
                   @compositor.candidate_window_buffer_size)
    end

    # The fractional scale takes over the integer one.
    def test_preferred_buffer_scale_is_ignored
      omit_unless_scale_supported
      @compositor.prefer_scale(2)
      show_candidates
      assert_equal([1, @compositor.candidate_window_size],
                   [@compositor.candidate_window_scale,
                    @compositor.candidate_window_buffer_size])
    end
  end

  sub_test_case("candidate window cursor") do
    def setup
      if ENV.fetch("CURSOR_SHAPE_XML", "").empty?
        omit("uim-wayland is built without cursor-shape-v1")
      end
      super
    end

    def default_im_name
      "candidates"
    end

    def cursor_shape?
      true
    end

    def test_default_shape
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.candidate_window_size}
      @compositor.hover(1, 1)
      @compositor.wait_for {not @compositor.cursor_shapes.empty?}
      assert_equal([[@compositor.pointer_enter_serial,
                     Compositor::CURSOR_SHAPE_DEFAULT]],
                   @compositor.cursor_shapes)
    end
  end

  # The font comes from the desktop's interface settings, here the
  # default of a schema of our own.
  sub_test_case("candidate window font") do
    def default_im_name
      "candidates"
    end

    def setup
      @schema_dir = Dir.mktmpdir("uim-wayland-test-schemas")
      File.write(File.join(@schema_dir, "test.gschema.xml"), <<~SCHEMA)
        <schemalist>
          <schema id="org.gnome.desktop.interface"
                  path="/org/gnome/desktop/interface/">
            <key name="font-name" type="s">
              <default>'sans 40'</default>
            </key>
          </schema>
        </schemalist>
      SCHEMA
      unless system("glib-compile-schemas", @schema_dir)
        omit("glib-compile-schemas is needed")
      end
      super
    ensure
      FileUtils.rm_rf(@schema_dir)
    end

    def uim_wayland_environment
      {"GSETTINGS_SCHEMA_DIR" => @schema_dir}
    end

    # sans 11 makes a window of about 130 pixels high.
    def test_desktop_font
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.candidate_window_size}
      _width, height = @compositor.candidate_window_size
      assert_operator(height, :>, 300)
    end
  end

  # The colors follow the desktop's color scheme, here the default of
  # a schema of our own.
  sub_test_case("candidate window color scheme") do
    def default_im_name
      "candidates"
    end

    def setup
      @schema_dir = Dir.mktmpdir("uim-wayland-test-schemas")
      File.write(File.join(@schema_dir, "test.gschema.xml"), <<~SCHEMA)
        <schemalist>
          <enum id="org.gnome.desktop.interface.ColorScheme">
            <value nick="default" value="0"/>
            <value nick="prefer-dark" value="1"/>
            <value nick="prefer-light" value="2"/>
          </enum>
          <schema id="org.gnome.desktop.interface"
                  path="/org/gnome/desktop/interface/">
            <key name="font-name" type="s">
              <default>'sans 11'</default>
            </key>
            #{color_scheme_key}
          </schema>
        </schemalist>
      SCHEMA
      unless system("glib-compile-schemas", @schema_dir)
        omit("glib-compile-schemas is needed")
      end
      super
    ensure
      FileUtils.rm_rf(@schema_dir)
    end

    def uim_wayland_environment
      {"GSETTINGS_SCHEMA_DIR" => @schema_dir}
    end

    def color_scheme_key
      <<~KEY
        <key name="color-scheme"
             enum="org.gnome.desktop.interface.ColorScheme">
          <default>'#{color_scheme}'</default>
        </key>
      KEY
    end

    def candidate_window_background
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.candidate_window_background}
      @compositor.candidate_window_background
    end

    sub_test_case("color-scheme: default") do
      def color_scheme
        "default"
      end

      def test_background
        assert_equal([255, 255, 255], candidate_window_background)
      end
    end

    sub_test_case("color-scheme: prefer-dark") do
      def color_scheme
        "prefer-dark"
      end

      def test_background
        assert_equal([51, 51, 51], candidate_window_background)
      end
    end

    sub_test_case("color-scheme: prefer-light") do
      def color_scheme
        "prefer-light"
      end

      def test_background
        assert_equal([255, 255, 255], candidate_window_background)
      end
    end

    # GNOME older than 42.
    sub_test_case("no color-scheme") do
      def color_scheme_key
        ""
      end

      def test_background
        assert_equal([255, 255, 255], candidate_window_background)
      end
    end
  end

  # The input method commits with "a" and only Right Shift turns it
  # off, so the commit says which Shift the bridge handed to uim.
  # KEY_Q types "a" as AZERTY does, and the input method gets the key
  # at its position in "us": "q".
  sub_test_case("keyboard layout") do
    def default_im_name
      "keyboard-layout"
    end

    def user_scm
      <<-SCM
(define (keyboard-layout-init-handler id im arg)
  (context-new id im))
(define (keyboard-layout-key-press-handler c key state)
  (if (integer? key)
      (im-commit c (charcode->string key))
      (im-commit-raw c)))
(define (keyboard-layout-key-release-handler c key state)
  (im-commit-raw c))
(set! enabled-im-list (cons 'keyboard-layout enabled-im-list))
(register-im 'keyboard-layout "*" "UTF-8" "keyboard layout" "" #f
             keyboard-layout-init-handler #f context-mode-handler
             keyboard-layout-key-press-handler
             keyboard-layout-key-release-handler
             #f #f #f context-prop-activate-handler #f #f #f #f #f)
(im-set-keyboard-layout! 'keyboard-layout "us")
      SCM
    end

    def test_layout
      @compositor.type(KEY_Q)
      @compositor.wait_for {@compositor.commits == ["q"]}
      assert_equal(["q"], @compositor.commits)
    end
  end

  sub_test_case("modifier key side") do
    def default_im_name
      "surrounding-text"
    end

    def user_scm
      <<-SCM
(define enable-im-toggle? #t)
(define toggle-im-alt-im 'direct)
(define-key toggle-im-key? "Shift_R_key")
      SCM
    end

    def test_left
      @compositor.type(KEY_LEFT_SHIFT)
      @compositor.type(KEY_A)
      @compositor.wait_for {@compositor.commits == ["[]"]}
      assert_equal(["[]"], @compositor.commits)
    end

    def test_right
      @compositor.type(KEY_RIGHT_SHIFT)
      @compositor.type(KEY_A)
      forwarded_key = [KEY_A, PRESSED]
      @compositor.wait_for {@compositor.forwarded_keys.include?(forwarded_key)}
      assert_equal([], @compositor.commits)
    end
  end
end
