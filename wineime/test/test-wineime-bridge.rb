# Copyright (c) 2026 uim Project https://github.com/uim/uim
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

# These tests run wineime-bridge.exe on Wine with the IME of the Wine
# prefix in WINEIME_TEST_WINEPREFIX. The IME has to convert "にほんご"
# to "日本語" by Space, as mzimeja and ATOK do. They're omitted when
# WINEIME_TEST_WINEPREFIX isn't set.

require "io/wait"
require "strscan"

class TestWineimeBridge < Test::Unit::TestCase
  # Wine may take long to start and to load the IME.
  TIMEOUT = 60

  # A pair whose cdr isn't a list such as (event-id . 1).
  Pair = Struct.new(:car, :cdr)

  ESCAPES = {
    "\"" => "\\\"",
    "\\" => "\\\\",
    "\n" => "\\n",
    "\r" => "\\r",
    "\t" => "\\t",
  }
  UNESCAPES = ESCAPES.invert

  class SExpressionParser
    def initialize(text)
      @scanner = StringScanner.new(text)
    end

    def parse
      object = parse_object
      @scanner.skip(/\s+/)
      unless @scanner.eos?
        raise "garbage after S-expression: #{@scanner.string}"
      end
      object
    end

    private
    def parse_object
      @scanner.skip(/\s+/)
      if @scanner.scan(/\(/)
        parse_list
      elsif @scanner.scan(/"((?:[^"\\]|\\.)*)"/)
        @scanner[1].gsub(/\\./, UNESCAPES)
      elsif @scanner.scan(/#t/)
        true
      elsif @scanner.scan(/#f/)
        false
      elsif @scanner.scan(/-?\d+(?=[\s()]|\z)/)
        Integer(@scanner.matched, 10)
      elsif @scanner.scan(/[^\s()"]+/)
        @scanner.matched.to_sym
      else
        raise "invalid S-expression: #{@scanner.string}"
      end
    end

    def parse_list
      elements = []
      loop do
        @scanner.skip(/\s+/)
        return elements if @scanner.scan(/\)/)
        raise "unterminated list: #{@scanner.string}" if @scanner.eos?
        if @scanner.scan(/\.(?=[\s(])/)
          tail = parse_object
          @scanner.skip(/\s+/)
          unless @scanner.scan(/\)/)
            raise "invalid dotted list: #{@scanner.string}"
          end
          # (output . ((consumed . #t))) is (output (consumed . #t)).
          return elements + tail if tail.is_a?(Array)
          raise "invalid pair: #{@scanner.string}" unless elements.size == 1
          return Pair.new(elements[0], tail)
        end
        elements << parse_object
      end
    end
  end

  class Bridge
    def initialize(wine, path, env)
      @wine = wine
      @path = path
      @env = env
      @event_id = 0
      @io = nil
      @exit_status = nil
    end

    def start(*arguments)
      # The bridge writes UTF-8 regardless of the locale.
      @io = IO.popen(@env,
                     [@wine, @path, *arguments],
                     "r+",
                     external_encoding: "UTF-8")
    end

    def request(command, *arguments)
      @event_id += 1
      response = send_line(format_request([@event_id, command, *arguments]))
      unless response[:"event-id"] == @event_id
        raise "event-id isn't #{@event_id}: #{response.inspect}"
      end
      response
    end

    def send_line(line)
      @io.puts(line)
      @io.flush
      unless @io.wait_readable(TIMEOUT)
        raise "no response in #{TIMEOUT} seconds: #{line}"
      end
      response = @io.gets
      raise "no response: #{line}" if response.nil?
      parse_response(response)
    end

    # Closes stdin of the bridge and returns its exit status.
    def close
      return @exit_status if @io.nil?
      @io.close_write
      @io.read
      @io.close
      @io = nil
      @exit_status = $?.exitstatus
    end

    private
    def format_request(object)
      case object
      when Array
        "(#{object.collect {|element| format_request(element)}.join(" ")})"
      when String
        "\"#{object.gsub(/[\"\\\n\r\t]/, ESCAPES)}\""
      when true
        "#t"
      when false
        "#f"
      else
        object.to_s
      end
    end

    # ((event-id . 1)
    #  (output . ((consumed . #t)
    #             (preedit . ((cursor . 4)
    #                         (segments . ((input . "にほんご")))))
    #             (candidates . ((kind . conversion) ... (items . ("日本語" ...))))
    #             (mode . ((open . #t) (input-mode . hiragana) ...)))))
    # ->
    # {
    #   "event-id": 1,
    #   output: {
    #     consumed: true,
    #     preedit: {cursor: 4, segments: [[:input, "にほんご"]]},
    #     candidates: {kind: :conversion, ..., items: ["日本語", ...]},
    #     mode: {open: true, "input-mode": :hiragana, ...},
    #   },
    # }
    def parse_response(line)
      response = alist_to_hash(SExpressionParser.new(line).parse)
      if response[:output]
        output = alist_to_hash(response[:output])
        if output[:preedit]
          preedit = alist_to_hash(output[:preedit])
          preedit[:segments] = preedit[:segments].collect do |segment|
            [segment.car, segment.cdr]
          end
          output[:preedit] = preedit
        end
        if output[:candidates]
          output[:candidates] = alist_to_hash(output[:candidates])
        end
        output[:mode] = alist_to_hash(output[:mode]) if output[:mode]
        response[:output] = output
      end
      response
    end

    # ((key . value) (key value ...) ...) -> {key => value, key => [value, ...]}
    def alist_to_hash(alist)
      alist.to_h do |entry|
        if entry.is_a?(Pair)
          [entry.car, entry.cdr]
        else
          [entry[0], entry[1..]]
        end
      end
    end
  end

  def setup
    wineprefix = ENV["WINEIME_TEST_WINEPREFIX"]
    if wineprefix.nil? or wineprefix.empty?
      omit("WINEIME_TEST_WINEPREFIX isn't set")
    end
    @wine = ENV["WINE"] || "wine"
    omit("#{@wine} isn't found") unless executable?(@wine)
    @env = {"WINEPREFIX" => wineprefix}
    @env["WINEDEBUG"] = "-all" unless ENV.key?("WINEDEBUG")
    if start_bridge_automatically?
      start_bridge(*bridge_arguments)
    else
      @bridge = nil
    end
    begin
      yield
    ensure
      @bridge&.close
    end
  end

  def executable?(command)
    return File.executable?(command) if command.include?("/")
    ENV["PATH"].split(File::PATH_SEPARATOR).any? do |dir|
      File.executable?(File.join(dir, command))
    end
  end

  # Override this with false to start the bridge by start_bridge in each
  # test.
  def start_bridge_automatically?
    true
  end

  # The command line arguments of the bridge started by setup.
  def bridge_arguments
    []
  end

  def start_bridge(*arguments)
    @bridge = Bridge.new(@wine, ENV["WINEIME_BRIDGE"], @env)
    @bridge.start(*arguments)
  end

  def test_not_ready
    response = @bridge.request(:CreateContext)
    assert_equal(:"not-ready", response[:error])
  end

  def test_eof
    assert_equal(0, @bridge.close)
  end

  sub_test_case("--hkl") do
    def start_bridge_automatically?
      false
    end

    def test_hkl
      # The keyboard layout of the IME depends on the Wine prefix.
      start_bridge
      hkl = @bridge.request(:Hello)[:hkl]
      @bridge.close
      start_bridge("--hkl=#{hkl}")
      response = @bridge.request(:Hello)
      assert_equal([hkl, nil], [response[:hkl], response[:error]])
    end

    def test_no_ime
      # US English has no IME.
      start_bridge("--hkl=00000409")
      assert_equal(:"no-ime", @bridge.request(:Hello)[:error])
    end

    def test_invalid
      start_bridge("--hkl=xyz")
      assert_equal(:"no-ime", @bridge.request(:Hello)[:error])
    end
  end

  sub_test_case("--timeout") do
    def bridge_arguments
      ["--debug", "--timeout=500"]
    end

    def setup
      super do
        @bridge.request(:Hello)
        yield
      end
    end

    def test_in_time
      assert_equal({"event-id": 2}, @bridge.request(:DebugSleep, 100))
    end

    def test_timeout
      response = @bridge.request(:DebugSleep, 3000)
      assert_equal([:timeout, 3], [response[:error], @bridge.close])
    end
  end

  sub_test_case("Hello") do
    def setup
      super do
        @hello = @bridge.request(:Hello)
        if @hello[:error]
          raise "Hello failed: #{@hello[:error]}: #{@hello[:message]}"
        end
        yield
      end
    end

    def test_debug_sleep_without_debug
      assert_equal(:"unknown-command", @bridge.request(:DebugSleep, 10)[:error])
    end

    def test_bridge
      assert_equal(true, @hello[:"uim-wineime-bridge"])
    end

    def test_protocol
      assert_equal(1, @hello[:protocol])
    end

    def test_ime_file
      assert_match(/\.ime\z/i, @hello[:"ime-file"])
    end

    def test_quit
      @bridge.request(:Quit)
      assert_equal(0, @bridge.close)
    end

    def test_unknown_command
      response = @bridge.request(:NoSuchCommand)
      assert_equal(:"unknown-command", response[:error])
    end

    def test_bad_request
      response = @bridge.send_line("(1 PressKey")
      assert_equal(:"bad-request", response[:error])
    end

    def test_no_context
      response = @bridge.request(:PressKey, 9999, "a".ord, [])
      assert_equal(:"no-context", response[:error])
    end

    sub_test_case("CreateContext") do
      def setup
        super do
          @context = create_context
          # The IME keeps its mode between processes, so that a test
          # starts from hiragana in roman input.
          request(:SetOpen, true)
          request(:SetConversionMode, :hiragana)
          request(:SetInputRule, :roman)
          yield
        end
      end

      def create_context
        @bridge.request(:CreateContext)[:"context-id"]
      end

      def press(key, context=@context)
        @bridge.request(:PressKey, context, key, [])[:output]
      end

      def type(text, context=@context)
        output = nil
        text.each_char do |character|
          output = press(character.ord, context)
        end
        output
      end

      def test_type
        assert_equal({
                       consumed: true,
                       preedit: {
                         cursor: 4,
                         segments: [[:input, "にほんご"]],
                       },
                       mode: mode,
                     },
                     type("nihongo"))
      end

      def request(command, *arguments)
        @bridge.request(command, @context, *arguments)[:output]
      end

      # IME_CMODE_* of mzimeja: NATIVE 1, KATAKANA 2, FULLSHAPE 8 and
      # ROMAN 16.
      def mode(input_mode=:hiragana, conversion=25, open: true, roman: true)
        {
          open: open,
          "input-mode": input_mode,
          roman: roman,
          conversion: conversion,
          sentence: 0,
        }
      end

      def nihongo_candidates(selected)
        {
          kind: :conversion,
          count: 4,
          selected: selected,
          "page-start": 0,
          "page-size": 4,
          items: ["日本語", "にほんご", "ニホンゴ", "ﾆﾎﾝｺﾞ"],
        }
      end

      def test_convert
        type("nihongo")
        assert_equal({
                       consumed: true,
                       preedit: {
                         cursor: 3,
                         segments: [[:"target-converted", "日本語"]],
                       },
                       candidates: nihongo_candidates(0),
                       mode: mode,
                     },
                     press(" ".ord))
      end

      def test_select_candidate
        type("nihongo")
        press(" ".ord)
        # Not committed, so that the IME doesn't learn "ニホンゴ".
        assert_equal({
                       preedit: {
                         cursor: 4,
                         segments: [[:"target-converted", "ニホンゴ"]],
                       },
                       candidates: nihongo_candidates(2),
                       mode: mode,
                     },
                     request(:SelectCandidate, 2))
      end

      def test_type_while_converting
        type("nihongo")
        press(" ".ord)
        assert_equal({
                       consumed: true,
                       result: "日本語",
                       preedit: {
                         cursor: 1,
                         segments: [[:input, "あ"]],
                       },
                       mode: mode,
                     },
                     press("a".ord))
      end

      def test_submit
        type("nihongo")
        assert_equal({result: "にほんご", mode: mode}, request(:Submit))
      end

      def test_cancel
        type("nihongo")
        assert_equal({mode: mode}, request(:Cancel))
      end

      def test_convert_request
        type("nihongo")
        assert_equal({
                       preedit: {
                         cursor: 3,
                         segments: [[:"target-converted", "日本語"]],
                       },
                       candidates: nihongo_candidates(0),
                       mode: mode,
                     },
                     request(:Convert))
      end

      def test_revert
        type("nihongo")
        press(" ".ord)
        assert_equal({
                       preedit: {
                         cursor: 4,
                         segments: [[:input, "にほんご"]],
                       },
                       mode: mode,
                     },
                     request(:Revert))
      end

      def test_commit
        type("nihongo")
        press(" ".ord)
        assert_equal({consumed: true, result: "日本語", mode: mode},
                     press(:return))
      end

      def test_another_context
        type("nihon")
        type("eigo", create_context)
        assert_equal({
                       consumed: true,
                       preedit: {
                         cursor: 4,
                         segments: [[:input, "にほんご"]],
                       },
                       mode: mode,
                     },
                     type("go"))
      end

      def test_delete_context
        response = @bridge.request(:DeleteContext, @context)
        assert_equal(@context, response[:"context-id"])
      end

      def test_press_deleted_context
        @bridge.request(:DeleteContext, @context)
        response = @bridge.request(:PressKey, @context, "a".ord, [])
        assert_equal(:"no-context", response[:error])
      end

      def test_no_virtual_key
        assert_equal({consumed: false, mode: mode}, press(0x1F600))
      end

      def test_create_context
        response = @bridge.request(:CreateContext)
        assert_equal([:open, :"input-mode", :roman, :conversion, :sentence],
                     response[:output][:mode].keys)
      end

      def test_get_state
        assert_equal({mode: mode}, request(:GetState))
      end

      data("katakana" => [:katakana, 27, "カ"],
           "half-katakana" => [:"half-katakana", 19, "ｶ"],
           "full-ascii" => [:"full-ascii", 24, "ｋａ"])
      def test_set_conversion_mode(data)
        input_mode, conversion, preedit = data
        assert_equal({mode: mode(input_mode, conversion)},
                     request(:SetConversionMode, input_mode))
        assert_equal(preedit,
                     type("ka")[:preedit][:segments].collect(&:last).join)
      end

      def test_set_conversion_mode_half_ascii
        assert_equal({mode: mode(:"half-ascii", 16)},
                     request(:SetConversionMode, :"half-ascii"))
      end

      def test_set_conversion_mode_unknown
        response = @bridge.request(:SetConversionMode, @context, :unknown)
        assert_equal(:"bad-request", response[:error])
      end

      def test_set_open_false
        closed = mode(:direct, 16, open: false)
        assert_equal({mode: closed}, request(:SetOpen, false))
        assert_equal({consumed: false, mode: closed}, press("a".ord))
      end

      def test_set_open_true
        request(:SetOpen, false)
        assert_equal({mode: mode}, request(:SetOpen, true))
      end

      def test_set_open_not_boolean
        response = @bridge.request(:SetOpen, @context, 1)
        assert_equal(:"bad-request", response[:error])
      end

      def test_set_input_rule_kana
        assert_equal({mode: mode(:hiragana, 9, roman: false)},
                     request(:SetInputRule, :kana))
      end

      def test_set_input_rule_roman
        request(:SetInputRule, :kana)
        assert_equal({mode: mode}, request(:SetInputRule, :roman))
      end
    end
  end
end
