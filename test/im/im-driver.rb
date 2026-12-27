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

# Runs im-driver with an input method and keeps what the input method
# shows: the preedit, the committed strings and the candidates.
class IMDriver
  # UPreeditAttr
  module PreeditAttribute
    UNDERLINE = 1
    REVERSE = 2
    CURSOR = 4
  end

  # The processes of "im-driver --fork" that no test is using.
  @idle_servers = []

  class << self
    attr_reader :idle_servers

    # Whether IM is built. Some input methods such as canna are built
    # only when they're enabled.
    def available?(im)
      ENV.fetch("LIBUIM_SCM_FILES", "").split(":").any? do |dir|
        path = File.join(dir, "installed-modules.scm")
        File.exist?(path) and File.read(path).include?("\"#{im}\"")
      end
    end
  end

  # [[attribute, text], ...]
  attr_reader :preedit
  attr_reader :commits
  # "press" or "release" for each key that the input method didn't
  # consume, so that the application gets it.
  attr_reader :passed_keys
  # The indication ID of each widget such as "on" of the input mode:
  # what a toolbar shows.
  attr_reader :modes
  # nil while the candidate window isn't shown.
  attr_reader :candidates
  attr_reader :candidate_index
  # [[area, text], ...] for each text that the input method deleted.
  attr_reader :deletions

  # SCHEME is evaluated before the input method starts, to configure
  # it. ENV is added to the environment of im-driver.
  def initialize(im, scheme, env: {})
    @im = im
    @scheme = scheme
    @env = env
    @preedit = []
    @commits = []
    @passed_keys = []
    @modes = []
    @candidates = nil
    @candidate_index = nil
    @deletions = []
  end

  def start
    program = ENV["IM_DRIVER"]
    raise("IM_DRIVER is not set") if program.nil?

    scheme = "(begin #{@scheme})"
    @fork = fork?
    if @fork
      @io = self.class.idle_servers.pop || IO.popen([program, "--fork"], "r+")
      @io.write("start #{@im} #{scheme.bytesize}\n#{scheme}")
    else
      @io = IO.popen(@env, [program, @im, scheme], "r+")
    end
    read_until("ready")
  end

  def stop
    return if @io.nil?
    if @fork
      @io.puts("quit")
      loop do
        line = @io.gets
        raise("im-driver --fork exited") if line.nil?
        break if line == "exit\n"
      end
      release_server
    else
      @io.close_write
      @io.read
      @io.close
    end
  end

  def press(*keys)
    keys.each do |key|
      run("key #{key}")
    end
  end

  def type(text)
    press(*text.chars)
  end

  def activate(action)
    run("action #{action}")
  end

  def focus_in
    run("focus in")
  end

  def focus_out
    run("focus out")
  end

  # Highlights a candidate as a candidate window does when it's clicked.
  def highlight(index)
    run("index #{index}")
  end

  # Sets the custom NAME to VALUE as uim-custom-cli does. VALUE is a
  # literal of Scheme such as "\"luna_pinyin\"".
  def set_custom(name, value)
    run("custom #{name} #{value}")
  end

  # Sets the text before the cursor that the input method acquires.
  def text_before_cursor=(text)
    run("text #{text}")
  end

  # Selects TEXT, which the input method acquires and deletes.
  def selection=(text)
    run("selection #{text}")
  end

  private
  # libuim reads the environment variables when it's initialized, so a
  # test that sets them needs its own process.
  def fork?
    ENV["IM_DRIVER_FORK"] == "1" and @env.empty?
  end

  def release_server
    self.class.idle_servers << @io
    @io = nil
  end

  def run(command)
    @io.puts(command)
    read_until("end")
  end

  def read_until(terminator)
    loop do
      line = @io.gets
      if @fork and line == "exit\n"
        release_server
        line = nil
      end
      raise("im-driver exited before #{terminator}") if line.nil?
      name, *values = line.chomp.split("\t", -1)
      case name
      when terminator
        return
      when "preedit"
        @preedit = values.each_slice(2).collect do |attribute, text|
          [Integer(attribute, 10), text]
        end
      when "commit"
        @commits << values[0]
      when "pass"
        @passed_keys << values[0]
      when "mode"
        @modes = values
      when "candidates"
        @candidates = values
        @candidate_index = nil
      when "select"
        @candidate_index = Integer(values[0], 10)
      when "deactivate"
        @candidates = nil
        @candidate_index = nil
      when "delete"
        @deletions << values
      else
        raise("unknown output from im-driver: #{line.inspect}")
      end
    end
  end
end
