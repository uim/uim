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

require "rbconfig"
require "tmpdir"

require_relative "im-driver"

# The tests run wineime-bridge.exe on Wine with the IME of the Wine
# prefix of WINEIME_TEST_WINEPREFIX, which has to be mzimeja (see
# ci/build-wineime.sh). Some run fake bridges in Ruby instead, without
# Wine.
class WineimeTest < Test::Unit::TestCase
  include IMDriver::PreeditAttribute

  CONVERTING = REVERSE | CURSOR

  NIHONGO_CANDIDATES = ["日本語", "にほんご", "ニホンゴ", "ﾆﾎﾝｺﾞ"]

  def setup
    omit("wineime isn't enabled") unless IMDriver.available?("wineime")
    Dir.mktmpdir do |dir|
      @bridge_log = File.join(dir, "bridge.log")
      # wineime-bridge-command is run with the options of the bridge.
      bridge = File.join(dir, "wineime-bridge")
      File.write(bridge, <<~SH)
        #!/bin/sh
        exec #{bridge_program} "$@" 2>>"#{@bridge_log}"
      SH
      File.chmod(0755, bridge)
      @driver = IMDriver.new("wineime", <<~SCHEME)
        (require-module "wineime")
        (set! wineime-bridge-command "#{bridge}")
        (set! wineime-bridge-options "--verbose #{bridge_options}")
      SCHEME
      begin
        @driver.start
        # Turn it on.
        @driver.press("S-space")
        yield
      ensure
        @driver.stop
      end
    end
  end

  # Overridden to give more options to the bridge.
  def bridge_options
    ""
  end

  # Overridden to replace the bridge.
  def bridge_program
    wineprefix = ENV["WINEIME_TEST_WINEPREFIX"]
    omit("WINEIME_TEST_WINEPREFIX isn't set") if wineprefix.nil?
    exe = ENV["WINEIME_BRIDGE"]
    omit("WINEIME_BRIDGE isn't set") if exe.nil?
    wine = ENV["WINE"] || "wine"
    # The keyboard layout of the IME is the one of a Japanese locale.
    [
      "env",
      %Q[WINEPREFIX="#{wineprefix}"],
      "WINEDEBUG=-all",
      "LANG=ja_JP.UTF-8",
      "LC_ALL=ja_JP.UTF-8",
      "XMODIFIERS=@im=none",
      %Q["#{wine}"],
      %Q["#{exe}"],
    ].join(" ")
  end

  # The requests that the bridge received, such as "(2 PressKey 1 97 ())".
  def requests
    return [] unless File.exist?(@bridge_log)
    File.readlines(@bridge_log, chomp: true)
        .grep(/\Awineime-bridge: > /)
        .collect {|line| line.delete_prefix("wineime-bridge: > ")}
  end

  def commands
    requests.collect {|request| request[/\A\(\d+ (\w+)/, 1]}
  end

  # What the toolbar shows as the input mode.
  def input_mode
    @driver.modes[1]
  end

  def test_preedit
    @driver.type("nihongo")
    assert_equal([[UNDERLINE, "にほんご"], [CURSOR, ""]],
                 @driver.preedit)
  end

  def test_commit
    @driver.type("nihongo")
    @driver.press("return")
    assert_equal([["にほんご"], []],
                 [@driver.commits, @driver.preedit])
  end

  def test_requests
    @driver.type("a")
    assert_equal(["Hello", "CreateContext", "SetOpen", "PressKey"],
                 commands)
  end

  def test_backspace
    @driver.type("niho")
    @driver.press("backspace")
    assert_equal([[UNDERLINE, "に"], [CURSOR, ""]],
                 @driver.preedit)
  end

  def test_cursor
    @driver.type("nihongo")
    @driver.press("left")
    assert_equal([[UNDERLINE, "にほん"], [CURSOR, ""], [UNDERLINE, "ご"]],
                 @driver.preedit)
  end

  # mzimeja shows the candidates by the first space.
  def test_convert
    @driver.type("nihongo")
    @driver.press("space")
    assert_equal([[[CONVERTING, "日本語"]], NIHONGO_CANDIDATES, 0],
                 [
                   @driver.preedit,
                   @driver.candidates,
                   @driver.candidate_index,
                 ])
  end

  def test_next_candidate
    @driver.type("nihongo")
    @driver.press("space", "space")
    assert_equal([[[CONVERTING, "にほんご"]], 1],
                 [@driver.preedit, @driver.candidate_index])
  end

  # A click on a candidate moves the IME's highlight. It isn't
  # committed until return. The first candidate is committed, so that
  # mzimeja doesn't learn another one for the other tests.
  def test_highlight
    @driver.type("nihongo")
    @driver.press("space", "space")
    @driver.highlight(0)
    assert_equal([[CONVERTING, "日本語"]], @driver.preedit)
    @driver.press("return")
    assert_equal([["日本語"], nil],
                 [@driver.commits, @driver.candidates])
  end

  # Typing while converting commits the conversion.
  def test_auto_commit
    @driver.type("nihongo")
    @driver.press("space")
    @driver.type("a")
    assert_equal([["日本語"], [[UNDERLINE, "あ"], [CURSOR, ""]], nil],
                 [@driver.commits, @driver.preedit, @driver.candidates])
  end

  def test_escape
    @driver.type("nihongo")
    @driver.press("escape")
    assert_equal([[], []], [@driver.preedit, @driver.commits])
  end

  def test_focus_out
    @driver.type("nihongo")
    @driver.focus_out
    assert_equal(["にほんご"], @driver.commits)
  end

  def test_modes
    assert_equal(["ja_hiragana"], @driver.modes[1..])
  end

  def test_off
    @driver.press("S-space")
    @driver.type("a")
    assert_equal([["press", "release"], [], "ja_direct"],
                 [@driver.passed_keys.last(2), @driver.preedit, input_mode])
  end

  # The off key goes to the IME while composing.
  def test_off_while_composing
    @driver.type("a")
    @driver.press("S-space")
    assert_equal("ja_hiragana", input_mode)
  end

  # No key goes through Wine while it's off.
  def test_off_requests
    @driver.press("S-space")
    @driver.type("ab")
    assert_equal(["Hello", "CreateContext", "SetOpen", "SetOpen"],
                 commands)
  end

  def test_katakana
    @driver.activate("action_wineime_katakana")
    @driver.type("nihongo")
    assert_equal([[[UNDERLINE, "ニホンゴ"], [CURSOR, ""]], "ja_katakana"],
                 [@driver.preedit, input_mode])
  end

  # mzimeja keeps its input mode even in another process, but the
  # input method sets its own one in a new bridge.
  def test_hiragana_in_new_bridge
    @driver.activate("action_wineime_katakana")
    @driver.stop
    @driver.start
    @driver.press("S-space")
    @driver.type("a")
    assert_equal([[UNDERLINE, "あ"], [CURSOR, ""]], @driver.preedit)
  end

  def test_direct_action
    @driver.activate("action_wineime_direct")
    @driver.type("a")
    assert_equal([["press", "release"], "ja_direct"],
                 [@driver.passed_keys, input_mode])
  end

  def test_fullwidth_alnum
    @driver.activate("action_wineime_fullwidth_alnum")
    @driver.type("a")
    assert_equal([[[UNDERLINE, "ａ"], [CURSOR, ""]], "ja_fullwidth_alnum"],
                 [@driver.preedit, input_mode])
  end

  sub_test_case("no IME") do
    # US English has no IME.
    def bridge_options
      "--hkl=00000409"
    end

    # Turning on fails, so it stays off.
    def test_on
      @driver.type("a")
      assert_equal([["press", "release"], "ja_direct"],
                   [@driver.passed_keys.last(2), input_mode])
    end
  end

  # A response may come in pieces, even in the middle of a character.
  sub_test_case("split responses") do
    # The script is in ASCII: ruby -e reads it in the encoding of the
    # locale.
    def bridge_program
      script = <<~'RUBY'
        $stdout.sync = true
        $stdin.each_line do |line|
          id, command = line[/\A\((\d+ \w+)/, 1].split(" ")
          response =
            case command
            when "Hello"
              %Q[((event-id . #{id})(uim-wineime-bridge . #t)(protocol . 1))]
            when "CreateContext"
              %Q[((event-id . #{id})(context-id . 1)(output . ()))]
            else
              %Q[((event-id . #{id})(output . ((consumed . #t)] +
                %Q[(preedit . ((cursor . 2)(segments . ((input . "\u306B\u307B")))))] +
                %Q[(mode . ((open . #t)(input-mode . hiragana))))))]
            end
          bytes = "#{response}\n".b
          # In the middle of "\u307B" if there is one.
          middle = (bytes.index("\u307B".b) || 0) + 1
          $stdout.write(bytes[0, middle])
          sleep(0.05)
          $stdout.write(bytes[middle..])
        end
      RUBY
      # The options of the bridge go after "--".
      %Q["#{RbConfig.ruby}" -e '#{script}' --]
    end

    def test_preedit
      @driver.type("a")
      assert_equal([[UNDERLINE, "にほ"], [CURSOR, ""]],
                   @driver.preedit)
    end
  end

  # A bridge that has exited between the requests is found before
  # the next request, which goes to a new bridge. Each of these fake
  # bridges exits after its first key.
  sub_test_case("exit between requests") do
    def bridge_program
      script = <<~'RUBY'
        $stdout.sync = true
        $stdin.each_line do |line|
          id, command, _context, key = line[/\A\((.*)\)/, 1].split(" ")
          case command
          when "Hello"
            puts(%Q[((event-id . #{id})(uim-wineime-bridge . #t)(protocol . 1))])
          when "CreateContext"
            puts(%Q[((event-id . #{id})(context-id . 1)(output . ()))])
          when "PressKey"
            puts(%Q[((event-id . #{id})(output . ((consumed . #t)] +
                 %Q[(preedit . ((cursor . 1)(segments . ((input . "#{key.to_i.chr}")))))] +
                 %Q[(mode . ((open . #t)(input-mode . hiragana))))))])
            exit(0)
          else
            puts(%Q[((event-id . #{id})(output . ((mode . ((open . #t)(input-mode . hiragana))))))])
          end
        end
      RUBY
      %Q["#{RbConfig.ruby}" -e '#{script}' --]
    end

    def test_next_key
      @driver.type("a")
      # until the bridge has exited
      sleep(0.5)
      @driver.type("b")
      assert_equal([[[UNDERLINE, "b"], [CURSOR, ""]], []],
                   [@driver.preedit, @driver.passed_keys])
    end
  end

  # A bridge that closes its standard input but not its output passes
  # the check before writing, so the write itself fails with EPIPE.
  # file-write must not let SIGPIPE kill the application, and the
  # request goes to a new bridge. Each of these fake bridges closes
  # its input after SetOpen, which only the first one gets.
  sub_test_case("input closed") do
    def bridge_program
      script = <<~'RUBY'
        $stdout.sync = true
        $stdin.each_line do |line|
          id, command, _context, key = line[/\A\((.*)\)/, 1].split(" ")
          case command
          when "Hello"
            puts(%Q[((event-id . #{id})(uim-wineime-bridge . #t)(protocol . 1))])
          when "CreateContext"
            puts(%Q[((event-id . #{id})(context-id . 1)(output . ()))])
          when "PressKey"
            puts(%Q[((event-id . #{id})(output . ((consumed . #t)] +
                 %Q[(preedit . ((cursor . 1)(segments . ((input . "#{key.to_i.chr}")))))] +
                 %Q[(mode . ((open . #t)(input-mode . hiragana))))))])
          else
            puts(%Q[((event-id . #{id})(output . ((mode . ((open . #t)(input-mode . hiragana))))))])
            if command == "SetOpen"
              # $stdin.close keeps fd 0.
              $stdin.reopen(File::NULL)
              sleep(5)
              exit(0)
            end
          end
        end
      RUBY
      %Q["#{RbConfig.ruby}" -e '#{script}' --]
    end

    def test_next_key
      @driver.type("a")
      assert_equal([[[UNDERLINE, "a"], [CURSOR, ""]], []],
                   [@driver.preedit, @driver.passed_keys])
    end
  end
end
