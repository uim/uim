# Copyright (c) 2027 uim Project https://github.com/uim/uim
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

require_relative "im-driver"

# The input method for this test commits the key that its key press
# handler gets: the name of a symbol or the character of a number.
#
# The keycodes are XKB keycodes: 44 is the key of "j" in "us".
class KeyboardLayoutTest < Test::Unit::TestCase
  def setup
    @driver = IMDriver.new("keyboard-layout-test", <<~SCHEME)
      (define (keyboard-layout-test-init-handler id im arg)
        (context-new id im))
      (define (keyboard-layout-test-key-press-handler c key state)
        (im-commit c
                   (if (symbol? key)
                       (symbol->string key)
                       (charcode->string key))))
      (define (keyboard-layout-test-key-release-handler c key state)
        (im-commit-raw c))
      (set! enabled-im-list (cons 'keyboard-layout-test enabled-im-list))
      (register-im
       'keyboard-layout-test
       "*"
       "UTF-8"
       "keyboard layout"
       "Commits the key"
       #f
       keyboard-layout-test-init-handler
       #f
       context-mode-handler
       keyboard-layout-test-key-press-handler
       keyboard-layout-test-key-release-handler
       #f
       #f
       #f
       context-prop-activate-handler
       #f
       #f
       #f
       #f
       #f)
      #{scheme}
    SCHEME
    begin
      @driver.start
      yield
    ensure
      @driver.stop
    end
  end

  def scheme
    ""
  end

  def test_keycode
    @driver.press("h@44")
    assert_equal(["h"], @driver.commits)
  end

  def test_other
    @driver.press("other@44")
    assert_equal([[], ["press", "release"]],
                 [@driver.commits, @driver.passed_keys])
  end

  def test_dead_key
    @driver.press("dead_acute@48")
    assert_equal(["dead-acute"], @driver.commits)
  end

  class LayoutTest < self
    def scheme
      "(im-set-keyboard-layout! 'keyboard-layout-test \"us\")"
    end

    def test_keycode
      @driver.press("h@44")
      assert_equal(["j"], @driver.commits)
    end

    def test_no_keycode
      @driver.press("h")
      assert_equal(["h"], @driver.commits)
    end

    def test_shift
      @driver.press("S-H@44")
      assert_equal(["J"], @driver.commits)
    end

    def test_caps_lock
      @driver.press("H@44")
      assert_equal(["J"], @driver.commits)
    end

    def test_control
      @driver.press("C-h@44")
      assert_equal(["h"], @driver.commits)
    end

    def test_not_character
      @driver.press("return@36")
      assert_equal(["return"], @driver.commits)
    end

    def test_other
      @driver.press("other@44")
      assert_equal(["j"], @driver.commits)
    end

    # The key of "'" in "us" is dead_acute in "us(intl)".
    def test_dead_key
      @driver.press("dead_acute@48")
      assert_equal(["'"], @driver.commits)
    end

    # The keypad keys don't type a character without NumLock.
    def test_keypad
      @driver.press("kp_4@83")
      assert_equal(["4"], @driver.commits)
    end
  end

  # Only "us" is supported for now.
  class UnknownLayoutTest < self
    def scheme
      "(im-set-keyboard-layout! 'keyboard-layout-test \"de\")"
    end

    def test_keycode
      @driver.press("h@44")
      assert_equal(["h"], @driver.commits)
    end
  end

  class ProcedureTest < self
    def scheme
      <<~SCHEME
        (im-set-keyboard-layout! 'keyboard-layout-test
                                 (lambda (c)
                                   "us"))
      SCHEME
    end

    def test_keycode
      @driver.press("h@44")
      assert_equal(["j"], @driver.commits)
    end
  end

  class NoLayoutProcedureTest < self
    def scheme
      <<~SCHEME
        (im-set-keyboard-layout! 'keyboard-layout-test
                                 (lambda (c)
                                   #f))
      SCHEME
    end

    def test_keycode
      @driver.press("h@44")
      assert_equal(["h"], @driver.commits)
    end
  end
end
