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
class KeypadKeyTest < Test::Unit::TestCase
  def setup
    @driver = IMDriver.new("keypad-key-test", <<~SCHEME)
      (define (keypad-key-test-init-handler id im arg)
        (context-new id im))
      (define (keypad-key-test-key-press-handler c key state)
        (im-commit c
                   (if (symbol? key)
                       (symbol->string key)
                       (charcode->string key))))
      (define (keypad-key-test-key-release-handler c key state)
        (im-commit-raw c))
      (set! enabled-im-list (cons 'keypad-key-test enabled-im-list))
      (register-im
       'keypad-key-test
       "*"
       "UTF-8"
       "keypad key"
       "Commits the key"
       #f
       keypad-key-test-init-handler
       #f
       context-mode-handler
       keypad-key-test-key-press-handler
       keypad-key-test-key-release-handler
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

  def test_number
    @driver.press("kp_4")
    assert_equal(["4"], @driver.commits)
  end

  def test_enter
    @driver.press("kp_enter")
    assert_equal(["return"], @driver.commits)
  end

  class ReceiveTest < self
    def scheme
      "(im-receive-keypad-keys! 'keypad-key-test)"
    end

    def test_number
      @driver.press("kp_4")
      assert_equal(["keypad-4"], @driver.commits)
    end

    def test_enter
      @driver.press("kp_enter")
      assert_equal(["keypad-enter"], @driver.commits)
    end
  end
end
