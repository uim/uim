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

class ByeoruTest < Test::Unit::TestCase
  include IMDriver::PreeditAttribute

  def setup
    omit("byeoru isn't enabled") unless IMDriver.available?("byeoru")
    @driver = IMDriver.new("byeoru", <<~SCHEME)
      (require-module "byeoru")
      (set! byeoru-layout 'byeoru-layout-strict390)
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

  # The number keys type jamos with Sebeolsik.
  def test_number
    @driver.press("4")
    assert_equal([[REVERSE, "ㅛ"], [CURSOR, ""]],
                 @driver.preedit)
  end

  def test_keypad_commit
    @driver.press("4", "kp_4")
    assert_equal(["ㅛ"], @driver.commits)
  end

  def test_keypad_preedit
    @driver.press("4", "kp_4")
    assert_equal([], @driver.preedit)
  end

  def test_keypad_passed
    @driver.press("kp_4")
    assert_equal(["press"], @driver.passed_keys)
  end

  def test_keypad_select
    @driver.press("f9", "kp_4")
    assert_equal("０", @driver.candidates[0])
  end
end
