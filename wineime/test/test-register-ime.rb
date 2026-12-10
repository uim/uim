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

# These tests run wineime-register-ime.sh with the Wine prefix in
# WINEIME_TEST_WINEPREFIX, whose IME is registered, and with
# wineime-bridge.exe in WINEIME_BRIDGE. They're omitted when
# WINEIME_TEST_WINEPREFIX isn't set. The ones that change the registry
# use a copy of the Wine prefix, as the other tests may use it at the
# same time.

require "fileutils"
require "open3"
require "tmpdir"

class TestWineimeRegisterIME < Test::Unit::TestCase
  SCRIPT = File.join(__dir__, "..", "wineime-register-ime.sh")

  def setup
    @wineprefix = ENV["WINEIME_TEST_WINEPREFIX"]
    omit("WINEIME_TEST_WINEPREFIX isn't set") if @wineprefix.nil?
    @bridge = ENV["WINEIME_BRIDGE"]
    omit("WINEIME_BRIDGE isn't set") if @bridge.nil?
  end

  # [exit status, output] of wineime-register-ime.sh.
  def register_ime(*arguments, wineprefix: @wineprefix)
    env = {
      "WINEPREFIX" => wineprefix,
      "WINE" => ENV["WINE"] || "wine",
    }
    output, status = Open3.capture2e(env,
                                     "bash", SCRIPT,
                                     "--bridge", @bridge,
                                     *arguments)
    [status.exitstatus, output]
  end

  # The layout and the IME that are registered now: [hkl, ime].
  def registered(wineprefix: @wineprefix)
    status, output = register_ime("--check", wineprefix: wineprefix)
    assert_equal(0, status, output)
    [
      output[/^layout +(\h{8}) /, 1],
      output[/^Ime File now +(\S+)$/, 1],
    ]
  end

  def test_check
    status, output = register_ime("--check")
    assert_equal([0, "ready"],
                 [status, output.lines.grep(/\Aready/).first&.chomp],
                 output)
  end

  def test_already_registered
    hkl, ime = registered
    status, output = register_ime("--hkl", hkl, "--ime", ime)
    assert_equal([0, true, true],
                 [
                   status,
                   output.include?("already registered\n"),
                   output.include?("ready\n"),
                 ],
                 output)
  end

  def test_dry_run
    hkl, ime = registered
    status, output = register_ime("--hkl", hkl, "--unregister", "--dry-run")
    assert_equal([0, true, [hkl, ime]],
                 [status, output.include?("(dry-run)"), registered],
                 output)
  end

  # Yields a copy of the Wine prefix.
  def copy_wineprefix
    Dir.mktmpdir do |dir|
      wineprefix = File.join(dir, "wineprefix")
      FileUtils.cp_r(@wineprefix, wineprefix, preserve: true)
      yield(wineprefix)
    end
  end

  def system32(wineprefix)
    File.join(wineprefix, "drive_c", "windows", "system32")
  end

  def ime_files(wineprefix)
    Dir.children(system32(wineprefix)).grep(/\.ime\z/i)
  end

  def test_unregister_and_register
    copy_wineprefix do |wineprefix|
      hkl, ime = registered(wineprefix: wineprefix)

      status, output = register_ime("--hkl", hkl, "--unregister",
                                    wineprefix: wineprefix)
      assert_equal([0, true],
                   [status, output.include?("deleted\n")],
                   output)

      status, output = register_ime("--hkl", hkl, "--check",
                                    wineprefix: wineprefix)
      assert_equal([2, true],
                   [status, output.include?("not registered")],
                   output)

      # The only IME of system32, such as mzimeja.ime, is registered
      # without --ime.
      options = []
      options += ["--ime", ime] if ime_files(wineprefix).size > 1
      status, output = register_ime("--hkl", hkl, *options,
                                    wineprefix: wineprefix)
      assert_equal([0, true, true, [hkl, ime]],
                   [
                     status,
                     output.include?("registered\n"),
                     output.include?("ready\n"),
                     registered(wineprefix: wineprefix),
                   ],
                   output)
    end
  end

  def test_several_imes
    copy_wineprefix do |wineprefix|
      FileUtils.touch(File.join(system32(wineprefix), "wineime-test1.ime"))
      FileUtils.touch(File.join(system32(wineprefix), "wineime-test2.ime"))
      status, output = register_ime("--hkl", "04110411",
                                    wineprefix: wineprefix)
      assert_equal([1, true],
                   [status, output.include?("several IMEs")],
                   output)
    end
  end

  def test_not_wine_prefix
    Dir.mktmpdir do |dir|
      status, output = register_ime("--check", wineprefix: dir)
      assert_equal([1, true],
                   [status, output.include?("isn't a Wine prefix")],
                   output)
    end
  end

  def test_ime_with_path
    status, output = register_ime("--ime", "C:\\windows\\system32\\x.ime")
    assert_equal([1, true],
                 [status, output.include?("without a path")],
                 output)
  end

  def test_no_ime_file
    status, output = register_ime("--ime", "nonexistent.ime")
    assert_equal([1, true],
                 [status, output.include?("no nonexistent.ime in ")],
                 output)
  end
end
