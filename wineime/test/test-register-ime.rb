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

# These tests run wineime-bridge.exe in WINEIME_BRIDGE with
# --register-ime, --unregister-ime and --check-ime on the Wine prefix in
# WINEIME_TEST_WINEPREFIX, whose IME is registered. They're omitted when
# WINEIME_TEST_WINEPREFIX isn't set. The ones that change the registry
# use a copy of the Wine prefix, as the other tests may use it at the
# same time.

require "fileutils"
require "tempfile"
require "tmpdir"

class TestWineimeRegisterIME < Test::Unit::TestCase
  def setup
    @wineprefix = ENV["WINEIME_TEST_WINEPREFIX"]
    if @wineprefix.nil? or @wineprefix.empty?
      omit("WINEIME_TEST_WINEPREFIX isn't set")
    end
    @wine = ENV["WINE"] || "wine"
    @bridge = ENV["WINEIME_BRIDGE"]
    omit("WINEIME_BRIDGE isn't set") if @bridge.nil?
  end

  def run_wine(*arguments, wineprefix:, **options)
    env = {"WINEPREFIX" => wineprefix}
    env["WINEDEBUG"] = "-all" unless ENV.key?("WINEDEBUG")
    system(env, @wine, *arguments, **options)
  end

  # [exit status, output] of the bridge. The output goes to a file. With a
  # pipe, the test would also wait for the background processes of Wine,
  # which keep the pipe open after the bridge exits.
  def run_bridge(*arguments, wineprefix: @wineprefix)
    Tempfile.create("wineime-bridge") do |output|
      run_wine(@bridge, *arguments,
               wineprefix: wineprefix, out: output, err: output)
      [$?.exitstatus, File.read(output.path)]
    end
  end

  # The layout and the IME that are registered now: [hkl, ime].
  def registered(wineprefix: @wineprefix)
    status, output = run_bridge("--check-ime", wineprefix: wineprefix)
    assert_equal(0, status, output)
    [
      output[/^layout +(\h{8}) /, 1],
      output[/^Ime File +(\S+)$/, 1],
    ]
  end

  def test_check
    status, output = run_bridge("--check-ime")
    assert_equal([0, "ready"],
                 [status, output.lines.last&.chomp],
                 output)
  end

  def test_already_registered
    hkl, ime = registered
    status, output = run_bridge("--hkl=#{hkl}", "--register-ime=#{ime}")
    assert_equal([0, true, "ready"],
                 [
                   status,
                   output.include?("already registered\n"),
                   output.lines.last&.chomp,
                 ],
                 output)
  end

  # Yields a copy of the Wine prefix.
  def copy_wineprefix
    Dir.mktmpdir do |dir|
      wineprefix = File.join(dir, "wineprefix")
      FileUtils.cp_r(@wineprefix, wineprefix, preserve: true)
      begin
        yield(wineprefix)
      ensure
        # The background processes of Wine may still use the files.
        run_wine("wineboot", "--kill", wineprefix: wineprefix)
      end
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

      status, output = run_bridge("--hkl=#{hkl}", "--unregister-ime",
                                  wineprefix: wineprefix)
      assert_equal([0, true],
                   [status, output.include?("deleted\n")],
                   output)

      status, output = run_bridge("--hkl=#{hkl}", "--check-ime",
                                  wineprefix: wineprefix)
      assert_equal([2, true],
                   [status, output.include?("not registered")],
                   output)

      # The only IME of system32, such as mzimeja.ime, is registered
      # without its name.
      option = "--register-ime"
      option += "=#{ime}" if ime_files(wineprefix).size > 1
      status, output = run_bridge("--hkl=#{hkl}", option,
                                  wineprefix: wineprefix)
      assert_equal([0, true, "ready", [hkl, ime]],
                   [
                     status,
                     output.include?("registered     #{ime}\n"),
                     output.lines.last&.chomp,
                     registered(wineprefix: wineprefix),
                   ],
                   output)
    end
  end

  def test_unregister_nothing
    status, output = run_bridge("--hkl=00000409", "--unregister-ime")
    assert_equal([0, true],
                 [status, output.include?("nothing to delete\n")],
                 output)
  end

  # Copies the IME of the Wine prefix as each of names in system32, and
  # removes the IME if keep_ime is false.
  def copy_ime(wineprefix, names, keep_ime: true)
    _, ime = registered(wineprefix: wineprefix)
    path = File.join(system32(wineprefix), ime)
    names.each do |name|
      FileUtils.cp(path, File.join(system32(wineprefix), name))
    end
    FileUtils.rm(path) unless keep_ime
  end

  def test_several_imes
    copy_wineprefix do |wineprefix|
      hkl, = registered(wineprefix: wineprefix)
      copy_ime(wineprefix, ["wineime-test.ime"])
      run_bridge("--hkl=#{hkl}", "--unregister-ime", wineprefix: wineprefix)
      status, output = run_bridge("--hkl=#{hkl}", "--register-ime",
                                  wineprefix: wineprefix)
      assert_equal([1, true],
                   [status, output.include?("several IMEs")],
                   output)
    end
  end

  # Running --register-ime again doesn't change the IME.
  def test_several_imes_registered
    copy_wineprefix do |wineprefix|
      hkl, ime = registered(wineprefix: wineprefix)
      copy_ime(wineprefix, ["ATOK33W.IME"])
      status, output = run_bridge("--hkl=#{hkl}", "--register-ime",
                                  wineprefix: wineprefix)
      assert_equal([0, true, [hkl, ime]],
                   [
                     status,
                     output.include?("keeping the registered one"),
                     registered(wineprefix: wineprefix),
                   ],
                   output)
    end
  end

  # ATOK may leave the IMEs of its older versions. The IME of the Wine
  # prefix plays ATOK.
  def test_newest_atok
    copy_wineprefix do |wineprefix|
      hkl, = registered(wineprefix: wineprefix)
      copy_ime(wineprefix, ["ATOK9W.IME", "ATOK33W.IME", "ATOK31W.IME"],
               keep_ime: false)
      status, output = run_bridge("--hkl=#{hkl}", "--register-ime",
                                  wineprefix: wineprefix)
      assert_equal([0, true, [hkl, "ATOK33W.IME"]],
                   [
                     status,
                     output.include?("using the newest"),
                     registered(wineprefix: wineprefix),
                   ],
                   output)
    end
  end

  # A .IME that the bridge can't load isn't chosen.
  def test_broken_ime
    copy_wineprefix do |wineprefix|
      hkl, ime = registered(wineprefix: wineprefix)
      FileUtils.touch(File.join(system32(wineprefix), "wineime-test.ime"))
      run_bridge("--hkl=#{hkl}", "--unregister-ime", wineprefix: wineprefix)
      status, output = run_bridge("--hkl=#{hkl}", "--register-ime",
                                  wineprefix: wineprefix)
      assert_equal([0, true, [hkl, ime]],
                   [
                     status,
                     output.match?(/^  wineime-test\.ime \(not a \d+-bit DLL\)$/),
                     registered(wineprefix: wineprefix),
                   ],
                   output)
    end
  end

  # An IME for another CPU isn't registered. A 32-bit DLL of Wine is
  # used as the 64-bit bridge can't load it.
  def test_ime_for_another_cpu
    dll = File.join(@wineprefix, "drive_c", "windows", "syswow64",
                    "imm32.dll")
    omit("no 32-bit DLL in #{dll}") unless File.exist?(dll)
    copy_wineprefix do |wineprefix|
      FileUtils.cp(dll, File.join(system32(wineprefix), "wineime-test.ime"))
      status, output = run_bridge("--hkl=04110411",
                                  "--register-ime=wineime-test.ime",
                                  wineprefix: wineprefix)
      assert_equal([1, true],
                   [status, output.include?("wineime-test.ime: not a 64-bit DLL")],
                   output)
    end
  end

  def test_ime_with_path
    status, output = run_bridge("--register-ime=C:\\windows\\system32\\x.ime")
    assert_equal([1, true],
                 [status, output.include?("without a path")],
                 output)
  end

  def test_no_ime_file
    status, output = run_bridge("--register-ime=nonexistent.ime")
    assert_equal([1, true],
                 [status, output.include?("no nonexistent.ime in system32")],
                 output)
  end

  def test_invalid_hkl
    status, output = run_bridge("--hkl=0411", "--check-ime")
    assert_equal([1, true],
                 [status, output.include?("8 hexadecimal digits")],
                 output)
  end
end
