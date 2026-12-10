# wineime drives a Windows IME such as ATOK in a Wine prefix through
# wineime-bridge.exe, a program of mingw-w64. uim starts it through wine
# and talks to it over stdin/stdout.
wineime_bridge_sources = files('wineime-bridge.c', 'sexp.c', 'keymap.c')
wineime_bridge_headers = files('sexp.h', 'keymap.h')

mingw_cc = find_program(get_option('wineime_cc'), required: get_option('wineime'))
if mingw_cc.found()
  wineime_bridge = custom_target('wineime-bridge.exe',
                                 command: [mingw_cc,
                                           '-O2', '-Wall', '-Wextra',
                                           '-municode', '-D__USE_MINGW_ANSI_STDIO=1',
                                           '-DPACKAGE_VERSION="@0@"'.format(meson.project_version()),
                                           '-o', '@OUTPUT@', '@INPUT@', '-limm32'],
                                 input: wineime_bridge_sources,
                                 output: 'wineime-bridge.exe',
                                 depend_files: wineime_bridge_headers,
                                 build_by_default: true,
                                 install: true,
                                 install_dir: pkglibdir)
  # Writes "Ime File" of the IME, such as mzimeja or ATOK, into the
  # registry of the Wine prefix.
  install_data('wineime-register-ime.sh',
               install_dir: pkglibdir,
               install_mode: 'rwxr-xr-x')
endif
install_data('README.md', install_dir: docdir / 'wineime', install_tag: 'doc')

if get_option('tests').allowed()
  # sexp.c and keymap.c of the bridge are portable, so that they're
  # tested on the build machine.
  test('wineime-sexp',
       executable('test-wineime-sexp', 'test-sexp.c', 'sexp.c'),
       suite: 'wineime')
  test('wineime-keymap',
       executable('test-wineime-keymap', 'test-keymap.c', 'keymap.c'),
       suite: 'wineime')
  if mingw_cc.found()
    # The bridge runs on Wine with the IME of the Wine prefix in
    # WINEIME_TEST_WINEPREFIX. The tests are omitted without it. Ruby
    # is required only when both wineime and the tests are enabled
    # explicitly.
    ruby = find_program('ruby',
                        disabler: true,
                        required: (get_option('wineime').enabled() and
                                   get_option('tests').enabled()))
    test('wineime-bridge',
         ruby,
         args: [files('test' / 'run.rb'),
                '--ignore-testcase=TestWineimeRegisterIME'],
         depends: wineime_bridge,
         env: {'WINEIME_BRIDGE': wineime_bridge.full_path()},
         suite: 'wineime')
    # It copies the Wine prefix, and runs Wine many times.
    test('wineime-register-ime',
         ruby,
         args: [files('test' / 'run.rb'),
                '--testcase=TestWineimeRegisterIME'],
         depends: wineime_bridge,
         env: {'WINEIME_BRIDGE': wineime_bridge.full_path()},
         suite: 'wineime',
         timeout: 600)
  endif
endif
