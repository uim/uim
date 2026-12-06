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
  # The bridge needs Wine and an IME in a Wine prefix. It's skipped
  # unless WINEIME_TEST_WINEPREFIX is the prefix.
  python3 = find_program('python3', required: false)
  if mingw_cc.found() and python3.found()
    test('wineime-bridge',
         python3,
         args: [files('wineime-bridge-test.py'),
                '--exe', wineime_bridge,
                '--wineprefix-env', 'WINEIME_TEST_WINEPREFIX',
                '--log', meson.current_build_dir() / 'wineime-bridge-test.log'],
         suite: 'wineime',
         timeout: 300)
  endif
endif
