# wineime drives a Windows IME such as ATOK in a Wine prefix through
# wineime-bridge.exe, a program of mingw-w64.

if get_option('tests').allowed()
  # sexp.c and keymap.c of the bridge are portable, so that they're
  # tested on the build machine.
  test('wineime-sexp',
       executable('test-wineime-sexp', 'test-sexp.c', 'sexp.c'),
       suite: 'wineime')
  test('wineime-keymap',
       executable('test-wineime-keymap', 'test-keymap.c', 'keymap.c'),
       suite: 'wineime')
endif
