# wineime drives a Windows IME such as ATOK in a Wine prefix through
# wineime-bridge.exe, a program of mingw-w64.

if get_option('tests').allowed()
  # sexp.c of the bridge is portable, so that it's tested on the build
  # machine.
  test('wineime-sexp',
       executable('wineime-sexp-test', 'test-sexp.c', 'sexp.c'))
endif
