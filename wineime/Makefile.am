# wineime drives a Windows IME such as ATOK in a Wine prefix through
# wineime-bridge.exe, a program of mingw-w64 (WINEIME_CC). uim starts it
# through wine and talks to it over stdin/stdout.
if WINEIME
wineimedir = $(pkglibdir)
wineime_DATA = wineime-bridge.exe
# Writes "Ime File" of the IME, such as mzimeja or ATOK, into the
# registry of the Wine prefix.
wineime_SCRIPTS = wineime-register-ime.sh

wineime-bridge.exe: wineime-bridge.c sexp.c keymap.c sexp.h keymap.h
	$(WINEIME_CC) -O2 -Wall -Wextra -municode -D__USE_MINGW_ANSI_STDIO=1 \
	  -DPACKAGE_VERSION='"$(PACKAGE_VERSION)"' -o $@ \
	  $(srcdir)/wineime-bridge.c $(srcdir)/sexp.c $(srcdir)/keymap.c \
	  -limm32
endif

CLEANFILES = wineime-bridge.exe

wineimedocdir = $(docdir)/wineime
wineimedoc_DATA = README.md

if ENABLE_TESTS
# sexp.c and keymap.c of the bridge are portable, so that they're
# tested on the build machine. Only Meson runs the tests of the bridge
# on Wine.
check_PROGRAMS = test-wineime-sexp test-wineime-keymap
test_wineime_sexp_SOURCES = test-sexp.c sexp.c sexp.h
test_wineime_keymap_SOURCES = test-keymap.c keymap.c keymap.h
TESTS = $(check_PROGRAMS)
endif

EXTRA_DIST =				\
	README.md			\
	keymap.c			\
	keymap.h			\
	meson.build			\
	sexp.c				\
	sexp.h				\
	test-keymap.c			\
	test-sexp.c			\
	test/run.rb			\
	test/test-register-ime.rb	\
	test/test-wineime-bridge.rb	\
	wineime-bridge.c		\
	wineime-register-ime.sh
