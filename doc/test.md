# Tests

This document describes the tests of uim for developers.

## Running the tests

Meson:

```console
$ meson setup build
$ meson compile -C build
$ meson test -C build
```

Autotools:

```console
$ ./configure
$ make
$ make check
```

Tests are enabled by default. They can be disabled by
--disable-tests (Autotools) or -Dtests=disabled (Meson).

Autotools runs only the tests of the Scheme files, uim-wayland, the
IBus engine and uim.el. The other tests run only with Meson.

`meson test` takes the name of a test, such as `im`, and
`--suite=SUITE` runs the tests of a component, such as `wayland`.
`--test-args` passes options to the test. For example, this runs only
`test_commit` of `ELatinTest` of the tests of the input methods:

```console
$ meson test -C build im --test-args="-t ELatinTest -n test_commit"
```

## Tests of the Scheme files

The unit tests for *.scm written for uim are in test/ except
test/im/. They are run directly by uim-sh, using the SRFI-64
compatible unit testing framework of SigScheme
(subprojects/sigscheme/lib/unittest.scm).

Each test file is run by a separate uim-sh process with the
following environment variables, so that the tests use the scm
files and plugins in the source and build trees:

- LIBUIM_SYSTEM_SCM_FILES: subprojects/sigscheme/lib
- LIBUIM_SCM_FILES: scm
- LIBUIM_PLUGIN_LIB_DIR: the directory that has the built plugins
- LIBUIM_VANILLA: 1 to load neither the user configuration nor the
  IM modules on start up

To add a test:

1. Copy test/test-template.scm to test/test-foo.scm

2. Write tests as described in test/test-template.scm. Each test
   file is run in one uim-sh process, so make each test-begin block
   independent from the side effects of the other blocks.

3. Add test-foo.scm to uim_tests in test/Makefile.am and to the
   list in test/meson.build. Tests that are expected to fail are
   also added to uim_xfail_tests in test/Makefile.am and marked as
   true in test/meson.build.

## Tests of the input methods

The tests in test/im/ type keys to an input method through libuim as
an application does, and check what the input method shows. They're
written with test-unit of Ruby. They need Ruby and test-unit.

- `im-driver` (test/im/im-driver.c) is a small application of
  libuim. It reads commands such as `key a` from the standard input,
  gives them to the input method and writes what the input method
  does, such as the preedit, the committed strings and the
  candidates, to the standard output. See the comment at the top of
  it for the commands and the output.
- `IMDriver` (test/im/im-driver.rb) runs `im-driver` and keeps what
  the input method shows: `preedit`, `commits`, `candidates` and so
  on.
- `test-*.rb` in test/im/ are the tests. test/im/run.rb runs them.
- `fake-*.rb` in test/im/ stand in for the servers and the
  dictionaries that some input methods use, so that the tests run
  without the network.

`meson test` sets `IM_DRIVER` to the path of `im-driver` and
`LIBUIM_VANILLA` to 2, so that neither `~/.uim` nor the user's
customizations affect the tests.

Most of the time of a test is spent on initializing libuim. With
`IM_DRIVER_FORK=1`, each thread of the tests initializes libuim only
once and forks `im-driver` from it for each test, which is faster:

```console
$ IM_DRIVER_FORK=1 meson test -C build im
```

Only the initialization is shared, so it finds almost the same bugs.
It's opt-in because applications don't share it, and because an input
method may use a library that doesn't work after `fork()`. A test that
gives `env:` to `IMDriver.new` always starts its own `im-driver`.

A test starts `im-driver` in `setup` and stops it after the test. The
input methods that aren't built are omitted with
`IMDriver.available?`. This is a part of test/im/test-elatin.rb:

```ruby
require_relative "im-driver"

class ELatinTest < Test::Unit::TestCase
  include IMDriver::PreeditAttribute

  def setup
    omit("elatin isn't enabled") unless IMDriver.available?("elatin")
    @driver = IMDriver.new("elatin", <<~SCHEME)
      (require-module "elatin")
      (set! elatin-rules 'elatin-rules-latin-prefix)
    SCHEME
    begin
      @driver.start
      # Turn it on.
      @driver.press("C-\\")
      yield
    ensure
      @driver.stop
    end
  end

  def test_commit
    @driver.type("'a")
    assert_equal(["á"], @driver.commits)
  end
end
```

The Scheme given to `IMDriver.new` is evaluated before the input
method starts, so it can configure the input method with `set!`.
`press` takes the names of keys such as `space`, `return` and `C-j`.
`type` types each character of a string.

To add a test, add test/im/test-foo.rb. test/im/run.rb finds it, so
it doesn't need to be added to test/meson.build. Add it to
EXTRA_DIST in test/Makefile.am so that it's in the release tarball.

With test-unit 3.6.3 or later, the tests run in threads in parallel,
so use a temporary directory and a port that the OS chooses. A test
case whose tests share something, such as the Wine prefix of
`WineimeTest`, defines `parallel_safe?` that returns `false`, and its
tests run one by one. `--test-args=--no-parallel` runs all the tests
one by one, and `--test-args=--n-workers=N` changes the number of the
threads, which is the number of CPUs by default.

## Other tests

| Test | Files | Suite | Autotools |
|---|---|---|---|
| uim-wayland | wayland/test/ | `wayland` | Yes |
| The IBus engine | ibus/test/ | `ibus` | Yes |
| uim-sni | sni/test/ | `sni` | No |
| uim.el | emacs/test/ | `emacs` | Yes |
| Loading the Qt immodules | qt6/immodule/test-load.cpp | `qt5`, `qt6` | No |

The tests of uim-wayland, the IBus engine and uim-sni are written with
test-unit of Ruby, and the ones of uim.el with ERT of Emacs.
