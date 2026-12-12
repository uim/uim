# uim

uim is a multilingual input method library and environment.

Its goal is to provide simple, easily extensible and high code-quality
input method development platform, and useful input method environment
for users of desktop and embedded platforms.

See https://github.com/uim/uim for further details.

## Install

Many distributions provide packages of uim. Use them if you don't need
the latest version.

uim is built with Meson 1.1.0 or later and Ninja. Most features are
enabled when their dependencies are found. See `meson_options.txt` for
the options including the ones disabled by default.

Download a release tarball from
https://github.com/uim/uim/releases and build it:

```console
$ curl -LO https://github.com/uim/uim/releases/download/X.Y.Z/uim-X.Y.Z.tar.gz
$ tar xf uim-X.Y.Z.tar.gz
$ cd uim-X.Y.Z
$ meson setup build
$ meson compile -C build
$ sudo meson install -C build
```

Use `git clone --recursive https://github.com/uim/uim.git` instead of
the release tarball to build the development version.

The release tarball can be built with Autotools too:

```console
$ ./configure
$ make
$ sudo make install
```

See `./configure --help` for the options. Many features are disabled
by default with Autotools.

Autotools is deprecated and will be removed in a future release. Use
Meson instead.

uim is installed under `/usr/local` by default. Use
`meson setup --prefix=/usr build` or `./configure --prefix=/usr` to
install it under `/usr`.

## Documents

See [doc/README.md](doc/README.md) for the documents for users,
packagers and developers. They are also installed into
`share/doc/uim/doc/` of the prefix.

## Acknowledgements

Part of this software had been funded by IPA (https://www.ipa.go.jp/)
