# Notes for Packagers and System Integrators

- Use Meson. Autotools is deprecated and will be removed in a future
  release. This also shows the options for Autotools.

- The debugging features of the bundled SigScheme interpreter make uim
  quite heavy. Keep them disabled for normal packages. They're
  disabled by default:

  - Meson: `-Dsigscheme:debug_mode=true` and
    `-Dsigscheme:backtrace=true` enable them.
  - Autotools: `--enable-debug` and `--enable-backtrace` enable them.

- Assertions make key input slow. Keep them disabled for normal
  packages too. They're disabled by default:

  - Meson: `-Db_ndebug=false` enables them.
  - Autotools: `--enable-debug` enables them.

- Use the bundled SigScheme, and do not depend on external SigScheme
  package. Since the SigScheme interpreter is completely embedded into
  libuim without linking to libsscm, and exposing no
  SigScheme-specific symbols regardless of environment-dependent
  symbol exportation control existence such as `-export-symbols` of
  libtool or version script of ld, no conflict with libsscm occurs.

- SigScheme needs BDWGC or libgcroots to find the GC roots:

  - Meson: BDWGC 8.3.0 or later is used if it's installed. If it
    isn't, libgcroots 0.2.3 or later is used if it's installed.
    Otherwise, the bundled libgcroots is linked into libuim-scm
    statically, so no package is needed for it.
    `-Dsigscheme:gc=bdwgc` or `-Dsigscheme:gc=gcroots` chooses one of
    them. `-Dsigscheme:gc=gcroots --force-fallback-for=gcroots` uses
    the bundled libgcroots even if BDWGC or libgcroots is installed.
  - Autotools: The bundled libgcroots is built and installed as a
    shared library by default. It should be managed as a separated
    package since both libsscm and libuim which provided by separated
    package depends on it. Add `--with-libgcroots=installed` to
    configure options for uim to use the installed BDWGC or libgcroots
    instead.

- `installed-modules.scm` and `loader.scm` are the registry of the
  input method modules. uim-module-manager updates them when a module
  is registered or unregistered after the installation, for example by
  a package of a third party input method. So they are placed into a
  separated directory:

  - Meson: `-Dmodule_registry_dir=DIR`. The default is
    `localstatedir/lib/uim` such as `/var/lib/uim`.
  - Autotools: `--with-module-registry-dir=DIR`. The default is
    `datadir/uim` for compatibility.

  uim-module-manager updates the files in the directory without
  `--path`. A package can omit them and generate them on install with
  `uim-module-manager --register MODULE ...`.
