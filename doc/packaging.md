# Notes for Packagers and System Integrators

- The option "--enable-debug" and/or "--enable-backtrace" makes uim
  (in accurately, underlying SigScheme interpreter) quite
  heavy. Please keep them unspecified for normal library

- Use the bundled SigScheme, and do not depend on external SigScheme
  package. Since the SigScheme interpreter is completely embedded into
  libuim without linking to libsscm, and exposing no
  SigScheme-specific symbols regardless of environment-dependent
  symbol exportation control existence such as -export-symbols of
  libtool or version script of ld, no conflict with libsscm occurs

- libuim links to libgcroots although SigScheme is embedded into
  libuim. Although libgcroots is also bundled in uim, it should be
  managed as a separated package since both libsscm and libuim which
  provided by separated package depends on it. Add
  '--with-libgcroots=installed' to configure options for uim to
  disable build and install of the bundled version of libgcroots

- installed-modules.scm and loader.scm are the registry of the input
  method modules. uim-module-manager updates them when a module is
  registered or unregistered after the installation, for example by a
  package of a third party input method. So they are placed into a
  separated directory:

  - Meson: -Dmodule_registry_dir=DIR. The default is
    localstatedir/lib/uim such as /var/lib/uim.
  - Autotools: --with-module-registry-dir=DIR. The default is
    datadir/uim for compatibility.

  uim-module-manager updates the files in the directory without
  --path. A package can omit them and generate them on install with
  "uim-module-manager --register MODULE ..."
