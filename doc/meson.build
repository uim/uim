docs = [
  'README.md',
  'action.md',
  'compatibility.md',
  'custom.md',
  'dot-uim.md',
  'env.md',
  'helper-protocol.md',
  'input-method.md',
  'karukan.md',
  'key.md',
  'packaging.md',
  'plugin.md',
  'test.md',
  'tutcode-utf8-migration-guide-ja.md',
  'tutcode-utf8-migration-guide.md',
  'uim-custom-cli.md',
  'uim-im-switcher-cli.md',
  'uim-scm.md',
  'uim-sh.md',
]
# The documents of the optional components are installed only with
# them.
if get_option('skk')
  docs += ['skk-utf8-migration-guide-ja.md', 'skk-utf8-migration-guide.md']
endif
if gio.found()
  docs += ['uim-sni.md']
endif
if rime.found()
  docs += ['rime.md']
endif
if build_wayland
  docs += ['uim-wayland.md']
endif
if build_xim
  docs += ['helper-candwin.md']
endif
install_data(docs, install_dir: docdir / 'doc', install_tag: 'doc')
