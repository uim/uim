scm_files = files(
  'plugin.scm',
  'im.scm',
  'im-custom.scm',
  'lazy-load.scm',
  'init.scm',
  'im-switcher.scm',
  'default.scm',
  'util.scm',
  'deprecated-util.scm',
  'ichar.scm',
  'light-record.scm',
  'wlos.scm',
  'ustr.scm',
  'i18n.scm',
  'iso-639-1.scm',
  'key.scm',
  'action.scm',
  'load-action.scm',
  'uim-sh.scm',
  'editline.scm',
  'custom.scm',
  'custom-rt.scm',
  'uim-help.scm',
  'direct.scm',
  'rk.scm',
  'generic.scm',
  'generic-custom.scm',
  'generic-key-custom.scm',
  'generic-predict.scm',
  'predict-custom.scm',
  'predict-look.scm',
  'predict-look-skk.scm',
  'predict-sqlite3.scm',
  'predict-google-suggest.scm',
  'pyload.scm',
  'py.scm',
  'pyunihan.scm',
  'pinyin-big5.scm',
  'japanese.scm',
  'japanese-azik.scm',
  'japanese-kana.scm',
  'japanese-act.scm',
  'japanese-kzik.scm',
  'japanese-custom.scm',
  'japanese-utf8.scm',
  'japanese-azik-utf8.scm',
  'japanese-kana-utf8.scm',
  'japanese-act-utf8.scm',
  'japanese-kzik-utf8.scm',
  'anthy.scm',
  'anthy-custom.scm',
  'anthy-key-custom.scm',
  'anthy-utf8.scm',
  'anthy-utf8-custom.scm',
  'mozc.scm',
  'mozc-custom.scm',
  'mozc-key-custom.scm',
  'karukan.scm',
  'karukan-custom.scm',
  'karukan-key-custom.scm',
  'wineime.scm',
  'wineime-custom.scm',
  'wineime-key-custom.scm',
  'rime.scm',
  'rime-custom.scm',
  'rime-key-custom.scm',
  'canna.scm',
  'cannav3-socket.scm',
  'canna-custom.scm',
  'canna-key-custom.scm',
  'skk.scm',
  'skk-editor.scm',
  'skk-custom.scm',
  'skk-key-custom.scm',
  'skk-dialog.scm',
  'tcode.scm',
  'trycode.scm',
  'tutcode.scm',
  'tutcode-custom.scm',
  'tutcode-key-custom.scm',
  'tutcode-bushu.scm',
  'tutcode-bushudic.scm',
  'tutcode-rule.scm',
  'tutcode-kigoudic.scm',
  'tutcode-editor.scm',
  'tutcode-dialog.scm',
  'tutcode-kigou-rule.scm',
  'tutcode-rule-custom.scm',
  'hangul.scm',
  'hangul2.scm',
  'hangul3.scm',
  'romaja.scm',
  'byeoru.scm',
  'byeoru-symbols.scm',
  'byeoru-custom.scm',
  'byeoru-key-custom.scm',
  'viqr.scm',
  'ipa-x-sampa.scm',
  'latin.scm',
  'elatin.scm',
  'elatin-rules.scm',
  'elatin-custom.scm',
  'look.scm',
  'look-custom.scm',
  'm17nlib.scm',
  'm17nlib-custom.scm',
  'google-cgiapi-jp.scm',
  'google-cgiapi-jp-custom.scm',
  'google-cgiapi-jp-key-custom.scm',
  'uim-module-manager.scm',
  'fileio.scm',
  'socket.scm',
  'process.scm',
  'openssl.scm',
  'sqlite3.scm',
  'lolevel.scm',
  'input-parse.scm',
  'http-client.scm',
  'annotation.scm',
  'annotation-custom.scm',
  'annotation-dict.scm',
  'annotation-eb.scm',
  'annotation-filter.scm',
  'annotation-osx-dcs.scm',
  'xkb.scm',
  'dynlib.scm',
  'ct.scm',
  'dict-socket.scm',
)
install_data(scm_files, install_dir: pkgdatadir)

# The order is the preference order at the default input method
# selection for each language.
module_names = []
if anthy_plugin.found()
  module_names += ['anthy', 'anthy-utf8']
endif
# Canna is used through cannaserver, so it needs no plugin.
if get_option('canna')
  module_names += ['canna']
endif
if get_option('skk')
  module_names += ['skk']
endif
if build_mozc
  module_names += ['mozc']
endif
module_names += [
  'tutcode',
  'byeoru',
  'latin',
  'elatin',
]
if m17nlib.found()
  module_names += ['m17nlib']
endif
module_names += [
  # less preferable IMs
  'pyload',
  'viqr',
  'ipa-x-sampa',
  'look',
  # IMs using a server that may not be installed
  'karukan',
  'wineime',
]
if rime.found()
  module_names += ['rime']
endif
module_names += [
  # web based IMs
  'google-cgiapi-jp',
]
# uim-module-manager loads the modules to list their input methods, so
# it needs the plugins they use.
installed_modules = custom_target('installed-modules.scm',
                                  command: [
                                    programs['uim-module-manager'],
                                    '--path', '@OUTDIR@',
                                    '--register', module_names,
                                  ],
                                  depends: plugins,
                                  # This doesn't use scm/ in the build tree because it
                                  # generates files there.
                                  env: uim_build_tree_env + {
                                    'LIBUIM_SCM_FILES': meson.current_source_dir(),
                                    'UIM_DISABLE_NOTIFY': '1',
                                  },
                                  input: scm_files,
                                  install: true,
                                  install_dir: prefix / module_registry_dir,
                                  output: ['installed-modules.scm', 'loader.scm'])
