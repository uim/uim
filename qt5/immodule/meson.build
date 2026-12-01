qt5_immodule_source_dir = '..' / '..' / 'qt4' / 'immodule'
# The headers that have Q_OBJECT. plugin.h has the metadata that makes
# Qt accept this as a plugin.
qt5_immodule_moc = qt5_module.compile_moc(
  headers: [
    qt5_immodule_source_dir / 'candidatewindowproxy.h',
    qt5_immodule_source_dir / 'caretstateindicator.h',
    qt5_immodule_source_dir / 'plugin.h',
    qt5_immodule_source_dir / 'qhelpermanager.h',
    qt5_immodule_source_dir / 'qtextutil.h',
    'quimplatforminputcontext.h',
  ],
  dependencies: qt5,
  include_directories: qt5_include_directories)
qt5_immodule = shared_module(
  'uimplatforminputcontextplugin',
  qt5_immodule_source_dir / 'candidatewindowproxy.cpp',
  qt5_immodule_source_dir / 'caretstateindicator.cpp',
  qt5_immodule_source_dir / 'plugin.cpp',
  qt5_immodule_source_dir / 'qhelpermanager.cpp',
  qt5_immodule_source_dir / 'qtextutil.cpp',
  qt5_immodule_source_dir / 'quiminfomanager.cpp',
  qt5_immodule_source_dir / 'quiminputcontext_compose.cpp',
  '..' / '..' / 'qt4' / 'candwin' / 'util.cpp',
  'quimplatforminputcontext.cpp',
  qt5_immodule_moc,
  dependencies: [qt5, x11, intl],
  include_directories: qt5_include_directories,
  install: true,
  install_dir: qt5_plugins_dir / 'platforminputcontexts',
  link_with: [qt5_link_with, libuim_counted_init])

# Qt ignores a plugin that it can't load without any error, so load it
# as Qt does.
if get_option('tests').allowed()
  test('qt5-immodule-load',
       executable('test-load',
                  # It's shared with Qt 6.
                  '..' / '..' / 'qt6' / 'immodule' / 'test-load.cpp',
                  dependencies: qt5),
       args: [qt5_immodule],
       env: uim_build_tree_env + {
         # ~/.uim and the user's customizations stay out of the test.
         'LIBUIM_VANILLA': '2',
         # No display is needed.
         'QT_QPA_PLATFORM': 'offscreen',
       },
       suite: 'qt5')
endif
