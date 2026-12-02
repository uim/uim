qt5_switcher_source_dir = '..' / '..' / 'qt4' / 'switcher'
qt5_switcher_moc = qt5_module.compile_moc(
  headers: qt5_switcher_source_dir / 'qt4.h',
  dependencies: qt5,
  include_directories: qt5_include_directories)
executable('uim-im-switcher-qt5',
           qt5_switcher_source_dir / 'qt4.cpp',
           qt5_switcher_moc,
           dependencies: [qt5, intl],
           include_directories: qt5_include_directories,
           install: true,
           link_with: [qt5_link_with, libuim_custom])
