qt5_toolbar_source_dir = '..' / '..' / 'qt4' / 'toolbar'
qt5_toolbar_moc = qt5_module.compile_moc(
  headers: [
    qt5_toolbar_source_dir / 'common-quimhelpertoolbar.h',
    qt5_toolbar_source_dir / 'common-uimstateindicator.h',
    qt5_toolbar_source_dir / 'standalone-qt4.h',
  ],
  dependencies: qt5,
  include_directories: qt5_include_directories)
executable('uim-toolbar-qt5',
           qt5_toolbar_source_dir / 'common-quimhelpertoolbar.cpp',
           qt5_toolbar_source_dir / 'common-uimstateindicator.cpp',
           qt5_toolbar_source_dir / 'standalone-qt4.cpp',
           qt5_toolbar_moc,
           dependencies: [qt5, intl],
           include_directories: qt5_include_directories,
           install: true,
           link_with: qt5_link_with)
