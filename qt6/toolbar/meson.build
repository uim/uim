qt6_toolbar_source_dir = '..' / '..' / 'qt4' / 'toolbar'
qt6_toolbar_moc = qt6_module.compile_moc(
  headers: [
    qt6_toolbar_source_dir / 'common-quimhelpertoolbar.h',
    qt6_toolbar_source_dir / 'common-uimstateindicator.h',
    qt6_toolbar_source_dir / 'standalone-qt4.h',
  ],
  dependencies: qt6,
  include_directories: qt6_include_directories)
executable('uim-toolbar-qt6',
           qt6_toolbar_source_dir / 'common-quimhelpertoolbar.cpp',
           qt6_toolbar_source_dir / 'common-uimstateindicator.cpp',
           qt6_toolbar_source_dir / 'standalone-qt4.cpp',
           qt6_toolbar_moc,
           dependencies: [qt6, intl],
           include_directories: qt6_include_directories,
           install: true,
           link_with: qt6_link_with,
           override_options: qt6_override_options)
