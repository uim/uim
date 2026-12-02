qt5_chardict_source_dir = '..' / '..' / 'qt4' / 'chardict'
qt5_chardict_moc = qt5_module.compile_moc(
  headers: [
    qt5_chardict_source_dir / 'bushuviewwidget.h',
    qt5_chardict_source_dir / 'chargridview.h',
    qt5_chardict_source_dir / 'qt4.h',
    qt5_chardict_source_dir / 'unicodeviewwidget.h',
  ],
  dependencies: qt5,
  include_directories: qt5_include_directories)
executable('uim-chardict-qt5',
           qt5_chardict_source_dir / 'bushuviewwidget.cpp',
           qt5_chardict_source_dir / 'chargridview.cpp',
           qt5_chardict_source_dir / 'qt4.cpp',
           qt5_chardict_source_dir / 'unicodeviewwidget.cpp',
           qt5_chardict_moc,
           dependencies: [qt5, intl],
           include_directories: qt5_include_directories,
           install: true,
           link_with: qt5_link_with)
