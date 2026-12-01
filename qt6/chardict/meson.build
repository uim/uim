qt6_chardict_source_dir = '..' / '..' / 'qt4' / 'chardict'
qt6_chardict_moc = qt6_module.compile_moc(
  headers: [
    qt6_chardict_source_dir / 'bushuviewwidget.h',
    qt6_chardict_source_dir / 'chargridview.h',
    qt6_chardict_source_dir / 'qt4.h',
    qt6_chardict_source_dir / 'unicodeviewwidget.h',
  ],
  dependencies: qt6,
  include_directories: qt6_include_directories)
executable('uim-chardict-qt6',
           qt6_chardict_source_dir / 'bushuviewwidget.cpp',
           qt6_chardict_source_dir / 'chargridview.cpp',
           qt6_chardict_source_dir / 'qt4.cpp',
           qt6_chardict_source_dir / 'unicodeviewwidget.cpp',
           qt6_chardict_moc,
           dependencies: [qt6, intl],
           include_directories: qt6_include_directories,
           install: true,
           link_with: qt6_link_with,
           override_options: qt6_override_options)
