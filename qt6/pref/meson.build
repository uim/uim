qt6_pref_source_dir = '..' / '..' / 'qt4' / 'pref'
# keyeditformbase.h and olisteditformbase.h don't need moc.
qt6_pref_moc = qt6_module.compile_moc(
  headers: [
    qt6_pref_source_dir / 'customwidgets.h',
    qt6_pref_source_dir / 'qt4.h',
  ],
  dependencies: qt6,
  include_directories: qt6_include_directories)
executable('uim-pref-qt6',
           qt6_pref_source_dir / 'customwidgets.cpp',
           qt6_pref_source_dir / 'keyeditformbase.cpp',
           qt6_pref_source_dir / 'olisteditformbase.cpp',
           qt6_pref_source_dir / 'qt4.cpp',
           qt6_pref_moc,
           dependencies: [qt6, intl],
           include_directories: qt6_include_directories,
           install: true,
           link_with: [libuim_custom, libuim_counted_init] + qt6_link_with,
           override_options: qt6_override_options)
