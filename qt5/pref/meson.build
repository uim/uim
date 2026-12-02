qt5_pref_source_dir = '..' / '..' / 'qt4' / 'pref'
# keyeditformbase.h and olisteditformbase.h don't need moc.
qt5_pref_moc = qt5_module.compile_moc(
  headers: [
    qt5_pref_source_dir / 'customwidgets.h',
    qt5_pref_source_dir / 'qt4.h',
  ],
  dependencies: qt5,
  include_directories: qt5_include_directories)
executable('uim-pref-qt5',
           qt5_pref_source_dir / 'customwidgets.cpp',
           qt5_pref_source_dir / 'keyeditformbase.cpp',
           qt5_pref_source_dir / 'olisteditformbase.cpp',
           qt5_pref_source_dir / 'qt4.cpp',
           qt5_pref_moc,
           dependencies: [qt5, intl],
           include_directories: qt5_include_directories,
           install: true,
           link_with: [libuim_custom, libuim_counted_init] + qt5_link_with)
