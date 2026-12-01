qt5_candwin_source_dir = '..' / '..' / 'qt4' / 'candwin'
# The headers that have Q_OBJECT.
qt5_candwin_moc = qt5_module.compile_moc(
  headers: [
    qt5_candwin_source_dir / 'abstractcandidatewindow.h',
    qt5_candwin_source_dir / 'candidatetablewindow.h',
    qt5_candwin_source_dir / 'candidatewindow.h',
    qt5_candwin_source_dir / 'subwindow.h',
    qt5_candwin_source_dir / 'ximcandidatewindow.h',
  ],
  dependencies: qt5,
  include_directories: qt5_include_directories)
# The immodule runs this to show candidates.
executable('uim-candwin-qt5',
           qt5_candwin_source_dir / 'abstractcandidatewindow.cpp',
           qt5_candwin_source_dir / 'candidatetablewindow.cpp',
           qt5_candwin_source_dir / 'candidatewindow.cpp',
           qt5_candwin_source_dir / 'qt4.cpp',
           qt5_candwin_source_dir / 'subwindow.cpp',
           qt5_candwin_source_dir / 'util.cpp',
           qt5_candwin_source_dir / 'ximcandidatewindow.cpp',
           qt5_candwin_moc,
           dependencies: [qt5, intl],
           include_directories: qt5_include_directories,
           install: true,
           install_dir: libexecdir,
           link_with: qt5_link_with)
