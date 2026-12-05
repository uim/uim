# The header that has TQ_OBJECT. qt.cpp includes qt.moc.
tqt_candwin_moc = tqt_moc_generator.process('qt.h')
# uim-xim runs this to show candidates.
executable('uim-candwin-tqt',
           'qt.cpp',
           tqt_candwin_moc,
           dependencies: [tqt, intl],
           include_directories: tqt_include_directories,
           install: true,
           install_dir: libexecdir,
           link_with: tqt_link_with)
