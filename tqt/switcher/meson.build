# The header that has TQ_OBJECT. qt.cpp includes qt.moc.
tqt_switcher_moc = tqt_moc_generator.process('qt.h')
executable('uim-im-switcher-tqt',
           'qt.cpp',
           tqt_switcher_moc,
           dependencies: [tqt, intl],
           include_directories: tqt_include_directories,
           install: true,
           link_with: [tqt_link_with, libuim_custom])
