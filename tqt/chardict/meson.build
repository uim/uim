# The headers that have TQ_OBJECT. Each source includes its .moc.
tqt_chardict_moc = tqt_moc_generator.process(
  'bushuviewwidget.h',
  'chargridview.h',
  'qt.h',
  'unicodeviewwidget.h')
executable('uim-chardict-tqt',
           'bushuviewwidget.cpp',
           'chargridview.cpp',
           'qt.cpp',
           'unicodeviewwidget.cpp',
           tqt_chardict_moc,
           cpp_args: [
             '-DBUSHUDICT="@0@"'.format(prefix / pkgdatadir / 'helperdata' /
                                          'bushu.t'),
           ],
           # qt.cpp uses Xlib to set the window manager hints.
           dependencies: [tqt, x11, intl],
           include_directories: tqt_include_directories,
           install: true,
           link_with: tqt_link_with)
