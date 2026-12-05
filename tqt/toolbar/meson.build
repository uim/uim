# The standalone toolbar and the applet for TDE share them. The headers
# have TQ_OBJECT and their sources include the .moc files.
tqt_toolbar_common_moc = tqt_moc_generator.process(
  'common-quimhelpertoolbar.h',
  'common-uimstateindicator.h')
tqt_toolbar_common = static_library('tqt-toolbar-common',
                                    'common-quimhelpertoolbar.cpp',
                                    'common-uimstateindicator.cpp',
                                    tqt_toolbar_common_moc,
                                    dependencies: [tqt, intl],
                                    include_directories:
                                      tqt_include_directories)

# The header that has TQ_OBJECT. standalone-qt.cpp includes
# standalone-qt.moc.
tqt_toolbar_moc = tqt_moc_generator.process('standalone-qt.h')
executable('uim-toolbar-tqt',
           'standalone-qt.cpp',
           tqt_toolbar_moc,
           dependencies: [tqt, intl],
           include_directories: tqt_include_directories,
           install: true,
           link_with: [tqt_toolbar_common, tqt_link_with])
