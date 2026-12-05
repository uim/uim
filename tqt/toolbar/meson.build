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

if build_tde_applet
  # The TDE panel loads the applet that uimapplet.desktop names, through
  # uim_panelapplet.la in its directory of modules.
  tde_applet_dir = tde_install_dirs['lib'] / 'trinity'
  # The header that has TQ_OBJECT. applet-tde.cpp includes
  # applet-tde.moc.
  tde_applet_moc = tqt_moc_generator.process('applet-tde.h')
  shared_module('uim_panelapplet',
                'applet-tde.cpp',
                tde_applet_moc,
                dependencies: [tqt, tde, intl],
                include_directories: tqt_include_directories,
                install: true,
                install_dir: tde_applet_dir,
                link_with: [tqt_toolbar_common, tqt_link_with],
                name_prefix: '')
  configure_file(input: 'uim_panelapplet.la.in',
                 output: 'uim_panelapplet.la',
                 configuration: {'libdir': tde_applet_dir},
                 install_dir: tde_applet_dir)
  configure_file(input: 'uimapplet.desktop.in',
                 output: 'uimapplet.desktop',
                 configuration: {'uim_pixmapsdir': prefix / uim_pixmapsdir},
                 install_dir: tde_install_dirs['data'] / 'kicker' / 'applets')
endif
