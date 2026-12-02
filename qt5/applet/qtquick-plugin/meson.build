# main.qml imports this as com.github.uim.
kde5_applet_qml_dir = (qt5_quick.get_variable(configtool: 'QT_INSTALL_QML') /
                       'com' / 'github' / 'uim')
kde5_applet_moc = qt5_module.compile_moc(
  headers: ['plugin.h', 'uim-socket.h'],
  dependencies: qt5_quick)
# qmldir loads this as uim-qtquick-plugin.
shared_module('uim-qtquick-plugin',
              'plugin.cpp',
              'uim-socket.cpp',
              kde5_applet_moc,
              dependencies: qt5_quick,
              include_directories: uim_include_directories,
              install: true,
              install_dir: kde5_applet_qml_dir,
              link_with: [libuim, libuim_scm])
install_data('qmldir', install_dir: kde5_applet_qml_dir)
