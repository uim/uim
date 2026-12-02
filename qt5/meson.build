qt5_module = import('qt5')

qt5_plugins_dir = qt5.get_variable(configtool: 'QT_INSTALL_PLUGINS')

# The sources are shared with the ones for Qt 4 and Qt 6.
qt5_include_directories = [
  uim_include_directories,
  include_directories('..' / 'qt4'),
  include_directories('..' / 'qt4' / 'candwin'),
  include_directories('..' / 'qt4' / 'immodule'),
  include_directories('immodule'),
]
qt5_link_with = [libuim_x_util, libuim, libuim_scm, libreplace]

if build_kde5_applet
  subdir('applet')
endif
subdir('candwin')
subdir('chardict')
subdir('immodule')
subdir('pref')
subdir('switcher')
subdir('toolbar')
