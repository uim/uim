qt6_module = import('qt6')

qt6_plugins_dir = qt6.get_variable(configtool: 'QT_INSTALL_PLUGINS')

# qt/ has the sources shared with Qt 5.
qt6_include_directories = [
  uim_include_directories,
  include_directories('..' / 'qt'),
  include_directories('..' / 'qt' / 'candwin'),
  include_directories('..' / 'qt' / 'immodule'),
  include_directories('..' / 'qt5' / 'immodule'),
]
qt6_link_with = [libuim_x_util, libuim, libuim_scm, libreplace]
# Qt 6 needs C++17.
qt6_override_options = ['cpp_std=c++17']

subdir('candwin')
subdir('chardict')
subdir('immodule')
subdir('pref')
subdir('switcher')
subdir('toolbar')
