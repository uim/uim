# The sources include config.h only when HAVE_CONFIG_H is defined as
# Autotools does.
xim_cpp_args = ['-DHAVE_CONFIG_H']
# uim-xim launches uim-candwin-* of the default toolkit. The order is
# the same as --enable-default-toolkit=auto of Autotools.
if gtk3.found()
  xim_cpp_args += ['-DUSE_GTK3_CANDWIN']
elif build_qt6
  xim_cpp_args += ['-DUSE_QT6_CANDWIN']
elif build_qt5
  xim_cpp_args += ['-DUSE_QT5_CANDWIN']
elif build_tqt
  xim_cpp_args += ['-DUSE_TQT_CANDWIN']
endif
executable('uim-xim',
           'canddisp.cpp',
           'compose.cpp',
           'connection.cpp',
           'convdisp.cpp',
           'helper.cpp',
           'locale.cpp',
           'main.cpp',
           'util.cpp',
           'ximic.cpp',
           'ximim.cpp',
           'ximpacket.cpp',
           'ximserver.cpp',
           'ximtrans.cpp',
           cpp_args: xim_cpp_args,
           dependencies: [x11, xext, xft],
           include_directories: uim_include_directories,
           install: true,
           link_with: [libuim_scm, libuim, libuim_x_util])
install_man('uim-xim.1')
install_data('README', install_dir: docdir / 'xim', install_tag: 'doc')
