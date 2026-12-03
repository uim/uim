# The headers that have TQ_OBJECT. Each source includes its .moc.
tqt_immodule_moc = tqt_moc_generator.process(
  'candidatewindow.h',
  'qhelpermanager.h',
  'quiminputcontext.h',
  'quiminputcontext_with_slave.h',
  'qtextutil.h',
  'subwindow.h')
shared_module('quiminputcontextplugin',
              'candidatewindow.cpp',
              'plugin.cpp',
              'qhelpermanager.cpp',
              'qtextutil.cpp',
              'quiminfomanager.cpp',
              'quiminputcontext.cpp',
              'quiminputcontext_compose.cpp',
              'quiminputcontext_with_slave.cpp',
              'subwindow.cpp',
              tqt_immodule_moc,
              dependencies: [tqt, x11],
              include_directories: tqt_include_directories,
              install: true,
              install_dir: tqt_plugins_dir / 'inputmethods',
              link_with: [tqt_link_with, libuim_x_util, libuim_counted_init])
