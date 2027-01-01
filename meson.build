project('uim',
        'c',
        version: '2.0.2',
        license: 'BSD-3-Clause',
        # They are installed into licensedir with these paths.
        license_files: [
          'COPYING',
          'pixmaps/COPYING.BSDL',
          'pixmaps/COPYING.Karukan',
          'pixmaps/COPYING.LGPL',
          'pixmaps/COPYING.Mozc',
          'pixmaps/COPYING.Rime',
        ],
        default_options: [
          # -O2 -g
          'buildtype=debugoptimized',
          # Disable assertions as configure does. They make key input
          # slow.
          'b_ndebug=true',
          # The bundled libgcroots is linked into libuim-scm as
          # configure does, so that uim needs no shared library of its
          # own for it.
          'libgcroots:default_library=static',
          # Meson doesn't install the license files by default. This
          # is docdir of configure.
          'licensedir=share/doc/uim',
        ],
        # license_files needs 1.1.0.
        meson_version: '>=1.1.0')

fs = import('fs')

cc = meson.get_compiler('c')

version_components = meson.project_version().split('.')
package_bugreport = 'https://github.com/uim/uim/issues'

prefix = get_option('prefix')
datadir = get_option('datadir')
# Meson has no option for this. The documents are installed into here
# with their paths in the source as the license files are.
docdir = datadir / 'doc' / meson.project_name()
includedir = get_option('includedir')
libdir = get_option('libdir')
libexecdir = get_option('libexecdir')
localedir = get_option('localedir')
pkgdatadir = datadir / meson.project_name()
# installed-modules.scm and loader.scm are placed here.
# uim-module-manager updates them after the installation, so they
# aren't in datadir by default.
module_registry_dir = get_option('module_registry_dir')
if module_registry_dir == ''
  module_registry_dir = (get_option('localstatedir') /
                         'lib' /
                         meson.project_name())
endif
pkglibdir = libdir / meson.project_name()
uimplugindir = pkglibdir / 'plugin'
uim_pixmapsdir = pkgdatadir / 'pixmaps'

# Workaround for NetBSD-i386-9.1 with gcc-7.5.0 and -O2.
# See also: https://github.com/uim/uim/issues/140#issuecomment-752380919
add_project_arguments(
  cc.get_supported_arguments('-fno-inline-small-functions'),
  language: 'c')


#
# Dependencies
#

dl = dependency('dl', required: false)
socket = cc.find_library('socket', required: false)
iconv = dependency('iconv')
intl = dependency('intl', required: false)
# For inet_aton(3) used by the SKK plugin.
net_libraries = []
if not cc.has_function('inet_aton')
  net_libraries += [cc.find_library('resolv', required: false)]
endif

# Anthy (EUC-JP) and Anthy (UTF-8). anthy.pc of 8622 or later, or
# Debian's that is older than 1000, can handle UTF-8.
anthy_utf8_capable_versions = ['>=8622', '<1000']
anthy = dependency('anthy', required: get_option('anthy'))
anthy_utf8_capable = false
if anthy.found()
  foreach version : anthy_utf8_capable_versions
    if anthy.version().version_compare(version)
      anthy_utf8_capable = true
    endif
  endforeach
endif
anthy_utf8 = dependency('', required: false)
if not get_option('anthy_utf8').disabled()
  anthy_utf8 = dependency('anthy-unicode', required: false)
  foreach version : anthy_utf8_capable_versions
    if not anthy_utf8.found()
      anthy_utf8 = dependency('anthy', required: false, version: version)
    endif
  endforeach
  if get_option('anthy_utf8').enabled() and not anthy_utf8.found()
    error('Anthy that can handle UTF-8 is needed for anthy_utf8')
  endif
  if anthy_utf8.found()
    anthy_utf8_capable = true
  endif
endif
# Anthy and Anthy (UTF-8) share one plugin. libanthy that can handle
# UTF-8 is preferred.
anthy_plugin = anthy_utf8.found() ? anthy_utf8 : anthy

curses = dependency('curses', required: get_option('fep'))
libvterm = dependency('vterm', required: get_option('libvterm'))

x11 = dependency('x11', method: 'pkg-config', required: get_option('x11'))
have_xkb = x11.found() and cc.has_header('X11/XKBlib.h', dependencies: x11)

xim_option = get_option('xim').require(x11.found(),
                                       error_message: 'X11 is needed')
xext = dependency('xext', required: xim_option)
build_xim = (xext.found() and
             add_languages('cpp', native: false, required: xim_option))
xft = dependency('xft', required: false)

# The immodule uses X11 for the Compose file and key handling.
gtk3 = dependency('gtk+-3.0',
                  required: get_option('gtk3').require(
                    x11.found(), error_message: 'X11 is needed'))
gtk4 = dependency('gtk4', required: get_option('gtk4'))

# The immodule uses X11 for the Compose file and key handling as the
# one for GTK 3 does. It also uses QX11Info of X11Extras for the display.
qt5_option = get_option('qt5').require(x11.found(),
                                       error_message: 'X11 is needed')
# The private headers are for QPlatformInputContext. Only qmake knows
# where Qt loads its plugins from.
qt5 = dependency('qt5',
                 method: 'config-tool',
                 modules: ['Core', 'Gui', 'Widgets', 'X11Extras'],
                 private_headers: true,
                 required: qt5_option)
build_qt5 = (qt5.found() and
             add_languages('cpp', native: false, required: qt5_option))
if build_qt5
  # private_headers only adds the include directories of the private
  # headers. It doesn't check that they exist: they are in a separated
  # package such as qtbase5-private-dev on Debian.
  build_qt5 = meson.get_compiler('cpp').has_header(
    'qpa/qplatforminputcontextplugin_p.h',
    dependencies: qt5,
    required: qt5_option)
endif

# The widget for KDE Plasma 5 is a QML package with a Qt Quick plugin
# of Qt 5.
kde5_applet_option = get_option('kde5_applet').require(
  build_qt5,
  error_message: 'Qt 5 is needed')
qt5_quick = dependency('qt5',
                       method: 'config-tool',
                       modules: ['Core', 'Gui', 'Qml', 'Quick'],
                       required: kde5_applet_option)
build_kde5_applet = qt5_quick.found()

# The immodule uses X11 for the Compose file and key handling as the
# one for GTK 3 does. Qt older than 6.4 needs Qt5Compat, which isn't
# supported here.
qt6_option = get_option('qt6').require(x11.found(),
                                       error_message: 'X11 is needed')
# The private headers are for QPlatformInputContext. Only qmake knows
# where Qt loads its plugins from.
qt6 = dependency('qt6',
                 method: 'config-tool',
                 modules: ['Core', 'Gui', 'Widgets'],
                 private_headers: true,
                 required: qt6_option,
                 version: '>=6.4.0')
build_qt6 = (qt6.found() and
             add_languages('cpp', native: false, required: qt6_option))
if build_qt6
  # private_headers only adds the include directories of the private
  # headers. It doesn't check that they exist: they are in a separated
  # package such as qt6-base-private-dev on Debian.
  build_qt6 = meson.get_compiler('cpp').has_header(
    'qpa/qplatforminputcontextplugin_p.h',
    dependencies: qt6,
    required: qt6_option)
endif

# TQt is the Qt 3 maintained by the Trinity Desktop Environment. The
# immodule uses X11 for the Compose file and key handling as the one for
# GTK 3 does.
tqt_option = get_option('tqt').require(x11.found(),
                                       error_message: 'X11 is needed')
tqt = dependency('tqt', required: tqt_option)
build_tqt = (tqt.found() and
             add_languages('cpp', native: false, required: tqt_option))
if build_tqt
  # Only tqt-mt knows where TQt loads its plugins from.
  tqt_mt = dependency('tqt-mt', required: tqt_option)
  tqmoc = find_program(tqt.get_variable(pkgconfig: 'moc_executable'),
                       required: tqt_option)
  build_tqt = tqt_mt.found() and tqmoc.found()
endif
if build_tqt
  # TDE is usually in /opt/trinity as Autotools assumes.
  tde_dir = fs.is_dir('/opt/trinity') ? '/opt/trinity' : prefix
  tde_config = find_program('tde-config',
                            dirs: [tde_dir / 'bin'],
                            required: false)
endif
# The applet for the TDE panel uses the headers and the libraries of
# TDE in the directories that tde-config knows.
tde_applet_option = get_option('tde_applet').require(
  build_tqt,
  error_message: 'TQt is needed')
build_tde_applet = false
if build_tqt and tde_applet_option.allowed()
  tde_applet_option = tde_applet_option.require(
    tde_config.found(),
    error_message: 'tde-config is needed')
endif
if build_tqt and tde_applet_option.allowed()
  tde_install_dirs = {}
  tde_install_dirs_found = true
  foreach type : ['include', 'lib', 'data']
    tde_install_dir = run_command(tde_config,
                                  '--expandvars', '--install', type,
                                  check: false)
    if tde_install_dir.returncode() == 0
      tde_install_dirs += {type: tde_install_dir.stdout().strip()}
    endif
    if tde_install_dirs.get(type, '') == ''
      tde_install_dirs_found = false
    endif
  endforeach
  tde_applet_option = tde_applet_option.require(
    tde_install_dirs_found,
    error_message: 'tde-config doesn\'t know the directories of TDE')
endif
if build_tqt and tde_applet_option.allowed()
  tde_cpp = meson.get_compiler('cpp')
  tde_libraries = []
  foreach name : ['tdeui', 'tdecore']
    tde_libraries += tde_cpp.find_library(name,
                                          dirs: [tde_install_dirs['lib']],
                                          required: tde_applet_option)
  endforeach
  tde = declare_dependency(
    compile_args: ['-I' + tde_install_dirs['include']],
    dependencies: tde_libraries)
  build_tde_applet = (tde_libraries[0].found() and
                      tde_libraries[1].found() and
                      tde_cpp.has_header('kpanelapplet.h',
                                         dependencies: [tqt, tde],
                                         required: tde_applet_option))
endif

ibus = dependency('ibus-1.0', version: '>=1.5.0', required: get_option('ibus'))

gio = dependency('gio-2.0', required: get_option('sni'))

wayland_protocols = dependency('wayland-protocols',
                               version: '>=1.5',
                               required: get_option('wayland'))
wayland_scanner = dependency('wayland-scanner',
                             native: true,
                             required: get_option('wayland'))
build_wayland = wayland_protocols.found() and wayland_scanner.found()
wayland_dependencies = []
foreach definition : [
  ['wayland-client', ['>=1.15']],
  ['xkbcommon', []],
  ['cairo', []],
  ['pangocairo', []],
  ['gio-2.0', []],
]
  wayland_dependency = dependency(definition[0],
                                  version: definition[1],
                                  required: get_option('wayland'))
  wayland_dependencies += [wayland_dependency]
  build_wayland = build_wayland and wayland_dependency.found()
endforeach
# Newer protocols are used only when wayland-protocols has them.
have_wayland_fractional_scale = (
  build_wayland and
  wayland_protocols.version().version_compare('>=1.31'))
have_wayland_cursor_shape = (
  build_wayland and
  wayland_protocols.version().version_compare('>=1.32'))

build_pref = get_option('pref').require(
  gtk3.found(), error_message: 'GTK 3 is needed').allowed()

# The dictionary utility uses Anthy (EUC-JP) if available as Autotools
# does.
dict_option = get_option('dict').require(gtk3.found(),
                                         error_message: 'GTK 3 is needed')
dict_anthy = anthy.found() ? anthy : anthy_utf8
dict_canna = cc.find_library('canna',
                             has_headers: ['canna/RK.h'],
                             required: false)
build_dict = dict_option.require(
  dict_anthy.found() or dict_canna.found(),
  error_message: 'Anthy or Canna is needed').allowed()

rime = dependency('rime', required: get_option('rime'))
m17nlib = dependency('m17n-shell',
                     required: get_option('m17nlib'),
                     version: '>=1.3.1')

# uim-mozc-helper talks to mozc_server with the protocol buffers
# generated from mozc/.
protobuf = dependency('protobuf',
                      version: '>=3.0.0',
                      required: get_option('mozc'))
protoc = find_program('protoc', native: true, required: get_option('mozc'))
build_mozc = (protobuf.found() and protoc.found() and
              add_languages('cpp', native: false,
                            required: get_option('mozc')))

# SigScheme is compiled into libuim-scm as a single translation unit
# with uim-scm-sigscheme.c. See uim/uim-scm-sigscheme.c.
sigscheme_combined = dependency('sigscheme-combined',
                                fallback: 'sigscheme',
                                default_options: [
                                  'conf=uim',
                                  'libsscm=false',
                                  'master_pkg=uim',
                                  'shell=false',
                                ])


#
# config.h
#

config_data = configuration_data()
config_data.set_quoted('PACKAGE', meson.project_name())
config_data.set_quoted('PACKAGE_BUGREPORT', package_bugreport)
config_data.set_quoted('PACKAGE_NAME', meson.project_name())
config_data.set_quoted('PACKAGE_STRING',
                       '@0@ @1@'.format(meson.project_name(),
                                        meson.project_version()))
config_data.set_quoted('PACKAGE_TARNAME', meson.project_name())
config_data.set_quoted('PACKAGE_URL', '')
config_data.set_quoted('PACKAGE_VERSION', meson.project_version())
config_data.set_quoted('VERSION', meson.project_version())
config_data.set('_GNU_SOURCE', 1)
config_data.set('STDC_HEADERS', 1)
config_data.set('HAVE_WAYLAND_FRACTIONAL_SCALE',
                have_wayland_fractional_scale ? 1 : false)
config_data.set('HAVE_WAYLAND_CURSOR_SHAPE',
                have_wayland_cursor_shape ? 1 : false)

foreach header : [
  'alloca.h',
  'assert.h',
  'ctype.h',
  'curses.h',
  'dlfcn.h',
  'errno.h',
  'fcntl.h',
  'getopt.h',
  'inttypes.h',
  'libutil.h',
  'locale.h',
  'ncurses/term.h',
  'netdb.h',
  'poll.h',
  'pty.h',
  'pwd.h',
  'signal.h',
  'stdarg.h',
  'stdint.h',
  'stdio.h',
  'stdlib.h',
  'string.h',
  'strings.h',
  'stropts.h',
  'sys/inttypes.h',
  'sys/ioctl.h',
  'sys/param.h',
  'sys/poll.h',
  'sys/select.h',
  'sys/socket.h',
  'sys/stat.h',
  'sys/termios.h',
  'sys/time.h',
  'sys/types.h',
  'sys/un.h',
  'sysexits.h',
  'term.h',
  'termios.h',
  'unistd.h',
  'util.h',
  'utmp.h',
  'wchar.h',
]
  if cc.has_header(header)
    config_data.set('HAVE_' + header.underscorify().to_upper(), 1)
  endif
endforeach

foreach function : [
  'alloca',
  'asprintf',
  'cfmakeraw',
  'chmod',
  'daemon',
  'execv',
  'execvp',
  'fork',
  'freeaddrinfo',
  'getaddrinfo',
  'getnameinfo',
  'getpeereid',
  'getpid',
  'isascii',
  'issetugid',
  'mkdir',
  'mmap',
  'poll',
  'pselect',
  'setenv',
  'snprintf',
  'stat',
  'strdup',
  'strlcat',
  'strlcpy',
  'strsep',
  'strtoll',
  'strtonum',
  'unsetenv',
  'vasprintf',
  'vfork',
  'vsnprintf',
  'wcswidth',
]
  if cc.has_function(function)
    config_data.set('HAVE_' + function.to_upper(), 1)
  endif
endforeach
if cc.has_function('dlfunc', dependencies: dl)
  config_data.set('HAVE_DLFUNC', 1)
endif
if cc.has_function('realloc')
  config_data.set('HAVE_REALLOC', 1)
endif
# forkpty() is in libutil on some systems.
forkpty_dependencies = []
if cc.has_function('forkpty')
  config_data.set('HAVE_FORKPTY', 1)
else
  util = cc.find_library('util', required: false)
  if cc.has_function('forkpty', dependencies: util)
    config_data.set('HAVE_FORKPTY', 1)
    forkpty_dependencies += [util]
  endif
endif

if libvterm.found()
  config_data.set('HAVE_LIBVTERM', 1)
endif

sigsetjmp_code = '''
#include <setjmp.h>

int
main(void)
{
  sigjmp_buf env;
  while (!sigsetjmp(env, 1))
    siglongjmp(env, 1);
  return 0;
}
'''
if cc.links(sigsetjmp_code, name: 'sigsetjmp')
  config_data.set('HAVE_SIGSETJMP', 1)
endif

foreach type : [
  'intmax_t',
  'intptr_t',
  'uintmax_t',
  'uintptr_t',
]
  if cc.has_type(type, prefix: '#include <stdint.h>')
    config_data.set('HAVE_' + type.to_upper(), 1)
  endif
endforeach
foreach type : ['sig_atomic_t', 'sig_t']
  if cc.has_type(type, prefix: '#include <signal.h>')
    config_data.set('HAVE_' + type.to_upper(), 1)
  endif
endforeach
config_data.set('RETSIGTYPE', 'void')
if cc.has_type('long long int')
  config_data.set('HAVE_LONG_LONG_INT', 1)
endif
if cc.has_type('unsigned long long int')
  config_data.set('HAVE_UNSIGNED_LONG_LONG_INT', 1)
endif

socket_prefix = '''
#include <sys/types.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <netdb.h>
'''
foreach type : [
  'struct addrinfo',
  'struct cmsgcred',
  'struct in6_addr',
  'struct sockaddr_in6',
  'struct sockaddr_storage',
  'struct sockcred',
]
  if cc.has_type(type, prefix: socket_prefix)
    config_data.set('HAVE_' + type.underscorify().to_upper(), 1)
  endif
endforeach

# IRIX has a const char return value for gai_strerror()
if cc.has_function('gai_strerror', prefix: socket_prefix)
  config_data.set('HAVE_GAI_STRERROR', 1)
  const_gai_strerror_code = socket_prefix + '''
const char *gai_strerror(int);

int
main(void)
{
  char *str;
  str = gai_strerror(0);
  return str != 0;
}
'''
  if cc.compiles(const_gai_strerror_code, name: 'const gai_strerror()')
    config_data.set('HAVE_CONST_GAI_STRERROR_PROTO', 1)
  endif
endif

if config_data.has('HAVE_SNPRINTF') and not meson.is_cross_build()
  broken_snprintf_code = '''
#include <stdio.h>

int
main(void)
{
  char b[5];
  snprintf(b, 5, "123456789");
  return b[4] != '\0';
}
'''
  if cc.run(broken_snprintf_code, name: 'snprintf terminates').returncode() != 0
    config_data.set('BROKEN_SNPRINTF', 1)
  endif
endif
snprintf_const_code = '''
#include <stdio.h>

int snprintf(char *a, size_t b, const char *c, ...) { return 0; }

int
main(void)
{
  snprintf(0, 0, 0);
  return 0;
}
'''
if cc.compiles(snprintf_const_code, name: 'snprintf() with const char *fmt')
  config_data.set('SNPRINTF_CONST', 'const')
else
  config_data.set('SNPRINTF_CONST', '/* not const */')
endif

langinfo_codeset_code = '''
#include <langinfo.h>

int
main(void)
{
  char *cs = nl_langinfo(CODESET);
  return !cs;
}
'''
if cc.links(langinfo_codeset_code, name: 'nl_langinfo(CODESET)')
  config_data.set('HAVE_LANGINFO_CODESET', 1)
endif

config_data.set('HAVE_ICONV', 1)
iconv_const_code = '''
#include <stdlib.h>
#include <iconv.h>

size_t iconv(iconv_t cd, char **inbuf, size_t *inbytesleft,
             char **outbuf, size_t *outbytesleft);

int
main(void)
{
  return 0;
}
'''
if cc.compiles(iconv_const_code, dependencies: iconv, name: 'non-const iconv()')
  config_data.set('ICONV_CONST', '')
else
  config_data.set('ICONV_CONST', 'const')
endif

config_data.set_quoted('GETTEXT_PACKAGE', meson.project_name())
if intl.found()
  config_data.set('ENABLE_NLS', 1)
  config_data.set('HAVE_GETTEXT', 1)
  config_data.set('HAVE_DCGETTEXT', 1)
endif

config_data.set_quoted('LIBDIR', prefix / libdir)
config_data.set_quoted('DATADIR', prefix / datadir)
config_data.set_quoted('UIM_LIBEXECDIR', prefix / libexecdir)
config_data.set_quoted('LOCALEDIR', prefix / localedir)
config_data.set_quoted('GNOMELOCALEDIR', prefix / localedir)
config_data.set_quoted('GNOME3LOCALEDIR', prefix / localedir)
config_data.set_quoted('UIM_PIXMAPSDIR', prefix / uim_pixmapsdir)
if build_tqt
  # The toolbar of TQt uses the icons of Crystal SVG in this.
  tde_icon_dir = ''
  if tde_config.found()
    tde_icon_dir = run_command(tde_config,
                               '--expandvars', '--install', 'icon',
                               check: false).stdout().strip()
  endif
  if tde_icon_dir == ''
    tde_icon_dir = tde_dir / 'share' / 'icons'
  endif
  config_data.set_quoted('TDE_ICONDIR', tde_icon_dir)
endif

if anthy_utf8_capable
  config_data.set('LIBANTHY_UTF8_CAPABLE', 1)
endif

if rime.found()
  # The schemas of Rime are here.
  config_data.set_quoted('RIME_SHARED_DATA_DIR',
                         rime.get_variable(pkgconfig: 'pkgdatadir'))
endif

if have_xkb
  config_data.set('HAVE_XKB', 1)
endif
# For the Compose file.
if x11.found()
  config_data.set_quoted('XLIB_DIR',
                         x11.get_variable(pkgconfig: 'prefix') / 'share')
endif
if build_xim and xft.found()
  config_data.set('WITH_XFT', 1)
  config_data.set('HAVE_XFT_UTF8_STRING', 1)
endif

# longjmp-based error handlings
config_data.set('UIM_USE_ERROR_GUARD', 1)
if get_option('notify')
  config_data.set('UIM_USE_NOTIFY_PLUGINS', 1)
endif


# The environment variables to run uim in the build tree.
uim_build_tree_env = {
  'LIBUIM_PLUGIN_LIB_DIR': meson.project_build_root() / 'uim',
  'LIBUIM_SCM_FILES': (meson.project_build_root() / 'scm' + ':' +
                       meson.project_source_root() / 'scm'),
  'LIBUIM_SYSTEM_SCM_FILES': (meson.project_source_root() /
                              'subprojects' / 'sigscheme' / 'lib'),
}

subdir('replace')
subdir('uim')
subdir('scm')
subdir('wineime')
if get_option('notify')
  subdir('notify')
endif
if get_option('tests').allowed()
  subdir('test')
  # The tests in the "lint" suite check the code, not what it does. They
  # may fail with newer tools such as a newer compiler, so they are run
  # only with "meson test --suite lint".
  add_test_setup('default', exclude_suites: ['lint'], is_default: true)
endif
install_data('NEWS.md', 'README.md', install_dir: docdir, install_tag: 'doc')
subdir('doc')
subdir('pixmaps')
subdir('byeoru-data')
subdir('examples')
if get_option('emacs').allowed()
  subdir('emacs')
endif
if curses.found()
  subdir('fep')
endif
if build_xim
  subdir('xim')
endif
if gtk3.found()
  subdir('gtk3')
endif
if gtk4.found()
  subdir('gtk4')
endif
if ibus.found()
  subdir('ibus')
endif
if build_qt5 or build_qt6 or build_tqt
  # The character palettes of Qt and TQt use bushu.t.
  subdir('data')
endif
if build_qt5
  subdir('qt5')
endif
if build_qt6
  subdir('qt6')
endif
if build_tqt
  subdir('tqt')
endif
if build_mozc
  subdir('mozc')
endif
if gio.found()
  subdir('sni')
endif
if build_wayland
  subdir('wayland')
endif
if intl.found()
  subdir('po')
endif

# uim.desktop launches uim-pref of the default toolkit. The order is
# the same as --enable-default-toolkit=auto of Autotools.
if build_pref
  default_pref_toolkit = 'gtk3'
elif build_qt6
  default_pref_toolkit = 'qt6'
elif build_qt5
  default_pref_toolkit = 'qt5'
elif build_tqt
  default_pref_toolkit = 'tqt'
else
  default_pref_toolkit = ''
endif
if default_pref_toolkit != ''
  uim_desktop_in = configure_file(
    input: 'uim.desktop.in.in',
    output: 'uim.desktop.in',
    configuration: {
      'default_toolkit': default_pref_toolkit,
      'uim_pixmapsdir': prefix / uim_pixmapsdir,
    })
  msgfmt = find_program('msgfmt', required: false)
  if intl.found() and msgfmt.found()
    import('i18n').merge_file(input: uim_desktop_in,
                              output: 'uim.desktop',
                              type: 'desktop',
                              po_dir: 'po',
                              install: true,
                              install_dir: datadir / 'applications')
  else
    configure_file(input: uim_desktop_in,
                   output: 'uim.desktop',
                   copy: true,
                   install_dir: datadir / 'applications')
  endif
endif

pkgconfig = import('pkgconfig')
pkgconfig.generate(libraries: [libuim_scm, libuim],
                   name: meson.project_name(),
                   description: 'multilingual input method library',
                   subdirs: meson.project_name(),
                   variables: [
                     'uim_datadir=${prefix}' / pkgdatadir,
                     'uim_scmdir=${prefix}' / pkgdatadir,
                   ])

summary({
          'Canna': get_option('canna'),
          'Dict': build_dict,
          'Emacs': get_option('emacs').allowed(),
          'FEP': curses.found(),
          'GTK 3': gtk3.found(),
          'GTK 4': gtk4.found(),
          'IBus': ibus.found(),
          'KDE 5 applet': build_kde5_applet,
          'libvterm': libvterm.found(),
          'Mozc': build_mozc,
          'NLS': intl.found(),
          'Notify': get_option('notify'),
          'Pref': build_pref,
          'Qt 5': build_qt5,
          'Qt 6': build_qt6,
          'TQt': build_tqt,
          'TDE applet': build_tde_applet,
          'SKK': get_option('skk'),
          'SNI': gio.found(),
          'Wayland': build_wayland,
          'wineime': mingw_cc.found(),
          'XIM': build_xim,
        },
        section: 'Features')
summary(optional_plugins, section: 'Plugins')
if get_option('notify')
  summary(optional_notify_plugins, section: 'Notify plugins')
endif
