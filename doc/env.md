# Environment variables for uim

libuim accepts some environment variables mainly for debugging purpose.

uim ignores `LIBUIM_SCM_FILES`, `LIBUIM_SYSTEM_SCM_FILES`,
`LIBUIM_PLUGIN_LIB_DIR` and `LIBUIM_VERBOSE` in setuid or setgid
programs. It doesn't read the user customization file in them.

## LIBUIM_USER_SCM_FILE

This variable takes a file path as a value. If this variable is
defined, uim reads the file as user customization file instead of
~/.uim.

## LIBUIM_SCM_FILES

This variable takes a colon-separated list of directories. If this
variable is defined, uim searches .scm files in the directories
instead of the default ones. So they must include the directory that
has installed-modules.scm and loader.scm when it differs from the
directory of the other .scm files. See also doc/packaging.md.

## LIBUIM_SYSTEM_SCM_FILES

This variable takes a directory path as a value. If this variable is
defined, uim uses it instead of the default directory of .scm files
provided by underlying Scheme interpreter (i.e. SigScheme libraries).

## LIBUIM_PLUGIN_LIB_DIR

This variable takes a directory path as a value. If this variable is
defined, uim adds the value to the search path of plugin files.
uim searches it first.

## LIBUIM_VERBOSE

This variable takes a non-negative integer as a value. It's the
verbose level that controls the debug messages of the Scheme
interpreter. Each level shows the following messages in addition to
the ones of the lower levels. The default is 2.

- 0 : nothing
- 1 : error messages
- 2 : backtraces of errors
- 3 : file loading
- 4 : garbage collection
- 5 : parsed expressions

## LIBUIM_VANILLA

This variable takes an integer value. uim changes its behavior as
follows if variable is defined.

- LIBUIM_VANILLA=2 : vanilla + toppings

  Disable ~/.uim, user customs and lazy loading, but enable loading
  modules.

- LIBUIM_VANILLA=1 : pure vanilla

  Disable ~/.uim, user customs, lazy loading, loading modules.

- undefined : fully flavored

  Enable ~/.uim, user customs, lazy loading if required, and loading
  modules.

## LIBUIM_ENABLE_EMERGENCY_KEY

If this variable is set to 1, the 'emergency key' to toggle these 2
modes is enabled.

- Normal mode

  Key inputs are processed by uim.

- Emergency mode

  Key inputs are bypassed to application without being processed by uim.

The emergency key is currently hardcoded to `"<Shift>backspace"`.

## UIM_IM_ENGINE

This obsolete variable takes an input method name as a value. The
specified IM is selected as default IM. This variable is purely
provided for debugging purpose and takes effect if and only if
libuim is built with `--enable-debug` of `configure`. Meson has no
option for it. The term 'IM engine' is not appropriate for current uim
design.

## UIM_DISABLE_NOTIFY

If this variable is defined, uim doesn't load the notification agent
plugins, such as libnotify, and writes the notifications to stderr.
The build uses it to register the input methods without them.
