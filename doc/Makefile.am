EXTRA_DIST = \
	README.md \
	action.md \
	compatibility.md \
	custom.md \
	dot-uim.md \
	env.md \
	helper-candwin.md \
	helper-protocol.md \
	input-method.md \
	karukan.md \
	key.md \
	packaging.md \
	plugin.md \
	rime.md \
	skk-utf8-migration-guide-ja.md \
	skk-utf8-migration-guide.md \
	meson.build \
	test.md \
	tutcode-utf8-migration-guide-ja.md \
	tutcode-utf8-migration-guide.md \
	uim-custom-cli.md \
	uim-im-switcher-cli.md \
	uim-scm.md \
	uim-sh.md \
	uim-sni.md \
	uim-wayland.md

# The documents are installed into docdir with their paths in the
# source as Meson does.
docdocdir = $(docdir)/doc
docdoc_DATA = \
	README.md \
	action.md \
	compatibility.md \
	custom.md \
	dot-uim.md \
	env.md \
	helper-protocol.md \
	input-method.md \
	karukan.md \
	key.md \
	packaging.md \
	plugin.md \
	test.md \
	tutcode-utf8-migration-guide-ja.md \
	tutcode-utf8-migration-guide.md \
	uim-custom-cli.md \
	uim-im-switcher-cli.md \
	uim-scm.md \
	uim-sh.md
# The documents of the optional components are installed only with
# them. uim-sni.md isn't installed because configure doesn't build
# uim-sni.
if SKK
docdoc_DATA += \
	skk-utf8-migration-guide-ja.md \
	skk-utf8-migration-guide.md
endif
if WAYLAND
docdoc_DATA += uim-wayland.md
endif
if XIM
docdoc_DATA += helper-candwin.md
endif
