scmdir = $(pkgdatadir)
# uim-module-manager updates $(GENERATED_SCM_FILES) after the installation.
moduleregistrydir = $(MODULE_REGISTRY_DIR)

MOSTLYCLEANFILES = $(GENERATED_SCM_FILES)
dist_scm_DATA = $(SCM_FILES)
moduleregistry_DATA = $(GENERATED_SCM_FILES)
GENERATED_SCM_FILES = installed-modules.scm loader.scm
SCM_FILES = plugin.scm im.scm im-custom.scm lazy-load.scm init.scm \
 im-switcher.scm \
 default.scm \
 util.scm deprecated-util.scm ichar.scm light-record.scm wlos.scm \
 ustr.scm i18n.scm iso-639-1.scm \
 key.scm action.scm load-action.scm \
 uim-sh.scm editline.scm custom.scm custom-rt.scm \
 uim-help.scm \
 direct.scm \
 rk.scm \
 generic.scm generic-custom.scm generic-key-custom.scm \
 generic-predict.scm predict-custom.scm \
 predict-look.scm predict-look-skk.scm predict-sqlite3.scm \
 predict-google-suggest.scm \
 pyload.scm py.scm pyunihan.scm pinyin-big5.scm \
 japanese.scm japanese-azik.scm japanese-kana.scm \
 japanese-act.scm japanese-kzik.scm japanese-custom.scm \
 japanese-utf8.scm japanese-azik-utf8.scm japanese-kana-utf8.scm \
 japanese-act-utf8.scm japanese-kzik-utf8.scm \
 anthy.scm anthy-custom.scm anthy-key-custom.scm \
 anthy-utf8.scm anthy-utf8-custom.scm \
 mozc.scm mozc-custom.scm mozc-key-custom.scm \
 karukan.scm karukan-custom.scm karukan-key-custom.scm \
 wineime.scm wineime-custom.scm wineime-key-custom.scm \
 rime.scm rime-custom.scm rime-key-custom.scm \
 canna.scm cannav3-socket.scm canna-custom.scm canna-key-custom.scm \
 skk.scm skk-editor.scm skk-custom.scm skk-key-custom.scm skk-dialog.scm \
 tcode.scm trycode.scm \
 tutcode.scm tutcode-custom.scm tutcode-key-custom.scm tutcode-bushu.scm \
 tutcode-bushudic.scm tutcode-rule.scm tutcode-kigoudic.scm \
 tutcode-editor.scm tutcode-dialog.scm tutcode-kigou-rule.scm \
 tutcode-rule-custom.scm \
 hangul.scm hangul2.scm hangul3.scm romaja.scm \
 byeoru.scm byeoru-symbols.scm \
 byeoru-custom.scm byeoru-key-custom.scm \
 viqr.scm \
 ipa-x-sampa.scm \
 latin.scm \
 elatin.scm elatin-rules.scm elatin-custom.scm \
 look.scm look-custom.scm \
 m17nlib.scm m17nlib-custom.scm \
 google-cgiapi-jp.scm google-cgiapi-jp-custom.scm google-cgiapi-jp-key-custom.scm \
 uim-module-manager.scm \
 fileio.scm socket.scm process.scm \
 openssl.scm \
 sqlite3.scm \
 lolevel.scm \
 input-parse.scm \
 http-client.scm \
 annotation.scm annotation-custom.scm annotation-dict.scm annotation-eb.scm \
 annotation-filter.scm annotation-osx-dcs.scm \
 xkb.scm \
 dynlib.scm \
 ct.scm \
 dict-socket.scm

EXTRA_DIST = meson.build

ETAGS_ARGS=$(SCM_FILES) $(GENERATED_SCM_FILES)

module_names =
if ANTHY_PLUGIN
  module_names += "anthy" "anthy-utf8"
endif
if CANNA
  module_names += "canna"
endif
if SKK
  module_names += "skk"
endif
if MOZC
  module_names += "mozc"
endif
#module_names += "tcode" "trycode"
module_names += "tutcode" "byeoru" "latin" "elatin"
if M17NLIB
  module_names += "m17nlib"
endif
# less preferable IMs
module_names += "pyload" "viqr" "ipa-x-sampa"  "look"
#"hangul"
# IMs using a server that may not be installed
module_names += "karukan" "wineime"
if RIME
  module_names += "rime"
endif
# web based IMs
  module_names += "google-cgiapi-jp"

UIM_MODULE_MANAGER = $(top_builddir)/uim/uim-module-manager
UIM_MODULE_MANAGER_ENV = \
        LIBUIM_SYSTEM_SCM_FILES=$(abs_top_srcdir)/subprojects/sigscheme/lib \
        LIBUIM_SCM_FILES=$(abs_srcdir) \
        LIBUIM_PLUGIN_LIB_DIR=$(abs_top_builddir)/uim/.libs \
        UIM_DISABLE_NOTIFY=1

loader.scm: installed-modules.scm

# The module list depends on configure options in Makefile.
installed-modules.scm: $(SCM_FILES) Makefile
	$(MAKE) $(AM_MAKEFLAGS) -C $(top_builddir)/uim uim-module-manager && \
	rm -f installed-modules.scm loader.scm && \
	$(UIM_MODULE_MANAGER_ENV) $(UIM_MODULE_MANAGER) \
	    --path $(top_builddir)/scm --register $(module_names)
