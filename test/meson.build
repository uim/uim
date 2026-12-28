test_environment = uim_build_tree_env + {'LIBUIM_VANILLA': '1'}
# [test, should_fail]
foreach definition : [
  ['test-action.scm', false],
  ['test-anthy.scm', false],
  ['test-custom-rt.scm', false],
  ['test-custom.scm', false],
  ['test-fail.scm', true],
  ['test-fileio.scm', false],
  ['test-hangul.scm', false],
  ['test-iconv.scm', false],
  ['test-japanese.scm', false],
  ['test-im.scm', false],
  ['test-lazy-load.scm', false],
  ['test-light-record.scm', false],
  ['test-plugin.scm', false],
  ['test-skk-custom.scm', false],
  ['test-template.scm', false],
  ['test-ustr.scm', false],
  ['test-wlos.scm', false],
  ['i18n/test-base.scm', false],
  ['i18n/test-language.scm', false],
  ['key/test-base.scm', false],
  ['key/test-predicate.scm', false],
  ['key/test-translator.scm', false],
  ['util/test-character-conversion.scm', false],
  ['util/test-character-predicate.scm', false],
  ['util/test-list.scm', false],
  ['util/test-misc.scm', false],
  ['util/test-r5rs.scm', false],
  ['util/test-record.scm', false],
  ['util/test-rk.scm', false],
  ['util/test-srfi.scm', false],
  ['util/test-string.scm', false],
  ['util/test-uim.scm', false],
]
  # uim-sh loads absolute paths only.
  test(definition[0],
       programs['uim-sh'],
       args: [meson.current_source_dir() / definition[0]],
       env: test_environment,
       should_fail: definition[1],
       suite: 'uim')
endforeach

# Input methods driven through libuim by Ruby. Fake servers stand in for
# the services they use, so they run without the network.
im_driver = executable('im-driver',
                       'im' / 'im-driver.c',
                       include_directories: uim_include_directories,
                       link_with: [libuim_scm, libuim])
# Ruby is required only when the tests are enabled explicitly.
ruby = find_program('ruby',
                    disabler: true,
                    required: get_option('tests').enabled())
im_test_env = uim_build_tree_env + {
  'IM_DRIVER': im_driver.full_path(),
  # ~/.uim and the user's customizations stay out of the test.
  'LIBUIM_VANILLA': '2',
}
im_test_depends = [im_driver]
if mingw_cc.found()
  # The tests of wineime run the bridge on Wine when
  # WINEIME_TEST_WINEPREFIX is a Wine prefix with an IME.
  im_test_env += {'WINEIME_BRIDGE': wineime_bridge.full_path()}
  im_test_depends += [wineime_bridge]
endif
if rime.found()
  # The tests of Rime use the schemas that are installed.
  im_test_env += {
    'RIME_SHARED_DATA_DIR': rime.get_variable(pkgconfig: 'pkgdatadir'),
  }
endif
# Each test starts im-driver, which takes time, so the tests are split
# into parts that run in parallel. They have the same name so that
# "meson test im" runs all of them. Meson limits the number of parts
# running at once to the number of CPUs by default.
im_test_shards = 16
foreach i : range(1, im_test_shards + 1)
  test('im',
       ruby,
       args: [files('im' / 'run.rb')],
       depends: im_test_depends,
       env: im_test_env + {
         'IM_TEST_SHARD': '@0@/@1@'.format(i, im_test_shards),
       },
       timeout: 600,
       suite: 'uim')
endforeach
