tquic = find_program(tqt.get_variable(pkgconfig: 'uic_executable'))

# tquic generates the forms from the .ui files. Their headers have
# TQ_OBJECT, so they're compiled with their moc outputs.
tqt_pref_forms = []
foreach form : ['keyeditformbase', 'olisteditformbase']
  form_header = custom_target(form + '.h',
                              input: form + '.ui',
                              output: form + '.h',
                              command: [tquic, '@INPUT@', '-o', '@OUTPUT@'])
  form_source = custom_target(form + '.cpp',
                              input: form + '.ui',
                              output: form + '.cpp',
                              command: [tquic,
                                        '-pch', 'qtgettext.h',
                                        '-tr', 'mygettext',
                                        '@INPUT@',
                                        '-i', form + '.h',
                                        '-o', '@OUTPUT@'])
  form_moc = custom_target(form + '-moc.cpp',
                           input: form_header,
                           output: form + '-moc.cpp',
                           command: [tqmoc, '@INPUT@', '-o', '@OUTPUT@'])
  tqt_pref_forms += [form_header, form_source, form_moc]
endforeach

# The headers that have TQ_OBJECT. customwidgets.cpp and qt.cpp include
# customwidgets.moc and qt.moc.
tqt_pref_moc = tqt_moc_generator.process('customwidgets.h', 'qt.h')
executable('uim-pref-tqt',
           'customwidgets.cpp',
           'qt.cpp',
           tqt_pref_forms,
           tqt_pref_moc,
           dependencies: [tqt, intl],
           include_directories: tqt_include_directories,
           install: true,
           link_with: [tqt_link_with, libuim_custom, libuim_counted_init])
