# The same as plasma_install_package(plasmoid com.github.uim.status) of
# KF5Plasma.
kde5_applet_id = 'com.github.uim.status'
install_subdir('plasmoid',
               install_dir: datadir / 'plasma' / 'plasmoids' / kde5_applet_id,
               strip_directory: true)
# plasma_install_package() also installs the AppStream metadata
# generated from metadata.json when kpackagetool5 is available.
kpackagetool5 = find_program('kpackagetool5', required: false)
if kpackagetool5.found()
  kde5_applet_appdata = kde5_applet_id + '.appdata.xml'
  # kpackagetool5 can't write to a relative path.
  custom_target('kde5-applet-appdata',
                command: [
                  kpackagetool5,
                  '--appstream-metainfo',
                  meson.current_source_dir() / 'plasmoid',
                  '--appstream-metainfo-output',
                  meson.current_build_dir() / kde5_applet_appdata,
                ],
                depend_files: files('plasmoid' / 'metadata.json'),
                install: true,
                install_dir: datadir / 'metainfo',
                output: kde5_applet_appdata)
endif

subdir('qtquick-plugin')
