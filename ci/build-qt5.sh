#!/bin/bash

set -eu

# Builds the Qt 5 immodule, its helpers and the KDE Plasma 5 widget with
# Autotools and Meson.

echo "::group::Autotools: configure"
set -x
mkdir -p autotools
cd autotools
/source/configure \
  --enable-maintainer-mode \
  --prefix=/tmp/autotools \
  --with-qt5 \
  --with-qt5-immodule
set +x
echo "::endgroup::"

echo "::group::Autotools: make"
set -x
make > /dev/null
set +x
echo "::endgroup::"

echo "::group::Autotools: install"
set -x
sudo make install
set +x
echo "::endgroup::"
cd -

/source/ci/build-meson.sh \
  -Dkde5_applet=enabled \
  -Dqt5=enabled
