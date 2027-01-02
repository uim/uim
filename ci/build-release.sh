#!/bin/bash

set -eu

echo "::group::autogen"
set -x
rm -rf ~/source
cp -a /source ~/source
pushd ~/source
./autogen.sh
pushd subprojects/sigscheme
./autogen.sh
pushd subprojects/libgcroots
./autogen.sh
popd
popd
popd
set +x
echo "::endgroup::"

echo "::group::configure"
set -x
~/source/configure \
  --enable-dict \
  --enable-maintainer-mode \
  --enable-openssl \
  --prefix=/tmp/local \
  --with-canna \
  --with-eb \
  --with-eb-conf=/etc/eb.conf \
  --with-ffi \
  --with-qt5 \
  --with-qt5-immodule \
  --with-qt6 \
  --with-qt6-immodule \
  --with-gtk3 \
  --with-gtk4
set +x
echo "::endgroup::"

echo "::group::distcheck"
set -x
make distcheck VERBOSE=1
set +x
echo "::endgroup::"

echo "::group::meson"
set -x
# The release tarball must have everything that Meson needs. meson
# setup fails when a file in meson.build isn't in the tarball.
rm -rf ~/meson-tarball
mkdir ~/meson-tarball
tar xf *.tar.gz -C ~/meson-tarball
meson setup ~/meson-tarball/build ~/meson-tarball/uim-*/
set +x
echo "::endgroup::"

echo "::group::sum"
set -x
make sum
set +x
echo "::endgroup::"

echo "::group::dist"
set -x
sudo -H mv *.tar.* *.sum /source/
set +x
echo "::endgroup::"
