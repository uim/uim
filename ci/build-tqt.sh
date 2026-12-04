#!/bin/bash

set -eu

# Builds the TQt immodule, its helpers and the TDE panel applet with
# Autotools, and the immodule with Meson.

export TDEDIR=/opt/trinity

echo "::group::Autotools: configure"
set -x
mkdir -p autotools
cd autotools
/source/configure \
  --enable-maintainer-mode \
  --prefix=/tmp/autotools \
  --with-tqt \
  --with-tqt-immodule \
  --enable-tde-applet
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
  -Dtqt=enabled
