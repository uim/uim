#!/bin/bash
#
# Copyright (c) 2026 uim Project https://github.com/uim/uim
#
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions
# are met:
#
# 1. Redistributions of source code must retain the above copyright
#    notice, this list of conditions and the following disclaimer.
# 2. Redistributions in binary form must reproduce the above copyright
#    notice, this list of conditions and the following disclaimer in the
#    documentation and/or other materials provided with the distribution.
# 3. Neither the name of authors nor the names of its contributors
#    may be used to endorse or promote products derived from this software
#    without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS
# IS'' AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
# THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
# PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR
# CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
# EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
# PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS;
# OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
# WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
# OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF
# ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

set -eu

# Builds wineime-bridge.exe and tests it on Wine with mzimeja. Only
# Meson builds wineime.

echo "::group::Wine: prepare a prefix with mzimeja"
set -x
export WINEPREFIX="${PWD}/wineprefix"
export WINEDEBUG=-all
wineboot --init
cp /opt/mzimeja/app/x64/mzimeja.ime "${WINEPREFIX}/drive_c/windows/system32/"
# mzimeja looks for its dictionaries here.
mkdir -p "${WINEPREFIX}/drive_c/Program Files/mzimeja"
cp -a /opt/mzimeja/app/. "${WINEPREFIX}/drive_c/Program Files/mzimeja/"
wine reg add \
  'HKLM\System\CurrentControlSet\Control\Keyboard Layouts\04110411' \
  /v 'Ime File' /t REG_SZ /d mzimeja.ime /f
wineserver --wait
set +x
echo "::endgroup::"

# Wine needs an X display for the IME, and uses the Japanese keyboard
# layout (04110411) in ja_JP.
LANG=ja_JP.UTF-8 \
WINEIME_TEST_WINEPREFIX="${WINEPREFIX}" \
  xvfb-run --auto-servernum \
  /source/ci/build-meson.sh \
  -Dwineime=enabled \
  -Dtests=enabled
