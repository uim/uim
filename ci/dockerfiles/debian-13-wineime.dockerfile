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

FROM debian:13

RUN \
  echo "debconf debconf/frontend select Noninteractive" | \
    debconf-set-selections

RUN \
  echo 'APT::Install-Recommends "false";' > \
    /etc/apt/apt.conf.d/disable-install-recommends

RUN \
  apt update -qq && \
  apt install -y \
    ca-certificates \
    curl \
    gcc \
    gcc-mingw-w64-x86-64-win32 \
    gettext \
    innoextract \
    libedit-dev \
    libncurses-dev \
    librsvg2-bin \
    locales \
    make \
    meson \
    ninja-build \
    pkg-config \
    ruby \
    sudo \
    tzdata \
    wine \
    wine64 \
    xauth \
    xvfb && \
  apt clean && \
  rm -rf /var/lib/apt/lists/*

# test-unit 3.6.3 or later runs the tests of the input methods in
# parallel. Debian 13 has an older one.
RUN \
  gem install --no-document test-unit

# Wine uses the Japanese keyboard layout (04110411) in ja_JP.
RUN \
  sed -i -e 's/^# *ja_JP.UTF-8/ja_JP.UTF-8/' /etc/locale.gen && \
  locale-gen

# mzimeja is an IME that the tests of wineime-bridge.exe use. Its
# installer doesn't finish on Wine, so its files are extracted.
ARG MZIMEJA_VERSION=1.0.1.7
ARG MZIMEJA_SHA256=6d3b62c948c11bf397ad70f947d6c422fcfc4874fc3c57e1331feefc2ec6776a
RUN \
  curl --fail --location --output /tmp/mzimeja-setup.exe \
    https://github.com/katahiromz/mzimeja/releases/download/v${MZIMEJA_VERSION}/mzimeja-${MZIMEJA_VERSION}-setup.exe && \
  echo "${MZIMEJA_SHA256}  /tmp/mzimeja-setup.exe" | sha256sum --check && \
  innoextract --silent --output-dir /opt/mzimeja /tmp/mzimeja-setup.exe && \
  rm /tmp/mzimeja-setup.exe

RUN \
  useradd --user-group --create-home uim

RUN \
  echo "uim ALL=(ALL:ALL) NOPASSWD:ALL" | \
    EDITOR=tee visudo -f /etc/sudoers.d/uim

USER uim

RUN mkdir -p /home/uim/build
WORKDIR /home/uim/build

CMD /source/ci/build-wineime.sh
