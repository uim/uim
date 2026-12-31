FROM debian:13

RUN \
  echo "debconf debconf/frontend select Noninteractive" | \
    debconf-set-selections

RUN \
  echo 'APT::Install-Recommends "false";' > \
    /etc/apt/apt.conf.d/disable-install-recommends

RUN \
  echo "deb http://mirror.ppa.trinitydesktop.org/trinity/deb/trinity-r14.1.x $(. /etc/os-release; echo ${VERSION_CODENAME}) main deps" >> /etc/apt/sources.list

ADD http://mirror.ppa.trinitydesktop.org/trinity/deb/trinity-keyring.deb /usr/local/

RUN dpkg -i /usr/local/trinity-keyring.deb

RUN \
  apt update -qq && \
  apt install -y \
    cmake \
    g++ \
    gcc \
    gettext \
    libedit-dev \
    libncurses-dev \
    librsvg2-bin \
    libtqt3-mt-dev \
    libx11-dev \
    libxft-dev \
    make \
    meson \
    ninja-build \
    pkg-config \
    ruby \
    sudo \
    tdelibs14-trinity-dev \
    tqt3-dev-tools \
    tzdata && \
  apt clean && \
  rm -rf /var/lib/apt/lists/*

# test-unit 3.6.3 or later runs the tests of the input methods in
# parallel. Debian 13 has an older one.
RUN \
  gem install --no-document test-unit

RUN \
  useradd --user-group --create-home uim

RUN \
  echo "uim ALL=(ALL:ALL) NOPASSWD:ALL" | \
    EDITOR=tee visudo -f /etc/sudoers.d/uim

USER uim

RUN mkdir -p /home/uim/build
WORKDIR /home/uim/build

CMD /source/ci/build-tqt.sh
