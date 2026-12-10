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

# wineime-register-ime.sh: registers an IMM32 IME, such as mzimeja or
# ATOK, in a Wine prefix
#
# imm32 of Wine loads the IME named by "Ime File" (a file name in
# system32) of
#   HKLM\System\CurrentControlSet\Control\Keyboard Layouts\<HKL>
# The installers don't write it: the one of mzimeja doesn't finish on
# Wine, so its files are copied into the prefix, and the one of ATOK
# registers ATOK only for TSF, which Wine doesn't have. This script
# writes the value and checks with wineime-bridge.exe that the IME is
# really loaded. It can be run any number of times.
#
# Usage: wineime-register-ime.sh [OPTIONS]
#   -p, --prefix DIR  the Wine prefix ($WINEPREFIX, or ~/.wine)
#   --ime FILE        the file name of the IME in system32 (the only
#                     .IME, or the newest ATOK*W.IME when there are
#                     several)
#   --hkl XXXXXXXX    the keyboard layout to register (asked to
#                     wineime-bridge.exe, or 04110411 if it can't be)
#   --bridge PATH     wineime-bridge.exe (the one next to this script,
#                     where uim installs both)
#   --check           shows the current state without changing anything
#   --unregister      deletes "Ime File"
#   -n, --dry-run     only shows the commands that would write
#   -h, --help        this help
# Environment variables:
#   WINE     the wine command (wine)
#   DISPLAY  Wine decides the HKL from the keyboard of X, so use the same
#            one as uim
#
# Exit status: 0 on success, 1 on error, 2 when the IME is registered but
# wineime-bridge.exe couldn't load it

set -u

prog=${0##*/}
here=$(cd "$(dirname "$0")" && pwd)
WINE=${WINE:-wine}
KEYS='HKLM\System\CurrentControlSet\Control\Keyboard Layouts'

prefix=${WINEPREFIX:-$HOME/.wine}
ime=
hkl=
bridge=
mode=register
dry=0

die() { printf '%s: %s\n' "$prog" "$*" >&2; exit 1; }
warn() { printf '%s: warning: %s\n' "$prog" "$*" >&2; }
say() { printf '%s\n' "$*"; }

usage() { sed -n '/^# wineime-register-ime.sh:/,/^$/{s/^# \{0,1\}//;p}' "$0"; }

while [ $# -gt 0 ]; do
    case $1 in
        -p|--prefix) [ $# -ge 2 ] || die "$1 needs a value"; prefix=$2; shift 2 ;;
        --prefix=*) prefix=${1#*=}; shift ;;
        --ime) [ $# -ge 2 ] || die "$1 needs a value"; ime=$2; shift 2 ;;
        --ime=*) ime=${1#*=}; shift ;;
        --hkl) [ $# -ge 2 ] || die "$1 needs a value"; hkl=$2; shift 2 ;;
        --hkl=*) hkl=${1#*=}; shift ;;
        --bridge) [ $# -ge 2 ] || die "$1 needs a value"; bridge=$2; shift 2 ;;
        --bridge=*) bridge=${1#*=}; shift ;;
        --check) mode=check; shift ;;
        --unregister) mode=unregister; shift ;;
        -n|--dry-run) dry=1; shift ;;
        -h|--help) usage; exit 0 ;;
        *) die "unknown option: $1 (see --help)" ;;
    esac
done

# ---------------------------------------------------------------- Wine

command -v "$WINE" >/dev/null 2>&1 || die "no $WINE (WINE can name it)"

# Run wine in the same environment as uim runs the bridge: the HKL changes
# if the locale isn't 0x411.
wine_env() {
    env WINEPREFIX="$prefix" LANG=ja_JP.UTF-8 LC_ALL=ja_JP.UTF-8 WINEDEBUG=-all XMODIFIERS=@im=none \
        "$WINE" "$@"
}

# A command that writes. --dry-run only shows it.
write_cmd() {
    if [ "$dry" = 1 ]; then
        printf '  (dry-run) WINEPREFIX=%q %s' "$prefix" "$WINE"
        printf ' %q' "$@"
        printf '\n'
        return 0
    fi
    wine_env "$@" >/dev/null
}

# "Ime File" of Keyboard Layouts\HKL, or nothing
ime_file_value() {
    wine_env reg query "$KEYS\\$1" /v 'Ime File' 2>/dev/null | tr -d '\r' |
        awk '/Ime File/ && /REG_SZ/ { print $NF }'
}

# ---------------------------------------------------------------- prefix

[ -f "$prefix/system.reg" ] ||
    die "$prefix isn't a Wine prefix (no system.reg). Give it by -p or WINEPREFIX (the same as wineime-wineprefix of uim)"
prefix=$(cd "$prefix" && pwd)
grep -q '^#arch=win64' "$prefix/system.reg" ||
    die "$prefix is a 32-bit prefix. wineime-bridge.exe is x64 and needs a 64-bit prefix (WINEARCH=win64)"
sys32=$prefix/drive_c/windows/system32

# ---------------------------------------------------------------- the file of the IME

# The CPU of a PE: x64, x86 or arm64. none if it isn't a PE.
pe_machine() {
    local off m
    [ "$(head -c 2 "$1" 2>/dev/null)" = MZ ] || { echo none; return; }
    off=$(od -An -tu4 -j60 -N4 "$1" | tr -d ' \n')
    [ -n "$off" ] && [ "$(od -An -c -j"$off" -N4 "$1" | tr -d ' \n')" = 'PE\0\0' ] || { echo none; return; }
    m=$(od -An -tx1 -j$((off + 4)) -N2 "$1" | tr -d ' \n')
    case $m in
        6486) echo x64 ;;
        4c01) echo x86 ;;
        64aa) echo arm64 ;;
        *) echo "machine $m" ;;
    esac
}

imes=$(find "$sys32" -maxdepth 1 -type f -iname '*.ime' 2>/dev/null | sort)

# when registering, or with --ime for --check
if [ "$mode" = register ] || [ -n "$ime" ]; then
    if [ -n "$ime" ]; then
        case $ime in */*|*\\*) die "--ime takes a file name without a path (it's loaded from system32)" ;; esac
        path=$(find "$sys32" -maxdepth 1 -type f -iname "$ime" 2>/dev/null | head -n 1)
        [ -n "$path" ] || die "no $ime in $sys32"
    else
        if [ -z "$imes" ]; then
            die "no .IME in $sys32. Install the IME, such as mzimeja.ime or ATOK*W.IME, into this prefix"
        elif [ "$(printf '%s\n' "$imes" | wc -l)" -eq 1 ]; then
            path=$imes
        else
            # ATOK may leave the IMEs of its older versions.
            path=$(printf '%s\n' "$imes" | grep -i '/atok[0-9]*w\.ime$' | sort -V -f | tail -n 1)
            if [ -z "$path" ]; then
                say "the .IME in $sys32:"
                printf '%s\n' "$imes" | sed 's|.*/|  |'
                die "several IMEs. Choose one with --ime"
            fi
        fi
    fi
    ime=$(basename "$path")
    machine=$(pe_machine "$path")
    [ "$machine" = x64 ] ||
        die "$path is $machine. The system32 of a 64-bit prefix needs an x64 IME"
fi

# ---------------------------------------------------------------- wineime-bridge.exe

if [ -z "$bridge" ]; then
    [ -f "$here/wineime-bridge.exe" ] && bridge=$here/wineime-bridge.exe
elif [ ! -f "$bridge" ]; then
    die "no $bridge"
else
    bridge=$(cd "$(dirname "$bridge")" && pwd)/$(basename "$bridge")
fi

hello_line=
hello_err=
# Sends Hello to the bridge and puts the response in hello_line. The
# arguments are options of the bridge.
bridge_hello() {
    local errf
    hello_line=
    hello_err=
    [ -n "$bridge" ] || return 1
    errf=$(mktemp) || return 1
    hello_line=$(printf '(0 Hello)\n' |
                 timeout 300 env WINEPREFIX="$prefix" LANG=ja_JP.UTF-8 LC_ALL=ja_JP.UTF-8 WINEDEBUG=-all \
                     XMODIFIERS=@im=none "$WINE" "$bridge" --hello-timeout=120000 "$@" 2>"$errf" | head -n 1)
    hello_err=$(tail -n 5 "$errf")
    rm -f "$errf"
    [ -n "$hello_line" ]
}

# STRING of (KEY . "STRING") of the response, with the escapes of \
# undone, or SYMBOL of (KEY . SYMBOL)
field() {
    printf '%s' "$hello_line" |
        sed -n 's/.*('"$1"' \. "\(\([^"\\]\|\\.\)*\)").*/\1/p;t;s/.*('"$1"' \. \([^ ()"]*\)).*/\1/p' |
        sed 's/\\\(.\)/\1/g'
}

message() { field message; }

# ---------------------------------------------------------------- HKL

if [ -n "$hkl" ]; then
    printf '%s' "$hkl" | grep -Eq '^[0-9A-Fa-f]{8}$' || die "--hkl is 8 hexadecimal digits (such as 04110411)"
    hkl_from="--hkl"
elif bridge_hello; then
    # the layout in the message (Keyboard Layouts\XXXXXXXX, keyboard layout XXXXXXXX)
    msg_hkl=$(message | grep -oE '(Layouts\\|layout )[0-9A-Fa-f]{8}' | tail -n 1 | grep -oE '[0-9A-Fa-f]{8}$')
    case $(field error) in
        '')
            # Some layout has an IME already, and the bridge uses it.
            hkl=$(field hkl)
            hkl_from="wineime-bridge.exe: the layout that has $(field ime-file) now" ;;
        no-ime)
            # No layout has an IME. The message has the default layout of Wine.
            hkl=$msg_hkl
            hkl_from="wineime-bridge.exe: the default layout" ;;
        ime-not-loaded)
            # the layout whose IME is registered but wasn't loaded
            hkl=$msg_hkl
            hkl_from="wineime-bridge.exe: the layout whose IME wasn't loaded" ;;
    esac
fi
if [ -z "$hkl" ]; then
    hkl=04110411
    if [ -z "$bridge" ]; then
        hkl_from="the default: Wine wasn't asked without wineime-bridge.exe"
    elif [ -n "$hello_line" ]; then
        hkl_from="the default. wineime-bridge.exe: $(field error): $(message)"
    else
        hkl_from="the default: wineime-bridge.exe didn't answer"
    fi
fi
hkl=$(printf '%s' "$hkl" | tr 'a-f' 'A-F')

# ---------------------------------------------------------------- show and change

say "prefix         $prefix (64-bit)"
[ -n "${DISPLAY:-}" ] || warn "no DISPLAY. Wine decides the HKL from the keyboard of X, so run this with the same DISPLAY as uim"
if [ -n "$imes" ]; then
    say "IMEs in system32:"
    while IFS= read -r f; do say "  $(basename "$f") ($(pe_machine "$f"))"; done <<<"$imes"
fi
[ -n "$ime" ] && say "IME            $ime ($machine)"
say "layout         $hkl [$hkl_from]"
cur=$(ime_file_value "$hkl")
say "Ime File now   ${cur:-(none)}"
say "bridge         ${bridge:-(not found. With --bridge, this checks that the IME is loaded)}"

case $mode in
    check)
        ;;
    unregister)
        if [ -z "$cur" ]; then
            say "nothing to delete"
            exit 0
        fi
        write_cmd reg delete "$KEYS\\$hkl" /v 'Ime File' /f || die "reg delete failed"
        [ "$dry" = 1 ] && exit 0
        [ -z "$(ime_file_value "$hkl")" ] || die "not deleted (check the prefix)"
        say "deleted"
        exit 0
        ;;
    register)
        if [ "$cur" = "$ime" ]; then
            say "already registered"
        else
            [ -n "$cur" ] && say "replacing $cur with $ime"
            write_cmd reg add "$KEYS\\$hkl" /v 'Ime File' /t REG_SZ /d "$ime" /f || die "reg add failed"
            [ "$dry" = 1 ] && exit 0
            cur=$(ime_file_value "$hkl")
            [ "$cur" = "$ime" ] || die "not written (the value now: ${cur:-none})"
            say "registered"
        fi
        ;;
esac

# ---------------------------------------------------------------- check

[ -n "$bridge" ] || exit 0
say ""
say "Checking with wineime-bridge.exe. It takes a while for the first time"
say "and after an update of Wine. Answer the dialogs of the IME, such as"
say "of its trial or license, if they appear."

upper() { printf '%s' "$1" | tr 'a-z' 'A-Z'; }

# Shows the result of Hello. 0 if the IME can be used.
show_hello() {
    local label=$1 err got v
    if [ -z "$hello_line" ]; then
        say "  $label: no response"
        [ -n "$hello_err" ] && printf '    %s\n' "$hello_err"
        return 1
    fi
    err=$(field error)
    if [ -n "$err" ]; then
        say "  $label: $err: $(message)"
        return 1
    fi
    got=$(field ime-file)
    v=$(field wine-version)
    say "  $label: $got  layout $(field hkl)${v:+  Wine $v}"
    if [ -n "$ime" ] && [ "$(upper "$got")" != "$(upper "$ime")" ]; then
        say "    $got is used instead of $ime"
        return 1
    fi
    return 0
}

# 1. Whether it's loaded with the registered layout (--hkl uses only that layout)
bridge_hello "--hkl=$hkl"
if ! show_hello "--hkl=$hkl"; then
    case $(field error) in
        ime-not-loaded)
            say "    Wine couldn't load ${ime:-the IME} and switched to its builtin IME."
            say "    WINEDEBUG=+imm,+module shows why (other files of the IME, a missing VC++ runtime, ...)."
            ;;
        no-ime)
            case $(message) in
                *"isn't available"*)
                    say "    Wine doesn't have this layout. Check DISPLAY, the keyboard of X (setxkbmap jp, ...) and the locale." ;;
                *)
                    if [ "$mode" = check ]; then
                        say "    not registered (run this without --check to register it)"
                    else
                        say "    wineime-bridge.exe doesn't see the value written. Check WINEPREFIX."
                    fi ;;
            esac
            ;;
    esac
    exit 2
fi

# 2. Whether the same IME is used by default (without --hkl) as uim does
bridge_hello
if show_hello "without --hkl (the default of uim)"; then
    say "ready"
else
    say "    With --hkl=$hkl in wineime-bridge-options of uim, the IME of this layout is used."
    say "ready (with --hkl=$hkl)"
fi
if [ "$prefix" != "$(cd ~/.wine 2>/dev/null && pwd)" ]; then
    say "Set wineime-wineprefix of uim to this prefix: (define wineime-wineprefix \"$prefix\")"
fi
exit 0
