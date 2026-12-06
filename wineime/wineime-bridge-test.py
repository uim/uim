#!/usr/bin/env python3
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
"""wineime-bridge-test.py - tests wineime-bridge.exe with Wine and an IME

  python3 wineime-bridge-test.py --exe PATH/wineime-bridge.exe

The IME must be registered as "Ime File" of the keyboard layout in the
Wine prefix, and convert "にほんご" to "日本語" first. ATOK and mzimeja do.
The summary goes to stdout and the requests and the responses to
wineime-bridge-test.log (--log).

Environment variables: WINEPREFIX (~/.wine by default), DISPLAY and WINE
(wine by default). With --wineprefix-env NAME, the Wine prefix is taken
from the environment variable NAME instead, and the tests are skipped
(exit status 77) if it isn't set: meson test uses it with
WINEIME_TEST_WINEPREFIX.
"""

import argparse
import os
import queue
import shutil
import subprocess
import sys
import threading
import time

SKIP = 77

# ---------------------------------------------------------------- S-expressions


class Sym(str):
    """a symbol of S-expressions"""


class Pair:
    """a pair that isn't a proper list: (car . cdr)"""

    def __init__(self, car, cdr):
        self.car, self.cdr = car, cdr

    def __repr__(self):
        return f"({self.car!r} . {self.cdr!r})"


class SexpError(Exception):
    pass


def parse_sexp(text):
    pos = 0
    n = len(text)

    def skip():
        nonlocal pos
        while pos < n and text[pos] in " \t\r\n":
            pos += 1

    def datum():
        nonlocal pos
        skip()
        if pos >= n:
            raise SexpError("unexpected end")
        c = text[pos]
        if c == "(":
            pos += 1
            items, tail = [], None
            while True:
                skip()
                if pos >= n:
                    raise SexpError("unterminated list")
                if text[pos] == ")":
                    pos += 1
                    break
                if text[pos] == "." and pos + 1 < n and text[pos + 1] in " \t()\"" and items:
                    pos += 1
                    tail = datum()
                    skip()
                    if pos >= n or text[pos] != ")":
                        raise SexpError("bad dotted list")
                    pos += 1
                    break
                items.append(datum())
            if tail is None:
                return items
            if isinstance(tail, list):  # (a . (b c)) == (a b c)
                return items + tail
            out = tail
            for it in reversed(items):
                out = Pair(it, out)
            return out
        if c == '"':
            pos += 1
            buf = []
            while True:
                if pos >= n:
                    raise SexpError("unterminated string")
                ch = text[pos]
                pos += 1
                if ch == '"':
                    break
                if ch == "\\" and pos < n:
                    e = text[pos]
                    pos += 1
                    buf.append({"n": "\n", "r": "\r", "t": "\t"}.get(e, e))
                else:
                    buf.append(ch)
            return "".join(buf)
        if c == ")":
            raise SexpError("unexpected )")
        start = pos
        while pos < n and text[pos] not in " \t\r\n()\"":
            pos += 1
        tok = text[start:pos]
        if tok in ("#t", "#true"):
            return True
        if tok in ("#f", "#false"):
            return False
        try:
            return int(tok)
        except ValueError:
            return Sym(tok)

    v = datum()
    skip()
    if pos != n:
        raise SexpError("trailing data")
    return v


def to_sexp(v):
    if isinstance(v, bool):
        return "#t" if v else "#f"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, Sym):
        return str(v)
    if isinstance(v, str):
        return '"' + v.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n").replace("\r", "\\r") + '"'
    if isinstance(v, (list, tuple)):
        return "(" + " ".join(to_sexp(x) for x in v) + ")"
    if isinstance(v, Pair):
        return f"({to_sexp(v.car)} . {to_sexp(v.cdr)})"
    raise TypeError(v)


def aget(alist, key, default=None):
    """the value of KEY in ALIST: v for (key . v), [a, b] for (key a b)"""
    if not isinstance(alist, list):
        return default
    for e in alist:
        if isinstance(e, Pair) and e.car == key:
            return e.cdr
        if isinstance(e, list) and e and e[0] == key:
            return e[1:]
    return default


def preedit(out):
    """the preedit as [(attribute, text)]"""
    pe = aget(out, "preedit")
    if not pe:
        return []
    return [(str(seg.car), seg.cdr) for seg in aget(pe, "segments", []) if isinstance(seg, Pair)]


def preedit_text(out):
    return "".join(text for _, text in preedit(out))


# ---------------------------------------------------------------- the bridge


class BridgeError(Exception):
    pass


class Bridge:
    def __init__(self, args, env):
        self.log = args.log_file
        cmd = [env.get("WINE", "wine"), os.path.abspath(args.exe)]
        self.write_log(f"# spawn {' '.join(cmd)}  WINEPREFIX={env['WINEPREFIX']}")
        self.proc = subprocess.Popen(cmd, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                     stderr=self.log, env=env)
        self.lines = queue.Queue()
        self.event = 0
        threading.Thread(target=self._reader, daemon=True).start()

    def _reader(self):
        for raw in self.proc.stdout:
            self.lines.put(raw.decode("utf-8", "replace").rstrip("\r\n"))
        self.lines.put(None)

    def write_log(self, s):
        self.log.write((s + "\n").encode("utf-8"))
        self.log.flush()

    def send_raw(self, line, timeout=30.0):
        self.write_log(f"> {line}")
        try:
            self.proc.stdin.write((line + "\n").encode("utf-8"))
            self.proc.stdin.flush()
        except (BrokenPipeError, OSError) as e:
            raise BridgeError(f"bridge is gone ({e})")
        try:
            resp = self.lines.get(timeout=timeout)
        except queue.Empty:
            raise BridgeError(f"no response in {timeout} s")
        if resp is None:
            raise BridgeError(f"bridge exited (code {self.proc.wait()})")
        self.write_log(f"< {resp}")
        return resp

    def request(self, command, *args, timeout=30.0):
        eid = self.event
        self.event += 1
        v = parse_sexp(self.send_raw(to_sexp([eid, Sym(command)] + list(args)), timeout))
        if aget(v, "event-id") != eid:
            raise BridgeError(f"event-id mismatch: sent {eid}, got {to_sexp(v)}")
        return v

    def close(self, timeout=10.0):
        try:
            self.proc.stdin.close()
        except OSError:
            pass
        try:
            return self.proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            self.proc.kill()
            return None


class Context:
    def __init__(self, bridge):
        self.b = bridge
        v = bridge.request("CreateContext")
        if aget(v, "error"):
            raise BridgeError(f"CreateContext: {aget(v, 'message')}")
        self.id = aget(v, "context-id")

    def press(self, key, mods=()):
        key = key if isinstance(key, int) else Sym(key)
        v = self.b.request("PressKey", self.id, key, [Sym(m) for m in mods])
        if aget(v, "error"):
            raise BridgeError(f"PressKey: {aget(v, 'error')} {aget(v, 'message')}")
        return aget(v, "output") or []

    def type(self, text):
        """Types TEXT. Returns the last output and the committed strings."""
        out, result = [], ""
        for ch in text:
            out = self.press(ord(ch))
            result += aget(out, "result") or ""
        return out, result


# ---------------------------------------------------------------- tests


class Runner:
    def __init__(self, args, env):
        self.args = args
        self.env = env
        self.passed = self.failed = 0
        self.b = None

    def say(self, s):
        print(s, flush=True)
        self.args.log_file.write(("# " + s + "\n").encode("utf-8"))
        self.args.log_file.flush()

    def check(self, cond, what, detail=""):
        if cond:
            self.passed += 1
            self.say(f"  PASS {what}")
        else:
            self.failed += 1
            self.say(f"  FAIL {what}" + (f"  ({detail})" if detail != "" else ""))
        return cond


def t_before_hello(r):
    v = r.b.request("CreateContext")
    r.check(aget(v, "error") == "not-ready", "CreateContext before Hello: not-ready", to_sexp(v))


def t_hello(r):
    v = r.b.request("Hello", timeout=120)
    if aget(v, "error"):
        r.check(False, "Hello", f"{aget(v, 'error')}: {aget(v, 'message')}")
        raise BridgeError("Hello failed")
    r.check(aget(v, "uim-wineime-bridge") is True, "Hello: uim-wineime-bridge")
    r.check(aget(v, "protocol") == 1, "Hello: protocol 1", aget(v, "protocol"))
    r.check(bool(aget(v, "ime-file")), f"Hello: ime-file {aget(v, 'ime-file')}")
    r.say(f"  wine {aget(v, 'wine-version')}  hkl {aget(v, 'hkl')}")


def t_convert(r):
    c = Context(r.b)
    out, result = c.type("nihongo")
    r.check(aget(out, "consumed") is True, "nihongo: consumed")
    r.check(preedit(out) == [("input", "にほんご")], "nihongo: preedit にほんご", preedit(out))
    r.check(result == "", "nihongo: nothing committed", result)
    out = c.press(32)
    r.check(preedit_text(out) == "日本語", "Space: preedit 日本語", preedit(out))
    r.check(all(attr != "input" for attr, _ in preedit(out)), "Space: converted", preedit(out))
    out = c.press("return")
    r.check(aget(out, "result") == "日本語", "Return: result 日本語", aget(out, "result"))
    r.check(preedit(out) == [], "Return: no preedit", preedit(out))


def t_contexts(r):
    c1, c2 = Context(r.b), Context(r.b)
    r.check(c1.id != c2.id, f"CreateContext x2: ids {c1.id}, {c2.id}")
    c1.type("nihon")
    out, _ = c2.type("eigo")
    r.check(preedit_text(out) == "えいご", "context 2: えいご", preedit(out))
    out, result = c1.type("go")
    r.check(preedit_text(out) == "にほんご", "context 1 keeps にほん: にほんご", preedit(out))
    r.check(result == "", "context 1: nothing committed by switching", result)
    v = r.b.request("DeleteContext", c2.id)
    r.check(not aget(v, "error"), "DeleteContext", to_sexp(v))
    v = r.b.request("PressKey", c2.id, ord("a"), [])
    r.check(aget(v, "error") == "no-context", "PressKey to the deleted context: no-context", to_sexp(v))


def t_errors(r):
    v = r.b.request("NoSuchCommand")
    r.check(aget(v, "error") == "unknown-command", "unknown command: unknown-command", to_sexp(v))
    v = r.b.request("PressKey", 9999, ord("a"), [])
    r.check(aget(v, "error") == "no-context", "bad context: no-context", to_sexp(v))
    v = parse_sexp(r.b.send_raw("(7 PressKey"))
    r.check(aget(v, "error") == "bad-request", "malformed line: bad-request", to_sexp(v))
    c = Context(r.b)
    out = c.press(0x1F600)
    r.check(aget(out, "consumed") is False, "a key without a virtual key: not consumed", to_sexp(out))


def t_quit(r):
    v = r.b.request("Quit")
    r.check(not aget(v, "error"), "Quit", to_sexp(v))
    r.check(r.b.close() == 0, "Quit: exit status 0")


def t_eof(r):
    b = Bridge(r.args, r.env)
    t0 = time.monotonic()
    code = b.close()
    r.check(code == 0, f"stdin EOF: exit status 0 in {time.monotonic() - t0:.1f} s", code)


TESTS = [t_before_hello, t_hello, t_convert, t_contexts, t_errors, t_quit, t_eof]


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--exe", required=True, help="the path of wineime-bridge.exe")
    ap.add_argument("--log", default="wineime-bridge-test.log", help="the log file")
    ap.add_argument("--wineprefix-env", metavar="NAME",
                    help="take the Wine prefix from the environment variable NAME, "
                    "and skip the tests if it isn't set")
    args = ap.parse_args()

    env = dict(os.environ)
    if args.wineprefix_env:
        if not env.get(args.wineprefix_env):
            print(f"skipped: {args.wineprefix_env} isn't set")
            return SKIP
        env["WINEPREFIX"] = env[args.wineprefix_env]
    env.setdefault("WINEPREFIX", os.path.expanduser("~/.wine"))
    env.setdefault("WINEDEBUG", "-all")
    if not shutil.which(env.get("WINE", "wine")):
        print(f"skipped: {env.get('WINE', 'wine')} isn't found")
        return SKIP

    with open(args.log, "wb") as args.log_file:
        r = Runner(args, env)
        r.b = Bridge(args, env)
        try:
            for t in TESTS:
                r.say(f"[{t.__name__[2:]}]")
                t(r)
        except (BridgeError, SexpError) as e:
            r.check(False, "aborted", e)
        finally:
            r.b.close()
        r.say(f"{r.passed} passed, {r.failed} failed")
    return 1 if r.failed else 0


if __name__ == "__main__":
    sys.exit(main())
