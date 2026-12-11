# wineime: Windows IMEs through Wine

wineime drives an IMM32 IME of Windows, such as ATOK, that is
installed in a Wine prefix, for uim. `wineime-bridge.exe` is a
small Windows program (a PE built by mingw-w64) that runs on Wine,
loads the IME and talks to uim with line-oriented S-expressions on
stdin/stdout, as `uim-mozc-helper` does.

```
uim ⇄ stdin/stdout ⇄ wine wineime-bridge.exe ⇄ imm32 ⇄ ATOK36W.IME
```

It talks to the IME directly, without a canna server. It isn't wime
and doesn't use its code (see [Acknowledgements](#acknowledgements)).

The bridge types keys, reads the preedit, the candidates and the
committed string, selects, commits and cancels, and sets the input
mode. The other requests will come later.

The input method `wineime` (`scm/wineime.scm`) starts the bridge when
it's turned on, and stops sending keys through Wine while it's off.
The reconversion, the tools of the IME and the predictions while
typing will come later.

## Files

| Path | What |
|---|---|
| `wineime-bridge.c` | The bridge (Win32/IMM32) |
| `sexp.[ch]` | Reads and writes the S-expressions (portable C) |
| `keymap.[ch]` | uim keys → virtual keys, scan codes and characters (portable C) |
| `test-sexp.c`, `test-keymap.c` | Unit tests of `sexp.c` and `keymap.c` |
| `test/` | Tests of the bridge with Wine and an IME, including `--register-ime` |
| `../scm/wineime*.scm` | The input method |
| `../test/im/test-wineime.rb` | Tests of the input method with Wine and an IME, and with fake bridges |

## Building

`wineime-bridge.exe` is built when the C compiler of mingw-w64
(`gcc-mingw-w64-x86-64-win32` of Debian) is found, and installed into
the `pkglibdir` of uim, such as `/usr/lib/x86_64-linux-gnu/uim/`.

```sh
meson setup build -Dwineime=enabled   # -Dwineime_cc=... for another compiler
./configure --with-wineime            # WINEIME_CC=... for another compiler
```

## Using an IME on Wine

imm32 of Wine loads the DLL named by `Ime File` of
`HKLM\System\CurrentControlSet\Control\Keyboard Layouts\<HKL>`, such
as `04110411`, from `system32` of the Wine prefix. The installers of
the IMEs don't write it. The installer of mzimeja doesn't finish on
Wine, so its files are copied into the prefix as in [Tests](#tests).
The installer of ATOK registers ATOK only for TSF, which Wine doesn't
have. Without the value, or when the DLL can't be loaded, Wine uses
its builtin IME silently, and the bridge answers Hello with `no-ime`
or `ime-not-loaded`.

The bridge writes it with `--register-ime`, in the X session where uim
runs, as Wine decides the keyboard layout from the keyboard of X:

```sh
WINEPREFIX=~/.wine-ime wine /usr/lib/x86_64-linux-gnu/uim/wineime-bridge.exe --register-ime
```

It writes the IME of `system32` as `Ime File` of the keyboard layout
that the bridge uses (see `--hkl`), and checks that imm32 loads it. The
IME is FILE of `--register-ime=FILE`, or one of the `.IME` of
`system32` that the bridge can load, which are for the same CPU as the
bridge, x64 by default:

- the only one, such as `mzimeja.ime`,
- the newest `ATOKnnW.IME` when all are ATOK, which may leave the IMEs
  of its older versions, or
- the registered one, so that `--register-ime` again doesn't change it.

Otherwise, such as with ATOK and mzimeja, FILE is needed.

| Option | |
|---|---|
| `--register-ime[=FILE]` | Writes `Ime File` and checks that the IME is loaded |
| `--unregister-ime` | Deletes `Ime File` |
| `--check-ime` | Shows `Ime File` and checks that the IME is loaded |

They take the keyboard layout from `--hkl`, print the result, and exit
with 0 on success, 1 on an error, or 2 when the IME isn't loaded. They
don't read stdin.

## Using the input method

Choose `wineime` in uim-pref, and set the Wine prefix of the IME in
the "wineime bridge" group (`wineime-wineprefix`). The input method
starts the bridge as below, with the other settings of the group:

```sh
env WINEPREFIX=~/.wine-atok LANG=ja_JP.UTF-8 LC_ALL=ja_JP.UTF-8 \
  WINEDEBUG=-all XMODIFIERS=@im=none \
  wine /usr/lib/x86_64-linux-gnu/uim/wineime-bridge.exe \
  --timeout=5000 --hello-timeout=30000
```

The other keys than the ones that turn it on and off, and toggle
hiragana and katakana, go to the IME, which uses its own key bindings.

The kana input (the toolbar, or
`default-widget_wineime_kana_input_method`) is done by uim with the
kana map of `japanese.scm`, for a Japanese or a US keyboard
(`wineime-keyboard-type-for-kana-input-method`). Each key goes to the
IME as its kana, and the IME is set to its own kana input
(`SetInputRule`): ATOK takes the kana, and mzimeja takes the key of
the kana layout of a Japanese keyboard. The yen key of a Japanese
keyboard is "ー" only when it comes as the yen key symbol: its
backslash can't be told from the one of the "ろ" key.

## Protocol (version 1)

### Format

- One S-expression a line, in UTF-8. The escapes in strings are `\"`
  `\\` `\n` `\r` `\t`.
- A request is `(EVENT_ID COMMAND ARGS...)`. EVENT_ID is an integer
  that comes back in the response.
- A response is `((event-id . N) ...)`.
- A failure is `((event-id . N)(error . SYMBOL)(message . "..."))`.
- The bridge writes nothing before the first request: `process-io`
  takes the first output of the child as a failure of exec.
- When its stdin is closed, the bridge deletes every context and exits
  with 0.

### Errors

| `error` | |
|---|---|
| `not-ready` | A request other than Hello came before Hello |
| `no-ime` | No keyboard layout has `Ime File`, or the one of `--hkl` isn't there or has none |
| `ime-not-loaded` | imm32 didn't load the DLL of the IME |
| `no-context` | No such context ID |
| `bad-request` | The request isn't well-formed |
| `unknown-command` | |
| `timeout` | The IME didn't answer in time (`--timeout`). The bridge exits with 3 after this response |
| `failed` | Something else |

### Requests

| Request | Response (besides event-id) |
|---|---|
| `(N Hello)` | `(uim-wineime-bridge . #t)(version . "2.0.1")(protocol . 1)(ime-file . "ATOK36W.IME")(hkl . "e0010411")(wine-version . "11.0")`. Loads the IME |
| `(N CreateContext)` | `(context-id . C)(output . OUTPUT)`. The IME of the context is on |
| `(N DeleteContext C)` | `(context-id . C)` |
| `(N PressKey C KEY MODS)` | `(context-id . C)(output . OUTPUT)` with `consumed` |
| `(N SelectCandidate C INDEX)` | The same without `consumed`. INDEX starts at 0. Moves the highlight without committing |
| `(N Submit C)` | The same. CPS_COMPLETE: commits what is being composed |
| `(N Cancel C)` | The same. CPS_CANCEL |
| `(N Revert C)` | The same. CPS_REVERT |
| `(N Convert C)` | The same. CPS_CONVERT |
| `(N SetOpen C #t/#f)` | The same. Turns the IME on or off (`ImmSetOpenStatus()`) |
| `(N SetConversionMode C MODE)` | The same. MODE is `hiragana` `katakana` `half-katakana` `full-ascii` `half-ascii`, or the bits of `IME_CMODE_*` as an integer. The other bits, such as `IME_CMODE_ROMAN`, are kept |
| `(N SetInputRule C RULE)` | The same. RULE is `roman` or `kana` (`IME_CMODE_ROMAN`) |
| `(N GetState C)` | The same. Changes nothing |
| `(N Quit)` | Nothing. Exits after the response |
| `(N DebugSleep MS)` | Nothing. Sleeps MS ms in the main thread, to test `--timeout`. Only with `--debug` |

### Keys (`PressKey`)

- `KEY` is the key from uim as is.
  - An integer is a character (Unicode). ASCII maps to the virtual
    key and scan code of the JP106 layout. A kana maps to the key of
    the kana layout of JP106, with the halfwidth katakana as the
    character.
  - A symbol is a key symbol of uim (the names of `uim/uim-key.c`):
    `return` `backspace` `left` `prior` `Henkan_Mode` `Muhenkan`
    `zenkaku-hankaku` `F1`–`F24` and so on.
  - A key that has no virtual key, such as `Multi_key`, doesn't go to
    the IME: the response has `(consumed . #f)`.
- `MODS` is a list of `shift` `ctrl` `alt` `meta` `super` `hyper`.
- For an IME with `IME_PROP_KBD_CHAR_FIRST`, such as ATOK, the
  character of the key goes in the upper 16 bits of the virtual key of
  `ImeToAsciiEx`. With Ctrl, a letter is a control character (Ctrl+A →
  U+0001). With Alt or the others, there's no character.
- The meaning of the keys is left to the key bindings of the IME.

### OUTPUT

```
((consumed . #t)                          ; PressKey only
 (result . "日本語")                        ; committed since the last response
 (preedit . ((cursor . 0)                  ; in code points
             (segments . ((target-converted . "今日は")
                          (converted . "いい")
                          (converted . "天気ですね")))))
 (candidates . ((kind . conversion)        ; or prediction while typing
                (count . 46)
                (selected . 0)             ; starts at 0
                (page-start . 0)
                (page-size . 9)
                (items . ("今日" "2026/11/26" ...))))
 (mode . ((open . #t)
          (input-mode . hiragana)          ; or direct while the IME is off
          (roman . #t)
          (conversion . 25)                ; IME_CMODE_* of ImmGetConversionStatus()
          (sentence . 8))))                ; IME_SMODE_*
```

- Each response has the whole state, not the difference. `preedit` is
  left out while nothing is composed, and `candidates` while the
  candidate list is closed.
- `mode` is always there. `input-mode` is `direct` while the IME is off,
  and otherwise one of the modes of `SetConversionMode` that the bits of
  `conversion` give. The IME of a new context is on, in the input mode
  that the IME keeps: mzimeja keeps it even between processes.
- `candidates` is the first candidate list of the IME
  (`ImmGetCandidateListW()` with 0), while the IME has it open
  (`IMN_OPENCANDIDATE`). The IME doesn't show its candidate window: uim
  shows it.
- `segments` are the clauses (GCS_COMPCLAUSE). The attribute of a
  segment is the one of its first character: `input`
  `target-converted` `converted` `target-notconverted` `input-error`
  `fixed-converted`.
- `result` and `preedit` may come together: a character typed while
  converting commits the conversion.
- What the IME commits between requests comes in `result` of the next
  response.

### Options

| Option | |
|---|---|
| `--timeout=MS` | Gives up when the IME doesn't answer a request in MS ms (5000 by default): writes a `timeout` error and exits with 3. uim restarts the bridge or falls back to the direct input |
| `--hello-timeout=MS` | The same for Hello, which loads the IME (30000 by default) |
| `--hkl=XXXXXXXX` | Uses the keyboard layout XXXXXXXX (hexadecimal, as `hkl` of Hello) instead of the first one with `Ime File` |
| `--register-ime[=FILE]`, `--unregister-ime`, `--check-ime` | Register the IME, and exit. See [Using an IME on Wine](#using-an-ime-on-wine) |
| `--verbose` | Writes the requests and responses to stderr |
| `--debug` | Enables `DebugSleep` |

## How the bridge works

- A key goes to the IME with `ImmProcessKey`, and then, if the IME
  takes it, to the IME's `ImeToAsciiEx` directly with a buffer of 64
  messages. Wine's `ImmTranslateMessage` drops all the messages when
  there are 10 or more, and takes the character from Wine's
  `ToUnicodeEx`, which ignores the kana lock.
- The preedit is read from the input context for every response,
  instead of being followed through the messages. Only the result
  string is taken from `WM_IME_COMPOSITION` (`GCS_RESULTSTR`).
- `SelectCandidate` sends `NI_SELECTCANDIDATESTR` with the candidate
  list 0, as `ImmNotifyIME()` documents, and again with 1 if the
  selection hasn't moved: mzimeja 1.0.1.7 takes the index from 1.
- Each context has a hidden window and an input context. The focus
  moves to the window of the context of each request.
- A watchdog thread checks the time of the request being handled, so
  that the bridge exits even when the IME hangs in the main thread.
- stdin is read by another thread, so that the main thread goes on
  handling the messages of the IME between requests.

## Tests

The tests in `test/` run the bridge on Wine with the IME of the Wine
prefix in `WINEIME_TEST_WINEPREFIX`, and are omitted without it. They
need Ruby and test-unit, and an X display for Wine such as Xvfb. The
IME has to convert "にほんご" to "日本語" by Space, as mzimeja and
ATOK do.

```sh
WINEIME_TEST_WINEPREFIX=$HOME/.wine-ime meson test -C build wineime-bridge
```

For example, mzimeja is installed into a Wine prefix as follows on
Wine 10.0. `mzimeja.ime` and the dictionaries are in `app/` of the
installer, which `innoextract` extracts.

- `app/x64/mzimeja.ime` goes to `C:\windows\system32`.
- `app/` goes to `C:\Program Files\mzimeja`, where mzimeja looks for
  the dictionaries.
- `"Ime File"="mzimeja.ime"` goes to
  `HKLM\System\CurrentControlSet\Control\Keyboard Layouts\04110411`,
  the Japanese keyboard layout that Wine uses in a Japanese locale such
  as `ja_JP.UTF-8`.

`WINE` is the command of Wine, `wine` by default.

`meson test -C build wineime-register-ime` runs the tests of
`--register-ime` with the same environment variables. They unregister
and register the IME in a copy of the Wine prefix.

`meson test -C build im` runs the tests of the input method in
`../test/im/test-wineime.rb` with the same environment variables. The
ones with fake bridges in Ruby run without them.

## License

BSD-3-Clause, the same as uim (see `COPYING` of uim).

The virtual keys and scan codes in `keymap.c` are the ones Microsoft
documents:

- the virtual keys: [Virtual-Key Codes](https://learn.microsoft.com/windows/win32/inputdev/virtual-key-codes),
  and VK_DBE_* of `ime.h` for the Japanese keys
  ([Virtual Key Codes (Compact 2013)](https://learn.microsoft.com/previous-versions/windows/embedded/ee504832(v=winembedded.80)));
- the scan codes: the Scan Codes table of
  [Keyboard Input Overview](https://learn.microsoft.com/windows/win32/inputdev/about-keyboard-input#scan-codes);
- which key of JP106 gives which virtual key and character, kana too:
  the JP106 layout kbd106 of
  [Windows-driver-samples](https://github.com/microsoft/Windows-driver-samples)
  (`input/layout/fe_kbds/jpn/106/kbd106.c`).

## Acknowledgements

wime by thomas (Copyright (C) 2008-2024, LGPL;
<https://thomas66.web.fc2.com/wime/>) runs a Windows IME on Wine and
shows it to Linux as a canna server, with GTK, Qt and XIM modules of
its own. It showed that ATOK works on Wine through IMM32, and how: a
hidden window and an input context for each client, the keys through
`ImmProcessKey`, the reconversion and the Japanese keys. wineime took
these ideas, not the code.
