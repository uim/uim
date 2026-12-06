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

This is the minimum bridge: it types keys and reads the preedit and the
committed string. The candidates, the input modes and the other
requests will come later.

## Files

| Path | What |
|---|---|
| `wineime-bridge.c` | The bridge (Win32/IMM32) |
| `sexp.[ch]` | Reads and writes the S-expressions (portable C) |
| `keymap.[ch]` | uim keys → virtual keys, scan codes and characters (portable C) |
| `test-sexp.c`, `test-keymap.c` | Unit tests of `sexp.c` and `keymap.c` |
| `test/` | Tests of the bridge with Wine and an IME |

## Building

`wineime-bridge.exe` is built when the C compiler of mingw-w64
(`gcc-mingw-w64-x86-64-win32` of Debian) is found, and installed into
the `pkglibdir` of uim, such as `/usr/lib/x86_64-linux-gnu/uim/`.

```sh
meson setup build -Dwineime=enabled   # -Dwineime_cc=... for another compiler
```

## Using an IME on Wine

imm32 of Wine loads the DLL named by `Ime File` of
`HKLM\System\CurrentControlSet\Control\Keyboard Layouts\<HKL>`, such
as `E0010411`, from `system32` of the Wine prefix. The installer of
ATOK doesn't write it, as it registers ATOK only for TSF, which Wine
doesn't have. Without it, or when the DLL can't be loaded, Wine uses
its builtin IME silently, and the bridge answers Hello with `no-ime`
or `ime-not-loaded`.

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
| `no-ime` | No keyboard layout has `Ime File` |
| `ime-not-loaded` | imm32 didn't load the DLL of the IME |
| `no-context` | No such context ID |
| `bad-request` | The request isn't well-formed |
| `unknown-command` | |
| `failed` | Something else |

### Requests

| Request | Response (besides event-id) |
|---|---|
| `(N Hello)` | `(uim-wineime-bridge . #t)(version . "2.0.1")(protocol . 1)(ime-file . "ATOK36W.IME")(hkl . "e0010411")(wine-version . "11.0")`. Loads the IME |
| `(N CreateContext)` | `(context-id . C)(output . OUTPUT)`. The IME of the context is on |
| `(N DeleteContext C)` | `(context-id . C)` |
| `(N PressKey C KEY MODS)` | `(context-id . C)(output . OUTPUT)` with `consumed` |
| `(N Quit)` | Nothing. Exits after the response |

### Keys (`PressKey`)

- `KEY` is the key from uim as is.
  - An integer is a character (Unicode). ASCII maps to the virtual
    key and scan code of the JP106 layout.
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
                          (converted . "天気ですね"))))))
```

- Each response has the whole preedit, not the difference. `preedit`
  is left out while nothing is composed.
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
| `--verbose` | Writes the requests and responses to stderr |

## How the bridge works

- A key goes to the IME with `ImmProcessKey`, and then, if the IME
  takes it, to the IME's `ImeToAsciiEx` directly with a buffer of 64
  messages. Wine's `ImmTranslateMessage` drops all the messages when
  there are 10 or more, and takes the character from Wine's
  `ToUnicodeEx`, which ignores the kana lock.
- The preedit is read from the input context for every response,
  instead of being followed through the messages. Only the result
  string is taken from `WM_IME_COMPOSITION` (`GCS_RESULTSTR`).
- Each context has a hidden window and an input context. The focus
  moves to the window of the context of each request.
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
