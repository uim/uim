/*
 * Copyright (c) 2026 uim Project https://github.com/uim/uim
 *
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 * 3. Neither the name of authors nor the names of its contributors
 *    may be used to endorse or promote products derived from this software
 *    without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS
 * IS'' AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
 * THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
 * PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR
 * CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
 * EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
 * PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS;
 * OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
 * WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
 * OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF
 * ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

/*
 * wineime-bridge.c - a bridge between uim and an IMM32 IME on Wine
 *
 * uim starts this program through wine and talks to it with one
 * S-expression per line on stdin/stdout. See README.md for the protocol.
 *
 *  - Nothing is written to stdout until the first request (N Hello), as
 *    process-io of uim takes the first output of the child as a failed
 *    exec.
 *  - Keys are given to the IME by ImmProcessKey and, if the IME takes
 *    them, by calling ImeToAsciiEx of the IME directly. ImmTranslateMessage
 *    of Wine handles only 10 messages and decides the character with
 *    ToUnicodeEx of Wine.
 *  - The preedit is read from the IMC for each response, not from the
 *    messages. Only the committed string is taken from
 *    WM_IME_COMPOSITION (GCS_RESULTSTR) and kept until the response.
 *  - If a request takes longer than --timeout, the IME is taken as hung:
 *    the bridge writes an error response and exits. uim restarts it or
 *    falls back to the direct input.
 *
 * It's built by the C compiler of mingw-w64. See meson.build.
 */
#ifndef UNICODE
#  define UNICODE
#endif
#ifndef _UNICODE
#  define _UNICODE
#endif
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <imm.h>

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include <wctype.h>

#include "keymap.h"
#include "sexp.h"

#define BRIDGE_NAME "wineime-bridge"
/* uim's version, given by the build system */
#ifndef PACKAGE_VERSION
#  error "PACKAGE_VERSION isn't defined"
#endif
#define BRIDGE_VERSION   PACKAGE_VERSION
#define PROTOCOL_VERSION 1

/* constants of immdev.h of the DDK, which mingw-w64 may not have */
#ifndef IME_PROP_KBD_CHAR_FIRST
#  define IME_PROP_KBD_CHAR_FIRST 0x0002
#endif
#ifndef ISC_SHOWUIALL
#  define ISC_SHOWUIALL 0xC000000FUL
#endif
typedef struct
{
  UINT message;
  WPARAM wParam;
  LPARAM lParam;
} XTRANSMSG;
#define MSGBUF_SIZE 64
typedef struct
{
  UINT uMsgCount;
  XTRANSMSG TransMsg[MSGBUF_SIZE];
} XTRANSMSGLIST;
typedef UINT(WINAPI *PImeToAsciiEx)(
  UINT, UINT, const BYTE *, XTRANSMSGLIST *, UINT, HIMC);
/* exported by imm32 but not in imm.h: a private API that user32 calls */
BOOL WINAPI ImmProcessKey(HWND, HKL, UINT, LPARAM, DWORD);

/* modifiers of uim */
enum {
  MOD_SHIFT_ = 1,
  MOD_CTRL_ = 2,
  MOD_ALT_ = 4,
  MOD_META_ = 8,
  MOD_SUPER_ = 16,
  MOD_HYPER_ = 32
};

typedef struct ctx
{
  int id;
  HWND hwnd;
  HIMC himc;
  WCHAR *result; /* the committed string not given to uim yet */
  int result_len, result_cap;
  DWORD cand_open; /* candidate lists opened by IMN_OPENCANDIDATE and not
                      closed by IMN_CLOSECANDIDATE */
  struct ctx *next;
} ctx;

static struct
{
  HINSTANCE hinst;
  HKL hkl;
  DWORD prop;
  HMODULE imemod;
  PImeToAsciiEx to_ascii;
  WCHAR ime_file[MAX_PATH];
  BOOL ready;
  ctx *ctxs;
  int next_id;
  ctx *active;
  BYTE kstate[256];
  BOOL verbose, debug;
  const WCHAR *hkl_str;
  DWORD timeout_ms, hello_timeout_ms;
  /* the request being handled, for the watchdog */
  volatile LONG busy_since, busy_limit;
  long long cur_event;
  volatile LONG exiting; /* no response is written while exiting */
  HANDLE out, err;
  CRITICAL_SECTION out_lock; /* the watchdog writes too */
  /* the queue of the lines of stdin */
  CRITICAL_SECTION qlock;
  HANDLE qevent;
  struct line
  {
    struct line *next;
    char *text;
    size_t len;
  } *qhead, **qtail;
  BOOL qeof;
} G;

/* ---------- output ---------- */

static void
write_all(HANDLE h, const char *s, size_t n)
{
  while (n > 0) {
    DWORD w = 0;
    if (!WriteFile(h, s, (DWORD)(n > 65536 ? 65536 : n), &w, NULL) || w == 0)
      return;
    s += w;
    n -= w;
  }
}

static void
write_line(const char *s, size_t n)
{
  EnterCriticalSection(&G.out_lock);
  write_all(G.out, s, n);
  write_all(G.out, "\n", 1);
  LeaveCriticalSection(&G.out_lock);
}

static void
logmsg(const char *fmt, ...)
{
  char buf[2048];
  va_list ap;
  int n;
  va_start(ap, fmt);
  n = vsnprintf(buf, sizeof buf - 1, fmt, ap);
  va_end(ap);
  if (n < 0)
    return;
  if (n > (int)sizeof buf - 2)
    n = (int)sizeof buf - 2;
  buf[n++] = '\n';
  write_all(G.err, BRIDGE_NAME ": ", sizeof BRIDGE_NAME + 1);
  write_all(G.err, buf, (size_t)n);
}

/* Writes UTF-16 as a string of S-expressions in UTF-8. */
static void
sb_put_wqstr(sbuf *b, const WCHAR *w, int n)
{
  int len;
  char stackbuf[1024], *u = stackbuf;
  if (n <= 0) {
    sb_puts(b, "\"\"");
    return;
  }
  len = WideCharToMultiByte(CP_UTF8, 0, w, n, NULL, 0, NULL, NULL);
  if (len <= 0) {
    sb_puts(b, "\"\"");
    return;
  }
  if (len > (int)sizeof stackbuf && !(u = malloc((size_t)len))) {
    sb_puts(b, "\"\"");
    return;
  }
  WideCharToMultiByte(CP_UTF8, 0, w, n, u, len, NULL, NULL);
  sb_put_qstr(b, u, (size_t)len);
  if (u != stackbuf)
    free(u);
}

/* Converts a position in UTF-16 to the number of code points. */
static int
codepoints(const WCHAR *w, int n)
{
  int i, cp = 0;
  for (i = 0; i < n; i++)
    if (!(w[i] >= 0xDC00 && w[i] <= 0xDFFF))
      cp++;
  return cp;
}

/* ---------- contexts ---------- */

static ctx *
ctx_find(int id)
{
  ctx *c;
  for (c = G.ctxs; c; c = c->next)
    if (c->id == id)
      return c;
  return NULL;
}

static void
ctx_append_result(ctx *c, const WCHAR *w, int n)
{
  if (n <= 0)
    return;
  if (c->result_len + n > c->result_cap) {
    int cap = c->result_cap ? c->result_cap : 64;
    WCHAR *nr;
    while (cap < c->result_len + n)
      cap *= 2;
    if (!(nr = realloc(c->result, (size_t)cap * sizeof(WCHAR))))
      return;
    c->result = nr;
    c->result_cap = cap;
  }
  memcpy(c->result + c->result_len, w, (size_t)n * sizeof(WCHAR));
  c->result_len += n;
}

static void
drain_messages(void)
{
  MSG m;
  int guard = 0;
  while (guard++ < 10000 && PeekMessageW(&m, NULL, 0, 0, PM_REMOVE)) {
    if (m.message == WM_QUIT)
      continue;
    DispatchMessageW(&m);
  }
}

static void
ctx_activate(ctx *c)
{
  if (G.active == c && GetFocus() == c->hwnd)
    return;
  SetFocus(c->hwnd);
  CreateCaret(c->hwnd, NULL, 1, 16);
  G.active = c;
  drain_messages();
}

/* The IME doesn't show its own windows for the composition and the
 * candidates: uim shows them. */
static LRESULT CALLBACK
wndproc(HWND h, UINT msg, WPARAM wp, LPARAM lp)
{
  ctx *c = (ctx *)GetWindowLongPtrW(h, GWLP_USERDATA);
  switch (msg) {
  case WM_IME_SETCONTEXT:
    lp &= ~(LPARAM)(ULONG_PTR)ISC_SHOWUIALL;
    return DefWindowProcW(h, msg, wp, lp);
  case WM_IME_STARTCOMPOSITION:
  case WM_IME_ENDCOMPOSITION:
    return 0;
  case WM_IME_COMPOSITION:
    if (c && (lp & GCS_RESULTSTR)) {
      LONG bytes = ImmGetCompositionStringW(c->himc, GCS_RESULTSTR, NULL, 0);
      if (bytes > 0) {
        WCHAR *w = malloc((size_t)bytes + sizeof(WCHAR));
        if (w) {
          LONG got =
            ImmGetCompositionStringW(c->himc, GCS_RESULTSTR, w, (DWORD)bytes);
          if (got > 0)
            ctx_append_result(c, w, (int)(got / (LONG)sizeof(WCHAR)));
          free(w);
        }
      }
    }
    /* DefWindowProc would make WM_IME_CHAR from it. */
    return 0;
  case WM_IME_NOTIFY:
    if (c) {
      if (wp == IMN_OPENCANDIDATE || wp == IMN_CHANGECANDIDATE)
        c->cand_open |= (DWORD)lp;
      else if (wp == IMN_CLOSECANDIDATE)
        c->cand_open &= ~(DWORD)lp;
    }
    if (wp == IMN_OPENCANDIDATE || wp == IMN_CHANGECANDIDATE ||
        wp == IMN_CLOSECANDIDATE)
      return 0;
    return DefWindowProcW(h, msg, wp, lp);
  case WM_IME_REQUEST:
    return 0;
  case WM_IME_CHAR:
  case WM_CHAR:
    return 0;
  }
  return DefWindowProcW(h, msg, wp, lp);
}

static ctx *
ctx_create(void)
{
  ctx *c = calloc(1, sizeof *c);
  if (!c)
    return NULL;
  c->hwnd = CreateWindowExW(0,
                            L"WineimeBridge",
                            L"wineime-bridge",
                            WS_POPUP,
                            0,
                            0,
                            1,
                            1,
                            NULL,
                            NULL,
                            G.hinst,
                            NULL);
  if (!c->hwnd) {
    free(c);
    return NULL;
  }
  SetWindowLongPtrW(c->hwnd, GWLP_USERDATA, (LONG_PTR)c);
  c->himc = ImmCreateContext();
  if (!c->himc) {
    DestroyWindow(c->hwnd);
    free(c);
    return NULL;
  }
  ImmAssociateContext(c->hwnd, c->himc);
  c->id = G.next_id++;
  c->next = G.ctxs;
  G.ctxs = c;
  ctx_activate(c);
  ImmSetOpenStatus(c->himc, TRUE);
  drain_messages();
  return c;
}

static void
ctx_delete(ctx *c)
{
  ctx **pp;
  ImmNotifyIME(c->himc, NI_COMPOSITIONSTR, CPS_CANCEL, 0);
  drain_messages();
  for (pp = &G.ctxs; *pp; pp = &(*pp)->next)
    if (*pp == c) {
      *pp = c->next;
      break;
    }
  if (G.active == c)
    G.active = NULL;
  ImmAssociateContext(c->hwnd, NULL);
  ImmDestroyContext(c->himc);
  SetWindowLongPtrW(c->hwnd, GWLP_USERDATA, 0);
  DestroyWindow(c->hwnd);
  drain_messages();
  free(c->result);
  free(c);
}

/* ---------- keys ---------- */

static unsigned
parse_mods(const sx *list)
{
  unsigned m = 0;
  for (; list && list->t == SX_PAIR; list = list->cdr) {
    const sx *x = list->car;
    if (sx_is_sym(x, "shift"))
      m |= MOD_SHIFT_;
    else if (sx_is_sym(x, "ctrl") || sx_is_sym(x, "control"))
      m |= MOD_CTRL_;
    else if (sx_is_sym(x, "alt"))
      m |= MOD_ALT_;
    else if (sx_is_sym(x, "meta"))
      m |= MOD_META_;
    else if (sx_is_sym(x, "super"))
      m |= MOD_SUPER_;
    else if (sx_is_sym(x, "hyper"))
      m |= MOD_HYPER_;
  }
  return m;
}

/* Gives a key press to the IME. TRUE if the IME took it. */
static BOOL
feed_key(ctx *c, const wineime_key *k, unsigned mods, uint16_t ch)
{
  BYTE st[256];
  LPARAM lp;
  BOOL eaten, shift = (mods & MOD_SHIFT_) || k->shift;
  ctx_activate(c);
  memcpy(st, G.kstate, sizeof st);
  if (shift)
    st[VK_SHIFT] = st[VK_LSHIFT] = 0x80;
  if (mods & MOD_CTRL_)
    st[VK_CONTROL] = st[VK_LCONTROL] = 0x80;
  if (mods & MOD_ALT_)
    st[VK_MENU] = st[VK_LMENU] = 0x80;
  st[k->vk & 0xff] |= 0x80;
  SetKeyboardState(st);
  lp = 1 | ((LPARAM)(k->sc & 0xff) << 16) | (k->ext ? ((LPARAM)1 << 24) : 0) |
       ((mods & MOD_ALT_) ? ((LPARAM)1 << 29) : 0);
  eaten = ImmProcessKey(c->hwnd, G.hkl, k->vk, lp, 0);
  if (eaten && G.to_ascii) {
    XTRANSMSGLIST list;
    UINT v = k->vk, scan = (UINT)((lp >> 16) & 0xffff), n, i;
    if (G.prop & IME_PROP_KBD_CHAR_FIRST)
      v = MAKELONG(k->vk, ch);
    memset(&list, 0, sizeof list);
    list.uMsgCount = MSGBUF_SIZE;
    n = G.to_ascii(v, scan, st, &list, 0, c->himc);
    for (i = 0; i < n && i < MSGBUF_SIZE; i++)
      PostMessageW(c->hwnd,
                   list.TransMsg[i].message,
                   list.TransMsg[i].wParam,
                   list.TransMsg[i].lParam);
    if (n > MSGBUF_SIZE)
      logmsg("ImeToAsciiEx returned %u messages (buffer %d)", n, MSGBUF_SIZE);
    if (G.verbose)
      logmsg("vk=%#x ch=U+%04X -> %u msgs", k->vk, ch, n);
  }
  drain_messages();
  SetKeyboardState(G.kstate);
  return eaten;
}

/* ---------- state ---------- */

static const char *
attr_name(BYTE a)
{
  switch (a) {
  case ATTR_INPUT:
    return "input";
  case ATTR_TARGET_CONVERTED:
    return "target-converted";
  case ATTR_CONVERTED:
    return "converted";
  case ATTR_TARGET_NOTCONVERTED:
    return "target-notconverted";
  case ATTR_INPUT_ERROR:
    return "input-error";
  case ATTR_FIXEDCONVERTED:
    return "fixed-converted";
  }
  return "unknown";
}

static WCHAR *
get_comp(HIMC himc, DWORD idx, int *n)
{
  LONG bytes = ImmGetCompositionStringW(himc, idx, NULL, 0);
  WCHAR *w;
  *n = 0;
  if (bytes <= 0)
    return NULL;
  if (!(w = calloc((size_t)bytes / sizeof(WCHAR) + 1, sizeof(WCHAR))))
    return NULL;
  bytes = ImmGetCompositionStringW(himc, idx, w, (DWORD)bytes);
  *n = bytes > 0 ? (int)(bytes / (LONG)sizeof(WCHAR)) : 0;
  return w;
}

static void
put_preedit(sbuf *b, ctx *c, BOOL *converting)
{
  int n = 0, i;
  WCHAR *comp = get_comp(c->himc, GCS_COMPSTR, &n);
  BYTE *attr = NULL;
  DWORD *clause = NULL;
  LONG an = 0, cb = 0, cur;
  int nclause;

  *converting = FALSE;
  if (!comp || n == 0) {
    free(comp);
    return;
  }
  an = ImmGetCompositionStringW(c->himc, GCS_COMPATTR, NULL, 0);
  if (an > 0 && (attr = calloc((size_t)an, 1)))
    an = ImmGetCompositionStringW(c->himc, GCS_COMPATTR, attr, (DWORD)an);
  if (an < 0 || !attr)
    an = 0;
  cb = ImmGetCompositionStringW(c->himc, GCS_COMPCLAUSE, NULL, 0);
  if (cb > 0 && (clause = calloc((size_t)cb, 1)))
    cb = ImmGetCompositionStringW(c->himc, GCS_COMPCLAUSE, clause, (DWORD)cb);
  if (cb < 0)
    cb = 0;
  nclause = clause ? (int)(cb / (LONG)sizeof(DWORD)) : 0;
  cur = ImmGetCompositionStringW(c->himc, GCS_CURSORPOS, NULL, 0);
  if (cur < 0)
    cur = 0;
  if (cur > n)
    cur = n;

  for (i = 0; i < an && i < n; i++)
    if (attr[i] != ATTR_INPUT)
      *converting = TRUE;

  sb_printf(b,
            "(preedit . ((cursor . %d)(segments . (",
            codepoints(comp, (int)cur));
  if (nclause >= 2) {
    int k;
    for (k = 0; k + 1 < nclause; k++) {
      int s = (int)clause[k], e = (int)clause[k + 1];
      if (s < 0)
        s = 0;
      if (e > n)
        e = n;
      if (e <= s)
        continue;
      sb_printf(b, "(%s . ", attr_name(s < an ? attr[s] : ATTR_INPUT));
      sb_put_wqstr(b, comp + s, e - s);
      sb_putc(b, ')');
    }
  } else {
    int s = 0;
    while (s < n) {
      BYTE a = s < an ? attr[s] : ATTR_INPUT;
      int e = s + 1;
      while (e < n && (e < an ? attr[e] : ATTR_INPUT) == a)
        e++;
      sb_printf(b, "(%s . ", attr_name(a));
      sb_put_wqstr(b, comp + s, e - s);
      sb_putc(b, ')');
      s = e;
    }
  }
  sb_puts(b, "))))");
  free(comp);
  free(attr);
  free(clause);
}

/* dwSelection of the first candidate list, or -1 */
static long long
cand_selection(ctx *c)
{
  DWORD size;
  CANDIDATELIST *cl;
  long long sel = -1;
  if (!(c->cand_open & 1))
    return -1;
  size = ImmGetCandidateListW(c->himc, 0, NULL, 0);
  if (size < sizeof(CANDIDATELIST) || !(cl = calloc(1, size)))
    return -1;
  if (ImmGetCandidateListW(c->himc, 0, cl, size) && cl->dwCount > 0)
    sel = cl->dwSelection;
  free(cl);
  return sel;
}

static void
put_candidates(sbuf *b, ctx *c, BOOL converting)
{
  DWORD size, k;
  CANDIDATELIST *cl;
  if (!(c->cand_open & 1))
    return;
  size = ImmGetCandidateListW(c->himc, 0, NULL, 0);
  if (size < sizeof(CANDIDATELIST) || !(cl = calloc(1, size)))
    return;
  if (ImmGetCandidateListW(c->himc, 0, cl, size) == 0 || cl->dwCount == 0) {
    free(cl);
    return;
  }
  sb_printf(b,
            "(candidates . ((kind . %s)(count . %lu)(selected . "
            "%lu)(page-start . %lu)(page-size . %lu)(items . (",
            converting ? "conversion" : "prediction",
            (unsigned long)cl->dwCount,
            (unsigned long)cl->dwSelection,
            (unsigned long)cl->dwPageStart,
            (unsigned long)cl->dwPageSize);
  for (k = 0; k < cl->dwCount; k++) {
    DWORD off;
    const WCHAR *w;
    if ((BYTE *)&cl->dwOffset[k] + sizeof(DWORD) > (BYTE *)cl + size)
      break;
    off = cl->dwOffset[k];
    if (off >= size)
      break;
    w = (const WCHAR *)((BYTE *)cl + off);
    if (k)
      sb_putc(b, ' ');
    sb_put_wqstr(b, w, (int)wcsnlen(w, (size - off) / sizeof(WCHAR)));
  }
  sb_puts(b, "))))");
  free(cl);
}

static const char *
input_mode_name(BOOL open, DWORD conv)
{
  if (!open)
    return "direct";
  if (conv & IME_CMODE_NATIVE) {
    if (conv & IME_CMODE_KATAKANA)
      return (conv & IME_CMODE_FULLSHAPE) ? "katakana" : "half-katakana";
    return "hiragana";
  }
  return (conv & IME_CMODE_FULLSHAPE) ? "full-ascii" : "half-ascii";
}

static void
put_mode(sbuf *b, ctx *c)
{
  DWORD conv = 0, sent = 0;
  BOOL open = ImmGetOpenStatus(c->himc);
  ImmGetConversionStatus(c->himc, &conv, &sent);
  sb_printf(b,
            "(mode . ((open . %s)(input-mode . %s)(roman . %s)(conversion . "
            "%lu)(sentence . %lu)))",
            open ? "#t" : "#f",
            input_mode_name(open, conv),
            (conv & IME_CMODE_ROMAN) ? "#t" : "#f",
            (unsigned long)conv,
            (unsigned long)sent);
}

/* Writes (output . (...)). If CONSUMED is negative, consumed isn't
 * written. */
static void
put_output(sbuf *b, ctx *c, int consumed)
{
  BOOL converting = FALSE;
  sb_puts(b, "(output . (");
  if (consumed >= 0)
    sb_printf(b, "(consumed . %s)", consumed ? "#t" : "#f");
  if (c->result_len > 0) {
    sb_puts(b, "(result . ");
    sb_put_wqstr(b, c->result, c->result_len);
    sb_putc(b, ')');
    c->result_len = 0;
  }
  put_preedit(b, c, &converting);
  put_candidates(b, c, converting);
  put_mode(b, c);
  sb_puts(b, "))");
}

/* ---------- loading the IME ---------- */

/*
 * Uses the keyboard layout of --hkl=XXXXXXXX, in hexadecimal as hkl of
 * Hello. It's searched in the loaded layouts and loaded if it isn't.
 * LoadKeyboardLayoutW of Wine returns the default layout if it can't load
 * the given one, so the returned one is checked. This never switches to
 * another layout.
 */
static const char *
use_given_hkl(char *msg, size_t msgsz)
{
  char u8[64];
  WCHAR *end;
  unsigned long v = wcstoul(G.hkl_str, &end, 16);
  HKL list[32], h = NULL;
  int n = GetKeyboardLayoutList(32, list), i;
  WideCharToMultiByte(CP_UTF8, 0, G.hkl_str, -1, u8, sizeof u8, NULL, NULL);
  if (!G.hkl_str[0] || *end || v == 0 || v > 0xFFFFFFFFul) {
    snprintf(msg,
             msgsz,
             "--hkl=%s isn't a keyboard layout (8 hexadecimal digits, as hkl "
             "of Hello)",
             u8);
    return "no-ime";
  }
  for (i = 0; i < n && !h; i++)
    if ((DWORD)(ULONG_PTR)list[i] == (DWORD)v)
      h = list[i];
  if (!h) {
    h = LoadKeyboardLayoutW(G.hkl_str, KLF_ACTIVATE);
    if (h && (DWORD)(ULONG_PTR)h != (DWORD)v)
      h = NULL;
  }
  if (h) {
    ActivateKeyboardLayout(h, 0);
    if ((DWORD)(ULONG_PTR)GetKeyboardLayout(0) != (DWORD)v)
      h = NULL;
  }
  if (!h) {
    snprintf(msg, msgsz, "keyboard layout %s (--hkl) isn't available", u8);
    return "no-ime";
  }
  G.hkl = h;
  if (!ImmGetIMEFileNameW(G.hkl, NULL, 0)) {
    snprintf(msg,
             msgsz,
             "keyboard layout %s (--hkl) has no \"Ime File\" under "
             "HKLM\\System\\CurrentControlSet\\Control\\Keyboard Layouts",
             u8);
    return "no-ime";
  }
  return NULL;
}

/*
 * The layout that the bridge uses without --hkl: the current one if it
 * has "Ime File", or the first one with it, or the current one. ImmIsIME
 * of Wine is always TRUE, so this looks for "Ime File". This doesn't
 * load the IME.
 */
static HKL
default_layout(const char **why)
{
  HKL list[32];
  int n = GetKeyboardLayoutList(32, list), i;
  HKL cur = GetKeyboardLayout(0);
  *why = "the current layout, which has \"Ime File\"";
  if (ImmGetIMEFileNameW(cur, NULL, 0))
    return cur;
  *why = "the layout that has \"Ime File\"";
  for (i = 0; i < n; i++)
    if (ImmGetIMEFileNameW(list[i], NULL, 0))
      return list[i];
  *why = "the current layout";
  return cur;
}

static const char *
ime_init(char *msg, size_t msgsz)
{
  WCHAR f[MAX_PATH] = {0};
  if (G.hkl_str) {
    const char *e = use_given_hkl(msg, msgsz);
    if (e)
      return e;
  } else {
    const char *why;
    HKL h = default_layout(&why);
    if (h != GetKeyboardLayout(0))
      ActivateKeyboardLayout(h, 0);
    G.hkl = GetKeyboardLayout(0);
  }
  if (!ImmGetIMEFileNameW(G.hkl, f, MAX_PATH)) {
    snprintf(
      msg,
      msgsz,
      "no \"Ime File\" under "
      "HKLM\\System\\CurrentControlSet\\Control\\Keyboard Layouts\\%08lx",
      (unsigned long)(ULONG_PTR)G.hkl);
    return "no-ime";
  }
  G.prop = ImmGetProperty(G.hkl, IGP_PROPERTY); /* the IME is loaded here */
  wcsncpy(G.ime_file, f, MAX_PATH - 1);
  G.imemod = GetModuleHandleW(f);
  if (!G.imemod) {
    /* Wine silently switches to its builtin IME if it can't load the
     * .IME. */
    DWORD err;
    HMODULE m;
    char u8[MAX_PATH];
    SetLastError(0);
    m = LoadLibraryW(f);
    err = GetLastError();
    WideCharToMultiByte(CP_UTF8, 0, f, -1, u8, sizeof u8, NULL, NULL);
    snprintf(msg,
             msgsz,
             "imm32 did not load %s of keyboard layout %08lx (LoadLibrary: %s, "
             "error %lu)",
             u8,
             (unsigned long)(ULONG_PTR)G.hkl,
             m ? "ok" : "failed",
             (unsigned long)err);
    return "ime-not-loaded";
  }
  G.to_ascii = (PImeToAsciiEx)(void *)GetProcAddress(G.imemod, "ImeToAsciiEx");
  if (!G.to_ascii) {
    snprintf(msg, msgsz, "the IME has no ImeToAsciiEx");
    return "ime-not-loaded";
  }
  G.ready = TRUE;
  return NULL;
}

static void
put_hello(sbuf *b)
{
  char hkl[16];
  HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
  const char *(CDECL * wine_get_version)(void) =
    ntdll ? (const char *(CDECL *)(void))(
              void *)GetProcAddress(ntdll, "wine_get_version")
          : NULL;
  snprintf(hkl, sizeof hkl, "%08lx", (unsigned long)(ULONG_PTR)G.hkl);
  sb_printf(
    b,
    "(uim-wineime-bridge . #t)(version . \"%s\")(protocol . %d)(ime-file . ",
    BRIDGE_VERSION,
    PROTOCOL_VERSION);
  sb_put_wqstr(b, G.ime_file, (int)wcslen(G.ime_file));
  sb_printf(b, ")(hkl . \"%s\")", hkl);
  if (wine_get_version) {
    const char *v = wine_get_version();
    sb_puts(b, "(wine-version . ");
    sb_put_qstr(b, v, strlen(v));
    sb_putc(b, ')');
  }
}

/* ---------- requests ---------- */

static DWORD
conv_from_symbol(const sx *x, DWORD cur, BOOL *ok)
{
  DWORD keep =
    cur & ~(DWORD)(IME_CMODE_NATIVE | IME_CMODE_KATAKANA | IME_CMODE_FULLSHAPE);
  *ok = TRUE;
  if (sx_is_sym(x, "hiragana"))
    return keep | IME_CMODE_NATIVE | IME_CMODE_FULLSHAPE;
  if (sx_is_sym(x, "katakana"))
    return keep | IME_CMODE_NATIVE | IME_CMODE_FULLSHAPE | IME_CMODE_KATAKANA;
  if (sx_is_sym(x, "half-katakana"))
    return keep | IME_CMODE_NATIVE | IME_CMODE_KATAKANA;
  if (sx_is_sym(x, "full-ascii"))
    return keep | IME_CMODE_FULLSHAPE;
  if (sx_is_sym(x, "half-ascii"))
    return keep;
  if (x && x->t == SX_INT)
    return (DWORD)x->i;
  *ok = FALSE;
  return cur;
}

static void
reply_error(sbuf *b, const char *sym, const char *fmt, ...)
{
  char m[512];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(m, sizeof m, fmt, ap);
  va_end(ap);
  sb_printf(b, "(error . %s)(message . ", sym);
  sb_put_qstr(b, m, strlen(m));
  sb_putc(b, ')');
}

static BOOL
get_int(const sx *x, long long *v)
{
  if (!x || x->t != SX_INT)
    return FALSE;
  *v = x->i;
  return TRUE;
}

/* Handles the request REQ and writes the response after event-id to B.
 * TRUE to exit. */
static BOOL
dispatch(const sx *req, sbuf *b)
{
  const sx *cmd = sx_nth(req, 1);
  int argc = sx_length(req) - 2;
  const char *name = cmd->s;
  ctx *c = NULL;
  long long id = 0, v = 0;

  if (!strcmp(name, "Hello")) {
    if (!G.ready) {
      char m[1024];
      const char *e = ime_init(m, sizeof m);
      if (e) {
        reply_error(b, e, "%s", m);
        return FALSE;
      }
    }
    put_hello(b);
    return FALSE;
  }
  if (!strcmp(name, "Quit"))
    return TRUE;
  if (!G.ready) {
    reply_error(b, "not-ready", "send Hello first");
    return FALSE;
  }

  if (!strcmp(name, "CreateContext")) {
    if (!(c = ctx_create())) {
      reply_error(b, "failed", "cannot create a context");
      return FALSE;
    }
    sb_printf(b, "(context-id . %d)", c->id);
    put_output(b, c, -1);
    return FALSE;
  }
  if (!strcmp(name, "DebugSleep")) {
    if (!G.debug) {
      reply_error(b, "unknown-command", "DebugSleep needs --debug");
      return FALSE;
    }
    if (get_int(sx_nth(req, 2), &v))
      Sleep((DWORD)v);
    return FALSE;
  }

  /* the following take a context */
  {
    static const char *const ctx_commands[] = {
      "DeleteContext",
      "PressKey",
      "SelectCandidate",
      "Submit",
      "Cancel",
      "Revert",
      "Convert",
      "SetOpen",
      "SetConversionMode",
      "SetInputRule",
      "GetState",
    };
    size_t i;
    for (i = 0; i < sizeof ctx_commands / sizeof ctx_commands[0]; i++)
      if (!strcmp(name, ctx_commands[i]))
        break;
    if (i == sizeof ctx_commands / sizeof ctx_commands[0]) {
      reply_error(b, "unknown-command", "unknown command %s", name);
      return FALSE;
    }
  }
  if (!get_int(sx_nth(req, 2), &id) || !(c = ctx_find((int)id))) {
    reply_error(b, "no-context", "no such context");
    return FALSE;
  }
  sb_printf(b, "(context-id . %d)", c->id);

  if (!strcmp(name, "DeleteContext")) {
    ctx_delete(c);
    return FALSE;
  }
  if (!strcmp(name, "PressKey")) {
    const sx *key = sx_nth(req, 3), *mods = sx_nth(req, 4);
    wineime_key k;
    unsigned m;
    uint16_t ch;
    BOOL ok;
    if (argc < 2) {
      reply_error(b, "bad-request", "PressKey CONTEXT KEY [MODIFIERS]");
      return FALSE;
    }
    if (key->t == SX_INT)
      ok = key->i >= 0 && key->i <= 0x10FFFF &&
           wineime_key_from_char((uint32_t)key->i, &k);
    else if (key->t == SX_SYM)
      ok = wineime_key_from_name(key->s, &k);
    else
      ok = FALSE;
    if (!ok) {
      /* A key without VK isn't given to the IME. */
      put_output(b, c, 0);
      return FALSE;
    }
    m = sx_is_list(mods) ? parse_mods(mods) : 0;
    ch = k.ch;
    if (m & MOD_CTRL_)
      ch = (k.vk >= 'A' && k.vk <= 'Z') ? (uint16_t)(k.vk - 'A' + 1) : 0;
    if (m & (MOD_ALT_ | MOD_META_ | MOD_SUPER_ | MOD_HYPER_))
      ch = 0;
    put_output(b, c, feed_key(c, &k, m, ch) ? 1 : 0);
    return FALSE;
  }
  if (!strcmp(name, "SelectCandidate")) {
    if (!get_int(sx_nth(req, 3), &v) || v < 0) {
      reply_error(b, "bad-request", "SelectCandidate CONTEXT INDEX");
      return FALSE;
    }
    ctx_activate(c);
    ImmNotifyIME(c->himc, NI_SELECTCANDIDATESTR, 0, (DWORD)v);
    drain_messages();
    /* mzimeja 1.0.1.7 takes the index of the candidate list from 1, not
     * from 0 as ImmNotifyIME() documents. */
    if (cand_selection(c) != (long long)v) {
      ImmNotifyIME(c->himc, NI_SELECTCANDIDATESTR, 1, (DWORD)v);
      drain_messages();
    }
    put_output(b, c, -1);
    return FALSE;
  }
  if (!strcmp(name, "Submit") || !strcmp(name, "Cancel") ||
      !strcmp(name, "Revert") || !strcmp(name, "Convert")) {
    DWORD a = name[1] == 'u'   ? CPS_COMPLETE
              : name[1] == 'a' ? CPS_CANCEL
              : name[2] == 'v' ? CPS_REVERT
                               : CPS_CONVERT;
    ctx_activate(c);
    ImmNotifyIME(c->himc, NI_COMPOSITIONSTR, a, 0);
    drain_messages();
    put_output(b, c, -1);
    return FALSE;
  }
  if (!strcmp(name, "SetOpen")) {
    const sx *x = sx_nth(req, 3);
    if (!x || x->t != SX_BOOL) {
      reply_error(b, "bad-request", "SetOpen CONTEXT #t|#f");
      return FALSE;
    }
    ctx_activate(c);
    ImmSetOpenStatus(c->himc, x->i ? TRUE : FALSE);
    drain_messages();
    put_output(b, c, -1);
    return FALSE;
  }
  if (!strcmp(name, "SetConversionMode") || !strcmp(name, "SetInputRule")) {
    const sx *x = sx_nth(req, 3);
    DWORD conv = 0, sent = 0, nc;
    BOOL ok = TRUE;
    ctx_activate(c);
    ImmGetConversionStatus(c->himc, &conv, &sent);
    if (name[3] == 'C')
      nc = conv_from_symbol(x, conv, &ok);
    else if (sx_is_sym(x, "roman"))
      nc = conv | IME_CMODE_ROMAN;
    else if (sx_is_sym(x, "kana"))
      nc = conv & ~(DWORD)IME_CMODE_ROMAN;
    else {
      ok = FALSE;
      nc = conv;
    }
    if (!ok) {
      reply_error(b, "bad-request", "unknown mode");
      return FALSE;
    }
    ImmSetConversionStatus(c->himc, nc, sent);
    drain_messages();
    put_output(b, c, -1);
    return FALSE;
  }
  if (!strcmp(name, "GetState")) {
    drain_messages();
    put_output(b, c, -1);
    return FALSE;
  }
  return FALSE;
}

static void
busy_begin(DWORD limit)
{
  InterlockedExchange(&G.busy_limit, (LONG)limit);
  InterlockedExchange(&G.busy_since, (LONG)(GetTickCount() | 1));
}

/* Ends the request. FALSE if the watchdog has taken it as timed out: it
 * writes the response and exits then. */
static BOOL
busy_end(void)
{
  return InterlockedExchange(&G.busy_since, 0) != 0;
}

static void
cleanup_and_exit(UINT code)
{
  /* To exit even if the IME hangs here, without a response: the one of
   * Quit is already written, and nobody reads it after the EOF of stdin. */
  InterlockedExchange(&G.exiting, 1);
  busy_begin(G.timeout_ms);
  while (G.ctxs)
    ctx_delete(G.ctxs);
  ExitProcess(code);
}

static void
handle_line(const char *line, size_t len)
{
  sx_pool pool = {0};
  const char *err = NULL;
  const sx *req;
  sbuf b;
  long long eid = -1;
  BOOL quit = FALSE;

  while (len > 0 && (line[len - 1] == '\r' || line[len - 1] == ' '))
    len--;
  if (len == 0)
    return;
  if (G.verbose)
    logmsg("> %.*s", (int)(len > 500 ? 500 : len), line);
  sb_init(&b);
  req = sx_parse(&pool, line, len, &err);
  if (!req || sx_length(req) < 2 || sx_nth(req, 0)->t != SX_INT ||
      sx_nth(req, 1)->t != SX_SYM) {
    eid =
      (req && req->t == SX_PAIR && req->car->t == SX_INT) ? req->car->i : -1;
    sb_printf(&b, "((event-id . %lld)", eid);
    reply_error(&b,
                "bad-request",
                "%s",
                err ? err : "expected (EVENT-ID COMMAND ARGS...)");
  } else {
    eid = sx_nth(req, 0)->i;
    G.cur_event = eid;
    busy_begin(sx_is_sym(sx_nth(req, 1), "Hello") ? G.hello_timeout_ms
                                                  : G.timeout_ms);
    sb_printf(&b, "((event-id . %lld)", eid);
    quit = dispatch(req, &b);
    if (!busy_end()) {
      /* The watchdog writes the timeout instead and exits. */
      Sleep(INFINITE);
    }
  }
  sb_putc(&b, ')');
  if (b.oom) {
    sb_free(&b);
    sb_init(&b);
    sb_printf(
      &b,
      "((event-id . %lld)(error . failed)(message . \"out of memory\"))",
      eid);
  }
  write_line(b.p, b.len);
  if (G.verbose)
    logmsg("< %.*s", (int)(b.len > 500 ? 500 : b.len), b.p);
  sb_free(&b);
  sx_pool_free(&pool);
  if (quit)
    cleanup_and_exit(0);
}

/* ---------- watchdog ---------- */

static DWORD WINAPI
watchdog(void *arg)
{
  (void)arg;
  for (;;) {
    LONG since, limit;
    Sleep(200);
    since = G.busy_since;
    limit = G.busy_limit;
    /* since is GetTickCount()|1, so it's 1 more than GetTickCount() in
     * the millisecond when the request started. Unsigned, the
     * difference would be huge and time out at once, so it's compared
     * signed. */
    if (since && (LONG)(GetTickCount() - (DWORD)since) > limit) {
      char m[256];
      int n;
      /* Only one of the main thread (busy_end()) and the watchdog gets
       * since back, so the request gets one response. */
      if (InterlockedCompareExchange(&G.busy_since, 0, since) != since)
        continue;
      if (G.exiting) {
        logmsg("timeout (%ld ms) while exiting", (long)limit);
        ExitProcess(3);
      }
      n = snprintf(m,
                   sizeof m,
                   "((event-id . %lld)(error . timeout)(message . \"the "
                   "IME did not respond in %ld ms\"))",
                   (long long)G.cur_event,
                   (long)limit);
      logmsg("timeout (%ld ms) in event %lld; exiting",
             (long)limit,
             (long long)G.cur_event);
      write_line(m, (size_t)n);
      ExitProcess(3);
    }
  }
  return 0;
}

/* ---------- stdin ---------- */

/* stdin is read in another thread, so that the main thread goes on
 * handling the messages of the IME between requests. */
static void
queue_line(const char *s, size_t n)
{
  struct line *l = calloc(1, sizeof *l);
  if (!l || !(l->text = malloc(n + 1))) {
    free(l);
    return;
  }
  memcpy(l->text, s, n);
  l->text[n] = 0;
  l->len = n;
  EnterCriticalSection(&G.qlock);
  *G.qtail = l;
  G.qtail = &l->next;
  LeaveCriticalSection(&G.qlock);
  SetEvent(G.qevent);
}

static DWORD WINAPI
stdin_reader(void *arg)
{
  HANDLE in = GetStdHandle(STD_INPUT_HANDLE);
  size_t cap = 65536, len = 0;
  char *buf = malloc(cap);
  (void)arg;
  if (buf) {
    for (;;) {
      DWORD n = 0;
      char *nl;
      if (len + 4096 > cap) {
        char *nb;
        if (cap >= (16u << 20) || !(nb = realloc(buf, cap * 2))) {
          len = 0;
          continue;
        }
        buf = nb;
        cap *= 2;
      }
      if (!ReadFile(in, buf + len, 4096, &n, NULL) || n == 0)
        break;
      len += n;
      while ((nl = memchr(buf, '\n', len))) {
        size_t ll = (size_t)(nl - buf);
        queue_line(buf, ll);
        len -= ll + 1;
        memmove(buf, nl + 1, len);
      }
    }
    if (len)
      queue_line(buf, len);
    free(buf);
  }
  EnterCriticalSection(&G.qlock);
  G.qeof = TRUE;
  LeaveCriticalSection(&G.qlock);
  SetEvent(G.qevent);
  return 0;
}

/* Handles all the lines in the queue. FALSE on EOF. */
static BOOL
drain_lines(void)
{
  for (;;) {
    struct line *l;
    BOOL eof;
    EnterCriticalSection(&G.qlock);
    l = G.qhead;
    if (l) {
      G.qhead = l->next;
      if (!G.qhead)
        G.qtail = &G.qhead;
    }
    eof = G.qeof;
    LeaveCriticalSection(&G.qlock);
    if (!l)
      return !eof;
    handle_line(l->text, l->len);
    free(l->text);
    free(l);
  }
}

/* ---------- registering the IME ---------- */

/*
 * --register-ime, --unregister-ime and --check-ime write, delete or show
 * "Ime File" of a keyboard layout, which the installers of the IMEs don't
 * write (see README.md), and check that imm32 loads the IME. They print
 * for humans and don't read stdin.
 */

#define MAX_IMES 64

enum ime_command {
  IME_COMMAND_NONE,
  IME_COMMAND_REGISTER,
  IME_COMMAND_UNREGISTER,
  IME_COMMAND_CHECK
};

static void
say(const char *fmt, ...) __attribute__((format(printf, 1, 2)));
static void
say(const char *fmt, ...)
{
  char buf[2048];
  va_list ap;
  int n;
  va_start(ap, fmt);
  n = vsnprintf(buf, sizeof buf - 1, fmt, ap);
  va_end(ap);
  if (n < 0)
    return;
  if (n > (int)sizeof buf - 2)
    n = (int)sizeof buf - 2;
  buf[n++] = '\n';
  write_all(G.out, buf, (size_t)n);
}

/* UTF-8 of w in buf */
static const char *
u8(const WCHAR *w, char *buf, int size)
{
  if (!WideCharToMultiByte(CP_UTF8, 0, w, -1, buf, size, NULL, NULL))
    buf[0] = '\0';
  return buf;
}

/* a .IME of system32 */
typedef struct
{
  WCHAR name[MAX_PATH];
  DWORD error; /* of loading it: 0 if this bridge can load it */
  long atok;   /* the version of ATOKnnW.IME, or -1 */
} ime_file;

/* the version of ATOKnnW.IME, or -1 */
static long
atok_version(const WCHAR *f)
{
  WCHAR *end;
  long v;
  if (_wcsnicmp(f, L"ATOK", 4) || !iswdigit(f[4]))
    return -1;
  v = wcstol(f + 4, &end, 10);
  return _wcsicmp(end, L"W.IME") ? -1 : v;
}

/*
 * The error of loading the DLL, or 0. An IME for another CPU fails with
 * ERROR_BAD_EXE_FORMAT. DllMain isn't called.
 */
static DWORD
load_error(const WCHAR *sys, const WCHAR *ime)
{
  WCHAR path[MAX_PATH];
  HMODULE m;
  swprintf(path, MAX_PATH, L"%ls\\%ls", sys, ime);
  m = LoadLibraryExW(path, NULL, DONT_RESOLVE_DLL_REFERENCES);
  if (!m)
    return GetLastError() ? GetLastError() : ERROR_BAD_EXE_FORMAT;
  FreeLibrary(m);
  return 0;
}

static const char *
load_error_text(DWORD error, char *buf, size_t size)
{
  if (error == ERROR_BAD_EXE_FORMAT)
    snprintf(buf, size, "not a %d-bit DLL", (int)sizeof(void *) * 8);
  else
    snprintf(buf, size, "can't be loaded, error %lu", (unsigned long)error);
  return buf;
}

/* The .IME of system32. Returns the number. */
static int
list_imes(const WCHAR *sys, ime_file *imes)
{
  WCHAR pattern[MAX_PATH];
  WIN32_FIND_DATAW fd;
  HANDLE h;
  int n = 0;
  swprintf(pattern, MAX_PATH, L"%ls\\*.ime", sys);
  h = FindFirstFileW(pattern, &fd);
  if (h == INVALID_HANDLE_VALUE)
    return 0;
  do {
    if ((fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) || n >= MAX_IMES)
      continue;
    wcsncpy(imes[n].name, fd.cFileName, MAX_PATH - 1);
    imes[n].error = load_error(sys, fd.cFileName);
    imes[n].atok = atok_version(fd.cFileName);
    n++;
  } while (FindNextFileW(h, &fd));
  FindClose(h);
  return n;
}

static ime_file *
find_ime(ime_file *imes, int n, const WCHAR *name)
{
  int i;
  for (i = 0; i < n; i++)
    if (!_wcsicmp(imes[i].name, name))
      return &imes[i];
  return NULL;
}

/*
 * The IME to register, from the ones that this bridge can load:
 *  - FILE of --register-ime=FILE.
 *  - The only one, such as mzimeja.ime.
 *  - The newest ATOKnnW.IME when all are ATOK, as ATOK may leave the
 *    IMEs of its older versions.
 *  - The registered one (cur) when it's one of them, so that running this
 *    again doesn't change it.
 * Otherwise, such as with ATOK and mzimeja, FILE is needed. NULL after an
 * error.
 */
static const WCHAR *
choose_ime(const WCHAR *given, ime_file *imes, int n, const WCHAR *cur)
{
  char a[MAX_PATH * 3], e[64];
  ime_file *f, *best = NULL;
  int i, usable = 0, atok = 0;
  if (given) {
    if (wcspbrk(given, L"\\/:")) {
      logmsg("--register-ime takes a file name without a path (the IME is "
             "loaded from system32)");
      return NULL;
    }
    if (!(f = find_ime(imes, n, given))) {
      logmsg("no %s in system32", u8(given, a, sizeof a));
      return NULL;
    }
    if (f->error) {
      logmsg("%s: %s",
             u8(f->name, a, sizeof a),
             load_error_text(f->error, e, sizeof e));
      return NULL;
    }
    return f->name;
  }
  for (i = 0; i < n; i++) {
    if (imes[i].error)
      continue;
    usable++;
    if (imes[i].atok >= 0) {
      atok++;
      if (!best || imes[i].atok > best->atok)
        best = &imes[i];
    } else if (!best || best->atok < 0) {
      best = &imes[i];
    }
  }
  if (usable == 0) {
    logmsg("no IME that this bridge can load in system32. Install the IME, "
           "such as mzimeja.ime or ATOKnnW.IME, into this Wine prefix");
    return NULL;
  }
  if (usable == 1)
    return best->name;
  if (atok == usable) {
    say("several ATOK: using the newest");
    return best->name;
  }
  f = cur[0] ? find_ime(imes, n, cur) : NULL;
  if (f && !f->error) {
    say("several IMEs: keeping the registered one (--register-ime=FILE "
        "changes it)");
    return f->name;
  }
  logmsg("several IMEs in system32. Choose one with --register-ime=FILE");
  return NULL;
}

/* the key of a layout under HKLM */
static void
layout_key(HKL hkl, WCHAR *key, size_t size)
{
  swprintf(key,
           size,
           L"System\\CurrentControlSet\\Control\\Keyboard Layouts\\%08lX",
           (unsigned long)(ULONG_PTR)hkl);
}

/* Loads the IME of the layout as Hello does. Returns 0 if it's ready or 2. */
static int
check_ime(HKL hkl)
{
  WCHAR hkl_str[16];
  char msg[512], a[MAX_PATH * 3];
  const char *e, *why;
  HKL def;
  say("loading the IME (answer the dialogs of the IME if they appear)");
  swprintf(hkl_str, 16, L"%08lX", (unsigned long)(ULONG_PTR)hkl);
  G.hkl_str = hkl_str;
  e = ime_init(msg, sizeof msg);
  if (e) {
    say("%s: %s", e, msg);
    if (!strcmp(e, "ime-not-loaded"))
      say("WINEDEBUG=+imm,+module shows why");
    return 2;
  }
  say("loaded         %s", u8(G.ime_file, a, sizeof a));
  G.hkl_str = NULL;
  def = default_layout(&why);
  if (def != hkl) {
    say("Without --hkl, the bridge uses %08lX (%s).",
        (unsigned long)(ULONG_PTR)def,
        why);
    say("ready with --hkl=%s in wineime-bridge-options of uim",
        u8(hkl_str, a, sizeof a));
  } else {
    say("ready");
  }
  return 0;
}

/* --register-ime, --unregister-ime and --check-ime. Returns the exit
 * status: 0 on success, 1 on an error and 2 when the IME isn't loaded. */
static int
ime_command(enum ime_command command, const WCHAR *given)
{
  static ime_file imes[MAX_IMES];
  WCHAR sys[MAX_PATH], key[128], cur[MAX_PATH] = {0};
  char a[MAX_PATH * 3], e[64];
  const WCHAR *ime = NULL;
  const char *why = "--hkl";
  HKL hkl;
  LONG r;
  int n, i;

  if (!GetEnvironmentVariableW(L"DISPLAY", NULL, 0))
    logmsg("warning: no DISPLAY. Wine decides the keyboard layout from the "
           "keyboard of X, so use the same DISPLAY as uim");
  GetSystemDirectoryW(sys, MAX_PATH);
  n = list_imes(sys, imes);
  say("IMEs in system32:%s", n ? "" : " (none)");
  for (i = 0; i < n; i++)
    if (imes[i].error)
      say("  %s (%s)",
          u8(imes[i].name, a, sizeof a),
          load_error_text(imes[i].error, e, sizeof e));
    else
      say("  %s", u8(imes[i].name, a, sizeof a));
  if (G.hkl_str) {
    WCHAR *end;
    unsigned long v = wcstoul(G.hkl_str, &end, 16);
    if (wcslen(G.hkl_str) != 8 || *end || v == 0) {
      logmsg("--hkl is 8 hexadecimal digits, such as 04110411");
      return 1;
    }
    hkl = (HKL)(ULONG_PTR)v;
  } else {
    hkl = default_layout(&why);
  }
  layout_key(hkl, key, 128);
  ImmGetIMEFileNameW(hkl, cur, MAX_PATH);
  say("layout         %08lX (%s)", (unsigned long)(ULONG_PTR)hkl, why);
  say("Ime File       %s", cur[0] ? u8(cur, a, sizeof a) : "(none)");
  if (command == IME_COMMAND_REGISTER &&
      !(ime = choose_ime(given, imes, n, cur)))
    return 1;

  switch (command) {
  case IME_COMMAND_UNREGISTER:
    if (!cur[0]) {
      say("nothing to delete");
      return 0;
    }
    r = RegDeleteKeyValueW(HKEY_LOCAL_MACHINE, key, L"Ime File");
    if (r != ERROR_SUCCESS) {
      logmsg("can't delete \"Ime File\" (error %ld)", (long)r);
      return 1;
    }
    say("deleted");
    return 0;
  case IME_COMMAND_REGISTER:
    if (!_wcsicmp(cur, ime)) {
      say("already registered");
      break;
    }
    r = RegSetKeyValueW(HKEY_LOCAL_MACHINE,
                        key,
                        L"Ime File",
                        REG_SZ,
                        ime,
                        (DWORD)((wcslen(ime) + 1) * sizeof(WCHAR)));
    if (r != ERROR_SUCCESS) {
      logmsg("can't write \"Ime File\" (error %ld)", (long)r);
      return 1;
    }
    say("registered     %s", u8(ime, a, sizeof a));
    break;
  default:
    if (!cur[0]) {
      say("not registered (--register-ime registers it)");
      return 2;
    }
    break;
  }
  return check_ime(hkl);
}

/* ---------- main ---------- */

static void
usage(void)
{
  static const char u[] =
    "usage: wine wineime-bridge.exe [options]\n"
    "  uim talks to this bridge with one S-expression per line on "
    "stdin/stdout.\n"
    "  --timeout=MS        give up when the IME does not answer a request "
    "in MS ms (default 5000)\n"
    "  --hello-timeout=MS  the same for Hello, which loads the IME (default "
    "30000)\n"
    "  --hkl=XXXXXXXX      the keyboard layout of the IME (default: the "
    "first with \"Ime File\")\n"
    "  --verbose           log requests and responses to stderr\n"
    "  --debug             enable DebugSleep (for testing the timeout)\n"
    "  --version           print the version\n"
    "These register the IME in the Wine prefix, print the result and exit:\n"
    "  --register-ime[=FILE]  write FILE in system32 as \"Ime File\" of the "
    "layout\n"
    "                      (--hkl, or the one the bridge uses) and check that "
    "it's\n"
    "                      loaded. FILE: the only .IME, the newest "
    "ATOKnnW.IME if\n"
    "                      all are ATOK, or the registered one\n"
    "  --unregister-ime    delete \"Ime File\" of the layout\n"
    "  --check-ime         show \"Ime File\" of the layout and check that "
    "it's loaded\n"
    "  Exit status: 0 on success, 1 on an error, 2 when the IME isn't "
    "loaded\n";
  write_all(GetStdHandle(STD_OUTPUT_HANDLE), u, sizeof u - 1);
}

int
wmain(int argc, WCHAR **argv)
{
  WNDCLASSW wc;
  int i;
  enum ime_command command = IME_COMMAND_NONE;
  const WCHAR *ime = NULL;

  memset(&G, 0, sizeof G);
  G.hinst = GetModuleHandleW(NULL);
  G.out = GetStdHandle(STD_OUTPUT_HANDLE);
  G.err = GetStdHandle(STD_ERROR_HANDLE);
  G.next_id = 1;
  G.qtail = &G.qhead;
  G.timeout_ms = 5000;
  G.hello_timeout_ms = 30000;
  for (i = 1; i < argc; i++) {
    const WCHAR *a = argv[i];
    if (!wcsncmp(a, L"--timeout=", 10))
      G.timeout_ms = wcstoul(a + 10, NULL, 10);
    else if (!wcsncmp(a, L"--hello-timeout=", 16))
      G.hello_timeout_ms = wcstoul(a + 16, NULL, 10);
    else if (!wcsncmp(a, L"--hkl=", 6))
      G.hkl_str = a + 6;
    else if (!wcscmp(a, L"--register-ime"))
      command = IME_COMMAND_REGISTER;
    else if (!wcsncmp(a, L"--register-ime=", 15)) {
      command = IME_COMMAND_REGISTER;
      ime = a + 15;
    } else if (!wcscmp(a, L"--unregister-ime"))
      command = IME_COMMAND_UNREGISTER;
    else if (!wcscmp(a, L"--check-ime"))
      command = IME_COMMAND_CHECK;
    else if (!wcscmp(a, L"--verbose"))
      G.verbose = TRUE;
    else if (!wcscmp(a, L"--debug"))
      G.debug = TRUE;
    else if (!wcscmp(a, L"--version")) {
      write_all(G.out,
                BRIDGE_NAME " " BRIDGE_VERSION "\n",
                sizeof BRIDGE_NAME + sizeof BRIDGE_VERSION);
      return 0;
    } else if (!wcscmp(a, L"--help")) {
      usage();
      return 0;
    } else {
      char u8[256];
      WideCharToMultiByte(CP_UTF8, 0, a, -1, u8, sizeof u8, NULL, NULL);
      logmsg("unknown option %s", u8);
      return 1;
    }
  }

  if (command != IME_COMMAND_NONE)
    return ime_command(command, ime);

  if (G.timeout_ms < 100)
    G.timeout_ms = 100;
  if (G.hello_timeout_ms < G.timeout_ms)
    G.hello_timeout_ms = G.timeout_ms;

  InitializeCriticalSection(&G.qlock);
  InitializeCriticalSection(&G.out_lock);
  G.qevent = CreateEventW(NULL, FALSE, FALSE, NULL);

  memset(&wc, 0, sizeof wc);
  wc.lpfnWndProc = wndproc;
  wc.hInstance = G.hinst;
  wc.lpszClassName = L"WineimeBridge";
  if (!RegisterClassW(&wc)) {
    logmsg("RegisterClass failed %lu", (unsigned long)GetLastError());
    return 1;
  }

  CreateThread(NULL, 0, stdin_reader, NULL, 0, NULL);
  CreateThread(NULL, 0, watchdog, NULL, 0, NULL);

  for (;;) {
    DWORD r =
      MsgWaitForMultipleObjects(1, &G.qevent, FALSE, INFINITE, QS_ALLINPUT);
    if (r == WAIT_OBJECT_0) {
      if (!drain_lines())
        break;
    } else {
      /* messages between requests. A committed string goes in the next
       * response. */
      drain_messages();
    }
  }
  cleanup_and_exit(0);
  return 0;
}
