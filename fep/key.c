/*

  Copyright (c) 2003-2013 uim Project https://github.com/uim/uim

  All rights reserved.

  Redistribution and use in source and binary forms, with or without
  modification, are permitted provided that the following conditions
  are met:

  1. Redistributions of source code must retain the above copyright
     notice, this list of conditions and the following disclaimer.
  2. Redistributions in binary form must reproduce the above copyright
     notice, this list of conditions and the following disclaimer in the
     documentation and/or other materials provided with the distribution.
  3. Neither the name of authors nor the names of its contributors
     may be used to endorse or promote products derived from this software
     without specific prior written permission.

  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS IS'' AND
  ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
  IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
  ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR CONTRIBUTORS BE LIABLE
  FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
  DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS
  OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
  HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
  LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY
  OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF
  SUCH DAMAGE.

*/

#ifdef HAVE_CONFIG_H
#include <config.h>
#endif
#if (!defined(DEBUG) && !defined(NDEBUG))
#define NDEBUG
#endif

#include <uim/uim.h>

#ifdef HAVE_CURSES_H
#include <curses.h>
#endif
#ifdef HAVE_TERM_H
#include <term.h>
#elif HAVE_NCURSES_TERM_H
#include <ncurses/term.h>
#endif
#ifdef HAVE_STRING_H
#include <string.h>
#endif
#ifdef HAVE_STDLIB_H
#include <stdlib.h>
#endif
#ifdef HAVE_ASSERT_H
#include <assert.h>
#endif
#include "key.h"
#include "uim-fep.h"

#define MOD_SHIFT 1
#define MOD_ALT   2
#define MOD_CTRL  4

#define KEY_EVENT_PRESS   1
#define KEY_EVENT_REPEAT  2
#define KEY_EVENT_RELEASE 3

#define MAX_CSI_SEQUENCE_LEN 128
#define CSI_NOT_CSI 0
#define CSI_INCOMPLETE (-1)

static int strcmp_prefix(const char *str, int str_len, const char *prefix);
static int csi_sequence_length(const char *str, int str_len);
static int parse_csi_u(const char *str, unsigned int *key, unsigned int *mod, unsigned int *event_type);
static int csi_tilde_key2ukey(unsigned int key);
static int csi_final_key2ukey(char key);

int tty2key(char key)
{
  key &= 0x7f;
  switch (key) {
  /* c-space */
  case 0:
    return ' ';
  case '\t':
    return UKey_Tab;
  case '\r':
    return UKey_Return;
  /* c-[ */
  case ESCAPE_CODE:
    return UKey_Escape;
  /* c-? */
  case 0x7f:
    return UKey_Delete;
  }
  /* c-a から c-z */
  if (key >= 1 && key <= 26) {
    return key + ('a' - 1);
  }
  /* c-\ c-] c-^ c-_ */
  if (key >= 28 && key <= 31) {
    return key + ('A' - 1);
  }
  return key;
}

int tty2key_state(char key)
{
  int key_state = (key & 0x80) ? UMod_Meta : 0;
  key &= 0x7f;
  if (key == '\t' ||
      key == '\r' ||
      key == ESCAPE_CODE ||
      key == 0x7f) {
    return key_state;
  }
  if (key >= 'A' && key <= 'Z') {
    key_state += UMod_Shift;
  }
  if (key <= 31) {
    key_state +=  UMod_Control;
  }
  return key_state;
}

/*
 * strに対応するキーコードとエスケープシーケンスの長さと修飾キーを返す
 * 見つからなかったらUKey_Otherを返す
 *
 * When rval[0] == UKey_Other, rval[1] has the following meanings:
 *   0    : no escape sequence was recognized
 *   TRUE : input may be an incomplete escape sequence
 *   > 1  : complete but unsupported escape/control sequence length
 */
int *escape_sequence2key(const char *str, int str_len)
{
  static int rval[3];
  int len;
  int not_enough = 0;
  rval[2] = 0;
  if        (key_backspace != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_backspace)), len > 0)) { rval[0] = UKey_Backspace;
  } else if (key_dc        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_dc       )), len > 0)) { rval[0] = UKey_Delete;    
  } else if (key_left      != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_left     )), len > 0)) { rval[0] = UKey_Left;
  } else if (key_up        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_up       )), len > 0)) { rval[0] = UKey_Up;
  } else if (key_right     != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_right    )), len > 0)) { rval[0] = UKey_Right;
  } else if (key_down      != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_down     )), len > 0)) { rval[0] = UKey_Down;
  } else if (key_ppage     != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_ppage    )), len > 0)) { rval[0] = UKey_Prior;
  } else if (key_npage     != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_npage    )), len > 0)) { rval[0] = UKey_Next;
  } else if (key_home      != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_home     )), len > 0)) { rval[0] = UKey_Home;
  } else if (key_end       != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_end      )), len > 0)) { rval[0] = UKey_End;
  } else if (key_ic        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_ic       )), len > 0)) { rval[0] = UKey_Insert;    
  } else if (key_f1        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f1       )), len > 0)) { rval[0] = UKey_F1;
  } else if (key_f2        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f2       )), len > 0)) { rval[0] = UKey_F2;
  } else if (key_f3        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f3       )), len > 0)) { rval[0] = UKey_F3;
  } else if (key_f4        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f4       )), len > 0)) { rval[0] = UKey_F4;
  } else if (key_f5        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f5       )), len > 0)) { rval[0] = UKey_F5;
  } else if (key_f6        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f6       )), len > 0)) { rval[0] = UKey_F6;
  } else if (key_f7        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f7       )), len > 0)) { rval[0] = UKey_F7;
  } else if (key_f8        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f8       )), len > 0)) { rval[0] = UKey_F8;
  } else if (key_f9        != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f9       )), len > 0)) { rval[0] = UKey_F9;
  } else if (key_f10       != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f10      )), len > 0)) { rval[0] = UKey_F10;
  } else if (key_f11       != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f11      )), len > 0)) { rval[0] = UKey_F11;
  } else if (key_f12       != NULL && ((not_enough += len = strcmp_prefix(str, str_len, key_f12      )), len > 0)) { rval[0] = UKey_F12;
  } else {
    unsigned int key, mod, event_type;
    char final;
    int csi_len;
    int parsed = FALSE;

    len = 0;
    rval[0] = UKey_Other;
    if ((len = parse_csi_u(str, &key, &mod, &event_type)) > 0) {
      /*
       * CSI-u / Kitty keyboard protocol style key event:
       *   CSI key[:shifted[:base]] [; modifiers[:event-type]] u
       *
       * event-type:
       *   KEY_EVENT_PRESS(1)   = press
       *   KEY_EVENT_REPEAT(2)  = repeat
       *   KEY_EVENT_RELEASE(3) = release
       *
       * Only press/repeat events are converted to UKey_* here.  Other
       * event types are treated as complete but unsupported sequences so
       * that they are not split into ordinary bytes.
       */
      parsed = TRUE;
      if ((event_type == KEY_EVENT_PRESS || event_type == KEY_EVENT_REPEAT) && key <= 0x7f) {
        rval[0] = tty2key((char)key);
      }
    } else if (sscanf(str, "\033[27;%u;%u~%n", &mod, &key, &len) == 2 && len > 0) {
      /*
       * Modified ordinary character keys:
       *   CSI 27 ; modifiers ; key ~  (xterm modifyOtherKeys style)
       *
       * The literal 27 is the xterm modifyOtherKeys introducer for
       * ordinary character keys.  The actual key code is the third
       * parameter.
       */
      parsed = TRUE;
      if (key <= 0x7f) {
        rval[0] = tty2key((char)key);
      }
    } else if (sscanf(str, "\033[%u;%u~%n", &key, &mod, &len) == 2 && len > 0) {
      /*
       * xterm style modified special keys:
       *   CSI number ; modifiers ~
       *
       * Examples include function keys and navigation keys such as
       * CSI 23 ; 5 ~ for Ctrl-F11.
       */
      parsed = TRUE;
      rval[0] = csi_tilde_key2ukey(key);
    } else if (sscanf(str, "\033[%u~%n", &key, &len) == 1 && len > 0) {
      /*
       * xterm/VT style unmodified special keys:
       *   CSI number ~
       *
       * Example: CSI 13 ~ -> F3.
       */
      parsed = TRUE;
      mod = 1;
      rval[0] = csi_tilde_key2ukey(key);
    } else if (sscanf(str, "\033[1;%u:%u%c%n", &mod, &event_type, &final, &len) == 3 &&
               len > 0 && (rval[0] = csi_final_key2ukey(final)) != UKey_Other) {
      /*
       * xterm style cursor/function keys with an event type:
       *   CSI 1 ; modifiers : event-type final
       *
       * final identifies the key, e.g. A/B/C/D for cursor keys,
       * H/F for Home/End, and P/Q/R/S for F1-F4.
       *
       * Treat KEY_EVENT_RELEASE(3) as a release event and consume it without
       * converting it to a key.
       */
      parsed = TRUE;
      if (event_type != KEY_EVENT_PRESS && event_type != KEY_EVENT_REPEAT) {
        rval[0] = UKey_Other;
      }
    } else if (sscanf(str, "\033[1;%u%c%n", &mod, &final, &len) == 2 &&
               len > 0 && (rval[0] = csi_final_key2ukey(final)) != UKey_Other) {
      /*
       * xterm style modified cursor/function keys:
       *   CSI 1 ; modifiers final
       *
       * Examples:
       *   CSI 1 ; 5 A  -> Ctrl-Up
       *   CSI 1 ; 2 H  -> Shift-Home
       *   CSI 1 ; 3 P  -> Alt-F1
       */
      parsed = TRUE;
    } else if (sscanf(str, "\033[%c%n", &final, &len) == 1 &&
               len > 0 && (rval[0] = csi_final_key2ukey(final)) != UKey_Other) {
      /*
       * xterm style unmodified cursor/function keys:
       *   CSI final
       *
       * Examples:
       *   CSI A  -> Up
       *   CSI H  -> Home
       *   CSI P  -> F1
       */
      mod = 1;
      parsed = TRUE;
    }

    if (rval[0] != UKey_Other) {
      if (mod > 1) {
        mod--;
        if (mod & MOD_SHIFT) {
          rval[2] |= UMod_Shift;
        }
        if (mod & MOD_CTRL) {
          rval[2] |= UMod_Control;
        }
        if (mod & MOD_ALT) {
          rval[2] |= UMod_Alt;
        }
      }
    } else if (!parsed) {
      csi_len = csi_sequence_length(str, str_len);
      if (csi_len > 0) {
        /* Complete but unsupported CSI sequence. */
        len = csi_len;
      } else if (csi_len == CSI_INCOMPLETE) {
        /* Incomplete CSI sequence. Ask the caller to read more. */
        len = TRUE;
      } else {
        len = not_enough < 0 ? TRUE : FALSE;
      }
    }
  }
  rval[1] = len;
  return rval;
}

/*
 * Return whether str is just one complete CSI sequence.
 */
int is_csi_sequence(const char *str, int str_len)
{
  return str_len > 0 && csi_sequence_length(str, str_len) == str_len;
}

/*
 * Parse CSI key[:shifted[:base]] [; modifiers[:event-type]] u and return its
 * length, or 0 if str isn't such a sequence.
 *
 * key is the unshifted key even while Shift is pressed.  When Shift is the
 * only one of Shift, Alt and Ctrl, set *key to the character to input, as
 * terminals do without the protocol.
 */
static int parse_csi_u(const char *str, unsigned int *key, unsigned int *mod, unsigned int *event_type)
{
  unsigned int shifted = 0;
  int pos = 0;
  int n = 0;

  *mod = 1;
  *event_type = KEY_EVENT_PRESS;

  if (sscanf(str, "\033[%u%n", key, &pos) != 1) {
    return 0;
  }
  if (str[pos] == ':') {
    pos++;
    /* shifted may be omitted, as in CSI key::base */
    if (sscanf(str + pos, "%u%n", &shifted, &n) == 1) {
      pos += n;
    }
    if (str[pos] == ':') {
      /* the key in the US layout isn't used */
      pos++;
      pos += strspn(str + pos, "0123456789");
    }
  }
  if (str[pos] == ';') {
    pos++;
    if (sscanf(str + pos, "%u%n", mod, &n) != 1) {
      return 0;
    }
    pos += n;
    if (str[pos] == ':') {
      pos++;
      if (sscanf(str + pos, "%u%n", event_type, &n) != 1) {
        return 0;
      }
      pos += n;
    }
  }
  if (str[pos] != 'u') {
    return 0;
  }

  if (*mod > 0 && ((*mod - 1) & (MOD_SHIFT | MOD_ALT | MOD_CTRL)) == MOD_SHIFT) {
    if (shifted > 0) {
      *key = shifted;
    } else if (*key >= 'a' && *key <= 'z') {
      *key += 'A' - 'a';
    }
  }
  return pos + 1;
}

static int csi_sequence_length(const char *str, int str_len)
{
  int i;

  if (str_len < 2) {
    return CSI_NOT_CSI;
  }
  if (str[0] != ESCAPE_CODE || str[1] != '[') {
    return CSI_NOT_CSI;
  }

  for (i = 2; i < str_len && i < MAX_CSI_SEQUENCE_LEN; i++) {
    /* CSI final byte, ECMA-48 style. */
    if (str[i] >= 0x40 && str[i] <= 0x7e) {
      return i + 1;
    }
  }

  if (str_len >= MAX_CSI_SEQUENCE_LEN) {
    return MAX_CSI_SEQUENCE_LEN;
  }
  return CSI_INCOMPLETE;
}

static int csi_tilde_key2ukey(unsigned int key)
{
  switch (key) {
  case 1:
  case 7:
    return UKey_Home;
  case 2:
    return UKey_Insert;
  case 3:
    return UKey_Delete;
  case 4:
  case 8:
    return UKey_End;
  case 5:
    return UKey_Prior;
  case 6:
    return UKey_Next;
  case 11:
    return UKey_F1;
  case 12:
    return UKey_F2;
  case 13:
    return UKey_F3;
  case 14:
    return UKey_F4;
  case 15:
    return UKey_F5;
  case 17:
    return UKey_F6;
  case 18:
    return UKey_F7;
  case 19:
    return UKey_F8;
  case 20:
    return UKey_F9;
  case 21:
    return UKey_F10;
  case 23:
    return UKey_F11;
  case 24:
    return UKey_F12;
  default:
    return UKey_Other;
  }
}

static int csi_final_key2ukey(char key)
{
  switch (key) {
  case 'A':
    return UKey_Up;
  case 'B':
    return UKey_Down;
  case 'C':
    return UKey_Right;
  case 'D':
    return UKey_Left;
  case 'H':
    return UKey_Home;
  case 'F':
    return UKey_End;
  case 'I':
    return UKey_Focus;
  case 'O':
    return UKey_Focus;
  case 'P':
    return UKey_F1;
  case 'Q':
    return UKey_F2;
  case 'R':
    return UKey_F3;
  case 'S':
    return UKey_F4;
  default:
    return UKey_Other;
  }
}

/*
 * prefixがstrの語頭のときstrlen(prefix)を返す
 * strがprefixの語頭のとき-strlen(str)を返す
 * それ以外は0を返す
 */
static int strcmp_prefix(const char *str, int str_len, const char *prefix)
{
  int i;
  assert(str != NULL && prefix != NULL);
  for (i = 0; i < str_len && prefix[i] != '\0'; i++) {
    if (str[i] != prefix[i]) {
      break;
    }
  }
  if (prefix[i] == '\0') {
    return i;
  }
  if (i == str_len) {
    return -i;
  }
  return 0;
}


static void print_key_internal(int key, int key_state, const char *str, int str_len, int recurse)
{
  int i;
  int print_double_quote = TRUE;
  if (key == 'q' && key_state == 0 && !recurse) {
    done(EXIT_SUCCESS);
  }
  if (!recurse) {
    printf("\"");
  }
  if (key_state & UMod_Alt) {
    printf("<Alt>");
  }
  if (key_state & UMod_Meta) {
    printf("<Meta>");
  }
  if (key_state & UMod_Control) {
    printf("<Control>");
  }
  if (key_state & UMod_Shift) {
    printf("<Shift>");
  }

  if (key == '"' || key == '\\') {
    printf("\\%c", key);
  } else if (key >= ' ' && key <= 127) {
    printf("%c", key);
  } else {
    switch (key) {
    case UKey_Escape:
      printf("escape");
      break;
    case UKey_Tab:
      printf("tab");
      break;
    case UKey_Backspace:
      printf("backspace");
      break;
    case UKey_Delete:
      printf("delete");
      break;
    case UKey_Return:
      printf("return");
      break;
    case UKey_Left:
      printf("left");
      break;
    case UKey_Up:
      printf("up");
      break;
    case UKey_Right:
      printf("right");
      break;
    case UKey_Down:
      printf("down");
      break;
    case UKey_Prior:
      printf("prior");
      break;
    case UKey_Next:
      printf("next");
      break;
    case UKey_Home:
      printf("home");
      break;
    case UKey_End:
      printf("end");
      break;
    case UKey_Insert:
      printf("insert");
      break;
    case UKey_Multi_key:
      printf("Multi_key");
      break;
    case UKey_Mode_switch:
      printf("Mode_switch");
      break;
    case UKey_Kanji:
      printf("Kanji");
      break;
    case UKey_Muhenkan:
      printf("Muhenkan");
      break;
    case UKey_Henkan_Mode:
      printf("Henkan_Mode");
      break;
    case UKey_Romaji:
      printf("romaji");
      break;
    case UKey_Hiragana:
      printf("hiragana");
      break;
    case UKey_Katakana:
      printf("katakana");
      break;
    case UKey_Hiragana_Katakana:
      printf("hiragana-katakana");
      break;
    case UKey_Zenkaku:
      printf("zenkaku");
      break;
    case UKey_Hankaku:
      printf("hankaku");
      break;
    case UKey_Zenkaku_Hankaku:
      printf("zenkaku-hankaku");
      break;
    case UKey_Touroku:
      printf("touroku");
      break;
    case UKey_Massyo:
      printf("massyo");
      break;
    case UKey_Kana_Lock:
      printf("kana-lock");
      break;
    case UKey_Kana_Shift:
      printf("kana-shift");
      break;
    case UKey_Eisu_Shift:
      printf("eisu-shift");
      break;
    case UKey_Eisu_toggle:
      printf("eisu-toggle");
      break;
    case UKey_F1:
      printf("F1");
      break;
    case UKey_F2:
      printf("F2");
      break;
    case UKey_F3:
      printf("F3");
      break;
    case UKey_F4:
      printf("F4");
      break;
    case UKey_F5:
      printf("F5");
      break;
    case UKey_F6:
      printf("F6");
      break;
    case UKey_F7:
      printf("F7");
      break;
    case UKey_F8:
      printf("F8");
      break;
    case UKey_F9:
      printf("F9");
      break;
    case UKey_F10:
      printf("F10");
      break;
    case UKey_F11:
      printf("F11");
      break;
    case UKey_F12:
      printf("F12");
      break;
    case UKey_F13:
      printf("F13");
      break;
    case UKey_F14:
      printf("F14");
      break;
    case UKey_F15:
      printf("F15");
      break;
    case UKey_F16:
      printf("F16");
      break;
    case UKey_F17:
      printf("F17");
      break;
    case UKey_F18:
      printf("F18");
      break;
    case UKey_F19:
      printf("F19");
      break;
    case UKey_F20:
      printf("F20");
      break;
    case UKey_F21:
      printf("F21");
      break;
    case UKey_F22:
      printf("F22");
      break;
    case UKey_F23:
      printf("F23");
      break;
    case UKey_F24:
      printf("F24");
      break;
    case UKey_F25:
      printf("F25");
      break;
    case UKey_F26:
      printf("F26");
      break;
    case UKey_F27:
      printf("F27");
      break;
    case UKey_F28:
      printf("F28");
      break;
    case UKey_F29:
      printf("F29");
      break;
    case UKey_F30:
      printf("F30");
      break;
    case UKey_F31:
      printf("F31");
      break;
    case UKey_F32:
      printf("F32");
      break;
    case UKey_F33:
      printf("F33");
      break;
    case UKey_F34:
      printf("F34");
      break;
    case UKey_F35:
      printf("F35");
      break;
    case UKey_Private1:
      printf("Private1");
      break;
    case UKey_Private2:
      printf("Private2");
      break;
    case UKey_Private3:
      printf("Private3");
      break;
    case UKey_Private4:
      printf("Private4");
      break;
    case UKey_Private5:
      printf("Private5");
      break;
    case UKey_Private6:
      printf("Private6");
      break;
    case UKey_Private7:
      printf("Private7");
      break;
    case UKey_Private8:
      printf("Private8");
      break;
    case UKey_Private9:
      printf("Private9");
      break;
    case UKey_Private10:
      printf("Private10");
      break;
    case UKey_Private11:
      printf("Private11");
      break;
    case UKey_Private12:
      printf("Private12");
      break;
    case UKey_Private13:
      printf("Private13");
      break;
    case UKey_Private14:
      printf("Private14");
      break;
    case UKey_Private15:
      printf("Private15");
      break;
    case UKey_Private16:
      printf("Private16");
      break;
    case UKey_Private17:
      printf("Private17");
      break;
    case UKey_Private18:
      printf("Private18");
      break;
    case UKey_Private19:
      printf("Private19");
      break;
    case UKey_Private20:
      printf("Private20");
      break;
    case UKey_Private21:
      printf("Private21");
      break;
    case UKey_Private22:
      printf("Private22");
      break;
    case UKey_Private23:
      printf("Private23");
      break;
    case UKey_Private24:
      printf("Private24");
      break;
    case UKey_Private25:
      printf("Private25");
      break;
    case UKey_Private26:
      printf("Private26");
      break;
    case UKey_Private27:
      printf("Private27");
      break;
    case UKey_Private28:
      printf("Private28");
      break;
    case UKey_Private29:
      printf("Private29");
      break;
    case UKey_Private30:
      printf("Private30");
      break;
    case UKey_Shift_key:
      printf("Shift_key");
      break;
    case UKey_Control_key:
      printf("Control_key");
      break;
    case UKey_Alt_key:
      printf("Alt_key");
      break;
    case UKey_Meta_key:
      printf("Meta_key");
      break;
    case UKey_Super_key:
      printf("Super_key");
      break;
    case UKey_Hyper_key:
      printf("Hyper_key");
      break;
    case UKey_Other:
      printf("Other\"");
      print_double_quote = FALSE;
      for (i = 0; i < str_len; i++) {
        printf(" ");
        print_key_internal(tty2key(str[i]), tty2key_state(str[i]), NULL, 0, TRUE);
      }
      break;
    }
  }
  if (!recurse) {
    if (print_double_quote) {
      printf("\"");
    }
    printf("\r\n");
  }
}

void print_key(int key, int key_state, const char *str, int str_len)
{
    print_key_internal(key, key_state, str, str_len, FALSE);
}

