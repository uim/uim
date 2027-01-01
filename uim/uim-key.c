/*

  Copyright (c) 2003-2027 uim Project https://github.com/uim/uim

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

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>

#include "uim.h"
#include "uim-scm.h"
#include "uim-scm-abbrev.h"
#include "uim-internal.h"


/* uim_press_key() and uim_release_key() return PASSTHROUGH for a key
 * that isn't filtered. uim_filter_key_event() returns true for a
 * filtered key instead as ordinary designs for IM. */
enum key_filtering_result {
  FILTERED = 0,
  PASSTHROUGH = 1
};

#define ISASCII(c) (0 <= (c) && (c) <= 127)
#define ISLATIN1(c) (0 <= (c) && (c) <= 255)

struct key_entry {
  int key;
  const char *str;
};

static struct key_entry key_tab[] = {
  {UKey_Yen, "yen"},
  {UKey_Backspace, "backspace"},
  {UKey_Delete, "delete"},
  {UKey_Escape, "escape"},
  {UKey_Return, "return"},
  {UKey_Tab, "tab"},
  {UKey_Left, "left"},
  {UKey_Up, "up"},
  {UKey_Right, "right"},
  {UKey_Down, "down"},
  {UKey_Prior, "prior"},
  {UKey_Next, "next"},
  {UKey_Home, "home"},
  {UKey_End, "end"},
  {UKey_Insert, "insert"},
  {UKey_Multi_key, "Multi_key"},
  {UKey_Codeinput, "codeinput"},
  {UKey_SingleCandidate, "single-candidate"},
  {UKey_MultipleCandidate, "multiple-candidate"},
  {UKey_PreviousCandidate, "previous-candidate"},
  {UKey_Mode_switch, "Mode_switch"},
  {UKey_Kanji, "Kanji"},
  {UKey_Muhenkan, "Muhenkan"},
  {UKey_Henkan_Mode, "Henkan_Mode"},
  {UKey_Romaji, "romaji"},
  {UKey_Hiragana, "hiragana"},
  {UKey_Katakana, "katakana"},
  {UKey_Hiragana_Katakana, "hiragana-katakana"},
  {UKey_Zenkaku, "zenkaku"},
  {UKey_Hankaku, "hankaku"},
  {UKey_Zenkaku_Hankaku, "zenkaku-hankaku"},
  {UKey_Touroku, "touroku"},
  {UKey_Massyo, "massyo"},
  {UKey_Kana_Lock, "kana-lock"},
  {UKey_Kana_Shift, "kana-shift"},
  {UKey_Eisu_Shift, "eisu-shift"},
  {UKey_Eisu_toggle, "eisu-toggle"},

  {UKey_Hangul, "hangul"},
  {UKey_Hangul_Start, "hangul-start"},
  {UKey_Hangul_End, "hangul-end"},
  {UKey_Hangul_Hanja, "hangul-hanja"},
  {UKey_Hangul_Jamo, "hangul-jamo"},
  {UKey_Hangul_Romaja, "hangul-romaja"},
  {UKey_Hangul_Codeinput, "hangul-codeinput"},
  {UKey_Hangul_Jeonja, "hangul-jeonja"},
  {UKey_Hangul_Banja, "hangul-banja"},
  {UKey_Hangul_PreHanja, "hangul-prehanja"},
  {UKey_Hangul_PostHanja, "hangul-posthanja"},
  {UKey_Hangul_SingleCandidate, "hangul-single-candidate"},
  {UKey_Hangul_MultipleCandidate, "hangul-multiple-candidate"},
  {UKey_Hangul_PreviousCandidate, "hangul-previous-candidate"},
  {UKey_Hangul_Special, "hangul-special"},

  {UKey_F1, "F1"},
  {UKey_F2, "F2"},
  {UKey_F3, "F3"},
  {UKey_F4, "F4"},
  {UKey_F5, "F5"},
  {UKey_F6, "F6"},
  {UKey_F7, "F7"},
  {UKey_F8, "F8"},
  {UKey_F9, "F9"},
  {UKey_F10, "F10"},
  {UKey_F11, "F11"},
  {UKey_F12, "F12"},
  {UKey_F13, "F13"},
  {UKey_F14, "F14"},
  {UKey_F15, "F15"},
  {UKey_F16, "F16"},
  {UKey_F17, "F17"},
  {UKey_F18, "F18"},
  {UKey_F19, "F19"},
  {UKey_F20, "F20"},
  {UKey_F21, "F21"},
  {UKey_F22, "F22"},
  {UKey_F23, "F23"},
  {UKey_F24, "F24"},
  {UKey_F25, "F25"},
  {UKey_F26, "F26"},
  {UKey_F27, "F27"},
  {UKey_F28, "F28"},
  {UKey_F29, "F29"},
  {UKey_F30, "F30"},
  {UKey_F31, "F31"},
  {UKey_F32, "F32"},
  {UKey_F33, "F33"},
  {UKey_F34, "F34"},
  {UKey_F35, "F35"},

  {UKey_Dead_Grave, "dead-grave"},
  {UKey_Dead_Acute, "dead-acute"},
  {UKey_Dead_Circumflex, "dead-circumflex"},
  {UKey_Dead_Tilde, "dead-tilde"},
  {UKey_Dead_Macron, "dead-macron"},
  {UKey_Dead_Breve, "dead-breve"},
  {UKey_Dead_Abovedot, "dead-abovedot"},
  {UKey_Dead_Diaeresis, "dead-diaeresis"},
  {UKey_Dead_Abovering, "dead-abovering"},
  {UKey_Dead_Doubleacute, "dead-doubleacute"},
  {UKey_Dead_Caron, "dead-caron"},
  {UKey_Dead_Cedilla, "dead-cedilla"},
  {UKey_Dead_Ogonek, "dead-ogonek"},
  {UKey_Dead_Iota, "dead-iota"},
  {UKey_Dead_VoicedSound, "dead-voiced-sound"},
  {UKey_Dead_SemivoicedSound, "dead-semivoiced-sound"},
  {UKey_Dead_Belowdot, "dead-belowdot"},
  {UKey_Dead_Hook, "dead-hook"},
  {UKey_Dead_Horn, "dead-horn"},

  {UKey_Kana_Fullstop, "kana-fullstop"},
  {UKey_Kana_OpeningBracket, "kana-opening-bracket"},
  {UKey_Kana_ClosingBracket, "kana-closing-bracket"},
  {UKey_Kana_Comma, "kana-comma"},
  {UKey_Kana_Conjunctive, "kana-conjunctive"},
  {UKey_Kana_WO, "kana-WO"},
  {UKey_Kana_a, "kana-a"},
  {UKey_Kana_i, "kana-i"},
  {UKey_Kana_u, "kana-u"},
  {UKey_Kana_e, "kana-e"},
  {UKey_Kana_o, "kana-o"},
  {UKey_Kana_ya, "kana-ya"},
  {UKey_Kana_yu, "kana-yu"},
  {UKey_Kana_yo, "kana-yo"},
  {UKey_Kana_tsu, "kana-tsu"},
  {UKey_Kana_ProlongedSound, "kana-prolonged-sound"},
  {UKey_Kana_A, "kana-A"},
  {UKey_Kana_I, "kana-I"},
  {UKey_Kana_U, "kana-U"},
  {UKey_Kana_E, "kana-E"},
  {UKey_Kana_O, "kana-O"},
  {UKey_Kana_KA, "kana-KA"},
  {UKey_Kana_KI, "kana-KI"},
  {UKey_Kana_KU, "kana-KU"},
  {UKey_Kana_KE, "kana-KE"},
  {UKey_Kana_KO, "kana-KO"},
  {UKey_Kana_SA, "kana-SA"},
  {UKey_Kana_SHI, "kana-SHI"},
  {UKey_Kana_SU, "kana-SU"},
  {UKey_Kana_SE, "kana-SE"},
  {UKey_Kana_SO, "kana-SO"},
  {UKey_Kana_TA, "kana-TA"},
  {UKey_Kana_CHI, "kana-CHI"},
  {UKey_Kana_TSU, "kana-TSU"},
  {UKey_Kana_TE, "kana-TE"},
  {UKey_Kana_TO, "kana-TO"},
  {UKey_Kana_NA, "kana-NA"},
  {UKey_Kana_NI, "kana-NI"},
  {UKey_Kana_NU, "kana-NU"},
  {UKey_Kana_NE, "kana-NE"},
  {UKey_Kana_NO, "kana-NO"},
  {UKey_Kana_HA, "kana-HA"},
  {UKey_Kana_HI, "kana-HI"},
  {UKey_Kana_FU, "kana-FU"},
  {UKey_Kana_HE, "kana-HE"},
  {UKey_Kana_HO, "kana-HO"},
  {UKey_Kana_MA, "kana-MA"},
  {UKey_Kana_MI, "kana-MI"},
  {UKey_Kana_MU, "kana-MU"},
  {UKey_Kana_ME, "kana-ME"},
  {UKey_Kana_MO, "kana-MO"},
  {UKey_Kana_YA, "kana-YA"},
  {UKey_Kana_YU, "kana-YU"},
  {UKey_Kana_YO, "kana-YO"},
  {UKey_Kana_RA, "kana-RA"},
  {UKey_Kana_RI, "kana-RI"},
  {UKey_Kana_RU, "kana-RU"},
  {UKey_Kana_RE, "kana-RE"},
  {UKey_Kana_RO, "kana-RO"},
  {UKey_Kana_WA, "kana-WA"},
  {UKey_Kana_N, "kana-N"},
  {UKey_Kana_VoicedSound, "kana-voiced-sound"},
  {UKey_Kana_SemivoicedSound, "kana-semivoiced-sound"},

  {UKey_Private1, "Private1"},
  {UKey_Private2, "Private2"},
  {UKey_Private3, "Private3"},
  {UKey_Private4, "Private4"},
  {UKey_Private5, "Private5"},
  {UKey_Private6, "Private6"},
  {UKey_Private7, "Private7"},
  {UKey_Private8, "Private8"},
  {UKey_Private9, "Private9"},
  {UKey_Private10, "Private10"},
  {UKey_Private11, "Private11"},
  {UKey_Private12, "Private12"},
  {UKey_Private13, "Private13"},
  {UKey_Private14, "Private14"},
  {UKey_Private15, "Private15"},
  {UKey_Private16, "Private16"},
  {UKey_Private17, "Private17"},
  {UKey_Private18, "Private18"},
  {UKey_Private19, "Private19"},
  {UKey_Private20, "Private20"},
  {UKey_Private21, "Private21"},
  {UKey_Private22, "Private22"},
  {UKey_Private23, "Private23"},
  {UKey_Private24, "Private24"},
  {UKey_Private25, "Private25"},
  {UKey_Private26, "Private26"},
  {UKey_Private27, "Private27"},
  {UKey_Private28, "Private28"},
  {UKey_Private29, "Private29"},
  {UKey_Private30, "Private30"},
  {UKey_Shift_key, "Shift_key"},
  {UKey_Alt_key, "Alt_key"},
  {UKey_Control_key, "Control_key"},
  {UKey_Meta_key, "Meta_key"},
  {UKey_Super_key, "Super_key"},
  {UKey_Hyper_key, "Hyper_key"},
  {UKey_Shift_L, "Shift_L_key"},
  {UKey_Alt_L, "Alt_L_key"},
  {UKey_Control_L, "Control_L_key"},
  {UKey_Meta_L, "Meta_L_key"},
  {UKey_Super_L, "Super_L_key"},
  {UKey_Hyper_L, "Hyper_L_key"},
  {UKey_Shift_R, "Shift_R_key"},
  {UKey_Alt_R, "Alt_R_key"},
  {UKey_Control_R, "Control_R_key"},
  {UKey_Meta_R, "Meta_R_key"},
  {UKey_Super_R, "Super_R_key"},
  {UKey_Hyper_R, "Hyper_R_key"},

  {UKey_KP_0, "keypad-0"},
  {UKey_KP_1, "keypad-1"},
  {UKey_KP_2, "keypad-2"},
  {UKey_KP_3, "keypad-3"},
  {UKey_KP_4, "keypad-4"},
  {UKey_KP_5, "keypad-5"},
  {UKey_KP_6, "keypad-6"},
  {UKey_KP_7, "keypad-7"},
  {UKey_KP_8, "keypad-8"},
  {UKey_KP_9, "keypad-9"},
  {UKey_KP_Decimal, "keypad-decimal"},
  {UKey_KP_Separator, "keypad-separator"},
  {UKey_KP_Add, "keypad-add"},
  {UKey_KP_Subtract, "keypad-subtract"},
  {UKey_KP_Multiply, "keypad-multiply"},
  {UKey_KP_Divide, "keypad-divide"},
  {UKey_KP_Equal, "keypad-equal"},
  {UKey_KP_Enter, "keypad-enter"},

  {UKey_Caps_Lock, "caps-lock"},
  {UKey_Num_Lock, "num-lock"},
  {UKey_Scroll_Lock, "scroll-lock"},
  /*  {UKey_Other, "other"},*/
  {0, 0}
};

struct uim_key_event_ {
  uim_bool is_press;
  int key;
  int state;
  int keycode;
};

static void define_valid_key_symbols(void);
static const char *get_sym(int key);
static uim_bool filter_key(uim_context uc, uim_key_event event);
static int emergency_key_p(int key, int state);

#if 0
int uim_key_sym_to_int(uim_lisp sym);

int
uim_key_sym_to_int(uim_lisp sym_)
{
  char *sym;
  int i;

  sym = REFER_C_STR(sym_);
  for (i = 0; key_tab[i].key; i++) {
    if (!strcmp(key_tab[i].str, sym))
      return key_tab[i].key;
  }

  return 0;
}
#endif

static void
define_valid_key_symbols(void)
{
  int i;
  uim_lisp valid_key_symbols;

  valid_key_symbols = uim_scm_null();
  for (i = 0; key_tab[i].key; i++) {
    valid_key_symbols = CONS(MAKE_SYM(key_tab[i].str), valid_key_symbols);
  }
  uim_scm_eval(LIST3(MAKE_SYM("define"),
		     MAKE_SYM("valid-key-symbols"),
		     QUOTE(valid_key_symbols)));
}

static const char *
get_sym(int key)
{
  int i;

  for (i = 0; key_tab[i].key; i++) {
    if (key_tab[i].key == key)
      return key_tab[i].str;
  }

  return NULL;
}

struct filter_key_args {
  uim_context uc;
  uim_key_event event;
  /* The symbol of the key, or NULL for a key as a number. */
  const char *sym;
  uim_bool filtered;
};

static void *
filter_key_internal(struct filter_key_args *args)
{
  uim_key_event event = args->event;
  uim_lisp key, alist, filtered;

  if (args->sym)
    key = MAKE_SYM(args->sym);
  else if (ISASCII(event->key) || ISLATIN1(event->key))
    key = MAKE_INT(event->key);
  else
    /* The input method may want the key in another layout. */
    key = uim_scm_f();

  /* The keycode only when it's known. */
  alist = uim_scm_null();
  if (event->keycode > 0)
    alist = CONS(CONS(MAKE_SYM("keycode"), MAKE_INT(event->keycode)), alist);
  alist = CONS(CONS(MAKE_SYM("state"), MAKE_INT(event->state)), alist);
  alist = CONS(CONS(MAKE_SYM("key"), key), alist);
  alist = CONS(CONS(MAKE_SYM("press?"), MAKE_BOOL(event->is_press)), alist);

  filtered = uim_scm_callf("key-event-handler", "po", args->uc, alist);
  args->filtered = C_BOOL(filtered);
  return NULL;
}

static uim_bool
filter_key(uim_context uc, uim_key_event event)
{
  struct filter_key_args args;
  int key = event->key;
  int state = event->state;

  if (!uc)
    return UIM_FALSE;

  if (event->is_press
      && emergency_key_p(key, state)
      && getenv("LIBUIM_ENABLE_EMERGENCY_KEY"))
  {
    uc->is_enabled = !uc->is_enabled;
    return UIM_TRUE;
  }
  if (!uc->is_enabled)
    return UIM_FALSE;

  args.sym = ISASCII(key) ? NULL : get_sym(key);
  if (!ISASCII(key) && !args.sym && !ISLATIN1(key) && event->keycode <= 0)
    return UIM_FALSE;

  args.uc = uc;
  args.event = event;
  args.filtered = UIM_FALSE;
  uim_scm_call_with_gc_ready_stack((uim_gc_gate_func_ptr)filter_key_internal,
                                   &args);
  return args.filtered;
}

static int
emergency_key_p(int key, int state)
{
  if ((state == UMod_Shift) &&
      (key == UKey_Backspace)) {
    return 1;
  }
  return 0;
}

uim_key_event
uim_key_event_new(void)
{
  uim_key_event event;

  event = malloc(sizeof(*event));
  if (!event)
    return NULL;
  event->is_press = UIM_TRUE;
  event->key = 0;
  event->state = 0;
  event->keycode = 0;
  return event;
}

void
uim_key_event_free(uim_key_event event)
{
  free(event);
}

void
uim_key_event_set_press(uim_key_event event, uim_bool is_press)
{
  event->is_press = is_press;
}

void
uim_key_event_set_key(uim_key_event event, int key)
{
  event->key = key;
}

void
uim_key_event_set_state(uim_key_event event, int state)
{
  event->state = state;
}

void
uim_key_event_set_keycode(uim_key_event event, int keycode)
{
  event->keycode = keycode;
}

uim_bool
uim_filter_key_event(uim_context uc, uim_key_event event)
{
  uim_bool filtered;

  if (UIM_CATCH_ERROR_BEGIN())
    return UIM_FALSE;

  assert(uim_scm_gc_any_contextp());
  assert(uc);
  assert(event);
  assert(event->key >= 0);
  assert(event->state >= 0);
  assert(event->keycode >= 0);

  filtered = filter_key(uc, event);

  UIM_CATCH_ERROR_END();

  return filtered;
}

int
uim_press_key(uim_context uc, int key, int state)
{
  struct uim_key_event_ event = {UIM_TRUE, key, state, 0};

  return uim_filter_key_event(uc, &event) ? FILTERED : PASSTHROUGH;
}

int
uim_release_key(uim_context uc, int key, int state)
{
  struct uim_key_event_ event = {UIM_FALSE, key, state, 0};

  return uim_filter_key_event(uc, &event) ? FILTERED : PASSTHROUGH;
}

void
uim_init_key_subrs(void)
{
  define_valid_key_symbols();
}
