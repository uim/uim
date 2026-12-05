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
 * test-keymap.c - unit tests of keymap.c
 */
#include "keymap.h"

#include <stdio.h>

static int failures;

#define CHECK(cond)                                                            \
  do {                                                                         \
    if (!(cond)) {                                                             \
      printf("FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond);                   \
      failures++;                                                              \
    }                                                                          \
  } while (0)

static void
test_keymap(void)
{
  wineime_key k;
  CHECK(wineime_key_from_char('a', &k) && k.vk == 'A' && k.sc == 0x1E &&
        !k.shift && k.ch == 'a');
  CHECK(wineime_key_from_char('A', &k) && k.vk == 'A' && k.shift &&
        k.ch == 'A');
  CHECK(wineime_key_from_char(' ', &k) && k.vk == 0x20 && k.ch == ' ');
  CHECK(wineime_key_from_char('@', &k) && k.vk == 0xC0 && !k.shift);
  CHECK(wineime_key_from_char('!', &k) && k.vk == '1' && k.shift);
  CHECK(wineime_key_from_char('_', &k) && k.vk == 0xE2 && k.shift);
  CHECK(!wineime_key_from_char(0x7f, &k));
  CHECK(!wineime_key_from_char(0x1b, &k));
  /* kana */
  CHECK(wineime_key_from_char(0x306B /* HIRAGANA NI */, &k) && k.vk == 'I' &&
        k.ch == 0xFF86 && !k.shift);
  CHECK(wineime_key_from_char(0x30CB /* KATAKANA NI */, &k) && k.vk == 'I' &&
        k.ch == 0xFF86);
  CHECK(wineime_key_from_char(0x3092 /* HIRAGANA WO */, &k) && k.vk == '0' &&
        k.shift && k.ch == 0xFF66);
  CHECK(wineime_key_from_char(0x308D /* HIRAGANA RO */, &k) && k.vk == 0xE2 &&
        !k.shift && k.ch == 0xFF9B);
  CHECK(wineime_key_from_char(0x30FC /* PROLONGED SOUND MARK */, &k) &&
        k.vk == 0xDC && k.ch == 0xFF70);
  CHECK(wineime_key_from_char(0x309B /* VOICED SOUND MARK */, &k) &&
        k.vk == 0xC0 && k.ch == 0xFF9E);
  CHECK(wineime_key_from_char(0x3002 /* IDEOGRAPHIC FULL STOP */, &k) &&
        k.vk == 0xBE && k.shift && k.ch == 0xFF61);
  CHECK(wineime_key_from_char(0xFF71 /* HALFWIDTH KATAKANA A */, &k) &&
        k.vk == '3' && k.ch == 0xFF71);
  CHECK(!wineime_key_from_char(0x304C /* HIRAGANA GA: two keys */, &k));
  CHECK(!wineime_key_from_char(0x4E00, &k));
  CHECK(wineime_kana_halfwidth(0x305F) == 0xFF80); /* HIRAGANA TA */
  CHECK(wineime_kana_halfwidth(0x30FB) == 0xFF65); /* KATAKANA MIDDLE DOT */
  CHECK(wineime_kana_halfwidth(0x300C) == 0xFF62); /* LEFT CORNER BRACKET */
  CHECK(wineime_kana_halfwidth('a') == 0);
  /* names */
  CHECK(wineime_key_from_name("return", &k) && k.vk == 0x0D && k.ch == 0x0D);
  CHECK(wineime_key_from_name("left", &k) && k.vk == 0x25 && k.ext);
  CHECK(wineime_key_from_name("Henkan_Mode", &k) && k.vk == 0x1C);
  CHECK(wineime_key_from_name("zenkaku-hankaku", &k) && k.vk == 0xF3);
  CHECK(wineime_key_from_name("F7", &k) && k.vk == 0x76 && k.sc == 0x41);
  CHECK(wineime_key_from_name("F11", &k) && k.vk == 0x7A && k.sc == 0x57);
  CHECK(wineime_key_from_name("F24", &k) && k.vk == 0x87);
  CHECK(!wineime_key_from_name("F25", &k));
  CHECK(!wineime_key_from_name("F", &k));
  CHECK(wineime_key_from_name("kana-NI", &k) && k.vk == 'I' && k.ch == 0xFF86);
  CHECK(wineime_key_from_name("kana-WO", &k) && k.vk == '0' && k.shift &&
        k.ch == 0xFF66);
  CHECK(wineime_key_from_name("kana-voiced-sound", &k) && k.ch == 0xFF9E);
  CHECK(wineime_key_from_name("kana-RO", &k) && k.vk == 0xE2 && !k.shift);
  CHECK(wineime_key_from_name("Shift_L_key", &k) &&
        wineime_vk_is_modifier(k.vk));
  CHECK(!wineime_key_from_name("Multi_key", &k));
  CHECK(!wineime_key_from_name("kana-XX", &k));
}

int
main(void)
{
  test_keymap();
  if (failures) {
    printf("%d failure(s)\n", failures);
    return 1;
  }
  printf("all tests passed\n");
  return 0;
}
