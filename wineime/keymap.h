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
 * keymap.h - converts keys of uim to virtual-key codes (VK) and scan codes
 *            of Windows. Portable C, so that it's tested on Linux too.
 *
 * The keyboard is JP106. ATOK uses the upper 16 bits of the virtual key of
 * ImeToAsciiEx (the character) for typing characters, so VK is mainly for
 * command keys (conversion, arrows, function keys, ...) and combinations
 * with Ctrl and Alt.
 */
#pragma once

#include <stdint.h>

typedef struct
{
  unsigned vk; /* virtual-key code */
  unsigned sc; /* scan code (the lower 8 bits) */
  int ext;     /* extended key (bit 24 of lParam) */
  int shift;   /* Shift is needed to type the character */
  uint16_t ch; /* the character for the upper 16 bits of ImeToAsciiEx,
                  or 0 */
} wineime_key;

/* A character key of uim (a code point of Unicode): ASCII, halfwidth
 * katakana, or hiragana and katakana, which are mapped back to the keys of
 * the kana layout. Returns 1 on success. */
int
wineime_key_from_char(uint32_t code, wineime_key *k);

/* A name of a key of uim (key_tab of uim-key.c: "return", "left",
 * "Henkan_Mode", "F7", "zenkaku-hankaku", "kana-NI", ...). Returns 1 on
 * success. */
int
wineime_key_from_name(const char *name, wineime_key *k);

/* Converts hiragana, katakana or a kana symbol to a halfwidth katakana.
 * Returns 0 if it can't. */
uint16_t
wineime_kana_halfwidth(uint32_t ch);

/* 1 for a modifier: VK_SHIFT, VK_CONTROL, VK_MENU, VK_LWIN or VK_RWIN */
int
wineime_vk_is_modifier(unsigned vk);
