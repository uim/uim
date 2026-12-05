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
 * keymap.c - keys of uim to VK, scan codes and characters
 */
#include "keymap.h"

#include <stddef.h>
#include <string.h>

/*
 * The values of VK. They're here so that this doesn't need windows.h.
 * They're from the documents of Microsoft:
 *   all but K_DBE_*: "Virtual-Key Codes" (winuser.h)
 *     https://learn.microsoft.com/windows/win32/inputdev/virtual-key-codes
 *   K_DBE_*: VK_DBE_* for IMEs of East Asia (ime.h)
 *     https://learn.microsoft.com/previous-versions/windows/embedded/ee504832(v=winembedded.80)
 * The scan codes are from the table of scan codes (Scan 1 Make) of
 * "Keyboard Input Overview":
 *     https://learn.microsoft.com/windows/win32/inputdev/about-keyboard-input#scan-codes
 * Which key of JP106 gives which VK and character (kana too) is the same
 * as kbd106, the JP106 layout in Windows-driver-samples of Microsoft
 * (input/layout/fe_kbds/jpn/106/kbd106.c)
 *     https://github.com/microsoft/Windows-driver-samples
 */
enum {
  K_BACK = 0x08,
  K_TAB = 0x09,
  K_RETURN = 0x0D,
  K_SHIFT = 0x10,
  K_CONTROL = 0x11,
  K_MENU = 0x12,
  K_PAUSE = 0x13,
  K_CAPITAL = 0x14,
  K_KANA = 0x15,
  K_KANJI = 0x19,
  K_ESCAPE = 0x1B,
  K_CONVERT = 0x1C,
  K_NONCONVERT = 0x1D,
  K_SPACE = 0x20,
  K_PRIOR = 0x21,
  K_NEXT = 0x22,
  K_END = 0x23,
  K_HOME = 0x24,
  K_LEFT = 0x25,
  K_UP = 0x26,
  K_RIGHT = 0x27,
  K_DOWN = 0x28,
  K_INSERT = 0x2D,
  K_DELETE = 0x2E,
  K_LWIN = 0x5B,
  K_RWIN = 0x5C,
  K_F1 = 0x70,
  K_F24 = 0x87,
  K_NUMLOCK = 0x90,
  K_SCROLL = 0x91,
  K_OEM_1 = 0xBA,
  K_OEM_PLUS = 0xBB,
  K_OEM_COMMA = 0xBC,
  K_OEM_MINUS = 0xBD,
  K_OEM_PERIOD = 0xBE,
  K_OEM_2 = 0xBF,
  K_OEM_3 = 0xC0,
  K_OEM_4 = 0xDB,
  K_OEM_5 = 0xDC,
  K_OEM_6 = 0xDD,
  K_OEM_7 = 0xDE,
  K_OEM_102 = 0xE2,
  K_DBE_ALPHANUMERIC = 0xF0,
  K_DBE_KATAKANA = 0xF1,
  K_DBE_HIRAGANA = 0xF2,
  K_DBE_SBCSCHAR = 0xF3,
  K_DBE_DBCSCHAR = 0xF4,
  K_DBE_ROMAN = 0xF5
};

static const unsigned char sc_letter[26] = {
  0x1E, 0x30, 0x2E, 0x20, 0x12, 0x21, 0x22, 0x23, 0x17, 0x24, 0x25, 0x26, 0x32,
  0x31, 0x18, 0x19, 0x10, 0x13, 0x1F, 0x14, 0x16, 0x2F, 0x11, 0x2D, 0x15, 0x2C};

/* symbols of JP106 */
static const struct
{
  char ch;
  unsigned char vk, sc, shift;
} jp106[] = {
  {'-', K_OEM_MINUS, 0x0C, 0},
  {'=', K_OEM_MINUS, 0x0C, 1},
  {'^', K_OEM_7, 0x0D, 0},
  {'~', K_OEM_7, 0x0D, 1},
  {'\\', K_OEM_5, 0x7D, 0},
  {'|', K_OEM_5, 0x7D, 1}, /* the yen key (International3) */
  {'@', K_OEM_3, 0x1A, 0},
  {'`', K_OEM_3, 0x1A, 1},
  {'[', K_OEM_4, 0x1B, 0},
  {'{', K_OEM_4, 0x1B, 1},
  {';', K_OEM_PLUS, 0x27, 0},
  {'+', K_OEM_PLUS, 0x27, 1},
  {':', K_OEM_1, 0x28, 0},
  {'*', K_OEM_1, 0x28, 1},
  {']', K_OEM_6, 0x2B, 0},
  {'}', K_OEM_6, 0x2B, 1},
  {',', K_OEM_COMMA, 0x33, 0},
  {'<', K_OEM_COMMA, 0x33, 1},
  {'.', K_OEM_PERIOD, 0x34, 0},
  {'>', K_OEM_PERIOD, 0x34, 1},
  {'/', K_OEM_2, 0x35, 0},
  {'?', K_OEM_2, 0x35, 1},
  {'_', K_OEM_102, 0x73, 1}, /* the ro key (International1) */
  {'!', '1', 0x02, 1},
  {'"', '2', 0x03, 1},
  {'#', '3', 0x04, 1},
  {'$', '4', 0x05, 1},
  {'%', '5', 0x06, 1},
  {'&', '6', 0x07, 1},
  {'\'', '7', 0x08, 1},
  {'(', '8', 0x09, 1},
  {')', '9', 0x0A, 1},
};

/* the kana layout of JP106: the ASCII character of the key (its position)
 * -> halfwidth katakana (without Shift / with Shift) */
static const struct
{
  char key;
  uint16_t hw, hw_s;
} kana106[] = {
  {'1', 0xFF87, 0},      {'2', 0xFF8C, 0},      {'3', 0xFF71, 0xFF67},
  {'4', 0xFF73, 0xFF69}, {'5', 0xFF74, 0xFF6A}, {'6', 0xFF75, 0xFF6B},
  {'7', 0xFF94, 0xFF6C}, {'8', 0xFF95, 0xFF6D}, {'9', 0xFF96, 0xFF6E},
  {'0', 0xFF9C, 0xFF66}, {'-', 0xFF8E, 0},      {'^', 0xFF8D, 0},
  {'\\', 0xFF70, 0},     {'q', 0xFF80, 0},      {'w', 0xFF83, 0},
  {'e', 0xFF72, 0xFF68}, {'r', 0xFF7D, 0},      {'t', 0xFF76, 0},
  {'y', 0xFF9D, 0},      {'u', 0xFF85, 0},      {'i', 0xFF86, 0},
  {'o', 0xFF97, 0},      {'p', 0xFF7E, 0},      {'@', 0xFF9E, 0},
  {'[', 0xFF9F, 0xFF62}, {'a', 0xFF81, 0},      {'s', 0xFF84, 0},
  {'d', 0xFF7C, 0},      {'f', 0xFF8A, 0},      {'g', 0xFF77, 0},
  {'h', 0xFF78, 0},      {'j', 0xFF8F, 0},      {'k', 0xFF89, 0},
  {'l', 0xFF98, 0},      {';', 0xFF9A, 0},      {':', 0xFF79, 0},
  {']', 0xFF91, 0xFF63}, {'z', 0xFF82, 0xFF6F}, {'x', 0xFF7B, 0},
  {'c', 0xFF7F, 0},      {'v', 0xFF8B, 0},      {'b', 0xFF7A, 0},
  {'n', 0xFF90, 0},      {'m', 0xFF93, 0},      {',', 0xFF88, 0xFF64},
  {'.', 0xFF99, 0xFF61}, {'/', 0xFF92, 0xFF65}, {'_', 0xFF9B, 0},
};

/* hiragana, katakana and kana symbols -> halfwidth katakana, sorted.
 * For each of U+FF61..U+FF9F, its NFKC form maps to it; each hiragana
 * maps to the same one as its katakana; and U+309B and U+309C (the spacing
 * (semi-)voiced sound marks) map to U+FF9E and U+FF9F. */
static const struct
{
  uint16_t from, hw;
} kana_hw_tab[] = {
  {0x3001, 0xFF64}, {0x3002, 0xFF61}, {0x300C, 0xFF62}, {0x300D, 0xFF63},
  {0x3041, 0xFF67}, {0x3042, 0xFF71}, {0x3043, 0xFF68}, {0x3044, 0xFF72},
  {0x3045, 0xFF69}, {0x3046, 0xFF73}, {0x3047, 0xFF6A}, {0x3048, 0xFF74},
  {0x3049, 0xFF6B}, {0x304A, 0xFF75}, {0x304B, 0xFF76}, {0x304D, 0xFF77},
  {0x304F, 0xFF78}, {0x3051, 0xFF79}, {0x3053, 0xFF7A}, {0x3055, 0xFF7B},
  {0x3057, 0xFF7C}, {0x3059, 0xFF7D}, {0x305B, 0xFF7E}, {0x305D, 0xFF7F},
  {0x305F, 0xFF80}, {0x3061, 0xFF81}, {0x3063, 0xFF6F}, {0x3064, 0xFF82},
  {0x3066, 0xFF83}, {0x3068, 0xFF84}, {0x306A, 0xFF85}, {0x306B, 0xFF86},
  {0x306C, 0xFF87}, {0x306D, 0xFF88}, {0x306E, 0xFF89}, {0x306F, 0xFF8A},
  {0x3072, 0xFF8B}, {0x3075, 0xFF8C}, {0x3078, 0xFF8D}, {0x307B, 0xFF8E},
  {0x307E, 0xFF8F}, {0x307F, 0xFF90}, {0x3080, 0xFF91}, {0x3081, 0xFF92},
  {0x3082, 0xFF93}, {0x3083, 0xFF6C}, {0x3084, 0xFF94}, {0x3085, 0xFF6D},
  {0x3086, 0xFF95}, {0x3087, 0xFF6E}, {0x3088, 0xFF96}, {0x3089, 0xFF97},
  {0x308A, 0xFF98}, {0x308B, 0xFF99}, {0x308C, 0xFF9A}, {0x308D, 0xFF9B},
  {0x308F, 0xFF9C}, {0x3092, 0xFF66}, {0x3093, 0xFF9D}, {0x3099, 0xFF9E},
  {0x309A, 0xFF9F}, {0x309B, 0xFF9E}, {0x309C, 0xFF9F}, {0x30A1, 0xFF67},
  {0x30A2, 0xFF71}, {0x30A3, 0xFF68}, {0x30A4, 0xFF72}, {0x30A5, 0xFF69},
  {0x30A6, 0xFF73}, {0x30A7, 0xFF6A}, {0x30A8, 0xFF74}, {0x30A9, 0xFF6B},
  {0x30AA, 0xFF75}, {0x30AB, 0xFF76}, {0x30AD, 0xFF77}, {0x30AF, 0xFF78},
  {0x30B1, 0xFF79}, {0x30B3, 0xFF7A}, {0x30B5, 0xFF7B}, {0x30B7, 0xFF7C},
  {0x30B9, 0xFF7D}, {0x30BB, 0xFF7E}, {0x30BD, 0xFF7F}, {0x30BF, 0xFF80},
  {0x30C1, 0xFF81}, {0x30C3, 0xFF6F}, {0x30C4, 0xFF82}, {0x30C6, 0xFF83},
  {0x30C8, 0xFF84}, {0x30CA, 0xFF85}, {0x30CB, 0xFF86}, {0x30CC, 0xFF87},
  {0x30CD, 0xFF88}, {0x30CE, 0xFF89}, {0x30CF, 0xFF8A}, {0x30D2, 0xFF8B},
  {0x30D5, 0xFF8C}, {0x30D8, 0xFF8D}, {0x30DB, 0xFF8E}, {0x30DE, 0xFF8F},
  {0x30DF, 0xFF90}, {0x30E0, 0xFF91}, {0x30E1, 0xFF92}, {0x30E2, 0xFF93},
  {0x30E3, 0xFF6C}, {0x30E4, 0xFF94}, {0x30E5, 0xFF6D}, {0x30E6, 0xFF95},
  {0x30E7, 0xFF6E}, {0x30E8, 0xFF96}, {0x30E9, 0xFF97}, {0x30EA, 0xFF98},
  {0x30EB, 0xFF99}, {0x30EC, 0xFF9A}, {0x30ED, 0xFF9B}, {0x30EF, 0xFF9C},
  {0x30F2, 0xFF66}, {0x30F3, 0xFF9D}, {0x30FB, 0xFF65}, {0x30FC, 0xFF70},
};

/* names of keys of uim */
static const struct
{
  const char *name;
  unsigned short vk, sc;
  unsigned char ext;
  uint16_t ch;
} named[] = {
  {"backspace", K_BACK, 0x0E, 0, 0x08},
  {"delete", K_DELETE, 0x53, 1, 0},
  {"escape", K_ESCAPE, 0x01, 0, 0x1B},
  {"return", K_RETURN, 0x1C, 0, 0x0D},
  {"tab", K_TAB, 0x0F, 0, 0x09},
  {"left", K_LEFT, 0x4B, 1, 0},
  {"up", K_UP, 0x48, 1, 0},
  {"right", K_RIGHT, 0x4D, 1, 0},
  {"down", K_DOWN, 0x50, 1, 0},
  {"prior", K_PRIOR, 0x49, 1, 0},
  {"next", K_NEXT, 0x51, 1, 0},
  {"home", K_HOME, 0x47, 1, 0},
  {"end", K_END, 0x4F, 1, 0},
  {"insert", K_INSERT, 0x52, 1, 0},
  {"yen", K_OEM_5, 0x7D, 0, '\\'},
  /* Japanese keys. Zenkaku/Hankaku is at 0x29 and Eisu at 0x3A (Caps Lock).
   * 0x70, 0x79 and 0x7B are International2/4/5: Katakana/Hiragana,
   * Henkan and Muhenkan. */
  {"zenkaku-hankaku", K_DBE_SBCSCHAR, 0x29, 0, 0},
  {"zenkaku", K_DBE_DBCSCHAR, 0x29, 0, 0},
  {"hankaku", K_DBE_SBCSCHAR, 0x29, 0, 0},
  {"Kanji",
   K_DBE_SBCSCHAR,
   0x29,
   0,
   0}, /* Alt+Zenkaku/Hankaku. ATOK ignored VK_KANJI. */
  {"Muhenkan", K_NONCONVERT, 0x7B, 0, 0},
  {"Henkan_Mode", K_CONVERT, 0x79, 0, 0},
  {"hiragana-katakana", K_DBE_HIRAGANA, 0x70, 0, 0},
  {"hiragana", K_DBE_HIRAGANA, 0x70, 0, 0},
  {"katakana", K_DBE_KATAKANA, 0x70, 0, 0}, /* Shift+Katakana/Hiragana */
  {"romaji", K_DBE_ROMAN, 0x70, 0, 0},      /* Alt+Katakana/Hiragana */
  {"eisu-toggle", K_DBE_ALPHANUMERIC, 0x3A, 0, 0},
  {"eisu-shift", K_DBE_ALPHANUMERIC, 0x3A, 0, 0},
  {"caps-lock", K_CAPITAL, 0x3A, 0, 0},
  {"num-lock", K_NUMLOCK, 0x45, 0, 0},
  {"scroll-lock", K_SCROLL, 0x46, 0, 0},
  /* modifiers */
  {"Shift_key", K_SHIFT, 0x2A, 0, 0},
  {"Shift_L_key", K_SHIFT, 0x2A, 0, 0},
  {"Shift_R_key", K_SHIFT, 0x36, 0, 0},
  {"Control_key", K_CONTROL, 0x1D, 0, 0},
  {"Control_L_key", K_CONTROL, 0x1D, 0, 0},
  {"Control_R_key", K_CONTROL, 0x1D, 1, 0},
  {"Alt_key", K_MENU, 0x38, 0, 0},
  {"Alt_L_key", K_MENU, 0x38, 0, 0},
  {"Alt_R_key", K_MENU, 0x38, 1, 0},
  {"Meta_key", K_MENU, 0x38, 0, 0},
  {"Meta_L_key", K_MENU, 0x38, 0, 0},
  {"Meta_R_key", K_MENU, 0x38, 1, 0},
  {"Super_key", K_LWIN, 0x5B, 1, 0},
  {"Super_L_key", K_LWIN, 0x5B, 1, 0},
  {"Super_R_key", K_RWIN, 0x5C, 1, 0},
};

/* kana-* of uim-key.c are in the order of XK_kana_fullstop..
 * XK_semivoicedsound, which is U+FF61..U+FF9F as is. */
static const char *const kana_names[] = {
  "fullstop",
  "opening-bracket",
  "closing-bracket",
  "comma",
  "conjunctive",
  "WO",
  "a",
  "i",
  "u",
  "e",
  "o",
  "ya",
  "yu",
  "yo",
  "tsu",
  "prolonged-sound",
  "A",
  "I",
  "U",
  "E",
  "O",
  "KA",
  "KI",
  "KU",
  "KE",
  "KO",
  "SA",
  "SHI",
  "SU",
  "SE",
  "SO",
  "TA",
  "CHI",
  "TSU",
  "TE",
  "TO",
  "NA",
  "NI",
  "NU",
  "NE",
  "NO",
  "HA",
  "HI",
  "FU",
  "HE",
  "HO",
  "MA",
  "MI",
  "MU",
  "ME",
  "MO",
  "YA",
  "YU",
  "YO",
  "RA",
  "RI",
  "RU",
  "RE",
  "RO",
  "WA",
  "N",
  "voiced-sound",
  "semivoiced-sound",
};

static int
ascii_key(unsigned code, wineime_key *k)
{
  size_t i;
  memset(k, 0, sizeof *k);
  k->ch = (uint16_t)code;
  if (code == ' ') {
    k->vk = K_SPACE;
    k->sc = 0x39;
    return 1;
  }
  if (code >= 'a' && code <= 'z') {
    k->vk = 'A' + (code - 'a');
    k->sc = sc_letter[code - 'a'];
    return 1;
  }
  if (code >= 'A' && code <= 'Z') {
    k->vk = code;
    k->sc = sc_letter[code - 'A'];
    k->shift = 1;
    return 1;
  }
  if (code >= '1' && code <= '9') {
    k->vk = code;
    k->sc = 0x02 + (code - '1');
    return 1;
  }
  if (code == '0') {
    k->vk = '0';
    k->sc = 0x0B;
    return 1;
  }
  for (i = 0; i < sizeof jp106 / sizeof jp106[0]; i++)
    if ((unsigned char)jp106[i].ch == code) {
      k->vk = jp106[i].vk;
      k->sc = jp106[i].sc;
      k->shift = jp106[i].shift;
      return 1;
    }
  return 0;
}

uint16_t
wineime_kana_halfwidth(uint32_t ch)
{
  size_t lo = 0, hi = sizeof kana_hw_tab / sizeof kana_hw_tab[0];
  if (ch >= 0xFF61 && ch <= 0xFF9F)
    return (uint16_t)ch;
  while (lo < hi) {
    size_t mid = (lo + hi) / 2;
    if (kana_hw_tab[mid].from == ch)
      return kana_hw_tab[mid].hw;
    if (kana_hw_tab[mid].from < ch)
      lo = mid + 1;
    else
      hi = mid;
  }
  return 0;
}

/* Finds the key that types a halfwidth katakana in the kana layout. */
static int
kana_key(uint16_t hw, wineime_key *k)
{
  size_t i;
  for (i = 0; i < sizeof kana106 / sizeof kana106[0]; i++) {
    int s;
    if (kana106[i].hw == hw)
      s = 0;
    else if (kana106[i].hw_s && kana106[i].hw_s == hw)
      s = 1;
    else
      continue;
    if (!ascii_key((unsigned char)kana106[i].key, k))
      return 0;
    /* '_' needs Shift in jp106[] but the ro key doesn't in the kana layout. */
    k->shift = s;
    k->ch = hw;
    return 1;
  }
  return 0;
}

int
wineime_key_from_char(uint32_t code, wineime_key *k)
{
  uint16_t hw;
  if (code < 0x80)
    return code >= 0x20 && code != 0x7f && ascii_key(code, k);
  if (code == 0xA5) { /* YEN SIGN */
    if (!ascii_key('\\', k))
      return 0;
    return 1;
  }
  if ((hw = wineime_kana_halfwidth(code)) != 0)
    return kana_key(hw, k);
  return 0;
}

int
wineime_key_from_name(const char *name, wineime_key *k)
{
  size_t i;
  memset(k, 0, sizeof *k);
  for (i = 0; i < sizeof named / sizeof named[0]; i++)
    if (!strcmp(named[i].name, name)) {
      k->vk = named[i].vk;
      k->sc = named[i].sc;
      k->ext = named[i].ext;
      k->ch = named[i].ch;
      return 1;
    }
  if (name[0] == 'F' && name[1] >= '1' && name[1] <= '9') {
    int n = 0;
    const char *p = name + 1;
    while (*p >= '0' && *p <= '9' && n < 100)
      n = n * 10 + (*p++ - '0');
    if (*p || n < 1 || n > 24)
      return 0;
    k->vk = K_F1 + (unsigned)(n - 1);
    k->sc = n <= 10 ? 0x3A + (unsigned)n : n == 11 ? 0x57 : n == 12 ? 0x58 : 0;
    return 1;
  }
  if (!strncmp(name, "kana-", 5)) {
    for (i = 0; i < sizeof kana_names / sizeof kana_names[0]; i++)
      if (!strcmp(kana_names[i], name + 5))
        return kana_key((uint16_t)(0xFF61 + i), k);
    return 0;
  }
  return 0;
}

int
wineime_vk_is_modifier(unsigned vk)
{
  return vk == K_SHIFT || vk == K_CONTROL || vk == K_MENU || vk == K_LWIN ||
         vk == K_RWIN;
}
