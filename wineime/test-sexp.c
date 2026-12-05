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
 * test-sexp.c - unit tests of sexp.c
 */
#include "sexp.h"

#include <stdio.h>
#include <string.h>

static int failures;

#define CHECK(cond)                                                            \
  do {                                                                         \
    if (!(cond)) {                                                             \
      printf("FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond);                   \
      failures++;                                                              \
    }                                                                          \
  } while (0)

static const sx *
parse(sx_pool *pool, const char *s)
{
  const char *err = NULL;
  sx *x = sx_parse(pool, s, strlen(s), &err);
  if (!x)
    printf("  parse error for <%s>: %s\n", s, err);
  return x;
}

static void
test_sexp(void)
{
  sx_pool pool = {0};
  const sx *x;
  const char *err;
  sbuf b;

  x = parse(&pool, "(12 PressKey 3 97 (shift ctrl) \"\xE3\x81\x9F\")");
  CHECK(x && sx_length(x) == 6);
  CHECK(sx_nth(x, 0)->t == SX_INT && sx_nth(x, 0)->i == 12);
  CHECK(sx_is_sym(sx_nth(x, 1), "PressKey"));
  CHECK(sx_nth(x, 3)->i == 97);
  CHECK(sx_length(sx_nth(x, 4)) == 2 &&
        sx_is_sym(sx_nth(sx_nth(x, 4), 1), "ctrl"));
  CHECK(sx_nth(x, 5)->t == SX_STR && !strcmp(sx_nth(x, 5)->s, "\xE3\x81\x9F"));

  x = parse(&pool, "  (1 Reconvert 2 \"a\\\"b\\\\c\\nd\")  ");
  CHECK(x && !strcmp(sx_nth(x, 3)->s, "a\"b\\c\nd") && sx_nth(x, 3)->slen == 7);

  x = parse(&pool, "(0 Hello)");
  CHECK(x && sx_length(x) == 2);
  x = parse(&pool, "(5 SetOpen 1 #f)");
  CHECK(x && sx_nth(x, 3)->t == SX_BOOL && sx_nth(x, 3)->i == 0);
  x = parse(&pool, "(5 PressKey 1 return ())");
  CHECK(x && sx_is_sym(sx_nth(x, 3), "return") && sx_nth(x, 4)->t == SX_NIL);
  x = parse(&pool, "((a . 1) (b . -2))");
  CHECK(x && sx_nth(x, 1)->t == SX_PAIR && sx_nth(x, 1)->cdr->i == -2);
  x = parse(&pool, "(F7 Henkan_Mode kana-NI -)");
  CHECK(x && sx_is_sym(sx_nth(x, 3), "-"));

  CHECK(!sx_parse(&pool, "(1 2", 4, &err));
  CHECK(!sx_parse(&pool, "(1 \"abc)", 8, &err));
  CHECK(!sx_parse(&pool, ")", 1, &err));
  CHECK(!sx_parse(&pool, "(1) 2", 5, &err));
  CHECK(!sx_parse(&pool, "", 0, &err));
  CHECK(!sx_parse(&pool, "(1 . 2 3)", 9, &err));
  CHECK(!sx_parse(&pool, "'a", 2, &err));
  CHECK(!sx_parse(&pool, "#x", 2, &err));
  x = parse(&pool, "(#true #false + -1 12345678901234567890 \"a\\tb\")");
  CHECK(x && sx_nth(x, 0)->t == SX_BOOL && sx_nth(x, 0)->i == 1);
  CHECK(x && sx_nth(x, 1)->t == SX_BOOL && sx_nth(x, 1)->i == 0);
  CHECK(x && sx_is_sym(sx_nth(x, 2), "+"));
  CHECK(x && sx_nth(x, 3)->t == SX_INT && sx_nth(x, 3)->i == -1);
  /* too long for an integer */
  CHECK(x && sx_nth(x, 4)->t == SX_SYM);
  CHECK(x && !strcmp(sx_nth(x, 5)->s, "a\tb"));
  CHECK(x && sx_length(x) == 6 && !sx_nth(x, 6));
  x = parse(&pool, "(1 . 2)");
  CHECK(x && sx_length(x) == -1 && !sx_is_list(x->car) && sx_is_list(x));
  x = parse(&pool, "; comment\n(1 ; comment\n 2)");
  CHECK(x && sx_length(x) == 2);
  {
    char deep[200];
    int i;
    for (i = 0; i < 100; i++)
      deep[i] = '(';
    for (i = 0; i < 100; i++)
      deep[100 + i] = ')';
    CHECK(!sx_parse(&pool, deep, 200, &err));
    /* 32 levels are the maximum */
    CHECK(sx_parse(&pool, deep + 100 - 32, 64, &err) != NULL);
    CHECK(!sx_parse(&pool, deep + 100 - 33, 66, &err));
  }
  sx_pool_free(&pool);

  sb_init(&b);
  sb_put_qstr(&b,
              "a\"b\\c\nd\x01"
              "e",
              9);
  CHECK(!strcmp(b.p, "\"a\\\"b\\\\c\\nde\""));
  sb_reset(&b);
  sb_printf(&b, "((event-id . %d)", 7);
  CHECK(!strcmp(b.p, "((event-id . 7)"));
  /* round trip */
  sb_reset(&b);
  sb_put_qstr(&b, "\xE6\x97\xA5\xE6\x9C\xAC\"\\", 8);
  x = parse(&pool, b.p);
  CHECK(x && x->t == SX_STR && !strcmp(x->s, "\xE6\x97\xA5\xE6\x9C\xAC\"\\"));
  sx_pool_free(&pool);
  sb_free(&b);
}

int
main(void)
{
  test_sexp();
  if (failures) {
    printf("%d failure(s)\n", failures);
    return 1;
  }
  printf("all tests passed\n");
  return 0;
}
