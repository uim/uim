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
 * sexp.h - S-expressions of wineime-bridge: reading requests and writing
 *          responses. Portable C, so that it's tested on Linux too.
 *
 * The format is the same as the one of uim-mozc-helper: one S-expression
 * per line. Strings are UTF-8 and \" \\ \n \r \t in them are escapes.
 */
#pragma once

#include <stddef.h>

typedef enum {
  SX_NIL,
  SX_INT,
  SX_STR,
  SX_SYM,
  SX_BOOL,
  SX_PAIR
} sx_type;

typedef struct sx
{
  sx_type t;
  long long i; /* the value of SX_INT; 0 or 1 for SX_BOOL */
  char *s;     /* SX_STR and SX_SYM: NUL-terminated; SX_STR may also
                  contain NUL */
  size_t slen;
  struct sx *car, *cdr; /* SX_PAIR */
  struct sx *next_alloc;
} sx;

typedef struct
{
  sx *allocs;
} sx_pool;

/* Reads an S-expression in TEXT[0..LEN). Returns NULL with the reason in
 * *ERR on failure. The result belongs to POOL: sx_pool_free frees it all. */
sx *
sx_parse(sx_pool *pool, const char *text, size_t len, const char **err);
void
sx_pool_free(sx_pool *pool);

int
sx_length(const sx *list); /* -1 for an improper list */
const sx *
sx_nth(const sx *list, int n); /* NULL if out of range */
int
sx_is_sym(const sx *x, const char *name);
int
sx_is_list(const sx *x); /* () or a pair */

/* A growing string buffer */
typedef struct
{
  char *p;
  size_t len, cap;
  int oom;
} sbuf;

void
sb_init(sbuf *b);
void
sb_free(sbuf *b);
void
sb_reset(sbuf *b);
void
sb_putc(sbuf *b, char c);
void
sb_putn(sbuf *b, const char *s, size_t n);
void
sb_puts(sbuf *b, const char *s);
void
sb_printf(sbuf *b, const char *fmt, ...)
#ifdef __GNUC__
  __attribute__((format(printf, 2, 3)))
#endif
  ;
/* Writes a UTF-8 string as a string of S-expressions. \" \\ \n \r are
 * escaped, \t is written as is and other control characters are dropped. */
void
sb_put_qstr(sbuf *b, const char *s, size_t n);
