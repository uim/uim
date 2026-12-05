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
 * sexp.c - S-expressions of wineime-bridge
 */
#include "sexp.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define SX_MAX_DEPTH 32

typedef struct
{
  sx_pool *pool;
  const char *p, *end;
  const char *err;
  int depth;
} reader;

static sx *
new_node(reader *r, sx_type t)
{
  sx *x = calloc(1, sizeof *x);
  if (!x) {
    r->err = "out of memory";
    return NULL;
  }
  x->t = t;
  x->next_alloc = r->pool->allocs;
  r->pool->allocs = x;
  return x;
}

static int
is_delim(char c)
{
  return c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '(' ||
         c == ')' || c == '"' || c == ';';
}

static void
skip_space(reader *r)
{
  while (r->p < r->end) {
    char c = *r->p;
    if (c == ' ' || c == '\t' || c == '\r' || c == '\n')
      r->p++;
    else if (c == ';') {
      while (r->p < r->end && *r->p != '\n')
        r->p++;
    } else
      break;
  }
}

static sx *
read_datum(reader *r);

static sx *
read_list(reader *r)
{
  sx *head = NULL, **tail = &head;
  if (++r->depth > SX_MAX_DEPTH) {
    r->err = "nested too deeply";
    return NULL;
  }
  r->p++; /* '(' */
  for (;;) {
    sx *item, *pair;
    skip_space(r);
    if (r->p >= r->end) {
      r->err = "unterminated list";
      return NULL;
    }
    if (*r->p == ')') {
      r->p++;
      break;
    }
    /* a dotted pair */
    if (*r->p == '.' && r->p + 1 < r->end && is_delim(r->p[1]) && head) {
      r->p++;
      if (!(item = read_datum(r)))
        return NULL;
      *tail = item;
      tail = NULL;
      skip_space(r);
      if (r->p >= r->end || *r->p != ')') {
        r->err = "bad dotted list";
        return NULL;
      }
      r->p++;
      break;
    }
    if (!(item = read_datum(r)))
      return NULL;
    if (!(pair = new_node(r, SX_PAIR)))
      return NULL;
    pair->car = item;
    *tail = pair;
    tail = &pair->cdr;
  }
  if (tail) {
    sx *nil = new_node(r, SX_NIL);
    if (!nil)
      return NULL;
    *tail = nil;
  }
  r->depth--;
  if (!head)
    head = new_node(r, SX_NIL);
  return head;
}

static sx *
read_string(reader *r)
{
  const char *q;
  char *buf, *o;
  sx *x;
  r->p++; /* '"' */
  q = r->p;
  /* the upper bound of the length: unescaping only shortens it */
  while (q < r->end && *q != '"') {
    if (*q == '\\')
      q++;
    q++;
  }
  if (q >= r->end) {
    r->err = "unterminated string";
    return NULL;
  }
  if (!(buf = malloc((size_t)(q - r->p) + 1))) {
    r->err = "out of memory";
    return NULL;
  }
  o = buf;
  while (r->p < q) {
    char c = *r->p++;
    if (c == '\\' && r->p < q) {
      char e = *r->p++;
      switch (e) {
      case 'n':
        *o++ = '\n';
        break;
      case 'r':
        *o++ = '\r';
        break;
      case 't':
        *o++ = '\t';
        break;
      default:
        *o++ = e;
        break;
      }
    } else {
      *o++ = c;
    }
  }
  *o = 0;
  r->p = q + 1;
  if (!(x = new_node(r, SX_STR))) {
    free(buf);
    return NULL;
  }
  x->s = buf;
  x->slen = (size_t)(o - buf);
  return x;
}

static sx *
read_atom(reader *r)
{
  const char *start = r->p;
  size_t n, i;
  int digits = 1;
  sx *x;
  while (r->p < r->end && !is_delim(*r->p))
    r->p++;
  n = (size_t)(r->p - start);
  if (n == 0) {
    r->err = "unexpected character";
    return NULL;
  }
  if (*start == '#') {
    if ((n == 2 && start[1] == 't') || (n == 5 && !memcmp(start, "#true", 5))) {
      if (!(x = new_node(r, SX_BOOL)))
        return NULL;
      x->i = 1;
      return x;
    }
    if ((n == 2 && start[1] == 'f') ||
        (n == 6 && !memcmp(start, "#false", 6))) {
      return new_node(r, SX_BOOL);
    }
    r->err = "unknown # syntax";
    return NULL;
  }
  i = (start[0] == '-' || start[0] == '+') ? 1 : 0;
  if (i == n)
    digits = 0;
  for (; i < n; i++)
    if (start[i] < '0' || start[i] > '9') {
      digits = 0;
      break;
    }
  if (digits && n < 19) {
    char tmp[24];
    memcpy(tmp, start, n);
    tmp[n] = 0;
    if (!(x = new_node(r, SX_INT)))
      return NULL;
    x->i = strtoll(tmp, NULL, 10);
    return x;
  }
  if (!(x = new_node(r, SX_SYM)))
    return NULL;
  if (!(x->s = malloc(n + 1))) {
    r->err = "out of memory";
    return NULL;
  }
  memcpy(x->s, start, n);
  x->s[n] = 0;
  x->slen = n;
  return x;
}

static sx *
read_datum(reader *r)
{
  skip_space(r);
  if (r->p >= r->end) {
    r->err = "unexpected end of input";
    return NULL;
  }
  switch (*r->p) {
  case '(':
    return read_list(r);
  case ')':
    r->err = "unexpected ')'";
    return NULL;
  case '"':
    return read_string(r);
  case '\'':
    r->err = "quote is not supported";
    return NULL;
  default:
    return read_atom(r);
  }
}

sx *
sx_parse(sx_pool *pool, const char *text, size_t len, const char **err)
{
  reader r;
  sx *x;
  r.pool = pool;
  r.p = text;
  r.end = text + len;
  r.err = NULL;
  r.depth = 0;
  x = read_datum(&r);
  if (x) {
    skip_space(&r);
    if (r.p < r.end) {
      r.err = "trailing data";
      x = NULL;
    }
  }
  if (!x && err)
    *err = r.err ? r.err : "parse error";
  return x;
}

void
sx_pool_free(sx_pool *pool)
{
  sx *x = pool->allocs;
  while (x) {
    sx *n = x->next_alloc;
    if (x->t == SX_STR || x->t == SX_SYM)
      free(x->s);
    free(x);
    x = n;
  }
  pool->allocs = NULL;
}

int
sx_length(const sx *list)
{
  int n = 0;
  while (list && list->t == SX_PAIR) {
    n++;
    list = list->cdr;
  }
  return (list && list->t == SX_NIL) ? n : -1;
}

const sx *
sx_nth(const sx *list, int n)
{
  while (list && list->t == SX_PAIR) {
    if (n-- == 0)
      return list->car;
    list = list->cdr;
  }
  return NULL;
}

int
sx_is_sym(const sx *x, const char *name)
{
  return x && x->t == SX_SYM && !strcmp(x->s, name);
}

int
sx_is_list(const sx *x)
{
  return x && (x->t == SX_NIL || x->t == SX_PAIR);
}

/* ---------- sbuf ---------- */

void
sb_init(sbuf *b)
{
  b->p = NULL;
  b->len = b->cap = 0;
  b->oom = 0;
}
void
sb_free(sbuf *b)
{
  free(b->p);
  sb_init(b);
}
void
sb_reset(sbuf *b)
{
  b->len = 0;
  if (b->p)
    b->p[0] = 0;
}

static int
sb_reserve(sbuf *b, size_t extra)
{
  size_t need = b->len + extra + 1;
  char *np;
  size_t nc;
  if (b->oom)
    return 0;
  if (need <= b->cap)
    return 1;
  nc = b->cap ? b->cap : 256;
  while (nc < need)
    nc *= 2;
  if (!(np = realloc(b->p, nc))) {
    b->oom = 1;
    return 0;
  }
  b->p = np;
  b->cap = nc;
  return 1;
}

void
sb_putn(sbuf *b, const char *s, size_t n)
{
  if (!sb_reserve(b, n))
    return;
  memcpy(b->p + b->len, s, n);
  b->len += n;
  b->p[b->len] = 0;
}

void
sb_putc(sbuf *b, char c)
{
  sb_putn(b, &c, 1);
}
void
sb_puts(sbuf *b, const char *s)
{
  sb_putn(b, s, strlen(s));
}

void
sb_printf(sbuf *b, const char *fmt, ...)
{
  char tmp[512];
  va_list ap;
  int n;
  va_start(ap, fmt);
  n = vsnprintf(tmp, sizeof tmp, fmt, ap);
  va_end(ap);
  if (n < 0)
    return;
  if ((size_t)n < sizeof tmp) {
    sb_putn(b, tmp, (size_t)n);
    return;
  }
  if (!sb_reserve(b, (size_t)n))
    return;
  va_start(ap, fmt);
  vsnprintf(b->p + b->len, (size_t)n + 1, fmt, ap);
  va_end(ap);
  b->len += (size_t)n;
}

void
sb_put_qstr(sbuf *b, const char *s, size_t n)
{
  size_t i;
  sb_putc(b, '"');
  for (i = 0; i < n; i++) {
    unsigned char c = (unsigned char)s[i];
    switch (c) {
    case '\\':
      sb_puts(b, "\\\\");
      break;
    case '"':
      sb_puts(b, "\\\"");
      break;
    case '\n':
      sb_puts(b, "\\n");
      break;
    case '\r':
      sb_puts(b, "\\r");
      break;
    case '\t':
      sb_putc(b, '\t');
      break;
    default:
      if (c >= 0x20 && c != 0x7f)
        sb_putc(b, (char)c);
      break;
    }
  }
  sb_putc(b, '"');
}
