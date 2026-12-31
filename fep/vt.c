/*

  Copyright (c) 2026 uim Project https://github.com/uim/uim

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

#include "vt.h"
#include "uim-fep.h"

#include <vterm.h>

#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>

#include "escseq.h"
#include "str.h"

/* Growable byte buffer used to build terminal output. */
struct byte_buffer {
  char *data;
  size_t len;
  size_t capacity;
};

static int append_data(struct byte_buffer *buffer, const char *data, size_t len)
{
  size_t capacity;
  char *new_data;

  if (len > SIZE_MAX - buffer->len) {
    return FALSE;
  }
  if (buffer->len + len > buffer->capacity) {
    capacity = buffer->capacity == 0 ? 256 : buffer->capacity;
    while (capacity < buffer->len + len) {
      if (capacity > SIZE_MAX / 2) {
        capacity = buffer->len + len;
        break;
      }
      capacity *= 2;
    }
    new_data = realloc(buffer->data, capacity);
    if (new_data == NULL) {
      return FALSE;
    }
    buffer->data = new_data;
    buffer->capacity = capacity;
  }
  memcpy(buffer->data + buffer->len, data, len);
  buffer->len += len;
  return TRUE;
}

static int append_format(struct byte_buffer *buffer, const char *format, ...)
{
  char data[96];
  va_list args;
  int len;

  va_start(args, format);
  len = vsnprintf(data, sizeof(data), format, args);
  va_end(args);
  if (len < 0 || (size_t)len >= sizeof(data)) {
    return FALSE;
  }
  return append_data(buffer, data, (size_t)len);
}

static int append_codepoint(struct byte_buffer *buffer, uint32_t codepoint)
{
  char data[4];
  size_t len;

  if (codepoint > 0x10ffff ||
      (codepoint >= 0xd800 && codepoint <= 0xdfff)) {
    codepoint = 0xfffd;
  }

  if (codepoint <= 0x7f) {
    data[0] = (char)codepoint;
    len = 1;
  } else if (codepoint <= 0x7ff) {
    data[0] = (char)(0xc0 | (codepoint >> 6));
    data[1] = (char)(0x80 | (codepoint & 0x3f));
    len = 2;
  } else if (codepoint <= 0xffff) {
    data[0] = (char)(0xe0 | (codepoint >> 12));
    data[1] = (char)(0x80 | ((codepoint >> 6) & 0x3f));
    data[2] = (char)(0x80 | (codepoint & 0x3f));
    len = 3;
  } else {
    data[0] = (char)(0xf0 | (codepoint >> 18));
    data[1] = (char)(0x80 | ((codepoint >> 12) & 0x3f));
    data[2] = (char)(0x80 | ((codepoint >> 6) & 0x3f));
    data[3] = (char)(0x80 | (codepoint & 0x3f));
    len = 4;
  }
  return append_data(buffer, data, len);
}

static VTerm *s_vterm;
static VTermScreen *s_screen;
static uint16_t s_cols;
static uint16_t s_rows;

static void disable_terminal(const char *operation)
{
  if (s_vterm == NULL) {
    return;
  }
  fprintf(stderr,
          "uim-fep: libvterm %s failed; background restoration disabled\n",
          operation);
  vterm_free(s_vterm);
  s_vterm = NULL;
  s_screen = NULL;
}

static int append_color(struct byte_buffer *buffer,
                        const VTermColor *color,
                        int is_default,
                        int sgr_code,
                        int default_code)
{
  if (is_default) {
    return append_format(buffer, ";%d", default_code);
  }
  if (VTERM_COLOR_IS_INDEXED(color)) {
    return append_format(buffer, ";%d;5;%u", sgr_code,
                         (unsigned int)color->indexed.idx);
  }
  return append_format(buffer, ";%d;2;%u;%u;%u", sgr_code,
                       (unsigned int)color->rgb.red,
                       (unsigned int)color->rgb.green,
                       (unsigned int)color->rgb.blue);
}

static int append_cell_style(struct byte_buffer *buffer,
                             const VTermScreenCell *cell)
{
  const VTermScreenCellAttrs *attrs = &cell->attrs;

  if (!append_data(buffer, "\033[0", 3)) {
    return FALSE;
  }
  if ((attrs->bold && !append_data(buffer, ";1", 2)) ||
      (attrs->italic && !append_data(buffer, ";3", 2)) ||
      (attrs->blink && !append_data(buffer, ";5", 2)) ||
      (attrs->reverse && !append_data(buffer, ";7", 2)) ||
      (attrs->conceal && !append_data(buffer, ";8", 2)) ||
      (attrs->strike && !append_data(buffer, ";9", 2))) {
    return FALSE;
  }
  if (attrs->small && attrs->baseline == VTERM_BASELINE_RAISE) {
    if (!append_data(buffer, ";73", 3)) {
      return FALSE;
    }
  } else if (attrs->small && attrs->baseline == VTERM_BASELINE_LOWER) {
    if (!append_data(buffer, ";74", 3)) {
      return FALSE;
    }
  }
  if (attrs->underline == VTERM_UNDERLINE_SINGLE) {
    if (!append_data(buffer, ";4", 2)) {
      return FALSE;
    }
  } else if (attrs->underline != VTERM_UNDERLINE_OFF) {
    if (!append_format(buffer, ";4:%d", (int)attrs->underline)) {
      return FALSE;
    }
  }
  return append_color(buffer, &cell->fg, VTERM_COLOR_IS_DEFAULT_FG(&cell->fg),
                      38, 39) &&
         append_color(buffer, &cell->bg, VTERM_COLOR_IS_DEFAULT_BG(&cell->bg),
                      48, 49) &&
         append_data(buffer, "m", 1);
}

static int append_cell_text(struct byte_buffer *buffer, const VTermScreenCell *cell)
{
  int i;

  if (cell->chars[0] == 0) {
    return append_data(buffer, " ", 1);
  }
  for (i = 0; i < VTERM_MAX_CHARS_PER_CELL && cell->chars[i] != 0; i++) {
    if (!append_codepoint(buffer, cell->chars[i])) {
      return FALSE;
    }
  }
  return TRUE;
}

/* libvterm 0.3.x reports the right half of a wide character with width 1
 * and chars[0] == (uint32_t)-1, so width alone cannot identify it. */
static int is_wide_tail(const VTermScreenCell *cell)
{
  return cell->chars[0] == (uint32_t)-1;
}

static int get_cell(int row, int col, VTermScreenCell *cell)
{
  VTermPos pos;

  pos.row = row;
  pos.col = col;
  return vterm_screen_get_cell(s_screen, pos, cell);
}

int vt_init(uint16_t cols, uint16_t rows)
{
  const char *encoding = get_enc();
  struct point_tag initial_cursor;
  char cursor_sequence[32];
  int cursor_sequence_len;

  if (strcasecmp(encoding, "UTF-8") != 0 && strcasecmp(encoding, "UTF8") != 0) {
    fprintf(stderr,
            "uim-fep: libvterm background restoration requires a UTF-8 locale\n");
    return FALSE;
  }
  if (cols == 0 || rows == 0) {
    fprintf(stderr, "uim-fep: cannot initialize libvterm with a zero-sized terminal\n");
    return FALSE;
  }
  initial_cursor = get_cursor_position();
  if (initial_cursor.row == UNDEFINED || initial_cursor.col == UNDEFINED) {
    fprintf(stderr,
            "uim-fep: cannot determine initial cursor position; background restoration disabled\n");
    return FALSE;
  }
  s_vterm = vterm_new(rows, cols);
  if (s_vterm == NULL) {
    fprintf(stderr, "uim-fep: libvterm initialization failed\n");
    return FALSE;
  }
  vterm_set_utf8(s_vterm, 1);
  s_screen = vterm_obtain_screen(s_vterm);
  vterm_screen_reset(s_screen, 1);

  cursor_sequence_len = snprintf(cursor_sequence, sizeof(cursor_sequence),
                                 "\033[%d;%dH",
                                 initial_cursor.row + 1,
                                 initial_cursor.col + 1);
  if (cursor_sequence_len < 0 ||
      (size_t)cursor_sequence_len >= sizeof(cursor_sequence)) {
    fprintf(stderr,
            "uim-fep: cannot synchronize libvterm cursor; background restoration disabled\n");
    vterm_free(s_vterm);
    s_vterm = NULL;
    s_screen = NULL;
    return FALSE;
  }
  vterm_input_write(s_vterm, cursor_sequence, (size_t)cursor_sequence_len);
  s_cols = cols;
  s_rows = rows;
  return TRUE;
}

/*
 * Appends the cell's style and then one space, so the space is drawn with
 * the cell's background.
 */
static int append_cell_background_space(struct byte_buffer *buffer,
                                        const VTermScreenCell *cell)
{
  return append_cell_style(buffer, cell) &&
         append_data(buffer, " ", 1);
}

/* Writes a space in the style of the cell at (row, col) at the cursor, which
 * must be at (row, col). The cursor ends one cell to the right. The glyph
 * there is replaced; its background is kept. */
int vt_put_background_space(int row, int col)
{
  VTermScreenCell cell;
  struct byte_buffer buffer = {0};
  int result;

  if (!get_cell(row, col, &cell)) {
    disable_terminal("background preservation");
    return FALSE;
  }
  if (!append_cell_background_space(&buffer, &cell)) {
    free(buffer.data);
    disable_terminal("background preservation");
    return FALSE;
  }
  result = put_terminal_vt_bytes_at(buffer.data, buffer.len, row, col + 1);
  free(buffer.data);
  return result;
}

/* Sets *is_tail to TRUE if (row, col) is the right half of a wide character.
 * Cells outside the screen are never wide tails. Returns FALSE if the cell
 * cannot be read. */
int vt_is_wide_tail(int row, int col, int *is_tail)
{
  VTermScreenCell cell;

  *is_tail = FALSE;
  if (s_vterm == NULL) {
    return FALSE;
  }
  if (row < 0 || row >= s_rows || col <= 0 || col >= s_cols) {
    return TRUE;
  }
  if (!get_cell(row, col, &cell)) {
    disable_terminal("wide-tail check");
    return FALSE;
  }
  *is_tail = is_wide_tail(&cell);
  return TRUE;
}

static int is_blank_cell(const VTermScreenCell *cell)
{
  return cell->chars[0] == 0 || cell->chars[0] == ' ';
}

/* Returns the first column of the count characters before col, or -1 if a
 * cell cannot be read. Right halves of wide characters are not counted. */
static int former_start_col(int row, int col, int count)
{
  VTermScreenCell cell;
  int start = col;

  while (start > 0 && count > 0) {
    start--;
    if (!get_cell(row, start, &cell)) {
      return -1;
    }
    if (!is_wide_tail(&cell)) {
      count--;
    }
  }
  return start;
}

/* Returns the column just past the count characters from col, or -1 if a
 * cell cannot be read. Right halves of wide characters are not counted. */
static int latter_end_col(int row, int col, int count)
{
  VTermScreenCell cell;
  int end = col;

  while (end < s_cols && count > 0) {
    if (!get_cell(row, end, &cell)) {
      return -1;
    }
    end++;
    if (!is_wide_tail(&cell)) {
      count--;
    }
  }
  return end;
}

/* Returns the column just past the last non-blank cell at or after col, or
 * -1 if a cell cannot be read. */
static int trimmed_end_col(int row, int col)
{
  VTermScreenCell cell;
  int end = s_cols;

  while (end > col) {
    if (!get_cell(row, end - 1, &cell)) {
      return -1;
    }
    if (is_wide_tail(&cell) || !is_blank_cell(&cell)) {
      break;
    }
    end--;
  }
  return end;
}

/* Returns the column just past the latter text on row: count characters from
 * col, or the row's edge when count is negative, but never past the last
 * non-blank cell. Returns -1 if a cell cannot be read. */
static int latter_text_end_col(int row, int col, int count)
{
  int trimmed = trimmed_end_col(row, col);
  int end;

  if (trimmed < 0) {
    return -1;
  }
  if (count < 0) {
    return trimmed;
  }
  end = latter_end_col(row, col, count);
  if (end < 0) {
    return -1;
  }
  return min(end, trimmed);
}

/* Appends the text of the cells in [from, to) on row to buffer, then a NUL
 * terminator, so nothing may be appended to buffer afterwards. Right halves of
 * wide characters are skipped. Returns FALSE if a cell cannot be read or the
 * append fails. */
static int append_row_text(struct byte_buffer *buffer, int row, int from, int to)
{
  VTermScreenCell cell;
  int x;

  for (x = from; x < to; x++) {
    if (!get_cell(row, x, &cell)) {
      return FALSE;
    }
    if (!is_wide_tail(&cell) && !append_cell_text(buffer, &cell)) {
      return FALSE;
    }
  }
  return append_data(buffer, "", 1);
}

/* Sets *former to the text before (row, col) and *latter to the text from
 * skip_cols cells after (row, col) onward, both on row. The skipped cells are
 * not read. A negative count takes the row to its edge; otherwise it is the
 * number of characters. The caller frees both UTF-8 strings. Returns FALSE if
 * the model is unavailable or (row, col) is outside it. Trailing blank cells
 * are never included in *latter. */
int vt_get_surrounding_text(int row, int col, int former_count,
                            int latter_count, int skip_cols, char **former,
                            char **latter)
{
  struct byte_buffer former_buf = {0};
  struct byte_buffer latter_buf = {0};
  int latter_start;
  int start;
  int end;

  *former = NULL;
  *latter = NULL;
  if (s_vterm == NULL || row < 0 || row >= s_rows ||
      col < 0 || col >= s_cols) {
    return FALSE;
  }

  latter_start = col + skip_cols < s_cols ? col + skip_cols : s_cols;
  start = former_count < 0 ? 0 : former_start_col(row, col, former_count);
  end = latter_text_end_col(row, latter_start, latter_count);
  if (start < 0 || end < 0 ||
      !append_row_text(&former_buf, row, start, col) ||
      !append_row_text(&latter_buf, row, latter_start, end)) {
    free(former_buf.data);
    free(latter_buf.data);
    return FALSE;
  }
  *former = former_buf.data;
  *latter = latter_buf.data;
  return TRUE;
}

/*
 * Returns TRUE if the cell at (row, col) has a character whose last byte is
 * last_byte, and which ends at the last column.
 */
static int is_last_char_at_row_end(int row, int col, char last_byte)
{
  VTermScreenCell cell;
  struct byte_buffer text = {0};
  int result;

  if (!get_cell(row, col, &cell) || col + cell.width < s_cols) {
    return FALSE;
  }
  result = append_cell_text(&text, &cell) &&
           text.data[text.len - 1] == last_byte;
  free(text.data);
  return result;
}

/*
 * Writes the character before the cursor count times to the model. last_byte
 * is the last byte of the output before REP.
 */
static void repeat_char(int count, char last_byte)
{
  VTermScreenCell cell;
  struct byte_buffer text = {0};
  VTermPos cursor;
  int col;

  vterm_state_get_cursorpos(vterm_obtain_state(s_vterm), &cursor);
  col = cursor.col;
  /* The cursor stays on a character that filled the row. */
  if (!is_last_char_at_row_end(cursor.row, col, last_byte)) {
    col--;
  }
  if (col < 0 || !get_cell(cursor.row, col, &cell)) {
    return;
  }
  if (is_wide_tail(&cell) &&
      (col == 0 || !get_cell(cursor.row, col - 1, &cell))) {
    return;
  }
  if (append_cell_text(&text, &cell)) {
    /* More characters than the screen has would only scroll it. */
    for (count = min(count, s_rows * s_cols); count > 0; count--) {
      vterm_input_write(s_vterm, text.data, text.len);
    }
  }
  free(text.data);
}

/*
 * Feeds child output to the model. REP (CSI n b) is replaced with the repeated
 * characters, because libvterm 0.3.3 wraps the line one column too early after
 * REP, counts columns instead of characters, and loops forever if no character
 * precedes it.
 */
static void feed_output(const char *data, size_t len)
{
  /* These are kept between calls, because REP may be split. */
  static enum { REP_NONE, REP_ESC, REP_CSI } state = REP_NONE;
  static int count;
  static char last_byte = '\0';
  size_t start = 0;
  size_t i;

  for (i = 0; i < len; i++) {
    char c = data[i];

    if (c == '\033') {
      state = REP_ESC;
    } else if (state == REP_ESC && c == '[') {
      state = REP_CSI;
      count = 0;
    } else if (state == REP_CSI && c >= '0' && c <= '9') {
      count = min(count * 10 + (c - '0'), UINT16_MAX);
    } else if (state == REP_CSI && c == 'b') {
      vterm_input_write(s_vterm, data + start, i - start);
      /* libvterm has already received the start of REP if it was split, so
       * cancel it with CAN instead of holding the output back. */
      vterm_input_write(s_vterm, "\030", 1);
      repeat_char(max(count, 1), last_byte);
      start = i + 1;
      state = REP_NONE;
    } else {
      state = REP_NONE;
      last_byte = c;
    }
  }
  vterm_input_write(s_vterm, data + start, len - start);
}

void vt_feed(const char *data, size_t len)
{
  if (s_vterm != NULL && len > 0) {
    feed_output(data, len);
  }
}

void vt_resize(uint16_t cols, uint16_t rows)
{
  if (s_vterm == NULL) {
    return;
  }
  if (cols == 0 || rows == 0) {
    return;
  }
  vterm_set_size(s_vterm, rows, cols);
  s_cols = cols;
  s_rows = rows;
}

/*
 * Scrolls the model up by one line, as the terminal does when uim-fep emits
 * CRLF on the bottom row. The model cursor is then moved to (row, col), the
 * post-scroll position where uim-fep leaves the cursor, rather than restored
 * to the pre-scroll position.
 */
void vt_scroll_up(int row, int col)
{
  char seq[64];
  int len;

  if (s_vterm == NULL) {
    return;
  }
  len = snprintf(seq, sizeof(seq), "\033[%d;1H\n\033[%d;%dH",
                 (int)s_rows, row + 1, col + 1);
  if (len < 0 || (size_t)len >= sizeof(seq)) {
    return;
  }
  vterm_input_write(s_vterm, seq, (size_t)len);
}

/*
 * Applies ICH (op '@') or DCH (op 'P') of n cells at (row, col), which
 * uim-fep emits to shift the cells of an on-the-spot preedit. The model cursor
 * is restored with CUP afterwards, so the child's cursor position is unchanged.
 */
static void vt_edit_chars(int row, int col, int n, char op)
{
  char seq[64];
  VTermPos model_cursor;
  int len;

  if (s_vterm == NULL || n <= 0) {
    return;
  }
  vterm_state_get_cursorpos(vterm_obtain_state(s_vterm), &model_cursor);
  len = snprintf(seq, sizeof(seq), "\033[%d;%dH\033[%d%c\033[%d;%dH",
                 row + 1, col + 1, n, op,
                 model_cursor.row + 1, model_cursor.col + 1);
  if (len < 0 || (size_t)len >= sizeof(seq)) {
    return;
  }
  vterm_input_write(s_vterm, seq, (size_t)len);
}

void vt_insert_chars(int row, int col, int n)
{
  vt_edit_chars(row, col, n, '@');
}

void vt_delete_chars(int row, int col, int n)
{
  vt_edit_chars(row, col, n, 'P');
}

int vt_restore_region(int row, int col, int width, int guard_col)
{
  struct byte_buffer buffer = {0};
  struct byte_buffer style = {0};
  struct byte_buffer prev_style = {0};
  struct byte_buffer tmp_style;
  VTermScreenCell cell;
  int result = TRUE;
  int end_col;
  int out_col;
  int blank_tail = FALSE;
  int x;

  if (s_vterm == NULL) {
    return FALSE;
  }
  if (row < 0 || row >= s_rows || width <= 0) {
    return TRUE;
  }
  if (col < 0) {
    width += col;
    col = 0;
  }
  if (col >= s_cols || width <= 0) {
    return TRUE;
  }
  if (col > 0) {
    /* If the range starts at the right half of a wide character,
     * restore from the left half too; otherwise half of the character remains. */
    if (!get_cell(row, col, &cell)) {
      disable_terminal("restore");
      return FALSE;
    }
    if (is_wide_tail(&cell)) {
      /* The left half is under the preedit (at or after guard_col), so it
       * must not be restored. Only the right half is blanked, keeping its
       * background style. */
      if (col - 1 >= guard_col) {
        blank_tail = TRUE;
      } else {
        col--;
        width++;
      }
    }
  }
  end_col = width > s_cols - col ? s_cols : col + width;
  out_col = col;

  for (x = col; x < end_col; x++) {
    if (!get_cell(row, x, &cell)) {
      disable_terminal("restore");
      result = FALSE;
      goto cleanup;
    }
    /* Skip the right half of a wide character: outputting the left half
     * already advances the terminal cursor by two columns. A blanked right
     * half is written as a space instead. */
    if (is_wide_tail(&cell) && !(blank_tail && x == col)) {
      continue;
    }
    /* Each output cell advances the cursor by its width. A blanked wide tail
     * has width 1, matching the single space written for it. */
    out_col += cell.width;
    style.len = 0;
    if (!append_cell_style(&style, &cell)) {
      goto memory_error;
    }
    /* The terminal keeps the last SGR state, so emit the style only when it
     * differs from the previous cell's style. */
    if (style.len != prev_style.len ||
        memcmp(style.data, prev_style.data, style.len) != 0) {
      if (!append_data(&buffer, style.data, style.len)) {
        goto memory_error;
      }
      tmp_style = prev_style;
      prev_style = style;
      style = tmp_style;
    }
    if (is_wide_tail(&cell)) {
      if (!append_data(&buffer, " ", 1)) {
        goto memory_error;
      }
    } else if (!append_cell_text(&buffer, &cell)) {
      goto memory_error;
    }
  }

  put_cursor_address(row, col);
  /* After writing the last column the cursor stays there (pending wrap). */
  if (out_col >= s_cols) {
    out_col = s_cols - 1;
  }
  if (!put_terminal_vt_bytes_at(buffer.data, buffer.len, row, out_col)) {
    result = FALSE;
  }
  goto cleanup;

memory_error:
  disable_terminal("restore");
  result = FALSE;

cleanup:
  free(buffer.data);
  free(style.data);
  free(prev_style.data);
  return result;
}

void vt_quit(void)
{
  if (s_vterm != NULL) {
    vterm_free(s_vterm);
    s_vterm = NULL;
    s_screen = NULL;
  }
}

