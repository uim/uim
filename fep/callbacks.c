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

/*
 * uimのコールバック関数
 */
#ifdef HAVE_CONFIG_H
#include <config.h>
#endif
#if (!defined(DEBUG) && !defined(NDEBUG))
#define NDEBUG
#endif
#ifdef HAVE_STDLIB_H
#include <stdlib.h>
#endif
#ifdef HAVE_STRING_H
#include <string.h>
#endif
#ifdef HAVE_ASSERT_H
#include <assert.h>
#endif
#include "uim-fep.h"
#include "str.h"
#include "callbacks.h"
#include "draw.h"
#include "helper.h"
#include "vt.h"
#include <uim/uim-im-switcher.h>
#include <uim/uim-helper.h>
#include <uim/uim-util.h>

/* ステータスラインの最大幅 */
static int s_max_width;
static char *s_commit_str;
static char *s_statusline_str;
static char *s_candidate_str;
static int s_candidate_col;
static char *s_index_str;
static struct preedit_tag *s_preedit;
static int s_mode;
static char *s_label_str;
static char *s_im_str;
static char *s_nokori_str;
static int s_start_callbacks = FALSE;
/* Incremented each time a candidate list is activated */
static int s_candidate_list_id = 0;
static int s_candidate_window_footer = TRUE;
/* The delay deadline is kept in CLOCK_MONOTONIC. */
static int s_delay_activating_pending = FALSE;
static struct timespec s_delay_activating_deadline;

#define NSEC_PER_SEC (1000L * 1000L * 1000L)

static void update_current_im_name(void);
static void configuration_changed_cb(void *ptr);
static void switch_app_global_im_cb(void *ptr, const char *name);
static void switch_system_global_im_cb(void *ptr, const char *name);
static void activate_cb(void *ptr, int nr, int display_limit);
static void select_cb(void *ptr, int index);
static void delay_activate_cb(void *ptr, int delay);
static void shift_page_cb(void *ptr, int direction);
static void deactivate_cb(void *ptr);
static void clear_cb(void *ptr);
static void pushback_cb(void *ptr, int attr, const char *str);
static void update_cb(void *ptr);
static void mode_update_cb(void *ptr, int mode);
static void prop_list_update_cb(void *ptr, const char *str);
static struct preedit_tag *dup_preedit(struct preedit_tag *p);
static void init_candidate(int nr, int display_limit);
static void make_page_strs(void);
static void make_page_strs_until(int index);
static int numwidth(int n);
static int index2page(int index);
static void reset_candidate(void);
static void set_candidate(void);

struct candidate_tag {
  /* 候補の数 */
  int nr;
  /* 1度に表示する候補数 */
  int limit;
  /* 総page数 */
  int nr_pages;
  /* 現在の候補 0から始まる */
  int index;
  /* 現在のページ 0から始まる */
  int page;
  /* ページ文字列の配列 要素数nr_pages */
  char **page_strs;
  /* 候補の位置の配列 要素数nr */
  int *cand_col;
  /* ページの最初の候補のindexの配列 要素数nr_pages */
  int *page2index;
  /* 現在の候補のインデックスを描画するカラム */
  int *index_col;
  /* Candidate strings for the candidate window */
  char **window_items;
  /* Number of candidates per page in the candidate window */
  int window_page_size;
};

static struct candidate_tag s_candidate = {
  UNDEFINED, /* nr */
  UNDEFINED, /* limit */
  UNDEFINED, /* nr_pages */
  UNDEFINED, /* index */
  UNDEFINED, /* page */
  NULL,      /* page_strs */
  NULL,      /* cand_col */
  NULL,      /* page2index */
  NULL,      /* index_col */
  NULL,      /* window_items */
  UNDEFINED, /* window_page_size */
};

static int text_extent_count(int extent, int *count)
{
  if (extent == UTextExtent_Line) {
    *count = -1;
    return TRUE;
  }
  if (extent >= 0) {
    *count = extent;
    return TRUE;
  }
  return FALSE;
}

/* The terminal model covers only the cursor's row, so text is never taken
 * from other rows. Under an on-the-spot preedit, the blank cells that the
 * preedit occupies are skipped. */
static int acquire_text_cb(void *ptr, enum UTextArea text_id,
                           enum UTextOrigin origin, int former_len,
                           int latter_len, char **former, char **latter)
{
  int former_count;
  int latter_count;
  int row;
  int col;

  if (text_id != UTextArea_Primary || origin != UTextOrigin_Cursor ||
      !text_extent_count(former_len, &former_count) ||
      !text_extent_count(latter_len, &latter_count)) {
    return -1;
  }
  if (!get_insertion_point(&row, &col)) {
    return -1;
  }
  return vt_get_surrounding_text(row, col, former_count, latter_count,
                                 get_on_the_spot_blank_cells(row, col),
                                 former, latter) ? 0 : -1;
}

/*
 * 初期化
 */
void init_callbacks(void)
{
  s_max_width = g_win->ws_col;
  if (g_opt.statusline_width != UNDEFINED && g_opt.statusline_width <= s_max_width) {
    s_max_width = g_opt.statusline_width;
  }
  s_commit_str = uim_strdup("");
  s_candidate_str = uim_strdup("");
  s_statusline_str = uim_strdup("");
  s_candidate_col = UNDEFINED;
  s_index_str = uim_strdup("");
  s_mode = uim_get_current_mode(g_context);
  s_label_str = uim_strdup("");
  s_preedit = create_preedit();
  uim_set_preedit_cb(g_context, clear_cb, pushback_cb, update_cb);
  uim_set_mode_cb(g_context, mode_update_cb);
  uim_set_prop_list_update_cb(g_context, prop_list_update_cb);
  uim_set_configuration_changed_cb(g_context, configuration_changed_cb);
  uim_set_im_switch_request_cb(g_context, switch_app_global_im_cb, switch_system_global_im_cb);
  configuration_changed_cb(NULL);
  if (g_opt.status_type != NONE || g_opt.candidate_window) {
    uim_set_candidate_selector_cb(g_context, activate_cb, select_cb, shift_page_cb, deactivate_cb);
    uim_set_delay_candidate_selector_cb(g_context, delay_activate_cb);
  }

  if (g_opt.ddskk) {
    const char *enc;

    if (uim_iconv->is_convertible(enc = get_enc(), "UTF-8")) {
      void *cd = uim_iconv->create(enc, "UTF-8");
      s_nokori_str = uim_iconv->convert(cd, "残り");
      if (cd) {
        uim_iconv->release(cd);
      }
    } else {
      perror("error in iconv_open");
      puts("-d option is not available");
      done(EXIT_FAILURE);
    }
  }
}

/*
 * acquire_text_cb reads the terminal model, which vt_init() creates after
 * init_callbacks(), so the callback is registered only when the model is ready.
 */
void init_text_acquisition(void)
{
  uim_set_text_acquisition_cb(g_context, acquire_text_cb, NULL);
}

int press_key(int key, int key_state)
{
  int raw;
#if defined DEBUG && DEBUG > 2
  if (32 <= key && key <= 127) {
    debug2(("press key = %c key_state = %d\n", key, key_state));
  } else {
    debug2(("press key = %d key_state = %d\n", key, key_state));
  }
#endif
  raw = uim_press_key(g_context, key, key_state);
  uim_release_key(g_context, key, key_state);
  return raw;
}


/*
 * 名前が紛らわしいが、uim側から描画を要求されたら呼ぶ。
 */
void start_callbacks(void)
{
  if (s_start_callbacks) {
    return;
  }
  s_start_callbacks = TRUE;

  debug2(("\n\nstart_callbacks()\n"));
}

/*
 * コールバック関数が呼ばれていなければ、FALSEを返す
 */
int end_callbacks(void)
{
  debug2(("end_callbacks()\n\n"));
  if (!s_start_callbacks) {
    return FALSE;
  }

  s_start_callbacks = FALSE;

  /* cursorが指定されていないときはプリエディットの末尾にする */
  if (s_preedit->cursor == UNDEFINED) {
    s_preedit->cursor = s_preedit->width;
  }

  free(s_statusline_str);
  free(s_candidate_str);
  free(s_index_str);

  if (s_candidate.nr != UNDEFINED) {
    if (s_candidate.page_strs[s_candidate.page])
      s_statusline_str = uim_strdup(s_candidate.page_strs[s_candidate.page]);
    else
      s_statusline_str = uim_strdup("");
    /* With --candidate-window the statusline never shows the selected candidate */
    if (s_candidate.index != UNDEFINED && !g_opt.candidate_window) {
      set_candidate();
    } else {
      s_candidate_str = uim_strdup("");
      s_candidate_col = UNDEFINED;
      s_index_str = uim_strdup("");
    }
  } else {
    s_statusline_str = uim_strdup("");
    s_candidate_str = uim_strdup("");
    s_candidate_col = UNDEFINED;
    s_index_str = uim_strdup("");
  }

  return TRUE;
}

/*
 * 確定文字列を返す
 * 返り値はfreeする
 */
char *get_commit_str(void)
{
  char *return_value = uim_strdup(s_commit_str);

  assert(!s_start_callbacks);

  free(s_commit_str);
  s_commit_str = uim_strdup("");
  return return_value;
}

/*
 * 候補一覧文字列を返す
 * 返り値はfreeする
 */
char *get_statusline_str(void)
{
  assert(!s_start_callbacks);
  return uim_strdup(s_statusline_str);
}

/*
 * 選択文字列を返す
 * 返り値はfreeする
 */
char *get_candidate_str(void)
{
  assert(!s_start_callbacks);
  return uim_strdup(s_candidate_str);
}

/*
 * 選択されている候補のcolumnを返す
 * 選択されていないときはUNDEFINEDを返す
 */
int get_candidate_col(void)
{
  assert(!s_start_callbacks);
  return s_candidate_col;
}

/*
 * Gets the page the candidate window shows: the index of its first candidate,
 * its candidate count, the selected candidate relative to the page (UNDEFINED
 * if none), and the total. Returns FALSE if there is no page to show.
 */
int get_candidate_window_page(int *first, int *count, int *selected, int *total)
{
  int end;

  if (s_candidate.nr == UNDEFINED ||
      s_candidate.page < 0 || s_candidate.page >= s_candidate.nr_pages) {
    return FALSE;
  }
  *first = s_candidate.page2index[s_candidate.page];
  end = s_candidate.page + 1 < s_candidate.nr_pages ?
    s_candidate.page2index[s_candidate.page + 1] : s_candidate.nr;
  *count = end - *first;
  *selected = s_candidate.index == UNDEFINED ?
    UNDEFINED : s_candidate.index - *first;
  *total = s_candidate.nr;
  return TRUE;
}

/*
 * Returns a newly allocated copy of the window item at index, or NULL if there
 * is none. The caller must free it.
 */
char *get_candidate_window_item(int index)
{
  if (s_candidate.nr == UNDEFINED ||
      index < 0 || index >= s_candidate.nr ||
      s_candidate.window_items[index] == NULL) {
    return NULL;
  }
  return uim_strdup(s_candidate.window_items[index]);
}

/*
 * Returns an id that changes whenever a candidate list starts, and the
 * number of candidates on a full page.
 */
void get_candidate_window_list_info(int *list_id, int *page_size)
{
  *list_id = s_candidate_list_id;
  *page_size = s_candidate.window_page_size;
}

/* Returns FALSE when the window footer is hidden (one candidate, no label). */
int get_candidate_window_has_footer(void)
{
  return s_candidate_window_footer;
}

/* Returns the label for the remaining candidate count in the window footer. */
const char *get_candidate_nokori_str(void)
{
  return s_nokori_str;
}

/*
 * 選択されている候補のインデックスの文字列を返す
 * 返り値はfreeする
 */
char *get_index_str(void)
{
  assert(!s_start_callbacks);
  return uim_strdup(s_index_str);
}

/*
 * s_index_strを描画するカラムを返す
 * 選択されていないときはUNDEFINEDを返す
 */
int get_index_col(void)
{
  assert(!s_start_callbacks);

  if (s_candidate.index != UNDEFINED) {
    return s_candidate.index_col[s_candidate.page];
  }
  return UNDEFINED;
}

/*
 * プリエディットを返す
 * 返り値はfreeする
 */
struct preedit_tag *get_preedit(void)
{
  assert(!s_start_callbacks);
  return dup_preedit(s_preedit);
}

/*
 * 現在のモードを返す
 */
int get_mode(void)
{
  assert(!s_start_callbacks);
  return s_mode;
}

/*
 * 現在のモード文字列を返す
 * 返り値はNULLになることはなく、freeする必要がある
 */
char *get_mode_str(void)
{
  char *str;

  assert(!s_start_callbacks);

  uim_asprintf(&str, "%s[%s]", s_im_str ? s_im_str : "", s_label_str);
  strhead(str, s_max_width);

  return str;
}

static void update_current_im_name(void)
{
  /* libuim's string is only valid until its next call, and this is
   * kept until the name changes. */
  const char *im_name = uim_get_current_im_name(g_context);
  char *new_im_name = uim_strdup(im_name ? im_name : "");

  if (s_im_str && strcmp(s_im_str, new_im_name) != 0) {
    start_callbacks();
  }
  free(s_im_str);
  s_im_str = new_im_name;
}

static void configuration_changed_cb(void *ptr)
{
  update_current_im_name();
}

static void switch_app_global_im_cb(void *ptr, const char *name)
{
}

static void switch_system_global_im_cb(void *ptr, const char *name)
{
  char *buf;

  uim_asprintf(&buf, "im_change_whole_desktop\n%s\n", name ? name : "");
  uim_helper_send_message(g_helper_fd, buf);
  free(buf);
}

/*
 * 候補一覧を表示するときに呼ばれる。
 * s_candidate.nr = nr(候補総数)
 * s_candidate.limit = display_limit(表示する候補数)
 * s_candidate.cand_colの領域を確保する。
 * s_candidate.page = 0 (initial page)
 */
static void activate_cb(void *ptr, int nr, int display_limit)
{
  debug2(("activate_cb(nr = %d display_limit = %d)\n", nr, display_limit));
  cancel_delay_activating();
  start_callbacks();
  s_candidate_list_id++;
  reset_candidate();
  init_candidate(nr, display_limit);
  make_page_strs(); /* setup first page */
}

/*
 * 候補が選択されたときに呼ばれる。
 * s_candidate.index = index
 */
static void select_cb(void *ptr, int index)
{
  int current_index;

  debug2(("select_cb(index = %d)\n", index));
  return_if_fail(s_candidate.nr != UNDEFINED);
  return_if_fail(0 <= index && index < s_candidate.nr);

  current_index = s_candidate.index;
  if (current_index == index) {
    return;
  }
  start_callbacks();
  s_candidate.index = index;
  s_candidate.page = index2page(index);
  make_page_strs_until(s_candidate.index);
}

/*
 * ページを変えたときに呼ばれる。
 * s_candidate.page = 1ページ前か後(directionによる)
 * s_candidate.index = pageの最初か最後(directionによる)
 */
static void shift_page_cb(void *ptr, int direction)
{
  int page;
  int index;
  debug2(("shift_page_cb(direction = %d)\n", direction));
  return_if_fail(s_candidate.nr != UNDEFINED);
  start_callbacks();
  if (direction == 0) {
    direction = -1;
  }
  page = (s_candidate.page + direction + s_candidate.nr_pages) % s_candidate.nr_pages;
  index = s_candidate.page2index[page];
  return_if_fail(0 <= index && index < s_candidate.nr);
  s_candidate.page = page;
  s_candidate.index = index;
  make_page_strs_until(s_candidate.index);
  uim_set_candidate_index(g_context, s_candidate.index);
}

/*
 * 候補一覧を消すときに呼ばれる。
 * reset_candidateを呼ぶ。
 */
static void deactivate_cb(void *ptr)
{
  debug2(("deactivate_cb()\n"));
  cancel_delay_activating();
  start_callbacks();
  reset_candidate();
}

/*
 * Called when the IM requests a delayed candidate window display.
 * It runs inside uim_press_key(), so it only records the deadline and does not call uim.
 */
static void delay_activate_cb(void *ptr, int delay)
{
  debug2(("delay_activate_cb(delay = %d)\n", delay));
  clock_gettime(CLOCK_MONOTONIC, &s_delay_activating_deadline);
  if (delay > 0) {
    s_delay_activating_deadline.tv_sec += delay;
  }
  s_delay_activating_pending = TRUE;
}

void cancel_delay_activating(void)
{
  s_delay_activating_pending = FALSE;
}

int delay_activating_pending(void)
{
  return s_delay_activating_pending;
}

/*
 * Return TRUE if the deadline has passed. Otherwise store the remaining time
 * in remaining and return FALSE.
 */
int delay_activating_timeout(struct timespec *remaining)
{
  struct timespec now;

  clock_gettime(CLOCK_MONOTONIC, &now);
  remaining->tv_sec = s_delay_activating_deadline.tv_sec - now.tv_sec;
  remaining->tv_nsec = s_delay_activating_deadline.tv_nsec - now.tv_nsec;
  if (remaining->tv_nsec < 0) {
    remaining->tv_sec--;
    remaining->tv_nsec += NSEC_PER_SEC;
  }
  if (remaining->tv_sec < 0 ||
      (remaining->tv_sec == 0 && remaining->tv_nsec == 0)) {
    remaining->tv_sec = 0;
    remaining->tv_nsec = 0;
    return TRUE;
  }
  return FALSE;
}

/*
 * Show the delayed candidate list after its deadline has passed.
 * The caller redraws with draw().
 */
void run_delay_activating(void)
{
  int nr = 0;
  int display_limit = 0;
  int selected_index = -1;

  cancel_delay_activating();
  uim_delay_activating(g_context, &nr, &display_limit, &selected_index);
  if (nr > 0) {
    activate_cb(NULL, nr, display_limit);
    if (0 <= selected_index && selected_index < nr) {
      select_cb(NULL, selected_index);
    }
  }
}


void commit_cb(void *ptr, const char *commit_str)
{
  char *oldstr;

  debug2(("commit_cb(commit_str = \"%s\")\n", commit_str));
  return_if_fail(commit_str != NULL);
  if (strlen(commit_str) == 0) {
    return;
  }
  start_callbacks();

  oldstr = s_commit_str;
  uim_asprintf(&s_commit_str, "%s%s", oldstr, commit_str);
  free(oldstr);
}

static void clear_cb(void *ptr)
{
  start_callbacks();
  free_preedit(s_preedit);
  s_preedit = create_preedit();
  s_preedit->cursor = UNDEFINED;
  debug2(("clear_cb()\n"));
}

/*
 * clear_cbの後に0回以上呼ばれる
 * s_preeditを構成する
 */
static void pushback_cb(void *ptr, int attr, const char *str)
{
  int width;
  static int cursor = FALSE;

  debug2(("pushback_cb(attr = %d str = \"%s\")\n", attr, str));

  return_if_fail(str && s_preedit != NULL);

  width = strwidth(str);

  if (width == 0 && (attr & UPreeditAttr_Cursor) == 0) {
    return;
  }

  start_callbacks();
  /* UPreeditAttr_Cursorのときに空文字列とは限らない */
  if (attr & UPreeditAttr_Cursor) {
    /* skkの辞書登録はカーソルが2箇所ある */
    /* assert(s_preedit->cursor == UNDEFINED); */
    s_preedit->cursor = s_preedit->width;
    attr -= UPreeditAttr_Cursor;
    cursor = TRUE;
  }
  /* 空文字列は無視 */
  if (width > 0) {
    /* カーソル位置の文字を反転させない */
    if (g_opt.cursor_no_reverse && cursor && attr & UPreeditAttr_Reverse && s_preedit->cursor != UNDEFINED) {
      int *rval = width2byte2(str, 1);
      int first_char_byte = rval[0];
      int first_char_width = rval[1];
      char *first_char = uim_malloc(first_char_byte + 1);
      strlcpy(first_char, str, first_char_byte + 1);
      cursor = FALSE;
      pushback_cb(NULL, attr - UPreeditAttr_Reverse, first_char);
      free(first_char);
      str += first_char_byte;
      width -= first_char_width;
      if (width <= 0) {
        return;
      }
    }
    /* attrが前と同じ場合は前の文字列に付け足す */
    if (s_preedit->nr_psegs > 0 && s_preedit->pseg[s_preedit->nr_psegs - 1].attr == attr) {
      char *tmp_str = s_preedit->pseg[s_preedit->nr_psegs - 1].str;

      uim_asprintf(&s_preedit->pseg[s_preedit->nr_psegs - 1].str, "%s%s", tmp_str, str);
      free(tmp_str);
    } else {
      s_preedit->pseg = uim_realloc(s_preedit->pseg,
          sizeof(struct preedit_segment_tag) * (s_preedit->nr_psegs + 1));
      s_preedit->pseg[s_preedit->nr_psegs].str = uim_strdup(str);
      s_preedit->pseg[s_preedit->nr_psegs].attr = attr;
      s_preedit->nr_psegs++;
    }
    s_preedit->width += width;
  }
}

static void update_cb(void *ptr)
{
  debug2(("update_cb()\n"));
}

/*
 * モードが変わったときに呼ばれる。
 * 実際は変わっていないこともある。
 */
static void mode_update_cb(void *ptr, int mode)
{
  debug2(("mode_update_cb(mode = %d)\n", mode));

  if (s_mode == mode) {
    return;
  }

  start_callbacks();
  s_mode = mode;
}

static void prop_list_update_cb(void *ptr, const char *str)
{
  char *line;
  int error = TRUE; /* str が "" のときはerrorにする*/
  char *labels = uim_strdup("");
  char *dup_str;

  const char *enc;
  char *message_buf;

  debug(("prop_list_update_cb\n"));
  debug2(("str = %s", str));

  dup_str = line = uim_strdup(str);

  while (line[0] != '\0') {
    int i;
    char *tab;
    char *eol;
    char *label;
    int label_width;
    int max_label_width = 0;
    char *pad;
    int padlen;
    char *oldlabels;

    error = TRUE;

    /* branch = "branch\t" indication_id "\t" iconic_label "\t" label_string "\n" */
    if (!str_has_prefix(line, "branch\t")) {
      break;
    }
    label = line + strlen("branch\t");
    if ((label = strchr(label, '\t')) == NULL) {
      break;
    }
    label++;

    if ((tab = strchr(label, '\t')) == NULL) {
      break;
    }
    *tab = '\0';

    if ((eol = strchr(tab + 1, '\n')) == NULL) {
      break;
    }
    line = eol + 1;

    while (str_has_prefix(line, "leaf\t")) {
      char *leaf_label = line + strlen("leaf\t");

      error = TRUE;

      if ((leaf_label = strchr(leaf_label, '\t')) == NULL) {
	goto loop_end;
      }
      leaf_label++;

      tab = leaf_label - 1;

      /* leaf = "leaf\t" indication_id "\t" iconic_label "\t" label_string "\t" short_desc "\t" action_id "\t" activity "\n" */
      for (i = 0; i < 4; i++) {
        if ((tab = strchr(tab + 1, '\t')) == NULL) {
          goto loop_end;
        }
        *tab = '\0';
      }
      if ((eol = strchr(tab + 1, '\n')) == NULL) {
        goto loop_end;
      }
      line = eol + 1;

      error = FALSE;

      label_width = strwidth(leaf_label);
      if (label_width > max_label_width) {
        max_label_width = label_width;
      }
    }

    if (error) {
      break;
    }

    label_width = strwidth(label);

    oldlabels = labels;
    padlen = max_label_width - label_width;
    pad = uim_malloc(padlen + 1);
    memset(pad, ' ', padlen);
    pad[padlen] = '\0';
    uim_asprintf(&labels, "%s%s%s", oldlabels, label, pad);
    free(oldlabels);
    free(pad);
  }

loop_end:

  free(dup_str);

  if (error) {
    free(labels);
  } else {
    if (strcmp(s_label_str, labels) != 0) {
      start_callbacks();
      free(s_label_str);
      s_label_str = labels;
    } else {
      free(labels);
    }
    /* To make IM-name part of the status line updated. */
    update_current_im_name();
  }

  if (!g_focus_in) {
    return;
  }

  enc = get_enc();
  uim_asprintf(&message_buf, "prop_list_update\ncharset=%s\n%s", enc, str);
  uim_helper_send_message(g_helper_fd, message_buf);
  free(message_buf);
  debug(("prop_list_update_cb send message\n"));
}

/*
 * 新しいプリエディットを作り，ポインタを返す
 */
struct preedit_tag *create_preedit(void)
{
  struct preedit_tag *p = uim_malloc(sizeof(struct preedit_tag));
  p->nr_psegs = 0;
  p->width = 0;
  p->cursor = 0;
  p->pseg = NULL;
  return p;
}

/*
 * pの領域を開放する
 */
void free_preedit(struct preedit_tag *p)
{
  int i;
  if (p == NULL) {
    return;
  }
  for (i = 0; i < p->nr_psegs; i++) {
    free(p->pseg[i].str);
  }
  free(p->pseg);
  free(p);
}

/*
 * pの複製を作り，ポインタを返す
 */
static struct preedit_tag *dup_preedit(struct preedit_tag *p)
{
  int i;
  struct preedit_tag *dup_p = create_preedit();
  *dup_p = *p;
  dup_p->pseg = uim_malloc(sizeof(struct preedit_segment_tag) * (p->nr_psegs));
  for (i = 0; i < p->nr_psegs; i++) {
    dup_p->pseg[i].attr = p->pseg[i].attr;
    dup_p->pseg[i].str = uim_strdup(p->pseg[i].str);
  }
  return dup_p;
}

/*
 * Returns the number of candidates per page in the candidate window.
 * Candidates that do not fit the screen height go to the next page.
 */
static int candidate_window_page_size(int nr, int display_limit)
{
  int size = display_limit > 0 ? display_limit : nr;
  int avail;

  avail = g_win->ws_row - WINDOW_BORDER_ROWS - WINDOW_FOOTER_ROWS;
  size = min(size, avail);
  return max(size, 1);
}

/*
 * Returns the head index of the page that follows the page starting at
 * start, in the candidate window.
 * It never crosses a virtual page boundary of display_limit (the blocks
 * of 10 that number keys select from).
 */
static int window_page_end(int start)
{
  int end = start + s_candidate.window_page_size;

  if (s_candidate.limit > 0) {
    int virtual_end = (start / s_candidate.limit + 1) * s_candidate.limit;
    end = min(end, virtual_end);
  }
  end = min(end, s_candidate.nr);
  return end;
}

/*
 * initialize contents of s_candidate
 *
 * s_candidate.page_strs = array of page string
 * s_candidate.page2index = head index of candidates at the page
 * s_candidate.cand_col = place of a candidate
 * s_candidate.nr_pages = total page number
 * s_candidate.index_col = column of the currently selected candidate
 */
static void init_candidate(int nr, int display_limit)
{
  int nr_virtual_pages = 0;
  int start;
  int i;

  s_candidate.nr = nr;
  s_candidate.limit = display_limit;
  s_candidate.window_page_size = candidate_window_page_size(nr, display_limit);
  s_candidate.page = 0;
  s_candidate.cand_col = uim_malloc(nr * sizeof(int));
  s_candidate.window_items = uim_malloc(nr * sizeof(char *));
  memset(s_candidate.window_items, 0, nr * sizeof(char *));

  assert(s_candidate.nr != UNDEFINED);
  assert(s_candidate.limit != UNDEFINED);
  assert(s_candidate.cand_col != NULL);

  if (g_opt.candidate_window) {
    for (start = 0; start < nr; start = window_page_end(start)) {
      nr_virtual_pages++;
    }
  } else if (s_candidate.limit) {
    nr_virtual_pages = (s_candidate.nr - 1) / s_candidate.limit + 1;
  } else {
    nr_virtual_pages = 1;
  }

  s_candidate.nr_pages = nr_virtual_pages;
  s_candidate.page2index = uim_realloc(s_candidate.page2index, nr_virtual_pages * sizeof(int));
  s_candidate.index_col = uim_realloc(s_candidate.index_col, nr_virtual_pages * sizeof(int));
  s_candidate.page_strs = uim_realloc(s_candidate.page_strs, nr_virtual_pages * sizeof(char *));

  for (i = 0; i < nr_virtual_pages; i++) {
    s_candidate.page2index[i] = i * s_candidate.limit;
    s_candidate.index_col[i] = UNDEFINED;
    s_candidate.page_strs[i] = NULL;
  }

  if (g_opt.candidate_window) {
    for (i = 0, start = 0; i < nr_virtual_pages; i++, start = window_page_end(start)) {
      s_candidate.page2index[i] = start;
    }
  }
}

/*
 * Generate s_candidate.window_items of the current page.
 * With --candidate-window the statusline is not used, so only this is needed.
 */
static void make_window_items(void)
{
  int index;
  int start = s_candidate.page2index[s_candidate.page];
  int end = s_candidate.page + 1 < s_candidate.nr_pages ?
    s_candidate.page2index[s_candidate.page + 1] : s_candidate.nr;

  s_candidate_window_footer = TRUE;
  for (index = start; index < end; index++) {
    uim_candidate cand = uim_get_candidate(g_context, index, index - start);
    char *cand_str_cand = tab2space(uim_candidate_get_cand_str(cand));
    const char *label = uim_candidate_get_heading_label(cand);

    free(s_candidate.window_items[index]);
    if (*label == '\0' && s_candidate.nr == 1) {
      uim_asprintf(&s_candidate.window_items[index], "%s", cand_str_cand);
      s_candidate_window_footer = FALSE;
    } else {
      uim_asprintf(&s_candidate.window_items[index], "%s:%s", label, cand_str_cand);
    }
    uim_candidate_free(cand);
    free(cand_str_cand);
  }
}

/*
 * s_candidate.page_strs = ページ文字列の配列
 * 文字列の幅がs_max_widthを越えたときは、はみ出た候補を次のページに移す。
 * 1つしか候補がなくてはみ出たときは、移さない。
 * s_max_widthは端末の幅かオプションで指定された値
 * s_candidate.page2index = ページの最初の候補のindex
 * s_candidate.cand_col = 候補の位置
 * s_candidate.nr_pages = ページの総数
 * s_candidate.index_col = 候補のインデックスのカラム
 */
static void make_page_strs(void)
{
  char *page_str;
  int page_byte = 0;
  int page_width = 0;
  int index_in_page = 0;
  char *old_str;

  int index, page, start, nr_in_virtual_page;

  assert(s_candidate.nr != UNDEFINED);
  assert(s_candidate.limit != UNDEFINED);
  assert(s_candidate.cand_col != NULL);

  if (g_opt.candidate_window) {
    make_window_items();
    return;
  }

  /* NULLをreallocしてゴミにならないように */
  page_str = uim_strdup("");

  page = s_candidate.page;
  start = s_candidate.page2index[page];
  if (s_candidate.limit && (s_candidate.nr - start) > s_candidate.limit)
    nr_in_virtual_page = s_candidate.limit;
  else
    nr_in_virtual_page = s_candidate.nr - start;

  for (index = start; index < (start + nr_in_virtual_page); index++) {
    /* A:工  S:広  D:向  F:考  J:構  K:敲  L:後  [残り 227] */
    int next = FALSE; /* flag whether to finish page */
    int add_extra_page = FALSE;
    /* "[10/20]" の幅 */
    int index_width;
    uim_candidate cand = uim_get_candidate(g_context, index, index_in_page);
    const char *cand_str_label = uim_candidate_get_heading_label(cand);
    char *cand_str_cand = tab2space(uim_candidate_get_cand_str(cand));
    int cand_label_width = strwidth(cand_str_label);
    int cand_width = cand_label_width + strlen(":") + strwidth(cand_str_cand) + strlen(" ");
    int cand_byte = strlen(cand_str_label) + strlen(":") + strlen(cand_str_cand) + strlen(" ");
    char *cand_str;

    if (g_opt.ddskk) {
      index_width = strlen("[xxxx ]") + numwidth(s_candidate.nr - index - 1);
    } else {
      index_width = strlen("[/]") + numwidth(index + 1) + numwidth(s_candidate.nr);
    }

    uim_asprintf(&cand_str, "%s:%s ", cand_str_label, cand_str_cand);
    uim_candidate_free(cand);
    free(cand_str_cand);

    if (page_width + cand_width + index_width > s_max_width && index_in_page != 0) {
      /* はみ出たので次のページに移す */
      index--;
      if (g_opt.ddskk) {
        index_width = strlen("[xxxx ]") + numwidth(s_candidate.nr - index - 1);
      } else {
        index_width = strlen("[/]") + numwidth(index + 1) + numwidth(s_candidate.nr);
      }
      next = TRUE;
      add_extra_page = TRUE;
    } else {

      s_candidate.cand_col[index] = page_width + cand_label_width + strlen(":");

      if (cand_width + index_width > s_max_width && index_in_page == 0) {
        /* はみ出たが、次に移さない */
        assert(page_width == 0);
        next = TRUE;
        if (index + 1 - start < nr_in_virtual_page) {
          add_extra_page = TRUE; /* 後続候補を表示するため次ページを確保する */
        }
                                                  /* 全角1文字の幅 */
        if (s_max_width >= cand_label_width + (int)strlen(":") + 2 + (int)strlen(" ") + index_width) {
          /* 候補 + インデックス */

          cand_width = s_max_width - index_width - strlen(" ");
          cand_width = strhead(cand_str, cand_width);
          assert(cand_width > cand_label_width);
          cand_width += strwidth(" ");
          cand_byte = strlen(cand_str);
          cand_str[cand_byte++] = ' ';
          cand_str[cand_byte] = '\0';
        } else {
          /* インデックスはなし */

          index_width = UNDEFINED;
          if (cand_width > s_max_width) {
            cand_width = s_max_width;
          }
          cand_width -= strlen(" ");
          cand_width = strhead(cand_str, cand_width);
          if (cand_width <= cand_label_width + (int)strlen(":")) {
            cand_width = 1;
            strlcpy(cand_str, " ", cand_byte + 1);
            s_candidate.cand_col[index] = UNDEFINED;
          } else {
            cand_byte = strlen(cand_str);
            cand_str[cand_byte++] = ' ';
            cand_str[cand_byte] = '\0';
          }
        }
      }

      page_width += cand_width;
      page_byte += cand_byte;
      old_str = page_str;
      uim_asprintf(&page_str, "%s%s", old_str, cand_str);
      free(old_str);

      index_in_page++;
      if (index_in_page == s_candidate.limit || (index + 1 - start) == nr_in_virtual_page) {
        next = TRUE;
      }
    }

    if (next) { /* do fix the page */
      if (index_width == UNDEFINED) {
        s_candidate.index_col[page] = UNDEFINED;
      } else {
        int index_byte = index_width + 2/* utf-8 */;
        char *index_str;
        int i;
        if (g_opt.ddskk) {
          uim_asprintf(&index_str, "[%s %d]", s_nokori_str, s_candidate.nr - index - 1);
        } else {
          uim_asprintf(&index_str, "[%d/%d]", index + 1, s_candidate.nr);
          for (i = 0; i < numwidth(index + 1); i++) {
            index_str[1 + i] = ' ';
          }
          index_str[i] = '-';
        }
        assert(page_width + index_width <= s_max_width);
        s_candidate.index_col[page] = page_width + strlen("[");
        page_byte += index_byte;
        old_str = page_str;
        uim_asprintf(&page_str, "%s%s", old_str, index_str);
        free(old_str);
        free(index_str);
      }
      if (page < s_candidate.nr_pages) {
        free(s_candidate.page_strs[page]);
      }
      s_candidate.page_strs[page] = uim_strdup(page_str);
      page++; 

      page_byte = 0;
      page_width = 0;
      index_in_page = 0;
      free(page_str);
      page_str = uim_strdup("");
    }
    if (add_extra_page) {
      int i;

      s_candidate.nr_pages++;
      s_candidate.page2index = uim_realloc(s_candidate.page2index, s_candidate.nr_pages * sizeof(int));
      s_candidate.index_col = uim_realloc(s_candidate.index_col, s_candidate.nr_pages * sizeof(int));
      s_candidate.page_strs = uim_realloc(s_candidate.page_strs, s_candidate.nr_pages * sizeof(char *));

      for (i = s_candidate.nr_pages - 1; i >= page; i--) {
        s_candidate.page2index[i] = s_candidate.page2index[i - 1];
        s_candidate.index_col[i] = s_candidate.index_col[i - 1];
        s_candidate.page_strs[i] = s_candidate.page_strs[i - 1];
      }
      s_candidate.page2index[page] = index + 1;
      s_candidate.index_col[page] = UNDEFINED;
      s_candidate.page_strs[page] = NULL;
    }
    free(cand_str);
  }
  free(page_str);
}

/*
 * Whether the page has been generated by make_page_strs().
 * With --candidate-window only window_items are generated, so check them instead of page_strs.
 */
static int page_is_generated(int page)
{
  if (g_opt.candidate_window) {
    return s_candidate.window_items[s_candidate.page2index[page]] != NULL;
  }
  return s_candidate.page_strs[page] != NULL;
}

/*
 * Generate pages in order until the page containing index is available.
 */
static void make_page_strs_until(int index)
{
  int page;
  int page_to_generate;

  return_if_fail(0 <= index && index < s_candidate.nr);

  for (page_to_generate = 0; page_to_generate < s_candidate.nr_pages; page_to_generate++) {
    page = index2page(index);
    return_if_fail(page >= 0);
    if (page_to_generate > page) {
      break;
    }
    if (!page_is_generated(page_to_generate)) {
      s_candidate.page = page_to_generate;
      make_page_strs();
    }
  }
  s_candidate.page = index2page(index);
}

/*
 * nの文字列表現の幅を返す
 * nは0以上でなければならない。
 */
static int numwidth(int n)
{
  int i;
  assert(n >= 0);
  for (i = 1;(n /= 10) > 0; i++);
  return i;
}

/*
 * indexがあるページを返す。
 */
static int index2page(int index)
{
  int i;
  assert(s_candidate.nr_pages != UNDEFINED);
  for (i = 0; i < s_candidate.nr_pages; i++) {
    if (s_candidate.page2index[i] > index) {
      break;
    }
  }
  return i - 1;
}

/*
 * s_candidateを初期化する。
 */
static void reset_candidate(void)
{
  if (s_candidate.nr == UNDEFINED) {
    return;
  }

  if (s_candidate.page_strs != NULL) {
    int i;
    for (i = 0; i < s_candidate.nr_pages; i++) {
      free(s_candidate.page_strs[i]);
    }
    free(s_candidate.page_strs);
  }
  if (s_candidate.cand_col != NULL) {
    free(s_candidate.cand_col);
  }
  if (s_candidate.page2index != NULL) {
    free(s_candidate.page2index);
  }
  if (s_candidate.index_col != NULL) {
    free(s_candidate.index_col);
  }
  if (s_candidate.window_items != NULL) {
    int i;
    for (i = 0; i < s_candidate.nr; i++) {
      free(s_candidate.window_items[i]);
    }
    free(s_candidate.window_items);
  }

  s_candidate.nr = UNDEFINED;
  s_candidate.limit = UNDEFINED;
  s_candidate.window_page_size = UNDEFINED;
  s_candidate.nr_pages = UNDEFINED;
  s_candidate.index = UNDEFINED;
  s_candidate.page_strs = NULL;
  s_candidate.cand_col = NULL;
  s_candidate.page2index = NULL;
  s_candidate.index_col = NULL;
  s_candidate.window_items = NULL;
}

/*
 * s_candidate_colとs_candidate_strとs_index_strを設定する
 */
static void set_candidate(void)
{
  uim_candidate cand;
  int cand_width;
  /* "[10/20]"の幅 */
  int index_width;

  if (s_candidate.index_col[s_candidate.page] == UNDEFINED) {
    s_index_str = uim_strdup("");
    index_width = 0;
  } else {
    /* 右端の候補のインデックス */
    int right_edge_cand_index = s_candidate.page + 1 == s_candidate.nr_pages ? s_candidate.nr - 1 : s_candidate.page2index[s_candidate.page + 1] - 1;
    /* 右端の候補のインデックスの幅 */
    int right_edge_cand_index_width = numwidth(right_edge_cand_index + 1);
    /* 現在の候補のインデックスの幅 */
    int cand_index_width = numwidth(s_candidate.index + 1);
    int padlen = right_edge_cand_index_width - cand_index_width;
    char *pad;

    if (padlen < 0)
      padlen = 0;
    pad = uim_malloc(padlen + 1);
    memset(pad, ' ', padlen);
    pad[padlen] = '\0';
    uim_asprintf(&s_index_str, "%s%d", pad, s_candidate.index + 1);
    free(pad);

    if (g_opt.ddskk) {
      index_width = strlen("[xxxx ]") + numwidth(s_candidate.nr - s_candidate.index - 1);
    } else {
      index_width = strlen("[/]") + numwidth(s_candidate.index + 1) + numwidth(s_candidate.nr);
    }
  }


  s_candidate_col = s_candidate.cand_col[s_candidate.index];
  if (s_candidate_col == UNDEFINED) {
    s_candidate_str = uim_strdup("");
    return;
  }
  cand = uim_get_candidate(g_context, s_candidate.index, 0);
  if (uim_candidate_get_cand_str(cand) == NULL) {
    s_candidate_str = uim_strdup("");
    s_candidate_col = UNDEFINED;
    uim_candidate_free(cand);
    return;
  }
  s_candidate_str = tab2space(uim_candidate_get_cand_str(cand));
  cand_width = strwidth(s_candidate_str);
  if (s_candidate_col + cand_width + (int)strlen(" ") + index_width > s_max_width) {
    strhead(s_candidate_str, s_max_width - s_candidate_col - strlen(" ") - index_width);
  }
  uim_candidate_free(cand);
}

void callbacks_winch(void)
{
  int current_index;

  start_callbacks();

  s_max_width = g_win->ws_col;
  if (g_opt.statusline_width != UNDEFINED && g_opt.statusline_width <= s_max_width) {
    s_max_width = g_opt.statusline_width;
  }

  if (s_candidate.nr == UNDEFINED) {
    return;
  }

  /* 候補一覧を表示中 */
  if (s_candidate.page_strs != NULL) {
    int i;
    for (i = 0; i < s_candidate.nr_pages; i++) {
      free(s_candidate.page_strs[i]);
    }
    free(s_candidate.page_strs);
    s_candidate.page_strs = NULL;
  }
  if (s_candidate.page2index != NULL) {
    free(s_candidate.page2index);
    s_candidate.page2index = NULL;
  }
  if (s_candidate.index_col != NULL) {
    free(s_candidate.index_col);
    s_candidate.index_col = NULL;
  }
  if (s_candidate.cand_col != NULL) {
    free(s_candidate.cand_col);
    s_candidate.cand_col = NULL;
  }
  if (s_candidate.window_items != NULL) {
    int i;
    for (i = 0; i < s_candidate.nr; i++) {
      free(s_candidate.window_items[i]);
    }
    free(s_candidate.window_items);
    s_candidate.window_items = NULL;
  }

  current_index = s_candidate.index;
  init_candidate(s_candidate.nr, s_candidate.limit);
  s_candidate.index = current_index;
  if (s_candidate.index == UNDEFINED) {
    make_page_strs();
  } else {
    make_page_strs_until(s_candidate.index);
  }
}

void callbacks_set_mode(int mode)
{
  s_mode = mode;
}
