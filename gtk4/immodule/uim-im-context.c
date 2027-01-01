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

  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS
  IS'' AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
  THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
  PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR
  CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
  EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
  PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS;
  OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
  WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
  OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF
  ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

#include <config.h>

#include "uim-im-context.h"
#include "uim-candidates-view.h"

#include <gdk/gdkkeysyms.h>

#include <string.h>
#include <stdlib.h>
#include <stdint.h>
#include <unistd.h>
#include <locale.h>

#include <uim/uim.h>
#include <uim/uim-util.h>
#include <uim/uim-helper.h>
#include <uim/uim-im-switcher.h>
#include <uim/gettext.h>
#include <uim/uim-scm.h>

#define DEFAULT_SEPARATOR_STR "|"

static gboolean have_focus = FALSE;

/* The messages for the focused text area are handled by this context. */
static UIMIMContext *focused_context = NULL;
static gboolean disable_focused_context = TRUE;

/* All contexts of this process. */
static GList *contexts = NULL;

/* The connection to the helper server shared by all contexts. The
 * helper server doesn't send a message back to the connection that
 * sent it, so this process doesn't get its own messages. */
static int helper_fd = -1;
static GIOChannel *helper_channel = NULL;
static guint helper_watch_tag = 0;
static GString *helper_buffer = NULL;

typedef struct preedit_segment
{
  int attr;
  gchar *str;
} preedit_segment;

static void
preedit_segment_clear(void *data)
{
  preedit_segment *segment = data;
  g_free(segment->str);
}

struct _UIMIMContext
{
  GtkIMContext parent;

  uim_context uc;

  GtkIMContext *slave; /* GtkIMContextSimple for keys uim doesn't consume */

  GtkWidget *client_widget;
  GdkRectangle cursor_location;
  /* The cursor location while there is no preedit. The preedit starts
   * there. Clients don't report the location of the preedit. */
  GdkRectangle preedit_start_location;
  /* FALSE until the location is reported without preedit, and after
   * a commit because the next preedit starts after the committed text,
   * not there. */
  gboolean preedit_start_location_valid;
  gboolean use_preedit;

  UIMCandidatesView *candidates_view;
  gboolean candidates_active;

  GArray *preedit_segments;
  size_t prev_preedit_len;
};

struct _UIMIMContextClass
{
  GtkIMContextClass parent_class;
};

G_DEFINE_DYNAMIC_TYPE(UIMIMContext, uim_im_context, GTK_TYPE_IM_CONTEXT)

/* callback functions for libuim */
static void
commit_cb(void *ptr, const char *str)
{
  UIMIMContext *uic = ptr;
  g_return_if_fail(str);
  uic->preedit_start_location_valid = FALSE;
  g_signal_emit_by_name(uic, "commit", str);
}

/* callback functions for the slave GtkIMContextSimple */
static void
slave_commit_cb(GtkIMContext *slave, const gchar *str, gpointer data)
{
  UIMIMContext *uic = data;
  g_signal_emit_by_name(uic, "commit", str);
}

static void
slave_preedit_start_cb(GtkIMContext *slave, gpointer data)
{
  UIMIMContext *uic = data;
  g_signal_emit_by_name(uic, "preedit-start");
}

static void
slave_preedit_changed_cb(GtkIMContext *slave, gpointer data)
{
  UIMIMContext *uic = data;
  g_signal_emit_by_name(uic, "preedit-changed");
}

static void
slave_preedit_end_cb(GtkIMContext *slave, gpointer data)
{
  UIMIMContext *uic = data;
  g_signal_emit_by_name(uic, "preedit-end");
}

static void
preedit_clear_cb(void *ptr)
{
  UIMIMContext *uic = ptr;
  g_array_set_size(uic->preedit_segments, 0);
}

static void
preedit_pushback_cb(void *ptr, int attr, const char *str)
{
  UIMIMContext *uic = (UIMIMContext *)ptr;
  g_return_if_fail(str);

  if (g_str_equal(str, "") &&
      !(attr & (UPreeditAttr_Cursor | UPreeditAttr_Separator)))
    return;

  preedit_segment segment;
  segment.attr = attr;
  segment.str = g_strdup(str);
  g_array_append_val(uic->preedit_segments, segment);
}

static int
uim_im_context_get_preedit_length(UIMIMContext *uic)
{
  size_t length = 0;
  for (guint i = 0; i < uic->preedit_segments->len; i++) {
    preedit_segment *segment =
      &g_array_index(uic->preedit_segments, preedit_segment, i);
    length += strlen(segment->str);
  }
  return length;
}

static void
preedit_update_cb(void *ptr)
{
  UIMIMContext *uic = (UIMIMContext *)ptr;

  const size_t preedit_len = uim_im_context_get_preedit_length(uic);

  if (uic->prev_preedit_len == 0 && preedit_len > 0)
    g_signal_emit_by_name(uic, "preedit-start");

  if (uic->prev_preedit_len > 0 || preedit_len > 0)
    g_signal_emit_by_name(uic, "preedit-changed");

  if (uic->prev_preedit_len > 0 && preedit_len == 0)
    g_signal_emit_by_name(uic, "preedit-end");

  uic->prev_preedit_len = preedit_len;
}

static void
prop_list_update_cb(void *ptr, const char *str)
{
  UIMIMContext *uic = (UIMIMContext *)ptr;

  {
    GString *prop_list_update = g_string_new(NULL);
    g_string_printf(prop_list_update,
                    "prop_list_update\n"
                    "charset=UTF-8\n"
                    "%s",
                    str);
    uim_helper_send_message(uim_get_uim_fd(uic->uc), prop_list_update->str);
    g_string_free(prop_list_update, TRUE);
  }
}

static void
uim_im_context_send_im_list(UIMIMContext *uic)
{
  int n = uim_get_nr_im(uic->uc);
  /* libuim's strings are only valid until its next call. */
  gchar *current_im_name = g_strdup(uim_get_current_im_name(uic->uc));
  GString *message = g_string_new("im_list\n"
                                  "charset=UTF-8\n");
  for (int i = 0; i < n; i++) {
    gchar *name = g_strdup(uim_get_im_name(uic->uc, i));
    gchar *langcode = g_strdup(uim_get_im_language(uic->uc, i));
    /*
     * Return value of uim_get_im_language() is an ISO 639-1
     * compatible language code such as "ja". Since it is unfriendly
     * for human reading, we convert it into friendly one by
     * uim_get_language_name_from_locale() here.
     */
    gchar *lang =
      langcode ? g_strdup(uim_get_language_name_from_locale(langcode)) : NULL;
    gchar *short_desc = g_strdup(uim_get_im_short_desc(uic->uc, i));

    if (name)
      g_string_append(message, name);
    g_string_append(message, "\t");
    if (lang)
      g_string_append(message, lang);
    g_string_append(message, "\t");
    if (short_desc)
      g_string_append(message, short_desc);
    g_string_append(message, "\t");
    if (name && current_im_name && strcmp(name, current_im_name) == 0)
      g_string_append(message, "selected");
    g_string_append(message, "\n");

    g_free(name);
    g_free(langcode);
    g_free(lang);
    g_free(short_desc);
  }
  uim_helper_send_message(uim_get_uim_fd(uic->uc), message->str);
  g_string_free(message, TRUE);
  g_free(current_im_name);
}

static void
configuration_changed_cb(void *ptr)
{
  UIMIMContext *uic = (UIMIMContext *)ptr;
  uim_im_context_send_im_list(uic);
}

static void
uim_im_context_switch_im(UIMIMContext *uic, const char *name)
{
  GString *im_name_sym = g_string_new("'");
  g_string_append(im_name_sym, name);
  uim_prop_update_custom(uic->uc,
                         "custom-preserved-default-im-name",
                         im_name_sym->str);
  g_string_free(im_name_sym, TRUE);
}

/* The helper server doesn't send our messages back to us, so the other
 * contexts of this process are switched here. */
static void
uim_im_context_switch_other_contexts(UIMIMContext *uic, const char *name)
{
  for (GList *node = contexts; node; node = node->next) {
    UIMIMContext *context = node->data;
    if (context != uic)
      uim_switch_im(context->uc, name);
  }
}

static void
switch_app_global_im_cb(void *ptr, const char *name)
{
  UIMIMContext *uic = ptr;

  /* TODO: Ensure getting focus? */
  if (!have_focus) {
    return;
  }

  uim_im_context_switch_other_contexts(uic, name);
  uim_im_context_switch_im(uic, name);
}

static void
switch_system_global_im_cb(void *ptr, const char *name)
{
  UIMIMContext *uic = ptr;

  uim_im_context_switch_other_contexts(uic, name);
  uim_im_context_switch_im(uic, name);

  /* Switch contexts of other processes. Bridges should not expect
   * that the helper-server reflect back the messaage to the
   * originating process.  -- YamaKen 2006-03-01 */
  GString *message = g_string_new("");
  g_string_printf(message, "im_change_whole_desktop\n%s\n", name);
  uim_helper_send_message(uim_get_uim_fd(uic->uc), message->str);
  g_string_free(message, TRUE);
}

/* uim helper related */

static gboolean
uim_im_context_has_focused_context(void)
{
  return focused_context && !disable_focused_context;
}

static void
uim_im_context_switch_all_contexts(const char *im_name, const char *im_name_sym)
{
  for (GList *node = contexts; node; node = node->next) {
    UIMIMContext *context = node->data;
    uim_switch_im(context->uc, im_name);
    uim_prop_update_custom(context->uc,
                           "custom-preserved-default-im-name",
                           im_name_sym);
    if (context == focused_context)
      uim_prop_list_update(context->uc);
  }
}

static void
uim_im_context_parse_helper_message_im_change(const char *str)
{
  gchar **lines = g_strsplit(str, "\n", -1);
  gchar *im_name = lines[1];
  GString *im_name_sym = g_string_new(im_name);

  g_string_prepend_c(im_name_sym, '\'');

  if (g_str_has_prefix(str, "im_change_this_text_area_only")) {
    if (uim_im_context_has_focused_context()) {
      uim_switch_im(focused_context->uc, im_name);
      uim_prop_list_update(focused_context->uc);
    }
  } else if (g_str_has_prefix(str, "im_change_whole_desktop")) {
    uim_im_context_switch_all_contexts(im_name, im_name_sym->str);
  } else if (g_str_has_prefix(str, "im_change_this_application_only")) {
    if (uim_im_context_has_focused_context())
      uim_im_context_switch_all_contexts(im_name, im_name_sym->str);
  }
  g_strfreev(lines);
  g_string_free(im_name_sym, TRUE);
}

/* Copied from helper-common-gtk.c. Maybe we need common GTK+ utility file. */
static gchar *
get_charset(gchar *line)
{
  gchar **splitted = NULL;

  splitted = g_strsplit(line, "=", 0);

  if (splitted && splitted[0] && splitted[1] &&
      g_str_equal("charset", splitted[0])) {
    gchar *charset = g_strdup(splitted[1]);
    g_strfreev(splitted);
    return charset;
  } else {
    g_strfreev(splitted);
    return NULL;
  }
}

static void
uim_im_context_commit_string_from_other_process(UIMIMContext *uic,
                                                const gchar *str)
{
  gchar **lines = g_strsplit(str, "\n", 0);
  gchar *commit_string;

  if (!lines || !lines[0] || !lines[1] || !lines[2]) {
    g_strfreev(lines);
    return; /* Message is broken, do nothing. */
  }

  if (g_str_equal(lines[2], "")) {
    /* Assuming character encoding as UTF-8. */
    commit_string = lines[1];
    g_signal_emit_by_name(uic, "commit", commit_string);
  } else {
    /*
     * If second line exists, we assume the first line as a charset
     * specifier.  This (rotten) convention is influenced by old design
     * mistake (character encoding was forgotten!).
     */

    gchar *encoding, *commit_string_utf8;

    encoding = get_charset(lines[1]);
    commit_string = lines[2];
    commit_string_utf8 = g_convert(commit_string,
                                   strlen(commit_string),
                                   "UTF-8",
                                   encoding,
                                   NULL,  /* gsize *bytes_read */
                                   NULL,  /* size *bytes_written */
                                   NULL); /* GError **error */
    g_signal_emit_by_name(uic, "commit", commit_string_utf8);
    g_free(encoding);
    g_free(commit_string_utf8);
  }

  g_strfreev(lines);
}

/* candidate window */

static void
uim_im_context_update_candwin_pos_type(UIMIMContext *uic)
{
  UIMCandidatesViewPosition position = UIM_CANDIDATES_VIEW_POSITION_CARET;
  char *value = uim_scm_symbol_value_str("candidate-window-position");
  if (value && g_str_equal(value, "left"))
    position = UIM_CANDIDATES_VIEW_POSITION_LEFT;
  free(value);
  uim_candidates_view_set_position(uic->candidates_view, position);
}

static void
uim_im_context_update_candwin_style(UIMIMContext *uic)
{
  /* TODO: Only the vertical style is implemented. */
}

static void
uim_im_context_update_candidates_location(UIMIMContext *uic)
{
  /* The cursor is the best guess when the preedit start is unknown. */
  uim_candidates_view_set_location(uic->candidates_view,
                                   &uic->cursor_location,
                                   uic->preedit_start_location_valid
                                     ? &uic->preedit_start_location
                                     : &uic->cursor_location);
}

static gboolean
uim_im_context_can_show_candidates(UIMIMContext *uic)
{
  if (!uic->candidates_active)
    return FALSE;
  if (!uic->client_widget)
    return FALSE;
  if (!gtk_widget_get_mapped(uic->client_widget))
    return FALSE;

  GtkNative *native = gtk_widget_get_native(uic->client_widget);
  if (!native)
    return FALSE;
  GdkSurface *surface = gtk_native_get_surface(native);
  if (!surface || !gdk_surface_get_mapped(surface))
    return FALSE;

  return TRUE;
}

static void
uim_im_context_show_candidates(UIMIMContext *uic)
{
  GtkWidget *view = GTK_WIDGET(uic->candidates_view);

  if (!uim_im_context_can_show_candidates(uic))
    return;

  /* GtkPopover needs a parent widget. The client widget is the best
   * one because gtk_im_context_set_cursor_location() reports the
   * cursor location in the client widget's coordinates. */
  GtkWidget *parent = gtk_widget_get_parent(view);
  if (parent != uic->client_widget) {
    if (parent)
      gtk_widget_unparent(view);
    gtk_widget_set_parent(view, uic->client_widget);
  }

  uim_im_context_update_candidates_location(uic);
  gtk_popover_popup(GTK_POPOVER(view));
}

static void
uim_im_context_hide_candidates(UIMIMContext *uic)
{
  GtkWidget *view = GTK_WIDGET(uic->candidates_view);
  if (gtk_widget_get_visible(view))
    gtk_popover_popdown(GTK_POPOVER(view));
}

static void
uim_im_context_detach_candidates_view(UIMIMContext *uic)
{
  GtkWidget *view = GTK_WIDGET(uic->candidates_view);
  uim_im_context_hide_candidates(uic);
  if (gtk_widget_get_parent(view))
    gtk_widget_unparent(view);
}

static GSList *
uim_im_context_get_page_candidates(UIMIMContext *uic,
                                   guint page,
                                   guint n_candidates,
                                   guint display_limit)
{
  guint start = page * display_limit;
  guint n_page_candidates;
  if (start >= n_candidates)
    return NULL;
  if (display_limit > 0 && (n_candidates - start) > display_limit)
    n_page_candidates = display_limit;
  else
    n_page_candidates = n_candidates - start;

  GSList *list = NULL;
  for (guint i = start; i < start + n_page_candidates; i++) {
    int accel_enumeration_hint = display_limit > 0 ? (i % display_limit) : i;
    uim_candidate candidate =
      uim_get_candidate(uic->uc, i, accel_enumeration_hint);
    list = g_slist_prepend(list, candidate);
  }
  return g_slist_reverse(list);
}

static void
uim_im_context_free_candidates(GSList *candidates)
{
  g_slist_free_full(candidates, (GDestroyNotify)uim_candidate_free);
}

static void
uim_im_context_ensure_page_candidates(UIMIMContext *uic, guint page)
{
  UIMCandidatesView *view = uic->candidates_view;

  if (uim_candidates_view_has_page_candidates(view, page))
    return;

  guint n_candidates = uim_candidates_view_get_n_candidates(view);
  guint display_limit = uim_candidates_view_get_display_limit(view);
  GSList *candidates =
    uim_im_context_get_page_candidates(uic, page, n_candidates, display_limit);
  uim_candidates_view_set_page_candidates(view, page, candidates);
  uim_im_context_free_candidates(candidates);
}

/* A user selected a candidate or a page on the candidates view. */
static void
candidates_view_index_changed_cb(UIMCandidatesView *view, gpointer data)
{
  UIMIMContext *uic = data;

  gint index = uim_candidates_view_get_index(view);
  uim_set_candidate_index(uic->uc, index);

  guint new_page =
    uim_candidates_view_query_new_page_by_cand_select(view, index);
  uim_im_context_ensure_page_candidates(uic, new_page);
}

/* Fetch the target page before shifting, so that the popover never
 * shows an empty page while waiting for the uim backend. */
static void
uim_im_context_shift_page(UIMIMContext *uic, gboolean forward)
{
  UIMCandidatesView *view = uic->candidates_view;

  guint new_page =
    uim_candidates_view_query_new_page_by_shift_page(view, forward);
  uim_im_context_ensure_page_candidates(uic, new_page);

  g_signal_handlers_block_by_func(
    view,
    (gpointer)(uintptr_t)candidates_view_index_changed_cb,
    uic);
  uim_candidates_view_shift_page(view, forward);
  gint index = uim_candidates_view_get_index(view);
  if (index != -1)
    uim_set_candidate_index(uic->uc, index);
  g_signal_handlers_unblock_by_func(
    view,
    (gpointer)(uintptr_t)candidates_view_index_changed_cb,
    uic);

  uim_im_context_show_candidates(uic);
}

static void
candidates_view_shift_page_requested_cb(UIMCandidatesView *view,
                                        gboolean forward,
                                        gpointer data)
{
  uim_im_context_shift_page(data, forward);
}

static void
cand_activate_cb(void *ptr, int n_candidates, int display_limit)
{
  UIMIMContext *uic = ptr;
  UIMCandidatesView *view = uic->candidates_view;

  uic->candidates_active = TRUE;

  uim_candidates_view_set_n_candidates(view, n_candidates, display_limit);
  uim_im_context_ensure_page_candidates(uic, 0);

  uim_im_context_show_candidates(uic);
}

static void
cand_select_cb(void *ptr, int index)
{
  UIMIMContext *uic = ptr;
  UIMCandidatesView *view = uic->candidates_view;

  guint new_page =
    uim_candidates_view_query_new_page_by_cand_select(view, index);
  uim_im_context_ensure_page_candidates(uic, new_page);

  g_signal_handlers_block_by_func(
    view,
    (gpointer)(uintptr_t)candidates_view_index_changed_cb,
    uic);
  uim_candidates_view_set_index(view, index);
  g_signal_handlers_unblock_by_func(
    view,
    (gpointer)(uintptr_t)candidates_view_index_changed_cb,
    uic);

  uim_im_context_show_candidates(uic);
}

static void
cand_shift_page_cb(void *ptr, int direction)
{
  uim_im_context_shift_page(ptr, direction != 0);
}

static void
cand_deactivate_cb(void *ptr)
{
  UIMIMContext *uic = ptr;

  uic->candidates_active = FALSE;
  uim_im_context_hide_candidates(uic);
  uim_candidates_view_clear_candidates(uic->candidates_view);
}

static void
uim_im_context_parse_helper_message(const char *message)
{
  if (g_str_has_prefix(message, "im_change")) {
    uim_im_context_parse_helper_message_im_change(message);
  } else if (g_str_has_prefix(message, "prop_update_custom")) {
    gchar **lines = g_strsplit(message, "\n", 0);
    if (contexts && lines && lines[0] && lines[1] && lines[2]) {
      UIMIMContext *uic = contexts->data;
      /* All custom variables are global. */
      uim_prop_update_custom(uic->uc, lines[1], lines[2]);
      for (GList *node = contexts; node; node = node->next) {
        UIMIMContext *context = node->data;
        if (g_str_equal(lines[1], "candidate-window-position"))
          uim_im_context_update_candwin_pos_type(context);
        if (g_str_equal(lines[1], "candidate-window-style"))
          uim_im_context_update_candwin_style(context);
      }
    }
    g_strfreev(lines);
  } else if (g_str_has_prefix(message, "custom_reload_notify")) {
    uim_prop_reload_configs();
    for (GList *node = contexts; node; node = node->next) {
      UIMIMContext *context = node->data;
      uim_im_context_update_candwin_pos_type(context);
      uim_im_context_update_candwin_style(context);
    }
  } else if (!uim_im_context_has_focused_context()) {
    /* The rest is for the focused text area only. */
  } else if (g_str_has_prefix(message, "prop_list_get")) {
    uim_prop_list_update(focused_context->uc);
  } else if (g_str_has_prefix(message, "prop_activate")) {
    gchar **lines = g_strsplit(message, "\n", 0);
    if (lines && lines[0]) {
      uim_prop_activate(focused_context->uc, lines[1]);
    }
    g_strfreev(lines);
  } else if (g_str_has_prefix(message, "im_list_get")) {
    uim_im_context_send_im_list(focused_context);
  } else if (g_str_has_prefix(message, "commit_string")) {
    uim_im_context_commit_string_from_other_process(focused_context, message);
  } else if (g_str_has_prefix(message, "focus_in")) {
    /* Another process got the focus. Our own "focus_in" doesn't come
     * back. We don't clear focused_context because some messages such
     * as "prop_activate" from the toolbar come while nobody has the
     * focus. */
    disable_focused_context = TRUE;
  }
}

static void
uim_im_context_close_helper_connection(void)
{
  for (GList *node = contexts; node; node = node->next) {
    UIMIMContext *context = node->data;
    uim_unset_uim_fd(context->uc);
  }
  if (helper_watch_tag != 0) {
    g_source_remove(helper_watch_tag);
    helper_watch_tag = 0;
  }
  if (helper_channel) {
    /* This closes helper_fd. */
    g_io_channel_unref(helper_channel);
    helper_channel = NULL;
  }
  helper_fd = -1;
  if (helper_buffer)
    g_string_truncate(helper_buffer, 0);
}

static gboolean
helper_read_cb(GIOChannel *channel, GIOCondition c, gpointer data)
{
#define BUFFER_SIZE 1024
  char buffer[BUFFER_SIZE];
  gsize bytes_read;
  GError *error = NULL;
  GIOStatus status =
    g_io_channel_read_chars(channel, buffer, BUFFER_SIZE, &bytes_read, &error);
  if (error) {
    g_warning("uim: failed to read from helper: %s: %d: %s",
              g_quark_to_string(error->domain),
              error->code,
              error->message);
    g_error_free(error);
  }

  if (bytes_read > 0) {
    g_string_append_len(helper_buffer, buffer, bytes_read);
    char *message;
    while ((message = uim_helper_buffer_get_message(helper_buffer->str))) {
      uim_im_context_parse_helper_message(message);
      free(message);
    }
    g_string_truncate(helper_buffer, strlen(helper_buffer->str));
  }
#undef BUFFER_SIZE

  if (status == G_IO_STATUS_NORMAL) {
    return TRUE;
  } else {
    helper_watch_tag = 0; /* "return FALSE" removes this callback. */
    uim_im_context_close_helper_connection();
    return FALSE;
  }
}

/* Connects to the helper server if this process isn't connected yet. */
static void
uim_im_context_check_helper_connection(void)
{
  if (helper_fd >= 0) {
    return;
  }

  helper_fd = uim_helper_init_client_fd(NULL);
  if (helper_fd < 0) {
    return;
  }

  if (!helper_buffer)
    helper_buffer = g_string_new(NULL);
  helper_channel = g_io_channel_unix_new(helper_fd);
  GError *error = NULL;
  GIOStatus status = g_io_channel_set_encoding(helper_channel, NULL, &error);
  if (status != G_IO_STATUS_NORMAL) {
    if (error) {
      g_warning("uim: failed to set encoding for helper channel: %s: %d: %s",
                g_quark_to_string(error->domain),
                error->code,
                error->message);
    } else {
      g_warning("uim: failed to set encoding for helper channel.");
    }
  }
  g_clear_error(&error);
  g_io_channel_set_buffered(helper_channel, FALSE);
  g_io_channel_set_close_on_unref(helper_channel, TRUE);
  helper_watch_tag = g_io_add_watch(helper_channel,
                                    G_IO_IN | G_IO_HUP | G_IO_ERR,
                                    helper_read_cb,
                                    NULL);

  /* libuim sends the messages of a context such as "focus_in" with
   * this. */
  for (GList *node = contexts; node; node = node->next) {
    UIMIMContext *context = node->data;
    uim_set_uim_fd(context->uc, helper_fd);
  }
}

/* class functions */

static void
convert_key_event(guint keyval, GdkModifierType mod, int *ukey, int *umod)
{
  *umod = 0;

  /* 1. check key */
  if (keyval < 256)
    *ukey = keyval;
  else if (keyval >= GDK_KEY_F1 && keyval <= GDK_KEY_F35)
    *ukey = keyval - GDK_KEY_F1 + UKey_F1;
  else if (keyval >= GDK_KEY_KP_0 && keyval <= GDK_KEY_KP_9)
    *ukey = keyval - GDK_KEY_KP_0 + UKey_KP_0;
  else if (keyval >= GDK_KEY_dead_grave && keyval <= GDK_KEY_dead_horn)
    *ukey = keyval - GDK_KEY_dead_grave + UKey_Dead_Grave;
  else if (keyval >= GDK_KEY_Kanji && keyval <= GDK_KEY_Eisu_toggle)
    *ukey = keyval - GDK_KEY_Kanji + UKey_Kanji;
  else if (keyval >= GDK_KEY_Hangul && keyval <= GDK_KEY_Hangul_Special)
    *ukey = keyval - GDK_KEY_Hangul + UKey_Hangul;
  else if (keyval >= GDK_KEY_kana_fullstop && keyval <= GDK_KEY_semivoicedsound)
    *ukey = keyval - GDK_KEY_kana_fullstop + UKey_Kana_Fullstop;
  else {
    switch (keyval) {
    case GDK_KEY_BackSpace:
      *ukey = UKey_Backspace;
      break;
    case GDK_KEY_Delete:
      *ukey = UKey_Delete;
      break;
    case GDK_KEY_Insert:
      *ukey = UKey_Insert;
      break;
    case GDK_KEY_Escape:
      *ukey = UKey_Escape;
      break;
    case GDK_KEY_Tab:
    case GDK_KEY_ISO_Left_Tab:
      *ukey = UKey_Tab;
      break;
    case GDK_KEY_Return:
      *ukey = UKey_Return;
      break;
    case GDK_KEY_Left:
      *ukey = UKey_Left;
      break;
    case GDK_KEY_Up:
      *ukey = UKey_Up;
      break;
    case GDK_KEY_Right:
      *ukey = UKey_Right;
      break;
    case GDK_KEY_Down:
      *ukey = UKey_Down;
      break;
    case GDK_KEY_Prior:
      *ukey = UKey_Prior;
      break;
    case GDK_KEY_Next:
      *ukey = UKey_Next;
      break;
    case GDK_KEY_Home:
      *ukey = UKey_Home;
      break;
    case GDK_KEY_End:
      *ukey = UKey_End;
      break;
    case GDK_KEY_Multi_key:
      *ukey = UKey_Multi_key;
      break;
    case GDK_KEY_Codeinput:
      *ukey = UKey_Codeinput;
      break;
    case GDK_KEY_SingleCandidate:
      *ukey = UKey_SingleCandidate;
      break;
    case GDK_KEY_MultipleCandidate:
      *ukey = UKey_MultipleCandidate;
      break;
    case GDK_KEY_PreviousCandidate:
      *ukey = UKey_PreviousCandidate;
      break;
    case GDK_KEY_Mode_switch:
      *ukey = UKey_Mode_switch;
      break;
    case GDK_KEY_KP_Decimal:
      *ukey = UKey_KP_Decimal;
      break;
    case GDK_KEY_KP_Separator:
      *ukey = UKey_KP_Separator;
      break;
    case GDK_KEY_KP_Add:
      *ukey = UKey_KP_Add;
      break;
    case GDK_KEY_KP_Subtract:
      *ukey = UKey_KP_Subtract;
      break;
    case GDK_KEY_KP_Multiply:
      *ukey = UKey_KP_Multiply;
      break;
    case GDK_KEY_KP_Divide:
      *ukey = UKey_KP_Divide;
      break;
    case GDK_KEY_KP_Equal:
      *ukey = UKey_KP_Equal;
      break;
    case GDK_KEY_KP_Enter:
      *ukey = UKey_KP_Enter;
      break;
    case GDK_KEY_Shift_L:
      *ukey = UKey_Shift_L;
      break;
    case GDK_KEY_Shift_R:
      *ukey = UKey_Shift_R;
      break;
    case GDK_KEY_Control_L:
      *ukey = UKey_Control_L;
      break;
    case GDK_KEY_Control_R:
      *ukey = UKey_Control_R;
      break;
    case GDK_KEY_Alt_L:
      *ukey = UKey_Alt_L;
      break;
    case GDK_KEY_Alt_R:
      *ukey = UKey_Alt_R;
      break;
    case GDK_KEY_Meta_L:
      *ukey = UKey_Meta_L;
      break;
    case GDK_KEY_Meta_R:
      *ukey = UKey_Meta_R;
      break;
    case GDK_KEY_Super_L:
      *ukey = UKey_Super_L;
      break;
    case GDK_KEY_Super_R:
      *ukey = UKey_Super_R;
      break;
    case GDK_KEY_Hyper_L:
      *ukey = UKey_Hyper_L;
      break;
    case GDK_KEY_Hyper_R:
      *ukey = UKey_Hyper_R;
      break;
    case GDK_KEY_Caps_Lock:
      *ukey = UKey_Caps_Lock;
      break;
    case GDK_KEY_Num_Lock:
      *ukey = UKey_Num_Lock;
      break;
    case GDK_KEY_Scroll_Lock:
      *ukey = UKey_Scroll_Lock;
      break;
    default:
      *ukey = UKey_Other;
      break;
    }
  }

  /* check modifier */
  if (mod & GDK_SHIFT_MASK)
    *umod |= UMod_Shift;
  if (mod & GDK_CONTROL_MASK)
    *umod |= UMod_Control;
  if (mod & GDK_ALT_MASK)
    *umod |= UMod_Alt;
  if (mod & GDK_SUPER_MASK)
    *umod |= UMod_Super;
  if (mod & GDK_HYPER_MASK)
    *umod |= UMod_Hyper;
}

static gboolean
uim_im_context_filter_keypress(GtkIMContext *context, GdkEvent *event)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(context);

  const gboolean is_release =
    gdk_event_get_event_type(event) == GDK_KEY_RELEASE;
  guint keyval = gdk_key_event_get_keyval(event);
  GdkModifierType modifier_type = gdk_event_get_modifier_state(event);

  int ukey, umod;
  uim_key_event key_event;
  gboolean filtered = FALSE;
  convert_key_event(keyval, modifier_type, &ukey, &umod);
  key_event = uim_key_event_new();
  if (key_event) {
    uim_key_event_set_press(key_event, !is_release);
    uim_key_event_set_key(key_event, ukey);
    uim_key_event_set_state(key_event, umod);
    /* The XKB keycode on X11 and Wayland. */
    uim_key_event_set_keycode(key_event, gdk_key_event_get_keycode(event));
    filtered = uim_filter_key_event(uic->uc, key_event);
    uim_key_event_free(key_event);
  }

  if (filtered)
    return TRUE;

  /* The slave commits plain characters and Compose/dead key results.
   * Don't commit here too: the client widget inserts the character
   * by itself when this returns FALSE. */
  return gtk_im_context_filter_keypress(uic->slave, event);
}

static gboolean
uim_im_context_get_user_defined_color(UIMIMContext *uic,
                                      PangoColor *color,
                                      const gchar *uim_symbol)
{
  gboolean parsed = FALSE;
  char *literal = uim_scm_symbol_value_str(uim_symbol);
  if (literal && literal[0] != '\0')
    parsed = pango_color_parse(color, literal);
  free(literal);
  return parsed;
}

static void
uim_im_context_convert_preedit_segment(UIMIMContext *uic,
                                       struct preedit_segment *ps,
                                       GString *buffer,
                                       PangoAttrList *attrs)
{
  const gchar *segment_str = ps->str;
  if ((ps->attr & UPreeditAttr_Separator) && g_str_equal(segment_str, ""))
    segment_str = DEFAULT_SEPARATOR_STR;

  gsize begin = buffer->len;
  g_string_append(buffer, segment_str);

  if (!attrs) {
    return;
  }

  gsize end = buffer->len;

  if (ps->attr & UPreeditAttr_UnderLine) {
    PangoAttribute *attr = pango_attr_underline_new(PANGO_UNDERLINE_SINGLE);
    attr->start_index = begin;
    attr->end_index = end;
    pango_attr_list_change(attrs, attr);
  }

  if (ps->attr & UPreeditAttr_Separator) {
    const gchar *separator_fg_symbol, *separator_bg_symbol;

    if (ps->attr & UPreeditAttr_Reverse) {
      separator_fg_symbol = "reversed-separator-foreground";
      separator_bg_symbol = "reversed-separator-background";
    } else {
      separator_fg_symbol = "separator-foreground";
      separator_bg_symbol = "separator-background";
    }

    PangoColor color;
    if (uim_im_context_get_user_defined_color(uic,
                                              &color,
                                              separator_fg_symbol)) {
      PangoAttribute *attr =
        pango_attr_foreground_new(color.red, color.green, color.blue);
      attr->start_index = begin;
      attr->end_index = end;
      pango_attr_list_change(attrs, attr);
    }
    if (uim_im_context_get_user_defined_color(uic,
                                              &color,
                                              separator_bg_symbol)) {
      PangoAttribute *attr =
        pango_attr_background_new(color.red, color.green, color.blue);
      attr->start_index = begin;
      attr->end_index = end;
      pango_attr_list_change(attrs, attr);
    }
  } else if (ps->attr & UPreeditAttr_Reverse) {
    PangoColor color;
    if (uim_im_context_get_user_defined_color(uic,
                                              &color,
                                              "reversed-preedit-foreground") ||
        pango_color_parse(&color, "#fff")) {
      PangoAttribute *attr =
        pango_attr_foreground_new(color.red, color.green, color.blue);
      attr->start_index = begin;
      attr->end_index = end;
      pango_attr_list_change(attrs, attr);
    }
    if (uim_im_context_get_user_defined_color(uic,
                                              &color,
                                              "reversed-preedit-background") ||
        pango_color_parse(&color, "#000")) {
      PangoAttribute *attr =
        pango_attr_background_new(color.red, color.green, color.blue);
      attr->start_index = begin;
      attr->end_index = end;
      pango_attr_list_change(attrs, attr);
    }
  }
}

static void
uim_im_context_get_preedit_string(GtkIMContext *ic,
                                  gchar **str,
                                  PangoAttrList **attrs,
                                  gint *cursor_pos)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);

  if (uic->preedit_segments->len == 0) {
    /* Ctrl+Shift+U Unicode input of the slave. */
    gtk_im_context_get_preedit_string(uic->slave, str, attrs, cursor_pos);
    return;
  }

  if (attrs)
    *attrs = pango_attr_list_new();
  /* The beginning of the preedit when there is no cursor segment as
   * the GTK 3 module does. */
  if (cursor_pos)
    *cursor_pos = 0;

  GString *buffer = g_string_new(NULL);
  for (guint i = 0; i < uic->preedit_segments->len; i++) {
    preedit_segment *segment =
      &g_array_index(uic->preedit_segments, preedit_segment, i);
    if ((segment->attr & UPreeditAttr_Cursor) && cursor_pos) {
      /* In characters, not bytes. */
      *cursor_pos = g_utf8_strlen(buffer->str, buffer->len);
    }
    uim_im_context_convert_preedit_segment(uic,
                                           segment,
                                           buffer,
                                           attrs ? *attrs : NULL);
  }

  if (str) {
    *str = g_string_free(buffer, FALSE);
  } else {
    g_string_free(buffer, TRUE);
  }
}

static void
uim_im_context_focus_in(GtkIMContext *ic)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);

  have_focus = TRUE;
  focused_context = uic;
  disable_focused_context = FALSE;

  uim_im_context_check_helper_connection();
  uim_helper_client_focus_in(uic->uc);
  uim_prop_list_update(uic->uc);

  uim_im_context_show_candidates(uic);

  uim_focus_in_context(uic->uc);
  gtk_im_context_focus_in(uic->slave);
}

static void
uim_im_context_focus_out(GtkIMContext *ic)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);

  gtk_im_context_focus_out(uic->slave);
  uim_focus_out_context(uic->uc);

  uim_im_context_check_helper_connection();
  uim_helper_client_focus_out(uic->uc);

  uim_im_context_hide_candidates(uic);

  have_focus = FALSE;
}

static void
uim_im_context_reset(GtkIMContext *ic)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);
  uim_reset_context(uic->uc);
  preedit_clear_cb(uic);
  preedit_update_cb(uic);
  gtk_im_context_reset(uic->slave);
}

static void
client_widget_destroy_cb(GtkWidget *widget, gpointer data)
{
  UIMIMContext *uic = data;
  gtk_im_context_set_client_widget(GTK_IM_CONTEXT(uic), NULL);
}

static void
uim_im_context_set_client_widget(GtkIMContext *ic, GtkWidget *widget)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);

  if (uic->client_widget == widget)
    return;

  if (uic->client_widget) {
    /* The candidates view must not be a child of the old client
     * widget. Otherwise, the old client widget complains about a
     * remaining child on finalize. */
    uim_im_context_detach_candidates_view(uic);
    g_signal_handlers_disconnect_by_func(
      uic->client_widget,
      (gpointer)(uintptr_t)client_widget_destroy_cb,
      uic);
    g_object_remove_weak_pointer(G_OBJECT(uic->client_widget),
                                 (gpointer *)&uic->client_widget);
  }

  uic->client_widget = widget;
  gtk_im_context_set_client_widget(uic->slave, widget);

  if (uic->client_widget) {
    g_object_add_weak_pointer(G_OBJECT(uic->client_widget),
                              (gpointer *)&uic->client_widget);
    g_signal_connect(uic->client_widget,
                     "destroy",
                     G_CALLBACK(client_widget_destroy_cb),
                     uic);
  }
}

static void
uim_im_context_set_cursor_location(GtkIMContext *ic, GdkRectangle *area)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);
  uic->cursor_location = *area;
  /* Clients may report the location while they handle
   * "preedit-changed". So this checks the current preedit, not the
   * one that the client knows. */
  if (uim_im_context_get_preedit_length(uic) == 0) {
    uic->preedit_start_location = *area;
    uic->preedit_start_location_valid = TRUE;
  }
  if (gtk_widget_get_visible(GTK_WIDGET(uic->candidates_view)))
    uim_im_context_update_candidates_location(uic);
}

static void
uim_im_context_set_use_preedit(GtkIMContext *ic, gboolean use_preedit)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(ic);
  uic->use_preedit = use_preedit;
  gtk_im_context_set_use_preedit(uic->slave, use_preedit);
}

static void
uim_im_context_init(UIMIMContext *uic)
{
  /* uim_create_context() calls libuim before it reads the name. */
  gchar *im_name = g_strdup(uim_get_default_im_name(setlocale(LC_CTYPE, NULL)));

  uic->uc =
    uim_create_context(uic, "UTF-8", NULL, im_name, uim_iconv, commit_cb);
  g_free(im_name);
  if (!uic->uc) {
    /* We can't notify any error information on initialization with
     * the current GtkIMContext API. So, we abort here. :< */
    g_error("uim: failed to create uim context.");
  }

  uic->slave = gtk_im_context_simple_new();
  g_signal_connect(uic->slave, "commit", G_CALLBACK(slave_commit_cb), uic);
  g_signal_connect(uic->slave,
                   "preedit-start",
                   G_CALLBACK(slave_preedit_start_cb),
                   uic);
  g_signal_connect(uic->slave,
                   "preedit-changed",
                   G_CALLBACK(slave_preedit_changed_cb),
                   uic);
  g_signal_connect(uic->slave,
                   "preedit-end",
                   G_CALLBACK(slave_preedit_end_cb),
                   uic);

  uic->client_widget = NULL;
  uic->use_preedit = TRUE;
  uic->candidates_view = g_object_ref_sink(uim_candidates_view_new());
  uic->candidates_active = FALSE;
  g_signal_connect(uic->candidates_view,
                   "index-changed",
                   G_CALLBACK(candidates_view_index_changed_cb),
                   uic);
  g_signal_connect(uic->candidates_view,
                   "shift-page-requested",
                   G_CALLBACK(candidates_view_shift_page_requested_cb),
                   uic);
  uim_im_context_update_candwin_pos_type(uic);
  uic->preedit_segments = g_array_new(FALSE, TRUE, sizeof(preedit_segment));
  g_array_set_clear_func(uic->preedit_segments, preedit_segment_clear);
  uic->prev_preedit_len = 0;
  uic->preedit_start_location_valid = FALSE;

  contexts = g_list_prepend(contexts, uic);
  if (helper_fd >= 0)
    uim_set_uim_fd(uic->uc, helper_fd);
  else
    uim_im_context_check_helper_connection();

  uim_set_preedit_cb(uic->uc,
                     preedit_clear_cb,
                     preedit_pushback_cb,
                     preedit_update_cb);
  uim_set_prop_list_update_cb(uic->uc, prop_list_update_cb);
  uim_set_candidate_selector_cb(uic->uc,
                                cand_activate_cb,
                                cand_select_cb,
                                cand_shift_page_cb,
                                cand_deactivate_cb);
  uim_set_configuration_changed_cb(uic->uc, configuration_changed_cb);
  uim_set_im_switch_request_cb(uic->uc,
                               switch_app_global_im_cb,
                               switch_system_global_im_cb);

  uim_prop_list_update(uic->uc);
}

static void
uim_im_context_dispose(GObject *obj)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(obj);

  if (uic->client_widget) {
    uim_im_context_set_client_widget(GTK_IM_CONTEXT(uic), NULL);
  }
  if (uic->candidates_view) {
    uim_im_context_detach_candidates_view(uic);
    g_clear_object(&uic->candidates_view);
  }

  if (g_list_find(contexts, uic)) {
    uim_unset_uim_fd(uic->uc);
    contexts = g_list_remove(contexts, uic);
    /* The last context closes the connection. */
    if (!contexts)
      uim_im_context_close_helper_connection();
  }

  if (uic == focused_context) {
    focused_context = NULL;
    disable_focused_context = TRUE;
  }

  if (uic->slave) {
    g_signal_handlers_disconnect_by_data(uic->slave, uic);
    g_clear_object(&uic->slave);
  }

  G_OBJECT_CLASS(uim_im_context_parent_class)->dispose(obj);
}

static void
uim_im_context_finalize(GObject *obj)
{
  UIMIMContext *uic = UIM_IM_CONTEXT(obj);

  uim_release_context(uic->uc);

  G_OBJECT_CLASS(uim_im_context_parent_class)->finalize(obj);
}

static void
uim_im_context_class_init(UIMIMContextClass *klass)
{
  GtkIMContextClass *gtk_im_context_class = GTK_IM_CONTEXT_CLASS(klass);
  GObjectClass *object_class = G_OBJECT_CLASS(klass);

  gtk_im_context_class->filter_keypress = uim_im_context_filter_keypress;
  gtk_im_context_class->focus_in = uim_im_context_focus_in;
  gtk_im_context_class->focus_out = uim_im_context_focus_out;
  gtk_im_context_class->get_preedit_string = uim_im_context_get_preedit_string;
  gtk_im_context_class->reset = uim_im_context_reset;
  gtk_im_context_class->set_client_widget = uim_im_context_set_client_widget;
  gtk_im_context_class->set_cursor_location =
    uim_im_context_set_cursor_location;
  gtk_im_context_class->set_use_preedit = uim_im_context_set_use_preedit;

  object_class->dispose = uim_im_context_dispose;
  object_class->finalize = uim_im_context_finalize;
}

static void
uim_im_context_class_finalize(UIMIMContextClass *klass)
{
}

void
uim_im_context_load(GTypeModule *module)
{
  uim_candidates_view_load(module);
  uim_im_context_register_type(module);
}
