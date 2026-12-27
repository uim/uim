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


/*
 * Drives an input method through libuim for the tests: it reads
 * commands from the standard input and writes what the input method
 * does to the standard output, a line for each.
 *
 * Usage: im-driver IM-NAME SCHEME
 *        im-driver --fork
 *
 * SCHEME is evaluated before the input method starts, to configure it.
 *
 * With --fork, libuim is initialized only once, and the input method
 * runs in a child process forked for each of this command:
 *   start IM-NAME SIZE
 *                  SIZE bytes of SCHEME follow the line.
 * The child process takes the commands below until "quit". "exit" is
 * written when it has exited.
 *
 * Commands:
 *   key NAME       Press and release a key such as "a", "space",
 *                  "return" or "f7". "C-" and "S-" prefixes add Control
 *                  and Shift.
 *   action NAME    Activate an action such as
 *                  "action_google-cgiapi-jp_kana".
 *   focus in|out   Give or take the focus.
 *   index INDEX    Highlight the candidate at INDEX as a candidate
 *                  window does when it's clicked.
 *   text TEXT      Make TEXT the text before the cursor that the input
 *                  method acquires. It's empty at first.
 *   selection TEXT Make TEXT the selected text that the input method
 *                  acquires and deletes. Nothing is selected at first.
 *   custom NAME VALUE
 *                  Set the custom NAME to VALUE such as "\"luna_pinyin\""
 *                  as uim-custom-cli does.
 *   quit           Quit as at the end of the input.
 *
 * Output lines, separated by tabs:
 *   preedit[ ATTR TEXT]...
 *   commit TEXT
 *   candidates[ CANDIDATE]...
 *   select INDEX
 *   deactivate
 *   mode[ ID]...   The indication ID of each widget such as the
 *                  input mode: what a toolbar shows.
 *   delete AREA TEXT
 *                  The input method deleted TEXT of AREA: "selection".
 *   pass press|release
 *                  The input method didn't consume the key, so that
 *                  the application gets it.
 *   end            The command has been processed.
 *
 * "ready" is written when the input method can take commands.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#include <uim/uim.h>
#include <uim/uim-scm.h>
#include <uim/uim-util.h>

static uim_context uc;
/* The text before the cursor in the primary text area. */
static char text_before_cursor[256];
/* The selected text. Empty means nothing is selected. */
static char selection[256];

static void
commit_cb(void *ptr, const char *str)
{
  printf("commit\t%s\n", str);
}

static void
preedit_clear_cb(void *ptr)
{
  printf("preedit");
}

static void
preedit_pushback_cb(void *ptr, int attr, const char *str)
{
  printf("\t%d\t%s", attr, str);
}

static void
preedit_update_cb(void *ptr)
{
  printf("\n");
}

static void
candidate_activate_cb(void *ptr, int nr, int display_limit)
{
  uim_candidate *candidates;
  int i;

  /* Getting a candidate may call another callback that writes a
   * line. */
  candidates = malloc(sizeof(uim_candidate) * (nr > 0 ? nr : 1));
  for (i = 0; i < nr; i++)
    candidates[i] = uim_get_candidate(uc, i, i);
  printf("candidates");
  for (i = 0; i < nr; i++) {
    printf("\t%s", uim_candidate_get_cand_str(candidates[i]));
    uim_candidate_free(candidates[i]);
  }
  printf("\n");
  free(candidates);
}

static void
candidate_select_cb(void *ptr, int index)
{
  printf("select\t%d\n", index);
}

static void
candidate_shift_page_cb(void *ptr, int direction)
{
}

static void
candidate_deactivate_cb(void *ptr)
{
  printf("deactivate\n");
}

/* PROP_LIST is lines. A widget starts with a line of
 * "branch\tINDICATION-ID\tICONIC-LABEL\tLABEL". */
static void
prop_list_update_cb(void *ptr, const char *prop_list)
{
  const char *line;

  printf("mode");
  for (line = prop_list; line && *line; ) {
    const char *end = strchr(line, '\n');

    if (strncmp(line, "branch\t", strlen("branch\t")) == 0) {
      const char *id = line + strlen("branch\t");

      printf("\t%.*s", (int)strcspn(id, "\t\n"), id);
    }
    line = end ? end + 1 : NULL;
  }
  printf("\n");
}

static const struct {
  const char *name;
  int key;
} keys[] = {
  {"space", ' '},
  {"escape", UKey_Escape},
  {"backspace", UKey_Backspace},
  {"tab", UKey_Tab},
  {"home", UKey_Home},
  {"end", UKey_End},
  {"up", UKey_Up},
  {"left", UKey_Left},
  {"return", UKey_Return},
  {"right", UKey_Right},
  {"down", UKey_Down},
  {"pagedown", UKey_Next},
  {"shift", UKey_Shift},
  {"shift_l", UKey_Shift_L},
  {"shift_r", UKey_Shift_R},
  {"alt_r", UKey_Alt_R},
  {"zenkaku_hankaku", UKey_Zenkaku_Hankaku},
  {"f4", UKey_F4},
  {"f6", UKey_F6},
  {"f7", UKey_F7},
  {"f8", UKey_F8},
  {"f9", UKey_F9},
  {"f10", UKey_F10},
  {NULL, 0},
};

static int
parse_key(const char *name, int *key, int *state)
{
  int i;

  *state = 0;
  while (name[0] != '\0' && name[1] == '-') {
    switch (name[0]) {
    case 'C':
      *state |= UMod_Control;
      break;
    case 'S':
      *state |= UMod_Shift;
      break;
    case 'A':
      *state |= UMod_Alt;
      break;
    default:
      return 0;
    }
    name += 2;
  }
  for (i = 0; keys[i].name; i++) {
    if (strcmp(name, keys[i].name) == 0) {
      *key = keys[i].key;
      return 1;
    }
  }
  if (name[0] != '\0' && name[1] == '\0') {
    *key = (unsigned char)name[0];
    return 1;
  }
  return 0;
}

/* Only the text before the cursor in the primary text area and the
 * whole selection are available. */
static int
text_acquire_cb(void *ptr, enum UTextArea text_id, enum UTextOrigin origin,
                int former_len, int latter_len, char **former, char **latter)
{
  if (text_id == UTextArea_Selection && origin == UTextOrigin_Beginning) {
    if (selection[0] == '\0')
      return -1;
    *former = NULL;
    *latter = strdup(selection);
    return 0;
  }
  if (text_id != UTextArea_Primary || origin != UTextOrigin_Cursor)
    return -1;
  *former = strdup(text_before_cursor);
  *latter = NULL;
  return 0;
}

/* Only the selection can be deleted. */
static int
text_delete_cb(void *ptr, enum UTextArea text_id, enum UTextOrigin origin,
               int former_len, int latter_len)
{
  if (text_id != UTextArea_Selection || selection[0] == '\0')
    return -1;
  printf("delete\tselection\t%s\n", selection);
  selection[0] = '\0';
  return 0;
}

static int run(const char *im, const char *scheme);
static int run_in_children(void);

int
main(int argc, char **argv)
{
  int fork_mode = (argc == 2 && strcmp(argv[1], "--fork") == 0);

  if (argc != 3 && !fork_mode) {
    fprintf(stderr, "Usage: %s IM-NAME SCHEME\n       %s --fork\n",
            argv[0], argv[0]);
    return EXIT_FAILURE;
  }

  /* The test reads the output as soon as it's written. */
  setvbuf(stdout, NULL, _IOLBF, 0);

  if (uim_init() < 0) {
    fprintf(stderr, "uim_init() failed\n");
    return EXIT_FAILURE;
  }
  if (fork_mode)
    return run_in_children();
  return run(argv[1], argv[2]);
}

/* Runs the input method IM until "quit" or the end of the input. */
static int
run(const char *im, const char *scheme)
{
  char line[256];

  uim_scm_eval_c_string(scheme);
  uc = uim_create_context(NULL, "UTF-8", NULL, im, uim_iconv, commit_cb);
  if (!uc) {
    fprintf(stderr, "can't create a context of %s\n", im);
    uim_quit();
    return EXIT_FAILURE;
  }
  uim_set_preedit_cb(uc,
                     preedit_clear_cb,
                     preedit_pushback_cb,
                     preedit_update_cb);
  uim_set_candidate_selector_cb(uc,
                                candidate_activate_cb,
                                candidate_select_cb,
                                candidate_shift_page_cb,
                                candidate_deactivate_cb);
  uim_set_prop_list_update_cb(uc, prop_list_update_cb);
  uim_set_text_acquisition_cb(uc, text_acquire_cb, text_delete_cb);
  printf("ready\n");

  while (fgets(line, sizeof(line), stdin)) {
    char *argument;
    int key, state;

    line[strcspn(line, "\n")] = '\0';
    if (strcmp(line, "quit") == 0)
      break;
    argument = strchr(line, ' ');
    if (!argument) {
      fprintf(stderr, "invalid command: %s\n", line);
      break;
    }
    *argument++ = '\0';
    if (strcmp(line, "key") == 0 && parse_key(argument, &key, &state)) {
      if (uim_press_key(uc, key, state))
        printf("pass\tpress\n");
      if (uim_release_key(uc, key, state))
        printf("pass\trelease\n");
    } else if (strcmp(line, "action") == 0) {
      uim_prop_activate(uc, argument);
    } else if (strcmp(line, "focus") == 0 && strcmp(argument, "in") == 0) {
      uim_focus_in_context(uc);
    } else if (strcmp(line, "focus") == 0 && strcmp(argument, "out") == 0) {
      uim_focus_out_context(uc);
    } else if (strcmp(line, "index") == 0) {
      uim_set_candidate_index(uc, atoi(argument));
    } else if (strcmp(line, "custom") == 0 && strchr(argument, ' ')) {
      char *value = strchr(argument, ' ');
      *value++ = '\0';
      uim_prop_update_custom(uc, argument, value);
    } else if (strcmp(line, "text") == 0) {
      snprintf(text_before_cursor, sizeof(text_before_cursor), "%s", argument);
    } else if (strcmp(line, "selection") == 0) {
      snprintf(selection, sizeof(selection), "%s", argument);
    } else {
      fprintf(stderr, "invalid command: %s %s\n", line, argument);
      break;
    }
    printf("end\n");
  }

  uim_release_context(uc);
  uim_quit();
  return EXIT_SUCCESS;
}

/*
 * Runs an input method in a child process for each "start". The child
 * process shares the input and the output. The test waits for "ready"
 * and "exit", so that neither process reads the input of the other.
 */
static int
run_in_children(void)
{
  char line[256];

  while (fgets(line, sizeof(line), stdin)) {
    char im[64];
    char *scheme;
    size_t size;
    pid_t pid;

    if (sscanf(line, "start %63s %zu", im, &size) != 2) {
      fprintf(stderr, "invalid command: %s", line);
      return EXIT_FAILURE;
    }
    scheme = malloc(size + 1);
    if (!scheme || fread(scheme, 1, size, stdin) != size) {
      fprintf(stderr, "can't read the scheme\n");
      return EXIT_FAILURE;
    }
    scheme[size] = '\0';

    pid = fork();
    if (pid < 0) {
      perror("fork");
      return EXIT_FAILURE;
    }
    if (pid == 0)
      exit(run(im, scheme));
    free(scheme);
    waitpid(pid, NULL, 0);
    printf("exit\n");
  }

  uim_quit();
  return EXIT_SUCCESS;
}
