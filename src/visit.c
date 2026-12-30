#include "visit.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "fileio.h"
#include "glemax.h"
#include "hooks.h"
#include "lisp.h"
#include "minibuf.h"
#include "vc.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

/// Files that change

void visit_note_file_time(Buffer *buffer) {
  struct stat info;
  bool exists = buffer->filename && stat(buffer->filename, &info) == 0;
  buffer->file_time = exists ? info.st_mtim : (struct timespec){0};
}

bool visit_file_changed(const Buffer *buffer) {
  struct stat info;
  return buffer->filename && buffer->file_time.tv_sec &&
         stat(buffer->filename, &info) == 0 &&
         (info.st_mtim.tv_sec != buffer->file_time.tv_sec ||
          info.st_mtim.tv_nsec != buffer->file_time.tv_nsec);
}

static bool confirmed(const char *question) {
  Lisp text = lisp_string(question);
  Lisp answer = lisp_call_named("yes-or-no-p", 1, &text);
  bool yes = lisp_is_true(answer);
  lisp_drop(&answer);
  lisp_drop(&text);
  return yes;
}

/// Saving

/* Is the option NAME, which may have a value for this buffer only, on? */
static bool option(const char *name) {
  Lisp symbol = lisp_symbol(name);
  Lisp value = buffer_local_value(symbol, current_buffer);
  /* `visit' means at another time. */
  bool on = lisp_is_true(value) &&
            !(lisp_is_symbol(value) &&
              strncmp(lisp_symbol_name(value), "visit", 5) == 0);
  lisp_drop(&value);
  lisp_drop(&symbol);
  return on;
}

static void end_with_newline(void) {
  size_t length = rope_char_length(current_buffer->rope);
  if (length && rope_char_at(current_buffer->rope, length - 1) != '\n' &&
      option("require-final-newline"))
    buffer_edit_insert(current_buffer, length, "\n", 1, BUFFER_EDIT_RECORD_UNDO,
                       NULL);
}

/* Copy the file to FILE~, once for each buffer. */
static void back_up(void) {
  struct stat info;
  const char *path = current_buffer->filename;
  if (current_buffer->backed_up || !option("make-backup-files") ||
      stat(path, &info) != 0 || !S_ISREG(info.st_mode))
    return;
  char *name;
  if (asprintf(&name, "%s~", path) < 0)
    return;
  FILE *from = fopen(path, "rb"), *to = fopen(name, "wb");
  char block[65536];
  size_t count;
  bool ok = from && to;
  while (ok && (count = fread(block, 1, sizeof(block), from)) > 0)
    ok = fwrite(block, 1, count, to) == count;
  if (from)
    fclose(from);
  if (to) {
    fchmod(fileno(to), info.st_mode & 07777);
    ok = fclose(to) == 0 && ok;
  }
  if (ok)
    current_buffer->backed_up = true;
  else
    message("Cannot write backup file %s", name);
  free(name);
}

bool visit_save(Buffer *buffer, char *error, size_t size) {
  Buffer *outer = current_buffer;
  set_buffer(buffer);
  bool ok = true;
  if (visit_file_changed(buffer)) {
    char question[1024];
    const char *base = strrchr(buffer->filename, '/');
    snprintf(question, sizeof(question),
             "%s has changed since visited or saved.  Save anyway? ",
             base ? base + 1 : buffer->filename);
    ok = confirmed(question);
    if (!ok)
      snprintf(error, size, "Save not confirmed");
  }
  if (ok) {
    run_hook("before-save-hook");
    end_with_newline();
    if (option("create-missing-directories"))
      fileio_make_parents(buffer->filename);
    back_up();
    ok = fileio_save_buffer(buffer, error, size);
  }
  if (ok) {
    buffer->modified = false;
    visit_note_file_time(buffer);
    update_vc_mode(buffer);
    run_hook("after-save-hook");
  }
  set_buffer(outer);
  return ok;
}

void save_buffer(void) {
  if (!current_buffer)
    return;
  struct stat info;
  if (!current_buffer->filename) {
    if (batch_mode) {
      message("Buffer is not visiting a file");
      return;
    }
    Lisp ignored = lisp_call_named("save-buffer--as", 0, NULL);
    lisp_drop(&ignored);
    return;
  }
  if (!current_buffer->modified &&
      stat(current_buffer->filename, &info) == 0) {
    message("(No changes need to be saved)");
    return;
  }
  char error[512] = "";
  if (!visit_save(current_buffer, error, sizeof(error))) {
    message("%s", error[0] ? error : "Unable to save buffer");
    return;
  }
  message("Wrote %s", current_buffer->filename);
}

/// Killing

bool visit_may_kill(Buffer *buffer) {
  Buffer *outer = current_buffer;
  set_buffer(buffer);
  bool may = true;
  if (!batch_mode && buffer->filename && buffer->modified) {
    char question[1024];
    snprintf(question, sizeof(question), "Buffer %s modified; kill anyway? ",
             buffer->name);
    may = confirmed(question);
  }
  if (may)
    may = run_hook_until_failure("kill-buffer-query-functions");
  if (may)
    run_hook("kill-buffer-hook");
  Lisp handle = get_or_make_buffer_object(buffer);
  lisp_call_if_defined("process--buffer-killed", 1, &handle);
  lisp_drop(&handle);
  set_buffer(outer);
  return may;
}
