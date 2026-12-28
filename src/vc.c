/* The version-control state of a file, read directly from Git's own files.
 *
 * Emacs runs `git' for this.  Visiting a file should not wait for a process,
 * and the index already says all that the mode line shows. */
#include "vc.h"
#include <fcntl.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

typedef enum FileState { FILE_UNTRACKED, FILE_CLEAN, FILE_EDITED } FileState;

static bool read_line(const char *path, char *line, size_t capacity) {
  FILE *file = fopen(path, "r");
  if (!file)
    return false;
  bool ok = fgets(line, (int)capacity, file) != NULL;
  fclose(file);
  if (ok)
    line[strcspn(line, "\r\n")] = '\0';
  return ok;
}

/* Find the repository containing FILE.  ROOT gets its work tree and GIT the
 * directory with the metadata, which a linked work tree keeps elsewhere. */
static bool find_repository(const char *file, char root[PATH_MAX],
                            char git[PATH_MAX]) {
  if (file[0] != '/' || strlen(file) >= PATH_MAX)
    return false;
  strcpy(root, file);
  for (char *slash; (slash = strrchr(root, '/'));) {
    *slash = '\0';
    struct stat info;
    if (snprintf(git, PATH_MAX, "%s/.git", root) >= PATH_MAX ||
        stat(git, &info) != 0)
      continue;
    if (S_ISDIR(info.st_mode))
      return true;
    char line[PATH_MAX + 8];
    if (!read_line(git, line, sizeof(line)) ||
        strncmp(line, "gitdir: ", 8) != 0)
      return false;
    const char *target = line + 8;
    int length = target[0] == '/'
                     ? snprintf(git, PATH_MAX, "%s", target)
                     : snprintf(git, PATH_MAX, "%s/%s", root, target);
    return length < PATH_MAX;
  }
  return false;
}

static uint32_t big_endian_32(const unsigned char *bytes) {
  return (uint32_t)bytes[0] << 24 | (uint32_t)bytes[1] << 16 |
         (uint32_t)bytes[2] << 8 | bytes[3];
}

/* Compare FILE with what INDEX recorded about NAME.  Like `git status' does
 * first, this trusts equal sizes and times. */
static FileState state_in_index(const unsigned char *index, size_t size,
                                const char *name, const char *file) {
  enum { HEADER = 12, FIXED = 62, CHECKSUM = 20 };
  if (size < HEADER + CHECKSUM || memcmp(index, "DIRC", 4) != 0)
    return FILE_CLEAN;
  uint32_t version = big_endian_32(index + 4);
  uint32_t entries = big_endian_32(index + 8);
  if (version != 2 && version != 3) // Version 4 compresses the names
    return FILE_CLEAN;
  size_t name_length = strlen(name), end = size - CHECKSUM, at = HEADER;
  for (uint32_t i = 0; i < entries && at + FIXED < end; i++) {
    const unsigned char *entry = index + at;
    unsigned flags = (unsigned)entry[60] << 8 | entry[61];
    size_t fixed = version == 3 && (flags & 0x4000) ? FIXED + 2 : FIXED;
    const char *path = (const char *)entry + fixed;
    size_t length = strnlen(path, end - at - fixed);
    if (length == name_length && memcmp(path, name, length) == 0) {
      struct stat info;
      if (stat(file, &info) != 0)
        return FILE_EDITED;
      return big_endian_32(entry + 8) == (uint32_t)info.st_mtim.tv_sec &&
                     big_endian_32(entry + 36) == (uint32_t)info.st_size
                 ? FILE_CLEAN
                 : FILE_EDITED;
    }
    at += (fixed + length + 8) & ~(size_t)7; // Padded with 1 to 8 zeros
  }
  return FILE_UNTRACKED;
}

static FileState file_state(const char *git, const char *name,
                            const char *file) {
  char path[PATH_MAX + 8];
  snprintf(path, sizeof(path), "%s/index", git);
  int descriptor = open(path, O_RDONLY | O_CLOEXEC);
  if (descriptor < 0)
    return FILE_UNTRACKED;
  FileState state = FILE_UNTRACKED;
  struct stat info;
  if (fstat(descriptor, &info) == 0 && info.st_size > 0) {
    size_t size = (size_t)info.st_size;
    void *index = mmap(NULL, size, PROT_READ, MAP_PRIVATE, descriptor, 0);
    if (index != MAP_FAILED) {
      state = state_in_index(index, size, name, file);
      munmap(index, size);
    }
  }
  close(descriptor);
  return state;
}

char *vc_mode_line_string(const char *file) {
  char resolved[PATH_MAX], root[PATH_MAX], git[PATH_MAX];
  char head[PATH_MAX], path[PATH_MAX + 8];
  if (!file || !realpath(file, resolved) ||
      !find_repository(resolved, root, git))
    return NULL;
  FileState state =
      file_state(git, resolved + strlen(root) + 1, resolved);
  snprintf(path, sizeof(path), "%s/HEAD", git);
  if (state == FILE_UNTRACKED || !read_line(path, head, sizeof(head)))
    return NULL;
  static const char branch_prefix[] = "ref: refs/heads/";
  const char *revision = head;
  int length = 7; // An abbreviated commit
  if (strncmp(head, branch_prefix, sizeof(branch_prefix) - 1) == 0) {
    revision += sizeof(branch_prefix) - 1;
    length = (int)strlen(revision);
  }
  char *text = malloc((size_t)length + sizeof(" Git-"));
  if (text)
    sprintf(text, " Git%c%.*s", state == FILE_EDITED ? ':' : '-', length,
            revision);
  return text;
}
