#include "elisp_cache.h"
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

/* The file has the host, then entries of four strings, each with its length
 * before it and a zero after it. */

static char *written;
static size_t written_size;

static void put(const char *text) {
  uint64_t length = strlen(text);
  char *grown = realloc(written, written_size + sizeof(length) + length + 1);
  if (!grown)
    abort();
  written = grown;
  memcpy(written + written_size, &length, sizeof(length));
  memcpy(written + written_size + sizeof(length), text, length + 1);
  written_size += sizeof(length) + length + 1;
}

void elisp_cache_add(const char *name, const char *source, const char *plain,
                     const char *ran) {
  put(name);
  put(source);
  put(ran);
  put(plain);
}

static char *cache_path(const char *path) {
  char *result = NULL;
  return asprintf(&result, "%s.elisp", path) < 0 ? NULL : result;
}

bool elisp_cache_write(const char *path, const char *host) {
  char *name = cache_path(path);
  FILE *file = name ? fopen(name, "wb") : NULL;
  uint64_t length = strlen(host);
  bool ok = file && fwrite(&length, sizeof(length), 1, file) == 1 &&
            fwrite(host, 1, length + 1, file) == length + 1 &&
            fwrite(written, 1, written_size, file) == written_size;
  if (file && fclose(file) != 0)
    ok = false;
  if (!ok && name)
    unlink(name);
  free(name);
  free(written);
  written = NULL;
  written_size = 0;
  return ok;
}

static const char *mapped, *mapped_end;

/* The string at *AT, which moves behind it, or NULL at the end of the file. */
static const char *take(const char **at, size_t *size) {
  uint64_t length;
  if ((size_t)(mapped_end - *at) < sizeof(length))
    return NULL;
  memcpy(&length, *at, sizeof(length));
  const char *text = *at + sizeof(length);
  if (length >= (size_t)(mapped_end - text) || text[length])
    return NULL;
  *at = text + length + 1;
  *size = length;
  return text;
}

void elisp_cache_open(const char *path, const char *host) {
  char *name = cache_path(path);
  int file = name ? open(name, O_RDONLY | O_CLOEXEC) : -1;
  free(name);
  struct stat status;
  if (file < 0)
    return;
  if (fstat(file, &status) == 0 && status.st_size > 0) {
    size_t size = (size_t)status.st_size;
    void *map = mmap(NULL, size, PROT_READ, MAP_PRIVATE, file, 0);
    if (map != MAP_FAILED) {
      mapped = map;
      mapped_end = mapped + size;
      const char *at = mapped;
      size_t length;
      const char *found = take(&at, &length);
      mapped = found && strcmp(found, host) == 0 ? at : NULL;
      if (!mapped)
        munmap(map, size);
    }
  }
  close(file);
}

const char *elisp_cache_find(const char *name, const char *source,
                             const char **ran) {
  if (!mapped)
    return NULL;
  size_t length = strlen(source), name_size, source_size, plain_size,
                                  ran_size;
  for (const char *at = mapped;;) {
    const char *entry_name = take(&at, &name_size);
    const char *entry_source = entry_name ? take(&at, &source_size) : NULL;
    *ran = entry_source ? take(&at, &ran_size) : NULL;
    const char *plain = *ran ? take(&at, &plain_size) : NULL;
    if (!plain)
      return NULL;
    if (strcmp(entry_name, name) == 0 && source_size == length &&
        memcmp(entry_source, source, length) == 0)
      return plain;
  }
}
