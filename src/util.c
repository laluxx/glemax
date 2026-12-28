#include "util.h"

#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <zlib.h>

static bool has_gzip_suffix(const char *path) {
  size_t length = strlen(path);
  return length >= 3 && strcmp(path + length - 3, ".gz") == 0;
}

static char *read_gzip_file(const char *path, size_t *out_len) {
  gzFile file = gzopen(path, "rb");
  if (!file)
    return NULL;

  size_t capacity = 8192;
  size_t length = 0;
  char *contents = malloc(capacity + 1);
  if (!contents) {
    gzclose(file);
    return NULL;
  }

  bool failed = false;
  for (;;) {
    if (length == capacity) {
      if (capacity > (SIZE_MAX - 1) / 2) {
        failed = true;
        break;
      }
      size_t next_capacity = capacity * 2;
      char *next = realloc(contents, next_capacity + 1);
      if (!next) {
        failed = true;
        break;
      }
      contents = next;
      capacity = next_capacity;
    }

    size_t available = capacity - length;
    unsigned request = available > INT_MAX ? INT_MAX : (unsigned)available;
    int read = gzread(file, contents + length, request);
    if (read > 0) {
      length += (size_t)read;
      continue;
    }
    if (read < 0)
      failed = true;
    break;
  }

  if (gzclose(file) != Z_OK)
    failed = true;
  if (failed) {
    free(contents);
    return NULL;
  }

  contents[length] = '\0';
  if (out_len)
    *out_len = length;
  return contents;
}

char *read_entire_file(const char *path, size_t *out_len) {
  if (has_gzip_suffix(path))
    return read_gzip_file(path, out_len);

  FILE *f = fopen(path, "rb");
  if (!f)
    return NULL;

  if (fseek(f, 0, SEEK_END) != 0) {
    fclose(f);
    return NULL;
  }
  long size = ftell(f);
  if (size < 0 || fseek(f, 0, SEEK_SET) != 0) {
    fclose(f);
    return NULL;
  }

  char *contents = malloc((size_t)size + 1);
  if (!contents) {
    fclose(f);
    return NULL;
  }

  size_t read = fread(contents, 1, (size_t)size, f);
  int closed = fclose(f);
  if (read != (size_t)size || closed != 0) {
    free(contents);
    return NULL;
  }

  contents[read] = '\0';
  if (out_len)
    *out_len = read;
  return contents;
}
