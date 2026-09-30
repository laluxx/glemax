#include "util.h"

#include <stdio.h>
#include <stdlib.h>

char *read_entire_file(const char *path, size_t *out_len) {
    FILE *f = fopen(path, "rb");
    if (!f) return NULL;

    if (fseek(f, 0, SEEK_END) != 0) { fclose(f); return NULL; }
    long size = ftell(f);
    if (size < 0 || fseek(f, 0, SEEK_SET) != 0) { fclose(f); return NULL; }

    char *contents = malloc((size_t)size + 1);
    if (!contents) { fclose(f); return NULL; }

    size_t read = fread(contents, 1, (size_t)size, f);
    int closed = fclose(f);
    if (read != (size_t)size || closed != 0) {
        free(contents);
        return NULL;
    }

    contents[read] = '\0';
    if (out_len) *out_len = read;
    return contents;
}
