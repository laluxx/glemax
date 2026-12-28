#pragma once

/* The next key the user presses, or C-g if there can be none. */
const char *read_key(void);

/* A copy of the match data; restoring it frees the copy. */
void *match_data_save(void);
void match_data_restore(void *saved);

void init_search_bindings(void);
