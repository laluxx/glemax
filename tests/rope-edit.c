#define ROPE_IMPLEMENTATION
#include "rope.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int check_text(const rope_t *rope, const char *expected,
                      size_t expected_chars, size_t expected_newlines) {
  size_t bytes = strlen(expected);
  char *actual = malloc(bytes + 1);
  if (!actual)
    return 0;
  size_t copied = rope_copy_bytes(rope, 0, bytes, actual, bytes + 1);
  actual[copied] = '\0';
  int ok = copied == bytes && strcmp(actual, expected) == 0 &&
           rope_byte_length(rope) == bytes &&
           rope_char_length(rope) == expected_chars &&
           rope_stats(rope).newlines == expected_newlines &&
           rope_validate_utf8(rope);
  free(actual);
  return ok;
}

static void insert_expected(char *text, size_t byte_pos, const char *insert) {
  size_t old_bytes = strlen(text);
  size_t insert_bytes = strlen(insert);
  memmove(text + byte_pos + insert_bytes, text + byte_pos,
          old_bytes - byte_pos + 1);
  memcpy(text + byte_pos, insert, insert_bytes);
}

static void delete_expected(char *text, size_t byte_start, size_t byte_len) {
  size_t old_bytes = strlen(text);
  memmove(text + byte_start, text + byte_start + byte_len,
          old_bytes - byte_start - byte_len + 1);
}

static size_t node_depth(const rope_node_t *node) {
  if (!node)
    return 0;
  if (node->is_leaf)
    return 1;
  size_t left = node_depth(node->branch.left);
  size_t right = node_depth(node->branch.right);
  return 1 + (left > right ? left : right);
}

int main(void) {
  static const char initial[] = "abλ\ncd";
  static const char emoji[] = "🙂";
  static const size_t stress_chars = 8192;
  char expected[sizeof(initial) + 16384];
  strcpy(expected, initial);

  rope_t *rope = rope_new_from_str(initial, strlen(initial));
  if (!check_text(rope, expected, 6, 1))
    return 1;

  rope = rope_insert_chars(rope, 1, emoji, strlen(emoji));
  insert_expected(expected, 1, emoji);
  if (!check_text(rope, expected, 7, 1))
    return 2;

  rope = rope_insert_chars(rope, rope_char_length(rope), "!", 1);
  insert_expected(expected, strlen(expected), "!");
  if (!check_text(rope, expected, 8, 1))
    return 3;

  size_t emoji_start = rope_char_to_byte(rope, 1);
  size_t emoji_end = rope_char_to_byte(rope, 2);
  rope =
      rope_delete_chars_by_bytes(rope, emoji_start, emoji_end - emoji_start, 1);
  delete_expected(expected, 1, strlen(emoji));
  if (!check_text(rope, expected, 7, 1))
    return 4;

  rope = rope_delete_chars(rope, 3, 1);
  delete_expected(expected, 4, 1);
  if (!check_text(rope, expected, 6, 0))
    return 5;

  for (size_t i = 0; i < stress_chars; i++) {
    rope = rope_insert_chars(rope, rope_char_length(rope), "x", 1);
    size_t end = strlen(expected);
    expected[end] = 'x';
    expected[end + 1] = '\0';
  }
  if (!check_text(rope, expected, 6 + stress_chars, 0))
    return 6;
  if (node_depth(rope->root) > 32)
    return 13;

  size_t prefix_bytes = strlen("abλcd!");
  size_t insert_pos = prefix_bytes + 200;
  rope = rope_insert_chars(rope, 6 + 200, "z\n", 2);
  insert_expected(expected, insert_pos, "z\n");
  if (!check_text(rope, expected, 8 + stress_chars, 1))
    return 7;

  rope = rope_delete_chars(rope, 6 + 201, 1);
  delete_expected(expected, insert_pos + 1, 1);
  if (!check_text(rope, expected, 7 + stress_chars, 0))
    return 8;

  size_t span_start = prefix_bytes + 400;
  size_t span_byte_start = rope_char_to_byte(rope, 6 + 400);
  size_t span_byte_end = rope_char_to_byte(rope, 6 + 400 + 1500);
  rope = rope_delete_chars_by_bytes(rope, span_byte_start,
                                    span_byte_end - span_byte_start, 1500);
  delete_expected(expected, span_start, 1500);
  if (!check_text(rope, expected, 7 + stress_chars - 1500, 0))
    return 9;

  rope_free(rope);

  char bulk[ROPE_NODE_SIZE * 8 + 1];
  memset(bulk, 'a', sizeof(bulk) - 1);
  memcpy(bulk + ROPE_NODE_SIZE - 2, emoji, strlen(emoji));
  bulk[sizeof(bulk) - 1] = '\0';
  const size_t bulk_bytes = sizeof(bulk) - 1;
  const size_t bulk_chars = bulk_bytes - strlen(emoji) + 1;
  rope = rope_new_from_str(bulk, bulk_bytes);
  if (!check_text(rope, bulk, bulk_chars, 0))
    return 10;

  char bulk_expected[sizeof(bulk) + 8];
  memcpy(bulk_expected, bulk, sizeof(bulk));
  rope = rope_insert_chars(rope, 1, "Z", 1);
  insert_expected(bulk_expected, 1, "Z");
  if (!check_text(rope, bulk_expected, bulk_chars + 1, 0))
    return 11;

  size_t bulk_delete = ROPE_NODE_SIZE + 7;
  size_t bulk_byte_start = rope_char_to_byte(rope, bulk_delete);
  size_t bulk_byte_end = rope_char_to_byte(rope, bulk_delete + 1);
  rope = rope_delete_chars_by_bytes(rope, bulk_byte_start,
                                    bulk_byte_end - bulk_byte_start, 1);
  delete_expected(bulk_expected, bulk_byte_start,
                  bulk_byte_end - bulk_byte_start);
  if (!check_text(rope, bulk_expected, bulk_chars, 0))
    return 12;
  rope_free(rope);

  char paste[ROPE_NODE_SIZE * 3 + 1];
  memset(paste, 'p', sizeof(paste) - 1);
  paste[sizeof(paste) - 1] = '\0';
  char paste_expected[sizeof(paste) + 4] = "lr";
  rope = rope_new_from_str(paste_expected, 2);
  rope = rope_insert_chars(rope, 1, paste, sizeof(paste) - 1);
  insert_expected(paste_expected, 1, paste);
  if (!check_text(rope, paste_expected, sizeof(paste) + 1, 0))
    return 14;
  if (node_depth(rope->root) > 16)
    return 15;
  rope = rope_delete_chars(rope, ROPE_NODE_SIZE + 1, 3);
  delete_expected(paste_expected, ROPE_NODE_SIZE + 1, 3);
  if (!check_text(rope, paste_expected, sizeof(paste) - 2, 0))
    return 16;
  rope_free(rope);

  puts("ok: rope edits preserve UTF-8, metrics, and multi-leaf contents");
  return 0;
}
