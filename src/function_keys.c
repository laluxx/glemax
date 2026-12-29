#include "keystrokes.h"
#define FUNCTION_KEYS_IMPLEMENTATION
#include "function_keys.h"
#include "input.h"
#include "text_input.h"
#include <GLFW/glfw3.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The code of a key is its index here plus 1. */
static const struct {
  int key;
  const char *name;
} function_keys[] = {
    {GLFW_KEY_HOME, "<home>"},       {GLFW_KEY_END, "<end>"},
    {GLFW_KEY_PAGE_UP, "<prior>"},   {GLFW_KEY_PAGE_DOWN, "<next>"},
    {GLFW_KEY_INSERT, "<insert>"},   {GLFW_KEY_MENU, "<menu>"},
    {GLFW_KEY_PAUSE, "<pause>"},     {GLFW_KEY_PRINT_SCREEN, "<print>"},
    {GLFW_KEY_F1, "<f1>"},           {GLFW_KEY_F2, "<f2>"},
    {GLFW_KEY_F3, "<f3>"},           {GLFW_KEY_F4, "<f4>"},
    {GLFW_KEY_F5, "<f5>"},           {GLFW_KEY_F6, "<f6>"},
    {GLFW_KEY_F7, "<f7>"},           {GLFW_KEY_F8, "<f8>"},
    {GLFW_KEY_F9, "<f9>"},           {GLFW_KEY_F10, "<f10>"},
    {GLFW_KEY_F11, "<f11>"},         {GLFW_KEY_F12, "<f12>"},
};
enum { COUNT = sizeof(function_keys) / sizeof(*function_keys) };

/* A buffer for a result, reused only after some more calls. */
static char *next_buffer(size_t *size) {
  static char buffers[8][128];
  static unsigned next;
  *size = sizeof(*buffers);
  return buffers[next++ % 8];
}

const char *function_keys_encode(const char *notation) {
  if (!notation || !strchr(notation, '<'))
    return notation;
  size_t size, used = 0;
  char *text = next_buffer(&size);
  for (const char *at = notation; *at;) {
    if (used + 1 >= size)
      return notation;
    size_t code = 0, length = 0;
    if (*at == '<')
      for (size_t i = 0; i < COUNT && !code; i++)
        if (strncmp(at, function_keys[i].name,
                    length = strlen(function_keys[i].name)) == 0)
          code = i + 1;
    if (*at == '<' && !code &&
        strncmp(at, TYPED_KEY_NAME, length = strlen(TYPED_KEY_NAME)) == 0)
      code = TYPED_KEY;
    text[used++] = code ? (char)code : *at;
    at += code ? length : 1;
  }
  text[used] = '\0';
  return text;
}

const char *function_keys_decode(const char *notation) {
  if (!notation)
    return NULL;
  const char *found = notation;
  while (*found && (unsigned char)*found > TYPED_KEY)
    found++;
  if (!*found)
    return notation;
  size_t size, used = 0;
  char *text = next_buffer(&size);
  for (const char *at = notation; *at && used + 8 < size; at++)
    if (*at == TYPED_KEY)
      used += (size_t)sprintf(text + used, "%s", TYPED_KEY_NAME);
    else if ((unsigned char)*at <= COUNT)
      used += (size_t)sprintf(text + used, "%s", function_keys[*at - 1].name);
    else
      text[used++] = *at;
  text[used] = '\0';
  return text;
}

const char *key_name(int key, int modifiers) {
  if (text_of_key(key))
    return text_of_key(key);
  size_t code = key > 0 && key <= COUNT ? (size_t)key : 0;
  for (size_t i = 0; i < COUNT && !code; i++)
    if (function_keys[i].key == key)
      code = i + 1;
  if (!code)
    return (key_to_notation)(key, modifiers); /* The function, not the macro */
  size_t size;
  char *text = next_buffer(&size);
  snprintf(text, size, "%s%s%s%s", modifiers & MOD_CONTROL ? "C-" : "",
           modifiers & MOD_ALT ? "M-" : "", modifiers & MOD_SHIFT ? "S-" : "",
           function_keys[code - 1].name);
  return text;
}

/* Give the keymaps the code of a function key instead of the key. */
static bool intercept(int key, int action, int modifiers) {
  for (size_t i = 0; i < COUNT; i++)
    if (function_keys[i].key == key) {
      dispatch_key((int)i + 1, action, modifiers);
      return true;
    }
  return false;
}

void init_function_keys(void) { register_raw_key_interceptor(intercept); }
