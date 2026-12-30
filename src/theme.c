#include "theme.h"
#include "faces.h"
#include "lisp.h"
#include "minibuf.h"
#include "trace.h"
#include <dirent.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

ThemeCache *theme_cache = NULL;

static uint32_t theme_shader_name_id(const char *name) {
  static const struct {
    const char *name;
    uint32_t id;
  } builtins[] = {
      {"prism_flow", 1}, {"warning_bloom", 2},   {"ember_dissolve", 3},
      {"soft_bloom", 4}, {"glass_proximity", 5},
  };
  for (size_t i = 0; i < sizeof(builtins) / sizeof(builtins[0]); i++)
    if (strcmp(name, builtins[i].name) == 0)
      return builtins[i].id;

  uint32_t hash = 2166136261u;
  for (const unsigned char *p = (const unsigned char *)name; *p; p++) {
    hash ^= *p;
    hash *= 16777619u;
  }
  return hash ? hash : 1u;
}

static bool theme_shader_id(Lisp value, uint32_t *out) {
  if (lisp_is_false(value)) {
    *out = 0;
    return true;
  }
  if (lisp_is_integer(value)) {
    uint64_t id = lisp_to_uint64(value);
    if (id > UINT32_MAX)
      return false;
    *out = (uint32_t)id;
    return true;
  }
  if (lisp_is_symbol(value) || lisp_is_string(value)) {
    char *name = lisp_is_symbol(value)
                     ? lisp_to_locale_string(lisp_symbol_to_string(value))
                     : lisp_to_locale_string(value);
    if (!name)
      return false;
    *out = theme_shader_name_id(name);
    free(name);
    return true;
  }
  return false;
}

static bool theme_shader_params(Lisp value, float out[4]) {
  for (int i = 0; i < 4; i++)
    out[i] = 0.0f;
  if (lisp_is_false(value))
    return true;
  size_t count = 0;
  while (lisp_is_pair(value) && count < 4) {
    Lisp item = lisp_car(value);
    if (!lisp_is_number(item))
      return false;
    out[count++] = (float)lisp_to_double(item);
    value = lisp_cdr(value);
  }
  return lisp_is_null(value) && count > 0;
}

static bool theme_shader_target(Lisp value, uint32_t *out) {
  if (!lisp_is_symbol(value) && !lisp_is_string(value))
    return false;
  char *name = lisp_is_symbol(value)
                   ? lisp_to_locale_string(lisp_symbol_to_string(value))
                   : lisp_to_locale_string(value);
  if (!name)
    return false;
  if (strcmp(name, "foreground") == 0)
    *out = OBS_FACE_SHADER_TARGET_FOREGROUND;
  else if (strcmp(name, "background") == 0)
    *out = OBS_FACE_SHADER_TARGET_BACKGROUND;
  else if (strcmp(name, "foreground-background") == 0 ||
           strcmp(name, "both") == 0)
    *out =
        OBS_FACE_SHADER_TARGET_FOREGROUND | OBS_FACE_SHADER_TARGET_BACKGROUND;
  else {
    free(name);
    return false;
  }
  free(name);
  return true;
}

void init_themes(void) {
  if (theme_cache)
    return;

  theme_cache = calloc(1, sizeof(ThemeCache));
  theme_cache->themes = NULL;
  theme_cache->enabled_themes = LISP_NIL;

  // Initialize base colors from default face
  Face *default_face = get_face(FACE_DEFAULT);
  if (default_face) {
    theme_cache->base_bg = default_face->bg;
    theme_cache->base_fg = default_face->fg;
  } else {
    // Fallback
    theme_cache->base_bg = (Color){1, 1, 1, 1};
    theme_cache->base_fg = (Color){0, 0, 0, 1};
  }

  // Protect enabled_themes from GC
  lisp_gc_protect_object(theme_cache->enabled_themes);
}

void free_themes(void) {
  if (!theme_cache)
    return;

  lisp_gc_unprotect_object(theme_cache->enabled_themes);

  Theme *theme = theme_cache->themes;
  while (theme) {
    Theme *next = theme->next;

    // Free face specs
    FaceSpec *spec = theme->face_specs;
    while (spec) {
      FaceSpec *next_spec = spec->next;
      free(spec->face_name);
      free(spec);
      spec = next_spec;
    }

    free(theme->name);
    if (theme->description)
      free(theme->description);
    free(theme);
    theme = next;
  }

  free(theme_cache);
  theme_cache = NULL;
}

Theme *get_theme(const char *name) {
  if (!theme_cache || !name)
    return NULL;

  Theme *theme = theme_cache->themes;
  while (theme) {
    if (strcmp(theme->name, name) == 0) {
      return theme;
    }
    theme = theme->next;
  }

  return NULL;
}

void register_theme(const char *name, const char *description) {
  if (!theme_cache)
    init_themes();

  // Check if theme already exists
  Theme *existing = get_theme(name);
  if (existing) {
    // Clear existing face specs
    FaceSpec *spec = existing->face_specs;
    while (spec) {
      FaceSpec *next = spec->next;
      free(spec->face_name);
      free(spec);
      spec = next;
    }
    existing->face_specs = NULL;

    if (existing->description)
      free(existing->description);
    existing->description = description ? strdup(description) : NULL;
    return;
  }

  // Create new theme
  Theme *theme = calloc(1, sizeof(Theme));
  theme->name = strdup(name);
  theme->description = description ? strdup(description) : NULL;
  theme->face_specs = NULL;

  // Add to linked list
  theme->next = theme_cache->themes;
  theme_cache->themes = theme;
}

// A theme spec fully redefines a face, so attributes it leaves out do not
// show through from the face's own definition.
static void apply_face_spec(Face *face, const FaceSpec *spec) {
  face_clear_attributes(face);
  if (spec->has_inherit)
    face->inherit_from = spec->inherit_from;

  if (spec->has_fg) {
    face->fg = spec->fg;
    face->fg_set = true;
  }
  if (spec->has_bg) {
    face->bg = spec->bg;
    face->bg_set = true;
  }
  if (spec->bold)
    face->bold = true;
  if (spec->italic)
    face->italic = true;
  if (spec->underline) {
    face->underline = true;
    if (spec->has_underline_color)
      face->underline_color = spec->underline_color;
  }
  if (spec->strike_through) {
    face->strike_through = true;
    if (spec->has_strike_through_color)
      face->strike_through_color = spec->strike_through_color;
  }
  if (spec->box) {
    face->box = true;
    if (spec->has_box_color)
      face->box_color = spec->box_color;
  }
  if (spec->has_shader) {
    face->shader_id = spec->shader_id;
    face->shader_set = true;
  }
  if (spec->has_shader_on_insert) {
    face->shader_on_insert = spec->shader_on_insert;
    face->shader_on_insert_set = true;
  }
  if (spec->has_shader_on_delete) {
    face->shader_on_delete = spec->shader_on_delete;
    face->shader_on_delete_set = true;
  }
  if (spec->has_shader_target) {
    face->shader_target = spec->shader_target;
    face->shader_target_set = true;
  }
  if (spec->has_shader_params) {
    memcpy(face->shader_params, spec->shader_params,
           sizeof(face->shader_params));
    face->shader_params_set = true;
  }
  if (spec->has_extend)
    face->extend = spec->extend;
}

// Apply the enabled themes to one face, or to all faces when NAME is NULL.
// `enabled_themes' lists the newest first; it must win, so it goes last.
static void apply_enabled_themes(Lisp themes, const char *name) {
  if (!lisp_is_pair(themes))
    return;
  apply_enabled_themes(lisp_cdr(themes), name);

  char *theme_name =
      lisp_to_locale_string(lisp_symbol_to_string(lisp_car(themes)));
  Theme *theme = get_theme(theme_name);
  free(theme_name);
  for (FaceSpec *spec = theme ? theme->face_specs : NULL; spec;
       spec = spec->next) {
    if (name && strcmp(name, spec->face_name) != 0)
      continue;
    Face *face = get_named_face(spec->face_name);
    if (face)
      apply_face_spec(face, spec);
  }
}

// Return every face to its own definition, then apply the enabled themes.
static void reapply_all_themes(void) {
  if (!theme_cache || !face_cache)
    return;
  for (int i = 0; i < face_cache->count; i++)
    if (face_cache->faces[i])
      face_restore_definition(face_cache->faces[i]);
  apply_enabled_themes(theme_cache->enabled_themes, NULL);
  resolve_face_inheritance();
}

void apply_themes_to_face(const char *name) {
  if (theme_cache)
    apply_enabled_themes(theme_cache->enabled_themes, name);
}

#include "buffer.h"
#include "minibuf.h"

/* Faces may look different on a light background and a dark one. */
static void themes_changed(void) {
  bool bound = false;
  Lisp function = lisp_lookup("elisp--theme-changed", &bound);
  if (bound && lisp_is_procedure(function)) {
    Lisp done = lisp_call_named("elisp--theme-changed", 0, NULL);
    lisp_drop(&done);
  }
  lisp_drop(&function);
}

static void set_enabled_themes(Lisp themes) {
  lisp_gc_protect_object(themes);
  lisp_gc_unprotect_object(theme_cache->enabled_themes);
  theme_cache->enabled_themes = themes;
}

static void clear_enabled_themes(void) {
  if (theme_cache)
    set_enabled_themes(lisp_own(LISP_NIL));
}

static void remove_enabled_theme(Lisp name) {
  Lisp kept = lisp_own(LISP_NIL);
  for (Lisp tail = theme_cache->enabled_themes; lisp_is_pair(tail);
       tail = lisp_cdr_borrowed(tail))
    if (!lisp_is_eq(lisp_car_borrowed(tail), name))
      kept = lisp_cons(lisp_car_borrowed(tail), kept);
  set_enabled_themes(lisp_reverse(kept));
}

/* What the (deftheme 'NAME "DOCUMENTATION") at the top of a file says. */
typedef struct ThemeDeclaration {
  char *name;
  char *documentation;
} ThemeDeclaration;

static ThemeDeclaration read_theme_declaration(const char *path) {
  ThemeDeclaration declaration = {0};
  FILE *file = fopen(path, "r");
  if (!file)
    return declaration;
  char text[2048];
  size_t length = fread(text, 1, sizeof(text) - 1, file);
  fclose(file);
  text[length] = '\0';
  char *form = strstr(text, "deftheme '");
  if (!form)
    return declaration;
  char *name = form + strlen("deftheme '");
  char *end = name + strcspn(name, " \t\r\n)\"");
  declaration.name = strndup(name, (size_t)(end - name));
  char *quote = end + strspn(end, " \t\r\n");
  char *close = *quote == '"' ? strchr(quote + 1, '"') : NULL;
  if (close)
    declaration.documentation =
        strndup(quote + 1, (size_t)(close - quote - 1));
  return declaration;
}

static void free_theme_declaration(ThemeDeclaration *declaration) {
  free(declaration->name);
  free(declaration->documentation);
}

char *theme_file_description(const char *path) {
  ThemeDeclaration declaration = read_theme_declaration(path);
  char *documentation = declaration.documentation;
  free(declaration.name);
  return documentation;
}

/* Call VISIT with every file in the `themes' directories of the load path,
 * until it returns true. */
static bool visit_theme_files(bool (*visit)(const char *path, void *data),
                              void *data) {
  bool done = false;
  for (Lisp paths = lisp_load_path(); !done && lisp_is_pair(paths);
       paths = lisp_cdr_borrowed(paths)) {
    Lisp entry = lisp_car_borrowed(paths);
    char *directory = lisp_is_string(entry) ? lisp_to_locale_string(entry) : NULL;
    const char *slash = directory ? strrchr(directory, '/') : NULL;
    DIR *stream = slash && strcmp(slash + 1, "themes") == 0
                      ? opendir(directory)
                      : NULL;
    struct dirent *file;
    while (!done && stream && (file = readdir(stream))) {
      size_t length = strlen(file->d_name);
      if (file->d_name[0] == '.' || length < 4 ||
          strcmp(file->d_name + length - 4, ".mon") != 0)
        continue;
      char path[4096];
      if ((size_t)snprintf(path, sizeof(path), "%s/%s", directory,
                           file->d_name) < sizeof(path))
        done = visit(path, data);
    }
    if (stream)
      closedir(stream);
    free(directory);
  }
  return done;
}

typedef struct ThemeSearch {
  const char *name;
  char *path;
} ThemeSearch;

static bool declares_theme(const char *path, void *data) {
  ThemeSearch *search = data;
  ThemeDeclaration declaration = read_theme_declaration(path);
  bool found = declaration.name && strcmp(declaration.name, search->name) == 0;
  free_theme_declaration(&declaration);
  if (found)
    search->path = strdup(path);
  return found;
}

char *theme_file(const char *name) {
  ThemeSearch search = {.name = name};
  visit_theme_files(declares_theme, &search);
  return search.path;
}

static bool collect_theme_name(const char *path, void *data) {
  Lisp *names = data;
  ThemeDeclaration declaration = read_theme_declaration(path);
  if (declaration.name) {
    Lisp name = lisp_from_locale_symbol(declaration.name);
    if (!lisp_is_true(lisp_memq(name, *names)))
      *names = lisp_cons(name, *names);
  }
  free_theme_declaration(&declaration);
  return false;
}

/* Make the theme NAME known, reading its file when it is first asked for. */
static bool require_theme(const char *name) {
  if (get_theme(name))
    return true;
  TRACE_SCOPE(TRACE_PRE_THEMES);
  char *path = theme_file(name);
  if (path)
    lisp_load_monad_file(path);
  free(path);
  return get_theme(name) != NULL;
}

bool load_theme(const char *name) {
  char *theme_name = NULL;
  bool should_free = false;

  if (name == NULL || *name == '\0') {
    // Interactive mode - prompt with completion
    Lisp available_themes_fn = lisp_c_lookup("custom-available-themes");
    Lisp available_themes = LISP_NIL;
    if (lisp_is_true(lisp_variable_bound_p(available_themes_fn))) {
      available_themes = lisp_call_0(lisp_variable_ref(available_themes_fn));
    }

    if (lisp_is_null(available_themes)) {
      message("No themes available");
      return false;
    }

    // Use 'custom-theme-history for themes
    Lisp hist = lisp_from_locale_symbol("custom-theme-history");
    theme_name = read_from_minibuffer_with_completion_display(
        "Load custom theme: ", NULL, available_themes, LISP_NIL, hist,
        MINIBUFFER_COMPLETION_THEME_MARGINALIA);

    should_free = true;

    if (!theme_name || !*theme_name) {
      if (theme_name)
        free(theme_name);
      return false;
    }
  } else {
    theme_name = (char *)name;
  }

  if (!theme_cache)
    init_themes();

  if (!require_theme(theme_name)) {
    message("Unknown theme: %s", theme_name);
    if (should_free)
      free(theme_name);
    return false;
  }

  /* Emacs keeps the earlier themes enabled beneath the new one, unless the
   * user asks for one theme at a time. */
  if (lisp_get_bool("load-theme-disable-other-themes", false))
    clear_enabled_themes();
  enable_theme(theme_name);

  if (should_free)
    free(theme_name);
  return true;
}

void enable_theme(const char *name) {
  if (!theme_cache)
    init_themes();

  // Use symbol, not string - matches Emacs behavior
  Lisp name_lisp = lisp_from_locale_symbol(name);

  // An enabled theme moves to the front, where it takes precedence
  remove_enabled_theme(name_lisp);

  lisp_gc_unprotect_object(theme_cache->enabled_themes);
  theme_cache->enabled_themes =
      lisp_cons(name_lisp, theme_cache->enabled_themes);
  lisp_gc_protect_object(theme_cache->enabled_themes);

  // Reapply all themes in correct order
  reapply_all_themes();

  // Update base colors from default face
  Face *default_face = get_face(FACE_DEFAULT);
  if (default_face) {
    theme_cache->base_bg = default_face->bg;
    theme_cache->base_fg = default_face->fg;
  }
  themes_changed();
}

bool disable_theme(const char *name) {
  char *theme_name = NULL;
  bool should_free = false;

  if (name == NULL || *name == '\0') {
    // Interactive mode - get list of enabled themes
    if (!theme_cache) {
      message("No themes are currently enabled");
      return false;
    }

    Lisp enabled_themes = theme_cache->enabled_themes;
    if (lisp_is_null(enabled_themes)) {
      message("No themes are currently enabled");
      return false;
    }

    // Prompt with completion from enabled themes
    // Use 'custom-theme-history for consistency with load-theme
    Lisp hist = lisp_from_locale_symbol("custom-theme-history");
    theme_name = read_from_minibuffer_with_completion_display(
        "Disable theme: ", NULL, enabled_themes, LISP_NIL, hist,
        MINIBUFFER_COMPLETION_THEME_MARGINALIA);
    should_free = true;

    if (!theme_name || !*theme_name) {
      if (theme_name)
        free(theme_name);
      return false;
    }
  } else {
    // Programmatic mode - use provided name
    theme_name = (char *)name;
  }

  if (!theme_cache) {
    if (should_free)
      free(theme_name);
    return false;
  }

  // Use symbol to match enable_theme and Emacs behavior
  Lisp name_lisp = lisp_from_locale_symbol(theme_name);

  // Check if theme is actually enabled before disabling
  Lisp was_enabled = lisp_member(name_lisp, theme_cache->enabled_themes);
  if (lisp_is_false(was_enabled)) {
    message("Theme '%s' is not currently enabled", theme_name);
    if (should_free)
      free(theme_name);
    return false;
  }

  lisp_gc_unprotect_object(theme_cache->enabled_themes);
  theme_cache->enabled_themes =
      lisp_delete(name_lisp, theme_cache->enabled_themes);
  lisp_gc_protect_object(theme_cache->enabled_themes);

  // Reapply remaining themes (or reset to base if none left)
  reapply_all_themes();

  // Update base colors from default face
  Face *default_face = get_face(FACE_DEFAULT);
  if (default_face) {
    theme_cache->base_bg = default_face->bg;
    theme_cache->base_fg = default_face->fg;
  }
  themes_changed();

  message("Disabled theme: %s", theme_name);
  if (should_free)
    free(theme_name);
  return true;
}

void disable_all_themes(void) {
  if (!theme_cache)
    return;

  lisp_gc_unprotect_object(theme_cache->enabled_themes);
  theme_cache->enabled_themes = LISP_NIL;
  lisp_gc_protect_object(theme_cache->enabled_themes);

  // Reset to base theme
  reapply_all_themes();

  // Update base colors from default face
  Face *default_face = get_face(FACE_DEFAULT);
  if (default_face) {
    theme_cache->base_bg = default_face->bg;
    theme_cache->base_fg = default_face->fg;
  }
  themes_changed();
}

/// Scheme bindings

static char *lisp_to_c_string(Lisp str) {
  if (lisp_is_string(str)) {
    return lisp_to_locale_string(str);
  } else if (lisp_is_symbol(str)) {
    Lisp str_lisp = lisp_symbol_to_string(str);
    return lisp_to_locale_string(str_lisp);
  }
  return NULL;
}

static Lisp lisp_deftheme(Lisp name, Lisp description) {
  if (!lisp_is_string(name) && !lisp_is_symbol(name)) {
    lisp_wrong_type_arg("deftheme", 1, name);
  }

  char *theme_name = lisp_to_c_string(name);
  char *theme_desc = NULL;

  if (!LISP_UNBOUND_P(description) && lisp_is_string(description)) {
    theme_desc = lisp_to_locale_string(description);
  }

  register_theme(theme_name, theme_desc);

  free(theme_name);
  if (theme_desc)
    free(theme_desc);

  return LISP_UNSPECIFIED;
}

static Lisp lisp_custom_theme_set_faces(Lisp theme_name, Lisp rest) {
  if (!lisp_is_string(theme_name) && !lisp_is_symbol(theme_name)) {
    lisp_wrong_type_arg("custom-theme-set-faces", 1, theme_name);
  }

  char *name = lisp_to_c_string(theme_name);

  Theme *theme = get_theme(name);
  if (!theme) {
    register_theme(name, NULL);
    theme = get_theme(name);
  }
  free(name);

  if (!theme)
    return LISP_NIL;

  /* The native Monad rest bridge supplies one list value for the variadic
   * tail.  The compatibility primitive historically received each face
   * spec as a separate argument, so unwrap exactly that extra layer here. */
  Lisp face_args = rest;
  bool drop_face_args = false;
  if (lisp_is_pair(rest)) {
    Lisp candidate = lisp_car(rest);
    bool unwrap = false;
    if (lisp_is_pair(candidate)) {
      Lisp candidate_head = lisp_car(candidate);
      unwrap = lisp_is_pair(candidate_head);
      lisp_drop(&candidate_head);
    }
    if (unwrap) {
      face_args = candidate;
      drop_face_args = true;
    } else {
      lisp_drop(&candidate);
    }
  }

  // Clear existing face specs
  FaceSpec *spec = theme->face_specs;
  while (spec) {
    FaceSpec *next = spec->next;
    free(spec->face_name);
    free(spec);
    spec = next;
  }
  theme->face_specs = NULL;

  // Process each face specification
  while (!lisp_is_null(face_args)) {
    Lisp face_spec = lisp_car(face_args);
    Lisp next_face_args = lisp_cdr(face_args);
    if (drop_face_args)
      lisp_drop(&face_args);
    face_args = next_face_args;

    if (!lisp_is_pair(face_spec)) {
      continue;
    }

    // Extract face name
    Lisp face_name_lisp = lisp_car(face_spec);
    char *face_name = lisp_to_c_string(face_name_lisp);
    if (!face_name) {
      continue;
    }

    // Allocate FaceSpec
    FaceSpec *fspec = calloc(1, sizeof(FaceSpec));
    if (!fspec) {
      free(face_name);
      continue;
    }

    fspec->face_name = strdup(face_name);
    fspec->has_fg = false;
    fspec->has_bg = false;
    fspec->bold = false;
    fspec->italic = false;
    fspec->underline = false;
    fspec->inherit_from = -1;
    fspec->has_inherit = false;
    fspec->extend = false;
    fspec->has_extend = false;

    // Navigate: (face-name ((t (:foreground ...))))
    Lisp rest_of_spec = lisp_cdr(face_spec);

    if (lisp_is_pair(rest_of_spec)) {
      Lisp outer_list = lisp_car(rest_of_spec);

      if (lisp_is_pair(outer_list)) {
        Lisp display_spec = lisp_car(outer_list);

        if (lisp_is_pair(display_spec)) {
          Lisp properties_list = lisp_cdr(display_spec);

          if (lisp_is_pair(properties_list)) {
            Lisp plist = lisp_car(properties_list);

            // Parse property list
            while (lisp_is_pair(plist)) {
              Lisp key = lisp_car(plist);
              plist = lisp_cdr(plist);

              if (!lisp_is_pair(plist)) {
                break;
              }

              Lisp value = lisp_car(plist);
              plist = lisp_cdr(plist);

              // Extract key name
              char *key_name = NULL;

              if (lisp_is_keyword(key)) {
                Lisp key_sym = lisp_keyword_to_symbol(key);
                Lisp key_str = lisp_symbol_to_string(key_sym);
                char *raw_name = lisp_to_locale_string(key_str);
                if (raw_name && raw_name[0] == ':') {
                  key_name = strdup(raw_name + 1);
                  free(raw_name);
                } else {
                  key_name = raw_name;
                }
              } else if (lisp_is_symbol(key)) {
                Lisp key_str = lisp_symbol_to_string(key);
                char *raw_name = lisp_to_locale_string(key_str);

                if (raw_name && raw_name[0] == ':') {
                  key_name = strdup(raw_name + 1);
                  free(raw_name);
                } else {
                  key_name = raw_name;
                }
              }

              if (!key_name) {
                continue;
              }

              // Handle properties
              if (strcmp(key_name, "foreground") == 0) {
                if (lisp_is_string(value)) {
                  char *color_str = lisp_to_locale_string(value);
                  fspec->fg = parse_color(color_str);
                  fspec->has_fg = true;
                  free(color_str);
                }
              } else if (strcmp(key_name, "background") == 0) {
                if (lisp_is_string(value)) {
                  char *color_str = lisp_to_locale_string(value);
                  fspec->bg = parse_color(color_str);
                  fspec->has_bg = true;
                  free(color_str);
                }
              } else if (strcmp(key_name, "weight") == 0) {
                if (lisp_is_symbol(value)) {
                  Lisp val_str = lisp_symbol_to_string(value);
                  char *weight = lisp_to_locale_string(val_str);
                  if (strcmp(weight, "bold") == 0) {
                    fspec->bold = true;
                  }
                  free(weight);
                }
              } else if (strcmp(key_name, "slant") == 0) {
                if (lisp_is_symbol(value)) {
                  Lisp val_str = lisp_symbol_to_string(value);
                  char *slant = lisp_to_locale_string(val_str);
                  if (strcmp(slant, "italic") == 0) {
                    fspec->italic = true;
                  }
                  free(slant);
                }
              }
              /* else if (strcmp(key_name, "underline") == 0) { */
              /*     fspec->underline = lisp_is_true(value); */
              /* } */
              else if (strcmp(key_name, "underline") == 0) {
                if (lisp_is_true(value)) {
                  fspec->underline = true;
                  if (lisp_is_string(value)) {
                    // :underline "green"
                    char *color_str = lisp_to_locale_string(value);
                    fspec->underline_color = parse_color(color_str);
                    fspec->has_underline_color = true;
                    free(color_str);
                  }
                }
              } else if (strcmp(key_name, "strike-through") == 0) {
                if (lisp_is_true(value)) {
                  fspec->strike_through = true;
                  if (lisp_is_string(value)) {
                    // :strike-through "maroon"
                    char *color_str = lisp_to_locale_string(value);
                    fspec->strike_through_color = parse_color(color_str);
                    fspec->has_strike_through_color = true;
                    free(color_str);
                  }
                }
              } else if (strcmp(key_name, "box") == 0) {
                if (lisp_is_true(value)) {
                  fspec->box = true;
                  if (lisp_is_string(value)) {
                    // :box "blue"
                    char *color_str = lisp_to_locale_string(value);
                    fspec->box_color = parse_color(color_str);
                    fspec->has_box_color = true;
                    free(color_str);
                  }
                }
              } else if (strcmp(key_name, "shader") == 0) {
                fspec->has_shader = theme_shader_id(value, &fspec->shader_id);
              } else if (strcmp(key_name, "shader-on-insert") == 0) {
                fspec->has_shader_on_insert =
                    theme_shader_id(value, &fspec->shader_on_insert);
              } else if (strcmp(key_name, "shader-on-delete") == 0) {
                fspec->has_shader_on_delete =
                    theme_shader_id(value, &fspec->shader_on_delete);
              } else if (strcmp(key_name, "shader-target") == 0) {
                fspec->has_shader_target =
                    theme_shader_target(value, &fspec->shader_target);
              } else if (strcmp(key_name, "shader-params") == 0) {
                fspec->has_shader_params =
                    theme_shader_params(value, fspec->shader_params);
              }

              else if (strcmp(key_name, "inherit") == 0) {
                if (lisp_is_symbol(value) || lisp_is_string(value)) {
                  char *inherit_name = lisp_to_c_string(value);
                  int inherit_id = face_id_from_name(inherit_name);
                  if (inherit_id >= 0) {
                    fspec->inherit_from = inherit_id;
                    fspec->has_inherit = true;
                  }
                  free(inherit_name);
                }
              }

              else if (strcmp(key_name, "extend") == 0) {
                fspec->extend = lisp_is_true(value);
                fspec->has_extend = true;
              }

              free(key_name);
            }
          }
        }
      }
    }

    // Add to theme
    fspec->next = theme->face_specs;
    theme->face_specs = fspec;

    free(face_name);
  }

  if (drop_face_args)
    lisp_drop(&face_args);

  return LISP_UNSPECIFIED;
}

Lisp lisp_custom_theme_set_faces_values(size_t argc, const Lisp *argv) {
  if (argc == 0 || !argv)
    return LISP_NIL;

  Lisp rest = lisp_own(LISP_NIL);
  for (size_t i = argc; i > 1; i--) {
    Lisp cell = lisp_cons(argv[i - 1], rest);
    lisp_drop(&rest);
    rest = cell;
  }
  Lisp result = lisp_custom_theme_set_faces(argv[0], rest);
  lisp_drop(&rest);
  return result;
}

Lisp lisp_load_theme(Lisp name) {
  char *theme_name = NULL;

  // Check if name argument was provided
  if (!LISP_UNBOUND_P(name)) {
    if (!lisp_is_symbol(name)) {
      lisp_wrong_type_arg("load-theme", 1, name);
    }
    theme_name = lisp_to_locale_string(lisp_symbol_to_string(name));
  }

  bool success = load_theme(theme_name);

  if (theme_name)
    free(theme_name);

  return lisp_from_bool(success);
}

static Lisp lisp_enable_theme(Lisp name) {
  if (!lisp_is_string(name) && !lisp_is_symbol(name)) {
    lisp_wrong_type_arg("enable-theme", 1, name);
  }

  char *theme_name = lisp_to_c_string(name);
  enable_theme(theme_name);
  free(theme_name);

  return LISP_UNSPECIFIED;
}

Lisp lisp_disable_theme(Lisp name) {
  char *theme_name = NULL;

  // Check if name argument was provided
  if (!LISP_UNBOUND_P(name)) {
    // Only accept symbols
    if (!lisp_is_symbol(name)) {
      lisp_wrong_type_arg("disable-theme", 1, name);
    }
    // Convert symbol to string
    Lisp name_str = lisp_symbol_to_string(name);
    theme_name = lisp_to_locale_string(name_str);
  }

  bool success = disable_theme(theme_name);

  if (theme_name)
    free(theme_name);

  return lisp_from_bool(success);
}

static Lisp lisp_custom_available_themes(void) {
  Lisp names = LISP_NIL;
  for (Theme *theme = theme_cache ? theme_cache->themes : NULL; theme;
       theme = theme->next)
    names = lisp_cons(lisp_from_locale_symbol(theme->name), names);
  visit_theme_files(collect_theme_name, &names);
  return names;
}

static Lisp lisp_custom_enabled_themes(void) {
  if (!theme_cache)
    return LISP_NIL;
  return lisp_own(theme_cache->enabled_themes);
}

void init_theme_bindings(void) {
  /* Rendering reads the cached base colors on every buffer draw.  The old
   * source-loader happened to initialize this indirectly; with the Monad
   * image owning startup, initialize the cache explicitly after faces are
   * available. */
  init_themes();
  lisp_c_define_gsubr("deftheme", 1, 1, 0, lisp_deftheme);
  lisp_c_define_gsubr("custom-theme-set-faces", 1, 0, 1,
                      lisp_custom_theme_set_faces);
  /* lisp_c_define_gsubr("load-theme",              0, 1, 0, lisp_load_theme);
   */
  lisp_c_define_gsubr("enable-theme", 1, 0, 0, lisp_enable_theme);
  /* lisp_c_define_gsubr("disable-theme",           0, 1, 0,
   * lisp_disable_theme); */
  lisp_c_define_gsubr("custom-available-themes", 0, 0, 0,
                      lisp_custom_available_themes);
  lisp_c_define_gsubr("custom-enabled-themes", 0, 0, 0,
                      lisp_custom_enabled_themes);
}
