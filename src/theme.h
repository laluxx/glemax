#pragma once
#include "lisp.h"
#include "obsidian.h"
#include <stdbool.h>

// Face specification for a theme
typedef struct FaceSpec {
    char *face_name;
    Color fg;
    Color bg;
    bool has_fg;
    bool has_bg;
    bool bold;
    bool italic;
    bool underline;
    Color underline_color;
    bool strike_through;
    Color strike_through_color;
    bool box;
    Color box_color;
    bool has_underline_color;
    bool has_strike_through_color;
    bool has_box_color;
    int inherit_from;
    bool has_inherit;
    bool extend;
    bool has_extend;  // Track if extend was explicitly set
    uint32_t shader_id;
    bool has_shader;
    uint32_t shader_on_insert;
    bool has_shader_on_insert;
    uint32_t shader_on_delete;
    bool has_shader_on_delete;
    uint32_t shader_target;
    bool has_shader_target;
    float shader_params[4];
    bool has_shader_params;
    struct FaceSpec *next;
} FaceSpec;

// A theme is a collection of face specifications
typedef struct Theme {
    char *name;
    char *description;
    FaceSpec *face_specs;
    struct Theme *next;
} Theme;

typedef struct {
    Theme *themes;
    Lisp enabled_themes;  // List of currently enabled theme names
    Color base_bg;       // Background from default face of active theme
    Color base_fg;       // Foreground from default face of active theme
} ThemeCache;

extern ThemeCache *theme_cache;

void init_themes(void);
void free_themes(void);

Theme *get_theme(const char *name);
void register_theme(const char *name, const char *description);
/* void load_theme(const char *name, bool no_confirm, bool no_enable); */
bool load_theme(const char *name);
void enable_theme(const char *name);
/* void disable_theme(const char *name); */
bool disable_theme(const char *name);
void disable_all_themes(void);
/* Owned path of the file defining the theme NAME, or NULL. */
char *theme_file(const char *name);
/* Owned documentation string in a theme's file, or NULL. */
char *theme_file_description(const char *path);
/* Put the enabled themes' settings for the face NAME on top of it. */
void apply_themes_to_face(const char *name);

static inline bool color_equals(Color a, Color b) {
    return a.r == b.r && a.g == b.g && a.b == b.b && a.a == b.a;
}

/// Lisp


Lisp lisp_load_theme(Lisp name);
Lisp lisp_disable_theme(Lisp name);
Lisp lisp_custom_theme_set_faces_values(size_t argc, const Lisp *argv);


void init_theme_bindings(void);
