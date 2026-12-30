#include "faces.h"
#include "buffer.h"
#include "glemax.h"
#include "lisp.h"
#include "minibuf.h"
#include "theme.h"
#include "trace.h"
#include "wm.h"
#include "x11_colors.h"
#include <fontconfig/fontconfig.h>
#include <stdarg.h>

// TODO Make it dynamic without a limit in size.
#define DYNFACE_INIT_CAP 64

typedef struct {
  char *name;
  int id;
} DynFaceEntry;

static DynFaceEntry *dynface_table = NULL;
static size_t dynface_cap = 0;
static size_t dynface_count = 0;

static uint32_t dynface_hash(const char *s) {
  uint32_t h = 2166136261u;
  while (*s) {
    h ^= (uint8_t)*s++;
    h *= 16777619u;
  }
  return h;
}

static int dynface_lookup(const char *name) {
  if (!dynface_table || !dynface_cap)
    return -1;
  uint32_t h = dynface_hash(name);
  size_t i = h & (dynface_cap - 1);
  for (size_t probe = 0; probe < dynface_cap; probe++) {
    DynFaceEntry *e = &dynface_table[i];
    if (!e->name)
      return -1;
    if (strcmp(e->name, name) == 0)
      return e->id;
    i = (i + 1) & (dynface_cap - 1);
  }
  return -1;
}

static void dynface_insert_raw(DynFaceEntry *table, size_t cap, char *name,
                               int id) {
  uint32_t h = dynface_hash(name);
  size_t i = h & (cap - 1);
  while (table[i].name)
    i = (i + 1) & (cap - 1);
  table[i].name = name;
  table[i].id = id;
}

static bool dynface_grow(void) {
  size_t new_cap = dynface_cap ? dynface_cap * 2 : DYNFACE_INIT_CAP;
  DynFaceEntry *t = calloc(new_cap, sizeof *t);
  if (!t)
    return false;
  for (size_t i = 0; i < dynface_cap; i++)
    if (dynface_table[i].name)
      dynface_insert_raw(t, new_cap, dynface_table[i].name,
                         dynface_table[i].id);
  free(dynface_table);
  dynface_table = t;
  dynface_cap = new_cap;
  return true;
}

static bool dynface_register(const char *name, int id) {
  if (dynface_count + 1 > dynface_cap * 7 / 10)
    if (!dynface_grow())
      return false;
  char *key = strdup(name);
  if (!key)
    return false;
  dynface_insert_raw(dynface_table, dynface_cap, key, id);
  dynface_count++;
  return true;
}

static void dynface_free_all(void) {
  for (size_t i = 0; i < dynface_cap; i++)
    free(dynface_table[i].name);
  free(dynface_table);
  dynface_table = NULL;
  dynface_cap = dynface_count = 0;
}

/// Font registry

static void
batch_destroy_font(Font *font); // defined below, with the batch font path

static FontRegistryEntry *font_registry_head = NULL;

// Global default font spec — may be updated by (set-face-attribute 'default …)
char *g_default_family = NULL; // set during init_faces
int g_default_pixel_size = 22; // pixel size, not 1/10 pt

// Convert Emacs :height (1/10 pt) → pixel size using a fixed 96 DPI assumption.
// Override this function if you have access to the real frame DPI.
int height_to_pixel_size(int height_10pt) {
  if (height_10pt <= 0)
    return g_default_pixel_size;
  // height_10pt is in units of 1/10 point.
  // pixels = (pt / 72) * dpi  →  ((height_10pt/10) / 72) * 96
  float pt = height_10pt / 10.0f;
  float px = (pt / 72.0f) * 96.0f;
  int pxi = (int)(px + 0.5f);
  return pxi > 0 ? pxi : 1;
}

// Look up an already-loaded font; NULL if not found.
static Font *font_registry_find(const char *family, int pixel_size, bool bold,
                                bool italic) {
  for (FontRegistryEntry *e = font_registry_head; e; e = e->next) {
    if (e->pixel_size == pixel_size && e->bold == bold && e->italic == italic &&
        strcmp(e->family, family) == 0)
      return e->font;
  }
  return NULL;
}

// Look up or load a font. Returns NULL only if fontconfig/FreeType fails.
Font *font_registry_get(const char *family, int pixel_size, bool bold,
                        bool italic) {

  if (!family) {
    fprintf(stderr, "font_registry_get: family is NULL\n");
    return NULL;
  }

  Font *existing = font_registry_find(family, pixel_size, bold, italic);
  if (existing)
    return existing;

  Font *font = fontconfig_load_font(family, pixel_size, bold, italic);
  if (!font) {
    // Fallback: try without bold/italic
    if (bold || italic) {
      font = fontconfig_load_font(family, pixel_size, false, false);
    }
    if (!font)
      return NULL;
  }

  FontRegistryEntry *entry = calloc(1, sizeof *entry);
  if (!entry) {
    destroy_font(font);
    return NULL;
  }
  entry->family = strdup(family);
  entry->pixel_size = pixel_size;
  entry->bold = bold;
  entry->italic = italic;
  entry->font = font;
  entry->next = font_registry_head;
  font_registry_head = entry;
  return font;
}

void font_registry_free_all(void) {
  FontRegistryEntry *e = font_registry_head;
  while (e) {
    FontRegistryEntry *next = e->next;
    if (batch_mode)
      batch_destroy_font(e->font);
    else
      destroy_font(e->font);
    free(e->family);
    free(e);
    e = next;
  }
  font_registry_head = NULL;
}

// ─── helpers
// ──────────────────────────────────────────────────────────────────

// Resolve the family/pixel_size that a face should use, falling back to the
// global defaults when the face has no explicit spec.
static void face_font_spec(const Face *face, const char **out_family,
                           int *out_pixel_size) {
  *out_family =
      (face->family && face->family[0]) ? face->family : g_default_family;
  *out_pixel_size = (face->height > 0) ? height_to_pixel_size(face->height)
                                       : g_default_pixel_size;
}

/// API

Font *get_face_font(Face *face) {
  TRACE_SCOPE(TRACE_FONT_LOOKUP);
  if (!face) {
    if (!g_default_family)
      return NULL; // init_faces not called yet
    return font_registry_get(g_default_family, g_default_pixel_size, false,
                             false);
  }

  // If the face has a pre-resolved font pointer, honour it.
  // (This is set by init_faces for the built-in bold/italic faces.)
  if (face->font)
    return face->font;

  const char *family;
  int pixel_size;
  face_font_spec(face, &family, &pixel_size);

  Font *f = font_registry_get(family, pixel_size, face->bold, face->italic);
  if (!f) {
    // Last resort: bare default
    f = font_registry_get(g_default_family, g_default_pixel_size, false, false);
  }
  return f;
}

static int scheme_integer_value(const char *name) {
  return lisp_get_int(name, 0);
}

int buffer_text_scale_amount(Buffer *buffer) {
  static Lisp local_symbol = 0;
  static Lisp wheel_symbol = 0;
  if (!local_symbol)
    lisp_cached_symbol(&local_symbol, "text-scale-mode-amount");
  if (!wheel_symbol)
    lisp_cached_symbol(&wheel_symbol, "text-scale-wheel-amount");

  int local = 0;
  Lisp value = buffer_local_value(local_symbol, buffer);
  if (lisp_is_integer(value))
    local = lisp_to_int(value);
  value = buffer_local_value(wheel_symbol, buffer);
  if (lisp_is_integer(value))
    local += lisp_to_int(value);

  int scale = local + scheme_integer_value("global-text-scale-mode-amount");
  if (scale < GLEMAX_TEXT_SCALE_MIN)
    scale = GLEMAX_TEXT_SCALE_MIN;
  if (scale > GLEMAX_TEXT_SCALE_MAX)
    scale = GLEMAX_TEXT_SCALE_MAX;
  return scale;
}

Font *get_face_font_at_scale(Face *face, int scale) {
  if (scale == 0)
    return get_face_font(face);
  static int header_line_id = -1;
  if (header_line_id < 0)
    header_line_id = face_id_from_name("header-line");
  if (face && face->height > 0 && face->id != FACE_DEFAULT &&
      face->id != header_line_id)
    return get_face_font(face);

  float step = lisp_get_float("text-scale-mode-step", 1.2f);
  if (!(step > 0.0f))
    step = 1.2f;
  const float factor = powf(step, (float)scale);
  if (!face) {
    if (!g_default_family)
      return NULL;
    int size = (int)lroundf((float)g_default_pixel_size * factor);
    return font_registry_get(g_default_family, size > 1 ? size : 1, false,
                             false);
  }

  const char *family;
  int pixel_size;
  face_font_spec(face, &family, &pixel_size);
  pixel_size = (int)lroundf((float)pixel_size * factor);
  if (pixel_size < 1)
    pixel_size = 1;
  return font_registry_get(family, pixel_size, face->bold, face->italic);
}

Font *get_buffer_face_font(Buffer *buffer, Face *face) {
  return get_face_font_at_scale(face, buffer_text_scale_amount(buffer));
}

void prepare_buffer_text_scale(Buffer *buffer) {
  if (batch_mode || !buffer || !face_cache)
    return;

  // Font creation is deliberately performed from the input command, before
  // the next frame is submitted.  This prevents a partially rendered frame
  // or a synchronous atlas upload from appearing in the middle of a zoom.
  int scale = buffer_text_scale_amount(buffer);
  float step = lisp_get_float("text-scale-mode-step", 1.2f);
  if (!(step > 0.0f))
    step = 1.2f;
  const float factor = powf(step, (float)scale);
  for (int i = 0; i < face_cache->count; i++) {
    Face *face = face_cache->faces[i];
    if (!face)
      continue;
    static int header_line_id = -1;
    if (header_line_id < 0)
      header_line_id = face_id_from_name("header-line");
    if (face->height > 0 && face->id != FACE_DEFAULT &&
        face->id != header_line_id)
      continue;
    const char *family;
    int pixel_size;
    face_font_spec(face, &family, &pixel_size);
    pixel_size = (int)lroundf((float)pixel_size * factor);
    if (pixel_size < 1)
      pixel_size = 1;
    (void)font_registry_get(family, pixel_size, face->bold, face->italic);
  }
}

// ─── batch (headless) fonts ──────────────────────────────────────────────────
// --batch must never touch the GPU.  obsidian's load_font() uploads the glyph
// atlas into a Vulkan texture at creation time, so under batch we build the
// same Font — identical metrics, same lazily-filled character table — but the
// atlas stays on the CPU and the texture handle stays null.  Nothing renders
// in batch mode, so nothing ever calls font_flush_updates(); obsidian's
// CPU-side rasterization path (font_get_character → load_glyph) keeps working
// for glyphs beyond the preloaded set.  Only its atlas-growth fallback would
// touch the GPU, and a 2048x2048 atlas holds ~7000 glyphs before that happens.

static FT_Library batch_ft = NULL;

// Insert a metrics-only Character without rasterizing a bitmap: batch never
// draws, it only measures.  Mirrors obsidian's hash layout (font.c's
// hash_codepoint) so its font_get_character() finds these directly instead of
// taking its FT_LOAD_RENDER path.
static void batch_cache_char_metrics(Font *font, uint32_t cp) {
  if (!font->face || !FT_Get_Char_Index(font->face, cp))
    return;
  if (FT_Load_Char(font->face, cp, FT_LOAD_DEFAULT))
    return;
  FT_GlyphSlot g = font->face->glyph;

  CharNode *node = malloc(sizeof(CharNode));
  if (!node)
    return;
  node->codepoint = cp;
  node->character.glyph_index = g->glyph_index;
  node->character.ax = g->advance.x >> 6;
  node->character.ay = g->advance.y >> 6;
  node->character.bw = g->metrics.width >> 6;
  node->character.bh = g->metrics.height >> 6;
  node->character.bl = g->metrics.horiBearingX >> 6;
  node->character.bt = g->metrics.horiBearingY >> 6;
  node->character.tx = 0;
  node->character.ty = 0;
  unsigned int hash = (cp * 2654435761u) % FONT_HASH_SIZE;
  node->next = font->char_table[hash];
  font->char_table[hash] = node;
}

static Font *batch_load_font(const char *file, int size) {
  if (!batch_ft && FT_Init_FreeType(&batch_ft))
    return NULL;

  FT_Face face;
  if (FT_New_Face(batch_ft, file, 0, &face))
    return NULL;
  FT_Set_Pixel_Sizes(face, 0, size);

  Font *font = calloc(1, sizeof(Font));
  if (!font) {
    FT_Done_Face(face);
    return NULL;
  }

  // Same field setup as obsidian's create_font_internal().
  font->face = face;
  font->ascent = face->size->metrics.ascender >> 6;
  font->descent = -(face->size->metrics.descender >> 6);
  font->width = 2048;
  font->height = 2048;
  font->display_size = size;

  if (face->underline_position && face->underline_thickness) {
    font->underline_position =
        -(face->underline_position * size) / (float)face->units_per_EM;
    if (font->underline_position < 0)
      font->underline_position = -font->underline_position;
    font->underline_thickness =
        (face->underline_thickness * size) / (float)face->units_per_EM;
    if (font->underline_thickness < 1.0f)
      font->underline_thickness = 1.0f;
  }

  font->atlas_buffer = calloc((size_t)font->width * font->height * 4, 1);
  if (!font->atlas_buffer) {
    free(font);
    FT_Done_Face(face);
    return NULL;
  }

  // Pre-populate ASCII and the common Unicode set with metrics only —
  // obsidian's create_font_internal() preloads the same set by rendering
  // every glyph into the atlas, which batch neither needs nor can do.
  for (uint32_t cp = 32; cp < 127; cp++)
    batch_cache_char_metrics(font, cp);
  static const uint32_t common[] = {
      0xFFFD, 0x2013, 0x2014, 0x2018, 0x2019, 0x201C, 0x201D, 0x2026,
  };
  for (size_t i = 0; i < sizeof(common) / sizeof(common[0]); i++)
    batch_cache_char_metrics(font, common[i]);

  return font;
}

static void batch_destroy_font(Font *font) {
  if (!font)
    return;
  font_clear_fallbacks(font);
  for (int i = 0; i < FONT_HASH_SIZE; i++) {
    CharNode *node = font->char_table[i];
    while (node) {
      CharNode *next = node->next;
      free(node);
      node = next;
    }
  }
  free(font->atlas_buffer);
  if (font->face)
    FT_Done_Face(font->face);
  free(font);
}

Font *fontconfig_load_font(const char *family, int size, bool bold,
                           bool italic) {
  FcPattern *pattern = FcPatternCreate();
  FcPatternAddString(pattern, FC_FAMILY, (const FcChar8 *)family);
  FcPatternAddDouble(pattern, FC_SIZE, (double)size);
  FcPatternAddInteger(pattern, FC_WEIGHT,
                      bold ? FC_WEIGHT_BOLD : FC_WEIGHT_REGULAR);
  FcPatternAddInteger(pattern, FC_SLANT,
                      italic ? FC_SLANT_ITALIC : FC_SLANT_ROMAN);

  FcConfigSubstitute(NULL, pattern, FcMatchPattern);
  FcDefaultSubstitute(pattern);

  FcResult result;
  FcPattern *match = FcFontMatch(NULL, pattern, &result);
  FcPatternDestroy(pattern);

  if (!match) {
    fprintf(stderr, "fontconfig: no match for '%s'\n", family);
    return NULL;
  }

  FcChar8 *file = NULL;
  if (FcPatternGetString(match, FC_FILE, 0, &file) != FcResultMatch) {
    FcPatternDestroy(match);
    return NULL;
  }

  Font *font = batch_mode ? batch_load_font((const char *)file, size)
                          : load_font((const char *)file, size);
  FcPatternDestroy(match);
  return font;
}

// Face name table (built-in names only)
static struct {
  const char *name;
  int id;
} face_names[] = {
    {"default", FACE_DEFAULT},
    {"mode-line", FACE_MODE_LINE},
    {"mode-line-active", FACE_MODE_LINE_ACTIVE},
    {"mode-line-inactive", FACE_MODE_LINE_INACTIVE},
    {"window-divider", FACE_WINDOW_DIVIDER},
    {"fringe", FACE_FRINGE},
    {"cursor", FACE_CURSOR},
    {"bold", FACE_BOLD},
    {"italic", FACE_ITALIC},
    {"bold-italic", FACE_BOLD_ITALIC},
    {"visible-mark", FACE_VISIBLE_MARK},
    {"error", FACE_ERROR},
    {"success", FACE_SUCCESS},
    {"warning", FACE_WARNING},
    {"font-lock-bracket-face", FACE_FONT_LOCK_BRACKET},
    {"font-lock-builtin-face", FACE_FONT_LOCK_BUILTIN},
    {"font-lock-comment-delimiter-face", FACE_FONT_LOCK_COMMENT_DELIMITER},
    {"font-lock-comment-face", FACE_FONT_LOCK_COMMENT},
    {"font-lock-constant-face", FACE_FONT_LOCK_CONSTANT},
    {"font-lock-delimiter-face", FACE_FONT_LOCK_DELIMITER},
    {"font-lock-doc-face", FACE_FONT_LOCK_DOC},
    {"font-lock-doc-markup-face", FACE_FONT_LOCK_DOC_MARKUP},
    {"font-lock-escape-face", FACE_FONT_LOCK_ESCAPE},
    {"font-lock-function-call-face", FACE_FONT_LOCK_FUNCTION_CALL},
    {"font-lock-function-name-face", FACE_FONT_LOCK_FUNCTION_NAME},
    {"font-lock-keyword-face", FACE_FONT_LOCK_KEYWORD},
    {"font-lock-misc-punctuation-face", FACE_FONT_LOCK_MISC_PUNCTUATION},
    {"font-lock-negation-char-face", FACE_FONT_LOCK_NEGATION_CHAR},
    {"font-lock-number-face", FACE_FONT_LOCK_NUMBER},
    {"font-lock-operator-face", FACE_FONT_LOCK_OPERATOR},
    {"font-lock-preprocessor-face", FACE_FONT_LOCK_PREPROCESSOR},
    {"font-lock-property-name-face", FACE_FONT_LOCK_PROPERTY_NAME},
    {"font-lock-property-use-face", FACE_FONT_LOCK_PROPERTY_USE},
    {"font-lock-punctuation-face", FACE_FONT_LOCK_PUNCTUATION},
    {"font-lock-regexp-face", FACE_FONT_LOCK_REGEXP},
    {"font-lock-regexp-grouping-backslash",
     FACE_FONT_LOCK_REGEXP_GROUPING_BACKSLASH},
    {"font-lock-regexp-grouping-construct",
     FACE_FONT_LOCK_REGEXP_GROUPING_CONSTRUCT},
    {"font-lock-string-face", FACE_FONT_LOCK_STRING},
    {"font-lock-type-face", FACE_FONT_LOCK_TYPE},
    {"font-lock-variable-name-face", FACE_FONT_LOCK_VARIABLE_NAME},
    {"font-lock-variable-use-face", FACE_FONT_LOCK_VARIABLE_USE},
    {"font-lock-warning-face", FACE_FONT_LOCK_WARNING},
    {"minibuffer-prompt", FACE_MINIBUFFER_PROMPT},
    {"underline", FACE_UNDERLINE},
    {"strike-through", FACE_STRIKE_THROUGH},
    {"box", FACE_BOX},
    {"region", FACE_REGION},
    {"shadow", FACE_SHADOW},
    {"highlight", FACE_HIGHLIGHT},
    {"show-paren-match", FACE_SHOW_PAREN_MATCH},
    {"show-paren-match-expression", FACE_SHOW_PAREN_MATCH_EXPRESSION},
    {"show-paren-mismatch", FACE_SHOW_PAREN_MISMATCH},
    {"help-key-binding", FACE_HELP_KEY_BINDING},
    {"completions-highlight", FACE_COMPLETIONS_HIGHLIGHT},
    {"completions-annotations", FACE_COMPLETIONS_ANNOTATIONS},
    {"completions-common-part", FACE_COMPLETIONS_COMMON_PART},
    {"completions-first-difference", FACE_COMPLETIONS_FIRST_DIFFERENCE},
    {"rainbow-delimiters-depth-1-face", FACE_RAINBOW_DELIMITERS_DEPTH_1},
    {"rainbow-delimiters-depth-2-face", FACE_RAINBOW_DELIMITERS_DEPTH_2},
    {"rainbow-delimiters-depth-3-face", FACE_RAINBOW_DELIMITERS_DEPTH_3},
    {"rainbow-delimiters-depth-4-face", FACE_RAINBOW_DELIMITERS_DEPTH_4},
    {"rainbow-delimiters-depth-5-face", FACE_RAINBOW_DELIMITERS_DEPTH_5},
    {"rainbow-delimiters-depth-6-face", FACE_RAINBOW_DELIMITERS_DEPTH_6},
    {"rainbow-delimiters-depth-7-face", FACE_RAINBOW_DELIMITERS_DEPTH_7},
    {"rainbow-delimiters-depth-8-face", FACE_RAINBOW_DELIMITERS_DEPTH_8},
    {"rainbow-delimiters-depth-9-face", FACE_RAINBOW_DELIMITERS_DEPTH_9},
    {"rainbow-delimiters-unmatched-face", FACE_RAINBOW_DELIMITERS_UNMATCHED},
    {"rainbow-delimiters-mismatched-face", FACE_RAINBOW_DELIMITERS_MISMATCHED},
    {"escape-glyph", FACE_ESCAPE_GLYPH},
    {"isearch", FACE_ISEARCH},
    {"isearch-fail", FACE_ISEARCH_FAIL},
    {"lazy-highlight", FACE_LAZY_HIGHLIGHT},
    {NULL, -1}};

FaceCache *face_cache = NULL;
static uint64_t g_face_render_generation = 1;

uint64_t face_render_generation(void) { return g_face_render_generation; }

void face_render_invalidate(void) {
  if (++g_face_render_generation == 0)
    g_face_render_generation = 1;
}

static Lisp lisp_face_names(void) {
  Lisp result = LISP_NIL;

  for (int i = 0; face_names[i].name; i++)
    result = lisp_cons(lisp_from_utf8_symbol(face_names[i].name), result);

  for (size_t i = 0; i < dynface_cap; i++) {
    if (dynface_table[i].name)
      result = lisp_cons(lisp_from_utf8_symbol(dynface_table[i].name), result);
  }

  return lisp_reverse(result);
}

static float linear_to_srgb(float value) {
  value = value < 0.0f ? 0.0f : value > 1.0f ? 1.0f : value;
  return value <= 0.0031308f ? value * 12.92f
                             : 1.055f * powf(value, 1.0f / 2.4f) - 0.055f;
}

static void color_to_hex(Color color, char out[10]) {
  int r = (int)(linear_to_srgb(color.r) * 255.0f + 0.5f);
  int g = (int)(linear_to_srgb(color.g) * 255.0f + 0.5f);
  int b = (int)(linear_to_srgb(color.b) * 255.0f + 0.5f);
  int a = (int)(color.a * 255.0f + 0.5f);
  if (a < 255)
    snprintf(out, 10, "#%02X%02X%02X%02X", r, g, b, a);
  else
    snprintf(out, 10, "#%02X%02X%02X", r, g, b);
}

static bool report_append(char **text, size_t *length, size_t *capacity,
                          const char *format, ...) {
  va_list args;
  va_start(args, format);
  va_list copy;
  va_copy(copy, args);
  int needed = vsnprintf(NULL, 0, format, copy);
  va_end(copy);
  if (needed < 0) {
    va_end(args);
    return false;
  }

  size_t required = *length + (size_t)needed + 1;
  if (required > *capacity) {
    size_t next = *capacity ? *capacity : 1024;
    while (next < required)
      next *= 2;
    char *grown = realloc(*text, next);
    if (!grown) {
      va_end(args);
      return false;
    }
    *text = grown;
    *capacity = next;
  }
  vsnprintf(*text + *length, *capacity - *length, format, args);
  *length += (size_t)needed;
  va_end(args);
  return true;
}

static void replace_buffer_text(Buffer *buffer, const char *text) {
  size_t old_length = rope_char_length(buffer->rope);
  clear_text_properties(buffer);
  if (old_length)
    buffer->rope = rope_delete_chars(buffer->rope, 0, old_length);
  if (text && *text)
    buffer->rope = rope_insert_chars(buffer->rope, 0, text, strlen(text));
  buffer->pt = 0;
  buffer->modified = false;
}

void describe_face(void) {
  Lisp candidates = lisp_face_names();
  char *name = read_from_minibuffer_with_completion_display(
      "Describe face: ", NULL, candidates, LISP_NIL,
      lisp_from_utf8_symbol("face-name-history"),
      MINIBUFFER_COMPLETION_FACE_PREVIEW);
  lisp_drop(&candidates);
  if (!name || !*name) {
    free(name);
    return;
  }

  Face *face = get_named_face(name);
  if (!face) {
    message("No face named %s", name);
    free(name);
    return;
  }

  char fg[10], bg[10];
  color_to_hex(face->fg, fg);
  color_to_hex(face->bg, bg);

  const char *weight = face->bold ? "bold" : "unspecified";
  const char *slant = face->italic ? "italic" : "unspecified";
  const char *foreground = face->fg_set ? fg : "unspecified";
  const char *background = face->bg_set ? bg : "unspecified";
  const char *family_value = face->family ? face->family : "unspecified";
  const char *height = face->height ? "specified" : "unspecified";

  char *report = NULL;
  size_t report_length = 0, report_capacity = 0;
  bool ok =
      report_append(&report, &report_length, &report_capacity,
                    "Face: %s (sample) (customize this face)\n\n"
                    "Documentation:\n%s\n\n"
                    "Defined in ‘faces.el’.\n\n",
                    name,
                    face_description(name) ? face_description(name)
                                           : "Face used for this purpose.");
  if (ok) {
    Buffer *buffer = get_buffer("*Face*");
    if (!buffer)
      buffer = buffer_create("*Face*");
    if (buffer) {
      replace_buffer_text(buffer, report);
      size_t sample_start = strlen("Face: ") + strlen(name) + 2;
      size_t sample_end = sample_start + strlen("sample");
      put_text_property(buffer, sample_start, sample_end,
                        lisp_from_utf8_symbol("face"), lisp_from_int(face->id));

      char details[4096];
      snprintf(details, sizeof(details),
               "           Family: %s\n"
               "          Foundry: unspecified\n"
               "            Width: unspecified\n"
               "           Height: %s\n"
               "           Weight: %s\n"
               "            Slant: %s\n"
               "       Foreground: %s\n"
               "DistantForeground: unspecified\n"
               "       Background: %s\n"
               "        Underline: %s\n"
               "         Overline: unspecified\n"
               "   Strike-through: %s\n"
               "              Box: %s\n"
               "          Inverse: unspecified\n"
               "          Stipple: unspecified\n"
               "             Font: unspecified\n"
               "          Fontset: unspecified\n"
               "           Extend: unspecified\n"
               "          Inherit: %s\n\n",
               family_value, height, weight, slant, foreground, background,
               face->underline ? "yes" : "unspecified",
               face->strike_through ? "yes" : "unspecified",
               face->box ? "yes" : "unspecified",
               face->inherit_from >= 0 ? "specified" : "unspecified");
      size_t details_start = rope_char_length(buffer->rope);
      buffer->rope = rope_insert_chars(buffer->rope, details_start, details,
                                       strlen(details));
      buffer->read_only = true;
      buffer->modified = false;
      if (!batch_mode) {
        Window *window = display_buffer(buffer);
        if (window)
          window->point = 0;
      }
    }
  }

  free(report);
  free(name);
}

static Face *create_face(int id) {
  Face *face = calloc(1, sizeof(Face));
  if (!face)
    return NULL;
  face->id = id;
  face->fg = (Color){0, 0, 0, 1};
  face->bg = (Color){1, 1, 1, 1};
  face->font = NULL; // resolved lazily via get_face_font()
  face->bold = false;
  face->italic = false;
  face->underline = false;
  face->strike_through = false;
  face->box = false;
  face->fg_set = false;
  face->bg_set = false;
  face->extend = false;
  face->inherit_from = -1;
  face->family = NULL;
  face->height = 0;
  face->description = NULL;
  face->underline_color = (Color){0, 0, 0, 1};
  face->strike_through_color = (Color){0, 0, 0, 1};
  face->box_color = (Color){0, 0, 0, 1};
  face->shader_target = OBS_FACE_SHADER_TARGET_FOREGROUND;
  return face;
}

void face_clear_attributes(Face *face) {
  face->fg_set = face->bg_set = false;
  face->bold = face->italic = false;
  face->underline = face->strike_through = face->box = false;
  face->extend = false;
  face->inherit_from = -1;
  face->shader_id = face->shader_on_insert = face->shader_on_delete = 0;
  face->shader_set = false;
  face->shader_on_insert_set = face->shader_on_delete_set = false;
  face->shader_target = OBS_FACE_SHADER_TARGET_FOREGROUND;
  face->shader_target_set = false;
  memset(face->shader_params, 0, sizeof(face->shader_params));
  face->shader_params_set = false;
  face->font = NULL; // resolved lazily by get_face_font()
}

void face_record_definition(Face *face) {
  if (!face->definition && !(face->definition = malloc(sizeof(Face))))
    return;
  Face *definition = face->definition;
  *definition = *face;
}

void face_restore_definition(Face *face) {
  if (!face->definition)
    return;
  Face kept = *face;
  *face = *kept.definition;
  face->definition = kept.definition;
  face->description = kept.description;
  face->family = kept.family;
  face->height = kept.height;
  face->next = kept.next;
  face->font = NULL; // resolved lazily by get_face_font()
}

/* Faces for text that several faces apply to, made on demand.  Their ids
 * follow those of the named faces, far enough away never to meet them. */
enum { MERGED_FACE_BASE = 1 << 20, MERGED_FACE_PARTS = 8 };

typedef struct MergedFace {
  int parts[MERGED_FACE_PARTS];
  int count;
  Face face;
} MergedFace;

static struct {
  MergedFace **items;
  int count, capacity;
} merged_faces;

/* Fill what FACE leaves unspecified from PART and the faces it inherits. */
static void merge_face(Face *face, Face *part) {
  bool extend = false;
  for (int depth = 0; part && part->id != FACE_DEFAULT && depth < 10; depth++) {
    extend = extend || part->extend;
    if (!face->fg_set && part->fg_set) {
      face->fg = part->fg;
      face->fg_set = true;
    }
    if (!face->bg_set && part->bg_set) {
      face->bg = part->bg;
      face->bg_set = true;
      face->extend = extend;
    }
    if (!face->underline && part->underline) {
      face->underline = true;
      face->underline_color = part->underline_color;
    }
    if (!face->strike_through && part->strike_through) {
      face->strike_through = true;
      face->strike_through_color = part->strike_through_color;
    }
    if (!face->box && part->box) {
      face->box = true;
      face->box_color = part->box_color;
    }
    face->bold = face->bold || part->bold;
    face->italic = face->italic || part->italic;
    if (!face->family)
      face->family = part->family;
    if (!face->height)
      face->height = part->height;
#define MERGE_SHADER(field)                                                    \
  if (!face->field##_set && part->field##_set) {                               \
    face->field = part->field;                                                 \
    face->field##_set = true;                                                  \
  }
    if (!face->shader_set && part->shader_set) {
      face->shader_id = part->shader_id;
      face->shader_set = true;
    }
    MERGE_SHADER(shader_on_insert)
    MERGE_SHADER(shader_on_delete)
    MERGE_SHADER(shader_target)
#undef MERGE_SHADER
    if (!face->shader_params_set && part->shader_params_set) {
      memcpy(face->shader_params, part->shader_params,
             sizeof(face->shader_params));
      face->shader_params_set = true;
    }
    part = part->inherit_from >= 0 ? get_face(part->inherit_from) : NULL;
  }
}

static void resolve_merged_face(MergedFace *merged) {
  const Face *base = get_face(FACE_DEFAULT);
  Face *face = &merged->face;
  int id = face->id;
  *face = (Face){.id = id, .inherit_from = -1, .fg = base->fg, .bg = base->bg};
  for (int i = 0; i < merged->count; i++)
    merge_face(face, get_face(merged->parts[i]));
  if (!face->shader_set)
    face->shader_id = base->shader_id;
  if (!face->shader_on_insert_set)
    face->shader_on_insert = base->shader_on_insert;
  if (!face->shader_on_delete_set)
    face->shader_on_delete = base->shader_on_delete;
  if (!face->shader_target_set)
    face->shader_target = base->shader_target;
  if (!face->shader_params_set)
    memcpy(face->shader_params, base->shader_params,
           sizeof(face->shader_params));
}

int merged_face_id(const int *ids, int count) {
  if (count == 1)
    return ids[0];
  if (count > MERGED_FACE_PARTS)
    count = MERGED_FACE_PARTS;
  for (int i = 0; i < merged_faces.count; i++) {
    MergedFace *merged = merged_faces.items[i];
    if (merged->count == count &&
        memcmp(merged->parts, ids, (size_t)count * sizeof(*ids)) == 0)
      return merged->face.id;
  }
  if (merged_faces.count == merged_faces.capacity) {
    int capacity = merged_faces.capacity ? merged_faces.capacity * 2 : 32;
    MergedFace **items = realloc(merged_faces.items,
                                 (size_t)capacity * sizeof(*items));
    if (!items)
      return ids[0];
    merged_faces.items = items;
    merged_faces.capacity = capacity;
  }
  MergedFace *merged = calloc(1, sizeof(*merged));
  if (!merged)
    return ids[0];
  memcpy(merged->parts, ids, (size_t)count * sizeof(*ids));
  merged->count = count;
  merged->face.id = MERGED_FACE_BASE + merged_faces.count;
  resolve_merged_face(merged);
  merged_faces.items[merged_faces.count++] = merged;
  return merged->face.id;
}

void resolve_face_inheritance(void) {
  if (!face_cache)
    return;
  Face *default_face = get_face(FACE_DEFAULT);
  if (!default_face)
    return;

  for (int i = 0; i < face_cache->count; i++) {
    Face *face = face_cache->faces[i];
    if (!face || face->id == FACE_DEFAULT)
      continue;

    const int MAX_DEPTH = 10;

    if (!face->fg_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->fg_set && iface->inherit_from >= 0 && depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      face->fg = (iface && iface->fg_set) ? iface->fg : default_face->fg;
    }

    if (!face->bg_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->bg_set && iface->inherit_from >= 0 && depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      face->bg = (iface && iface->bg_set) ? iface->bg : default_face->bg;
    }

    if (face->underline && face->underline_color.r == 0 &&
        face->underline_color.g == 0 && face->underline_color.b == 0)
      face->underline_color = face->fg;

    if (face->strike_through && face->strike_through_color.r == 0 &&
        face->strike_through_color.g == 0 && face->strike_through_color.b == 0)
      face->strike_through_color = face->fg;

    if (face->box && face->box_color.r == 0 && face->box_color.g == 0 &&
        face->box_color.b == 0)
      face->box_color = face->fg;

    if (!face->shader_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->shader_set && iface->inherit_from >= 0 &&
             depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      face->shader_id = (iface && iface->shader_set) ? iface->shader_id
                                                     : default_face->shader_id;
    }
    if (!face->shader_on_insert_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->shader_on_insert_set && iface->inherit_from >= 0 &&
             depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      face->shader_on_insert = (iface && iface->shader_on_insert_set)
                                   ? iface->shader_on_insert
                                   : default_face->shader_on_insert;
    }
    if (!face->shader_on_delete_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->shader_on_delete_set && iface->inherit_from >= 0 &&
             depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      face->shader_on_delete = (iface && iface->shader_on_delete_set)
                                   ? iface->shader_on_delete
                                   : default_face->shader_on_delete;
    }
    if (!face->shader_target_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->shader_target_set && iface->inherit_from >= 0 &&
             depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      face->shader_target = (iface && iface->shader_target_set)
                                ? iface->shader_target
                                : default_face->shader_target;
    }
    if (!face->shader_params_set) {
      Face *iface = face;
      int depth = 0;
      while (!iface->shader_params_set && iface->inherit_from >= 0 &&
             depth < MAX_DEPTH) {
        iface = get_face(iface->inherit_from);
        if (!iface)
          break;
        depth++;
      }
      if (iface && iface->shader_params_set)
        memcpy(face->shader_params, iface->shader_params,
               sizeof(face->shader_params));
      else
        memcpy(face->shader_params, default_face->shader_params,
               sizeof(face->shader_params));
    }
  }
  for (int i = 0; i < merged_faces.count; i++)
    resolve_merged_face(merged_faces.items[i]);
  if (++g_face_render_generation == 0)
    g_face_render_generation = 1;
}

// Bootstraps the global default family/size, seeds the font registry with the
// regular face only (all other variants loaded on first use), then creates
// every built-in face without pre-loading any font variant.
void init_faces(void) {
  if (face_cache)
    return;

  // Establish global default font spec
  g_default_family = strdup("Adwaita Mono");
  g_default_pixel_size = 22;

  // Warm up the registry for the regular variant only.
  // All other (bold, italic, bold+italic) variants are loaded on first use.
  Font *default_font =
      font_registry_get(g_default_family, g_default_pixel_size, false, false);
  if (!default_font) {
    fprintf(stderr, "Failed to load default font '%s'\n", g_default_family);
    return;
  }

  face_cache = calloc(1, sizeof(FaceCache));
  face_cache->size = FACE_BUILTIN_COUNT;
  face_cache->count = 0;
  face_cache->faces = calloc(face_cache->size, sizeof(Face *));

  for (int i = 0; i < FACE_BUILTIN_COUNT; i++) {
    Face *face = create_face(i);

    // NOTE: face->font stays NULL for almost all faces.
    //       get_face_font() resolves lazily via the registry.
    //       We only set face->font explicitly for faces where we KNOW
    //       they need a different variant (bold/italic) so that the
    //       variant is requested the first time the face is rendered.
    //       Even that lookup is still lazy inside font_registry_get().

    switch (i) {
    case FACE_DEFAULT:
      face->fg = parse_color("black");
      face->bg = parse_color("white");
      face->fg_set = face->bg_set = true;
      break;

    // ── font variant faces ────────────────────────────────────────────
    // We mark bold/italic here; get_face_font() will pick the right
    // variant from the registry on first use.
    case FACE_BOLD:
      face->bold = true;
      break;
    case FACE_ITALIC:
      face->italic = true;
      break;
    case FACE_BOLD_ITALIC:
      face->bold = face->italic = true;
      break;

    // ── mode line ─────────────────────────────────────────────────────
    case FACE_MODE_LINE:
    case FACE_MODE_LINE_ACTIVE:
      face->fg = parse_color("black");
      face->bg = parse_color("grey75");
      face->fg_set = face->bg_set = true;
      face->box = true;
      break;
    case FACE_MODE_LINE_INACTIVE:
      face->fg = parse_color("grey20");
      face->bg = parse_color("grey90");
      face->fg_set = face->bg_set = true;
      face->box = true;
      face->box_color = parse_color("grey75");
      break;
    case FACE_CURSOR:
      face->bg = parse_color("black");
      face->bg_set = true;
      face->fg = parse_color("white");
      face->fg_set = true;
      break;
    case FACE_VISIBLE_MARK:
      face->bg = parse_color("grey80");
      face->bg_set = true;
      break;
    case FACE_FRINGE:
      face->fg = parse_color("black");
      face->fg_set = true;
      face->bg = parse_color("grey95");
      face->bg_set = true;
      break;
    case FACE_WINDOW_DIVIDER:
      face->bg = parse_color("black");
      face->bg_set = true;
      break;

    case FACE_ERROR:
      face->fg = parse_color("red1");
      face->fg_set = true;
      face->bold = true;
      break;
    case FACE_SUCCESS:
      face->fg = parse_color("ForestGreen");
      face->fg_set = true;
      face->bold = true;
      break;
    case FACE_WARNING:
      face->fg = parse_color("DarkOrange");
      face->fg_set = true;
      face->bold = true;
      break;

    // ── font-lock ─────────────────────────────────────────────────────
    case FACE_FONT_LOCK_BRACKET:
      face->inherit_from = FACE_FONT_LOCK_PUNCTUATION;
      break;
    case FACE_FONT_LOCK_BUILTIN:
      face->fg = parse_color("dark slate blue");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_COMMENT_DELIMITER:
      face->inherit_from = FACE_FONT_LOCK_COMMENT;
      break;
    case FACE_FONT_LOCK_COMMENT:
      face->fg = parse_color("firebrick");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_CONSTANT:
      face->fg = parse_color("dark cyan");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_DELIMITER:
      face->inherit_from = FACE_FONT_LOCK_PUNCTUATION;
      break;
    case FACE_FONT_LOCK_DOC:
      face->inherit_from = FACE_FONT_LOCK_STRING;
      break;
    case FACE_FONT_LOCK_DOC_MARKUP:
      face->inherit_from = FACE_FONT_LOCK_CONSTANT;
      break;
    case FACE_FONT_LOCK_ESCAPE:
      face->inherit_from = FACE_FONT_LOCK_REGEXP_GROUPING_BACKSLASH;
      break;
    case FACE_FONT_LOCK_FUNCTION_CALL:
      face->inherit_from = FACE_FONT_LOCK_FUNCTION_NAME;
      break;
    case FACE_FONT_LOCK_FUNCTION_NAME:
      face->fg = parse_color("blue1");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_KEYWORD:
      face->fg = parse_color("purple");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_MISC_PUNCTUATION:
      face->inherit_from = FACE_FONT_LOCK_PUNCTUATION;
      break;
    case FACE_FONT_LOCK_PREPROCESSOR:
      face->inherit_from = FACE_FONT_LOCK_BUILTIN;
      break;
    case FACE_FONT_LOCK_PROPERTY_NAME:
      face->inherit_from = FACE_FONT_LOCK_VARIABLE_NAME;
      break;
    case FACE_FONT_LOCK_PROPERTY_USE:
      face->inherit_from = FACE_FONT_LOCK_PROPERTY_NAME;
      break;
    case FACE_FONT_LOCK_REGEXP:
      face->inherit_from = FACE_FONT_LOCK_STRING;
      break;
    case FACE_FONT_LOCK_REGEXP_GROUPING_BACKSLASH:
      face->bold = true;
      break;
    case FACE_FONT_LOCK_REGEXP_GROUPING_CONSTRUCT:
      face->bold = true;
      break;
    case FACE_FONT_LOCK_STRING:
      face->fg = parse_color("VioletRed4");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_TYPE:
      face->fg = parse_color("ForestGreen");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_VARIABLE_NAME:
      face->fg = parse_color("sienna");
      face->fg_set = true;
      break;
    case FACE_FONT_LOCK_VARIABLE_USE:
      face->inherit_from = FACE_FONT_LOCK_VARIABLE_NAME;
      break;
    case FACE_FONT_LOCK_WARNING:
      face->inherit_from = FACE_ERROR;
      break;

    case FACE_MINIBUFFER_PROMPT:
      face->fg = parse_color("medium blue");
      face->fg_set = true;
      break;
    case FACE_UNDERLINE:
      face->underline = true;
      break;
    case FACE_STRIKE_THROUGH:
      face->strike_through = true;
      break;
    case FACE_BOX:
      face->box = true;
      break;
    case FACE_REGION:
      face->bg = parse_color("LightGoldenrod2");
      face->bg_set = true;
      face->extend = true;
      break;
    case FACE_SHADOW:
      face->fg = parse_color("grey50");
      face->fg_set = true;
      break;
    case FACE_HIGHLIGHT:
      face->bg = parse_color("DarkSeaGreen2");
      face->bg_set = true;
      break;
    case FACE_SHOW_PAREN_MATCH:
      face->inherit_from = FACE_HIGHLIGHT;
      face->bold = true;
      break;
    case FACE_SHOW_PAREN_MATCH_EXPRESSION:
      face->inherit_from = FACE_SHOW_PAREN_MATCH;
      break;
    case FACE_SHOW_PAREN_MISMATCH:
      face->inherit_from = FACE_ERROR;
      face->bold = true;
      break;
    case FACE_HELP_KEY_BINDING:
      face->fg = parse_color("DarkBlue");
      face->fg_set = true;
      face->bg = parse_color("grey96");
      face->bg_set = true;
      face->box = true;
      face->box_color = parse_color("grey80");
      break;
    case FACE_COMPLETIONS_HIGHLIGHT:
      face->inherit_from = FACE_HIGHLIGHT;
      break;
    case FACE_COMPLETIONS_ANNOTATIONS:
      face->inherit_from = FACE_SHADOW;
      face->italic = true;
      break;
    case FACE_COMPLETIONS_COMMON_PART:
      face->fg = parse_color("blue3");
      face->fg_set = true;
      break;
    case FACE_COMPLETIONS_FIRST_DIFFERENCE:
      face->bold = true;
      break;

    case FACE_RAINBOW_DELIMITERS_DEPTH_1:
      face->fg = parse_color("#707183");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_2:
      face->fg = parse_color("#7388d6");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_3:
      face->fg = parse_color("#909183");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_4:
      face->fg = parse_color("#709870");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_5:
      face->fg = parse_color("#907373");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_6:
      face->fg = parse_color("#6276ba");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_7:
      face->fg = parse_color("#858580");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_8:
      face->fg = parse_color("#80a880");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_DEPTH_9:
      face->fg = parse_color("#887070");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_UNMATCHED:
      face->fg = parse_color("#FF0000");
      face->fg_set = true;
      break;
    case FACE_RAINBOW_DELIMITERS_MISMATCHED:
      face->fg = parse_color("#BB0000");
      face->fg_set = true;
      break;

    case FACE_ESCAPE_GLYPH:
      face->fg = parse_color("brown");
      face->fg_set = true;
      break;
    case FACE_ISEARCH:
      face->fg = parse_color("LightSkyBlue1");
      face->fg_set = true;
      face->bg = parse_color("magenta3");
      face->bg_set = true;
      break;
    case FACE_ISEARCH_FAIL:
      face->bg = parse_color("RosyBrown1");
      face->bg_set = true;
      break;
    case FACE_LAZY_HIGHLIGHT:
      face->bg = parse_color("PaleTurquoise");
      face->bg_set = true;
      break;

    default:
      break;
    }

    face_record_definition(face);
    face_cache->faces[i] = face;
    face_cache->count++;
  }

  resolve_face_inheritance();
}

void free_faces(void) {
  if (!face_cache)
    return;
  for (int i = 0; i < face_cache->count; i++) {
    if (face_cache->faces[i]) {
      free(face_cache->faces[i]->family);
      free(face_cache->faces[i]->description);
      free(face_cache->faces[i]->definition);
      free(face_cache->faces[i]);
    }
  }
  free(face_cache->faces);
  free(face_cache);
  face_cache = NULL;
  for (int i = 0; i < merged_faces.count; i++)
    free(merged_faces.items[i]);
  free(merged_faces.items);
  memset(&merged_faces, 0, sizeof(merged_faces));

  free(g_default_family);
  g_default_family = NULL;

  dynface_free_all();
  font_registry_free_all();
  FcFini();
}

/// Accessors

Face *get_face(int id) {
  if (id >= MERGED_FACE_BASE && id - MERGED_FACE_BASE < merged_faces.count)
    return &merged_faces.items[id - MERGED_FACE_BASE]->face;
  if (!face_cache || id < 0 || id >= face_cache->count)
    return face_cache ? face_cache->faces[FACE_DEFAULT] : NULL;
  return face_cache->faces[id];
}

int face_id_from_name(const char *name) {
  for (int i = 0; face_names[i].name; i++)
    if (strcmp(name, face_names[i].name) == 0)
      return face_names[i].id;
  return dynface_lookup(name);
}

const char *face_description(const char *name) {
  Face *face = name ? get_named_face(name) : NULL;
  if (!face)
    return NULL;
  if (face->description)
    return face->description;

  switch (face->id) {
  case FACE_DEFAULT:
    return "The basic face used for ordinary text.";
  case FACE_BOLD:
    return "Basic bold face.";
  case FACE_ITALIC:
    return "Basic italic face.";
  case FACE_BOLD_ITALIC:
    return "Basic bold-italic face.";
  case FACE_ERROR:
    return "Face used for errors.";
  case FACE_WARNING:
    return "Face used for warnings.";
  case FACE_SUCCESS:
    return "Face used for successful results.";
  case FACE_CURSOR:
    return "Face used for the cursor.";
  case FACE_MODE_LINE:
    return "Face used for mode lines.";
  case FACE_MINIBUFFER_PROMPT:
    return "Face used for minibuffer prompts.";
  case FACE_SHADOW:
    return "Face used for less important text.";
  case FACE_HIGHLIGHT:
    return "Face used for highlighted text.";
  case FACE_SHOW_PAREN_MATCH:
    return "Face used for a matching paren.";
  case FACE_SHOW_PAREN_MATCH_EXPRESSION:
    return "Face used for a matching paren when highlighting the whole "
           "expression.";
  case FACE_SHOW_PAREN_MISMATCH:
    return "Face used for a mismatching paren.";
  default:
    return NULL;
  }
}

Face *get_named_face(const char *name) {
  int id = face_id_from_name(name);
  if (id < 0)
    return get_face(FACE_DEFAULT);
  return get_face(id);
}

int face_at_pos(Buffer *buf, size_t pos) {
  if (!buf)
    return FACE_DEFAULT;
  return get_text_property_face(buf, pos);
}

int register_dynamic_face(const char *name, int inherit_from) {
  int existing = face_id_from_name(name);
  if (existing >= 0)
    return existing;
  if (!face_cache)
    return -1;

  if (face_cache->count >= face_cache->size) {
    int new_size = face_cache->size + 64;
    Face **nf = realloc(face_cache->faces, new_size * sizeof(Face *));
    if (!nf)
      return -1;
    face_cache->faces = nf;
    face_cache->size = new_size;
  }

  int id = face_cache->count;
  Face *face = create_face(id);
  face->inherit_from = inherit_from;

  face_cache->faces[id] = face;
  face_cache->count++;

  if (!dynface_register(name, id)) {
    free(face->description);
    free(face);
    face_cache->faces[id] = NULL;
    face_cache->count--;
    return -1;
  }

  face_record_definition(face);
  resolve_face_inheritance();
  return id;
}

Color parse_color(const char *str) {
  if (!str || !str[0])
    return (Color){0, 0, 0, 1};

  if (str[0] == '#') {
    int r, g, b, a = 255;
    size_t len = strlen(str);
    if (len == 9)
      sscanf(str, "#%02x%02x%02x%02x", &r, &g, &b, &a);
    else if (len == 7)
      sscanf(str, "#%02x%02x%02x", &r, &g, &b);
    else
      return (Color){0, 0, 0, 1};

    float rf = r / 255.0f, gf = g / 255.0f, bf = b / 255.0f, af = a / 255.0f;
    rf = (rf <= 0.04045f) ? rf / 12.92f : powf((rf + 0.055f) / 1.055f, 2.4f);
    gf = (gf <= 0.04045f) ? gf / 12.92f : powf((gf + 0.055f) / 1.055f, 2.4f);
    bf = (bf <= 0.04045f) ? bf / 12.92f : powf((bf + 0.055f) / 1.055f, 2.4f);
    return (Color){rf, gf, bf, af};
  }

  const X11Color *x = lookup_x11_color(str);
  if (x)
    return (Color){x->r, x->g, x->b, 1.0f};

  return (Color){1, 0, 0, 1}; // red = error
}

/// Lisp

static char *lisp_to_c_string(Lisp s) {
  if (lisp_is_string(s))
    return lisp_to_locale_string(s);
  if (lisp_is_symbol(s))
    return lisp_to_locale_string(lisp_symbol_to_string(s));
  return NULL;
}

static Lisp lisp_make_face(Lisp name) {
  if (!lisp_is_string(name) && !lisp_is_symbol(name))
    lisp_wrong_type_arg("make-face", 1, name);
  char *n = lisp_to_c_string(name);
  int id = face_id_from_name(n);
  free(n);
  return id >= 0 ? LISP_T : LISP_NIL;
}

static Lisp lisp_set_face_foreground(Lisp name, Lisp color) {
  char *n = lisp_to_c_string(name);
  Face *face = get_named_face(n);
  free(n);
  if (face) {
    char *cs = lisp_to_locale_string(color);
    face->fg = parse_color(cs);
    face->fg_set = true;
    free(cs);
    resolve_face_inheritance();
    return LISP_T;
  }
  return LISP_NIL;
}

static Lisp lisp_set_face_background(Lisp name, Lisp color) {
  char *n = lisp_to_c_string(name);
  Face *face = get_named_face(n);
  free(n);
  if (face) {
    char *cs = lisp_to_locale_string(color);
    face->bg = parse_color(cs);
    face->bg_set = true;
    free(cs);
    resolve_face_inheritance();
    return LISP_T;
  }
  return LISP_NIL;
}

static Color color_to_srgb_string(Color c, char buf[22]) {
  float r = (c.r <= 0.0031308f) ? c.r * 12.92f
                                : 1.055f * powf(c.r, 1.f / 2.4f) - 0.055f;
  float g = (c.g <= 0.0031308f) ? c.g * 12.92f
                                : 1.055f * powf(c.g, 1.f / 2.4f) - 0.055f;
  float b = (c.b <= 0.0031308f) ? c.b * 12.92f
                                : 1.055f * powf(c.b, 1.f / 2.4f) - 0.055f;
  snprintf(buf, 22, "#%02x%02x%02x", (int)(r * 255 + 0.5f),
           (int)(g * 255 + 0.5f), (int)(b * 255 + 0.5f));
  return c;
}

static Lisp lisp_face_foreground(Lisp name) {
  char *n = lisp_to_c_string(name);
  Face *face = get_named_face(n);
  free(n);
  if (!face)
    return LISP_NIL;
  char buf[22];
  color_to_srgb_string(face->fg, buf);
  return lisp_from_locale_string(buf);
}

const char *face_name_from_id(int id) {
  for (size_t i = 0; face_names[i].name; i++)
    if (face_names[i].id == id)
      return face_names[i].name;
  for (size_t i = 0; i < dynface_cap; i++)
    if (dynface_table[i].name && dynface_table[i].id == id)
      return dynface_table[i].name;
  return NULL;
}

static Lisp lisp_face_background(Lisp name) {
  char *n = lisp_to_c_string(name);
  Face *face = get_named_face(n);
  free(n);
  if (!face)
    return LISP_NIL;
  char buf[22];
  color_to_srgb_string(face->bg, buf);
  return lisp_from_locale_string(buf);
}

/* For Lisp: there is one frame, and a face has all it inherits. */
static Lisp face_foreground(Lisp name, Lisp frame, Lisp inherit) {
  (void)frame;
  (void)inherit;
  return lisp_face_foreground(name);
}

static Lisp face_background(Lisp name, Lisp frame, Lisp inherit) {
  (void)frame;
  (void)inherit;
  return lisp_face_background(name);
}

static Lisp lisp_face_id_from_name(Lisp name) {
  char *n = lisp_to_c_string(name);
  if (!n)
    return lisp_from_int(-1);
  int id = face_id_from_name(n);
  free(n);
  return lisp_from_int(id);
}

static uint32_t face_shader_name_id(const char *name) {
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

static bool face_shader_id_from_lisp(Lisp value, uint32_t *out) {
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
    char *name = lisp_to_c_string(value);
    if (!name)
      return false;
    *out = face_shader_name_id(name);
    free(name);
    return true;
  }
  return false;
}

static bool face_shader_target_from_lisp(Lisp value, uint32_t *out) {
  if (lisp_is_symbol(value) || lisp_is_string(value)) {
    char *name = lisp_to_c_string(value);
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
  return false;
}

static Lisp face_shader_target_to_lisp(uint32_t target) {
  if (target == OBS_FACE_SHADER_TARGET_BACKGROUND)
    return lisp_from_utf8_symbol("background");
  if (target ==
      (OBS_FACE_SHADER_TARGET_FOREGROUND | OBS_FACE_SHADER_TARGET_BACKGROUND))
    return lisp_from_utf8_symbol("foreground-background");
  return lisp_from_utf8_symbol("foreground");
}

static bool face_shader_params_from_lisp(Lisp value, float out[4]) {
  for (int i = 0; i < 4; i++)
    out[i] = 0.0f;
  if (lisp_is_false(value))
    return true;

  size_t count = 0;
  Lisp item = value;
  while (lisp_is_pair(item) && count < 4) {
    Lisp number = lisp_car(item);
    if (!lisp_is_number(number))
      return false;
    out[count++] = (float)lisp_to_double(number);
    item = lisp_cdr(item);
  }
  return lisp_is_null(item) && count > 0;
}

static Lisp face_shader_params_to_lisp(const Face *face) {
  return lisp_list_4(lisp_from_double(face->shader_params[0]),
                     lisp_from_double(face->shader_params[1]),
                     lisp_from_double(face->shader_params[2]),
                     lisp_from_double(face->shader_params[3]));
}

static Lisp lisp_face_shader_id(Lisp name) {
  if (lisp_is_integer(name))
    return lisp_from_uint32((uint32_t)lisp_to_uint64(name));
  char *shader_name = lisp_to_c_string(name);
  if (!shader_name)
    lisp_wrong_type_arg("face-shader-id", 1, name);
  uint32_t id = face_shader_name_id(shader_name);
  free(shader_name);
  return lisp_from_uint32(id);
}

static Lisp lisp_face_shader(Lisp name) {
  char *face_name = lisp_to_c_string(name);
  Face *face = face_name ? get_named_face(face_name) : NULL;
  free(face_name);
  return face ? lisp_from_uint32(face->shader_id) : LISP_NIL;
}

static Lisp lisp_face_shader_on_insert(Lisp name) {
  char *face_name = lisp_to_c_string(name);
  Face *face = face_name ? get_named_face(face_name) : NULL;
  free(face_name);
  return face ? lisp_from_uint32(face->shader_on_insert) : LISP_NIL;
}

static Lisp lisp_face_shader_on_delete(Lisp name) {
  char *face_name = lisp_to_c_string(name);
  Face *face = face_name ? get_named_face(face_name) : NULL;
  free(face_name);
  return face ? lisp_from_uint32(face->shader_on_delete) : LISP_NIL;
}

static Lisp lisp_face_shader_target(Lisp name) {
  char *face_name = lisp_to_c_string(name);
  Face *face = face_name ? get_named_face(face_name) : NULL;
  free(face_name);
  return face ? face_shader_target_to_lisp(face->shader_target) : LISP_NIL;
}

static Lisp lisp_face_shader_params(Lisp name) {
  char *face_name = lisp_to_c_string(name);
  Face *face = face_name ? get_named_face(face_name) : NULL;
  free(face_name);
  return face ? face_shader_params_to_lisp(face) : LISP_NIL;
}

// ── set-face-attribute
// ────────────────────────────────────────────────────────
//
// (set-face-attribute FACE FRAME &rest PLIST)
//
// Supported attributes:
//   :foreground STRING
//   :background STRING
//   :family     STRING
//   :height     INTEGER          (1/10 pt, Emacs convention)
//   :weight     'bold | 'normal  (anything non-bold treated as normal)
//   :slant      'italic | 'normal
//   :underline  t | nil
//   :strike-through t | nil
//   :box        t | nil
//   :inherit    FACE-NAME
//   :shader     INTEGER, SYMBOL, STRING, or nil (0 disables)
//   :shader-on-insert SHADER-ID used for recently inserted glyphs
//   :shader-on-delete SHADER-ID used for transient deleted glyphs
//   :shader-target 'foreground | 'background | 'foreground-background
//   :shader-params LIST of up to four numbers
//
// FRAME is ignored (we have a single frame).
// Unknown attributes are silently skipped for forward compatibility.
// ─────────────────────────────────────────────────────────────────────────────

static char *extract_key(Lisp key) {
  if (lisp_is_keyword(key)) {
    char *raw = lisp_to_locale_string(
        lisp_symbol_to_string(lisp_keyword_to_symbol(key)));
    if (raw && raw[0] == ':') {
      char *stripped = strdup(raw + 1);
      free(raw);
      return stripped;
    }
    return raw;
  }
  if (lisp_is_symbol(key)) {
    char *raw = lisp_to_locale_string(lisp_symbol_to_string(key));
    if (raw && raw[0] == ':') {
      char *stripped = strdup(raw + 1);
      free(raw);
      return stripped;
    }
    return raw;
  }
  return NULL;
}

static Lisp lisp_face_attribute(Lisp name, Lisp attribute, Lisp frame,
                                Lisp inherit) {
  (void)frame;
  (void)inherit;
  char *face_name = lisp_to_c_string(name);
  char *key = extract_key(attribute);
  Face *face = face_name ? get_named_face(face_name) : NULL;
  Lisp result = lisp_from_utf8_symbol("unspecified");

  if (face && key) {
    if (strcmp(key, "height") == 0) {
      int height = face->height;
      if (height <= 0 && face->id == FACE_DEFAULT)
        height = (int)lroundf((float)g_default_pixel_size * 7.5f);
      result = lisp_from_int(height);
    } else if (strcmp(key, "family") == 0) {
      const char *family = face->family ? face->family : g_default_family;
      if (family)
        result = lisp_string(family);
    } else if (strcmp(key, "foreground") == 0) {
      result = lisp_face_foreground(name);
    } else if (strcmp(key, "background") == 0) {
      result = lisp_face_background(name);
    } else if (strcmp(key, "weight") == 0) {
      result = lisp_from_utf8_symbol(face->bold ? "bold" : "normal");
    } else if (strcmp(key, "slant") == 0) {
      result = lisp_from_utf8_symbol(face->italic ? "italic" : "normal");
    } else if (strcmp(key, "inherit") == 0 && face->inherit_from >= 0) {
      const char *parent = face_name_from_id(face->inherit_from);
      if (parent)
        result = lisp_from_utf8_symbol(parent);
    } else if (strcmp(key, "underline") == 0) {
      result = lisp_from_bool(face->underline);
    } else if (strcmp(key, "strike-through") == 0) {
      result = lisp_from_bool(face->strike_through);
    }
  }

  free(face_name);
  free(key);
  return result;
}

#include "frame.h"

static Lisp lisp_set_face_attribute(Lisp name, Lisp frame, Lisp rest) {
  (void)frame;

  char *face_name = lisp_to_c_string(name);
  if (!face_name)
    return LISP_NIL;

  int id = face_id_from_name(face_name);
  if (id < 0)
    id = register_dynamic_face(face_name, -1);
  free(face_name);
  if (id < 0)
    return LISP_NIL;

  Face *face = get_face(id);
  if (!face)
    return LISP_NIL;

  bool font_changed = false;

  Lisp pl = rest;
  while (lisp_is_pair(pl) && lisp_is_pair(lisp_cdr(pl))) {
    Lisp key = lisp_car(pl);
    Lisp val = lisp_cadr(pl);
    pl = lisp_cddr(pl);

    char *k = extract_key(key);
    if (!k)
      continue;

    if (strcmp(k, "foreground") == 0 && lisp_is_string(val)) {
      char *cs = lisp_to_locale_string(val);
      face->fg = parse_color(cs);
      face->fg_set = true;
      free(cs);

    } else if (strcmp(k, "background") == 0 && lisp_is_string(val)) {
      char *cs = lisp_to_locale_string(val);
      face->bg = parse_color(cs);
      face->bg_set = true;
      free(cs);

    } else if (strcmp(k, "family") == 0) {
      char *fam = lisp_to_c_string(val);
      if (fam) {
        free(face->family);
        if (strcmp(fam, "unspecified") == 0) {
          face->family = NULL;
        } else {
          face->family = strdup(fam);
          if (id == FACE_DEFAULT) {
            free(g_default_family);
            g_default_family = strdup(fam);
          }
        }
        free(fam);
        font_changed = true;
        face->font = NULL;
      }

    } else if (strcmp(k, "height") == 0 && lisp_is_number(val)) {
      int h;
      if (lisp_is_integer(val)) {
        h = lisp_to_int(val);
      } else {
        float factor = (float)lisp_to_double(val);
        Face *parent = get_face(face->inherit_from);
        int parent_height = parent && parent->height > 0
                                ? parent->height
                                : get_face(FACE_DEFAULT)->height;
        if (parent_height <= 0)
          parent_height = (int)lroundf((float)g_default_pixel_size * 7.5f);
        h = factor > 0.0f ? (int)lroundf((float)parent_height * factor) : 0;
      }
      face->height = h;
      if (id == FACE_DEFAULT && h > 0)
        g_default_pixel_size = height_to_pixel_size(h);
      font_changed = true;
      face->font = NULL;

    } else if (strcmp(k, "weight") == 0) {
      char *ws = lisp_to_c_string(val);
      if (ws) {
        bool new_bold =
            (strcmp(ws, "bold") == 0 || strcmp(ws, "extra-bold") == 0 ||
             strcmp(ws, "ultra-bold") == 0);
        if (face->bold != new_bold) {
          face->bold = new_bold;
          font_changed = true;
          face->font = NULL;
        }
        free(ws);
      }

    } else if (strcmp(k, "slant") == 0) {
      char *ss = lisp_to_c_string(val);
      if (ss) {
        bool new_italic =
            (strcmp(ss, "italic") == 0 || strcmp(ss, "oblique") == 0 ||
             strcmp(ss, "reverse-italic") == 0);
        if (face->italic != new_italic) {
          face->italic = new_italic;
          font_changed = true;
          face->font = NULL;
        }
        free(ss);
      }

    } else if (strcmp(k, "underline") == 0) {
      face->underline = lisp_is_true(val);

    } else if (strcmp(k, "strike-through") == 0) {
      face->strike_through = lisp_is_true(val);

    } else if (strcmp(k, "box") == 0) {
      face->box = lisp_is_true(val);

    } else if (strcmp(k, "shader") == 0) {
      uint32_t shader_id;
      if (face_shader_id_from_lisp(val, &shader_id)) {
        face->shader_id = shader_id;
        face->shader_set = true;
      }

    } else if (strcmp(k, "shader-on-insert") == 0) {
      uint32_t shader_id;
      if (face_shader_id_from_lisp(val, &shader_id)) {
        face->shader_on_insert = shader_id;
        face->shader_on_insert_set = true;
      }

    } else if (strcmp(k, "shader-on-delete") == 0) {
      uint32_t shader_id;
      if (face_shader_id_from_lisp(val, &shader_id)) {
        face->shader_on_delete = shader_id;
        face->shader_on_delete_set = true;
      }

    } else if (strcmp(k, "shader-target") == 0) {
      uint32_t target;
      if (face_shader_target_from_lisp(val, &target)) {
        face->shader_target = target;
        face->shader_target_set = true;
      }

    } else if (strcmp(k, "shader-params") == 0) {
      if (face_shader_params_from_lisp(val, face->shader_params))
        face->shader_params_set = true;

    } else if (strcmp(k, "inherit") == 0) {
      char *iname = lisp_to_c_string(val);
      if (iname) {
        face->inherit_from = face_id_from_name(iname);
        free(iname);
      }
    }

    free(k);
  }

  if (font_changed && id == FACE_DEFAULT) {
    // Clear font pointer on all faces so they re-resolve on next render
    for (int i = 0; i < face_cache->count; i++)
      if (face_cache->faces[i])
        face_cache->faces[i]->font = NULL;

    // Update frame metrics immediately
    if (selected_frame) {
      Font *new_font = get_face_font(get_face(FACE_DEFAULT));
      if (new_font) {
        selected_frame->line_height = new_font->ascent + new_font->descent;
        Character *space = font_get_character(new_font, ' ');
        if (space)
          selected_frame->column_width = space->ax;
      }
    }
  }

  resolve_face_inheritance();
  return LISP_UNSPECIFIED;
}

int anonymous_face(Lisp attributes) {
  /* Lists do not change, so the same one always means the same face. */
  static struct {
    Lisp attributes;
    int id;
  } known[128];
  size_t slot = ((uintptr_t)attributes >> 4) % (sizeof(known) / sizeof(*known));
  if (known[slot].attributes == attributes)
    return known[slot].id;
  char *name = lisp_write_to_string(attributes);
  int id = face_id_from_name(name);
  if (id < 0) {
    Lisp symbol = lisp_symbol(name);
    /* What it inherits comes first: a height can be relative to it. */
    for (int pass = 0; pass < 2; pass++)
      for (Lisp at = attributes;
           lisp_is_pair(at) && lisp_is_pair(lisp_cdr_borrowed(at));
           at = lisp_cdr_borrowed(lisp_cdr_borrowed(at))) {
        char *key = extract_key(lisp_car_borrowed(at));
        bool inherits = key && strcmp(key, "inherit") == 0;
        free(key);
        if (inherits != (pass == 0))
          continue;
        Lisp value = lisp_car_borrowed(lisp_cdr_borrowed(at));
        if (inherits && lisp_is_pair(value))
          value = lisp_car_borrowed(value);
        Lisp pair = lisp_list2(lisp_car_borrowed(at), value);
        Lisp done = lisp_set_face_attribute(symbol, LISP_NIL, pair);
        lisp_drop(&done);
        lisp_drop(&pair);
      }
    lisp_drop(&symbol);
    id = face_id_from_name(name);
    if (id < 0)
      id = FACE_DEFAULT;
  }
  free(name);
  if (known[slot].attributes)
    lisp_drop(&known[slot].attributes);
  known[slot].attributes = lisp_own(attributes);
  known[slot].id = id;
  return id;
}

/// defface

static Lisp defface_spec_to_plist(Lisp spec) {
  Lisp iter = spec;
  while (lisp_is_pair(iter)) {
    Lisp entry = lisp_car(iter);
    if (lisp_is_pair(entry)) {
      Lisp display = lisp_car(entry);
      Lisp rest = lisp_cdr(entry);
      // rest IS the plist: (:foreground "x" :background "y" ...)
      if (lisp_is_true(display) && lisp_is_pair(rest))
        return lisp_car(rest);
    }
    iter = lisp_cdr(iter);
  }
  return LISP_NIL;
}

static Lisp lisp_defface_impl(Lisp name, Lisp spec, Lisp docstring) {
  char *face_name = lisp_to_c_string(name);
  if (!face_name)
    return LISP_NIL;

  Lisp plist = defface_spec_to_plist(spec);

  int inherit_from = -1;
  bool has_fg = false, has_bg = false;
  bool bold = false, italic = false, underline = false, strike_through = false;
  bool extend = false;
  uint32_t shader_id = 0;
  bool has_shader = false, has_shader_params = false;
  uint32_t shader_on_insert = 0, shader_on_delete = 0, shader_target = 0;
  bool has_shader_on_insert = false, has_shader_on_delete = false;
  bool has_shader_target = false;
  float shader_params[4] = {0};
  Color fg = {0}, bg = {0};

  Lisp pl = plist;
  while (lisp_is_pair(pl) && lisp_is_pair(lisp_cdr(pl))) {
    Lisp key = lisp_car(pl);
    Lisp val = lisp_cadr(pl);
    pl = lisp_cddr(pl);

    char *k = extract_key(key);
    if (!k)
      continue;

    if (strcmp(k, "inherit") == 0) {
      char *iname = lisp_to_c_string(val);
      if (iname) {
        inherit_from = face_id_from_name(iname);
        free(iname);
      }
    } else if (strcmp(k, "foreground") == 0 && lisp_is_string(val)) {
      char *cs = lisp_to_locale_string(val);
      fg = parse_color(cs);
      has_fg = true;
      free(cs);
    } else if (strcmp(k, "background") == 0 && lisp_is_string(val)) {
      char *cs = lisp_to_locale_string(val);
      bg = parse_color(cs);
      has_bg = true;
      free(cs);
    } else if (strcmp(k, "weight") == 0) {
      char *ws = lisp_to_c_string(val);
      if (ws) {
        bold = strcmp(ws, "bold") == 0;
        free(ws);
      }
    } else if (strcmp(k, "slant") == 0) {
      char *ss = lisp_to_c_string(val);
      if (ss) {
        italic = strcmp(ss, "italic") == 0;
        free(ss);
      }
    } else if (strcmp(k, "underline") == 0) {
      underline = lisp_is_true(val);
    } else if (strcmp(k, "strike-through") == 0) {
      strike_through = lisp_is_true(val);
    } else if (strcmp(k, "extend") == 0) {
      extend = lisp_is_true(val);
    } else if (strcmp(k, "shader") == 0) {
      has_shader = face_shader_id_from_lisp(val, &shader_id);
    } else if (strcmp(k, "shader-on-insert") == 0) {
      has_shader_on_insert = face_shader_id_from_lisp(val, &shader_on_insert);
    } else if (strcmp(k, "shader-on-delete") == 0) {
      has_shader_on_delete = face_shader_id_from_lisp(val, &shader_on_delete);
    } else if (strcmp(k, "shader-target") == 0) {
      has_shader_target = face_shader_target_from_lisp(val, &shader_target);
    } else if (strcmp(k, "shader-params") == 0) {
      has_shader_params = face_shader_params_from_lisp(val, shader_params);
    }
    free(k);
  }

  int id = register_dynamic_face(face_name, inherit_from);
  if (id >= 0) {
    Face *face = get_face(id);
    if (face) {
      if (has_fg) {
        face->fg = fg;
        face->fg_set = true;
      }
      if (has_bg) {
        face->bg = bg;
        face->bg_set = true;
      }
      if (bold) {
        face->bold = true;
        face->font = NULL;
      }
      if (italic) {
        face->italic = true;
        face->font = NULL;
      }
      if (underline) {
        face->underline = true;
      }
      if (strike_through) {
        face->strike_through = true;
      }
      if (extend)
        face->extend = true;
      if (has_shader) {
        face->shader_id = shader_id;
        face->shader_set = true;
      }
      if (has_shader_on_insert) {
        face->shader_on_insert = shader_on_insert;
        face->shader_on_insert_set = true;
      }
      if (has_shader_on_delete) {
        face->shader_on_delete = shader_on_delete;
        face->shader_on_delete_set = true;
      }
      if (has_shader_target) {
        face->shader_target = shader_target;
        face->shader_target_set = true;
      }
      if (has_shader_params) {
        memcpy(face->shader_params, shader_params, sizeof(shader_params));
        face->shader_params_set = true;
      }
      if (lisp_is_string(docstring)) {
        free(face->description);
        face->description = lisp_to_locale_string(docstring);
      }
      face_record_definition(face);
      apply_themes_to_face(face_name);
      resolve_face_inheritance();
    }
  }

  free(face_name);
  return LISP_UNSPECIFIED;
}

/* FACE has no attributes, until it is defined again. */
static Lisp forget_face(Lisp name) {
  char *text = lisp_to_c_string(name);
  int id = text ? face_id_from_name(text) : -1;
  free(text);
  Face *face = id >= 0 ? get_face(id) : NULL;
  if (face) {
    face_clear_attributes(face);
    face_record_definition(face);
  }
  return lisp_own(LISP_NIL);
}

void init_face_bindings(void) {
  lisp_c_define_gsubr("face--forget", 1, 0, 0, forget_face);
  lisp_c_define_gsubr("make-face", 1, 0, 0, lisp_make_face);
  lisp_c_define_gsubr("set-face-foreground!", 2, 0, 0,
                      lisp_set_face_foreground);
  lisp_c_define_gsubr("set-face-background!", 2, 0, 0,
                      lisp_set_face_background);
  lisp_c_define_gsubr("face-foreground", 1, 2, 0, face_foreground);
  lisp_c_define_gsubr("face-background", 1, 2, 0, face_background);
  lisp_c_define_gsubr("face-id-from-name", 1, 0, 0, lisp_face_id_from_name);
  lisp_c_define_gsubr("face-names", 0, 0, 0, lisp_face_names);
  lisp_c_define_gsubr("face-shader-id", 1, 0, 0, lisp_face_shader_id);
  lisp_c_define_gsubr("face-shader", 1, 0, 0, lisp_face_shader);
  lisp_c_define_gsubr("face-shader-on-insert", 1, 0, 0,
                      lisp_face_shader_on_insert);
  lisp_c_define_gsubr("face-shader-on-delete", 1, 0, 0,
                      lisp_face_shader_on_delete);
  lisp_c_define_gsubr("face-shader-target", 1, 0, 0, lisp_face_shader_target);
  lisp_c_define_gsubr("face-shader-params", 1, 0, 0, lisp_face_shader_params);
  lisp_c_define_gsubr("face-attribute", 2, 2, 0, lisp_face_attribute);
  lisp_c_define_gsubr("%defface", 2, 1, 0, lisp_defface_impl);
  /* Migrated Scheme libraries use the public spelling directly. */
  lisp_c_define_gsubr("defface", 2, 1, 0, lisp_defface_impl);
  /* `defface` is also a language-level spelling in some Monad preludes;
   * keep an unambiguous host entry point for migrated editor modules. */
  lisp_c_define_gsubr("define-face", 2, 1, 0, lisp_defface_impl);
  // 2 required args (face, frame), rest = plist of attributes
  lisp_c_define_gsubr("set-face-attribute", 2, 0, 1, lisp_set_face_attribute);
}
