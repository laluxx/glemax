#pragma once
#include "obsidian.h"
#include <stdbool.h>
#include <stdint.h>

// Keep zoom within the range whose rasterized atlases are prepared before
// the first interactive frame.  This prevents a wheel/key burst from
// creating unbounded GPU font atlases during rendering.
#define GLEMAX_TEXT_SCALE_MIN (-8)
#define GLEMAX_TEXT_SCALE_MAX 8

typedef struct Buffer Buffer;
typedef enum {
  FACE_DEFAULT = 0,
  FACE_MODE_LINE,
  FACE_MODE_LINE_ACTIVE,
  FACE_MODE_LINE_INACTIVE,
  FACE_FRINGE,
  FACE_CURSOR,
  FACE_BORDER,
  FACE_WINDOW_DIVIDER,
  FACE_BOLD,
  FACE_ITALIC,
  FACE_BOLD_ITALIC,
  FACE_VISIBLE_MARK,
  FACE_ERROR,
  FACE_SUCCESS,
  FACE_WARNING,
  FACE_FONT_LOCK_BRACKET,
  FACE_FONT_LOCK_BUILTIN,
  FACE_FONT_LOCK_COMMENT_DELIMITER,
  FACE_FONT_LOCK_COMMENT,
  FACE_FONT_LOCK_CONSTANT,
  FACE_FONT_LOCK_DELIMITER,
  FACE_FONT_LOCK_DOC,
  FACE_FONT_LOCK_DOC_MARKUP,
  FACE_FONT_LOCK_ESCAPE,
  FACE_FONT_LOCK_FUNCTION_CALL,
  FACE_FONT_LOCK_FUNCTION_NAME,
  FACE_FONT_LOCK_KEYWORD,
  FACE_FONT_LOCK_MISC_PUNCTUATION,
  FACE_FONT_LOCK_NEGATION_CHAR,
  FACE_FONT_LOCK_NUMBER,
  FACE_FONT_LOCK_OPERATOR,
  FACE_FONT_LOCK_PREPROCESSOR,
  FACE_FONT_LOCK_PROPERTY_NAME,
  FACE_FONT_LOCK_PROPERTY_USE,
  FACE_FONT_LOCK_PUNCTUATION,
  FACE_FONT_LOCK_REGEXP,
  FACE_FONT_LOCK_REGEXP_GROUPING_BACKSLASH,
  FACE_FONT_LOCK_REGEXP_GROUPING_CONSTRUCT,
  FACE_FONT_LOCK_STRING,
  FACE_FONT_LOCK_TYPE,
  FACE_FONT_LOCK_VARIABLE_NAME,
  FACE_FONT_LOCK_VARIABLE_USE,
  FACE_FONT_LOCK_WARNING,
  FACE_MINIBUFFER_PROMPT,
  FACE_UNDERLINE,
  FACE_STRIKE_THROUGH,
  FACE_BOX,
  FACE_REGION,
  FACE_SHADOW,
  FACE_HIGHLIGHT,
  FACE_SHOW_PAREN_MATCH,
  FACE_SHOW_PAREN_MATCH_EXPRESSION,
  FACE_SHOW_PAREN_MISMATCH,
  FACE_HELP_KEY_BINDING,
  FACE_COMPLETIONS_HIGHLIGHT,
  FACE_COMPLETIONS_ANNOTATIONS,
  FACE_COMPLETIONS_COMMON_PART,
  FACE_COMPLETIONS_FIRST_DIFFERENCE,
  FACE_RAINBOW_DELIMITERS_DEPTH_1,
  FACE_RAINBOW_DELIMITERS_DEPTH_2,
  FACE_RAINBOW_DELIMITERS_DEPTH_3,
  FACE_RAINBOW_DELIMITERS_DEPTH_4,
  FACE_RAINBOW_DELIMITERS_DEPTH_5,
  FACE_RAINBOW_DELIMITERS_DEPTH_6,
  FACE_RAINBOW_DELIMITERS_DEPTH_7,
  FACE_RAINBOW_DELIMITERS_DEPTH_8,
  FACE_RAINBOW_DELIMITERS_DEPTH_9,
  FACE_RAINBOW_DELIMITERS_UNMATCHED,
  FACE_RAINBOW_DELIMITERS_MISMATCHED,
  FACE_ESCAPE_GLYPH,
  FACE_ISEARCH,
  FACE_ISEARCH_FAIL,
  FACE_LAZY_HIGHLIGHT,
  FACE_BUILTIN_COUNT,
} FaceId;

typedef struct Face {
  int id;
  Color fg;
  Color bg;
  Font *font; // Resolved font pointer (may be NULL = use default_font)
  bool bold;
  bool italic;
  bool underline;
  Color underline_color;
  bool strike_through;
  Color strike_through_color;
  bool box;
  Color box_color;
  bool fg_set;
  bool bg_set;
  bool extend;
  int inherit_from; // face ID to inherit from, -1 for none

  // Obsidian 2D shader contract.  shader_id 0 is the default path.
  uint32_t shader_id;
  bool shader_set;
  uint32_t shader_on_insert;
  bool shader_on_insert_set;
  uint32_t shader_on_delete;
  bool shader_on_delete_set;
  uint32_t shader_target;
  bool shader_target_set;
  float shader_params[4];
  bool shader_params_set;
  char *description; // Face documentation used by describe-face

  // Explicit font spec (set via set-face-attribute).
  // When family is non-NULL the face owns its own Font* rather than
  // sharing the global default variants.
  char *family; // heap-allocated, or NULL → use default family
  int height;   // in 1/10 pt (Emacs convention), 0 → use default

  // What defface (or the built-in table) says, before any theme.
  struct Face *definition;

  struct Face *next;
} Face;

typedef struct {
  Face **faces;
  int size;
  int count;
} FaceCache;

// ── Font registry
// ───────────────────────────────────────────────────────────── Lazily-loaded
// fonts keyed by (family, pixel_size, bold, italic). Shared across all faces;
// never freed until free_faces().
// ─────────────────────────────────────────────────────────────────────────────
typedef struct FontRegistryEntry {
  char *family;
  int pixel_size;
  bool bold;
  bool italic;
  Font *font;
  struct FontRegistryEntry *next;
} FontRegistryEntry;

// Global
extern FaceCache *face_cache;

/* Monotonic generation for render-plan invalidation when face geometry or
 * appearance semantics change. */
uint64_t face_render_generation(void);
void face_render_invalidate(void);

// ── Font registry API
// ───────────────────────────────────────────────────────── Look up or load a
// font.  All returned Font* are owned by the registry.
Font *font_registry_get(const char *family, int pixel_size, bool bold,
                        bool italic);
void font_registry_free_all(void);

// Return the pixel size that corresponds to an Emacs :height value (1/10 pt)
// given the current frame DPI.  Falls back to the default pixel size when
// height == 0.
int height_to_pixel_size(int height_10pt);

// ── Default font spec
// ───────────────────────────────────────────────────────── These are the
// family/size used for the DEFAULT face and as fallback for all faces that have
// no explicit :family / :height.  Updated by set-face-attribute on the 'default
// face.
extern char *g_default_family; // heap-allocated
extern int g_default_pixel_size;

// ── Core face API
// ─────────────────────────────────────────────────────────────
void init_faces(void);
void free_faces(void);
Face *get_face(int id);

// Return the font that should be used to render a character in `face`.
// Respects face->family / face->height and bold/italic attributes.
// Never returns NULL as long as at least one font could be loaded.
Font *get_face_font(Face *face);
// Resolve a face using the text scale active for BUFFER.  The global face
// itself remains unchanged, so scaling one buffer cannot resize another.
Font *get_buffer_face_font(Buffer *buffer, Face *face);
/* Render hot paths compute BUFFER's scale once, then resolve every face against
 * that immutable per-frame value.  This avoids crossing the language boundary
 * and recomputing powf() for every syntax-highlight face run. */
int buffer_text_scale_amount(Buffer *buffer);
Font *get_face_font_at_scale(Face *face, int scale);
void prepare_buffer_text_scale(Buffer *buffer);

// Resolve a face id to its Face, falling back to `default_face` for an unknown
// id. Hot render paths use this instead of open-coding the same two checks.
static inline Face *face_for_id(int id, Face *default_face) {
  Face *f = (id == FACE_DEFAULT) ? default_face : get_face(id);
  return f ? f : default_face;
}

void resolve_face_inheritance(void);
/* Face showing IDS merged, each filling what those before it leave open.  It
 * stays valid, and follows changes to its parts. */
int merged_face_id(const int *ids, int count);
// Reset the attributes a face spec can set to "unspecified".
void face_clear_attributes(Face *face);
// Record the current attributes as the face's own definition, and go back to
// it.  Family, height and documentation do not belong to a spec.
void face_record_definition(Face *face);
void face_restore_definition(Face *face);
Face *get_named_face(const char *name);
int face_id_from_name(const char *name);
const char *face_name_from_id(int id); // NULL for anonymous ones
const char *face_description(const char *name);
int face_at_pos(Buffer *buf, size_t pos);

Font *fontconfig_load_font(const char *family, int size, bool bold,
                           bool italic);
Color parse_color(const char *str);
/* The face with ATTRIBUTES, a list such as (:inherit bold :height 1.2). */
int anonymous_face(Lisp attributes);
int register_dynamic_face(const char *name, int inherit_from);

void init_face_bindings(void);
void describe_face(void);
