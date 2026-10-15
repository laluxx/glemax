#include "paren.h"

#include "buffer.h"
#include "faces.h"
#include "lisp.h"
#include "rope.h"
#include "textprop.h"

#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>

static bool show_paren_enabled = true;
static bool show_paren_timer_scheduled = false;
static double show_paren_due_time;
static bool show_paren_faces_active = false;
static Buffer *show_paren_last_buffer;
static size_t show_paren_last_point;
static uint64_t show_paren_last_edit_serial;
static uint64_t show_paren_fast_skip_count;
static bool show_paren_force_update;

void show_paren_reset_profile(void) {
    show_paren_fast_skip_count = 0;
}

uint64_t show_paren_fast_skips(void) {
    return show_paren_fast_skip_count;
}

typedef struct {
    size_t here_beg;
    size_t here_end;
    size_t there_beg;
    size_t there_end;
    bool mismatch;
    bool found;
} ParenMatch;

static uint32_t paren_at(Buffer *buf, size_t pos) {
    return pos < rope_char_length(buf->rope) ? rope_char_at(buf->rope, pos) : 0;
}

static bool opening(uint32_t c) {
    return c == '(' || c == '[' || c == '{';
}

static bool closing(uint32_t c) {
    return c == ')' || c == ']' || c == '}';
}

static uint32_t matching(uint32_t c) {
    switch (c) {
        case '(': return ')';
        case '[': return ']';
        case '{': return '}';
        case ')': return '(';
        case ']': return '[';
        case '}': return '{';
        default: return 0;
    }
}

static bool escaped(Buffer *buf, size_t pos) {
    size_t slashes = 0;
    while (pos > 0 && paren_at(buf, pos - 1) == '\\') {
        slashes++;
        pos--;
    }
    return (slashes & 1) != 0;
}

/* This is the small syntax-table-independent equivalent of the part of
 * `syntax-ppss' needed by show-paren.  It deliberately skips strings and the
 * three comment forms understood by the editor's list scanner, so a quoted
 * or commented delimiter cannot steal a match from real code. */
static size_t skip_forward(Buffer *buf, size_t pos, bool *in_string) {
    size_t len = rope_char_length(buf->rope);
    while (pos < len) {
        uint32_t c = paren_at(buf, pos);
        if (*in_string) {
            if (c == '\\') {
                pos += pos + 1 < len ? 2 : 1;
                continue;
            }
            if (c == '"') *in_string = false;
            pos++;
            continue;
        }
        if (c == '"') {
            *in_string = true;
            pos++;
            continue;
        }
        if (c == ';') {
            while (pos < len && paren_at(buf, pos) != '\n') pos++;
            continue;
        }
        if (c == '/' && pos + 1 < len && paren_at(buf, pos + 1) == '/') {
            pos += 2;
            while (pos < len && paren_at(buf, pos) != '\n') pos++;
            continue;
        }
        if (c == '/' && pos + 1 < len && paren_at(buf, pos + 1) == '*') {
            pos += 2;
            while (pos + 1 < len &&
                   !(paren_at(buf, pos) == '*' && paren_at(buf, pos + 1) == '/'))
                pos++;
            pos += pos + 1 < len ? 2 : 0;
            continue;
        }
        break;
    }
    return pos;
}

static bool in_string_or_comment(Buffer *buf, size_t target) {
    size_t len = rope_char_length(buf->rope);
    bool in_string = false;
    for (size_t p = 0; p < target && p < len;) {
        uint32_t c = paren_at(buf, p);
        if (in_string) {
            if (c == '\\') {
                p += p + 1 < len ? 2 : 1;
                continue;
            }
            in_string = c != '"';
            p++;
            continue;
        }
        if (c == '"') {
            in_string = true;
            p++;
        } else if (c == ';' ||
                   (c == '/' && p + 1 < len && paren_at(buf, p + 1) == '/')) {
            while (p < len && paren_at(buf, p) != '\n') p++;
            if (p >= target) return true;
        } else if (c == '/' && p + 1 < len && paren_at(buf, p + 1) == '*') {
            p += 2;
            while (p + 1 < len &&
                   !(paren_at(buf, p) == '*' && paren_at(buf, p + 1) == '/'))
                p++;
            p += p + 1 < len ? 2 : 0;
            if (p > target) return true;
        } else {
            p++;
        }
    }
    return in_string;
}

static bool locate_near(Buffer *buf, size_t *pos, bool *is_open) {
    size_t point = buf->pt;
    size_t len = rope_char_length(buf->rope);
    if (point > 0) {
        uint32_t before = paren_at(buf, point - 1);
        if (closing(before) && !escaped(buf, point - 1)) {
            *pos = point - 1;
            *is_open = false;
            return true;
        }
    }
    if (point < len) {
        uint32_t after = paren_at(buf, point);
        if (opening(after) && !escaped(buf, point)) {
            *pos = point;
            *is_open = true;
            return true;
        }
    }

    if (lisp_get_bool("show-paren-when-point-inside-paren", false)) {
        if (point > 0 && opening(paren_at(buf, point - 1)) &&
            !escaped(buf, point - 1)) {
            *pos = point - 1;
            *is_open = true;
            return true;
        }
        if (point < len && closing(paren_at(buf, point)) &&
            !escaped(buf, point)) {
            *pos = point;
            *is_open = false;
            return true;
        }
    }

    if (lisp_get_bool("show-paren-when-point-in-periphery", false)) {
        size_t line_start = point;
        while (line_start > 0 && paren_at(buf, line_start - 1) != '\n')
            line_start--;
        size_t first = line_start;
        while (first < len && (paren_at(buf, first) == ' ' ||
                               paren_at(buf, first) == '\t')) first++;
        size_t line_end = point;
        while (line_end < len && paren_at(buf, line_end) != '\n') line_end++;
        size_t last = line_end;
        while (last > first && (paren_at(buf, last - 1) == ' ' ||
                                paren_at(buf, last - 1) == '\t')) last--;
        if (point <= first && first < len && opening(paren_at(buf, first))) {
            *pos = first;
            *is_open = true;
            return true;
        }
        if (point >= last && last > first && closing(paren_at(buf, last - 1))) {
            *pos = last - 1;
            *is_open = false;
            return true;
        }
    }
    return false;
}

static ParenMatch find_match(Buffer *buf, size_t paren, bool is_open) {
    ParenMatch result = {paren, paren + 1, 0, 0, false, false};
    size_t len = rope_char_length(buf->rope);
    if (is_open) {
        uint32_t stack[1024];
        size_t depth = 0;
        bool in_string = false;
        for (size_t p = paren; p < len;) {
            p = skip_forward(buf, p, &in_string);
            if (p >= len) break;
            uint32_t c = paren_at(buf, p);
            if (escaped(buf, p)) { p++; continue; }
            if (opening(c)) {
                if (depth == sizeof stack / sizeof stack[0]) break;
                stack[depth++] = matching(c);
            } else if (closing(c)) {
                if (!depth || stack[depth - 1] != c) {
                    result.mismatch = true;
                    break;
                }
                depth--;
                if (!depth) {
                    result.there_beg = p;
                    result.there_end = p + 1;
                    result.found = true;
                    break;
                }
            }
            p++;
        }
    } else {
        uint32_t stack[1024];
        size_t stack_pos[1024];
        size_t depth = 0;
        bool in_string = false;
        /* Scan from the beginning.  This costs one buffer pass, but avoids
         * pretending that a backwards scan can understand escaped strings or
         * comments without the syntax state preceding point. */
        for (size_t p = 0; p < paren; ) {
            p = skip_forward(buf, p, &in_string);
            if (p >= paren) break;
            uint32_t c = paren_at(buf, p);
            if (escaped(buf, p)) { p++; continue; }
            if (opening(c)) {
                if (depth == sizeof stack / sizeof stack[0]) break;
                stack[depth] = c;
                stack_pos[depth] = p;
                depth++;
            } else if (closing(c)) {
                if (!depth || stack[depth - 1] != matching(c)) {
                    depth = 0;
                } else {
                    depth--;
                }
            }
            p++;
        }
        if (depth && stack[depth - 1] == matching(paren_at(buf, paren))) {
            result.there_beg = stack_pos[depth - 1];
            result.there_end = result.there_beg + 1;
            result.found = true;
        }
        if (!result.found && depth) result.mismatch = true;
    }
    return result;
}

bool paren_delimiter_near_point(Buffer *buf, size_t point,
                                size_t *delimiter_pos) {
    if (!buf || !delimiter_pos) return false;
    size_t len = rope_char_length(buf->rope);
    size_t candidates[2] = {point, point > 0 ? point - 1 : SIZE_MAX};
    for (size_t i = 0; i < 2; i++) {
        size_t pos = candidates[i];
        if (pos >= len) continue;
        uint32_t ch = paren_at(buf, pos);
        if ((!opening(ch) && !closing(ch)) || escaped(buf, pos) ||
            in_string_or_comment(buf, pos))
            continue;
        *delimiter_pos = pos;
        return true;
    }
    return false;
}

bool paren_select_matching_delimiter(Buffer *buf, size_t point) {
    size_t pos;
    if (!buf || !paren_delimiter_near_point(buf, point, &pos)) return false;
    ParenMatch match = find_match(buf, pos, opening(paren_at(buf, pos)));
    if (!match.found) return false;
    size_t mate = match.there_beg;
    if (mate >= rope_char_length(buf->rope)) return false;
    buf->region.mark = (ssize_t)pos;
    buf->region.active = true;
    buf->pt = mate;
    return true;
}

static Buffer *last_delimiter_click_buffer;
static size_t last_delimiter_click_position = SIZE_MAX;
static double last_delimiter_click_time;

bool paren_handle_delimiter_click(Buffer *buf, size_t point,
                                  double monotonic_time) {
    size_t pos;
    bool on_delimiter = paren_delimiter_near_point(buf, point, &pos);
    bool consecutive = on_delimiter && last_delimiter_click_buffer == buf &&
        last_delimiter_click_position == pos &&
        monotonic_time >= last_delimiter_click_time &&
        monotonic_time - last_delimiter_click_time <= 0.35;
    if (consecutive && paren_select_matching_delimiter(buf, pos)) {
        last_delimiter_click_buffer = NULL;
        last_delimiter_click_position = SIZE_MAX;
        last_delimiter_click_time = 0.0;
        return true;
    }
    last_delimiter_click_buffer = on_delimiter ? buf : NULL;
    last_delimiter_click_position = on_delimiter ? pos : SIZE_MAX;
    last_delimiter_click_time = on_delimiter ? monotonic_time : 0.0;
    return false;
}

static Lisp lisp_paren_select_matching_delimiter(void) {
    return current_buffer &&
           paren_select_matching_delimiter(current_buffer, current_buffer->pt)
        ? LISP_T : LISP_NIL;
}

static Lisp lisp_paren_handle_delimiter_click(Lisp timestamp) {
    if (!current_buffer || !lisp_is_number(timestamp)) return LISP_NIL;
    return paren_handle_delimiter_click(current_buffer, current_buffer->pt,
                                        lisp_to_double(timestamp))
        ? LISP_T : LISP_NIL;
}

static Lisp paren_variable(const char *name, Lisp fallback) {
    Lisp var = lisp_module_variable(lisp_current_module(),
                                  lisp_from_utf8_symbol(name));
    return lisp_is_false(var) ? fallback : lisp_variable_ref(var);
}

static void clear_paren_faces(Buffer *buf) {
    if (!buf) return;
    size_t end = rope_char_length(buf->rope);
    textprop_remove_face(buf, 0, end,
                         lisp_from_utf8_symbol("show-paren-match"));
    textprop_remove_face(buf, 0, end,
                         lisp_from_utf8_symbol("show-paren-match-expression"));
    textprop_remove_face(buf, 0, end,
                         lisp_from_utf8_symbol("show-paren-mismatch"));
    show_paren_faces_active = false;
}

static void set_paren_face(Buffer *buf, size_t start, size_t end, Lisp face) {
    textprop_add_face(buf, start, end, face);
    show_paren_faces_active = true;
}

static Lisp lisp_show_paren_function(void) {
    if (!current_buffer) return LISP_UNSPECIFIED;
    if (!show_paren_enabled) {
        clear_paren_faces(current_buffer);
        return LISP_UNSPECIFIED;
    }
    clear_paren_faces(current_buffer);

    size_t pos;
    bool is_open;
    if (!locate_near(current_buffer, &pos, &is_open)) return LISP_UNSPECIFIED;

    ParenMatch match = find_match(current_buffer, pos, is_open);
    Lisp context_policy = paren_variable("show-paren-not-in-comments-or-strings",
                                        LISP_NIL);
    bool in_context = in_string_or_comment(current_buffer, pos);
    if (in_context && lisp_is_eq(context_policy, lisp_from_utf8_symbol("all")))
        return LISP_UNSPECIFIED;
    if (in_context && match.mismatch &&
        lisp_is_eq(context_policy, lisp_from_utf8_symbol("on-mismatch")))
        return LISP_UNSPECIFIED;
    Lisp mismatch = lisp_from_utf8_symbol("show-paren-mismatch");
    Lisp match_face = lisp_from_utf8_symbol("show-paren-match");
    if (match.mismatch || !match.found) {
        set_paren_face(current_buffer, match.here_beg, match.here_end, mismatch);
        return LISP_UNSPECIFIED;
    }

    Lisp face = match_face;
    Lisp style = paren_variable("show-paren-style",
                               lisp_from_utf8_symbol("parenthesis"));
    bool expression = lisp_is_eq(style, lisp_from_utf8_symbol("expression"));
    if (expression)
        face = lisp_from_utf8_symbol("show-paren-match-expression");

    if (!expression || lisp_get_bool("show-paren-highlight-openparen", true))
        set_paren_face(current_buffer, match.here_beg, match.here_end, face);
    if (expression) {
        size_t begin = is_open ? match.here_end : match.there_end;
        size_t end = is_open ? match.there_beg : match.here_beg;
        if (begin < end) set_paren_face(current_buffer, begin, end, face);
    } else {
        set_paren_face(current_buffer, match.there_beg, match.there_end, face);
    }
    return LISP_UNSPECIFIED;
}

static Lisp lisp_show_paren_clear(void) {
    if (current_buffer) clear_paren_faces(current_buffer);
    return LISP_UNSPECIFIED;
}

static void stop_show_paren_idle_timer(void) {
    bool found = false;
    Lisp stop = lisp_lookup("show-paren--stop-timer", &found);
    if (found && lisp_is_procedure(stop)) {
        /* Keep the host mode command and Monad module in sync: the module
         * owns timer identity, list removal, and clearing its reflected cell.
         * This only runs on a mode transition, never on the command hot path. */
        Lisp result = lisp_call_0(stop);
        lisp_drop(&result);
    }
    lisp_drop(&stop);
    show_paren_timer_scheduled = false;
}

static Lisp lisp_show_paren_mode(Lisp arg) {
    bool enable = !lisp_is_int(arg) || lisp_c_int(arg) != -1;
    show_paren_enabled = enable;
    Lisp mode = lisp_from_utf8_symbol("show-paren-mode");
    if (enable) {
        enable_minor_mode(mode, current_buffer);
        /* Mode transitions invalidate the fast-path state even when point
         * and buffer text did not move. */
        show_paren_last_buffer = NULL;
        show_paren_force_update = true;
        /* Honor `show-paren-delay': zero paints on this transition, while a
         * positive delay schedules the image-owned idle timer. */
        update_show_paren_native();
    } else {
        disable_minor_mode(mode, current_buffer);
        show_paren_last_buffer = NULL;
        show_paren_force_update = false;
        stop_show_paren_idle_timer();
        lisp_show_paren_clear();
    }
    lisp_drop(&mode);
    return lisp_from_bool(enable);
}

void run_show_paren_native(void) {
    (void)lisp_show_paren_function();
}

void clear_show_paren_native(void) {
    (void)lisp_show_paren_clear();
}

bool show_paren_native_enabled(void) {
    return show_paren_enabled;
}

void update_show_paren_native(void) {
    if (!current_buffer) return;

    bool state_changed = show_paren_last_buffer != current_buffer ||
        show_paren_last_point != current_buffer->pt ||
        show_paren_last_edit_serial != current_buffer->edit_serial;
    if (!show_paren_force_update && !state_changed) {
        show_paren_fast_skip_count++;
        return;
    }

    /* Most keystrokes occur in ordinary text with no active highlight.  A
     * cheap two-character boundary check proves that show-paren cannot have
     * anything to paint or clear, so avoid the evaluator lookup and the
     * text-property rewrite entirely. */
    bool near_delimiter = false;
    size_t point = current_buffer->pt;
    size_t length = rope_char_length(current_buffer->rope);
    if (point > 0) {
        uint32_t c = rope_char_at(current_buffer->rope, point - 1);
        near_delimiter = opening(c) || closing(c);
    }
    if (!near_delimiter && point < length) {
        uint32_t c = rope_char_at(current_buffer->rope, point);
        near_delimiter = opening(c) || closing(c);
    }
    if (!show_paren_force_update && !show_paren_faces_active && !near_delimiter) {
        show_paren_last_buffer = current_buffer;
        show_paren_last_point = point;
        show_paren_last_edit_serial = current_buffer->edit_serial;
        show_paren_fast_skip_count++;
        return;
    }

    bool found = false;
    Lisp delay = lisp_lookup("show-paren-delay", &found);
    bool immediate = true;
    double seconds = 0.0;
    if (found) {
        if (lisp_is_float(delay)) seconds = lisp_c_double(delay);
        else if (lisp_is_int(delay)) seconds = (double)lisp_c_int(delay);
        immediate = seconds <= 0.0;
    }
    lisp_drop(&delay);
    if (!show_paren_enabled) return;
    if (immediate) {
        show_paren_timer_scheduled = false;
        run_show_paren_native();
        show_paren_last_buffer = current_buffer;
        show_paren_last_point = current_buffer->pt;
        show_paren_last_edit_serial = current_buffer->edit_serial;
        show_paren_force_update = false;
        return;
    }
    /* Honor the delay on the native editor tick. A Monad timer callback
     * re-enters the image from inside event dispatch and was the source of
     * recurring callback-depth failures in the GUI. */
    show_paren_due_time = getTime() + seconds;
    show_paren_timer_scheduled = true;
    show_paren_last_buffer = current_buffer;
    show_paren_last_point = current_buffer->pt;
    show_paren_last_edit_serial = current_buffer->edit_serial;
    show_paren_force_update = false;
}

void show_paren_native_tick(void) {
    if (!show_paren_timer_scheduled || !show_paren_enabled ||
        getTime() < show_paren_due_time)
        return;
    show_paren_timer_scheduled = false;
    run_show_paren_native();
    if (current_buffer) {
        show_paren_last_buffer = current_buffer;
        show_paren_last_point = current_buffer->pt;
        show_paren_last_edit_serial = current_buffer->edit_serial;
    }
    show_paren_force_update = false;
}

static Lisp lisp_show_paren_native_tick(void) {
    show_paren_native_tick();
    return LISP_UNSPECIFIED;
}

void init_paren_bindings(void) {
    lisp_c_define_gsubr("paren-select-matching-delimiter-at-point", 0, 0, 0,
                       lisp_paren_select_matching_delimiter);
    lisp_c_define_gsubr("paren-handle-delimiter-click-at-point", 1, 0, 0,
                       lisp_paren_handle_delimiter_click);
    lisp_c_define_gsubr("show-paren-function", 0, 0, 0,
                       lisp_show_paren_function);
    /* Stable host name for hook dispatch.  paren.mon intentionally wraps the
     * public command name with Lisp state, so hooks must retain a C-side entry
     * that cannot be shadowed by that wrapper. */
    lisp_c_define_gsubr("show-paren-native-function", 0, 0, 0,
                       lisp_show_paren_function);
    lisp_c_define_gsubr("show-paren-native-tick", 0, 0, 0,
                       lisp_show_paren_native_tick);
    lisp_c_define_gsubr("show-paren-mode", 1, 0, 0,
                       lisp_show_paren_mode);
    lisp_c_define_gsubr("show-paren-local-mode", 1, 0, 0,
                       lisp_show_paren_mode);
    for (const char *name = "show-paren-mode"; name;
         name = strcmp(name, "show-paren-mode") == 0
                  ? "show-paren-local-mode" : NULL) {
        bool found = false;
        Lisp proc = lisp_lookup(name, &found);
        if (found && lisp_is_procedure(proc)) {
            Lisp key = lisp_from_utf8_symbol("interactive-spec");
            Lisp spec = lisp_from_utf8_string("");
            lisp_set_procedure_property_x(proc, key, spec);
            lisp_drop(&key);
            lisp_drop(&spec);
        }
        lisp_drop(&proc);
    }
    lisp_c_define_gsubr("show-paren-clear", 0, 0, 0,
                       lisp_show_paren_clear);
}
