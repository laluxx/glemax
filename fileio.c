#include "fileio.h"
#include <libguile.h>
#include <sys/stat.h>
#include <stdio.h>
#include <limits.h>
#include <pwd.h>
#include <stdbool.h>
#include <string.h>
#include <unistd.h>


// ─── Path canonicalization ───────────────────────────────────────────────────

// Expand a leading ~ or ~user (like Emacs expand-file-name does) into an
// absolute home path.  Writes at most cap bytes; returns false when the user
// has no home.
static bool expand_tilde(const char *name, char *out, size_t cap) {
    const char *rest = name + 1;
    const char *slash = strchr(rest, '/');
    size_t user_len = slash ? (size_t)(slash - rest) : strlen(rest);

    if (user_len == 0) {
        // "~" or "~/..." — the current user's home.
        const char *home = getenv("HOME");
        if (!home) return false;
        snprintf(out, cap, "%s%s", home, slash ? slash : "/");
        return true;
    }

    // "~user/..." — that user's home from the passwd database.
    char user[64];
    if (user_len >= sizeof(user)) return false;
    memcpy(user, rest, user_len);
    user[user_len] = '\0';

    struct passwd *pw = getpwnam(user);
    if (!pw) return false;
    snprintf(out, cap, "%s%s", pw->pw_dir, slash ? slash : "/");
    return true;
}

/* (expand-file-name NAME [DIRECTORY])
 *
 * Returns NAME as a canonical absolute path: a leading ~ (or ~user) expands
 * to a home directory, a relative NAME resolves against DIRECTORY (default:
 * the working directory), and `.' / `..' / duplicate slashes are collapsed
 * lexically.  Like Emacs, the result has no trailing slash and symlinks are
 * not resolved. */
static SCM scm_expand_file_name(SCM name_scm, SCM directory_scm) {
    if (!scm_is_string(name_scm))
        scm_wrong_type_arg("expand-file-name", 1, name_scm);
    if (!SCM_UNBNDP(directory_scm) && !scm_is_string(directory_scm))
        scm_wrong_type_arg("expand-file-name", 2, directory_scm);

    char *name = scm_to_locale_string(name_scm);
    char *dir  = (!SCM_UNBNDP(directory_scm) && scm_is_string(directory_scm))
                 ? scm_to_locale_string(directory_scm) : NULL;

    char joined[PATH_MAX];
    bool ok = true;

    if (name[0] == '~') {
        ok = expand_tilde(name, joined, sizeof(joined));
    } else if (name[0] == '/') {
        snprintf(joined, sizeof(joined), "%s", name);
    } else {
        // Relative: resolve against DIRECTORY, or the working directory.
        if (dir && dir[0] == '/') {
            snprintf(joined, sizeof(joined), "%s/%s", dir, name);
        } else {
            char cwd[PATH_MAX];
            ok = getcwd(cwd, sizeof(cwd)) != NULL;
            if (ok) {
                const char *d = dir ? dir : "";
                snprintf(joined, sizeof(joined), "%s/%s%s%s",
                         cwd, d, (dir && *d) ? "/" : "", name);
            }
        }
    }
    free(name);
    if (dir) free(dir);
    if (!ok)
        scm_error(scm_from_utf8_symbol("error"), "expand-file-name",
                  "Cannot expand file name", SCM_EOL, SCM_BOOL_F);

    // Lexical pass: collapse '//', '.', and '..' against the component stack.
    char *comps[PATH_MAX / 2 + 2];
    int depth = 0;
    char *save = NULL;
    for (char *tok = strtok_r(joined, "/", &save); tok;
         tok = strtok_r(NULL, "/", &save)) {
        if (!strcmp(tok, ".")) continue;
        if (!strcmp(tok, "..")) {
            if (depth > 0) depth--;   // ".." at the root stays at the root
            continue;
        }
        comps[depth++] = tok;
    }

    char out[PATH_MAX];
    size_t used = 0;
    for (int i = 0; i < depth; i++) {
        size_t len = strlen(comps[i]);
        if (used + len + 2 > sizeof(out)) {
            scm_error(scm_from_utf8_symbol("error"), "expand-file-name",
                      "Expanded file name too long", SCM_EOL, SCM_BOOL_F);
        }
        out[used++] = '/';
        memcpy(out + used, comps[i], len);
        used += len;
    }
    out[used] = used ? '\0' : '/';
    out[used ? used : 1] = '\0';

    return scm_from_locale_string(out);
}


static SCM scm_file_exists_p(SCM filename) {
    if (!scm_is_string(filename)) {
        scm_wrong_type_arg("file-exists?", 1, filename);
    }

    char *path = scm_to_locale_string(filename);
    struct stat st;
    int exists = stat(path, &st) == 0;
    free(path);

    return scm_from_bool(exists);
}

void init_fileio_bindings(void) {
    scm_c_define_gsubr("file-exists?", 1, 0, 0, scm_file_exists_p);
    scm_c_define_gsubr("expand-file-name", 1, 1, 0, scm_expand_file_name);
}
