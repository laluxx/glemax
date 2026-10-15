#include "fileio.h"
#include "buffer.h"
#include "lisp.h"
#include <sys/stat.h>
#include <sys/types.h>
#include <fcntl.h>
#include <errno.h>
#include <stdlib.h>
#include <stdio.h>
#include <limits.h>
#include <pwd.h>
#include <stdbool.h>
#include <string.h>
#include <unistd.h>




// ─── Buffer persistence ─────────────────────────────────────────────────────

static void set_io_error(char *err, size_t cap, const char *what,
                         const char *path) {
    if (!err || cap == 0) return;
    snprintf(err, cap, "%s `%s': %s", what, path ? path : "", strerror(errno));
}

static mode_t creation_mode_from_umask(void) {
    mode_t mask = umask(0);
    umask(mask);
    return (mode_t)(0666 & ~mask);
}

bool fileio_save_buffer(Buffer *buf, char *err, size_t err_cap) {
    if (err && err_cap) err[0] = '\0';
    if (!buf || !buf->filename || !*buf->filename) {
        if (err && err_cap)
            snprintf(err, err_cap, "Buffer is not visiting a file");
        return false;
    }

    const char *path = buf->filename;
    struct stat st;
    bool existed = stat(path, &st) == 0;
    if (!existed && errno != ENOENT) {
        set_io_error(err, err_cap, "Cannot stat", path);
        return false;
    }

    size_t path_len = strlen(path);
    char *tmp = malloc(path_len + sizeof(".glemax-save-XXXXXX"));
    if (!tmp) {
        if (err && err_cap) snprintf(err, err_cap, "Out of memory while saving `%s'", path);
        return false;
    }
    snprintf(tmp, path_len + sizeof(".glemax-save-XXXXXX"),
             "%s.glemax-save-XXXXXX", path);

    int fd = mkstemp(tmp);
    if (fd < 0) {
        set_io_error(err, err_cap, "Cannot create temporary file for", path);
        free(tmp);
        return false;
    }

    bool ok = true;
    mode_t mode = existed ? (st.st_mode & 07777) : creation_mode_from_umask();
    if (fchmod(fd, mode) != 0) {
        set_io_error(err, err_cap, "Cannot set permissions for", path);
        ok = false;
    }

    size_t byte_len = rope_byte_length(buf->rope);
    char *bytes = NULL;
    if (ok && byte_len) {
        bytes = malloc(byte_len);
        if (!bytes) {
            if (err && err_cap) snprintf(err, err_cap, "Out of memory while saving `%s'", path);
            ok = false;
        } else if (rope_copy_bytes(buf->rope, 0, byte_len, bytes, byte_len) != byte_len) {
            if (err && err_cap) snprintf(err, err_cap, "Could not read complete buffer `%s'", buf->name);
            ok = false;
        }
    }

    size_t off = 0;
    while (ok && off < byte_len) {
        ssize_t n = write(fd, bytes + off, byte_len - off);
        if (n > 0) {
            off += (size_t)n;
        } else if (n < 0 && errno == EINTR) {
            continue;
        } else {
            set_io_error(err, err_cap, "Cannot write", path);
            ok = false;
        }
    }
    free(bytes);

    if (ok && fsync(fd) != 0) {
        set_io_error(err, err_cap, "Cannot sync", path);
        ok = false;
    }
    if (close(fd) != 0 && ok) {
        set_io_error(err, err_cap, "Cannot close", path);
        ok = false;
    }

    if (ok && rename(tmp, path) != 0) {
        set_io_error(err, err_cap, "Cannot replace", path);
        ok = false;
    }
    if (!ok) unlink(tmp);
    free(tmp);
    return ok;
}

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
static Lisp lisp_expand_file_name(Lisp name_lisp, Lisp directory_lisp) {
    if (!lisp_is_string(name_lisp))
        lisp_wrong_type_arg("expand-file-name", 1, name_lisp);
    /* Monad represents omitted optional arguments as nil in image calls;
     * treat it like Emacs' omitted DIRECTORY rather than rejecting it as a
     * non-string. */
    if (lisp_nil_p(directory_lisp)) directory_lisp = NULL;
    if (!LISP_UNBOUND_P(directory_lisp) && !lisp_is_string(directory_lisp))
        lisp_wrong_type_arg("expand-file-name", 2, directory_lisp);

    char *name = lisp_to_locale_string(name_lisp);
    char *dir  = (!LISP_UNBOUND_P(directory_lisp) && lisp_is_string(directory_lisp))
                 ? lisp_to_locale_string(directory_lisp) : NULL;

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
        lisp_error(lisp_from_utf8_symbol("error"), "expand-file-name",
                  "Cannot expand file name", LISP_NIL, LISP_NIL);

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
            lisp_error(lisp_from_utf8_symbol("error"), "expand-file-name",
                      "Expanded file name too long", LISP_NIL, LISP_NIL);
        }
        out[used++] = '/';
        memcpy(out + used, comps[i], len);
        used += len;
    }
    out[used] = used ? '\0' : '/';
    out[used ? used : 1] = '\0';

    return lisp_from_locale_string(out);
}


static Lisp lisp_file_exists_p(Lisp filename) {
    if (!lisp_is_string(filename)) {
        lisp_wrong_type_arg("file-exists?", 1, filename);
    }

    char *path = lisp_to_locale_string(filename);
    struct stat st;
    int exists = stat(path, &st) == 0;
    free(path);

    return lisp_from_bool(exists);
}

static Lisp lisp_file_directory_p(Lisp filename) {
    if (!lisp_is_string(filename))
        lisp_wrong_type_arg("file-directory?", 1, filename);
    char *path = lisp_to_locale_string(filename);
    struct stat st;
    bool directory = stat(path, &st) == 0 && S_ISDIR(st.st_mode);
    free(path);
    return lisp_from_bool(directory);
}

/* Return the directory component of a file name, preserving the Lisp
 * convention that a path without a directory has no parent (False). */
static Lisp lisp_file_name_directory(Lisp filename) {
    if (!lisp_is_string(filename))
        lisp_wrong_type_arg("file-name-directory", 1, filename);
    char *path = lisp_to_locale_string(filename);
    if (!path) return lisp_own(LISP_NIL);
    char *slash = strrchr(path, '/');
#ifdef _WIN32
    char *backslash = strrchr(path, '\\');
    if (!slash || (backslash && backslash > slash)) slash = backslash;
#endif
    if (!slash) {
        free(path);
        return lisp_own(LISP_NIL);
    }
    size_t length = (size_t)(slash - path) + 1;
    char *directory = malloc(length + 1);
    if (!directory) { free(path); return lisp_own(LISP_NIL); }
    memcpy(directory, path, length);
    directory[length] = '\0';
    Lisp result = lisp_from_locale_string(directory);
    free(directory);
    free(path);
    return result;
}

void init_fileio_bindings(void) {
    lisp_c_define_gsubr("file-exists?", 1, 0, 0, lisp_file_exists_p);
    lisp_c_define_gsubr("file-directory?", 1, 0, 0, lisp_file_directory_p);
    lisp_c_define_gsubr("file-name-directory", 1, 0, 0,
                        lisp_file_name_directory);
    lisp_c_define_gsubr("expand-file-name", 1, 1, 0, lisp_expand_file_name);
}
