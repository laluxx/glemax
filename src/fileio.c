#include "util.h"
#include "fileio.h"
#include "buffer.h"
#include "lisp.h"
#include <math.h>
#include <grp.h>
#include <sys/stat.h>
#include <sys/statvfs.h>
#include <time.h>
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

void fileio_make_parents(const char *path) {
    char *part = strdup(path);
    for (char *slash = part; slash && (slash = strchr(slash + 1, '/'));) {
        *slash = '\0';
        mkdir(part, 0777);
        *slash = '/';
    }
    free(part);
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

    if (ok && bytes)
        byte_len = show_zeros(bytes, byte_len);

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
 * `default-directory'), and `.' / `..' / duplicate slashes are collapsed
 * lexically.  Like in Emacs, a final slash stays and symlinks are not
 * resolved. */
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
    if (!dir) {
        Lisp here = lisp_lookup("default-directory", NULL);
        if (!LISP_UNBOUND_P(here) && lisp_is_string(here))
            dir = lisp_to_locale_string(here);
    }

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
    size_t name_length = strlen(name);
    bool directory = name_length && name[name_length - 1] == '/';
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
    if (!used || (directory && used + 1 < sizeof(out)))
        out[used++] = '/';
    out[used] = '\0';

    return lisp_from_locale_string(out);
}


/* The file that NAME means here, to be freed. */
static char *expanded_path(Lisp name) {
    Lisp path = lisp_expand_file_name(name, LISP_NIL);
    char *text = lisp_to_locale_string(path);
    lisp_drop(&path);
    return text;
}

static Lisp lisp_file_exists_p(Lisp filename) {
    if (!lisp_is_string(filename)) {
        lisp_wrong_type_arg("file-exists?", 1, filename);
    }

    char *path = expanded_path(filename);
    struct stat st;
    int exists = stat(path, &st) == 0;
    free(path);

    return lisp_from_bool(exists);
}

static Lisp lisp_file_directory_p(Lisp filename) {
    if (!lisp_is_string(filename))
        lisp_wrong_type_arg("file-directory?", 1, filename);
    char *path = expanded_path(filename);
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

/// What files are like

static bool omitted(Lisp argument) {
    return LISP_UNBOUND_P(argument) || lisp_nil_p(argument);
}

/* The mode as `ls -l' shows it. */
static void mode_string(char out[11], mode_t mode) {
    out[0] = S_ISDIR(mode) ? 'd' : S_ISLNK(mode) ? 'l' : S_ISCHR(mode) ? 'c'
             : S_ISBLK(mode) ? 'b' : S_ISFIFO(mode) ? 'p'
             : S_ISSOCK(mode) ? 's' : '-';
    for (int bit = 0; bit < 9; bit++)
        out[bit + 1] = mode & (0400u >> bit) ? "rwx"[bit % 3] : '-';
    if (mode & S_ISUID) out[3] = mode & S_IXUSR ? 's' : 'S';
    if (mode & S_ISGID) out[6] = mode & S_IXGRP ? 's' : 'S';
    if (mode & S_ISVTX) out[9] = mode & S_IXOTH ? 't' : 'T';
    out[10] = '\0';
}

static Lisp seconds_of(struct timespec time) {
    return lisp_from_double((double)time.tv_sec + (double)time.tv_nsec / 1e9);
}

static char *path_argument(const char *function, Lisp name) {
    if (!lisp_is_string(name)) lisp_wrong_type_arg(function, 1, name);
    char *text = lisp_to_locale_string(name);
    char path[PATH_MAX];
    if (text && text[0] == '~' && expand_tilde(text, path, sizeof(path))) {
        free(text);
        return strdup(path);
    }
    return text;
}

static Lisp file_attributes(Lisp name, Lisp id_format) {
    (void)id_format;
    char *path = path_argument("file-attributes", name);
    struct stat status;
    if (!path || lstat(path, &status) != 0) {
        free(path);
        return lisp_own(LISP_NIL);
    }
    Lisp type = S_ISDIR(status.st_mode) ? lisp_own(LISP_T) : NULL;
    if (S_ISLNK(status.st_mode)) {
        char target[PATH_MAX];
        ssize_t length = readlink(path, target, sizeof(target) - 1);
        target[length > 0 ? length : 0] = '\0';
        type = lisp_from_locale_string(target);
    }
    free(path);
    char mode[11];
    mode_string(mode, status.st_mode);
    return lisp_list_n(
        type ? type : lisp_own(LISP_NIL), lisp_from_size_t(status.st_nlink),
        lisp_from_int((int)status.st_uid), lisp_from_int((int)status.st_gid),
        seconds_of(status.st_atim), seconds_of(status.st_mtim),
        seconds_of(status.st_ctim), lisp_from_size_t((size_t)status.st_size),
        lisp_from_locale_string(mode), LISP_T,
        lisp_from_size_t((size_t)status.st_ino),
        lisp_from_size_t((size_t)status.st_dev), NULL);
}

/* (make-temp-file PREFIX &optional DIR-FLAG SUFFIX TEXT) */
static Lisp make_temp_file(Lisp prefix, Lisp directory, Lisp suffix,
                           Lisp text) {
  if (!lisp_is_string(prefix))
    lisp_wrong_type_arg("make-temp-file", 1, prefix);
  const char *start = lisp_c_string(prefix);
  const char *end = lisp_is_string(suffix) ? lisp_c_string(suffix) : "";
  const char *temporary = getenv("TMPDIR");
  if (!temporary || !*temporary)
    temporary = "/tmp";
  char path[4096];
  int length = *start == '/'
                   ? snprintf(path, sizeof(path), "%sXXXXXX%s", start, end)
                   : snprintf(path, sizeof(path), "%s/%sXXXXXX%s", temporary,
                              start, end);
  if (length < 0 || (size_t)length >= sizeof(path))
    lisp_errorf("make-temp-file", "Creating file: File name too long");
  bool is_directory = !LISP_UNBOUND_P(directory) && lisp_is_true(directory);
  int file = is_directory ? -1 : mkstemps(path, (int)strlen(end));
  if (is_directory ? (*end || !mkdtemp(path)) : file < 0)
    lisp_errorf("make-temp-file", "Creating file: %s, %s", strerror(errno),
                path);
  if (file >= 0) {
    const char *contents = lisp_is_string(text) ? lisp_c_string(text) : "";
    size_t size = strlen(contents);
    bool written = write(file, contents, size) == (ssize_t)size;
    close(file);
    if (!written)
      lisp_errorf("make-temp-file", "Write error: %s", path);
  }
  return lisp_string(path);
}

/* The total, free and available bytes of the file system of NAME. */
static Lisp file_system_info(Lisp name) {
    char *path = path_argument("file-system-info", name);
    struct statvfs status;
    bool found = path && statvfs(path, &status) == 0;
    free(path);
    if (!found) return lisp_own(LISP_NIL);
    double unit = (double)status.f_frsize;
    return lisp_list_3(lisp_from_double(unit * (double)status.f_blocks),
                       lisp_from_double(unit * (double)status.f_bfree),
                       lisp_from_double(unit * (double)status.f_bavail));
}

/* TIME as Emacs has it: seconds, (TICKS . HZ) or (HIGH LOW MICRO PICO). */
static bool time_seconds(Lisp time, double *seconds) {
    if (lisp_is_number(time)) {
        *seconds = lisp_to_double(time);
        return true;
    }
    if (!lisp_is_pair(time) || !lisp_is_number(lisp_car_borrowed(time)))
        return false;
    double first = lisp_to_double(lisp_car_borrowed(time));
    Lisp rest = lisp_cdr_borrowed(time);
    if (lisp_is_number(rest)) {
        *seconds = first / lisp_to_double(rest);
        return true;
    }
    static const double units[] = {1.0, 1e-6, 1e-12};
    *seconds = first * 65536.0;
    for (int i = 0; i < 3 && lisp_is_pair(rest); i++) {
        if (!lisp_is_number(lisp_car_borrowed(rest)))
            return false;
        *seconds += lisp_to_double(lisp_car_borrowed(rest)) * units[i];
        rest = lisp_cdr_borrowed(rest);
    }
    return true;
}

static Lisp float_time(Lisp time) {
    double seconds;
    if (omitted(time)) {
        struct timespec now;
        clock_gettime(CLOCK_REALTIME, &now);
        seconds = (double)now.tv_sec + (double)now.tv_nsec / 1e9;
    } else if (!time_seconds(time, &seconds)) {
        lisp_wrong_type_arg("float-time", 1, time);
    }
    return lisp_float(seconds);
}

static Lisp format_time_string(Lisp format, Lisp time_value, Lisp zone) {
    if (!lisp_is_string(format))
        lisp_wrong_type_arg("format-time-string", 1, format);
    double given = 0;
    if (!omitted(time_value) && !time_seconds(time_value, &given))
        lisp_wrong_type_arg("format-time-string", 2, time_value);
    time_t seconds = omitted(time_value)
                         ? time(NULL) : (time_t)floor(given);
    struct tm fields;
    if (!omitted(zone)) gmtime_r(&seconds, &fields);
    else localtime_r(&seconds, &fields);
    char text[1024];
    size_t length = strftime(text, sizeof(text), lisp_c_string(format), &fields);
    text[length] = '\0';
    return lisp_from_locale_string(text);
}

static Lisp user_uid(void) { return lisp_from_int((int)getuid()); }
static Lisp group_gid(void) { return lisp_from_int((int)getgid()); }

static Lisp user_login_name(Lisp uid) {
    struct passwd *entry =
        getpwuid(omitted(uid) ? getuid() : (uid_t)lisp_to_int(uid));
    return entry ? lisp_from_locale_string(entry->pw_name) : lisp_own(LISP_NIL);
}

static Lisp group_name(Lisp gid) {
    struct group *entry = getgrgid((gid_t)lisp_to_int(gid));
    return entry ? lisp_from_locale_string(entry->gr_name) : lisp_own(LISP_NIL);
}

void init_fileio_bindings(void) {
    lisp_c_define_gsubr("file-attributes", 1, 1, 0, file_attributes);
    lisp_c_define_gsubr("file-system-info", 1, 0, 0, file_system_info);
  lisp_c_define_gsubr("make-temp-file", 1, 3, 0, make_temp_file);
    lisp_c_define_gsubr("format-time-string", 1, 2, 0, format_time_string);
    lisp_c_define_gsubr("float-time", 0, 1, 0, float_time);
    lisp_c_define_gsubr("user-uid", 0, 0, 0, user_uid);
    lisp_c_define_gsubr("group-gid", 0, 0, 0, group_gid);
    lisp_c_define_gsubr("user-login-name", 0, 1, 0, user_login_name);
    lisp_c_define_gsubr("group-name", 1, 0, 0, group_name);
    lisp_c_define_gsubr("file-exists?", 1, 0, 0, lisp_file_exists_p);
    lisp_c_define_gsubr("file-directory?", 1, 0, 0, lisp_file_directory_p);
    lisp_c_define_gsubr("file-name-directory", 1, 0, 0,
                        lisp_file_name_directory);
    lisp_c_define_gsubr("expand-file-name", 1, 1, 0, lisp_expand_file_name);
}
