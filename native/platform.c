#define _XOPEN_SOURCE 700
#define _DARWIN_C_SOURCE
#include <lean/lean.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <fnmatch.h>
#include <grp.h>
#include <locale.h>
#include <pwd.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>
#include <wchar.h>
#ifdef __APPLE__
#include <crt_externs.h>
#include <xlocale.h>
#endif

static lean_object *failure(int code) {
    return lean_io_result_mk_error(lean_decode_io_error(code, NULL));
}

static lean_object *bytes(const char *data, size_t length) {
    lean_object *value = lean_alloc_sarray(1, length, length);
    memcpy(lean_sarray_cptr(value), data, length);
    return value;
}

static char *path_string(b_lean_obj_arg path) {
    const char *data = (const char *)lean_sarray_cptr(path);
    size_t length = lean_sarray_size(path);
    if (memchr(data, 0, length)) {
        errno = EINVAL;
        return NULL;
    }
    return strndup(data, length);
}

static lean_object *timestamp(struct timespec time) {
    lean_object *sec = lean_int64_to_int(time.tv_sec);
    lean_object *scaled = lean_int_mul(sec, lean_box(1000000000));
    lean_object *result = lean_int_add(scaled, lean_usize_to_nat(time.tv_nsec));
    lean_dec(sec);
    lean_dec(scaled);
    return result;
}

lean_obj_res lls_stat(b_lean_obj_arg path, uint8_t follow) {
    struct stat st;
    char *name = path_string(path);
    if (!name) return failure(errno);
    int result = follow ? stat(name, &st) : lstat(name, &st);
    int code = errno;
    free(name);
    if (result < 0) return failure(code);
    /* FileInfo's boxed fields describe one observation. */
    lean_object *info = lean_alloc_ctor(0, 12, 0);
    lean_ctor_set(info, 0, lean_uint64_to_nat(st.st_mode));
    lean_ctor_set(info, 1, lean_uint64_to_nat(st.st_size));
    lean_ctor_set(info, 2, lean_uint64_to_nat((uint64_t)st.st_blocks * 512));
    lean_ctor_set(info, 3, lean_uint64_to_nat(st.st_dev));
    lean_ctor_set(info, 4, lean_uint64_to_nat(st.st_ino));
    lean_ctor_set(info, 5, lean_uint64_to_nat(st.st_nlink));
    lean_ctor_set(info, 6, lean_uint64_to_nat(st.st_uid));
    lean_ctor_set(info, 7, lean_uint64_to_nat(st.st_gid));
#ifdef __APPLE__
    lean_ctor_set(info, 8, timestamp(st.st_mtimespec));
    lean_ctor_set(info, 9, timestamp(st.st_atimespec));
    lean_ctor_set(info, 10, timestamp(st.st_ctimespec));
#else
    lean_ctor_set(info, 8, timestamp(st.st_mtim));
    lean_ctor_set(info, 9, timestamp(st.st_atim));
    lean_ctor_set(info, 10, timestamp(st.st_ctim));
#endif
    lean_ctor_set(info, 11, lean_uint64_to_nat(st.st_rdev));
    return lean_io_result_mk_ok(info);
}

enum directory_query { READ_NAMES, COUNT_CHILDREN };

extern lean_obj_res lls_mk_child_count(lean_obj_arg count, uint8_t more);

static lean_obj_res scan_directory(
    b_lean_obj_arg path, b_lean_obj_arg expected,
    enum directory_query query, size_t limit
) {
    char *name = path_string(path);
    if (!name) return failure(errno);
    int fd = open(name, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
    int code = errno;
    free(name);
    if (fd < 0) return failure(code);
    struct stat actual;
    if (fstat(fd, &actual) < 0) { code = errno; close(fd); return failure(code); }
    if ((uint64_t)actual.st_dev != lean_uint64_of_nat(lean_ctor_get(expected, 3)) ||
        (uint64_t)actual.st_ino != lean_uint64_of_nat(lean_ctor_get(expected, 4))) {
        close(fd);
        return failure(ESTALE);
    }
    DIR *dir = fdopendir(fd);
    if (!dir) { code = errno; close(fd); return failure(code); }
    lean_object *entries = query == READ_NAMES ? lean_mk_empty_array() : NULL;
    size_t count = 0;
    uint8_t more = 0;
    code = 0;
    for (;;) {
        errno = 0;
        struct dirent *entry = readdir(dir);
        if (!entry) {
            code = errno;
            break;
        }
        if (!strcmp(entry->d_name, ".") || !strcmp(entry->d_name, "..")) continue;
        if (query == READ_NAMES) {
            entries = lean_array_push(entries, bytes(entry->d_name, strlen(entry->d_name)));
        } else if (count == limit) {
            more = 1;
            break;
        } else {
            ++count;
        }
    }
    if (closedir(dir) < 0 && !code) code = errno;
    if (code) {
        if (entries) lean_dec(entries);
        return failure(code);
    }
    return lean_io_result_mk_ok(entries ? entries : lls_mk_child_count(lean_usize_to_nat(count), more));
}

lean_obj_res lls_read_dir(b_lean_obj_arg path, b_lean_obj_arg expected) {
    return scan_directory(path, expected, READ_NAMES, 0);
}

lean_obj_res lls_count_children(b_lean_obj_arg path, b_lean_obj_arg expected, size_t limit) {
    return scan_directory(path, expected, COUNT_CHILDREN, limit);
}

extern lean_obj_res lls_mk_link_info(lean_obj_arg target, uint8_t health);

lean_obj_res lls_link_info(b_lean_obj_arg path) {
    char *name = path_string(path);
    if (!name) return failure(errno);
    lean_object *result;
    for (size_t size = 256;; size *= 2) {
        lean_object *buf = lean_alloc_sarray(1, size, size);
        ssize_t n = readlink(name, (char *)lean_sarray_cptr(buf), size);
        if (n < 0) {
            result = failure(errno);
            lean_dec(buf);
            break;
        }
        if ((size_t)n < size) {
            lean_sarray_set_size(buf, (size_t)n);
            struct stat target;
            uint8_t health = 0;  /* present */
            if (stat(name, &target) < 0)
                health = (errno == ENOENT || errno == ENOTDIR || errno == ELOOP) ? 1 : 2;
            result = lean_io_result_mk_ok(lls_mk_link_info(buf, health));
            break;
        }
        lean_dec(buf);
    }
    free(name);
    return result;
}

lean_obj_res lls_real_path(b_lean_obj_arg path) {
    char *name = path_string(path);
    if (!name) return failure(errno);
    char *absolute = realpath(name, NULL);
    int code = errno;
    free(name);
    if (!absolute) return failure(code);
    lean_object *result = bytes(absolute, strlen(absolute));
    free(absolute);
    return lean_io_result_mk_ok(result);
}

lean_obj_res lls_raw_arguments(void) {
    lean_object *args = lean_mk_empty_array();
#ifdef __APPLE__
    char **argv = *_NSGetArgv();
    for (int i = 1; i < *_NSGetArgc(); ++i)
        args = lean_array_push(args, bytes(argv[i], strlen(argv[i])));
#else
    FILE *file = fopen("/proc/self/cmdline", "rb");
    if (!file) { lean_dec(args); return failure(errno); }
    size_t cap = 0;
    char *arg = NULL;
    bool first = true;
    ssize_t n;
    while ((n = getdelim(&arg, &cap, 0, file)) >= 0) {
        if (!first) args = lean_array_push(args, bytes(arg, (size_t)n - 1));
        first = false;
    }
    int code = ferror(file) ? errno : 0;
    free(arg);
    fclose(file);
    if (code) { lean_dec(args); return failure(code); }
#endif
    return lean_io_result_mk_ok(args);
}

lean_obj_res lls_name_for_id(uint64_t id, uint8_t group) {
    for (size_t size = 1024;; size *= 2) {
        char *buf = malloc(size);
        if (!buf) return failure(ENOMEM);
        int code;
        const char *name = NULL;
        if (group) {
            struct group entry, *found;
            code = getgrgid_r((gid_t)id, &entry, buf, size, &found);
            if (!code && found) name = found->gr_name;
        } else {
            struct passwd entry, *found;
            code = getpwuid_r((uid_t)id, &entry, buf, size, &found);
            if (!code && found) name = found->pw_name;
        }
        lean_object *result = lean_box(0);
        if (name) {
            result = lean_alloc_ctor(1, 1, 0);
            lean_ctor_set(result, 0, bytes(name, strlen(name)));
        }
        free(buf);
        if (code == ERANGE) continue;
        if (code) return failure(code);
        return lean_io_result_mk_ok(result);
    }
}

lean_obj_res lls_local_time(uint64_t seconds) {
    time_t t = (time_t)(int64_t)seconds;
    struct tm local;
    if (!localtime_r(&t, &local)) return failure(errno);
    char text[64];
    if (!strftime(text, sizeof(text), "%Y-%m-%d %H:%M", &local)) return failure(EOVERFLOW);
    return lean_io_result_mk_ok(lean_mk_string(text));
}

lean_obj_res lls_terminal_width(void) {
    struct winsize size;
    unsigned w = ioctl(STDOUT_FILENO, TIOCGWINSZ, &size) == 0 ? size.ws_col : 0;
    return lean_usize_to_nat(w);
}

lean_obj_res lls_init_locale(void) {
    setlocale(LC_CTYPE, "");
    return lean_box(0);
}

lean_obj_res lls_cell_width(b_lean_obj_arg text) {
    const char *s = lean_string_cstr(text);
    size_t length = lean_string_size(text) - 1;
    locale_t fallback = (locale_t)0, previous = (locale_t)0;
    /* Output is UTF-8 even in a single-byte locale. Scope the width lookup so glob matching keeps its locale. */
    if (lean_string_len(text) != length && MB_CUR_MAX == 1) {
        fallback = newlocale(LC_CTYPE_MASK, "C.UTF-8", (locale_t)0);
        if (!fallback) fallback = newlocale(LC_CTYPE_MASK, "en_US.UTF-8", (locale_t)0);
        if (fallback) previous = uselocale(fallback);
    }
    size_t count = 0;
    for (size_t i = 0; i < length;) {
        unsigned char first = (unsigned char)s[i];
        uint32_t c = first < 128 ? first : lean_string_utf8_get_fast_cold(s, i, lean_string_size(text), first);
        int width = wcwidth((wchar_t)c);
        count += width >= 0 ? (unsigned)width : 1;
        i += first < 128 ? 1 : first < 224 ? 2 : first < 240 ? 3 : 4;
    }
    if (previous) uselocale(previous);
    if (fallback) freelocale(fallback);
    return lean_usize_to_nat(count);
}

uint8_t lls_matches(b_lean_obj_arg pattern, b_lean_obj_arg path) {
    char *name = path_string(path);
    if (!name) {
        if (errno == ENOMEM) lean_internal_panic_out_of_memory();
        return 0;  /* An embedded NUL cannot name a Unix directory entry. */
    }
    bool matched = fnmatch(lean_string_cstr(pattern), name, 0) == 0;
    free(name);
    return matched;
}

/* Snapshot checks keep file comparisons tied to the entries observed by the walker.
   Never block on a FIFO or follow a symlink substituted for a regular file. */

static int verify_file(int fd, b_lean_obj_arg info) {
    struct stat st;
    if (fstat(fd, &st) < 0) return errno;
    if (!S_ISREG(st.st_mode) ||
        (uint64_t)st.st_dev != lean_uint64_of_nat(lean_ctor_get(info, 3)) ||
        (uint64_t)st.st_ino != lean_uint64_of_nat(lean_ctor_get(info, 4)) ||
        (uint64_t)st.st_size != lean_uint64_of_nat(lean_ctor_get(info, 1)))
        return ESTALE;
#ifdef __APPLE__
    lean_object *time = timestamp(st.st_ctimespec);
#else
    lean_object *time = timestamp(st.st_ctim);
#endif
    bool equal = lean_int_dec_eq(time, lean_ctor_get(info, 10));
    lean_dec(time);
    return equal ? 0 : ESTALE;
}

static int open_entry(b_lean_obj_arg path, b_lean_obj_arg info) {
    char *name = path_string(path);
    if (!name) return -1;
    int fd = open(name, O_RDONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
    int code = errno;
    free(name);
    if (fd >= 0) {
        code = verify_file(fd, info);
        if (code) { close(fd); fd = -1; }
    }
    errno = code;
    return fd;
}

static ssize_t read_chunk(int fd, unsigned char *buf, size_t size) {
    size_t used = 0;
    while (used < size) {
        ssize_t n = read(fd, buf + used, size - used);
        if (n > 0) used += (size_t)n;
        else if (n == 0) break;
        else if (errno != EINTR) return -1;
    }
    return (ssize_t)used;
}

lean_obj_res lls_digest(b_lean_obj_arg path, b_lean_obj_arg info) {
    int fd = open_entry(path, info);
    if (fd < 0) return failure(errno);
    unsigned char buf[32768];
    uint64_t hash = UINT64_C(14695981039346656037);
    ssize_t n;
    while ((n = read_chunk(fd, buf, sizeof(buf))) > 0)
        for (ssize_t i = 0; i < n; ++i)
            hash = (hash ^ buf[i]) * UINT64_C(1099511628211);
    int code = n < 0 ? errno : verify_file(fd, info);
    close(fd);
    return code ? failure(code) : lean_io_result_mk_ok(lean_box_uint64(hash));
}

lean_obj_res lls_same_content(b_lean_obj_arg a, b_lean_obj_arg ai, b_lean_obj_arg b, b_lean_obj_arg bi) {
    int left = open_entry(a, ai);
    if (left < 0) return failure(errno);
    int right = open_entry(b, bi);
    int code = right < 0 ? errno : 0;
    bool equal = false;
    if (!code) {
        unsigned char x[32768], y[32768];
        for (;;) {
            ssize_t nx = read_chunk(left, x, sizeof(x));
            if (nx < 0) { code = errno; break; }
            ssize_t ny = read_chunk(right, y, sizeof(y));
            if (ny < 0) { code = errno; break; }
            if (nx != ny || memcmp(x, y, (size_t)nx)) break;
            if (nx == 0) { equal = true; break; }
        }
        if (!code) code = verify_file(left, ai);
        if (!code) code = verify_file(right, bi);
        close(right);
    }
    close(left);
    return code ? failure(code) : lean_io_result_mk_ok(lean_box(equal));
}

lean_obj_res lls_read_file(b_lean_obj_arg path) {
    char *name = path_string(path);
    if (!name) return failure(errno);
    FILE *file = fopen(name, "rb");
    int code = errno;
    free(name);
    if (!file) return failure(code);
    size_t used = 0, capacity = 8192;
    lean_object *data = lean_alloc_sarray(1, 0, capacity);
    for (;;) {
        used += fread(lean_sarray_cptr(data) + used, 1, capacity - used, file);
        if (ferror(file)) {
            code = errno;
            fclose(file);
            lean_dec(data);
            return failure(code);
        }
        if (feof(file)) break;
        capacity *= 2;
        lean_object *next = lean_alloc_sarray(1, 0, capacity);
        memcpy(lean_sarray_cptr(next), lean_sarray_cptr(data), used);
        lean_dec(data);
        data = next;
    }
    fclose(file);
    lean_sarray_set_size(data, used);
    return lean_io_result_mk_ok(data);
}
