#define _XOPEN_SOURCE 700
#define _DARWIN_C_SOURCE
#include <lean/lean.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <signal.h>
#include <stdint.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>

struct background_reply {
    int error;
    size_t length;
    unsigned char value[64];
};

static int64_t milliseconds(void) {
    struct timespec now;
    if (clock_gettime(CLOCK_MONOTONIC, &now) == -1) return -1;
    return (int64_t)now.tv_sec * 1000 + now.tv_nsec / 1000000;
}

static int read_background(int fd, struct background_reply *reply, unsigned budget) {
    static const char query[] = "\033]11;?\a";
    static const char prefix[] = "\033]11;";
    unsigned char frame[sizeof(reply->value)];
    int64_t start = milliseconds();
    if (start < 0) return errno;
    ssize_t sent = write(fd, query, sizeof(query) - 1);
    if (sent != sizeof(query) - 1) return sent < 0 ? errno : EIO;
    struct pollfd item = { .fd = fd, .events = POLLIN };
    for (;;) {
        int64_t now = milliseconds();
        if (now < 0) return errno;
        int64_t left = start + budget - now;
        if (left <= 0) return 0;
        int ready = poll(&item, 1, left > INT_MAX ? INT_MAX : (int)left);
        if (ready < 0 && errno == EINTR) continue;
        if (ready < 0) return errno;
        if (!ready) continue;
        if (!(item.revents & POLLIN)) return 0;
        int available = 0;
        if (ioctl(fd, FIONREAD, &available) == -1) return errno;
        if (available < (int)sizeof(prefix)) return 0;
        size_t header = sizeof(prefix) - 1;
        for (size_t i = 0; i < header; ++i) {
            unsigned char c;
            ssize_t n = read(fd, &c, 1);
            if (n < 0) return errno;
            if (!n || c != (unsigned char)prefix[i]) return 0;
        }
        /* One canonical read ends at BEL or the backslash in ST. Leave subsequent input queued. */
        ssize_t n = read(fd, frame, sizeof(frame));
        if (n < 0) return errno;
        if (!n) return 0;
        size_t end = (size_t)n;
        if (frame[end - 1] == '\a') --end;
        else if (end >= 2 && frame[end - 2] == '\033' && frame[end - 1] == '\\') end -= 2;
        else return 0;
        reply->length = end;
        memcpy(reply->value, frame, end);
        return 0;
    }
}

/* Only the foreground, single-threaded child changes tty modes. It defers signals until after restoration. */
static void probe(int fd, const struct termios *saved, struct background_reply *reply, unsigned budget) {
    sigset_t signals;
    sigfillset(&signals);
    if (sigprocmask(SIG_BLOCK, &signals, NULL) == -1) { reply->error = errno; return; }
    if (tcgetpgrp(fd) != getpgrp()) return;
    struct termios mode = *saved;
    mode.c_lflag &= ~(ICANON | ECHO | ECHONL);
    mode.c_cc[VMIN] = 0;
    mode.c_cc[VTIME] = 0;
    if (tcsetattr(fd, TCSANOW, &mode) == -1) { reply->error = errno; return; }
    int queued = 0;
    if (ioctl(fd, FIONREAD, &queued) == -1) reply->error = errno;
    else if (!queued) {
        mode = *saved;
        mode.c_lflag = (mode.c_lflag | ICANON | IEXTEN) & ~(ECHO | ECHONL);
        mode.c_cc[VEOL] = '\a';
        mode.c_cc[VEOL2] = '\\';
        if (tcsetattr(fd, TCSANOW, &mode) == -1) reply->error = errno;
        else reply->error = read_background(fd, reply, budget);
    }
    if (tcsetattr(fd, TCSANOW, saved) == -1) reply->error = errno;
}

static lean_obj_res failure(int code) {
    return lean_io_result_mk_error(lean_decode_io_error(code, NULL));
}

lean_obj_res lls_background_report(uint32_t budget) {
    struct stat in, out;
    if (tcgetpgrp(STDIN_FILENO) != getpgrp() || tcgetpgrp(STDOUT_FILENO) != getpgrp() ||
        fstat(STDIN_FILENO, &in) || fstat(STDOUT_FILENO, &out) || in.st_rdev != out.st_rdev)
        return lean_io_result_mk_ok(lean_box(0));
    int fd = open("/dev/tty", O_RDWR | O_NONBLOCK | O_NOCTTY | O_CLOEXEC);
    if (fd < 0) return failure(errno);
    struct termios saved;
    int code = 0;
    if (tcgetattr(fd, &saved) == -1) code = errno;
    if (code || !(saved.c_lflag & ICANON)) {
        close(fd);
        return code ? failure(code) : lean_io_result_mk_ok(lean_box(0));
    }
    int channel[2];
    if (pipe(channel) == -1) { code = errno; close(fd); return failure(code); }
    pid_t child = fork();
    struct background_reply reply = {0};
    if (child == 0) {
        close(channel[0]);
        probe(fd, &saved, &reply, budget);
        ssize_t sent = write(channel[1], &reply, sizeof(reply));
        _exit(sent == sizeof(reply) ? 0 : 1);
    }
    if (child < 0) code = errno;
    close(channel[1]);
    if (child > 0) {
        int status;
        pid_t done;
        do done = waitpid(child, &status, 0); while (done < 0 && errno == EINTR);
        if (done < 0) code = errno;
        else if (!WIFEXITED(status) || WEXITSTATUS(status)) {
            code = tcsetattr(fd, TCSANOW, &saved) == -1 ? errno : EIO;
        } else {
            ssize_t n;
            do n = read(channel[0], &reply, sizeof(reply)); while (n < 0 && errno == EINTR);
            code = n == sizeof(reply) ? reply.error : n < 0 ? errno : EIO;
        }
    }
    close(fd);
    close(channel[0]);
    if (code) return failure(code);
    if (!reply.length) return lean_io_result_mk_ok(lean_box(0));
    lean_object *value = lean_alloc_sarray(1, reply.length, reply.length);
    memcpy(lean_sarray_cptr(value), reply.value, reply.length);
    lean_object *some = lean_alloc_ctor(1, 1, 0);
    lean_ctor_set(some, 0, value);
    return lean_io_result_mk_ok(some);
}
