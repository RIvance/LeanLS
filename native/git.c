/* Git's path arguments and NUL protocols carry arbitrary Unix bytes. Drain both
   output pipes while sending stdin so the child can stream a large ignore query. */
#define _POSIX_C_SOURCE 200809L
#include <lean/lean.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <unistd.h>

extern char **environ;

struct capture {
    char *data;
    size_t size, capacity;
};

static int receive(struct capture *out, int fd) {
    if (out->capacity - out->size < 8192) {
        size_t capacity = out->capacity ? out->capacity * 2 : 8192;
        char *data = realloc(out->data, capacity);
        if (!data) return -1;
        out->data = data;
        out->capacity = capacity;
    }
    ssize_t n = read(fd, out->data + out->size, out->capacity - out->size);
    if (n > 0) out->size += (size_t)n;
    return n > 0 ? 1 : (int)n;
}

static lean_object *take_bytes(struct capture *out) {
    lean_object *bytes = lean_alloc_sarray(1, out->size, out->size);
    if (out->size) memcpy(lean_sarray_cptr(bytes), out->data, out->size);
    return bytes;
}

static void close_fd(int *fd) {
    if (*fd >= 0) { close(*fd); *fd = -1; }
}

static int exchange(int fd[3][2], b_lean_obj_arg input, struct capture output[2]) {
    size_t sent = 0, length = lean_sarray_size(input);
    if (fcntl(fd[0][0], F_SETFL, O_NONBLOCK) < 0) return errno;
#ifdef SO_NOSIGPIPE
    int on = 1;
    if (setsockopt(fd[0][0], SOL_SOCKET, SO_NOSIGPIPE, &on, sizeof(on)) < 0) return errno;
#endif
    while (fd[0][0] >= 0 || fd[1][0] >= 0 || fd[2][0] >= 0) {
        if (sent == length) close_fd(&fd[0][0]);
        struct pollfd fds[] = {{fd[0][0], POLLOUT, 0}, {fd[1][0], POLLIN, 0}, {fd[2][0], POLLIN, 0}};
        if (fds[0].fd < 0 && fds[1].fd < 0 && fds[2].fd < 0) break;
        if (poll(fds, 3, -1) < 0) {
            if (errno == EINTR) continue;
            return errno;
        }
        if (fds[0].revents) {
#ifdef MSG_NOSIGNAL
            const int flags = MSG_NOSIGNAL;
#else
            const int flags = 0;
#endif
            ssize_t n = send(fds[0].fd, lean_sarray_cptr(input) + sent, length - sent, flags);
            if (n > 0) sent += (size_t)n;
            else if (errno == EPIPE || errno == ECONNRESET) close_fd(&fd[0][0]);
            else if (errno != EINTR && errno != EAGAIN) return errno;
        }
        for (int i = 1; i <= 2; ++i) {
            if (!fds[i].revents) continue;
            int result = receive(&output[i - 1], fds[i].fd);
            if (result == 0) close_fd(&fd[i][0]);
            else if (result < 0 && errno != EINTR) return errno;
        }
    }
    return 0;
}

lean_obj_res lls_git(b_lean_obj_arg args, b_lean_obj_arg input) {
    size_t count = lean_array_size(args);
    char **argv = calloc(count + 2, sizeof(char *));
    int fd[3][2] = {{-1,-1}, {-1,-1}, {-1,-1}};
    struct capture output[2] = {{0}, {0}};
    lean_object *result = NULL;
    int code = 0;
    if (!argv) { code = ENOMEM; goto cleanup; }
    argv[0] = "git";
    for (size_t i = 0; i < count; ++i) {
        lean_object *arg = lean_array_get_core(args, i);
        const char *data = (const char *)lean_sarray_cptr(arg);
        size_t size = lean_sarray_size(arg);
        if (memchr(data, 0, size)) { code = EINVAL; goto cleanup; }
        argv[i + 1] = strndup(data, size);
        if (!argv[i + 1]) { code = ENOMEM; goto cleanup; }
    }
    if (socketpair(AF_UNIX, SOCK_STREAM, 0, fd[0]) || pipe(fd[1]) || pipe(fd[2])) {
        code = errno;
        goto cleanup;
    }
    /* Keep all source descriptors distinct from dup2 destinations, even with a closed stdio fd. */
    for (int i = 0; i < 3; ++i) for (int j = 0; j < 2; ++j) {
        if (fd[i][j] < 3) {
            int copy = fcntl(fd[i][j], F_DUPFD, 3);
            if (copy < 0) { code = errno; goto cleanup; }
            close(fd[i][j]);
            fd[i][j] = copy;
        }
        if (fcntl(fd[i][j], F_SETFD, FD_CLOEXEC) < 0) { code = errno; goto cleanup; }
    }
    posix_spawn_file_actions_t actions;
    code = posix_spawn_file_actions_init(&actions);
    if (code) goto cleanup;
    for (int i = 0; i < 3 && !code; ++i)
        code = posix_spawn_file_actions_adddup2(&actions, fd[i][1], i);
    pid_t pid;
    if (!code) code = posix_spawnp(&pid, "git", &actions, NULL, argv, environ);
    posix_spawn_file_actions_destroy(&actions);
    if (code) goto cleanup;
    for (int i = 0; i < 3; ++i) close_fd(&fd[i][1]);
    code = exchange(fd, input, output);
    for (int i = 0; i < 3; ++i) close_fd(&fd[i][0]);
    int status;
    while (waitpid(pid, &status, 0) < 0) {
        if (errno == EINTR) continue;
        code = errno;
        break;
    }
    if (!code) {
        lean_object *reply = lean_alloc_ctor(0, 3, 0);
        lean_ctor_set(reply, 0, lean_usize_to_nat(WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status)));
        lean_ctor_set(reply, 1, take_bytes(&output[0]));
        lean_ctor_set(reply, 2, take_bytes(&output[1]));
        result = lean_io_result_mk_ok(reply);
    }
cleanup:
    for (int i = 0; i < 3; ++i) { close_fd(&fd[i][0]); close_fd(&fd[i][1]); }
    free(output[0].data);
    free(output[1].data);
    if (argv) for (size_t i = 1; i <= count; ++i) free(argv[i]);
    free(argv);
    return result ? result : lean_io_result_mk_error(lean_decode_io_error(code, NULL));
}
