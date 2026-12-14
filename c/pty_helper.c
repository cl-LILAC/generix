/*
 * c/pty_helper.c — Thin POSIX PTY subprocess helper for generix's Genera Presentation Shell.
 *
 * Uses openpty(3) + fork(2) + setsid(2) + TIOCSCTTY so real CLI tools (git, gcc, rg,
 * make, sbcl) stream line-buffered ANSI SGR output without blocking the Lisp desktop loop.
 * Built into build/libgenerix_pty.so (-std=c11 -Wall -Wextra -Werror).
 */

#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <pty.h>
#include <signal.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

/* Spawn SHELL_PATH -c CMD inside a new non-blocking PTY process group rooted at CWD.
 * Falls back to /bin/sh when SHELL_PATH is NULL/empty or fails to exec.
 * Returns master PTY fd (>= 0) and writes child pid to *out_pid, or returns -1 on error. */
int generix_pty_spawn_with_shell(const char *shell_path, const char *cmd, const char *cwd,
                                 int cols, int rows, int *out_pid) {
    if (!cmd || !out_pid) return -1;

    struct winsize ws;
    memset(&ws, 0, sizeof(ws));
    ws.ws_col = (unsigned short)(cols > 20 ? cols : 100);
    ws.ws_row = (unsigned short)(rows > 5 ? rows : 30);

    int master_fd = -1;
    int slave_fd = -1;
    if (openpty(&master_fd, &slave_fd, NULL, NULL, &ws) < 0) {
        return -1;
    }

    pid_t pid = fork();
    if (pid < 0) {
        close(master_fd);
        close(slave_fd);
        return -1;
    }

    if (pid == 0) {
        /* Child: own session + controlling TTY so kill(-pid, ...) cleans whole job tree */
        close(master_fd);
        setsid();
        ioctl(slave_fd, TIOCSCTTY, 0);

        dup2(slave_fd, STDIN_FILENO);
        dup2(slave_fd, STDOUT_FILENO);
        dup2(slave_fd, STDERR_FILENO);
        if (slave_fd > STDERR_FILENO) {
            close(slave_fd);
        }

        if (cwd && cwd[0] != '\0') {
            if (chdir(cwd) != 0) {
                /* keep inherited cwd if target invalid */
            }
        }
        setenv("TERM", "xterm-256color", 1);
        setenv("CLICOLOR_FORCE", "1", 1);

        if (shell_path && shell_path[0] != '\0') {
            execl(shell_path, shell_path, "-c", cmd, (char *)NULL);
        }
        execl("/bin/sh", "sh", "-c", cmd, (char *)NULL);
        _exit(127);
    }

    /* Parent */
    close(slave_fd);

    int flags = fcntl(master_fd, F_GETFL, 0);
    if (flags >= 0) {
        fcntl(master_fd, F_SETFL, flags | O_NONBLOCK);
    }
    int cflags = fcntl(master_fd, F_GETFD, 0);
    if (cflags >= 0) {
        fcntl(master_fd, F_SETFD, cflags | FD_CLOEXEC);
    }

    *out_pid = (int)pid;
    return master_fd;
}

/* Backwards-compatible wrapper spawning /bin/sh -c CMD. */
int generix_pty_spawn(const char *cmd, const char *cwd, int cols, int rows, int *out_pid) {
    return generix_pty_spawn_with_shell("/bin/sh", cmd, cwd, cols, rows, out_pid);
}

/* Non-blocking read from PTY master fd.
 * Returns: >0 bytes read, 0 if no data ready (EAGAIN), -1 on EOF/error. */
int generix_pty_read(int master_fd, uint8_t *buf, int cap) {
    if (master_fd < 0 || !buf || cap <= 0) return -1;
    ssize_t n = read(master_fd, buf, (size_t)cap);
    if (n > 0) return (int)n;
    if (n == 0) return -1;
    if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return 0;
    return -1; /* EIO on Linux PTY master when slave closes */
}

/* Non-blocking write to PTY master fd. Returns bytes written or -1. */
int generix_pty_write(int master_fd, const uint8_t *buf, int len) {
    if (master_fd < 0 || !buf || len <= 0) return -1;
    ssize_t n = write(master_fd, buf, (size_t)len);
    if (n >= 0) return (int)n;
    if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
    return -1;
}

/* Non-blocking waitpid(WNOHANG).
 * Returns: 0 still running, 1 exited (writes exit code to *out_code), -1 error. */
int generix_pty_wait(int pid, int *out_code) {
    if (pid <= 0) return -1;
    int status = 0;
    pid_t rc = waitpid((pid_t)pid, &status, WNOHANG);
    if (rc == 0) return 0;
    if (rc < 0) return -1;
    if (out_code) {
        if (WIFEXITED(status)) {
            *out_code = WEXITSTATUS(status);
        } else if (WIFSIGNALED(status)) {
            *out_code = 128 + WTERMSIG(status);
        } else {
            *out_code = 0;
        }
    }
    return 1;
}

/* Send SIGINT (sig=2) or SIGKILL (sig=9) to the entire PTY process group. */
void generix_pty_signal(int pid, int sig) {
    if (pid > 0) {
        kill(-((pid_t)pid), sig);
        kill((pid_t)pid, sig);
    }
}

void generix_pty_close(int master_fd) {
    if (master_fd >= 0) {
        close(master_fd);
    }
}
