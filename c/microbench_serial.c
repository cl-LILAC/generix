#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#define _POSIX_C_SOURCE 200809L

#include "microbench_serial.h"

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pty.h>
#include <signal.h>
#include <stdio.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/types.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>

static struct termios g_saved_tui_termios;
static int g_saved_tui_valid = 0;

static void sleep_ms(int ms) {
    if (ms <= 0) return;
    struct timespec ts;
    ts.tv_sec = ms / 1000;
    ts.tv_nsec = (long)(ms % 1000) * 1000000L;
    while (nanosleep(&ts, &ts) < 0 && errno == EINTR) {
        /* continue remaining interval */
    }
}

static speed_t map_baud(int baud) {
    switch (baud) {
        case 9600:    return B9600;
        case 19200:   return B19200;
        case 38400:   return B38400;
        case 57600:   return B57600;
        case 115200:  return B115200;
        case 230400:  return B230400;
#ifdef B460800
        case 460800:  return B460800;
#endif
#ifdef B500000
        case 500000:  return B500000;
#endif
#ifdef B576000
        case 576000:  return B576000;
#endif
#ifdef B921600
        case 921600:  return B921600;
#endif
#ifdef B1000000
        case 1000000: return B1000000;
#endif
#ifdef B1152000
        case 1152000: return B1152000;
#endif
#ifdef B1500000
        case 1500000: return B1500000;
#endif
#ifdef B2000000
        case 2000000: return B2000000;
#endif
        default:      return B115200;
    }
}

static int configure_serial_raw(int fd, int baud) {
    struct termios tio;
    memset(&tio, 0, sizeof(tio));
    if (tcgetattr(fd, &tio) < 0) return -1;
    speed_t spd = map_baud(baud);
    cfsetispeed(&tio, spd);
    cfsetospeed(&tio, spd);
    tio.c_iflag &= (tcflag_t)~(IGNBRK | BRKINT | PARMRK | ISTRIP |
                               INLCR | IGNCR | ICRNL | IXON | IXOFF | IXANY);
    tio.c_oflag &= (tcflag_t)~OPOST;
    tio.c_lflag &= (tcflag_t)~(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
    tio.c_cflag &= (tcflag_t)~(CSIZE | PARENB | CSTOPB);
    tio.c_cflag |= (CS8 | CREAD | CLOCAL);
    /* O_NONBLOCK + VMIN=1 returns EAGAIN on a quiet Linux tty. With
     * VMIN=0 a zero-length read is indistinguishable from a hangup. */
    tio.c_cc[VMIN] = 1;
    tio.c_cc[VTIME] = 0;
    if (tcsetattr(fd, TCSANOW, &tio) < 0) return -1;
    return 0;
}

int mb_serial_open(const char *path, int baud) {
    if (!path || !path[0]) return -1;
    int fd = open(path, O_RDWR | O_NOCTTY | O_NONBLOCK | O_CLOEXEC);
    if (fd < 0) return -1;
    if (isatty(fd)) {
        if (configure_serial_raw(fd, baud > 0 ? baud : 115200) < 0) {
            close(fd);
            return -1;
        }
        /* Keep queued boot logs and replies. Only an explicit
         * mb_serial_flush should discard pending data. */
    }
    return fd;
}

int mb_serial_set_baud(int fd, int baud) {
    if (fd < 0 || baud <= 0) return -1;
    if (!isatty(fd)) return 0;
    return configure_serial_raw(fd, baud);
}

int mb_serial_close(int fd) {
    if (fd < 0) return 0;
    return close(fd);
}

int mb_serial_read(int fd, uint8_t *buf, int cap) {
    if (fd < 0 || !buf || cap <= 0) return -1;
    /* Bounce through C stack memory so read(2) never hits EFAULT on an SBCL
     * gencgc PROT_READ write-barrier page (especially 32-bit x86). */
    uint8_t tmp[4096];
    int want = cap < (int)sizeof(tmp) ? cap : (int)sizeof(tmp);
    for (;;) {
        ssize_t n = read(fd, tmp, (size_t)want);
        if (n < 0) {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) return -2;
            return -1;
        }
        if (n > 0) {
            memcpy(buf, tmp, (size_t)n);
            volatile uint8_t *p = tmp;
            for (ssize_t i = 0; i < n; i++) p[i] = 0;
        }
        return (int)n;
    }
}

int mb_serial_write(int fd, const uint8_t *buf, int len) {
    if (fd < 0 || !buf || len <= 0) return -1;
    for (;;) {
        ssize_t n = write(fd, buf, (size_t)len);
        if (n < 0) {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) return -2;
            return -1;
        }
        return (int)n;
    }
}

int mb_serial_flush(int fd) {
    if (fd < 0) return -1;
    if (!isatty(fd)) return 0;
    return tcflush(fd, TCIOFLUSH) < 0 ? -1 : 0;
}

int mb_serial_poll(const int *fds, int n, int timeout_ms, uint16_t *revents_out) {
    struct pollfd pfds[64];
    if (n <= 0 || !fds || !revents_out) return 0;
    if (n > 64) n = 64;
    for (int i = 0; i < n; i++) {
        pfds[i].fd = fds[i];
        pfds[i].events = (fds[i] >= 0) ? POLLIN : 0;
        pfds[i].revents = 0;
    }
    int rc = poll(pfds, (nfds_t)n, timeout_ms);
    if (rc < 0) {
        if (errno == EINTR) {
            for (int i = 0; i < n; i++) revents_out[i] = 0;
            return 0;
        }
        return -1;
    }
    for (int i = 0; i < n; i++) {
        uint16_t m = 0;
        if (pfds[i].revents & POLLIN) m |= MB_POLL_IN;
        if (pfds[i].revents & POLLOUT) m |= MB_POLL_OUT;
        if (pfds[i].revents & (POLLERR | POLLNVAL)) m |= MB_POLL_ERR;
        if (pfds[i].revents & POLLHUP) m |= MB_POLL_HUP;
        revents_out[i] = m;
    }
    return rc;
}

int mb_serial_set_lines(int fd, int dtr, int rts) {
    if (fd < 0) return -1;
    int status = 0;
    if (ioctl(fd, TIOCMGET, &status) < 0) return -1;
    if (dtr == 1) status |= TIOCM_DTR;
    else if (dtr == 0) status &= ~TIOCM_DTR;
    if (rts == 1) status |= TIOCM_RTS;
    else if (rts == 0) status &= ~TIOCM_RTS;
    return ioctl(fd, TIOCMSET, &status) < 0 ? -1 : 0;
}

int mb_serial_get_lines(int fd, int *dtr_out, int *rts_out) {
    if (fd < 0) return -1;
    int status = 0;
    if (ioctl(fd, TIOCMGET, &status) < 0) return -1;
    if (dtr_out) *dtr_out = (status & TIOCM_DTR) ? 1 : 0;
    if (rts_out) *rts_out = (status & TIOCM_RTS) ? 1 : 0;
    return 0;
}

int mb_serial_pulse_reset(int fd) {
    /* Standard ESP32 EN pulse: pull EN low via RTS=1 (with DTR=0), release RTS=0. */
    if (mb_serial_set_lines(fd, 0, 1) < 0) return -1;
    sleep_ms(100);
    if (mb_serial_set_lines(fd, 0, 0) < 0) return -1;
    sleep_ms(50);
    return 0;
}

int mb_serial_pulse_bootloader(int fd) {
    /* Standard ESP32 auto-program transistor sequence (IO0=DTR, EN=RTS). */
    if (mb_serial_set_lines(fd, 0, 1) < 0) return -1;
    sleep_ms(100);
    if (mb_serial_set_lines(fd, 1, 0) < 0) return -1;
    sleep_ms(50);
    if (mb_serial_set_lines(fd, 0, 0) < 0) return -1;
    return 0;
}

int64_t mb_monotonic_ms(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) < 0) return 0;
    return (int64_t)ts.tv_sec * 1000 + (int64_t)(ts.tv_nsec / 1000000);
}

int mb_pid_alive(int pid) {
    if (pid <= 0) return 0;
    if (kill((pid_t)pid, 0) == 0) return 1;
    return (errno == EPERM) ? 1 : 0;
}

int mb_open_pty_pair(int *master_fd, int *slave_fd, char *slave_path, int path_cap) {
    if (!master_fd || !slave_fd) return -1;
    int m = -1, s = -1;
    char name[256];
    memset(name, 0, sizeof(name));
    if (openpty(&m, &s, name, NULL, NULL) < 0) return -1;
    int fl = fcntl(m, F_GETFL, 0);
    if (fl >= 0) (void)fcntl(m, F_SETFL, fl | O_NONBLOCK);
    (void)fcntl(m, F_SETFD, FD_CLOEXEC);
    (void)fcntl(s, F_SETFD, FD_CLOEXEC);
    (void)configure_serial_raw(m, 115200);
    (void)configure_serial_raw(s, 115200);
    *master_fd = m;
    *slave_fd = s;
    if (slave_path && path_cap > 0) {
        snprintf(slave_path, (size_t)path_cap, "%s", name);
    }
    return 0;
}

int mb_tty_enter_raw(int fd) {
    struct termios raw;
    if (tcgetattr(fd, &g_saved_tui_termios) < 0) return -1;
    g_saved_tui_valid = 1;
    raw = g_saved_tui_termios;
    raw.c_iflag &= (tcflag_t)~(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON);
    raw.c_oflag &= (tcflag_t)~(OPOST);
    raw.c_lflag &= (tcflag_t)~(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
    raw.c_cflag &= (tcflag_t)~(CSIZE | PARENB);
    raw.c_cflag |= CS8;
    raw.c_cc[VMIN] = 0;
    raw.c_cc[VTIME] = 0;
    return tcsetattr(fd, TCSAFLUSH, &raw) < 0 ? -1 : 0;
}

int mb_tty_leave_raw(int fd) {
    if (!g_saved_tui_valid) return 0;
    g_saved_tui_valid = 0;
    return tcsetattr(fd, TCSAFLUSH, &g_saved_tui_termios) < 0 ? -1 : 0;
}

int mb_tty_size(int fd, int *rows_out, int *cols_out) {
    struct winsize ws;
    memset(&ws, 0, sizeof(ws));
    if (ioctl(fd, TIOCGWINSZ, &ws) < 0) return -1;
    if (rows_out) *rows_out = ws.ws_row > 0 ? (int)ws.ws_row : 24;
    if (cols_out) *cols_out = ws.ws_col > 0 ? (int)ws.ws_col : 80;
    return 0;
}
