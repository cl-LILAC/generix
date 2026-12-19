#ifndef GENERIX_MICROBENCH_SERIAL_H
#define GENERIX_MICROBENCH_SERIAL_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define MB_POLL_IN   1u
#define MB_POLL_OUT  2u
#define MB_POLL_ERR  4u
#define MB_POLL_HUP  8u

/* Serial port lifecycle & I/O */
int mb_serial_open(const char *path, int baud);
int mb_serial_set_baud(int fd, int baud);
int mb_serial_close(int fd);
int mb_serial_read(int fd, uint8_t *buf, int cap);
int mb_serial_write(int fd, const uint8_t *buf, int len);
int mb_serial_flush(int fd);
int mb_serial_poll(const int *fds, int n, int timeout_ms, uint16_t *revents_out);

/* Modem control lines (ESP32 reset / bootloader) */
int mb_serial_set_lines(int fd, int dtr, int rts);
int mb_serial_get_lines(int fd, int *dtr_out, int *rts_out);
int mb_serial_pulse_reset(int fd);
int mb_serial_pulse_bootloader(int fd);

/* Timing, process liveness, PTY test helper, and TUI raw-mode helpers */
int64_t mb_monotonic_ms(void);
int mb_pid_alive(int pid);
int mb_open_pty_pair(int *master_fd, int *slave_fd, char *slave_path, int path_cap);
int mb_tty_enter_raw(int fd);
int mb_tty_leave_raw(int fd);
int mb_tty_size(int fd, int *rows_out, int *cols_out);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_MICROBENCH_SERIAL_H */
