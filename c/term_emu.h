#ifndef GENERIX_TERM_EMU_H
#define GENERIX_TERM_EMU_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct gx_term gx_term_t;

/* Painter configuration passed from Lisp (colors are 0xRRGGBB). */
typedef struct gx_term_paint_cfg {
    uint64_t font;       /* generix_font_t * (regular) */
    uint64_t font_bold;  /* generix_font_t * (bold, or same as font) */
    uint64_t draw_fn;    /* generix_font_draw_clipped function pointer */
    int32_t x, y;        /* top-left pixel of cell (0,0) */
    int32_t w, h;        /* viewport width and height in pixels */
    int32_t clip_x0, clip_y0, clip_x1, clip_y1;
    int32_t cell_w, cell_h;
    int32_t sel_active;
    int32_t sel_r0, sel_c0, sel_r1, sel_c1;
    uint32_t flags;      /* bit 0: focused */
    uint32_t fg, bg, cursor_bg, sel_bg;
    uint32_t ansi[16];
} gx_term_paint_cfg_t;

/* Poll return bitmask */
enum {
    GX_TERM_POLL_NONE   = 0,
    GX_TERM_POLL_DIRTY  = 1,
    GX_TERM_POLL_META   = 2,
    GX_TERM_POLL_EXITED = 4
};

/* Mode query bits */
enum {
    GX_TERM_MODE_DECCKM         = 1u << 0,
    GX_TERM_MODE_CURSOR_VISIBLE = 1u << 1,
    GX_TERM_MODE_ALT_SCREEN     = 1u << 2,
    GX_TERM_MODE_BRACKET_PASTE  = 1u << 3,
    GX_TERM_MODE_MOUSE_REPORT   = 1u << 4,
    GX_TERM_MODE_MOUSE_SGR      = 1u << 5
};

/* Paint cfg->flags bits (additive; bit 0 = focused) */
enum {
    GX_TERM_PAINT_FOCUSED     = 1u << 0,
    GX_TERM_PAINT_INCREMENTAL = 1u << 1
};

gx_term_t *generix_term_create(int cols, int rows);
void generix_term_destroy(gx_term_t *t);

/* Spawn executable with NULL-terminated argv (argv[0] = program) in cwd.
 * extra_env is an optional array of "KEY=VALUE" strings terminated by NULL.
 * Returns child PID (> 0) on success, -1 on error. */
int generix_term_spawn(gx_term_t *t, const char *const *argv,
                       const char *cwd, const char *const *extra_env);

/* Feed raw VT/UTF-8 bytes directly into the emulator (useful for tests/banners). */
void generix_term_feed(gx_term_t *t, const uint8_t *data, int len);

/* Non-blocking drain of PTY master fd + child waitpid check.
 * Returns GX_TERM_POLL_* bitmask. Zero heap allocations when idle. */
int generix_term_poll(gx_term_t *t);

/* Non-blocking write to PTY master fd. Resets scrollback offset to live tail. */
int generix_term_write(gx_term_t *t, const uint8_t *data, int len);

/* Resize grid and issue TIOCSWINSZ + SIGWINCH if PTY is active. */
void generix_term_resize(gx_term_t *t, int cols, int rows);

/* Scroll view offset (positive = up into history, negative = down toward live). */
int generix_term_scroll(gx_term_t *t, int delta_lines);
void generix_term_scroll_to_bottom(gx_term_t *t);
void generix_term_clear(gx_term_t *t, int clear_scrollback);

void generix_term_signal(gx_term_t *t, int sig);
void generix_term_close_pty(gx_term_t *t);

/* State inspection (all O(1), zero allocation) */
int generix_term_cols(const gx_term_t *t);
int generix_term_rows(const gx_term_t *t);
int generix_term_cursor_col(const gx_term_t *t);
int generix_term_cursor_row(const gx_term_t *t);
int generix_term_scroll_offset(const gx_term_t *t);
int generix_term_scrollback_count(const gx_term_t *t);
int generix_term_child_pid(const gx_term_t *t);
int generix_term_child_alive(const gx_term_t *t);
int generix_term_exit_code(const gx_term_t *t);
uint32_t generix_term_modes(const gx_term_t *t);
uint32_t generix_term_kitty_flags(const gx_term_t *t);
uint32_t generix_term_meta_seq(const gx_term_t *t);
int generix_term_osc133_exit_code(const gx_term_t *t);
const char *generix_term_title(const gx_term_t *t);
const char *generix_term_cwd(const gx_term_t *t);
const char *generix_term_osc7502(const gx_term_t *t);

/* Remote-session awareness. A terminal is remote while its PTY's foreground job
 * holds an interactive ssh/slogin/dbclient/telnet/mosh-client whose stdin is
 * this PTY, or else while the shell last reported a non-local OSC 7 host.
 * generix_term_poll() re-inspects the foreground job every 250 ms and raises
 * GX_TERM_POLL_META when the answer changes. */
const char *generix_term_remote_host(const gx_term_t *t); /* "" while local */
int generix_term_remote_p(const gx_term_t *t);
/* Inspect the foreground job now. Returns 1 when the remote host changed. */
int generix_term_probe_remote(gx_term_t *t);
/* Parse the NUL-separated /proc cmdline of a process named COMM. Returns 1 and
 * writes the destination host to OUT when it opens a remote shell, else 0. */
int generix_term_remote_from_cmdline(const char *comm, const char *cmdline, int len,
                                     char *out, int out_cap);

/* Read single view cell codepoint/attrs (row 0..rows-1, col 0..cols-1). */
uint32_t generix_term_cell_cp(const gx_term_t *t, int row, int col);
uint32_t generix_term_cell_fg(const gx_term_t *t, int row, int col);
uint32_t generix_term_cell_bg(const gx_term_t *t, int row, int col);
uint32_t generix_term_cell_attrs(const gx_term_t *t, int row, int col);

/* Extract UTF-8 text from view range [r0,c0]..[r1,c1] inclusive into out_buf.
 * Returns byte length written (excluding NUL). */
int generix_term_extract_text(const gx_term_t *t, int r0, int c0, int r1, int c1,
                              char *out_buf, int out_cap);

/* Paint visible terminal grid into premultiplied BGRA8888 canvas. */
void generix_term_paint(gx_term_t *t, uint8_t *bgra, int canvas_w, int canvas_h,
                        const gx_term_paint_cfg_t *cfg);

/* Dirty-row inspection (additive) */
int generix_term_dirty_row_count(const gx_term_t *t);
int generix_term_row_dirty(const gx_term_t *t, int row);

#ifdef __cplusplus
}
#endif

#endif
