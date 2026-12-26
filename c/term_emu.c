/*
 * c/term_emu.c — Self-contained C11 VT100/xterm-256color/truecolor + Kitty
 * keyboard + OSC 7/133/7502 PTY terminal emulator & BGRA cell painter for
 * Generix Super-Workbench (Lisp Shell / glish and Terminal modes).
 *
 * Built into build/libgenerix_term.so (-std=c11 -O2 -Wall -Wextra -Werror -lutil).
 */

#define _GNU_SOURCE
#include "term_emu.h"

#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <pty.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/ioctl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

enum {
    TERM_MIN_COLS = 10,
    TERM_MAX_COLS = 512,
    TERM_MIN_ROWS = 4,
    TERM_MAX_ROWS = 256,
    TERM_SB_MAX   = 4000,
    TERM_MAX_PARAMS = 16,
    TERM_OSC_CAP  = 1024,
    TERM_KITTY_STACK = 16,
    TERM_READ_CHUNK = 8192,
    TERM_MAX_POLL_BYTES = 65536,
    TERM_REMOTE_HOST_CAP = 96,
    TERM_REMOTE_MAX_VISITS = 32,
    TERM_REMOTE_MAX_DEPTH = 5,
    TERM_REMOTE_MAX_ARGS = 64
};

/* How often the poll loop re-inspects the PTY's foreground job. */
#define TERM_REMOTE_PROBE_NS 250000000ull

enum {
    COL_DEFAULT = 0u,
    COL_PALETTE = 1u << 24,
    COL_RGB     = 2u << 24
};

enum {
    ATTR_BOLD      = 1u << 0,
    ATTR_FAINT     = 1u << 1,
    ATTR_ITALIC    = 1u << 2,
    ATTR_UNDERLINE = 1u << 3,
    ATTR_INVERSE   = 1u << 4,
    ATTR_HIDDEN    = 1u << 5,
    ATTR_STRIKE    = 1u << 6
};

typedef struct gx_cell {
    uint32_t cp;
    uint32_t fg;
    uint32_t bg;
    uint16_t attrs;
    uint16_t pad;
} gx_cell_t;

typedef struct gx_sb_line {
    gx_cell_t *cells;
    int len;
} gx_sb_line_t;

typedef enum vt_state {
    VT_GROUND = 0,
    VT_ESC,
    VT_ESC_INTER,
    VT_CSI_ENTRY,
    VT_CSI_PARAM,
    VT_OSC,
    VT_OSC_ESC,
    VT_STRING_IGNORE,
    VT_STRING_ESC
} vt_state_t;

typedef struct saved_cursor {
    int col, row;
    uint32_t fg, bg;
    uint16_t attrs;
    int wrap_pending;
} saved_cursor_t;

struct gx_term {
    int cols, rows;
    gx_cell_t *grid;
    gx_cell_t *alt_grid;

    /* Scrollback ring buffer */
    gx_sb_line_t *sb;
    int sb_head;   /* next slot to write */
    int sb_count;  /* valid lines in ring (<= TERM_SB_MAX) */
    int scroll_offset;

    /* Cursor & attributes */
    int cur_col, cur_row;
    int wrap_pending;
    int scroll_top, scroll_bottom;
    uint32_t fg, bg;
    uint16_t attrs;
    saved_cursor_t saved_main;
    saved_cursor_t saved_alt;

    /* Modes */
    int alt_screen;
    int decckm;
    int cursor_visible;
    int auto_wrap;
    int bracket_paste;
    int mouse_report;
    int mouse_sgr;
    uint32_t kitty_stack[TERM_KITTY_STACK];
    int kitty_depth;

    /* VT parser state */
    vt_state_t state;
    char csi_prefix;
    char csi_inter;
    int params[TERM_MAX_PARAMS];
    int param_count;
    int cur_param;
    int param_has_digit;
    char osc_buf[TERM_OSC_CAP];
    int osc_len;

    /* UTF-8 decoder state */
    uint32_t utf8_cp;
    int utf8_remain;

    /* Metadata from OSC 0/2/7/133/7502 */
    char title[256];
    char cwd[512];
    char osc7502[512];
    int osc133_exit;
    uint32_t meta_seq;
    int dirty;
    int meta_dirty;

    /* PTY subprocess */
    int master_fd;
    pid_t child_pid;
    int child_alive;
    int exit_code;
    uint8_t read_buf[TERM_READ_CHUNK];

    /* Remote-session awareness. fg_remote is the destination of an interactive
     * remote-login client in the PTY's foreground job; osc7_host is a non-local
     * host reported by OSC 7; remote_host is the published value. */
    char pts_name[32];
    char fg_remote[TERM_REMOTE_HOST_CAP];
    char osc7_host[TERM_REMOTE_HOST_CAP];
    char remote_host[TERM_REMOTE_HOST_CAP];
    uint64_t remote_probe_ns;

    /* Per-row dirty tracking & retained viewport pixel cache */
    uint8_t *row_dirty;
    int full_dirty;
    uint32_t *cache_bgra;
    int cache_w, cache_h;

    /* Last paint configuration snapshot for incremental diffing */
    int paint_valid;
    int last_incremental;
    uint64_t last_font;
    uint64_t last_font_bold;
    uint64_t last_draw_fn;
    int last_x, last_y, last_w, last_h;
    int last_canvas_w, last_canvas_h;
    const uint8_t *last_bgra_ptr;
    int last_cell_w, last_cell_h;
    int last_sel_active;
    int last_sel_r0, last_sel_c0, last_sel_r1, last_sel_c1;
    uint32_t last_focused;
    uint32_t last_fg, last_bg, last_cursor_bg, last_sel_bg;
    uint32_t last_ansi[16];
    int last_cur_row, last_cur_col, last_cursor_vis;
    int last_scroll_offset, last_alt_screen;
    int reg_mono_ok, bld_mono_ok;
};

typedef int (*gx_draw_clipped_fn)(void *font, uint8_t *buf, int w, int h,
                                  int x, int y, uint32_t rgba, const char *text,
                                  int x0, int y0, int x1, int y1);

static inline void mark_view_row_dirty(gx_term_t *t, int view_r) {
    if (t->row_dirty && view_r >= 0 && view_r < t->rows) {
        t->row_dirty[view_r] = 1;
    }
}

static inline void mark_row_dirty(gx_term_t *t, int live_r) {
    int off = t->alt_screen ? 0 : t->scroll_offset;
    mark_view_row_dirty(t, live_r + off);
    t->dirty = 1;
}

static inline void mark_all_rows_dirty(gx_term_t *t) {
    if (t->row_dirty && t->rows > 0) {
        memset(t->row_dirty, 1, (size_t)t->rows);
    }
    t->full_dirty = 1;
    t->dirty = 1;
}

static inline gx_cell_t blank_cell(uint32_t fg, uint32_t bg) {
    gx_cell_t c;
    c.cp = ' ';
    c.fg = fg;
    c.bg = bg;
    c.attrs = 0;
    c.pad = 0;
    return c;
}

static inline gx_cell_t *cell_at(gx_term_t *t, int r, int c) {
    return &t->grid[(size_t)r * (size_t)t->cols + (size_t)c];
}

static void clear_row(gx_term_t *t, int r, int c0, int c1) {
    if (r < 0 || r >= t->rows) return;
    if (c0 < 0) c0 = 0;
    if (c1 > t->cols) c1 = t->cols;
    gx_cell_t b = blank_cell(COL_DEFAULT, t->bg);
    for (int c = c0; c < c1; ++c) {
        *cell_at(t, r, c) = b;
    }
    mark_row_dirty(t, r);
}

static void clear_all_rows(gx_term_t *t) {
    for (int r = 0; r < t->rows; ++r) clear_row(t, r, 0, t->cols);
    mark_all_rows_dirty(t);
}

static void sb_clear(gx_term_t *t) {
    if (t->sb) {
        for (int i = 0; i < TERM_SB_MAX; ++i) {
            free(t->sb[i].cells);
            t->sb[i].cells = NULL;
            t->sb[i].len = 0;
        }
    }
    t->sb_count = 0;
    t->sb_head = 0;
    t->scroll_offset = 0;
}

static void sb_push_row(gx_term_t *t, const gx_cell_t *row_cells, int cols) {
    if (!t->sb || cols <= 0) return;
    gx_sb_line_t *slot = &t->sb[t->sb_head];
    if (slot->len != cols) {
        gx_cell_t *nc = (gx_cell_t *)realloc(slot->cells, (size_t)cols * sizeof(gx_cell_t));
        if (!nc) return;
        slot->cells = nc;
        slot->len = cols;
    }
    memcpy(slot->cells, row_cells, (size_t)cols * sizeof(gx_cell_t));
    t->sb_head = (t->sb_head + 1) % TERM_SB_MAX;
    if (t->sb_count < TERM_SB_MAX) t->sb_count++;
    if (t->scroll_offset > 0) {
        if (t->scroll_offset < t->sb_count) {
            t->scroll_offset++;
        }
        mark_all_rows_dirty(t);
    }
}

static const gx_sb_line_t *sb_get_from_oldest(const gx_term_t *t, int idx) {
    if (idx < 0 || idx >= t->sb_count) return NULL;
    int oldest = (t->sb_head - t->sb_count + TERM_SB_MAX) % TERM_SB_MAX;
    return &t->sb[(oldest + idx) % TERM_SB_MAX];
}

static void scroll_up_region(gx_term_t *t, int top, int bottom, int n) {
    if (top < 0) top = 0;
    if (bottom >= t->rows) bottom = t->rows - 1;
    if (top > bottom || n <= 0) return;
    int span = bottom - top + 1;
    if (n > span) n = span;

    if (!t->alt_screen && top == 0 && bottom == t->rows - 1) {
        for (int i = 0; i < n; ++i) {
            sb_push_row(t, cell_at(t, i, 0), t->cols);
        }
    }
    if (n < span) {
        memmove(cell_at(t, top, 0),
                cell_at(t, top + n, 0),
                (size_t)(span - n) * (size_t)t->cols * sizeof(gx_cell_t));
    }
    for (int r = bottom - n + 1; r <= bottom; ++r) {
        clear_row(t, r, 0, t->cols);
    }
    for (int r = top; r <= bottom; ++r) {
        mark_row_dirty(t, r);
    }
}

static void scroll_down_region(gx_term_t *t, int top, int bottom, int n) {
    if (top < 0) top = 0;
    if (bottom >= t->rows) bottom = t->rows - 1;
    if (top > bottom || n <= 0) return;
    int span = bottom - top + 1;
    if (n > span) n = span;
    if (n < span) {
        memmove(cell_at(t, top + n, 0),
                cell_at(t, top, 0),
                (size_t)(span - n) * (size_t)t->cols * sizeof(gx_cell_t));
    }
    for (int r = top; r < top + n; ++r) {
        clear_row(t, r, 0, t->cols);
    }
    for (int r = top; r <= bottom; ++r) {
        mark_row_dirty(t, r);
    }
}

static void pty_reply(gx_term_t *t, const char *s) {
    if (t->master_fd >= 0 && s) {
        size_t len = strlen(s);
        ssize_t ignored = write(t->master_fd, s, len);
        (void)ignored;
    }
}

static void save_cursor(gx_term_t *t) {
    saved_cursor_t *sc = t->alt_screen ? &t->saved_alt : &t->saved_main;
    sc->col = t->cur_col;
    sc->row = t->cur_row;
    sc->fg = t->fg;
    sc->bg = t->bg;
    sc->attrs = t->attrs;
    sc->wrap_pending = t->wrap_pending;
}

static void restore_cursor(gx_term_t *t) {
    const saved_cursor_t *sc = t->alt_screen ? &t->saved_alt : &t->saved_main;
    t->cur_col = sc->col < t->cols ? sc->col : t->cols - 1;
    t->cur_row = sc->row < t->rows ? sc->row : t->rows - 1;
    if (t->cur_col < 0) t->cur_col = 0;
    if (t->cur_row < 0) t->cur_row = 0;
    t->fg = sc->fg;
    t->bg = sc->bg;
    t->attrs = sc->attrs;
    t->wrap_pending = sc->wrap_pending;
}

static void enter_alt_screen(gx_term_t *t, int save_cur) {
    if (t->alt_screen) return;
    if (save_cur) save_cursor(t);
    gx_cell_t *tmp = t->grid;
    t->grid = t->alt_grid;
    t->alt_grid = tmp;
    t->alt_screen = 1;
    t->scroll_offset = 0;
    t->scroll_top = 0;
    t->scroll_bottom = t->rows - 1;
    t->cur_col = 0;
    t->cur_row = 0;
    t->wrap_pending = 0;
    clear_all_rows(t);
}

static void leave_alt_screen(gx_term_t *t, int restore_cur) {
    if (!t->alt_screen) return;
    gx_cell_t *tmp = t->grid;
    t->grid = t->alt_grid;
    t->alt_grid = tmp;
    t->alt_screen = 0;
    t->scroll_top = 0;
    t->scroll_bottom = t->rows - 1;
    if (restore_cur) restore_cursor(t);
    mark_all_rows_dirty(t);
}

static void term_reset(gx_term_t *t) {
    if (t->alt_screen) leave_alt_screen(t, 0);
    t->cur_col = 0;
    t->cur_row = 0;
    t->wrap_pending = 0;
    t->scroll_top = 0;
    t->scroll_bottom = t->rows - 1;
    t->fg = COL_DEFAULT;
    t->bg = COL_DEFAULT;
    t->attrs = 0;
    t->decckm = 0;
    t->cursor_visible = 1;
    t->auto_wrap = 1;
    t->bracket_paste = 0;
    t->mouse_report = 0;
    t->mouse_sgr = 0;
    t->kitty_depth = 0;
    t->scroll_offset = 0;
    clear_all_rows(t);
    t->dirty = 1;
}

static void linefeed(gx_term_t *t) {
    t->wrap_pending = 0;
    if (t->cur_row == t->scroll_bottom) {
        scroll_up_region(t, t->scroll_top, t->scroll_bottom, 1);
    } else if (t->cur_row < t->rows - 1) {
        t->cur_row++;
    }
}

static void put_char(gx_term_t *t, uint32_t cp) {
    if (cp < 0x20 || cp == 0x7f) return;
    if (t->wrap_pending) {
        t->wrap_pending = 0;
        t->cur_col = 0;
        linefeed(t);
    }
    if (t->cur_row < 0) t->cur_row = 0;
    if (t->cur_row >= t->rows) t->cur_row = t->rows - 1;
    if (t->cur_col < 0) t->cur_col = 0;
    if (t->cur_col >= t->cols) t->cur_col = t->cols - 1;

    gx_cell_t *c = cell_at(t, t->cur_row, t->cur_col);
    c->cp = cp;
    c->fg = t->fg;
    c->bg = t->bg;
    c->attrs = t->attrs;
    mark_row_dirty(t, t->cur_row);

    if (t->cur_col + 1 >= t->cols) {
        if (t->auto_wrap) t->wrap_pending = 1;
    } else {
        t->cur_col++;
    }
}

static int csi_param(const gx_term_t *t, int idx, int def) {
    if (idx < 0 || idx >= t->param_count || t->params[idx] <= 0) return def;
    return t->params[idx];
}

static int csi_param_raw(const gx_term_t *t, int idx, int def) {
    if (idx < 0 || idx >= t->param_count || t->params[idx] < 0) return def;
    return t->params[idx];
}

static void apply_sgr(gx_term_t *t) {
    if (t->param_count == 0) {
        t->fg = COL_DEFAULT;
        t->bg = COL_DEFAULT;
        t->attrs = 0;
        return;
    }
    for (int i = 0; i < t->param_count; ++i) {
        int p = t->params[i] < 0 ? 0 : t->params[i];
        if (p == 0) {
            t->fg = COL_DEFAULT;
            t->bg = COL_DEFAULT;
            t->attrs = 0;
        } else if (p == 1) {
            t->attrs |= ATTR_BOLD;
        } else if (p == 2) {
            t->attrs |= ATTR_FAINT;
        } else if (p == 3) {
            t->attrs |= ATTR_ITALIC;
        } else if (p == 4) {
            t->attrs |= ATTR_UNDERLINE;
        } else if (p == 7) {
            t->attrs |= ATTR_INVERSE;
        } else if (p == 8) {
            t->attrs |= ATTR_HIDDEN;
        } else if (p == 9) {
            t->attrs |= ATTR_STRIKE;
        } else if (p == 21 || p == 22) {
            t->attrs &= (uint16_t)~(ATTR_BOLD | ATTR_FAINT);
        } else if (p == 23) {
            t->attrs &= (uint16_t)~ATTR_ITALIC;
        } else if (p == 24) {
            t->attrs &= (uint16_t)~ATTR_UNDERLINE;
        } else if (p == 27) {
            t->attrs &= (uint16_t)~ATTR_INVERSE;
        } else if (p == 28) {
            t->attrs &= (uint16_t)~ATTR_HIDDEN;
        } else if (p == 29) {
            t->attrs &= (uint16_t)~ATTR_STRIKE;
        } else if (p >= 30 && p <= 37) {
            t->fg = COL_PALETTE | (uint32_t)(p - 30);
        } else if (p == 39) {
            t->fg = COL_DEFAULT;
        } else if (p >= 40 && p <= 47) {
            t->bg = COL_PALETTE | (uint32_t)(p - 40);
        } else if (p == 49) {
            t->bg = COL_DEFAULT;
        } else if (p >= 90 && p <= 97) {
            t->fg = COL_PALETTE | (uint32_t)(8 + p - 90);
        } else if (p >= 100 && p <= 107) {
            t->bg = COL_PALETTE | (uint32_t)(8 + p - 100);
        } else if ((p == 38 || p == 48) && i + 1 < t->param_count) {
            int mode = t->params[i + 1];
            uint32_t *dst = (p == 38) ? &t->fg : &t->bg;
            if (mode == 5 && i + 2 < t->param_count) {
                int idx = t->params[i + 2];
                if (idx >= 0 && idx <= 255) *dst = COL_PALETTE | (uint32_t)idx;
                i += 2;
            } else if (mode == 2 && i + 4 < t->param_count) {
                int r = t->params[i + 2] & 255;
                int g = t->params[i + 3] & 255;
                int b = t->params[i + 4] & 255;
                *dst = COL_RGB | ((uint32_t)r << 16) | ((uint32_t)g << 8) | (uint32_t)b;
                i += 4;
            }
        }
    }
}

static void apply_dec_private_mode(gx_term_t *t, int mode, int set) {
    switch (mode) {
    case 1: t->decckm = set; break;
    case 7: t->auto_wrap = set; break;
    case 25: t->cursor_visible = set; t->dirty = 1; break;
    case 47:
    case 1047:
        if (set) enter_alt_screen(t, 0); else leave_alt_screen(t, 0);
        t->dirty = 1;
        break;
    case 1049:
        if (set) enter_alt_screen(t, 1); else leave_alt_screen(t, 1);
        t->dirty = 1;
        break;
    case 1000:
    case 1002:
    case 1003:
        t->mouse_report = set ? mode : 0;
        break;
    case 1006:
        t->mouse_sgr = set;
        break;
    case 2004:
        t->bracket_paste = set;
        break;
    default:
        break;
    }
}

static void dispatch_csi(gx_term_t *t, char final) {
    /* Finalize trailing parameter */
    if (t->param_has_digit || t->param_count > 0) {
        if (t->param_count < TERM_MAX_PARAMS) {
            t->params[t->param_count++] = t->param_has_digit ? t->cur_param : -1;
        }
    }

    /* Kitty keyboard protocol: CSI > flags u, CSI < n u, CSI = flags;mode u, CSI ? u */
    if (final == 'u' && (t->csi_prefix == '>' || t->csi_prefix == '<' ||
                         t->csi_prefix == '=' || t->csi_prefix == '?')) {
        if (t->csi_prefix == '>') {
            uint32_t flags = (uint32_t)csi_param_raw(t, 0, 0);
            if (t->kitty_depth < TERM_KITTY_STACK) {
                t->kitty_stack[t->kitty_depth++] = flags;
            } else {
                t->kitty_stack[TERM_KITTY_STACK - 1] = flags;
            }
        } else if (t->csi_prefix == '<') {
            int n = csi_param(t, 0, 1);
            if (n >= t->kitty_depth) t->kitty_depth = 0;
            else t->kitty_depth -= n;
        } else if (t->csi_prefix == '=') {
            uint32_t flags = (uint32_t)csi_param_raw(t, 0, 0);
            int mode = csi_param(t, 1, 1);
            if (t->kitty_depth == 0) t->kitty_stack[t->kitty_depth++] = 0;
            uint32_t *top = &t->kitty_stack[t->kitty_depth - 1];
            if (mode == 2) *top |= flags;
            else if (mode == 3) *top &= ~flags;
            else *top = flags;
        } else if (t->csi_prefix == '?') {
            uint32_t cur = t->kitty_depth > 0 ? t->kitty_stack[t->kitty_depth - 1] : 0;
            char rep[32];
            snprintf(rep, sizeof(rep), "\x1b[?%uu", (unsigned)cur);
            pty_reply(t, rep);
        }
        return;
    }

    if (t->csi_prefix == '?') {
        if (final == 'h' || final == 'l') {
            int set = (final == 'h');
            for (int i = 0; i < t->param_count; ++i) {
                if (t->params[i] > 0) apply_dec_private_mode(t, t->params[i], set);
            }
        }
        return;
    }

    if (t->csi_prefix != 0) return;

    int n, r, c;
    switch (final) {
    case 'A': /* CUU */
        n = csi_param(t, 0, 1);
        t->wrap_pending = 0;
        t->cur_row -= n;
        if (t->cur_row < t->scroll_top) t->cur_row = t->scroll_top;
        t->dirty = 1;
        break;
    case 'B': /* CUD */
        n = csi_param(t, 0, 1);
        t->wrap_pending = 0;
        t->cur_row += n;
        if (t->cur_row > t->scroll_bottom) t->cur_row = t->scroll_bottom;
        t->dirty = 1;
        break;
    case 'C': /* CUF */
        n = csi_param(t, 0, 1);
        t->wrap_pending = 0;
        t->cur_col += n;
        if (t->cur_col >= t->cols) t->cur_col = t->cols - 1;
        t->dirty = 1;
        break;
    case 'D': /* CUB */
        n = csi_param(t, 0, 1);
        t->wrap_pending = 0;
        t->cur_col -= n;
        if (t->cur_col < 0) t->cur_col = 0;
        t->dirty = 1;
        break;
    case 'E': /* CNL */
        n = csi_param(t, 0, 1);
        t->wrap_pending = 0;
        t->cur_col = 0;
        t->cur_row += n;
        if (t->cur_row >= t->rows) t->cur_row = t->rows - 1;
        t->dirty = 1;
        break;
    case 'F': /* CPL */
        n = csi_param(t, 0, 1);
        t->wrap_pending = 0;
        t->cur_col = 0;
        t->cur_row -= n;
        if (t->cur_row < 0) t->cur_row = 0;
        t->dirty = 1;
        break;
    case 'G':
    case '`': /* CHA */
        c = csi_param(t, 0, 1) - 1;
        t->wrap_pending = 0;
        if (c < 0) c = 0;
        if (c >= t->cols) c = t->cols - 1;
        t->cur_col = c;
        t->dirty = 1;
        break;
    case 'd': /* VPA */
        r = csi_param(t, 0, 1) - 1;
        t->wrap_pending = 0;
        if (r < 0) r = 0;
        if (r >= t->rows) r = t->rows - 1;
        t->cur_row = r;
        t->dirty = 1;
        break;
    case 'H':
    case 'f': /* CUP / HVP */
        r = csi_param(t, 0, 1) - 1;
        c = csi_param(t, 1, 1) - 1;
        t->wrap_pending = 0;
        if (r < 0) r = 0;
        if (r >= t->rows) r = t->rows - 1;
        if (c < 0) c = 0;
        if (c >= t->cols) c = t->cols - 1;
        t->cur_row = r;
        t->cur_col = c;
        t->dirty = 1;
        break;
    case 'J': /* ED */
        n = csi_param_raw(t, 0, 0);
        if (n == 0) {
            clear_row(t, t->cur_row, t->cur_col, t->cols);
            for (int row = t->cur_row + 1; row < t->rows; ++row) clear_row(t, row, 0, t->cols);
        } else if (n == 1) {
            for (int row = 0; row < t->cur_row; ++row) clear_row(t, row, 0, t->cols);
            clear_row(t, t->cur_row, 0, t->cur_col + 1);
        } else if (n == 2) {
            clear_all_rows(t);
        } else if (n == 3) {
            sb_clear(t);
            clear_all_rows(t);
        }
        t->dirty = 1;
        break;
    case 'K': /* EL */
        n = csi_param_raw(t, 0, 0);
        if (n == 0) clear_row(t, t->cur_row, t->cur_col, t->cols);
        else if (n == 1) clear_row(t, t->cur_row, 0, t->cur_col + 1);
        else if (n == 2) clear_row(t, t->cur_row, 0, t->cols);
        t->dirty = 1;
        break;
    case '@': /* ICH */
        n = csi_param(t, 0, 1);
        if (n > t->cols - t->cur_col) n = t->cols - t->cur_col;
        if (n > 0) {
            gx_cell_t *row = cell_at(t, t->cur_row, 0);
            int rem = t->cols - t->cur_col - n;
            if (rem > 0) memmove(&row[t->cur_col + n], &row[t->cur_col], (size_t)rem * sizeof(gx_cell_t));
            clear_row(t, t->cur_row, t->cur_col, t->cur_col + n);
            t->dirty = 1;
        }
        break;
    case 'P': /* DCH */
        n = csi_param(t, 0, 1);
        if (n > t->cols - t->cur_col) n = t->cols - t->cur_col;
        if (n > 0) {
            gx_cell_t *row = cell_at(t, t->cur_row, 0);
            int rem = t->cols - t->cur_col - n;
            if (rem > 0) memmove(&row[t->cur_col], &row[t->cur_col + n], (size_t)rem * sizeof(gx_cell_t));
            clear_row(t, t->cur_row, t->cols - n, t->cols);
            t->dirty = 1;
        }
        break;
    case 'X': /* ECH */
        n = csi_param(t, 0, 1);
        clear_row(t, t->cur_row, t->cur_col, t->cur_col + n);
        t->dirty = 1;
        break;
    case 'L': /* IL */
        if (t->cur_row >= t->scroll_top && t->cur_row <= t->scroll_bottom) {
            scroll_down_region(t, t->cur_row, t->scroll_bottom, csi_param(t, 0, 1));
            t->dirty = 1;
        }
        break;
    case 'M': /* DL */
        if (t->cur_row >= t->scroll_top && t->cur_row <= t->scroll_bottom) {
            scroll_up_region(t, t->cur_row, t->scroll_bottom, csi_param(t, 0, 1));
            t->dirty = 1;
        }
        break;
    case 'S': /* SU */
        scroll_up_region(t, t->scroll_top, t->scroll_bottom, csi_param(t, 0, 1));
        t->dirty = 1;
        break;
    case 'T': /* SD */
        scroll_down_region(t, t->scroll_top, t->scroll_bottom, csi_param(t, 0, 1));
        t->dirty = 1;
        break;
    case 'm': /* SGR */
        apply_sgr(t);
        break;
    case 'r': /* DECSTBM */ {
        int top = csi_param(t, 0, 1) - 1;
        int bot = csi_param(t, 1, t->rows) - 1;
        if (top < 0) top = 0;
        if (bot >= t->rows) bot = t->rows - 1;
        if (top < bot) {
            t->scroll_top = top;
            t->scroll_bottom = bot;
            t->cur_col = 0;
            t->cur_row = 0;
            t->wrap_pending = 0;
        }
        break;
    }
    case 's': save_cursor(t); break;
    case 'u': restore_cursor(t); t->dirty = 1; break;
    case 'n': /* DSR */ {
        int q = csi_param_raw(t, 0, 0);
        if (q == 5) {
            pty_reply(t, "\x1b[0n");
        } else if (q == 6) {
            char rep[32];
            snprintf(rep, sizeof(rep), "\x1b[%d;%dR", t->cur_row + 1, t->cur_col + 1);
            pty_reply(t, rep);
        }
        break;
    }
    case 'c': /* DA1 */
        pty_reply(t, "\x1b[?62;22c");
        break;
    default:
        break;
    }
}

/* ---------------------------------------------------------------------------
 * Remote-session awareness
 *
 * A terminal is "remote" while the PTY's foreground job contains an interactive
 * remote-login client (ssh, slogin, dbclient, telnet, mosh-client) whose stdin
 * is this PTY, or, failing that, while the shell last reported a non-local host
 * through OSC 7. The locally observed client always wins, so terminal output
 * can add a remote indication but can never clear or rename a detected one.
 * ------------------------------------------------------------------------- */

typedef struct remote_client {
    const char *comm;     /* /proc/<pid>/comm */
    const char *arg_opts; /* short options that take a value (NULL: mosh-client) */
    const char *no_shell; /* short options that mean "no remote shell here" */
} remote_client_t;

static const remote_client_t REMOTE_CLIENTS[] = {
    { "ssh",         "BbcDEeFIiJLlmOoPpQRSWw", "fGNOQVW" },
    { "slogin",      "BbcDEeFIiJLlmOoPpQRSWw", "fGNOQVW" },
    { "dbclient",    "BbcIiJKLlmopRW",         "fNVW" },
    { "telnet",      "beklnSX",                "" },
    { "mosh-client", NULL,                     NULL }
};

static const remote_client_t *remote_client_for(const char *comm) {
    for (size_t i = 0; i < sizeof(REMOTE_CLIENTS) / sizeof(REMOTE_CLIENTS[0]); ++i) {
        if (strcmp(comm, REMOTE_CLIENTS[i].comm) == 0) return &REMOTE_CLIENTS[i];
    }
    return NULL;
}

/* Copy up to N bytes of SRC into OUT as printable ASCII (it ends up in UI labels). */
static void copy_host_label(const char *src, size_t n, char *out, size_t cap) {
    size_t j = 0;
    for (size_t i = 0; i < n && src[i] && j + 1 < cap; ++i) {
        unsigned char c = (unsigned char)src[i];
        out[j++] = (c > 0x20 && c < 0x7f) ? (char)c : '?';
    }
    out[j] = '\0';
}

/* Copy the host of a [scheme://][user@]host[:port] destination into OUT. */
static void copy_remote_host(const char *dest, char *out, size_t cap) {
    const char *h = dest;
    int url = 0;
    const char *scheme = strstr(h, "://");
    if (scheme) {
        h = scheme + 3;
        url = 1;
    }
    const char *at = strrchr(h, '@');
    if (at) h = at + 1;
    size_t n;
    const char *rb = h[0] == '[' ? strchr(h, ']') : NULL;
    if (rb) {
        ++h;
        n = (size_t)(rb - h);
    } else {
        /* A bare colon may belong to an IPv6 literal, so only URLs drop ":port". */
        n = strcspn(h, url ? ":/," : "/,");
    }
    copy_host_label(h, n, out, cap);
    if (out[0] == '\0') snprintf(out, cap, "remote");
}

/* Destination of an ssh-style ARGV. Returns 1 with the host in OUT, or 0 when
 * the invocation opens no remote shell (tunnel, control command, no host). */
static int parse_login_argv(const remote_client_t *rc, int argc, char *const *argv,
                            char *out, size_t cap) {
    for (int i = 1; i < argc; ++i) {
        const char *a = argv[i];
        if (a[0] != '-' || a[1] == '\0') {
            copy_remote_host(a, out, cap);
            return 1;
        }
        if (a[1] == '-') {
            if (a[2] != '\0') continue; /* --long-option */
            if (i + 1 >= argc) return 0;
            copy_remote_host(argv[i + 1], out, cap);
            return 1;
        }
        for (const char *p = a + 1; *p; ++p) {
            if (strchr(rc->no_shell, *p)) return 0;
            if (strchr(rc->arg_opts, *p)) {
                if (p[1] == '\0') ++i; /* value is the next word */
                break;                 /* otherwise the rest of the cluster is the value */
            }
        }
    }
    return 0;
}

/* mosh execs `mosh-client "-# <mosh arguments> |" ADDRESS PORT`. The user's
 * destination is the first non-option word of that "-#" comment. */
static int parse_mosh_argv(int argc, char *const *argv, char *out, size_t cap) {
    char flat[512];
    size_t off = 0;
    flat[0] = '\0';
    for (int i = 1; i < argc; ++i) {
        int n = snprintf(flat + off, sizeof(flat) - off, "%s%s", i > 1 ? " " : "", argv[i]);
        if (n < 0 || (size_t)n >= sizeof(flat) - off) break;
        off += (size_t)n;
    }
    const char *dest = NULL, *addr = NULL;
    int in_comment = 0, seen_bar = 0, take_next = 0, skip_next = 0;
    char *save = NULL;
    for (char *tok = strtok_r(flat, " ", &save); tok; tok = strtok_r(NULL, " ", &save)) {
        if (!in_comment && !seen_bar && !addr && strcmp(tok, "-#") == 0) {
            in_comment = 1;
        } else if (in_comment) {
            if (strcmp(tok, "|") == 0) {
                in_comment = 0;
                seen_bar = 1;
            } else if (dest) {
                /* remote command words */
            } else if (take_next) {
                dest = tok;
            } else if (skip_next) {
                skip_next = 0;
            } else if (strcmp(tok, "--") == 0) {
                take_next = 1;
            } else if (tok[0] == '-') {
                skip_next = strcmp(tok, "-p") == 0;
            } else {
                dest = tok;
            }
        } else if (!addr && tok[0] != '-') {
            addr = tok;
        }
    }
    if (!dest) dest = addr;
    if (!dest) return 0;
    copy_remote_host(dest, out, cap);
    return 1;
}

int generix_term_remote_from_cmdline(const char *comm, const char *cmdline, int len,
                                     char *out, int out_cap) {
    if (!out || out_cap <= 1) return 0;
    out[0] = '\0';
    if (!comm || !cmdline || len <= 0) return 0;
    const remote_client_t *rc = remote_client_for(comm);
    if (!rc) return 0;

    char buf[2048];
    size_t n = (size_t)len < sizeof(buf) - 1 ? (size_t)len : sizeof(buf) - 1;
    memcpy(buf, cmdline, n);
    buf[n] = '\0';
    char *argv[TERM_REMOTE_MAX_ARGS];
    int argc = 0;
    for (size_t i = 0; i < n && argc < TERM_REMOTE_MAX_ARGS; i += strlen(buf + i) + 1) {
        argv[argc++] = buf + i;
    }
    int ok = rc->arg_opts ? parse_login_argv(rc, argc, argv, out, (size_t)out_cap)
                          : parse_mosh_argv(argc, argv, out, (size_t)out_cap);
    if (!ok) out[0] = '\0';
    return ok;
}

/* Read /proc/<pid>/<leaf> into BUF, always NUL-terminated. Returns bytes read or -1. */
static ssize_t proc_read(pid_t pid, const char *leaf, char *buf, size_t cap) {
    char path[80];
    snprintf(path, sizeof(path), "/proc/%d/%s", (int)pid, leaf);
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return -1;
    size_t off = 0;
    while (off + 1 < cap) {
        ssize_t n = read(fd, buf + off, cap - 1 - off);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) break;
        off += (size_t)n;
    }
    close(fd);
    buf[off] = '\0';
    return (ssize_t)off;
}

/* 1 when PID reads its stdin from this terminal's PTY. A client that pipes its
 * stdin (git, rsync, scp transports) is not an interactive session. */
static int proc_stdin_on_pty(const gx_term_t *t, pid_t pid) {
    char path[48], link[64];
    snprintf(path, sizeof(path), "/proc/%d/fd/0", (int)pid);
    ssize_t n = readlink(path, link, sizeof(link) - 1);
    /* Another user's client (doas ssh) cannot be inspected; trust the job. */
    if (n < 0) return errno == EACCES;
    link[n] = '\0';
    return t->pts_name[0] != '\0' && strcmp(link, t->pts_name) == 0;
}

/* Find an interactive remote-login client in the PTY's foreground job: the
 * group leader or one of its descendants (wrappers such as autossh, sshpass or
 * a lease runner). Writes its destination to OUT, or "" when the job is local. */
static void probe_foreground_remote(const gx_term_t *t, char *out, size_t cap) {
    out[0] = '\0';
    if (t->master_fd < 0 || !t->child_alive || t->child_pid <= 0) return;
    pid_t fg = tcgetpgrp(t->master_fd);
    if (fg <= 0) return;
    pid_t fg_sid = getsid(fg);

    pid_t queue[TERM_REMOTE_MAX_VISITS];
    unsigned char depth[TERM_REMOTE_MAX_VISITS];
    int head = 0, tail = 0;
    queue[tail] = fg;
    depth[tail++] = 0;

    char buf[2048];
    char leaf[48];
    while (head < tail) {
        pid_t pid = queue[head];
        int d = depth[head++];
        ssize_t n = proc_read(pid, "comm", buf, 64);
        if (n > 0) {
            buf[strcspn(buf, "\n")] = '\0';
            const remote_client_t *rc = remote_client_for(buf);
            /* A descendant counts when it is in the foreground group, or left the
             * session for a private controlling TTY (sshpass) yet kept our stdin. */
            if (rc && (d == 0 || getpgid(pid) == fg || getsid(pid) != fg_sid)
                && proc_stdin_on_pty(t, pid)) {
                n = proc_read(pid, "cmdline", buf, sizeof(buf));
                if (n > 0 && generix_term_remote_from_cmdline(rc->comm, buf, (int)n, out, (int)cap)) {
                    return;
                }
            }
        }
        if (d >= TERM_REMOTE_MAX_DEPTH) continue;
        snprintf(leaf, sizeof(leaf), "task/%d/children", (int)pid);
        n = proc_read(pid, leaf, buf, sizeof(buf));
        if (n <= 0) continue;
        const char *p = buf;
        while (tail < TERM_REMOTE_MAX_VISITS) {
            char *end = NULL;
            long child = strtol(p, &end, 10);
            if (end == p || child <= 0) break;
            queue[tail] = (pid_t)child;
            depth[tail++] = (unsigned char)(d + 1);
            p = end;
        }
    }
}

/* 1 when HOST names this machine: empty, localhost, the local hostname, or a
 * container-style "<name>.<local hostname>" (distrobox). */
static int host_is_local(const char *host) {
    if (host[0] == '\0') return 1;
    size_t hs = strcspn(host, ".");
    if (hs == 9 && strncasecmp(host, "localhost", 9) == 0) return 1;

    char local[256];
    if (gethostname(local, sizeof(local)) != 0) return 0;
    local[sizeof(local) - 1] = '\0';
    size_t ls = strcspn(local, ".");
    if (ls == 0) return 0;
    size_t hl = strlen(host), ll = strlen(local);
    if (host[hs] == '.' && local[ls] == '.') {
        if (strcasecmp(host, local) == 0) return 1; /* both qualified */
    } else if (hs == ls && strncasecmp(host, local, ls) == 0) {
        return 1;
    }
    if (hl > ll + 1 && host[hl - ll - 1] == '.' && strcasecmp(host + hl - ll, local) == 0) return 1;
    if (hl > ls + 1 && host[hl - ls - 1] == '.' && strncasecmp(host + hl - ls, local, ls) == 0) return 1;
    return 0;
}

/* Publish the effective remote host; flags a metadata change when it moved. */
static int remote_publish(gx_term_t *t) {
    const char *eff = t->fg_remote[0] ? t->fg_remote : t->osc7_host;
    if (strcmp(eff, t->remote_host) == 0) return 0;
    snprintf(t->remote_host, sizeof(t->remote_host), "%s", eff);
    t->meta_seq++;
    t->meta_dirty = 1;
    return 1;
}

static int remote_refresh(gx_term_t *t) {
    char found[TERM_REMOTE_HOST_CAP];
    probe_foreground_remote(t, found, sizeof(found));
    if (strcmp(found, t->fg_remote) != 0) {
        snprintf(t->fg_remote, sizeof(t->fg_remote), "%s", found);
        /* A host reported before the foreground job changed is stale. */
        t->osc7_host[0] = '\0';
    }
    return remote_publish(t);
}

static void remote_note_osc7_host(gx_term_t *t, const char *host, size_t len) {
    char label[TERM_REMOTE_HOST_CAP];
    copy_host_label(host, len, label, sizeof(label));
    if (host_is_local(label)) label[0] = '\0';
    snprintf(t->osc7_host, sizeof(t->osc7_host), "%s", label);
    remote_publish(t);
}

static uint64_t mono_ns(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) return 0;
    return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

static void url_decode_path(const char *src, char *dst, size_t cap) {
    size_t j = 0;
    for (size_t i = 0; src[i] && j + 1 < cap; ++i) {
        if (src[i] == '%' && isxdigit((unsigned char)src[i + 1]) && isxdigit((unsigned char)src[i + 2])) {
            char hex[3] = { src[i + 1], src[i + 2], 0 };
            dst[j++] = (char)strtol(hex, NULL, 16);
            i += 2;
        } else {
            dst[j++] = src[i];
        }
    }
    dst[j] = '\0';
}

static void dispatch_osc(gx_term_t *t) {
    t->osc_buf[t->osc_len < TERM_OSC_CAP ? t->osc_len : TERM_OSC_CAP - 1] = '\0';
    char *semi = strchr(t->osc_buf, ';');
    if (!semi) return;
    *semi = '\0';
    int code = atoi(t->osc_buf);
    const char *payload = semi + 1;

    if (code == 0 || code == 2) {
        snprintf(t->title, sizeof(t->title), "%s", payload);
        t->meta_seq++;
        t->meta_dirty = 1;
    } else if (code == 7) {
        /* OSC 7: file://hostname/path/to/dir */
        const char *p = payload;
        if (strncmp(p, "file://", 7) == 0) {
            const char *slash = strchr(p + 7, '/');
            if (slash) {
                url_decode_path(slash, t->cwd, sizeof(t->cwd));
                remote_note_osc7_host(t, p + 7, (size_t)(slash - (p + 7)));
                t->meta_seq++;
                t->meta_dirty = 1;
            }
        }
    } else if (code == 133) {
        if (payload[0] == 'D' && payload[1] == ';') {
            t->osc133_exit = atoi(payload + 2);
            t->meta_seq++;
            t->meta_dirty = 1;
        }
    } else if (code == 7502) {
        snprintf(t->osc7502, sizeof(t->osc7502), "%s", payload);
        t->meta_seq++;
        t->meta_dirty = 1;
    }
}

static void handle_control_byte(gx_term_t *t, uint8_t ch) {
    switch (ch) {
    case 0x07: /* BEL */
        break;
    case 0x08: /* BS */
        t->wrap_pending = 0;
        if (t->cur_col > 0) t->cur_col--;
        t->dirty = 1;
        break;
    case 0x09: /* HT */
        t->wrap_pending = 0;
        t->cur_col = (t->cur_col / 8 + 1) * 8;
        if (t->cur_col >= t->cols) t->cur_col = t->cols - 1;
        t->dirty = 1;
        break;
    case 0x0A:
    case 0x0B:
    case 0x0C: /* LF / VT / FF */
        linefeed(t);
        t->dirty = 1;
        break;
    case 0x0D: /* CR */
        t->wrap_pending = 0;
        t->cur_col = 0;
        t->dirty = 1;
        break;
    case 0x1B: /* ESC */
        t->state = VT_ESC;
        break;
    default:
        break;
    }
}

static void feed_byte(gx_term_t *t, uint8_t b) {
    /* UTF-8 continuation inside ground state */
    if (t->state == VT_GROUND && t->utf8_remain > 0) {
        if ((b & 0xC0) == 0x80) {
            t->utf8_cp = (t->utf8_cp << 6) | (uint32_t)(b & 0x3F);
            if (--t->utf8_remain == 0) {
                put_char(t, t->utf8_cp);
            }
            return;
        } else {
            /* Broken sequence: reset and process current byte normally */
            t->utf8_remain = 0;
        }
    }

    switch (t->state) {
    case VT_GROUND:
        if (b < 0x20 || b == 0x7F) {
            handle_control_byte(t, b);
        } else if (b < 0x80) {
            put_char(t, (uint32_t)b);
        } else if ((b & 0xE0) == 0xC0) {
            t->utf8_cp = (uint32_t)(b & 0x1F);
            t->utf8_remain = 1;
        } else if ((b & 0xF0) == 0xE0) {
            t->utf8_cp = (uint32_t)(b & 0x0F);
            t->utf8_remain = 2;
        } else if ((b & 0xF8) == 0xF0) {
            t->utf8_cp = (uint32_t)(b & 0x07);
            t->utf8_remain = 3;
        }
        break;

    case VT_ESC:
        if (b == '[') {
            t->state = VT_CSI_ENTRY;
            t->csi_prefix = 0;
            t->csi_inter = 0;
            t->param_count = 0;
            t->cur_param = 0;
            t->param_has_digit = 0;
        } else if (b == ']') {
            t->state = VT_OSC;
            t->osc_len = 0;
        } else if (b == 'P' || b == '_' || b == '^' || b == 'X') {
            t->state = VT_STRING_IGNORE;
        } else if (b == '(' || b == ')' || b == '*' || b == '+' || b == '#') {
            t->state = VT_ESC_INTER;
        } else {
            switch (b) {
            case '7': save_cursor(t); break;
            case '8': restore_cursor(t); t->dirty = 1; break;
            case 'D': linefeed(t); t->dirty = 1; break;
            case 'E': t->cur_col = 0; linefeed(t); t->dirty = 1; break;
            case 'M': /* RI: reverse index */
                t->wrap_pending = 0;
                if (t->cur_row == t->scroll_top) {
                    scroll_down_region(t, t->scroll_top, t->scroll_bottom, 1);
                } else if (t->cur_row > 0) {
                    t->cur_row--;
                }
                t->dirty = 1;
                break;
            case 'c': term_reset(t); break;
            default: break;
            }
            t->state = VT_GROUND;
        }
        break;

    case VT_ESC_INTER:
        t->state = VT_GROUND;
        break;

    case VT_CSI_ENTRY:
        if (b == '?' || b == '>' || b == '<' || b == '=') {
            t->csi_prefix = (char)b;
            t->state = VT_CSI_PARAM;
            break;
        }
        t->state = VT_CSI_PARAM;
        /* fall through to param handling */
        /* FALLTHROUGH */
    case VT_CSI_PARAM:
        if (b >= '0' && b <= '9') {
            if (t->cur_param < 100000) t->cur_param = t->cur_param * 10 + (b - '0');
            t->param_has_digit = 1;
        } else if (b == ';' || b == ':') {
            if (t->param_count < TERM_MAX_PARAMS) {
                t->params[t->param_count++] = t->param_has_digit ? t->cur_param : -1;
            }
            t->cur_param = 0;
            t->param_has_digit = 0;
        } else if (b >= 0x20 && b <= 0x2F) {
            t->csi_inter = (char)b;
        } else if (b >= 0x40 && b <= 0x7E) {
            dispatch_csi(t, (char)b);
            t->state = VT_GROUND;
        } else if (b == 0x1B) {
            t->state = VT_ESC;
        } else if (b < 0x20) {
            handle_control_byte(t, b);
        } else {
            t->state = VT_GROUND;
        }
        break;

    case VT_OSC:
        if (b == 0x07) {
            dispatch_osc(t);
            t->state = VT_GROUND;
        } else if (b == 0x1B) {
            t->state = VT_OSC_ESC;
        } else if (t->osc_len + 1 < TERM_OSC_CAP) {
            t->osc_buf[t->osc_len++] = (char)b;
        }
        break;

    case VT_OSC_ESC:
        if (b == '\\') {
            dispatch_osc(t);
            t->state = VT_GROUND;
        } else {
            t->state = VT_GROUND;
        }
        break;

    case VT_STRING_IGNORE:
        if (b == 0x07) t->state = VT_GROUND;
        else if (b == 0x1B) t->state = VT_STRING_ESC;
        break;

    case VT_STRING_ESC:
        t->state = (b == '\\') ? VT_GROUND : VT_STRING_IGNORE;
        break;
    }
}

gx_term_t *generix_term_create(int cols, int rows) {
    if (cols < TERM_MIN_COLS) cols = TERM_MIN_COLS;
    if (cols > TERM_MAX_COLS) cols = TERM_MAX_COLS;
    if (rows < TERM_MIN_ROWS) rows = TERM_MIN_ROWS;
    if (rows > TERM_MAX_ROWS) rows = TERM_MAX_ROWS;

    gx_term_t *t = (gx_term_t *)calloc(1, sizeof(*t));
    if (!t) return NULL;
    t->cols = cols;
    t->rows = rows;
    t->grid = (gx_cell_t *)calloc((size_t)cols * (size_t)rows, sizeof(gx_cell_t));
    t->alt_grid = (gx_cell_t *)calloc((size_t)cols * (size_t)rows, sizeof(gx_cell_t));
    t->sb = (gx_sb_line_t *)calloc(TERM_SB_MAX, sizeof(gx_sb_line_t));
    t->row_dirty = (uint8_t *)calloc((size_t)rows, 1);
    if (!t->grid || !t->alt_grid || !t->sb || !t->row_dirty) {
        free(t->grid);
        free(t->alt_grid);
        free(t->sb);
        free(t->row_dirty);
        free(t);
        return NULL;
    }
    t->master_fd = -1;
    t->child_pid = -1;
    t->osc133_exit = 0;
    term_reset(t);
    return t;
}

void generix_term_close_pty(gx_term_t *t) {
    if (!t) return;
    if (t->child_pid > 0 && t->child_alive) {
        kill(-t->child_pid, SIGHUP);
        kill(t->child_pid, SIGHUP);
    }
    if (t->master_fd >= 0) {
        close(t->master_fd);
        t->master_fd = -1;
    }
    t->pts_name[0] = '\0';
    t->fg_remote[0] = '\0';
    t->osc7_host[0] = '\0';
    remote_publish(t);
    if (t->child_pid > 0) {
        int status = 0;
        pid_t rc = waitpid(t->child_pid, &status, WNOHANG);
        if (rc == 0) {
            kill(-t->child_pid, SIGKILL);
            waitpid(t->child_pid, &status, 0);
        }
        t->child_alive = 0;
        t->child_pid = -1;
    }
}

void generix_term_destroy(gx_term_t *t) {
    if (!t) return;
    generix_term_close_pty(t);
    if (t->sb) {
        for (int i = 0; i < TERM_SB_MAX; ++i) free(t->sb[i].cells);
        free(t->sb);
    }
    free(t->row_dirty);
    free(t->cache_bgra);
    free(t->grid);
    free(t->alt_grid);
    free(t);
}

int generix_term_spawn(gx_term_t *t, const char *const *argv,
                       const char *cwd, const char *const *extra_env) {
    if (!t || !argv || !argv[0]) return -1;
    generix_term_close_pty(t);

    struct winsize ws;
    memset(&ws, 0, sizeof(ws));
    ws.ws_col = (unsigned short)t->cols;
    ws.ws_row = (unsigned short)t->rows;

    int master_fd = -1, slave_fd = -1;
    if (openpty(&master_fd, &slave_fd, NULL, NULL, &ws) < 0) return -1;

    pid_t pid = fork();
    if (pid < 0) {
        close(master_fd);
        close(slave_fd);
        return -1;
    }

    if (pid == 0) {
        close(master_fd);
        setsid();
        ioctl(slave_fd, TIOCSCTTY, 0);
        dup2(slave_fd, STDIN_FILENO);
        dup2(slave_fd, STDOUT_FILENO);
        dup2(slave_fd, STDERR_FILENO);
        if (slave_fd > STDERR_FILENO) close(slave_fd);

        /* Reset signals to default in child */
        signal(SIGINT, SIG_DFL);
        signal(SIGQUIT, SIG_DFL);
        signal(SIGTSTP, SIG_DFL);
        signal(SIGTTIN, SIG_DFL);
        signal(SIGTTOU, SIG_DFL);
        signal(SIGCHLD, SIG_DFL);
        signal(SIGPIPE, SIG_DFL);

        if (cwd && cwd[0] != '\0') {
            if (chdir(cwd) != 0) { /* keep inherited cwd */ }
        }
        setenv("TERM", "xterm-256color", 1);
        setenv("COLORTERM", "truecolor", 1);
        setenv("GENERIX_TERMINAL", "1", 1);
        if (extra_env) {
            for (int i = 0; extra_env[i]; ++i) {
                const char *eq = strchr(extra_env[i], '=');
                if (eq && eq > extra_env[i]) {
                    size_t klen = (size_t)(eq - extra_env[i]);
                    char *k = (char *)malloc(klen + 1);
                    if (k) {
                        memcpy(k, extra_env[i], klen);
                        k[klen] = '\0';
                        setenv(k, eq + 1, 1);
                        free(k);
                    }
                }
            }
        }
        execvp(argv[0], (char *const *)argv);
        _exit(127);
    }

    close(slave_fd);
    int fl = fcntl(master_fd, F_GETFL, 0);
    if (fl >= 0) fcntl(master_fd, F_SETFL, fl | O_NONBLOCK);
    int cfl = fcntl(master_fd, F_GETFD, 0);
    if (cfl >= 0) fcntl(master_fd, F_SETFD, cfl | FD_CLOEXEC);

    t->master_fd = master_fd;
    t->child_pid = pid;
    t->child_alive = 1;
    t->exit_code = 0;
    unsigned int pty_number = 0;
    if (ioctl(master_fd, TIOCGPTN, &pty_number) == 0) {
        snprintf(t->pts_name, sizeof(t->pts_name), "/dev/pts/%u", pty_number);
    }
    t->remote_probe_ns = mono_ns();
    if (cwd && cwd[0] != '\0') {
        snprintf(t->cwd, sizeof(t->cwd), "%s", cwd);
    }
    return (int)pid;
}

void generix_term_feed(gx_term_t *t, const uint8_t *data, int len) {
    if (!t || !data || len <= 0) return;
    for (int i = 0; i < len; ++i) feed_byte(t, data[i]);
}

int generix_term_poll(gx_term_t *t) {
    if (!t) return GX_TERM_POLL_NONE;
    int flags = GX_TERM_POLL_NONE;
    int total = 0;

    if (t->master_fd >= 0) {
        while (total < TERM_MAX_POLL_BYTES) {
            ssize_t n = read(t->master_fd, t->read_buf, sizeof(t->read_buf));
            if (n > 0) {
                for (ssize_t i = 0; i < n; ++i) feed_byte(t, t->read_buf[i]);
                total += (int)n;
            } else if (n == 0) {
                close(t->master_fd);
                t->master_fd = -1;
                break;
            } else {
                if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) break;
                close(t->master_fd);
                t->master_fd = -1;
                break;
            }
        }
    }

    if (t->child_alive && t->child_pid > 0) {
        int status = 0;
        pid_t rc = waitpid(t->child_pid, &status, WNOHANG);
        if (rc > 0) {
            t->child_alive = 0;
            if (WIFEXITED(status)) t->exit_code = WEXITSTATUS(status);
            else if (WIFSIGNALED(status)) t->exit_code = 128 + WTERMSIG(status);
            else t->exit_code = 0;
            flags |= GX_TERM_POLL_EXITED;
            t->dirty = 1;
            t->osc7_host[0] = '\0';
            remote_refresh(t);
        }
    }

    if (t->child_alive && t->master_fd >= 0) {
        uint64_t now = mono_ns();
        if (now - t->remote_probe_ns >= TERM_REMOTE_PROBE_NS) {
            t->remote_probe_ns = now;
            remote_refresh(t);
        }
    }

    if (t->dirty) {
        flags |= GX_TERM_POLL_DIRTY;
        t->dirty = 0;
    }
    if (t->meta_dirty) {
        flags |= GX_TERM_POLL_META;
        t->meta_dirty = 0;
    }
    return flags;
}

int generix_term_write(gx_term_t *t, const uint8_t *data, int len) {
    if (!t || t->master_fd < 0 || !data || len <= 0) return -1;
    if (t->scroll_offset != 0) {
        t->scroll_offset = 0;
        mark_all_rows_dirty(t);
    }
    ssize_t n = write(t->master_fd, data, (size_t)len);
    if (n >= 0) return (int)n;
    if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
    return -1;
}

static gx_cell_t *resize_grid_buf(const gx_cell_t *old, int old_c, int old_r,
                                  int new_c, int new_r, int src_row_offset) {
    gx_cell_t *ng = (gx_cell_t *)calloc((size_t)new_c * (size_t)new_r, sizeof(gx_cell_t));
    if (!ng) return NULL;
    gx_cell_t blank = blank_cell(COL_DEFAULT, COL_DEFAULT);
    for (int i = 0; i < new_c * new_r; ++i) ng[i] = blank;
    if (src_row_offset < 0) src_row_offset = 0;
    if (src_row_offset > old_r) src_row_offset = old_r;
    int avail_r = old_r - src_row_offset;
    int copy_r = avail_r < new_r ? avail_r : new_r;
    int copy_c = old_c < new_c ? old_c : new_c;
    for (int r = 0; r < copy_r; ++r) {
        memcpy(&ng[(size_t)r * (size_t)new_c],
               &old[(size_t)(r + src_row_offset) * (size_t)old_c],
               (size_t)copy_c * sizeof(gx_cell_t));
    }
    return ng;
}

void generix_term_resize(gx_term_t *t, int cols, int rows) {
    if (!t) return;
    if (cols < TERM_MIN_COLS) cols = TERM_MIN_COLS;
    if (cols > TERM_MAX_COLS) cols = TERM_MAX_COLS;
    if (rows < TERM_MIN_ROWS) rows = TERM_MIN_ROWS;
    if (rows > TERM_MAX_ROWS) rows = TERM_MAX_ROWS;
    if (cols == t->cols && rows == t->rows) return;

    /* When shrinking vertically on the main screen with cursor below the new
     * bottom row, scroll excess top rows into scrollback so the active prompt
     * line stays visible instead of being clipped off the bottom. */
    int drop = (!t->alt_screen && rows < t->rows && t->cur_row >= rows)
               ? (t->cur_row - (rows - 1)) : 0;

    gx_cell_t *ng = resize_grid_buf(t->grid, t->cols, t->rows, cols, rows, drop);
    gx_cell_t *na = resize_grid_buf(t->alt_grid, t->cols, t->rows, cols, rows, 0);
    uint8_t *nrd = (uint8_t *)calloc((size_t)rows, 1);
    if (!ng || !na || !nrd) {
        free(ng);
        free(na);
        free(nrd);
        return;
    }
    if (drop > 0) {
        for (int r = 0; r < drop; ++r) {
            sb_push_row(t, &t->grid[(size_t)r * (size_t)t->cols], t->cols);
        }
        t->cur_row -= drop;
        if (t->saved_main.row >= drop) t->saved_main.row -= drop;
        else t->saved_main.row = 0;
    }
    free(t->grid);
    free(t->alt_grid);
    free(t->row_dirty);
    t->grid = ng;
    t->alt_grid = na;
    t->row_dirty = nrd;
    t->cols = cols;
    t->rows = rows;
    if (t->cur_col >= cols) t->cur_col = cols - 1;
    if (t->cur_row >= rows) t->cur_row = rows - 1;
    if (t->saved_main.col >= cols) t->saved_main.col = cols - 1;
    if (t->saved_main.row >= rows) t->saved_main.row = rows - 1;
    if (t->saved_alt.col >= cols) t->saved_alt.col = cols - 1;
    if (t->saved_alt.row >= rows) t->saved_alt.row = rows - 1;
    if (t->alt_screen) t->scroll_offset = 0;
    else if (t->scroll_offset > t->sb_count) t->scroll_offset = t->sb_count;
    t->wrap_pending = 0;
    t->scroll_top = 0;
    t->scroll_bottom = rows - 1;
    mark_all_rows_dirty(t);

    if (t->master_fd >= 0) {
        struct winsize ws;
        memset(&ws, 0, sizeof(ws));
        ws.ws_col = (unsigned short)cols;
        ws.ws_row = (unsigned short)rows;
        ioctl(t->master_fd, TIOCSWINSZ, &ws);
        if (t->child_alive && t->child_pid > 0) {
            kill(-t->child_pid, SIGWINCH);
        }
    }
}

int generix_term_scroll(gx_term_t *t, int delta_lines) {
    if (!t || t->alt_screen) return 0;
    int next = t->scroll_offset + delta_lines;
    if (next < 0) next = 0;
    if (next > t->sb_count) next = t->sb_count;
    int changed = (next != t->scroll_offset);
    t->scroll_offset = next;
    if (changed) mark_all_rows_dirty(t);
    return changed;
}

void generix_term_scroll_to_bottom(gx_term_t *t) {
    if (t && t->scroll_offset != 0) {
        t->scroll_offset = 0;
        mark_all_rows_dirty(t);
    }
}

void generix_term_clear(gx_term_t *t, int clear_scrollback) {
    if (!t) return;
    if (clear_scrollback) {
        sb_clear(t);
    }
    clear_all_rows(t);
    t->cur_col = 0;
    t->cur_row = 0;
    t->wrap_pending = 0;
}

void generix_term_signal(gx_term_t *t, int sig) {
    if (t && t->child_alive && t->child_pid > 0) {
        kill(-t->child_pid, sig);
        kill(t->child_pid, sig);
    }
}

int generix_term_cols(const gx_term_t *t) { return t ? t->cols : 0; }
int generix_term_rows(const gx_term_t *t) { return t ? t->rows : 0; }
int generix_term_cursor_col(const gx_term_t *t) { return t ? t->cur_col : 0; }
int generix_term_cursor_row(const gx_term_t *t) { return t ? t->cur_row : 0; }
int generix_term_scroll_offset(const gx_term_t *t) { return t ? t->scroll_offset : 0; }
int generix_term_scrollback_count(const gx_term_t *t) { return t ? t->sb_count : 0; }
int generix_term_child_pid(const gx_term_t *t) { return t ? (int)t->child_pid : -1; }
int generix_term_child_alive(const gx_term_t *t) { return t ? t->child_alive : 0; }
int generix_term_exit_code(const gx_term_t *t) { return t ? t->exit_code : 0; }
uint32_t generix_term_meta_seq(const gx_term_t *t) { return t ? t->meta_seq : 0; }
int generix_term_osc133_exit_code(const gx_term_t *t) { return t ? t->osc133_exit : 0; }
const char *generix_term_title(const gx_term_t *t) { return t ? t->title : ""; }
const char *generix_term_cwd(const gx_term_t *t) { return t ? t->cwd : ""; }
const char *generix_term_osc7502(const gx_term_t *t) { return t ? t->osc7502 : ""; }
const char *generix_term_remote_host(const gx_term_t *t) { return t ? t->remote_host : ""; }
int generix_term_remote_p(const gx_term_t *t) { return t && t->remote_host[0] != '\0'; }
int generix_term_probe_remote(gx_term_t *t) { return t ? remote_refresh(t) : 0; }

uint32_t generix_term_modes(const gx_term_t *t) {
    if (!t) return 0;
    uint32_t m = 0;
    if (t->decckm) m |= GX_TERM_MODE_DECCKM;
    if (t->cursor_visible) m |= GX_TERM_MODE_CURSOR_VISIBLE;
    if (t->alt_screen) m |= GX_TERM_MODE_ALT_SCREEN;
    if (t->bracket_paste) m |= GX_TERM_MODE_BRACKET_PASTE;
    if (t->mouse_report) m |= GX_TERM_MODE_MOUSE_REPORT;
    if (t->mouse_sgr) m |= GX_TERM_MODE_MOUSE_SGR;
    return m;
}

uint32_t generix_term_kitty_flags(const gx_term_t *t) {
    if (!t || t->kitty_depth <= 0) return 0;
    return t->kitty_stack[t->kitty_depth - 1];
}

static const gx_cell_t *view_cell(const gx_term_t *t, int row, int col) {
    static const gx_cell_t empty = { ' ', COL_DEFAULT, COL_DEFAULT, 0, 0 };
    if (!t || row < 0 || row >= t->rows || col < 0 || col >= t->cols) return &empty;
    int off = t->alt_screen ? 0 : t->scroll_offset;
    if (off > 0 && row < off) {
        int sb_idx = t->sb_count - off + row;
        const gx_sb_line_t *line = sb_get_from_oldest(t, sb_idx);
        if (line && col < line->len) return &line->cells[col];
        return &empty;
    }
    int live_r = row - off;
    if (live_r >= 0 && live_r < t->rows) {
        return &t->grid[(size_t)live_r * (size_t)t->cols + (size_t)col];
    }
    return &empty;
}

uint32_t generix_term_cell_cp(const gx_term_t *t, int row, int col) { return view_cell(t, row, col)->cp; }
uint32_t generix_term_cell_fg(const gx_term_t *t, int row, int col) { return view_cell(t, row, col)->fg; }
uint32_t generix_term_cell_bg(const gx_term_t *t, int row, int col) { return view_cell(t, row, col)->bg; }
uint32_t generix_term_cell_attrs(const gx_term_t *t, int row, int col) { return view_cell(t, row, col)->attrs; }

static int encode_utf8(uint32_t cp, char *out) {
    if (cp < 0x80) {
        out[0] = (char)cp;
        return 1;
    } else if (cp < 0x800) {
        out[0] = (char)(0xC0 | (cp >> 6));
        out[1] = (char)(0x80 | (cp & 0x3F));
        return 2;
    } else if (cp < 0x10000) {
        out[0] = (char)(0xE0 | (cp >> 12));
        out[1] = (char)(0x80 | ((cp >> 6) & 0x3F));
        out[2] = (char)(0x80 | (cp & 0x3F));
        return 3;
    } else if (cp <= 0x10FFFF) {
        out[0] = (char)(0xF0 | (cp >> 18));
        out[1] = (char)(0x80 | ((cp >> 12) & 0x3F));
        out[2] = (char)(0x80 | ((cp >> 6) & 0x3F));
        out[3] = (char)(0x80 | (cp & 0x3F));
        return 4;
    }
    out[0] = '?';
    return 1;
}

int generix_term_extract_text(const gx_term_t *t, int r0, int c0, int r1, int c1,
                              char *out_buf, int out_cap) {
    if (!t || !out_buf || out_cap <= 1) return 0;
    if (r0 > r1 || (r0 == r1 && c0 > c1)) {
        int tr = r0, tc = c0;
        r0 = r1; c0 = c1; r1 = tr; c1 = tc;
    }
    if (r0 < 0) r0 = 0;
    if (r1 >= t->rows) r1 = t->rows - 1;
    int pos = 0;
    for (int r = r0; r <= r1; ++r) {
        int sc = (r == r0) ? c0 : 0;
        int ec = (r == r1) ? c1 : (t->cols - 1);
        if (sc < 0) sc = 0;
        if (ec >= t->cols) ec = t->cols - 1;
        /* Trim trailing spaces */
        int last_nonspace = sc - 1;
        for (int c = sc; c <= ec; ++c) {
            uint32_t cp = view_cell(t, r, c)->cp;
            if (cp > ' ') last_nonspace = c;
        }
        for (int c = sc; c <= last_nonspace; ++c) {
            uint32_t cp = view_cell(t, r, c)->cp;
            if (cp < 0x20) cp = ' ';
            char tmp[4];
            int n = encode_utf8(cp, tmp);
            if (pos + n + 1 >= out_cap) break;
            memcpy(out_buf + pos, tmp, (size_t)n);
            pos += n;
        }
        if (r < r1 && pos + 2 < out_cap) out_buf[pos++] = '\n';
    }
    out_buf[pos] = '\0';
    return pos;
}

static uint32_t palette_rgb(uint32_t idx, const uint32_t ansi[16]) {
    if (idx < 16) return ansi[idx] & 0xFFFFFFu;
    if (idx < 232) {
        uint32_t k = idx - 16;
        static const uint8_t levels[6] = { 0, 95, 135, 175, 215, 255 };
        uint32_t r = levels[k / 36];
        uint32_t g = levels[(k / 6) % 6];
        uint32_t b = levels[k % 6];
        return (r << 16) | (g << 8) | b;
    }
    uint32_t v = 8 + (idx - 232) * 10;
    return (v << 16) | (v << 8) | v;
}

static uint32_t resolve_rgb(uint32_t tagged, uint32_t fallback_rgb, const uint32_t ansi[16]) {
    uint32_t tag = tagged & 0xFF000000u;
    if (tag == COL_RGB) return tagged & 0xFFFFFFu;
    if (tag == COL_PALETTE) return palette_rgb(tagged & 0xFFu, ansi);
    return fallback_rgb & 0xFFFFFFu;
}

static inline uint32_t rgb_to_bgra(uint32_t rgb) {
    uint32_t r = (rgb >> 16) & 255u;
    uint32_t g = (rgb >> 8) & 255u;
    uint32_t b = rgb & 255u;
    return (255u << 24) | (r << 16) | (g << 8) | b;
}

static inline uint32_t rgb_to_rgba(uint32_t rgb) {
    return ((rgb & 0xFFFFFFu) << 8) | 0xFFu;
}

static void fill_bgra_rect(uint32_t *bgra, int cw, int ch,
                           int x, int y, int w, int h,
                           int cx0, int cy0, int cx1, int cy1, uint32_t rgb) {
    int x0 = x > cx0 ? x : cx0;
    int y0 = y > cy0 ? y : cy0;
    int x1 = (x + w) < cx1 ? (x + w) : cx1;
    int y1 = (y + h) < cy1 ? (y + h) : cy1;
    if (x0 < 0) x0 = 0;
    if (y0 < 0) y0 = 0;
    if (x1 > cw) x1 = cw;
    if (y1 > ch) y1 = ch;
    if (x0 >= x1 || y0 >= y1) return;
    uint32_t px = rgb_to_bgra(rgb);
    for (int py = y0; py < y1; ++py) {
        uint32_t *row = bgra + (size_t)py * (size_t)cw;
        for (int p = x0; p < x1; ++p) row[p] = px;
    }
}

static int cell_selected(const gx_term_paint_cfg_t *cfg, int r, int c) {
    if (!cfg->sel_active) return 0;
    int r0 = cfg->sel_r0, c0 = cfg->sel_c0, r1 = cfg->sel_r1, c1 = cfg->sel_c1;
    if (r0 > r1 || (r0 == r1 && c0 > c1)) {
        int tr = r0, tc = c0;
        r0 = r1; c0 = c1; r1 = tr; c1 = tc;
    }
    if (r < r0 || r > r1) return 0;
    if (r == r0 && c < c0) return 0;
    if (r == r1 && c > c1) return 0;
    return 1;
}

typedef struct resolved_cell {
    uint32_t cp;
    uint32_t fg;
    uint32_t bg;
    uint16_t attrs;
    uint8_t is_cursor;
} resolved_cell_t;

static int probe_mono_font(gx_draw_clipped_fn draw, void *font, int cell_w) {
    if (!draw || !font || cell_w <= 0) return 0;
    uint8_t dummy[4] = {0, 0, 0, 0};
    return draw(font, dummy, 1, 1, 0, 0, 0u, "M", 0, 0, 0, 0) == cell_w &&
           draw(font, dummy, 1, 1, 0, 0, 0u, "i", 0, 0, 0, 0) == cell_w &&
           draw(font, dummy, 1, 1, 0, 0, 0u, " ", 0, 0, 0, 0) == cell_w &&
           draw(font, dummy, 1, 1, 0, 0, 0u, "MiW. ", 0, 0, 0, 0) == 5 * cell_w;
}

static void paint_term_row(const gx_term_t *t, int r,
                           uint32_t *bgra, uint8_t *bgra_bytes,
                           int buf_w, int buf_h, int base_x, int py,
                           int cx0, int cy0, int cx1, int cy1,
                           const gx_term_paint_cfg_t *cfg,
                           gx_draw_clipped_fn draw, void *font_reg, void *font_bld,
                           int focused, int off) {
    int row_cy0 = py > cy0 ? py : cy0;
    int row_cy1 = (py + cfg->cell_h) < cy1 ? (py + cfg->cell_h) : cy1;
    if (row_cy0 >= row_cy1) return;

    int first_c = (cx0 > base_x) ? (cx0 - base_x) / cfg->cell_w : 0;
    int last_c = (cx1 > base_x) ? (cx1 - base_x + cfg->cell_w - 1) / cfg->cell_w : 0;
    if (first_c < 0) first_c = 0;
    if (last_c > t->cols) last_c = t->cols;
    if (first_c >= last_c) return;

    resolved_cell_t row_cells[TERM_MAX_COLS];
    uint32_t default_bg = cfg->bg & 0xFFFFFFu;
    int has_deco = 0;

    for (int c = first_c; c < last_c; ++c) {
        const gx_cell_t *cell = view_cell(t, r, c);
        uint32_t fg = resolve_rgb(cell->fg, cfg->fg, cfg->ansi);
        uint32_t bg = resolve_rgb(cell->bg, cfg->bg, cfg->ansi);
        uint16_t a = cell->attrs;

        if ((a & ATTR_BOLD) && ((cell->fg & 0xFF000000u) == COL_PALETTE) && ((cell->fg & 0xFFu) < 8u)) {
            fg = cfg->ansi[8u + (cell->fg & 0x7u)] & 0xFFFFFFu;
        }
        if (a & ATTR_FAINT) {
            fg = (((fg >> 16) & 255u) * 2 / 3 << 16) |
                 (((fg >> 8) & 255u) * 2 / 3 << 8) |
                 ((fg & 255u) * 2 / 3);
        }
        if (a & ATTR_INVERSE) {
            uint32_t tmp = fg; fg = bg; bg = tmp;
        }
        if (cell_selected(cfg, r, c)) {
            bg = cfg->sel_bg & 0xFFFFFFu;
        }

        int is_cursor = (off == 0 && t->cursor_visible && r == t->cur_row && c == t->cur_col);
        if (is_cursor && focused) {
            bg = cfg->cursor_bg & 0xFFFFFFu;
            fg = default_bg;
        }

        row_cells[c].cp = cell->cp;
        row_cells[c].fg = fg;
        row_cells[c].bg = bg;
        row_cells[c].attrs = a;
        row_cells[c].is_cursor = (uint8_t)is_cursor;
        if ((a & (ATTR_UNDERLINE | ATTR_STRIKE)) || (is_cursor && !focused)) {
            has_deco = 1;
        }
    }

    /* Pass 1: merge contiguous cell backgrounds differing from default_bg */
    for (int c = first_c; c < last_c; ) {
        uint32_t bg = row_cells[c].bg;
        int end = c + 1;
        while (end < last_c && row_cells[end].bg == bg) ++end;
        if (bg != default_bg) {
            fill_bgra_rect(bgra, buf_w, buf_h,
                           base_x + c * cfg->cell_w, py,
                           (end - c) * cfg->cell_w, cfg->cell_h,
                           cx0, row_cy0, cx1, row_cy1, bg);
        }
        c = end;
    }

    /* Pass 2: batch contiguous same-style ASCII mono runs into one draw_fn call */
    if (draw && font_reg) {
        char run_buf[TERM_MAX_COLS + 1];
        int run_start = -1;
        int run_len = 0;
        int run_nonspace = 0;
        uint32_t run_fg = 0;
        int run_bold = 0;

        for (int c = first_c; c < last_c; ++c) {
            const resolved_cell_t *rc = &row_cells[c];
            int hidden = (rc->attrs & ATTR_HIDDEN) != 0;
            int bold = (rc->attrs & ATTR_BOLD) != 0;
            int mono_ok = bold ? t->bld_mono_ok : t->reg_mono_ok;

            if (hidden || rc->cp <= ' ') {
                if (run_start >= 0) {
                    if (!hidden && run_len < TERM_MAX_COLS) {
                        run_buf[run_len++] = ' ';
                    } else {
                        run_buf[run_nonspace] = '\0';
                        void *f = run_bold ? font_bld : font_reg;
                        draw(f, bgra_bytes, buf_w, buf_h,
                             base_x + run_start * cfg->cell_w, py,
                             rgb_to_rgba(run_fg), run_buf,
                             cx0, row_cy0, cx1, row_cy1);
                        run_start = -1;
                        run_len = 0;
                        run_nonspace = 0;
                    }
                }
                continue;
            }

            if (mono_ok && rc->cp >= 0x21u && rc->cp <= 0x7Eu) {
                if (run_start >= 0 &&
                    (rc->fg != run_fg || bold != run_bold || run_len >= TERM_MAX_COLS)) {
                    run_buf[run_nonspace] = '\0';
                    void *f = run_bold ? font_bld : font_reg;
                    draw(f, bgra_bytes, buf_w, buf_h,
                         base_x + run_start * cfg->cell_w, py,
                         rgb_to_rgba(run_fg), run_buf,
                         cx0, row_cy0, cx1, row_cy1);
                    run_start = -1;
                    run_len = 0;
                    run_nonspace = 0;
                }
                if (run_start < 0) {
                    run_start = c;
                    run_len = 0;
                    run_nonspace = 0;
                    run_fg = rc->fg;
                    run_bold = bold;
                }
                run_buf[run_len++] = (char)rc->cp;
                run_nonspace = run_len;
            } else {
                if (run_start >= 0 && run_nonspace > 0) {
                    run_buf[run_nonspace] = '\0';
                    void *f = run_bold ? font_bld : font_reg;
                    draw(f, bgra_bytes, buf_w, buf_h,
                         base_x + run_start * cfg->cell_w, py,
                         rgb_to_rgba(run_fg), run_buf,
                         cx0, row_cy0, cx1, row_cy1);
                    run_start = -1;
                    run_len = 0;
                    run_nonspace = 0;
                }
                char utf8[8];
                int n = encode_utf8(rc->cp, utf8);
                utf8[n] = '\0';
                void *f = bold ? font_bld : font_reg;
                draw(f, bgra_bytes, buf_w, buf_h,
                     base_x + c * cfg->cell_w, py,
                     rgb_to_rgba(rc->fg), utf8,
                     cx0, row_cy0, cx1, row_cy1);
            }
        }
        if (run_start >= 0 && run_nonspace > 0) {
            run_buf[run_nonspace] = '\0';
            void *f = run_bold ? font_bld : font_reg;
            draw(f, bgra_bytes, buf_w, buf_h,
                 base_x + run_start * cfg->cell_w, py,
                 rgb_to_rgba(run_fg), run_buf,
                 cx0, row_cy0, cx1, row_cy1);
        }
    }

    /* Pass 3: decorations (batched underline/strike) and unfocused hollow cursor */
    if (has_deco) {
        for (int c = first_c; c < last_c; ) {
            if (!(row_cells[c].attrs & ATTR_UNDERLINE)) { ++c; continue; }
            uint32_t fg = row_cells[c].fg;
            int end = c + 1;
            while (end < last_c && (row_cells[end].attrs & ATTR_UNDERLINE) && row_cells[end].fg == fg) ++end;
            fill_bgra_rect(bgra, buf_w, buf_h,
                           base_x + c * cfg->cell_w, py + cfg->cell_h - 2,
                           (end - c) * cfg->cell_w, 1,
                           cx0, row_cy0, cx1, row_cy1, fg);
            c = end;
        }
        for (int c = first_c; c < last_c; ) {
            if (!(row_cells[c].attrs & ATTR_STRIKE)) { ++c; continue; }
            uint32_t fg = row_cells[c].fg;
            int end = c + 1;
            while (end < last_c && (row_cells[end].attrs & ATTR_STRIKE) && row_cells[end].fg == fg) ++end;
            fill_bgra_rect(bgra, buf_w, buf_h,
                           base_x + c * cfg->cell_w, py + cfg->cell_h / 2,
                           (end - c) * cfg->cell_w, 1,
                           cx0, row_cy0, cx1, row_cy1, fg);
            c = end;
        }
        if (!focused) {
            for (int c = first_c; c < last_c; ++c) {
                if (row_cells[c].is_cursor) {
                    int px = base_x + c * cfg->cell_w;
                    fill_bgra_rect(bgra, buf_w, buf_h, px, py, cfg->cell_w, 1, cx0, row_cy0, cx1, row_cy1, cfg->cursor_bg);
                    fill_bgra_rect(bgra, buf_w, buf_h, px, py + cfg->cell_h - 1, cfg->cell_w, 1, cx0, row_cy0, cx1, row_cy1, cfg->cursor_bg);
                    fill_bgra_rect(bgra, buf_w, buf_h, px, py, 1, cfg->cell_h, cx0, row_cy0, cx1, row_cy1, cfg->cursor_bg);
                    fill_bgra_rect(bgra, buf_w, buf_h, px + cfg->cell_w - 1, py, 1, cfg->cell_h, cx0, row_cy0, cx1, row_cy1, cfg->cursor_bg);
                }
            }
        }
    }
}

void generix_term_paint(gx_term_t *t, uint8_t *bgra_bytes, int canvas_w, int canvas_h,
                        const gx_term_paint_cfg_t *cfg) {
    if (!t || !bgra_bytes || !cfg || cfg->cell_w <= 0 || cfg->cell_h <= 0 ||
        canvas_w <= 0 || canvas_h <= 0 || cfg->w <= 0 || cfg->h <= 0) return;

    int cx0 = cfg->clip_x0 > cfg->x ? cfg->clip_x0 : cfg->x;
    int cy0 = cfg->clip_y0 > cfg->y ? cfg->clip_y0 : cfg->y;
    int cx1 = cfg->clip_x1 < (cfg->x + cfg->w) ? cfg->clip_x1 : (cfg->x + cfg->w);
    int cy1 = cfg->clip_y1 < (cfg->y + cfg->h) ? cfg->clip_y1 : (cfg->y + cfg->h);
    if (cx0 < 0) cx0 = 0;
    if (cy0 < 0) cy0 = 0;
    if (cx1 > canvas_w) cx1 = canvas_w;
    if (cy1 > canvas_h) cy1 = canvas_h;
    if (cx0 >= cx1 || cy0 >= cy1) return;

    uint32_t *bgra = (uint32_t *)bgra_bytes;
    gx_draw_clipped_fn draw = (gx_draw_clipped_fn)(uintptr_t)cfg->draw_fn;
    void *font_reg = (void *)(uintptr_t)cfg->font;
    void *font_bld = (void *)(uintptr_t)(cfg->font_bold ? cfg->font_bold : cfg->font);
    uint32_t focused = (cfg->flags & GX_TERM_PAINT_FOCUSED) != 0u ? 1u : 0u;
    int incremental = (cfg->flags & GX_TERM_PAINT_INCREMENTAL) != 0u;
    int off = t->alt_screen ? 0 : t->scroll_offset;

    int fonts_changed = (!t->paint_valid ||
                         cfg->font != t->last_font ||
                         cfg->font_bold != t->last_font_bold ||
                         cfg->draw_fn != t->last_draw_fn ||
                         cfg->cell_w != t->last_cell_w);
    if (fonts_changed) {
        t->reg_mono_ok = probe_mono_font(draw, font_reg, cfg->cell_w);
        t->bld_mono_ok = (font_bld == font_reg)
                         ? t->reg_mono_ok
                         : probe_mono_font(draw, font_bld, cfg->cell_w);
    }

    int target_changed = incremental &&
                         (cfg->x != t->last_x || cfg->y != t->last_y ||
                          canvas_w != t->last_canvas_w || canvas_h != t->last_canvas_h ||
                          bgra_bytes != t->last_bgra_ptr);

    if (!t->paint_valid ||
        fonts_changed ||
        target_changed ||
        incremental != t->last_incremental ||
        cfg->cell_h != t->last_cell_h ||
        cfg->w != t->last_w ||
        cfg->h != t->last_h ||
        (cfg->fg & 0xFFFFFFu) != t->last_fg ||
        (cfg->bg & 0xFFFFFFu) != t->last_bg ||
        (cfg->cursor_bg & 0xFFFFFFu) != t->last_cursor_bg ||
        (cfg->sel_bg & 0xFFFFFFu) != t->last_sel_bg ||
        off != t->last_scroll_offset ||
        t->alt_screen != t->last_alt_screen ||
        memcmp(cfg->ansi, t->last_ansi, sizeof(t->last_ansi)) != 0) {
        t->full_dirty = 1;
    } else {
        if (off == 0 && (t->cur_row != t->last_cur_row ||
                         t->cur_col != t->last_cur_col ||
                         t->cursor_visible != t->last_cursor_vis ||
                         focused != t->last_focused)) {
            mark_view_row_dirty(t, t->last_cur_row);
            mark_view_row_dirty(t, t->cur_row);
        }
        int sel_changed = (cfg->sel_active != t->last_sel_active) ||
                          (cfg->sel_active && (cfg->sel_r0 != t->last_sel_r0 ||
                                               cfg->sel_c0 != t->last_sel_c0 ||
                                               cfg->sel_r1 != t->last_sel_r1 ||
                                               cfg->sel_c1 != t->last_sel_c1));
        if (sel_changed) {
            if (t->last_sel_active) {
                int a = t->last_sel_r0 < t->last_sel_r1 ? t->last_sel_r0 : t->last_sel_r1;
                int b = t->last_sel_r0 > t->last_sel_r1 ? t->last_sel_r0 : t->last_sel_r1;
                for (int rr = a; rr <= b; ++rr) mark_view_row_dirty(t, rr);
            }
            if (cfg->sel_active) {
                int a = cfg->sel_r0 < cfg->sel_r1 ? cfg->sel_r0 : cfg->sel_r1;
                int b = cfg->sel_r0 > cfg->sel_r1 ? cfg->sel_r0 : cfg->sel_r1;
                for (int rr = a; rr <= b; ++rr) mark_view_row_dirty(t, rr);
            }
        }
    }

    int use_cache = !incremental &&
                    ((int64_t)cfg->w * (int64_t)cfg->h <= 16777216);
    if (use_cache) {
        if (!t->cache_bgra || t->cache_w != cfg->w || t->cache_h != cfg->h) {
            uint32_t *nc = (uint32_t *)malloc((size_t)cfg->w * (size_t)cfg->h * sizeof(uint32_t));
            if (nc) {
                free(t->cache_bgra);
                t->cache_bgra = nc;
                t->cache_w = cfg->w;
                t->cache_h = cfg->h;
                t->full_dirty = 1;
            } else {
                use_cache = 0;
            }
        }
    }

    if (use_cache) {
        if (t->full_dirty) {
            uint32_t bg_px = rgb_to_bgra(cfg->bg);
            size_t total_px = (size_t)t->cache_w * (size_t)t->cache_h;
            for (size_t i = 0; i < total_px; ++i) t->cache_bgra[i] = bg_px;
            if (t->row_dirty && t->rows > 0) memset(t->row_dirty, 1, (size_t)t->rows);
        }
        uint8_t *cache_bytes = (uint8_t *)t->cache_bgra;
        for (int r = 0; r < t->rows; ++r) {
            if (!t->full_dirty && t->row_dirty && !t->row_dirty[r]) continue;
            int py = r * cfg->cell_h;
            if (py < t->cache_h) {
                if (!t->full_dirty) {
                    fill_bgra_rect(t->cache_bgra, t->cache_w, t->cache_h,
                                   0, py, t->cache_w, cfg->cell_h,
                                   0, 0, t->cache_w, t->cache_h, cfg->bg);
                }
                paint_term_row(t, r, t->cache_bgra, cache_bytes,
                               t->cache_w, t->cache_h, 0, py,
                               0, 0, t->cache_w, t->cache_h,
                               cfg, draw, font_reg, font_bld, (int)focused, off);
            }
            if (t->row_dirty) t->row_dirty[r] = 0;
        }
        t->full_dirty = 0;

        /* Blit clipped viewport region from retained cache to destination canvas */
        int copy_w = cx1 - cx0;
        int src_x = cx0 - cfg->x;
        for (int py = cy0; py < cy1; ++py) {
            int src_y = py - cfg->y;
            memcpy(bgra + (size_t)py * (size_t)canvas_w + (size_t)cx0,
                   t->cache_bgra + (size_t)src_y * (size_t)t->cache_w + (size_t)src_x,
                   (size_t)copy_w * sizeof(uint32_t));
        }
    } else {
        if (t->full_dirty || !incremental) {
            fill_bgra_rect(bgra, canvas_w, canvas_h, cfg->x, cfg->y, cfg->w, cfg->h,
                           cx0, cy0, cx1, cy1, cfg->bg);
            if (t->row_dirty && t->rows > 0) memset(t->row_dirty, 1, (size_t)t->rows);
        }
        int view_x0 = cfg->x > 0 ? cfg->x : 0;
        int view_x1 = (cfg->x + cfg->w) < canvas_w ? (cfg->x + cfg->w) : canvas_w;
        int view_y0 = cfg->y > 0 ? cfg->y : 0;
        int view_y1 = (cfg->y + cfg->h) < canvas_h ? (cfg->y + cfg->h) : canvas_h;
        for (int r = 0; r < t->rows; ++r) {
            if (incremental && !t->full_dirty && t->row_dirty && !t->row_dirty[r]) continue;
            int py = cfg->y + r * cfg->cell_h;
            int ry0 = py > view_y0 ? py : view_y0;
            int ry1 = (py + cfg->cell_h) < view_y1 ? (py + cfg->cell_h) : view_y1;
            if (ry0 >= ry1 || view_x0 >= view_x1) {
                if (t->row_dirty) t->row_dirty[r] = 0;
                continue;
            }
            if (py + cfg->cell_h <= cy0 || py >= cy1) continue;
            if (incremental && !t->full_dirty) {
                fill_bgra_rect(bgra, canvas_w, canvas_h, cfg->x, py, cfg->w, cfg->cell_h,
                               cx0, cy0, cx1, cy1, cfg->bg);
            }
            paint_term_row(t, r, bgra, bgra_bytes, canvas_w, canvas_h,
                           cfg->x, py, cx0, cy0, cx1, cy1,
                           cfg, draw, font_reg, font_bld, (int)focused, off);
            if (t->row_dirty && cx0 <= view_x0 && cx1 >= view_x1 && cy0 <= ry0 && cy1 >= ry1) {
                t->row_dirty[r] = 0;
            }
        }
        if (cx0 <= view_x0 && cx1 >= view_x1 && cy0 <= view_y0 && cy1 >= view_y1) {
            t->full_dirty = 0;
        }
    }

    t->paint_valid = 1;
    t->last_incremental = incremental;
    t->last_font = cfg->font;
    t->last_font_bold = cfg->font_bold;
    t->last_draw_fn = cfg->draw_fn;
    t->last_x = cfg->x;
    t->last_y = cfg->y;
    t->last_w = cfg->w;
    t->last_h = cfg->h;
    t->last_canvas_w = canvas_w;
    t->last_canvas_h = canvas_h;
    t->last_bgra_ptr = bgra_bytes;
    t->last_cell_w = cfg->cell_w;
    t->last_cell_h = cfg->cell_h;
    t->last_sel_active = cfg->sel_active;
    t->last_sel_r0 = cfg->sel_r0;
    t->last_sel_c0 = cfg->sel_c0;
    t->last_sel_r1 = cfg->sel_r1;
    t->last_sel_c1 = cfg->sel_c1;
    t->last_focused = focused;
    t->last_fg = cfg->fg & 0xFFFFFFu;
    t->last_bg = cfg->bg & 0xFFFFFFu;
    t->last_cursor_bg = cfg->cursor_bg & 0xFFFFFFu;
    t->last_sel_bg = cfg->sel_bg & 0xFFFFFFu;
    memcpy(t->last_ansi, cfg->ansi, sizeof(t->last_ansi));
    t->last_cur_row = t->cur_row;
    t->last_cur_col = t->cur_col;
    t->last_cursor_vis = t->cursor_visible;
    t->last_scroll_offset = off;
    t->last_alt_screen = t->alt_screen;
}

int generix_term_dirty_row_count(const gx_term_t *t) {
    if (!t || !t->row_dirty) return 0;
    if (t->full_dirty) return t->rows;
    int n = 0;
    for (int r = 0; r < t->rows; ++r) {
        if (t->row_dirty[r]) ++n;
    }
    return n;
}

int generix_term_row_dirty(const gx_term_t *t, int row) {
    if (!t || !t->row_dirty || row < 0 || row >= t->rows) return 0;
    return (t->full_dirty || t->row_dirty[row]) ? 1 : 0;
}
