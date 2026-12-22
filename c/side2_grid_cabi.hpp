#ifndef GENERIX_SIDE2_GRID_CABI_HPP
#define GENERIX_SIDE2_GRID_CABI_HPP

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define SIDE2_GRID_CABI_VERSION 1u

/* Error codes returned by side2_grid_apply_s2f2 and query helpers */
#define SIDE2_GRID_OK              0
#define SIDE2_GRID_ERR_ARG        -1
#define SIDE2_GRID_ERR_HEADER     -2
#define SIDE2_GRID_ERR_BOUNDS     -3
#define SIDE2_GRID_ERR_TRUNCATED  -4
#define SIDE2_GRID_ERR_UTF8       -5

/* ABI version for runtime compatibility checks. */
uint32_t side2_grid_cabi_version(void);

/* Address of the process-wide atomic change counter bumped on every grid update. */
const uint32_t *side2_grid_serial_ptr(void);

/* Create/destroy an opaque native terminal grid with preallocated cell storage. */
void *side2_grid_create(uint16_t cols, uint16_t rows);
void side2_grid_destroy(void *handle);

/* Validate and apply a side2.v2 "S2F2" binary frame directly into the native grid.
 * Performs full header, row, run, and UTF-8 bounds validation BEFORE allocating
 * or mutating the grid. Steady-state updates perform zero heap allocations.
 * Returns SIDE2_GRID_OK (0) on success or a negative SIDE2_GRID_ERR_* code. */
int side2_grid_apply_s2f2(void *handle, const uint8_t *buf, size_t len);

/* Paint the grid into a premultiplied BGRA canvas using side2_term_painter.cpp
 * with independent per-view damage tracking keyed by VIEW_ID.
 * VIEW points to a 160-byte generix::terminal::gx_term_view struct.
 * OUT_RECT (optional, 4 x int32_t) receives painted x, y, w, h.
 * Returns number of painted rows (>= 0), or -1 on error. */
int side2_grid_paint(void *handle, uint32_t view_id, uint32_t *bgra,
                     int canvas_w, int canvas_h, const void *view,
                     int full, int32_t *out_rect);

/* Release a previously registered per-view damage slot (e.g. when a pop-out closes). */
int side2_grid_release_view(void *handle, uint32_t view_id);

/* Return number of dirty rows currently pending for VIEW_ID, or -1 on error. */
int side2_grid_dirty_count(void *handle, uint32_t view_id);

/* Non-consuming [first, end) row bounds for a previously painted view.
 * Returns 1 for damage, 0 for clean, -1 if the caller must repaint in full
 * (e.g. the view's slot has been evicted). */
int side2_grid_dirty_rows(void *handle, uint32_t view_id, uint32_t bounds[2]);

/* Query current grid dimensions, generation, session id, and 112-byte gx_term_info. */
int side2_grid_dims(void *handle, uint32_t *out_cols, uint32_t *out_rows);
uint64_t side2_grid_generation(void *handle);
uint64_t side2_grid_session_id(void *handle);
int side2_grid_info(void *handle, void *out_info_112);

/* Read one view row as UTF-8 (trailing blanks stripped).
 * Returns byte length (>= 0), -1 for invalid handle/row, or -2 if buffer too small. */
int side2_grid_read_text(void *handle, uint32_t row, char *out, uint32_t cap);

/* Read one view cell into OUT4: [0]=cp, [1]=fg, [2]=bg, [3]=flags. */
int side2_grid_read_cell(void *handle, uint32_t row, uint32_t col, uint32_t *out4);

/* Update grid TermState (1=Attaching, 2=Live, 3=Missing, 4=Stale). */
int side2_grid_set_state(void *handle, uint32_t state);

/* Scroll view offset through scrollback (mode 0=lines, 1=tail, 2=pages, 3=top).
 * Returns new offset (>= 0) or -1 on error. */
int64_t side2_grid_scroll(void *handle, int mode, int64_t amount);

/* Populate cached scrollback lines (UTF-8 strings) for scrolled-back views. */
int side2_grid_set_scrollback(void *handle, uint64_t total, uint64_t start_row,
                              const char *const *lines, uint32_t count);

#ifdef __cplusplus
}
#endif

#endif
