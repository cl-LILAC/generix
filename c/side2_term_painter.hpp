#ifndef GENERIX_SIDE2_TERM_PAINTER_HPP
#define GENERIX_SIDE2_TERM_PAINTER_HPP

#include <cstddef>
#include <cstdint>
#include <vector>

namespace generix::terminal {

constexpr uint32_t term_max_rows = 512, term_max_cols = 512;

// Colours keep side2's tag: 0 default, 1 palette index, 2 RGB.
constexpr uint32_t col_palette = uint32_t(1) << 24, col_rgb = uint32_t(2) << 24;
// Cell flags: bits 0-4 side2's Attr, 5-7 Ghostty underline style, 8-9 Ghostty
// wide state (1 wide, 2 the spacer after a wide cell).
constexpr uint16_t cell_bold = 1, cell_italic = 2, cell_inverse = 4,
                   cell_strike = 8, cell_faint = 16;
struct GxCell {
  uint32_t cp, cp2, fg, bg;
  uint16_t flags, pad;
};
static_assert(sizeof(GxCell) == 20);

enum TermState : uint32_t {
  TermAttaching = 1,
  TermLive = 2,
  TermMissing = 3, // side2d has no such terminal
  TermStale = 4,   // the link dropped; the grid is the last picture seen
};

struct GridCursor {
  uint16_t x{}, y{};
  bool visible{};
  uint8_t style{};
  bool operator==(const GridCursor &other) const {
    return x == other.x && y == other.y && visible == other.visible && style == other.style;
  }
};

// Access is serialized by the owning terminal's mutex.
struct TerminalGrid {
  uint32_t state{TermAttaching};
  uint32_t cols{}, rows{};
  GridCursor cursor{};
  std::vector<GxCell> live;
  uint64_t dirty[term_max_rows / 64]{}; // one bit per view row

  // The view: OFFSET lines above the live tail. View row r shows history line
  // sb_total - offset + r, or live row r - offset once that passes the end.
  uint64_t offset{};
  uint64_t sb_total{}; // history lines, as of side2d's last answer
  uint64_t sb_start{};
  uint32_t sb_rows{};
  std::vector<GxCell> sb; // history lines sb_start .. sb_start + sb_rows

  void mark_view_row(uint64_t r) {
    if (r < rows)
      dirty[r / 64] |= uint64_t(1) << (r % 64);
  }
  void mark_live_row(uint32_t y) { mark_view_row(offset + y); }
  void mark_all();
  uint32_t dirty_count() const;
  const GxCell *view_row(uint32_t r) const;
  bool wants_history(uint64_t &first, uint64_t &count) const;
  void resize(uint32_t c, uint32_t r) {
    cols = c;
    rows = r;
    live.assign(std::size_t(c) * r, GxCell{});
    for (auto &bits : dirty) bits = 0;
    sb.clear();
    sb_rows = 0;
    mark_all();
  }
};

// Everything the painter needs to know about the widget, filled by the
// consumer once per layout. Colours are 0xRRGGBB.
struct gx_term_view {
  uint64_t font, font_bold, draw; // generix_font_t *, same, gx_draw_fn
  int32_t x, y;                   // canvas position of view row 0, column 0
  int32_t view_x0, view_y0, view_x1, view_y1; // the widget's grid area
  int32_t clip_x0, clip_y0, clip_x1, clip_y1; // the damage being repaired
  int32_t cell_w, cell_h, ascent;
  uint32_t flags; // 1: the widget has keyboard focus
  uint32_t fg, bg, cursor;
  uint32_t ansi[16];
};
static_assert(sizeof(gx_term_view) == 160);

std::size_t put_utf8(char *out, uint32_t cp);
int paint_terminal(TerminalGrid &grid, uint32_t *bgra, int canvas_w, int canvas_h,
                   const gx_term_view &v, bool full, int32_t *out_rect);

} // namespace generix::terminal

#endif
