#include "side2_term_painter.hpp"

#include <algorithm>
#include <climits>

namespace generix::terminal {

void TerminalGrid::mark_all() {
  for (uint32_t r = 0; r < rows; r++)
    dirty[r / 64] |= uint64_t(1) << (r % 64);
}
uint32_t TerminalGrid::dirty_count() const {
  uint32_t n = 0;
  for (auto w : dirty)
    n += uint32_t(__builtin_popcountll(w));
  return n;
}
// The cells of view row R, or null for a history line not loaded yet.
const GxCell *TerminalGrid::view_row(uint32_t r) const {
  if (r >= rows || !cols)
    return nullptr;
  if (r >= offset)
    return &live[size_t(r - offset) * cols];
  uint64_t line = sb_total - offset + r;
  if (line < sb_start || line >= sb_start + sb_rows)
    return nullptr;
  return &sb[size_t(line - sb_start) * cols];
}
// First history line the view needs and how many of them.
bool TerminalGrid::wants_history(uint64_t &first, uint64_t &count) const {
  if (!offset || !rows)
    return false;
  first = sb_total - offset;
  count = std::min<uint64_t>(offset, rows);
  return !(first >= sb_start && first + count <= sb_start + sb_rows);
}

size_t put_utf8(char *out, uint32_t cp) {
  if (cp < 0x80) {
    out[0] = char(cp);
    return 1;
  }
  if (cp < 0x800) {
    out[0] = char(0xC0 | cp >> 6);
    out[1] = char(0x80 | (cp & 63));
    return 2;
  }
  if (cp < 0x10000) {
    out[0] = char(0xE0 | cp >> 12);
    out[1] = char(0x80 | ((cp >> 6) & 63));
    out[2] = char(0x80 | (cp & 63));
    return 3;
  }
  out[0] = char(0xF0 | ((cp >> 18) & 7));
  out[1] = char(0x80 | ((cp >> 12) & 63));
  out[2] = char(0x80 | ((cp >> 6) & 63));
  out[3] = char(0x80 | (cp & 63));
  return 4;
}

namespace {

// generix_font_draw_clipped from libgenerix_font.so: premultiplied BGRA.
typedef int (*gx_draw_fn)(void *font, uint8_t *buf, int w, int h, int x, int y,
                          uint32_t rgba, const char *text, int x0, int y0,
                          int x1, int y1);

uint32_t xterm_color(unsigned i) { // palette entries 16..255
  if (i >= 232) {
    uint32_t g = 8 + 10 * (i - 232);
    return g << 16 | g << 8 | g;
  }
  static const uint8_t ramp[6] = {0, 95, 135, 175, 215, 255};
  i -= 16;
  return uint32_t(ramp[i / 36]) << 16 | uint32_t(ramp[(i / 6) % 6]) << 8 |
         ramp[i % 6];
}
uint32_t resolve(uint32_t c, uint32_t fallback, const gx_term_view &v) {
  if (c & col_rgb)
    return c & 0xFFFFFF;
  if (c & col_palette) {
    unsigned i = c & 255;
    return i < 16 ? v.ansi[i] & 0xFFFFFF : xterm_color(i);
  }
  return fallback & 0xFFFFFF;
}
// WEIGHT of A in 256ths, the rest B.
uint32_t mix(uint32_t a, uint32_t b, unsigned weight) {
  uint32_t out = 0;
  for (int s = 0; s < 24; s += 8)
    out |= ((((a >> s) & 255) * weight + ((b >> s) & 255) * (256 - weight)) >> 8)
           << s;
  return out;
}
struct Painter {
  uint32_t *px;
  int w, h;
  int x0, y0, x1, y1; // viewport, damage and canvas intersected
  const gx_term_view &v;

  void fill(int ax0, int ay0, int ax1, int ay1, uint32_t rgb) const {
    ax0 = std::max(ax0, x0);
    ay0 = std::max(ay0, y0);
    ax1 = std::min(ax1, x1);
    ay1 = std::min(ay1, y1);
    if (ax0 >= ax1)
      return;
    uint32_t value = 0xFF000000u | (rgb & 0xFFFFFF);
    for (int y = ay0; y < ay1; y++)
      std::fill(px + size_t(y) * w + ax0, px + size_t(y) * w + ax1, value);
  }
  // Premultiplied SRC over the canvas.
  void over(int x, int y, uint32_t src) const {
    unsigned a = src >> 24;
    if (!a || x < x0 || x >= x1 || y < y0 || y >= y1)
      return;
    uint32_t &d = px[size_t(y) * w + x];
    unsigned inv = 255 - a;
    uint32_t out = 0;
    for (int s = 0; s < 32; s += 8)
      out |= std::min<uint32_t>(
                 255, ((src >> s) & 255) + (((d >> s) & 255) * inv + 127) / 255)
             << s;
    d = out;
  }
  void text(void *font, int x, int y, uint32_t rgb, const char *s, int cx0,
            int cy0, int cx1, int cy1) const {
    auto draw = reinterpret_cast<gx_draw_fn>(uintptr_t(v.draw));
    cx0 = std::max(cx0, x0);
    cy0 = std::max(cy0, y0);
    cx1 = std::min(cx1, x1);
    cy1 = std::min(cy1, y1);
    if (!draw || !font || cx0 >= cx1 || cy0 >= cy1)
      return;
    draw(font, reinterpret_cast<uint8_t *>(px), w, h, x, y,
         (rgb & 0xFFFFFF) << 8 | 0xFF, s, cx0, cy0, cx1, cy1);
  }
};

// Arms of U+2500..U+257F as left, right, up, down: 0 none, 1 light, 2 heavy,
// 3 double. Dashed lines are drawn solid; "...." is left to the font.
const char box_arms[] =
    "1100" "2200" "0011" "0022" "1100" "2200" "0011" "0022"
    "1100" "2200" "0011" "0022" "0101" "0201" "0102" "0202"
    "1001" "2001" "1002" "2002" "0110" "0210" "0120" "0220"
    "1010" "2010" "1020" "2020" "0111" "0211" "0121" "0112"
    "0122" "0221" "0212" "0222" "1011" "2011" "1021" "1012"
    "1022" "2021" "2012" "2022" "1101" "2101" "1201" "2201"
    "1102" "2102" "1202" "2202" "1110" "2110" "1210" "2210"
    "1120" "2120" "1220" "2220" "1111" "2111" "1211" "2211"
    "1121" "1112" "1122" "2121" "1221" "2112" "1212" "2221"
    "2212" "2122" "1222" "2222" "1100" "2200" "0011" "0022"
    "3300" "0033" "0301" "0103" "0303" "3001" "1003" "3003"
    "0310" "0130" "0330" "3010" "1030" "3030" "0311" "0133"
    "0333" "3011" "1033" "3033" "3301" "1103" "3303" "3310"
    "1130" "3330" "3311" "1133" "3333" "0101" "1001" "1010"
    "0110" "...." "...." "...." "1000" "0010" "0100" "0001"
    "2000" "0020" "0200" "0002" "1200" "0012" "2100" "0021";
static_assert(sizeof(box_arms) == 128 * 4 + 1);

// Lines, blocks and Braille are drawn here, not by a font, so neighbouring
// cells always join and no fallback face is needed for them.
bool draw_builtin(const Painter &p, uint32_t cp, int x, int y, uint32_t fg,
                  uint32_t bg) {
  int cw = p.v.cell_w, ch = p.v.cell_h;
  if (cp >= 0x2500 && cp <= 0x257F) {
    const char *arm = box_arms + (cp - 0x2500) * 4;
    if (arm[0] == '.')
      return false;
    int L = arm[0] - '0', R = arm[1] - '0', U = arm[2] - '0', D = arm[3] - '0';
    int t = std::max(1, cw / 8), heavy = 3 * t, d = t;
    int cx = x + cw / 2, cy = y + ch / 2;
    auto lo = [](int c, int k) { return c - k / 2; };
    auto hi = [](int c, int k) { return c - k / 2 + k; };
    auto thick = [&](int weight) { return weight == 2 ? heavy : t; };
    auto hline = [&](int yc, int k, int xa, int xb) {
      p.fill(xa, lo(yc, k), xb, hi(yc, k), fg);
    };
    auto vline = [&](int xc, int k, int ya, int yb) {
      p.fill(lo(xc, k), ya, hi(xc, k), yb, fg);
    };
    // How far an arm runs into the junction, in units of D from the centre:
    // -1 stops at the nearer line of a crossing double, +1 reaches the farther.
    auto single = [&](int a, int b, int &off, int &block) {
      block = t;
      if (a == 3 && b == 3)
        off = -1;
      else if (a == 3 || b == 3)
        off = 1;
      else {
        off = 0;
        block = std::max(t, std::max(a ? thick(a) : 0, b ? thick(b) : 0));
      }
    };
    auto twin = [](int same, int other) {
      return same == 3 ? -1 : same ? 0 : other == 3 ? 1 : 0;
    };
    int off, block;
    if (L && L < 3) {
      single(U, D, off, block);
      hline(cy, thick(L), x, hi(cx + off * d, block));
    } else if (L) {
      hline(cy - d, t, x, hi(cx + twin(U, D) * d, t));
      hline(cy + d, t, x, hi(cx + twin(D, U) * d, t));
    }
    if (R && R < 3) {
      single(U, D, off, block);
      hline(cy, thick(R), lo(cx - off * d, block), x + cw);
    } else if (R) {
      hline(cy - d, t, lo(cx - twin(U, D) * d, t), x + cw);
      hline(cy + d, t, lo(cx - twin(D, U) * d, t), x + cw);
    }
    if (U && U < 3) {
      single(L, R, off, block);
      vline(cx, thick(U), y, hi(cy + off * d, block));
    } else if (U) {
      vline(cx - d, t, y, hi(cy + twin(L, R) * d, t));
      vline(cx + d, t, y, hi(cy + twin(R, L) * d, t));
    }
    if (D && D < 3) {
      single(L, R, off, block);
      vline(cx, thick(D), lo(cy - off * d, block), y + ch);
    } else if (D) {
      vline(cx - d, t, lo(cy - twin(L, R) * d, t), y + ch);
      vline(cx + d, t, lo(cy - twin(R, L) * d, t), y + ch);
    }
    return true;
  }
  if (cp >= 0x2580 && cp <= 0x259F) {
    int mx = x + cw / 2, my = y + ch / 2, x1 = x + cw, y1 = y + ch;
    if (cp == 0x2580)
      p.fill(x, y, x1, my, fg);
    else if (cp <= 0x2588)
      p.fill(x, y1 - ch * int(cp - 0x2580) / 8, x1, y1, fg);
    else if (cp <= 0x258F)
      p.fill(x, y, x + cw * int(0x2590 - cp) / 8, y1, fg);
    else if (cp == 0x2590)
      p.fill(mx, y, x1, y1, fg);
    else if (cp <= 0x2593)
      p.fill(x, y, x1, y1, mix(fg, bg, 64 * (cp - 0x2590)));
    else if (cp == 0x2594)
      p.fill(x, y, x1, y + std::max(1, ch / 8), fg);
    else if (cp == 0x2595)
      p.fill(x1 - std::max(1, cw / 8), y, x1, y1, fg);
    else {
      // Quadrants: 1 upper left, 2 upper right, 4 lower left, 8 lower right.
      static const uint8_t quadrants[10] = {4, 8, 1, 13, 9, 7, 11, 2, 6, 14};
      unsigned q = quadrants[cp - 0x2596];
      if (q & 1)
        p.fill(x, y, mx, my, fg);
      if (q & 2)
        p.fill(mx, y, x1, my, fg);
      if (q & 4)
        p.fill(x, my, mx, y1, fg);
      if (q & 8)
        p.fill(mx, my, x1, y1, fg);
    }
    return true;
  }
  if (cp >= 0x2800 && cp <= 0x28FF) {
    // Dots 1-3 and 7 run down the left column, 4-6 and 8 down the right.
    static const uint8_t bit_of[2][4] = {{0x01, 0x02, 0x04, 0x40},
                                         {0x08, 0x10, 0x20, 0x80}};
    int size = std::max(1, std::min(cw / 4, ch / 8));
    for (int col = 0; col < 2; col++)
      for (int row = 0; row < 4; row++)
        if ((cp - 0x2800) & bit_of[col][row]) {
          int dx = x + cw * (2 * col + 1) / 4 - size / 2,
              dy = y + ch * (2 * row + 1) / 8 - size / 2;
          p.fill(dx, dy, dx + size, dy + size, fg);
        }
    return true;
  }
  return false;
}

void paint_glyph(const Painter &p, const GxCell &c, int x, int y, int span,
                 uint32_t fg, uint32_t bg) {
  int cw = p.v.cell_w, ch = p.v.cell_h, x1 = x + cw * span;
  if (c.cp <= 0x20 || draw_builtin(p, c.cp, x, y, fg, bg))
    return;
  char s[12];
  size_t n = put_utf8(s, c.cp);
  if (c.cp2 > 0x20)
    n += put_utf8(s + n, c.cp2);
  s[n] = 0;
  bool bold = c.flags & cell_bold;
  void *regular = reinterpret_cast<void *>(uintptr_t(p.v.font));
  void *font = bold && p.v.font_bold
                   ? reinterpret_cast<void *>(uintptr_t(p.v.font_bold))
                   : regular;
  bool smear = bold && font == regular; // no bold face: strike the glyph twice
  if (!(c.flags & cell_italic)) {
    p.text(font, x, y, fg, s, x, y, x1, y + ch);
    if (smear)
      p.text(font, x + 1, y, fg, s, x, y, x1, y + ch);
    return;
  }
  // No italic face is loaded: draw upright into a scratch cell, then shear.
  auto draw = reinterpret_cast<gx_draw_fn>(uintptr_t(p.v.draw));
  if (!draw || !font)
    return;
  static thread_local std::vector<uint32_t> scratch;
  int lean = ch / 5 + 1, sw = cw * span + 2 * lean;
  scratch.assign(size_t(sw) * ch, 0);
  uint32_t rgba = (fg & 0xFFFFFF) << 8 | 0xFF;
  auto *bytes = reinterpret_cast<uint8_t *>(scratch.data());
  draw(font, bytes, sw, ch, lean, 0, rgba, s, 0, 0, sw, ch);
  if (smear)
    draw(font, bytes, sw, ch, lean + 1, 0, rgba, s, 0, 0, sw, ch);
  for (int yy = 0; yy < ch; yy++) {
    int shift = (ch - 1 - yy) * lean / ch - lean / 2;
    for (int xx = 0; xx < sw; xx++)
      p.over(x - lean + xx + shift, y + yy, scratch[size_t(yy) * sw + xx]);
  }
}

void paint_underline(const Painter &p, unsigned style, int xa, int xb, int y,
                     uint32_t rgb) {
  int ch = p.v.cell_h, base = std::min(y + p.v.ascent + 1, y + ch - 1);
  switch (style) {
  case 2: // double
    p.fill(xa, std::max(y, base - 2), xb, std::max(y, base - 2) + 1, rgb);
    p.fill(xa, base, xb, base + 1, rgb);
    break;
  case 3: // curly
    for (int x = xa; x < xb; x++) {
      int yy = std::min(y + ch - 1, base - 1 + ((x / 2) & 1));
      p.fill(x, yy, x + 1, yy + 1, rgb);
    }
    break;
  case 4: // dotted
    for (int x = xa; x < xb; x += 2)
      p.fill(x, base, x + 1, base + 1, rgb);
    break;
  case 5: // dashed
    for (int x = xa; x < xb; x++)
      if (x % 6 < 4)
        p.fill(x, base, x + 1, base + 1, rgb);
    break;
  default:
    p.fill(xa, base, xb, base + 1, rgb);
  }
}

bool font_matches_cell_w(gx_draw_fn draw, void *font, int cw) {
  if (!draw || !font || cw <= 0)
    return false;
  uint8_t dummy[4] = {0, 0, 0, 0};
  return draw(font, dummy, 1, 1, 0, 0, 0, "M", 0, 0, 0, 0) == cw &&
         draw(font, dummy, 1, 1, 0, 0, 0, "i", 0, 0, 0, 0) == cw &&
         draw(font, dummy, 1, 1, 0, 0, 0, " ", 0, 0, 0, 0) == cw &&
         draw(font, dummy, 1, 1, 0, 0, 0, "MiW. ", 0, 0, 0, 0) == 5 * cw;
}

// One view row. CELLS is null for a history line that has not arrived.
void paint_row(const Painter &p, const TerminalGrid &t, const GxCell *cells, int ox,
               int y, int cursor_col, bool reg_mono_ok, bool bold_mono_ok) {
  const auto &v = p.v;
  int cw = v.cell_w, ch = v.cell_h, cols = int(t.cols);
  if (!cells) {
    p.fill(ox, y, ox + cols * cw, y + ch, v.bg);
    return;
  }
  bool stale = t.state != TermLive;
  auto colors = [&](const GxCell &c, uint32_t &fg, uint32_t &bg) {
    fg = resolve(c.fg, v.fg, v);
    bg = resolve(c.bg, v.bg, v);
    if (c.flags & cell_inverse)
      std::swap(fg, bg);
    if ((c.flags & cell_faint) || stale)
      fg = mix(fg, bg, 128);
  };
  // One column of slack on each side: an italic glyph leans over its edge.
  int first = std::clamp((p.x0 - ox) / cw - 1, 0, cols),
      last = std::clamp((p.x1 - ox + cw - 1) / cw + 1, 0, cols);
  uint32_t fg, bg, fg2, bg2;
  for (int i = first; i < last;) {
    colors(cells[i], fg, bg);
    int j = i + 1;
    for (; j < last; j++) {
      colors(cells[j], fg2, bg2);
      if (bg2 != bg)
        break;
    }
    p.fill(ox + i * cw, y, ox + j * cw, y + ch, bg);
    i = j;
  }

  void *regular = reinterpret_cast<void *>(uintptr_t(v.font));
  void *bold_face =
      v.font_bold ? reinterpret_cast<void *>(uintptr_t(v.font_bold)) : regular;
  char run_buf[term_max_cols + 1];
  int run_start = -1;
  int run_len = 0;
  int run_nonspace = 0;
  uint32_t run_fg = 0;
  bool run_bold = false;
  bool has_deco = false;

  auto flush_run = [&]() {
    if (run_start >= 0 && run_nonspace > 0) {
      run_buf[run_nonspace] = '\0';
      int rx = ox + run_start * cw;
      int rx1 = rx + run_nonspace * cw;
      void *font = run_bold ? bold_face : regular;
      p.text(font, rx, y, run_fg, run_buf, rx, y, rx1, y + ch);
    }
    run_start = -1;
    run_len = 0;
    run_nonspace = 0;
  };

  for (int i = first; i < last; i++) {
    const GxCell &c = cells[i];
    unsigned wide = (c.flags >> 8) & 3;
    if (wide >= 2) {
      flush_run();
      continue; // the spacer beside a wide glyph
    }
    if ((c.flags & cell_strike) || ((c.flags >> 5) & 7))
      has_deco = true;
    colors(c, fg, bg);
    bool bold = (c.flags & cell_bold) != 0;
    bool italic = (c.flags & cell_italic) != 0;
    bool mono_ok = bold ? bold_mono_ok : reg_mono_ok;

    if (wide == 0 && !italic && c.cp2 <= 0x20 && c.cp <= 0x20) {
      if (run_start >= 0) {
        if (run_len < int(term_max_cols))
          run_buf[run_len++] = ' ';
        else
          flush_run();
      }
      continue;
    }

    if (wide == 0 && !italic && c.cp2 <= 0x20 && mono_ok &&
        c.cp >= 0x21 && c.cp <= 0x7E) {
      if (run_start >= 0 &&
          (fg != run_fg || bold != run_bold || run_len >= int(term_max_cols))) {
        flush_run();
      }
      if (run_start < 0) {
        run_start = i;
        run_len = 0;
        run_nonspace = 0;
        run_fg = fg;
        run_bold = bold;
      }
      run_buf[run_len++] = char(c.cp);
      run_nonspace = run_len;
      continue;
    }

    flush_run();
    int x = ox + i * cw, span = wide == 1 ? 2 : 1;
    paint_glyph(p, c, x, y, span, fg, bg);
  }
  flush_run();

  if (has_deco) {
    for (int i = first; i < last; i++) {
      const GxCell &c = cells[i];
      unsigned wide = (c.flags >> 8) & 3;
      if (wide >= 2)
        continue;
      unsigned underline = (c.flags >> 5) & 7;
      bool strike = (c.flags & cell_strike) != 0;
      if (!underline && !strike)
        continue;
      colors(c, fg, bg);
      int x = ox + i * cw, span = wide == 1 ? 2 : 1;
      if (underline)
        paint_underline(p, underline, x, x + span * cw, y, fg);
      if (strike) {
        int sy = y + v.ascent * 2 / 3;
        p.fill(x, sy, x + span * cw, sy + 1, fg);
      }
    }
  }
  if (cursor_col < 0 || cursor_col >= cols)
    return;
  const GxCell &c = cells[cursor_col];
  colors(c, fg, bg);
  int x = ox + cursor_col * cw;
  uint32_t ink = v.cursor & 0xFFFFFF;
  // Ghostty's visual styles: 0 bar, 1 block, 2 underline, 3 hollow block.
  unsigned style = t.cursor.style;
  if (style == 1 && !(v.flags & 1))
    style = 3; // typing goes elsewhere: outline only
  switch (style) {
  case 0:
    p.fill(x, y, x + std::max(2, cw / 4), y + ch, ink);
    break;
  case 2:
    p.fill(x, y + ch - 2, x + cw, y + ch, ink);
    break;
  case 3:
    p.fill(x, y, x + cw, y + 1, ink);
    p.fill(x, y + ch - 1, x + cw, y + ch, ink);
    p.fill(x, y, x + 1, y + ch, ink);
    p.fill(x + cw - 1, y, x + cw, y + ch, ink);
    break;
  default:
    p.fill(x, y, x + cw, y + ch, ink);
    paint_glyph(p, c, x, y, 1, bg, ink);
  }
}

} // namespace

int paint_terminal(TerminalGrid &grid, uint32_t *bgra, int canvas_w, int canvas_h,
                   const gx_term_view &v, bool full, int32_t *out_rect) {
  int vx0 = std::max(0, v.view_x0), vy0 = std::max(0, v.view_y0),
      vx1 = std::min(canvas_w, v.view_x1), vy1 = std::min(canvas_h, v.view_y1);
  Painter p{bgra,
            canvas_w,
            canvas_h,
            std::max(vx0, v.clip_x0),
            std::max(vy0, v.clip_y0),
            std::min(vx1, v.clip_x1),
            std::min(vy1, v.clip_y1),
            v};
  if (p.x0 >= p.x1 || p.y0 >= p.y1)
    return 0;
  int cw = v.cell_w, ch = v.cell_h, painted = 0;
  int bx0 = INT_MAX, by0 = INT_MAX, bx1 = INT_MIN, by1 = INT_MIN;
  auto grow = [&](int ax0, int ay0, int ax1, int ay1) {
    bx0 = std::min(bx0, ax0);
    by0 = std::min(by0, ay0);
    bx1 = std::max(bx1, ax1);
    by1 = std::max(by1, ay1);
  };
  int grid_x1 = v.x + int(grid.cols) * cw, grid_y1 = v.y + int(grid.rows) * ch;
  if (full) {
    p.fill(p.x0, p.y0, p.x1, v.y, v.bg);
    p.fill(p.x0, grid_y1, p.x1, p.y1, v.bg);
    p.fill(p.x0, v.y, v.x, grid_y1, v.bg);
    p.fill(grid_x1, v.y, p.x1, grid_y1, v.bg);
    grow(p.x0, p.y0, p.x1, p.y1);
  }
  auto draw = reinterpret_cast<gx_draw_fn>(uintptr_t(v.draw));
  void *regular = reinterpret_cast<void *>(uintptr_t(v.font));
  void *bold_face =
      v.font_bold ? reinterpret_cast<void *>(uintptr_t(v.font_bold)) : nullptr;
  bool reg_mono_ok = font_matches_cell_w(draw, regular, cw);
  bool bold_mono_ok = bold_face && bold_face != regular &&
                      font_matches_cell_w(draw, bold_face, cw);
  int64_t cursor_row = -1;
  if (grid.cursor.visible && grid.state != TermMissing)
    cursor_row = int64_t(grid.offset) + grid.cursor.y;
  for (uint32_t r = 0; r < grid.rows; r++) {
    uint64_t bit = uint64_t(1) << (r % 64);
    if (!full && !(grid.dirty[r / 64] & bit))
      continue;
    int y = v.y + int(r) * ch;
    // What the grid area shows of this row, then what the clip lets through.
    int ry0 = std::max(y, vy0), ry1 = std::min(y + ch, vy1),
        rx0 = std::max(v.x, vx0), rx1 = std::min(grid_x1, vx1);
    if (ry0 >= ry1 || rx0 >= rx1) {
      grid.dirty[r / 64] &= ~bit; // scrolled out of the widget
      continue;
    }
    int cy0 = std::max(ry0, p.y0), cy1 = std::min(ry1, p.y1),
        cx0 = std::max(rx0, p.x0), cx1 = std::min(rx1, p.x1);
    if (cy0 >= cy1 || cx0 >= cx1)
      continue; // outside this damage: still dirty
    paint_row(p, grid, grid.view_row(r), v.x, y,
              int64_t(r) == cursor_row ? int(grid.cursor.x) : -1,
              reg_mono_ok, bold_mono_ok);
    painted++;
    grow(cx0, cy0, cx1, cy1);
    if (cy0 == ry0 && cy1 == ry1 && cx0 == rx0 && cx1 == rx1)
      grid.dirty[r / 64] &= ~bit;
  }
  if (out_rect && bx0 < bx1 && by0 < by1) {
    out_rect[0] = bx0;
    out_rect[1] = by0;
    out_rect[2] = bx1 - bx0;
    out_rect[3] = by1 - by0;
  }
  return painted;
}

} // namespace generix::terminal
