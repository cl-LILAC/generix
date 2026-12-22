#include "side2_grid_cabi.hpp"
#include "side2_term_painter.hpp"

#include <algorithm>
#include <atomic>
#include <cstring>
#include <mutex>
#include <string>

#define GX_GRID_API __attribute__((visibility("default")))

namespace {

using namespace generix::terminal;

constexpr uint32_t kMaxGridCells = 65536;
constexpr uint32_t kMaxRunsPerRow = 2048;
constexpr size_t kMaxViews = 16;
constexpr size_t kDirtyWords = term_max_rows / 64;

constexpr uint8_t kS2f2FlagSnapshot = 0x01;
constexpr uint8_t kS2f2FlagAltScreen = 0x02;
constexpr uint8_t kS2f2FlagCursorVisible = 0x04;

std::atomic<uint32_t> g_grid_serial{0};

inline uint16_t read_le16(const uint8_t *p) {
  return uint16_t(p[0]) | (uint16_t(p[1]) << 8);
}

inline uint64_t read_le64(const uint8_t *p) {
  uint64_t v = 0;
  for (int i = 0; i < 8; i++)
    v |= uint64_t(p[i]) << (i * 8);
  return v;
}

inline uint32_t pack_s2f2_color(uint8_t tag, uint8_t r_or_idx, uint8_t g, uint8_t b) {
  switch (tag) {
  case 1:
    return col_palette | uint32_t(r_or_idx);
  case 2:
    return col_rgb | (uint32_t(r_or_idx) << 16) | (uint32_t(g) << 8) | uint32_t(b);
  default:
    return 0;
  }
}

// Strict RFC 3629 UTF-8 codepoint decoder matching cl-side2/src/frame-binary.lisp.
inline bool decode_utf8_cp(const uint8_t *buf, size_t pos, size_t end,
                           uint32_t &out_cp, size_t &out_next) {
  if (pos >= end)
    return false;
  uint8_t b0 = buf[pos];
  if (b0 < 0x80) {
    out_cp = b0;
    out_next = pos + 1;
    return true;
  }
  if (b0 >= 0xC2 && b0 <= 0xDF) {
    if (pos + 1 >= end)
      return false;
    uint8_t b1 = buf[pos + 1];
    if (b1 < 0x80 || b1 > 0xBF)
      return false;
    out_cp = (uint32_t(b0 & 0x1F) << 6) | uint32_t(b1 & 0x3F);
    out_next = pos + 2;
    return true;
  }
  if (b0 >= 0xE0 && b0 <= 0xEF) {
    if (pos + 2 >= end)
      return false;
    uint8_t b1 = buf[pos + 1];
    uint8_t b2 = buf[pos + 2];
    if (b0 == 0xE0) {
      if (b1 < 0xA0 || b1 > 0xBF)
        return false;
    } else if (b0 == 0xED) {
      if (b1 < 0x80 || b1 > 0x9F)
        return false;
    } else {
      if (b1 < 0x80 || b1 > 0xBF)
        return false;
    }
    if (b2 < 0x80 || b2 > 0xBF)
      return false;
    out_cp = (uint32_t(b0 & 0x0F) << 12) | (uint32_t(b1 & 0x3F) << 6) |
             uint32_t(b2 & 0x3F);
    out_next = pos + 3;
    return true;
  }
  if (b0 >= 0xF0 && b0 <= 0xF4) {
    if (pos + 3 >= end)
      return false;
    uint8_t b1 = buf[pos + 1];
    uint8_t b2 = buf[pos + 2];
    uint8_t b3 = buf[pos + 3];
    if (b0 == 0xF0) {
      if (b1 < 0x90 || b1 > 0xBF)
        return false;
    } else if (b0 == 0xF4) {
      if (b1 < 0x80 || b1 > 0x8F)
        return false;
    } else {
      if (b1 < 0x80 || b1 > 0xBF)
        return false;
    }
    if (b2 < 0x80 || b2 > 0xBF || b3 < 0x80 || b3 > 0xBF)
      return false;
    out_cp = (uint32_t(b0 & 0x07) << 18) | (uint32_t(b1 & 0x3F) << 12) |
             (uint32_t(b2 & 0x3F) << 6) | uint32_t(b3 & 0x3F);
    out_next = pos + 4;
    return true;
  }
  return false;
}

inline bool is_combining_mark(uint32_t cp) {
  return (cp >= 0x0300 && cp <= 0x036F) || (cp >= 0x1AB0 && cp <= 0x1AFF) ||
         (cp >= 0x1DC0 && cp <= 0x1DFF) || (cp >= 0x20D0 && cp <= 0x20FF) ||
         (cp >= 0xFE00 && cp <= 0xFE0F) || (cp >= 0xFE20 && cp <= 0xFE2F) ||
         (cp >= 0xE0100 && cp <= 0xE01EF);
}

inline void set_dirty_bit(uint64_t (&bits)[kDirtyWords], uint64_t r, uint32_t rows) {
  if (r < rows)
    bits[r / 64] |= uint64_t(1) << (r % 64);
}

inline void set_all_dirty(uint64_t (&bits)[kDirtyWords], uint32_t rows) {
  for (size_t i = 0; i < kDirtyWords; i++)
    bits[i] = 0;
  for (uint32_t r = 0; r < rows; r++)
    bits[r / 64] |= uint64_t(1) << (r % 64);
}

inline uint32_t count_dirty_bits(const uint64_t (&bits)[kDirtyWords]) {
  uint32_t n = 0;
  for (size_t i = 0; i < kDirtyWords; i++)
    n += uint32_t(__builtin_popcountll(bits[i]));
  return n;
}

struct ViewDamageSlot {
  uint32_t view_id{0};
  bool active{false};
  uint64_t last_use{0};
  uint32_t last_cols{0};
  uint32_t last_rows{0};
  uint64_t dirty[kDirtyWords]{};
};

// Grid info returned to the Lisp renderer (112 bytes).
struct GridTermInfo {
  uint32_t state, cols, rows, cursor_x, cursor_y, cursor_visible, cursor_style,
      screen;
  uint32_t dirty_rows, history_known, history_waiting, reserved;
  uint64_t generation, history_total, offset, frames, full_frames, rows_updated,
      input_errors, history_reads;
};
static_assert(sizeof(GridTermInfo) == 112);

struct NativeGrid {
  std::mutex mu;
  TerminalGrid grid;
  uint64_t session_id{0};
  uint64_t generation{0};
  uint8_t screen{0};
  uint64_t frames{0};
  uint64_t full_frames{0};
  uint64_t rows_updated{0};
  uint64_t history_reads{0};
  bool history_known{false};
  uint64_t view_tick{0};
  ViewDamageSlot views[kMaxViews]{};

  ViewDamageSlot *find_view(uint32_t view_id) {
    for (size_t i = 0; i < kMaxViews; i++) {
      if (views[i].active && views[i].view_id == view_id)
        return &views[i];
    }
    return nullptr;
  }

  ViewDamageSlot &acquire_view(uint32_t view_id) {
    if (auto *existing = find_view(view_id)) {
      existing->last_use = ++view_tick;
      if (existing->last_cols != grid.cols || existing->last_rows != grid.rows) {
        set_all_dirty(existing->dirty, grid.rows);
        existing->last_cols = grid.cols;
        existing->last_rows = grid.rows;
      }
      return *existing;
    }
    size_t slot_idx = 0;
    uint64_t oldest = UINT64_MAX;
    for (size_t i = 0; i < kMaxViews; i++) {
      if (!views[i].active) {
        slot_idx = i;
        break;
      }
      if (views[i].last_use < oldest) {
        oldest = views[i].last_use;
        slot_idx = i;
      }
    }
    ViewDamageSlot &slot = views[slot_idx];
    slot.view_id = view_id;
    slot.active = true;
    slot.last_use = ++view_tick;
    slot.last_cols = grid.cols;
    slot.last_rows = grid.rows;
    set_all_dirty(slot.dirty, grid.rows);
    return slot;
  }

  void merge_dirty_all_views(const uint64_t (&delta)[kDirtyWords], bool full_reset) {
    if (full_reset) {
      set_all_dirty(grid.dirty, grid.rows);
      for (size_t i = 0; i < kMaxViews; i++) {
        if (views[i].active) {
          set_all_dirty(views[i].dirty, grid.rows);
          views[i].last_cols = grid.cols;
          views[i].last_rows = grid.rows;
        }
      }
    } else {
      for (size_t w = 0; w < kDirtyWords; w++)
        grid.dirty[w] |= delta[w];
      for (size_t i = 0; i < kMaxViews; i++) {
        if (views[i].active) {
          for (size_t w = 0; w < kDirtyWords; w++)
            views[i].dirty[w] |= delta[w];
        }
      }
    }
  }
};

// Validate entire S2F2 payload BEFORE allocating or mutating NativeGrid.
int validate_s2f2_frame(const uint8_t *buf, size_t len, uint16_t &out_cols,
                        uint16_t &out_rows, uint16_t &out_dirty_count) {
  if (!buf || len < 32)
    return SIDE2_GRID_ERR_HEADER;
  if (buf[0] != 0x53 || buf[1] != 0x32 || buf[2] != 0x46 || buf[3] != 0x32)
    return SIDE2_GRID_ERR_HEADER;
  uint16_t cols = read_le16(buf + 6);
  uint16_t rows = read_le16(buf + 8);
  uint16_t dirty_rows = read_le16(buf + 14);
  if (cols < 1 || cols > term_max_cols || rows < 1 || rows > term_max_rows ||
      uint64_t(cols) * uint64_t(rows) > kMaxGridCells)
    return SIDE2_GRID_ERR_BOUNDS;
  if (dirty_rows > rows)
    return SIDE2_GRID_ERR_BOUNDS;

  size_t pos = 32;
  uint32_t max_runs = std::max<uint32_t>(kMaxRunsPerRow, uint32_t(cols) * 2u);
  for (uint16_t r = 0; r < dirty_rows; r++) {
    if (pos + 4 > len)
      return SIDE2_GRID_ERR_TRUNCATED;
    uint16_t row_y = read_le16(buf + pos);
    uint16_t run_count = read_le16(buf + pos + 2);
    pos += 4;
    if (row_y >= rows)
      return SIDE2_GRID_ERR_BOUNDS;
    if (run_count > max_runs)
      return SIDE2_GRID_ERR_BOUNDS;
    for (uint16_t k = 0; k < run_count; k++) {
      if (pos + 16 > len)
        return SIDE2_GRID_ERR_TRUNCATED;
      uint16_t repeat_or_len = read_le16(buf + pos + 12);
      uint16_t text_bytes = read_le16(buf + pos + 14);
      pos += 16;
      if (text_bytes == 0 && repeat_or_len > cols)
        return SIDE2_GRID_ERR_BOUNDS;
      if (pos + text_bytes > len)
        return SIDE2_GRID_ERR_TRUNCATED;
      size_t tpos = pos;
      size_t tend = pos + text_bytes;
      while (tpos < tend) {
        uint32_t cp = 0;
        size_t next = 0;
        if (!decode_utf8_cp(buf, tpos, tend, cp, next))
          return SIDE2_GRID_ERR_UTF8;
        tpos = next;
      }
      pos = tend;
    }
  }
  out_cols = cols;
  out_rows = rows;
  out_dirty_count = dirty_rows;
  return SIDE2_GRID_OK;
}

} // namespace

extern "C" {

GX_GRID_API uint32_t side2_grid_cabi_version(void) {
  return SIDE2_GRID_CABI_VERSION;
}

GX_GRID_API const uint32_t *side2_grid_serial_ptr(void) {
  return reinterpret_cast<const uint32_t *>(&g_grid_serial);
}

GX_GRID_API void *side2_grid_create(uint16_t cols, uint16_t rows) {
  try {
    if (cols > term_max_cols || rows > term_max_rows ||
        uint64_t(cols) * uint64_t(rows) > kMaxGridCells)
      return nullptr;
    auto *ng = new NativeGrid();
    if (cols > 0 && rows > 0) {
      ng->grid.resize(cols, rows);
      ng->grid.state = TermAttaching;
    }
    return ng;
  } catch (...) {
    return nullptr;
  }
}

GX_GRID_API void side2_grid_destroy(void *handle) {
  delete static_cast<NativeGrid *>(handle);
}

GX_GRID_API int side2_grid_apply_s2f2(void *handle, const uint8_t *buf,
                                      size_t len) {
  if (!handle)
    return SIDE2_GRID_ERR_ARG;
  uint16_t cols = 0, rows = 0, dirty_row_count = 0;
  int rc = validate_s2f2_frame(buf, len, cols, rows, dirty_row_count);
  if (rc != SIDE2_GRID_OK)
    return rc;

  try {
    auto *ng = static_cast<NativeGrid *>(handle);
    std::lock_guard lock(ng->mu);
    TerminalGrid &g = ng->grid;

    uint8_t flags = buf[4];
    bool snapshot = (flags & kS2f2FlagSnapshot) != 0;
    bool alt_screen = (flags & kS2f2FlagAltScreen) != 0;
    bool cursor_visible = (flags & kS2f2FlagCursorVisible) != 0;
    uint8_t cursor_style = buf[5];
    uint16_t cursor_x = read_le16(buf + 10);
    uint16_t cursor_y = read_le16(buf + 12);
    uint64_t session_id = read_le64(buf + 16);
    uint64_t generation = read_le64(buf + 24);

    bool resized = (g.cols != cols || g.rows != rows);
    if (resized) {
      g.resize(cols, rows);
      g.offset = std::min<uint64_t>(g.offset, g.sb_total);
    } else if (snapshot) {
      std::fill(g.live.begin(), g.live.end(), GxCell{});
    }

    uint64_t delta[kDirtyWords]{};
    size_t pos = 32;
    for (uint16_t r = 0; r < dirty_row_count; r++) {
      uint16_t row_y = read_le16(buf + pos);
      uint16_t run_count = read_le16(buf + pos + 2);
      pos += 4;

      GxCell *row_cells = &g.live[size_t(row_y) * cols];
      for (uint32_t c = 0; c < cols; c++)
        row_cells[c] = GxCell{};

      uint32_t col = 0;
      int32_t last_base_col = -1;
      for (uint16_t k = 0; k < run_count; k++) {
        uint32_t fg = pack_s2f2_color(buf[pos + 0], buf[pos + 1], buf[pos + 2],
                                      buf[pos + 3]);
        uint32_t bg = pack_s2f2_color(buf[pos + 4], buf[pos + 5], buf[pos + 6],
                                      buf[pos + 7]);
        uint8_t attrs = buf[pos + 8];
        uint8_t underline = buf[pos + 9];
        uint8_t wide = buf[pos + 10];
        uint16_t repeat_or_len = read_le16(buf + pos + 12);
        uint16_t text_bytes = read_le16(buf + pos + 14);
        pos += 16;

        uint16_t base_flags =
            uint16_t((attrs & 31u) | (std::min<unsigned>(underline, 7u) << 5) |
                     ((wide & 3u) << 8));

        if (text_bytes == 0) {
          GxCell blank{};
          blank.cp = wide == 2 ? 0 : 0x20;
          blank.fg = fg;
          blank.bg = bg;
          blank.flags = base_flags;
          for (uint16_t n = 0; n < repeat_or_len && col < cols; n++) {
            row_cells[col++] = blank;
          }
          last_base_col = -1;
        } else {
          size_t tpos = pos;
          size_t tend = pos + text_bytes;
          while (tpos < tend) {
            uint32_t cp = 0;
            size_t next = 0;
            decode_utf8_cp(buf, tpos, tend, cp, next);
            tpos = next;
            if (is_combining_mark(cp) && last_base_col >= 0) {
              if (row_cells[last_base_col].cp2 == 0)
                row_cells[last_base_col].cp2 = cp;
              continue;
            }
            if (col < cols) {
              if (wide == 2) {
                GxCell spacer{};
                spacer.cp = 0;
                spacer.fg = fg;
                spacer.bg = bg;
                spacer.flags = uint16_t((base_flags & ~(3u << 8)) | (2u << 8));
                row_cells[col++] = spacer;
                last_base_col = -1;
              } else if (wide != 0) {
                GxCell cell{};
                cell.cp = cp;
                cell.fg = fg;
                cell.bg = bg;
                cell.flags = uint16_t((base_flags & ~(3u << 8)) | (1u << 8));
                last_base_col = int32_t(col);
                row_cells[col++] = cell;
                // The daemon sends a separate wide=2 run. Older fixtures omit it.
                const bool explicit_tail = k + 1 < run_count && buf[tend + 10] == 2;
                if (!explicit_tail && col < cols) {
                  GxCell spacer{};
                  spacer.cp = 0;
                  spacer.fg = fg;
                  spacer.bg = bg;
                  spacer.flags = uint16_t((base_flags & ~(3u << 8)) | (2u << 8));
                  row_cells[col++] = spacer;
                }
              } else {
                GxCell cell{};
                cell.cp = cp;
                cell.fg = fg;
                cell.bg = bg;
                cell.flags = base_flags;
                last_base_col = int32_t(col);
                row_cells[col++] = cell;
              }
            }
          }
          pos = tend;
        }
      }

      set_dirty_bit(delta, g.offset + row_y, g.rows);
      ng->rows_updated++;
    }

    GridCursor new_cursor{cursor_x, cursor_y, cursor_visible, cursor_style};
    if (!(new_cursor == g.cursor)) {
      set_dirty_bit(delta, g.offset + g.cursor.y, g.rows);
      set_dirty_bit(delta, g.offset + new_cursor.y, g.rows);
    }
    g.cursor = new_cursor;
    g.state = TermLive;
    ng->screen = alt_screen ? 1 : 0;
    ng->session_id = session_id;
    ng->generation = generation;
    ng->frames++;
    if (snapshot)
      ng->full_frames++;

    ng->merge_dirty_all_views(delta, resized || snapshot);
    g_grid_serial.fetch_add(1, std::memory_order_release);
    return SIDE2_GRID_OK;
  } catch (...) {
    return SIDE2_GRID_ERR_ARG;
  }
}

GX_GRID_API int side2_grid_paint(void *handle, uint32_t view_id, uint32_t *bgra,
                                 int canvas_w, int canvas_h, const void *view,
                                 int full, int32_t *out_rect) {
  if (out_rect)
    std::memset(out_rect, 0, 4 * sizeof(int32_t));
  if (!handle || !bgra || !view || canvas_w <= 0 || canvas_h <= 0)
    return -1;
  const auto *tv = static_cast<const gx_term_view *>(view);
  if (tv->cell_w <= 0 || tv->cell_h <= 0)
    return -1;
  try {
    auto *ng = static_cast<NativeGrid *>(handle);
    std::lock_guard lock(ng->mu);
    ViewDamageSlot &slot = ng->acquire_view(view_id);

    uint64_t saved_dirty[kDirtyWords];
    std::memcpy(saved_dirty, ng->grid.dirty, sizeof(saved_dirty));
    std::memcpy(ng->grid.dirty, slot.dirty, sizeof(slot.dirty));

    int painted = paint_terminal(ng->grid, bgra, canvas_w, canvas_h, *tv,
                                 full != 0, out_rect);

    std::memcpy(slot.dirty, ng->grid.dirty, sizeof(slot.dirty));
    if (view_id == 0) {
      std::memcpy(ng->grid.dirty, slot.dirty, sizeof(ng->grid.dirty));
    } else {
      std::memcpy(ng->grid.dirty, saved_dirty, sizeof(saved_dirty));
    }
    return painted;
  } catch (...) {
    return -1;
  }
}

GX_GRID_API int side2_grid_release_view(void *handle, uint32_t view_id) {
  if (!handle)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  if (auto *slot = ng->find_view(view_id)) {
    slot->active = false;
    slot->view_id = 0;
    std::memset(slot->dirty, 0, sizeof(slot->dirty));
    return 0;
  }
  return 0;
}

GX_GRID_API int side2_grid_dirty_count(void *handle, uint32_t view_id) {
  if (!handle)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  if (auto *slot = ng->find_view(view_id))
    return int(count_dirty_bits(slot->dirty));
  return int(ng->grid.dirty_count());
}

GX_GRID_API int side2_grid_dirty_rows(void *handle, uint32_t view_id,
                                      uint32_t bounds[2]) {
  if (!handle || !bounds)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  const auto *slot = ng->find_view(view_id);
  if (!slot)
    return -1;
  bounds[0] = bounds[1] = 0;
  for (uint32_t i = 0; i < kDirtyWords; ++i) {
    const uint64_t word = slot->dirty[i];
    if (!word)
      continue;
    if (!bounds[1])
      bounds[0] = i * 64 + __builtin_ctzll(word);
    bounds[1] = (i + 1) * 64 - __builtin_clzll(word);
  }
  return bounds[1] ? 1 : 0;
}

GX_GRID_API int side2_grid_dims(void *handle, uint32_t *out_cols,
                                uint32_t *out_rows) {
  if (!handle)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  if (out_cols)
    *out_cols = ng->grid.cols;
  if (out_rows)
    *out_rows = ng->grid.rows;
  return 0;
}

GX_GRID_API uint64_t side2_grid_generation(void *handle) {
  if (!handle)
    return 0;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  return ng->generation;
}

GX_GRID_API uint64_t side2_grid_session_id(void *handle) {
  if (!handle)
    return 0;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  return ng->session_id;
}

GX_GRID_API int side2_grid_info(void *handle, void *out_info_112) {
  if (!handle || !out_info_112)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  TerminalGrid &g = ng->grid;
  GridTermInfo info{};
  info.state = g.state;
  info.cols = g.cols;
  info.rows = g.rows;
  info.cursor_x = g.cursor.x;
  info.cursor_y = g.cursor.y;
  info.cursor_visible = g.cursor.visible ? 1u : 0u;
  info.cursor_style = g.cursor.style;
  info.screen = ng->screen;
  info.dirty_rows = g.dirty_count();
  info.history_known = ng->history_known ? 1u : 0u;
  info.history_waiting = 0;
  info.reserved = 0;
  info.generation = ng->generation;
  info.history_total = g.sb_total;
  info.offset = g.offset;
  info.frames = ng->frames;
  info.full_frames = ng->full_frames;
  info.rows_updated = ng->rows_updated;
  info.input_errors = 0;
  info.history_reads = ng->history_reads;
  std::memcpy(out_info_112, &info, sizeof(info));
  return 0;
}

GX_GRID_API int side2_grid_read_text(void *handle, uint32_t row, char *out,
                                     uint32_t cap) {
  if (!handle || !out || !cap)
    return -1;
  try {
    auto *ng = static_cast<NativeGrid *>(handle);
    std::lock_guard lock(ng->mu);
    if (row >= ng->grid.rows)
      return -1;
    std::string text;
    if (const GxCell *cells = ng->grid.view_row(row)) {
      for (uint32_t i = 0; i < ng->grid.cols; i++) {
        const GxCell &cell = cells[i];
        if (((cell.flags >> 8) & 3) >= 2)
          continue;
        char s[8];
        if (cell.cp < 0x20) {
          text += ' ';
          continue;
        }
        text.append(s, put_utf8(s, cell.cp));
        if (cell.cp2 > 0x20)
          text.append(s, put_utf8(s, cell.cp2));
      }
    }
    while (!text.empty() && text.back() == ' ')
      text.pop_back();
    if (text.size() >= cap)
      return -2;
    std::memcpy(out, text.c_str(), text.size() + 1);
    return int(text.size());
  } catch (...) {
    return -1;
  }
}

GX_GRID_API int side2_grid_read_cell(void *handle, uint32_t row, uint32_t col,
                                     uint32_t *out4) {
  if (!handle || !out4)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  const GxCell *cells = ng->grid.view_row(row);
  if (!cells || col >= ng->grid.cols)
    return -1;
  out4[0] = cells[col].cp;
  out4[1] = cells[col].fg;
  out4[2] = cells[col].bg;
  out4[3] = cells[col].flags;
  return 0;
}

GX_GRID_API int side2_grid_set_state(void *handle, uint32_t state) {
  if (!handle || state < TermAttaching || state > TermStale)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  if (ng->grid.state != state) {
    ng->grid.state = state;
    uint64_t dummy[kDirtyWords]{};
    ng->merge_dirty_all_views(dummy, true);
    g_grid_serial.fetch_add(1, std::memory_order_release);
  }
  return 0;
}

GX_GRID_API int64_t side2_grid_scroll(void *handle, int mode, int64_t amount) {
  if (!handle)
    return -1;
  auto *ng = static_cast<NativeGrid *>(handle);
  std::lock_guard lock(ng->mu);
  TerminalGrid &g = ng->grid;
  const int64_t far = int64_t(1) << 48;
  int64_t total = int64_t(std::min<uint64_t>(g.sb_total, uint64_t(far)));
  int64_t page = std::max<int64_t>(1, int64_t(g.rows) - 1);
  amount = std::clamp<int64_t>(amount, -far, far);
  int64_t offset = int64_t(g.offset);
  switch (mode) {
  case 0:
    offset += amount;
    break;
  case 1:
    offset = 0;
    break;
  case 2:
    offset += amount * page;
    break;
  case 3:
    offset = far;
    break;
  default:
    return -1;
  }
  offset = std::clamp<int64_t>(offset, 0, total);
  if (uint64_t(offset) != g.offset) {
    g.offset = uint64_t(offset);
    uint64_t dummy[kDirtyWords]{};
    ng->merge_dirty_all_views(dummy, true);
    g_grid_serial.fetch_add(1, std::memory_order_release);
  }
  return offset;
}

GX_GRID_API int side2_grid_set_scrollback(void *handle, uint64_t total,
                                          uint64_t start_row,
                                          const char *const *lines,
                                          uint32_t count) {
  if (!handle)
    return -1;
  try {
    auto *ng = static_cast<NativeGrid *>(handle);
    std::lock_guard lock(ng->mu);
    TerminalGrid &g = ng->grid;
    if (!g.cols)
      return -1;
    uint32_t max_rows = std::min<uint32_t>(count, kMaxGridCells / g.cols);
    g.sb_total = total;
    g.sb_start = start_row;
    g.sb_rows = max_rows;
    g.sb.assign(size_t(max_rows) * g.cols, GxCell{});
    for (uint32_t r = 0; r < max_rows; r++) {
      const char *s = (lines && lines[r]) ? lines[r] : "";
      size_t slen = std::strlen(s);
      size_t pos = 0;
      uint32_t col = 0;
      GxCell *dst = &g.sb[size_t(r) * g.cols];
      while (pos < slen && col < g.cols) {
        uint32_t cp = 0;
        size_t next = 0;
        if (!decode_utf8_cp(reinterpret_cast<const uint8_t *>(s), pos, slen, cp,
                            next)) {
          cp = uint8_t(s[pos]);
          next = pos + 1;
        }
        pos = next;
        dst[col].cp = cp;
        col++;
      }
    }
    if (g.offset > g.sb_total)
      g.offset = g.sb_total;
    ng->history_known = true;
    ng->history_reads++;
    uint64_t dummy[kDirtyWords]{};
    ng->merge_dirty_all_views(dummy, true);
    g_grid_serial.fetch_add(1, std::memory_order_release);
    return 0;
  } catch (...) {
    return -1;
  }
}

} // extern "C"
