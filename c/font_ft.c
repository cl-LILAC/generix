#define _POSIX_C_SOURCE 200809L

#include <ft2build.h>
#include FT_FREETYPE_H

#include <limits.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

typedef struct cached_glyph {
    int width, rows, left, top, advance;
    int loaded, substitute, borrowed_alpha;
    uint8_t *alpha;
} cached_glyph_t;

/* Bounded linear probing: each codepoint has eight possible slots. Evict the
 * least recently used of those eight, so misses stay cheap even at capacity. */
enum { CACHE_SIZE = 4096, PROBE_COUNT = 8 };
typedef struct cache_entry {
    uint32_t codepoint;
    uint64_t last_used;
    cached_glyph_t glyph;
} cache_entry_t;

typedef struct font_face {
    FT_Face face;
    char *path;       /* non-NULL for lazily opened fallback faces */
    int load_tried;   /* 0 = not yet opened, 1 = open_face attempted */
    int skip_color;   /* 1 = color-only non-scalable bitmap face */
    struct font_face *next;
} font_face_t;

typedef struct generix_font {
    FT_Library ft;
    font_face_t primary;
    int px_size, cell_w, cell_h, ascender;
    pthread_mutex_t lock;  /* FT glyph slots and cached bitmaps are shared by callers. */
    cached_glyph_t ascii[128];
    cache_entry_t cache[CACHE_SIZE];
    cached_glyph_t replacement;
    int replacement_loaded;
    uint64_t clock;
} generix_font_t;

/* Consume one scalar. For malformed UTF-8 consume the leading byte only;
 * a truncated sequence never reads past the terminating NUL. */
static uint32_t next_scalar(const unsigned char **cursor) {
    const unsigned char *p = *cursor;
    unsigned lead = *p++;
    *cursor = p;
    if (lead < 0x80) return lead;
    if (lead < 0xc2 || lead > 0xf4) return 0xfffd;
    int count = lead < 0xe0 ? 1 : lead < 0xf0 ? 2 : 3;
    uint32_t cp = lead & (0x7fU >> (count + 1));
    for (int i = 0; i < count; ++i) {
        if ((p[i] & 0xc0) != 0x80) return 0xfffd;
        cp = (cp << 6) | (p[i] & 0x3f);
    }
    if ((count == 2 && cp < 0x800) || (count == 3 && cp < 0x10000) ||
        (cp >= 0xd800 && cp <= 0xdfff) || cp > 0x10ffff) return 0xfffd;
    *cursor = p + count;
    return cp;
}

/* Original monochrome UI strikes, MSB at the left. Box strokes deliberately
 * reach the cell edge so adjacent tiles meet at any face's line height. */
static const struct {
    uint32_t cp;
    uint8_t rows[8];
} symbols[] = {
    {0x00ab, {0x00, 0x00, 0x24, 0x48, 0x90, 0x48, 0x24, 0x00}}, /* « */
    {0x00b0, {0x30, 0x48, 0x48, 0x30, 0x00, 0x00, 0x00, 0x00}}, /* ° */
    {0x00b1, {0x00, 0x10, 0x10, 0x7c, 0x10, 0x10, 0x00, 0x7c}}, /* ± */
    {0x00b7, {0x00, 0x00, 0x00, 0x18, 0x18, 0x00, 0x00, 0x00}}, /* · */
    {0x00bb, {0x00, 0x00, 0x48, 0x24, 0x12, 0x24, 0x48, 0x00}}, /* » */
    {0x00bd, {0x41, 0xc2, 0x44, 0xe8, 0x16, 0x21, 0x42, 0x87}}, /* ½ */
    {0x00d7, {0x00, 0x42, 0x24, 0x18, 0x18, 0x24, 0x42, 0x00}}, /* × */
    {0x00e9, {0x08, 0x10, 0x38, 0x44, 0x7c, 0x40, 0x3c, 0x00}}, /* é */
    {0x00f7, {0x00, 0x18, 0x00, 0x7e, 0x00, 0x18, 0x00, 0x00}}, /* ÷ */
    {0x0394, {0x10, 0x10, 0x28, 0x28, 0x44, 0x44, 0xfe, 0x00}}, /* Δ */
    {0x03bb, {0x60, 0x10, 0x10, 0x18, 0x28, 0x24, 0x44, 0x42}}, /* λ */
    {0x2013, {0x00, 0x00, 0x00, 0x7e, 0x00, 0x00, 0x00, 0x00}}, /* – */
    {0x2014, {0x00, 0x00, 0x00, 0xff, 0x00, 0x00, 0x00, 0x00}}, /* — */
    {0x2018, {0x08, 0x10, 0x18, 0x18, 0x00, 0x00, 0x00, 0x00}}, /* ‘ */
    {0x2019, {0x18, 0x18, 0x08, 0x10, 0x00, 0x00, 0x00, 0x00}}, /* ’ */
    {0x201c, {0x12, 0x24, 0x36, 0x36, 0x00, 0x00, 0x00, 0x00}}, /* “ */
    {0x201d, {0x36, 0x36, 0x12, 0x24, 0x00, 0x00, 0x00, 0x00}}, /* ” */
    {0x2022, {0x00, 0x00, 0x18, 0x3c, 0x3c, 0x18, 0x00, 0x00}}, /* • */
    {0x2026, {0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x92, 0x00}}, /* … */
    {0x2039, {0x00, 0x00, 0x08, 0x10, 0x20, 0x10, 0x08, 0x00}}, /* ‹ */
    {0x203a, {0x00, 0x00, 0x20, 0x10, 0x08, 0x10, 0x20, 0x00}}, /* › */
    {0x2161, {0xee, 0x44, 0x44, 0x44, 0x44, 0x44, 0xee, 0x00}}, /* Ⅱ */
    {0x2190, {0x00, 0x10, 0x20, 0x7e, 0x20, 0x10, 0x00, 0x00}}, /* ← */
    {0x2191, {0x00, 0x10, 0x38, 0x54, 0x10, 0x10, 0x10, 0x00}}, /* ↑ */
    {0x2192, {0x00, 0x08, 0x04, 0x7e, 0x04, 0x08, 0x00, 0x00}}, /* → */
    {0x2193, {0x00, 0x10, 0x10, 0x10, 0x54, 0x38, 0x10, 0x00}}, /* ↓ */
    {0x2194, {0x00, 0x00, 0x24, 0x42, 0xff, 0x42, 0x24, 0x00}}, /* ↔ */
    {0x2195, {0x10, 0x38, 0x54, 0x10, 0x10, 0x54, 0x38, 0x10}}, /* ↕ */
    {0x2197, {0x00, 0x3e, 0x06, 0x0a, 0x12, 0x22, 0x40, 0x00}}, /* ↗ */
    {0x21a9, {0x00, 0x00, 0x20, 0x42, 0xfe, 0x40, 0x20, 0x00}}, /* ↩ */
    {0x21aa, {0x00, 0x00, 0x04, 0x42, 0x7f, 0x02, 0x04, 0x00}}, /* ↪ */
    {0x21b3, {0x40, 0x40, 0x48, 0x44, 0x7e, 0x04, 0x08, 0x00}}, /* ↳ */
    {0x21bb, {0x38, 0x44, 0x82, 0x8b, 0x86, 0x40, 0x3c, 0x00}}, /* ↻ */
    {0x21d2, {0x00, 0x08, 0x7c, 0x02, 0x7c, 0x08, 0x00, 0x00}}, /* ⇒ */
    {0x21e7, {0x10, 0x28, 0x44, 0xfe, 0x28, 0x28, 0x38, 0x00}}, /* ⇧ */
    {0x2212, {0x00, 0x00, 0x00, 0x7e, 0x00, 0x00, 0x00, 0x00}}, /* − */
    {0x221e, {0x00, 0x00, 0x66, 0x99, 0x99, 0x66, 0x00, 0x00}}, /* ∞ */
    {0x2248, {0x00, 0x32, 0x4c, 0x00, 0x32, 0x4c, 0x00, 0x00}}, /* ≈ */
    {0x2260, {0x00, 0x08, 0x7e, 0x10, 0x20, 0x7e, 0x40, 0x00}}, /* ≠ */
    {0x2261, {0x00, 0x7e, 0x00, 0x7e, 0x00, 0x7e, 0x00, 0x00}}, /* ≡ */
    {0x2264, {0x00, 0x04, 0x18, 0x60, 0x18, 0x04, 0x00, 0x7c}}, /* ≤ */
    {0x2265, {0x00, 0x40, 0x30, 0x0c, 0x30, 0x40, 0x00, 0x7c}}, /* ≥ */
    {0x2295, {0x3c, 0x42, 0x99, 0x99, 0xff, 0x99, 0x42, 0x3c}}, /* ⊕ */
    {0x2297, {0x3c, 0x42, 0xa5, 0x99, 0x99, 0xa5, 0x42, 0x3c}}, /* ⊗ */
    {0x229e, {0x00, 0x7f, 0x49, 0x49, 0x7f, 0x49, 0x49, 0x7f}}, /* ⊞ */
    {0x229f, {0x00, 0x7f, 0x41, 0x41, 0x7f, 0x41, 0x41, 0x7f}}, /* ⊟ */
    {0x22a2, {0x00, 0x40, 0x40, 0x7e, 0x40, 0x40, 0x40, 0x00}}, /* ⊢ */
    {0x22a3, {0x00, 0x02, 0x02, 0x7e, 0x02, 0x02, 0x02, 0x00}}, /* ⊣ */
    {0x2303, {0x00, 0x10, 0x28, 0x44, 0x00, 0x00, 0x00, 0x00}}, /* ⌃ */
    {0x2318, {0x66, 0x99, 0x99, 0x7e, 0x7e, 0x99, 0x99, 0x66}}, /* ⌘ */
    {0x2325, {0x00, 0x60, 0x2e, 0x10, 0x08, 0x04, 0x03, 0x00}}, /* ⌥ */
    {0x2500, {0x00, 0x00, 0x00, 0xff, 0x00, 0x00, 0x00, 0x00}}, /* ─ */
    {0x2502, {0x10, 0x10, 0x10, 0x10, 0x10, 0x10, 0x10, 0x10}}, /* │ */
    {0x250c, {0x00, 0x00, 0x00, 0x1f, 0x10, 0x10, 0x10, 0x10}}, /* ┌ */
    {0x2510, {0x00, 0x00, 0x00, 0xf0, 0x10, 0x10, 0x10, 0x10}}, /* ┐ */
    {0x2514, {0x10, 0x10, 0x10, 0x1f, 0x00, 0x00, 0x00, 0x00}}, /* └ */
    {0x2518, {0x10, 0x10, 0x10, 0xf0, 0x00, 0x00, 0x00, 0x00}}, /* ┘ */
    {0x251c, {0x10, 0x10, 0x10, 0x1f, 0x10, 0x10, 0x10, 0x10}}, /* ├ */
    {0x2524, {0x10, 0x10, 0x10, 0xf0, 0x10, 0x10, 0x10, 0x10}}, /* ┤ */
    {0x252c, {0x00, 0x00, 0x00, 0xff, 0x10, 0x10, 0x10, 0x10}}, /* ┬ */
    {0x2534, {0x10, 0x10, 0x10, 0xff, 0x00, 0x00, 0x00, 0x00}}, /* ┴ */
    {0x253c, {0x10, 0x10, 0x10, 0xff, 0x10, 0x10, 0x10, 0x10}}, /* ┼ */
    {0x2550, {0x00, 0x00, 0xff, 0x00, 0xff, 0x00, 0x00, 0x00}}, /* ═ */
    {0x2551, {0x28, 0x28, 0x28, 0x28, 0x28, 0x28, 0x28, 0x28}}, /* ║ */
    {0x2554, {0x00, 0x00, 0x3f, 0x20, 0x2f, 0x28, 0x28, 0x28}}, /* ╔ */
    {0x2557, {0x00, 0x00, 0xf8, 0x08, 0xe8, 0x28, 0x28, 0x28}}, /* ╗ */
    {0x255a, {0x28, 0x28, 0x2f, 0x20, 0x3f, 0x00, 0x00, 0x00}}, /* ╚ */
    {0x255d, {0x28, 0x28, 0xe8, 0x08, 0xf8, 0x00, 0x00, 0x00}}, /* ╝ */
    {0x2560, {0x28, 0x28, 0x2f, 0x20, 0x2f, 0x28, 0x28, 0x28}}, /* ╠ */
    {0x2563, {0x28, 0x28, 0xe8, 0x08, 0xe8, 0x28, 0x28, 0x28}}, /* ╣ */
    {0x2566, {0x00, 0x00, 0xff, 0x00, 0xef, 0x28, 0x28, 0x28}}, /* ╦ */
    {0x2569, {0x28, 0x28, 0xef, 0x00, 0xff, 0x00, 0x00, 0x00}}, /* ╩ */
    {0x256c, {0x28, 0x28, 0xef, 0x00, 0xef, 0x28, 0x28, 0x28}}, /* ╬ */
    {0x258c, {0xf0, 0xf0, 0xf0, 0xf0, 0xf0, 0xf0, 0xf0, 0xf0}}, /* ▌ */
    {0x25a0, {0x00, 0x7e, 0x7e, 0x7e, 0x7e, 0x7e, 0x7e, 0x00}}, /* ■ */
    {0x25a1, {0x00, 0x7e, 0x42, 0x42, 0x42, 0x42, 0x7e, 0x00}}, /* □ */
    {0x25aa, {0x00, 0x00, 0x3c, 0x3c, 0x3c, 0x3c, 0x00, 0x00}}, /* ▪ */
    {0x25b2, {0x10, 0x38, 0x38, 0x7c, 0x7c, 0xfe, 0xfe, 0x00}}, /* ▲ */
    {0x25b4, {0x00, 0x00, 0x10, 0x38, 0x7c, 0x00, 0x00, 0x00}}, /* ▴ */
    {0x25b6, {0x40, 0x60, 0x70, 0x78, 0x7c, 0x78, 0x70, 0x60}}, /* ▶ */
    {0x25b8, {0x00, 0x00, 0x20, 0x30, 0x38, 0x30, 0x20, 0x00}}, /* ▸ */
    {0x25bc, {0x00, 0xfe, 0xfe, 0x7c, 0x7c, 0x38, 0x38, 0x10}}, /* ▼ */
    {0x25be, {0x00, 0x00, 0x00, 0x7c, 0x38, 0x10, 0x00, 0x00}}, /* ▾ */
    {0x25c0, {0x02, 0x06, 0x0e, 0x1e, 0x3e, 0x1e, 0x0e, 0x06}}, /* ◀ */
    {0x25c2, {0x00, 0x00, 0x08, 0x18, 0x38, 0x18, 0x08, 0x00}}, /* ◂ */
    {0x25c6, {0x00, 0x10, 0x38, 0x7c, 0xfe, 0x7c, 0x38, 0x10}}, /* ◆ */
    {0x25c7, {0x00, 0x10, 0x28, 0x44, 0x82, 0x44, 0x28, 0x10}}, /* ◇ */
    {0x25c8, {0x10, 0x28, 0x54, 0xba, 0x54, 0x28, 0x10, 0x00}}, /* ◈ */
    {0x25cb, {0x00, 0x3c, 0x42, 0x42, 0x42, 0x42, 0x3c, 0x00}}, /* ○ */
    {0x25cf, {0x00, 0x3c, 0x7e, 0x7e, 0x7e, 0x7e, 0x3c, 0x00}}, /* ● */
    {0x25e6, {0x00, 0x00, 0x18, 0x24, 0x24, 0x18, 0x00, 0x00}}, /* ◦ */
    {0x2600, {0x10, 0x54, 0x38, 0x6c, 0x38, 0x54, 0x10, 0x00}}, /* ☀ */
    {0x2605, {0x10, 0x10, 0xfe, 0x7c, 0x38, 0x7c, 0x44, 0x00}}, /* ★ */
    {0x2606, {0x10, 0x28, 0xee, 0x44, 0x28, 0x54, 0x44, 0x00}}, /* ☆ */
    {0x2610, {0xff, 0x81, 0x81, 0x81, 0x81, 0x81, 0x81, 0xff}}, /* ☐ */
    {0x2611, {0xff, 0x81, 0x83, 0x85, 0xc9, 0xb1, 0x81, 0xff}}, /* ☑ */
    {0x263e, {0x1c, 0x30, 0x60, 0x60, 0x60, 0x32, 0x1c, 0x00}}, /* ☾ */
    {0x266b, {0x06, 0x3e, 0x22, 0x22, 0x26, 0x6e, 0xce, 0xc0}}, /* ♫ */
    {0x2713, {0x00, 0x00, 0x01, 0x02, 0x44, 0x28, 0x10, 0x00}}, /* ✓ */
    {0x2714, {0x00, 0x03, 0x06, 0x0c, 0x58, 0x70, 0x20, 0x00}}, /* ✔ */
    {0x2715, {0x00, 0x42, 0x24, 0x18, 0x18, 0x24, 0x42, 0x00}}, /* ✕ */
    {0x2717, {0x00, 0x06, 0x44, 0x28, 0x18, 0x24, 0x42, 0x00}}, /* ✗ */
    {0x2726, {0x10, 0x10, 0x38, 0xfe, 0x38, 0x10, 0x10, 0x00}}, /* ✦ */
    {0x2733, {0x10, 0x54, 0x38, 0xfe, 0x38, 0x54, 0x10, 0x00}}, /* ✳ */
    {0x27f3, {0x3a, 0x46, 0x8e, 0x80, 0x82, 0x44, 0x38, 0x00}}, /* ⟳ */
    {0x2b07, {0x18, 0x18, 0x18, 0x18, 0xff, 0x7e, 0x3c, 0x18}}, /* ⬇ */
    {0xff0d, {0x00, 0x00, 0x00, 0xff, 0xff, 0x00, 0x00, 0x00}}, /* － */
    {0xfffd, {0x18, 0x24, 0x5a, 0xf7, 0xef, 0x7e, 0x24, 0x18}}, /* � */
    {0x1f507, {0x00, 0x08, 0x19, 0x7a, 0x7c, 0x1a, 0x09, 0x00}}, /* 🔇 */
    {0x1f50a, {0x02, 0x0d, 0x1a, 0x7a, 0x7a, 0x1a, 0x0d, 0x02}}, /* 🔊 */
};

static const uint8_t *symbol_rows(uint32_t cp, uint8_t braille[8]) {
    if (cp >= 0x2800 && cp <= 0x28ff) {
        /* Dots 7 and 8 occupy the fourth row. */
        static const unsigned left[] = {0, 1, 2, 6}, right[] = {3, 4, 5, 7};
        for (int i = 0; i < 4; ++i)
            braille[i * 2] = ((cp & (1u << left[i])) ? 0x60 : 0) |
                             ((cp & (1u << right[i])) ? 0x06 : 0);
        return braille;
    }
    size_t lo = 0, hi = sizeof(symbols) / sizeof(symbols[0]);
    while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (symbols[mid].cp == cp) return symbols[mid].rows;
        if (symbols[mid].cp < cp) lo = mid + 1;
        else hi = mid;
    }
    return NULL;
}

static int load_builtin(generix_font_t *f, uint32_t cp, cached_glyph_t *g) {
    uint8_t braille[8] = {0};
    const uint8_t *rows = symbol_rows(cp, braille);
    if (!rows) return 0;
    g->advance = g->width = f->cell_w;
    g->rows = f->cell_h;
    g->top = f->ascender;
    g->alpha = calloc((size_t)g->rows, (size_t)g->width);
    if (!g->alpha) return 0;
    /* Project each set source pixel onto the strike. At small sizes a
     * one-pixel stem survives even when two source columns share a pixel. */
    for (int y = 0; y < 8; ++y) {
        int y0 = (int)((int64_t)y * g->rows / 8);
        int y1 = (int)((int64_t)(y + 1) * g->rows / 8);
        for (int x = 0; x < 8; ++x) {
            if (!(rows[y] & (0x80 >> x))) continue;
            int x0 = (int)((int64_t)x * g->width / 8);
            int x1 = (int)((int64_t)(x + 1) * g->width / 8);
            for (int r = y0; r < (y1 > y0 ? y1 : y0 + 1); ++r)
                memset(g->alpha + (size_t)r * g->width + x0, 255, x1 > x0 ? x1 - x0 : 1);
        }
    }
    return 1;
}

static void free_glyph_alpha(cached_glyph_t *g) {
    if (!g->borrowed_alpha) free(g->alpha);
    g->alpha = NULL;
    g->borrowed_alpha = 0;
}

static int is_color_only_face(FT_Face face) {
#ifdef FT_HAS_COLOR
    return FT_HAS_COLOR(face) && !FT_IS_SCALABLE(face);
#else
    (void)face;
    return 0;
#endif
}

static int open_face(generix_font_t *f, const char *path, FT_Face *face) {
    if (FT_New_Face(f->ft, path, 0, face)) return 0;
    if (FT_Set_Pixel_Sizes(*face, 0, (FT_UInt)f->px_size)) {
        FT_Done_Face(*face);
        *face = NULL;
        return 0;
    }
    return 1;
}

static FT_Face ensure_face_loaded(generix_font_t *f, font_face_t *link) {
    if (!link->load_tried) {
        link->load_tried = 1;
        if (link->path && open_face(f, link->path, &link->face)) {
            link->skip_color = is_color_only_face(link->face);
        }
    }
    return link->face;
}

static FT_GlyphSlot find_glyph(generix_font_t *f, uint32_t cp) {
    for (font_face_t *link = &f->primary; link; link = link->next) {
        FT_Face face = ensure_face_loaded(f, link);
        if (!face || link->skip_color) continue;
        FT_UInt index = FT_Get_Char_Index(face, cp);
        if (!index) continue;
        if (FT_Load_Glyph(face, index, FT_LOAD_RENDER)) continue;
        FT_GlyphSlot slot = face->glyph;
        if (!slot->bitmap.width || !slot->bitmap.rows) {
            /* Some symbol/emoji faces expose a cmap entry with an empty
             * outline. Continue searching for its visible monochrome strike.
             * Spaces (including blank Braille) legitimately have no ink. */
            uint8_t braille[8] = {0};
            if (cp != 0x2800 && symbol_rows(cp, braille)) continue;
            return slot;
        }
        if (slot->bitmap.pixel_mode == FT_PIXEL_MODE_GRAY || slot->bitmap.pixel_mode == FT_PIXEL_MODE_MONO)
            return slot;
    }
    return NULL;
}

static void fill_glyph_from_slot(cached_glyph_t *g, FT_GlyphSlot slot) {
    FT_Bitmap *bm = &slot->bitmap;
    g->width = (int)bm->width;
    g->rows = (int)bm->rows;
    g->left = slot->bitmap_left;
    g->top = slot->bitmap_top;
    g->advance = (int)(slot->advance.x >> 6); /* Combining marks may have zero advance. */
    if (!g->width || !g->rows ||
        (bm->pixel_mode != FT_PIXEL_MODE_GRAY && bm->pixel_mode != FT_PIXEL_MODE_MONO)) return;
    g->alpha = calloc(bm->rows, bm->width);
    if (!g->alpha) return;
    for (int y = 0; y < g->rows; ++y) {
        const uint8_t *src = bm->buffer + (ptrdiff_t)y * bm->pitch;
        uint8_t *dst = g->alpha + (size_t)y * bm->width;
        if (bm->pixel_mode == FT_PIXEL_MODE_MONO) {
            for (int x = 0; x < g->width; ++x)
                dst[x] = (src[x / 8] & (0x80 >> (x % 8))) ? 255 : 0;
        } else {
            memcpy(dst, src, bm->width);
        }
    }
}

static void ensure_replacement(generix_font_t *f) {
    if (f->replacement_loaded) return;
    f->replacement_loaded = 1;
    cached_glyph_t *r = &f->replacement;
    *r = (cached_glyph_t){ .loaded = 1, .substitute = 1 };
    FT_GlyphSlot slot = find_glyph(f, 0xfffd);
    if (!slot && load_builtin(f, 0xfffd, r)) return;
    if (!slot) slot = find_glyph(f, '?');
    if (!slot && f->primary.face && !FT_Load_Glyph(f->primary.face, 0, FT_LOAD_RENDER))
        slot = f->primary.face->glyph;
    if (!slot) {
        r->advance = f->cell_w;
        return;
    }
    fill_glyph_from_slot(r, slot);
}

static void load_glyph(generix_font_t *f, uint32_t cp, cached_glyph_t *g) {
    g->loaded = 1;
    if (cp < 32 || cp == 127) return; /* Historical ASCII control advances. */
    FT_GlyphSlot slot = find_glyph(f, cp);
    if (!slot) {
        if (load_builtin(f, cp, g)) return;
        if (cp != 0xfffd) {
            ensure_replacement(f);
            *g = f->replacement;
            g->loaded = 1;
            g->substitute = 1;
            g->borrowed_alpha = (g->alpha != NULL);
            return;
        }
        g->substitute = 1;
        slot = find_glyph(f, '?');
        if (!slot && f->primary.face && !FT_Load_Glyph(f->primary.face, 0, FT_LOAD_RENDER))
            slot = f->primary.face->glyph;
    }
    if (!slot) {
        g->advance = f->cell_w;
        return;
    }
    fill_glyph_from_slot(g, slot);
}

static const cached_glyph_t *glyph_for(generix_font_t *f, uint32_t cp) {
    if (cp < 128) {
        cached_glyph_t *g = &f->ascii[cp];
        if (!g->loaded) load_glyph(f, cp, g);
        return g;
    }
    uint32_t mixed = cp * UINT32_C(2654435761);
    size_t hash = (mixed ^ (mixed >> 16)) % CACHE_SIZE;
    cache_entry_t *victim = &f->cache[hash];
    for (size_t i = 0; i < PROBE_COUNT; ++i) {
        cache_entry_t *entry = &f->cache[(hash + i) % CACHE_SIZE];
        if (!entry->glyph.loaded) { victim = entry; break; }
        if (entry->codepoint == cp) {
            entry->last_used = ++f->clock;
            return &entry->glyph;
        }
        if (entry->last_used < victim->last_used) victim = entry;
    }
    free_glyph_alpha(&victim->glyph);
    *victim = (cache_entry_t){ .codepoint = cp, .last_used = ++f->clock };
    load_glyph(f, cp, &victim->glyph);
    return &victim->glyph;
}

/* Exact coverage, excluding replacement glyphs used for unknown scalars. */
int generix_font_has_glyph(generix_font_t *f, uint32_t cp) {
    if (!f || cp < 32 || cp == 127 || cp > 0x10ffff || (cp >= 0xd800 && cp <= 0xdfff)) return 0;
    pthread_mutex_lock(&f->lock);
    const cached_glyph_t *g = glyph_for(f, cp);
    int found = !g->substitute && (g->alpha || !g->width || !g->rows);
    pthread_mutex_unlock(&f->lock);
    return found;
}

generix_font_t *generix_font_open(const char *path, int px_size) {
    if (!path || px_size <= 0) return NULL;
    generix_font_t *f = calloc(1, sizeof(*f));
    if (!f) return NULL;
    f->px_size = px_size;
    if (FT_Init_FreeType(&f->ft)) { free(f); return NULL; }
    if (!open_face(f, path, &f->primary.face)) {
        FT_Done_FreeType(f->ft);
        free(f);
        return NULL;
    }
    f->primary.load_tried = 1;
    f->primary.skip_color = is_color_only_face(f->primary.face);
    FT_Face face = f->primary.face;
    if (pthread_mutex_init(&f->lock, NULL)) {
        FT_Done_Face(face);
        FT_Done_FreeType(f->ft);
        free(f);
        return NULL;
    }
    f->ascender = (int)(face->size->metrics.ascender >> 6);
    f->cell_h = (int)(face->size->metrics.height >> 6);
    if (f->cell_h < px_size) f->cell_h = px_size + 2;
    if (!FT_Load_Char(face, 'M', FT_LOAD_DEFAULT))
        f->cell_w = (int)(face->glyph->advance.x >> 6);
    if (f->cell_w <= 0) f->cell_w = (int)((int64_t)px_size * 6 / 10);
    if (f->cell_w < 1) f->cell_w = 1;
    for (unsigned cp = 32; cp < 127; ++cp) load_glyph(f, cp, &f->ascii[cp]);
    return f;
}

/* Returns nonzero on success. Existing handles keep their primary metrics.
 * Fallback faces are validated on registration and opened lazily on first miss. */
int generix_font_add_fallback(generix_font_t *f, const char *path) {
    if (!f || !path || !path[0]) return 0;
    struct stat st;
    if (stat(path, &st) != 0 || !S_ISREG(st.st_mode) || st.st_size <= 0 || access(path, R_OK) != 0)
        return 0;
    font_face_t *link = calloc(1, sizeof(*link));
    if (!link) return 0;
    link->path = strdup(path);
    if (!link->path) {
        free(link);
        return 0;
    }
    pthread_mutex_lock(&f->lock);
    font_face_t *tail = &f->primary;
    while (tail->next) tail = tail->next;
    tail->next = link;
    /* Invalidate negative lookups. Clear the Unicode table as a unit to
     * preserve uninterrupted probe chains without tombstones. */
    for (size_t i = 0; i < 128; ++i) {
        if (f->ascii[i].substitute) {
            free_glyph_alpha(&f->ascii[i]);
            f->ascii[i] = (cached_glyph_t){0};
        }
    }
    for (size_t i = 0; i < CACHE_SIZE; ++i) free_glyph_alpha(&f->cache[i].glyph);
    memset(f->cache, 0, sizeof(f->cache));
    free_glyph_alpha(&f->replacement);
    f->replacement = (cached_glyph_t){0};
    f->replacement_loaded = 0;
    pthread_mutex_unlock(&f->lock);
    return 1;
}

void generix_font_close(generix_font_t *f) {
    if (!f) return;
    for (size_t i = 0; i < 128; ++i) free_glyph_alpha(&f->ascii[i]);
    for (size_t i = 0; i < CACHE_SIZE; ++i) free_glyph_alpha(&f->cache[i].glyph);
    free_glyph_alpha(&f->replacement);
    font_face_t *link = f->primary.next;
    while (link) {
        font_face_t *next = link->next;
        if (link->face) FT_Done_Face(link->face);
        free(link->path);
        free(link);
        link = next;
    }
    FT_Done_Face(f->primary.face);
    FT_Done_FreeType(f->ft);
    pthread_mutex_destroy(&f->lock);
    free(f);
}

void generix_font_metrics(generix_font_t *f, int *out_cell_w, int *out_cell_h, int *out_ascender) {
    if (!f) return;
    if (out_cell_w) *out_cell_w = f->cell_w;
    if (out_cell_h) *out_cell_h = f->cell_h;
    if (out_ascender) *out_ascender = f->ascender;
}

int generix_font_measure_ascii(generix_font_t *f, const char *text) {
    if (!f || !text) return 0;
    int64_t advance = 0;
    pthread_mutex_lock(&f->lock);
    const unsigned char *p = (const unsigned char *)text;
    while (*p) advance += glyph_for(f, next_scalar(&p))->advance;
    pthread_mutex_unlock(&f->lock);
    return advance > INT_MAX ? INT_MAX : (int)advance;
}

/* Bit-identical to (v + 127) / 255 for all v in 0..65025 (u in 127..65152). */
static inline unsigned gx_div255_round(unsigned v) {
    unsigned u = v + 127u;
    return (u + 1u + (u >> 8)) >> 8;
}

static int draw_text(generix_font_t *f, uint8_t *buf, int w, int h, int x, int y,
                     uint32_t color, const char *text, int x0, int y0, int x1, int y1,
                     int bgra, size_t length, int unit) {
    if (!f || !buf || !text) return 0;
    unsigned red = color >> 24, green = (color >> 16) & 255u, blue = (color >> 8) & 255u;
    unsigned color_a = color & 255u;
    unsigned first = bgra ? blue : red, third = bgra ? red : blue;
    int64_t pen = x, baseline = (int64_t)y + f->ascender;
    if (x0 < 0) x0 = 0;
    if (y0 < 0) y0 = 0;
    if (x1 > w) x1 = w;
    if (y1 > h) y1 = h;
    int can_draw = (color_a != 0u && x0 < x1 && y0 < y1 && w > 0 && h > 0);
    size_t dst_stride = (size_t)(w > 0 ? w : 0) * 4u;

    pthread_mutex_lock(&f->lock);
    const unsigned char *p = (const unsigned char *)text;
    for (;;) {
        uint32_t cp;
        if (unit == 0) {
            if (!*p) break;
            cp = next_scalar(&p);
        } else {
            if (!length) break;
            --length;
            if (unit == 1) cp = *p;
            else memcpy(&cp, p, sizeof(cp));
            if (!cp) break; /* Preserve the original C-string boundary. */
            p += unit;
        }
        const cached_glyph_t *g = glyph_for(f, cp);
        int64_t left = pen + g->left, top = baseline - g->top;
        pen += g->advance;
        if (!can_draw || !g->alpha || g->width <= 0 || g->rows <= 0) continue;

        /* Pre-clip glyph bounds against [x0, x1) x [y0, y1) once per glyph. */
        int64_t cy0 = top > y0 ? top : y0;
        int64_t cy1 = (top + g->rows) < y1 ? (top + g->rows) : y1;
        int64_t cx0 = left > x0 ? left : x0;
        int64_t cx1 = (left + g->width) < x1 ? (left + g->width) : x1;
        if (cx0 >= cx1 || cy0 >= cy1) continue;

        int r_start = (int)(cy0 - top);
        int c_start = (int)(cx0 - left);
        int rows = (int)(cy1 - cy0);
        int cols = (int)(cx1 - cx0);
        const uint8_t *src_row = g->alpha + (size_t)r_start * (size_t)g->width + (size_t)c_start;
        uint8_t *dst_row = buf + ((size_t)cy0 * (size_t)w + (size_t)cx0) * 4u;

        if (color_a == 255u) {
            for (int r = 0; r < rows; ++r) {
                const uint8_t *src = src_row;
                uint8_t *dst = dst_row;
                for (int c = 0; c < cols; ++c, dst += 4) {
                    unsigned cov = src[c];
                    if (!cov) continue;
                    if (cov == 255u) {
                        dst[0] = (uint8_t)first;
                        dst[1] = (uint8_t)green;
                        dst[2] = (uint8_t)third;
                        dst[3] = 255u;
                    } else {
                        unsigned inv = 255u - cov;
                        dst[0] = (uint8_t)gx_div255_round(first * cov + dst[0] * inv);
                        dst[1] = (uint8_t)gx_div255_round(green * cov + dst[1] * inv);
                        dst[2] = (uint8_t)gx_div255_round(third * cov + dst[2] * inv);
                        dst[3] = (uint8_t)(cov + gx_div255_round(dst[3] * inv));
                    }
                }
                src_row += g->width;
                dst_row += dst_stride;
            }
        } else {
            for (int r = 0; r < rows; ++r) {
                const uint8_t *src = src_row;
                uint8_t *dst = dst_row;
                for (int c = 0; c < cols; ++c, dst += 4) {
                    unsigned cov = src[c];
                    if (!cov) continue;
                    unsigned a = gx_div255_round(cov * color_a);
                    if (!a) continue;
                    unsigned inv = 255u - a;
                    dst[0] = (uint8_t)gx_div255_round(first * a + dst[0] * inv);
                    dst[1] = (uint8_t)gx_div255_round(green * a + dst[1] * inv);
                    dst[2] = (uint8_t)gx_div255_round(third * a + dst[2] * inv);
                    dst[3] = (uint8_t)(a + gx_div255_round(dst[3] * inv));
                }
                src_row += g->width;
                dst_row += dst_stride;
            }
        }
    }
    pthread_mutex_unlock(&f->lock);
    return pen - x > INT_MAX ? INT_MAX : (int)(pen - x);
}

int generix_font_draw_ascii(generix_font_t *f, uint8_t *buf, int w, int h,
                            int x, int y, uint32_t color, const char *text) {
    return draw_text(f, buf, w, h, x, y, color, text, 0, 0, w, h, 0, 0, 0);
}

int generix_font_draw_clipped(generix_font_t *f, uint8_t *buf, int w, int h,
                              int x, int y, uint32_t color, const char *text,
                              int x0, int y0, int x1, int y1) {
    return draw_text(f, buf, w, h, x, y, color, text, x0, y0, x1, y1, 1, 0, 0);
}

int generix_font_draw_ascii_bgra(generix_font_t *f, uint8_t *buf, int w, int h,
                                 int x, int y, uint32_t color, const char *text) {
    return draw_text(f, buf, w, h, x, y, color, text, 0, 0, w, h, 1, 0, 0);
}

/* Length-delimited Latin-1 or native-endian UTF-32. SBCL can pin its string
 * storage across this call instead of allocating a UTF-8 copy per label. */
int generix_font_draw_cells(generix_font_t *f, uint8_t *buf, int w, int h,
                            int x, int y, uint32_t color, const void *text,
                            size_t length, int unit, int x0, int y0, int x1, int y1) {
    if (unit != 1 && unit != 4) return 0;
    return draw_text(f, buf, w, h, x, y, color, text, x0, y0, x1, y1, 1, length, unit);
}

/* Extract cached glyph metrics and 8-bit alpha coverage bitmap for GPU atlas packing.
 * Returns 1 when bitmap bytes (w*h) were copied into out_alpha, 0 when glyph has no
 * visible ink (metrics still written), or -1 on error / insufficient capacity. */
int generix_font_get_glyph(generix_font_t *f, uint32_t cp,
                           int *out_w, int *out_h,
                           int *out_left, int *out_top,
                           int *out_advance, int *out_ascender,
                           uint8_t *out_alpha, size_t cap) {
    if (!f) return -1;
    pthread_mutex_lock(&f->lock);
    const cached_glyph_t *g = glyph_for(f, cp);
    if (!g) {
        pthread_mutex_unlock(&f->lock);
        return -1;
    }
    if (out_w)        *out_w = g->width;
    if (out_h)        *out_h = g->rows;
    if (out_left)     *out_left = g->left;
    if (out_top)      *out_top = g->top;
    if (out_advance)  *out_advance = g->advance;
    if (out_ascender) *out_ascender = f->ascender;
    int rc = 0;
    if (g->alpha && g->width > 0 && g->rows > 0) {
        size_t need = (size_t)g->width * (size_t)g->rows;
        if (!out_alpha || need > cap) {
            rc = -1;
        } else {
            memcpy(out_alpha, g->alpha, need);
            rc = 1;
        }
    }
    pthread_mutex_unlock(&f->lock);
    return rc;
}
