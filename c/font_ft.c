#define _POSIX_C_SOURCE 200809L

#include <ft2build.h>
#include FT_FREETYPE_H

#include <limits.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct cached_glyph {
    int width, rows, left, top, advance;
    int loaded, substitute;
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
    struct font_face *next;
} font_face_t;

typedef struct generix_font {
    FT_Library ft;
    font_face_t primary;
    int px_size, cell_w, cell_h, ascender;
    pthread_mutex_t lock;  /* FT glyph slots and cached bitmaps are shared by callers. */
    cached_glyph_t ascii[128];
    cache_entry_t cache[CACHE_SIZE];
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

static FT_GlyphSlot find_glyph(generix_font_t *f, uint32_t cp) {
    for (font_face_t *link = &f->primary; link; link = link->next) {
        FT_UInt index = FT_Get_Char_Index(link->face, cp);
        if (index && !FT_Load_Glyph(link->face, index, FT_LOAD_RENDER))
            return link->face->glyph;
    }
    return NULL;
}

static void load_glyph(generix_font_t *f, uint32_t cp, cached_glyph_t *g) {
    g->loaded = 1;
    if (cp < 32 || cp == 127) return; /* Historical ASCII control advances. */
    FT_GlyphSlot slot = find_glyph(f, cp);
    if (!slot) {
        g->substitute = 1;
        slot = find_glyph(f, 0xfffd);
        if (!slot) slot = find_glyph(f, '?');
        if (!slot && !FT_Load_Glyph(f->primary.face, 0, FT_LOAD_RENDER))
            slot = f->primary.face->glyph;
    }
    if (!slot) {
        g->advance = f->cell_w;
        return;
    }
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
    free(victim->glyph.alpha);
    *victim = (cache_entry_t){ .codepoint = cp, .last_used = ++f->clock };
    load_glyph(f, cp, &victim->glyph);
    return &victim->glyph;
}

static int open_face(generix_font_t *f, const char *path, FT_Face *face) {
    if (FT_New_Face(f->ft, path, 0, face)) return 0;
    if (FT_Set_Pixel_Sizes(*face, 0, (FT_UInt)f->px_size)) {
        FT_Done_Face(*face);
        return 0;
    }
    return 1;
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
    if (f->cell_w <= 0) f->cell_w = (px_size * 6) / 10;
    for (unsigned cp = 32; cp < 127; ++cp) load_glyph(f, cp, &f->ascii[cp]);
    return f;
}

/* Returns nonzero on success. Existing handles keep their primary metrics. */
int generix_font_add_fallback(generix_font_t *f, const char *path) {
    if (!f || !path) return 0;
    font_face_t *link = calloc(1, sizeof(*link));
    if (!link) return 0;
    pthread_mutex_lock(&f->lock);
    if (!open_face(f, path, &link->face)) {
        pthread_mutex_unlock(&f->lock);
        free(link);
        return 0;
    }
    font_face_t *tail = &f->primary;
    while (tail->next) tail = tail->next;
    tail->next = link;
    /* Invalidate negative lookups. Clear the Unicode table as a unit to
     * preserve uninterrupted probe chains without tombstones. */
    for (size_t i = 0; i < 128; ++i) {
        if (f->ascii[i].substitute) {
            free(f->ascii[i].alpha);
            f->ascii[i] = (cached_glyph_t){0};
        }
    }
    for (size_t i = 0; i < CACHE_SIZE; ++i) free(f->cache[i].glyph.alpha);
    memset(f->cache, 0, sizeof(f->cache));
    pthread_mutex_unlock(&f->lock);
    return 1;
}

void generix_font_close(generix_font_t *f) {
    if (!f) return;
    for (size_t i = 0; i < 128; ++i) free(f->ascii[i].alpha);
    for (size_t i = 0; i < CACHE_SIZE; ++i) free(f->cache[i].glyph.alpha);
    font_face_t *link = f->primary.next;
    while (link) {
        font_face_t *next = link->next;
        FT_Done_Face(link->face);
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

static int draw_text(generix_font_t *f, uint8_t *buf, int w, int h, int x, int y,
                     uint32_t color, const char *text, int x0, int y0, int x1, int y1,
                     int bgra) {
    if (!f || !buf || !text) return 0;
    unsigned red = color >> 24, green = (color >> 16) & 255, blue = (color >> 8) & 255;
    unsigned first = bgra ? blue : red, third = bgra ? red : blue;
    int64_t pen = x, baseline = (int64_t)y + f->ascender;
    if (x0 < 0) x0 = 0;
    if (y0 < 0) y0 = 0;
    if (x1 > w) x1 = w;
    if (y1 > h) y1 = h;

    pthread_mutex_lock(&f->lock);
    const unsigned char *p = (const unsigned char *)text;
    while (*p) {
        const cached_glyph_t *g = glyph_for(f, next_scalar(&p));
        int64_t left = pen + g->left, top = baseline - g->top;
        pen += g->advance;
        if (!g->alpha) continue;
        for (int r = 0; r < g->rows; ++r) {
            int64_t dy = top + r;
            if (dy < y0 || dy >= y1) continue;
            for (int c = 0; c < g->width; ++c) {
                int64_t dx = left + c;
                if (dx < x0 || dx >= x1) continue;
                unsigned cov = g->alpha[(size_t)r * g->width + c];
                if (!cov) continue;
                unsigned a = (cov * (color & 255) + 127) / 255, inv = 255 - a;
                uint8_t *dst = buf + ((size_t)dy * w + (size_t)dx) * 4;
                dst[0] = (first * a + dst[0] * inv + 127) / 255;
                dst[1] = (green * a + dst[1] * inv + 127) / 255;
                dst[2] = (third * a + dst[2] * inv + 127) / 255;
                dst[3] = a + (dst[3] * inv + 127) / 255;
            }
        }
    }
    pthread_mutex_unlock(&f->lock);
    return pen - x > INT_MAX ? INT_MAX : (int)(pen - x);
}

int generix_font_draw_ascii(generix_font_t *f, uint8_t *buf, int w, int h,
                            int x, int y, uint32_t color, const char *text) {
    return draw_text(f, buf, w, h, x, y, color, text, 0, 0, w, h, 0);
}

int generix_font_draw_clipped(generix_font_t *f, uint8_t *buf, int w, int h,
                              int x, int y, uint32_t color, const char *text,
                              int x0, int y0, int x1, int y1) {
    return draw_text(f, buf, w, h, x, y, color, text, x0, y0, x1, y1, 1);
}

int generix_font_draw_ascii_bgra(generix_font_t *f, uint8_t *buf, int w, int h,
                                 int x, int y, uint32_t color, const char *text) {
    return draw_text(f, buf, w, h, x, y, color, text, 0, 0, w, h, 1);
}
