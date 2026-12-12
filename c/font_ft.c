#define _POSIX_C_SOURCE 200809L

#include <ft2build.h>
#include FT_FREETYPE_H

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct cached_glyph {
    int      loaded;
    int      width;
    int      rows;
    int      left;
    int      top;
    int      advance;
    uint8_t *alpha;
} cached_glyph_t;

typedef struct generix_font {
    FT_Library     ft;
    FT_Face        face;
    int            px_size;
    int            cell_w;
    int            cell_h;
    int            ascender;
    cached_glyph_t ascii[128];
} generix_font_t;

static void load_ascii_glyph(generix_font_t *f, unsigned char ch) {
    if (ch >= 128 || f->ascii[ch].loaded) return;
    cached_glyph_t *g = &f->ascii[ch];
    g->loaded = 1;
    if (FT_Load_Char(f->face, ch, FT_LOAD_RENDER) != 0) {
        g->advance = f->cell_w;
        return;
    }
    FT_GlyphSlot slot = f->face->glyph;
    g->width = (int)slot->bitmap.width;
    g->rows = (int)slot->bitmap.rows;
    g->left = slot->bitmap_left;
    g->top = slot->bitmap_top;
    g->advance = (int)(slot->advance.x >> 6);
    if (g->advance <= 0) g->advance = f->cell_w;
    if (g->width > 0 && g->rows > 0) {
        size_t sz = (size_t)g->width * (size_t)g->rows;
        g->alpha = malloc(sz);
        if (g->alpha) {
            for (int r = 0; r < g->rows; r++) {
                memcpy(g->alpha + (size_t)r * (size_t)g->width,
                       slot->bitmap.buffer + (size_t)r * (size_t)slot->bitmap.pitch,
                       (size_t)g->width);
            }
        }
    }
}

generix_font_t *generix_font_open(const char *path, int px_size) {
    if (!path || px_size <= 0) return NULL;
    generix_font_t *f = calloc(1, sizeof(*f));
    if (!f) return NULL;
    if (FT_Init_FreeType(&f->ft) != 0) {
        free(f);
        return NULL;
    }
    if (FT_New_Face(f->ft, path, 0, &f->face) != 0) {
        FT_Done_FreeType(f->ft);
        free(f);
        return NULL;
    }
    FT_Set_Pixel_Sizes(f->face, 0, (FT_UInt)px_size);
    f->px_size = px_size;
    f->ascender = (int)(f->face->size->metrics.ascender >> 6);
    f->cell_h = (int)(f->face->size->metrics.height >> 6);
    if (f->cell_h < px_size) f->cell_h = px_size + 2;
    if (FT_Load_Char(f->face, 'M', FT_LOAD_DEFAULT) == 0) {
        f->cell_w = (int)(f->face->glyph->advance.x >> 6);
    }
    if (f->cell_w <= 0) f->cell_w = (px_size * 6) / 10;

    /* Pre-warm printable ASCII into off-heap cache */
    for (unsigned char c = 32; c < 127; c++) {
        load_ascii_glyph(f, c);
    }
    return f;
}

void generix_font_close(generix_font_t *f) {
    if (!f) return;
    for (int i = 0; i < 128; i++) {
        free(f->ascii[i].alpha);
    }
    if (f->face) FT_Done_Face(f->face);
    if (f->ft) FT_Done_FreeType(f->ft);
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
    int pen = 0;
    for (const unsigned char *p = (const unsigned char *)text; *p; p++) {
        unsigned char ch = (*p < 128) ? *p : (unsigned char)'?';
        pen += f->ascii[ch].advance;
    }
    return pen;
}

int generix_font_draw_ascii(generix_font_t *f, uint8_t *rgba_buf, int buf_w, int buf_h,
                           int x, int y, uint32_t rgba_u32, const char *text) {
    if (!f || !rgba_buf || !text) return 0;
    uint32_t sr = (rgba_u32 >> 24) & 0xFFu;
    uint32_t sg = (rgba_u32 >> 16) & 0xFFu;
    uint32_t sb = (rgba_u32 >>  8) & 0xFFu;
    uint32_t sa = (rgba_u32 >>  0) & 0xFFu;

    int pen_x = x;
    int baseline = y + f->ascender;

    for (const unsigned char *p = (const unsigned char *)text; *p; p++) {
        unsigned char ch = (*p < 128) ? *p : (unsigned char)'?';
        const cached_glyph_t *g = &f->ascii[ch];
        if (g->alpha) {
            int gx0 = pen_x + g->left;
            int gy0 = baseline - g->top;
            for (int r = 0; r < g->rows; r++) {
                int dy = gy0 + r;
                if (dy < 0 || dy >= buf_h) continue;
                for (int c = 0; c < g->width; c++) {
                    int dx = gx0 + c;
                    if (dx < 0 || dx >= buf_w) continue;
                    uint32_t cov = g->alpha[(size_t)r * (size_t)g->width + (size_t)c];
                    if (cov == 0) continue;
                    uint32_t a = (cov * sa + 127u) / 255u;
                    uint32_t inv = 255u - a;
                    uint8_t *dst = rgba_buf + ((size_t)dy * (size_t)buf_w + (size_t)dx) * 4u;
                    dst[0] = (uint8_t)((sr * a + (uint32_t)dst[0] * inv + 127u) / 255u);
                    dst[1] = (uint8_t)((sg * a + (uint32_t)dst[1] * inv + 127u) / 255u);
                    dst[2] = (uint8_t)((sb * a + (uint32_t)dst[2] * inv + 127u) / 255u);
                    uint32_t out_a = a + ((uint32_t)dst[3] * inv + 127u) / 255u;
                    dst[3] = (uint8_t)(out_a > 255u ? 255u : out_a);
                }
            }
        }
        pen_x += g->advance;
    }
    return pen_x - x;
}

/* Premultiplied BGRA8888 (little-endian DRM_FORMAT_ARGB8888) fast-path text renderer */
int generix_font_draw_clipped(generix_font_t *f, uint8_t *bgra_buf, int buf_w, int buf_h,
                                int x, int y, uint32_t rgba_u32, const char *text,
                              int x0, int y0, int x1, int y1) {
    if (!f || !bgra_buf || !text) return 0;
    uint32_t sr = (rgba_u32 >> 24) & 0xFFu;
    uint32_t sg = (rgba_u32 >> 16) & 0xFFu;
    uint32_t sb = (rgba_u32 >>  8) & 0xFFu;
    uint32_t sa = (rgba_u32 >>  0) & 0xFFu;

    int pen_x = x;
    int baseline = y + f->ascender;

    for (const unsigned char *p = (const unsigned char *)text; *p; p++) {
        unsigned char ch = (*p < 128) ? *p : (unsigned char)'?';
        const cached_glyph_t *g = &f->ascii[ch];
        if (g->alpha) {
            int gx0 = pen_x + g->left;
            int gy0 = baseline - g->top;
            for (int r = 0; r < g->rows; r++) {
                int dy = gy0 + r;
                if (dy < 0 || dy >= buf_h || dy < y0 || dy >= y1) continue;
                for (int c = 0; c < g->width; c++) {
                    int dx = gx0 + c;
                    if (dx < 0 || dx >= buf_w || dx < x0 || dx >= x1) continue;
                    uint32_t cov = g->alpha[(size_t)r * (size_t)g->width + (size_t)c];
                    if (cov == 0) continue;
                    uint32_t a = (cov * sa + 127u) / 255u;
                    uint32_t inv = 255u - a;
                    uint8_t *dst = bgra_buf + ((size_t)dy * (size_t)buf_w + (size_t)dx) * 4u;
                    /* Premultiplied Porter-Duff over: dst_premul = src_premul + dst_premul * (1 - a) */
                    dst[0] = (uint8_t)((sb * a + (uint32_t)dst[0] * inv + 127u) / 255u);
                    dst[1] = (uint8_t)((sg * a + (uint32_t)dst[1] * inv + 127u) / 255u);
                    dst[2] = (uint8_t)((sr * a + (uint32_t)dst[2] * inv + 127u) / 255u);
                    uint32_t out_a = a + ((uint32_t)dst[3] * inv + 127u) / 255u;
                    dst[3] = (uint8_t)(out_a > 255u ? 255u : out_a);
                }
            }
        }
        pen_x += g->advance;
    }
    return pen_x - x;
}

int generix_font_draw_ascii_bgra(generix_font_t *f, uint8_t *bgra_buf, int buf_w, int buf_h,
                                int x, int y, uint32_t rgba_u32, const char *text) {
    return generix_font_draw_clipped(f, bgra_buf, buf_w, buf_h, x, y, rgba_u32, text,
                                     0, 0, buf_w, buf_h);
}
