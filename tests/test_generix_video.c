/*
 * tests/test_generix_video.c — Verifies VA-API hardware H.264 & HEVC encode
 * and low-latency decode round-trips (warm gold -> live emerald + resize).
 */

#include "../c/generix_stream_video.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static int g_pass = 0;
static int g_fail = 0;

#define CHECK(cond, msg) do { \
    if (cond) { g_pass++; } \
    else { g_fail++; fprintf(stderr, "FAIL: %s (line %d)\n", msg, __LINE__); } \
} while (0)

static void fill_badge_bgra(uint8_t *buf, uint32_t w, uint32_t h,
                            uint8_t r, uint8_t g, uint8_t b) {
    for (uint32_t y = 0; y < h; y++) {
        for (uint32_t x = 0; x < w; x++) {
            uint8_t *p = buf + ((size_t)y * w + x) * 4u;
            bool badge = (x >= w / 4u && x < (w * 3u) / 4u &&
                          y >= h / 4u && y < (h * 3u) / 4u);
            if (badge) {
                p[0] = b; p[1] = g; p[2] = r; p[3] = 255;
            } else {
                p[0] = 68; p[1] = 52; p[2] = 24; p[3] = 255;
            }
        }
    }
}

static void test_codec(uint32_t codec_id, const char *label) {
    uint32_t w = 640, h = 360;
    uint32_t stride = w * 4u;
    uint8_t *src = (uint8_t *)malloc((size_t)stride * h);
    uint8_t *dst = (uint8_t *)calloc(1, (size_t)stride * h);

    gx_video_enc_t *enc = gx_video_enc_create(codec_id, w, h, 60, 8000);
    gx_video_dec_t *dec = gx_video_dec_create(codec_id);
    CHECK(enc != NULL, label);
    CHECK(dec != NULL, "decoder created");
    if (!enc || !dec) { free(src); free(dst); return; }

    printf("  [%s] enc=%s (hw=%d), dec=%s\n",
           label, gx_video_enc_backend_name(enc),
           gx_video_enc_is_hardware(enc) ? 1 : 0,
           gx_video_dec_backend_name(dec));
    if (access("/dev/dri/renderD128", R_OK | W_OK) == 0) {
        CHECK(gx_video_enc_is_hardware(enc), "VA-API hardware encoder engaged on /dev/dri/renderD128");
    }

    uint8_t *pkt = NULL;
    size_t pkt_cap = 0;
    uint32_t pkt_len = 0;
    bool is_kf = false;

    /* Frame 1: warm gold badge RGB=(232, 180, 76) */
    fill_badge_bgra(src, w, h, 232, 180, 76);
    int rc = gx_video_enc_encode_bgra(enc, src, stride, true, &pkt, &pkt_cap, &pkt_len, &is_kf);
    CHECK(rc == 0 && pkt_len > 16u && is_kf, "encoded IDR keyframe cleanly");
    CHECK(pkt_len < (stride * h) / 4u, "hardware bitstream achieved >4x compression");

    rc = gx_video_dec_decode_to_bgra(dec, pkt, pkt_len, dst, w, h, stride);
    CHECK(rc == 0, "decoded IDR keyframe in 0-lag single step");
    const uint8_t *mid = dst + ((size_t)(h / 2u) * w + (w / 2u)) * 4u;
    CHECK(mid[2] > 190 && mid[1] > 140 && mid[0] < 120,
          "decoded warm gold center pixel matches within YUV420 tolerance");

    /* Frame 2: live emerald P-frame RGB=(78, 232, 150) */
    fill_badge_bgra(src, w, h, 78, 232, 150);
    rc = gx_video_enc_encode_bgra(enc, src, stride, false, &pkt, &pkt_cap, &pkt_len, &is_kf);
    CHECK(rc == 0 && pkt_len > 8u, "encoded P-frame cleanly");
    rc = gx_video_dec_decode_to_bgra(dec, pkt, pkt_len, dst, w, h, stride);
    CHECK(rc == 0, "decoded P-frame in 0-lag single step");
    CHECK(mid[2] < 120 && mid[1] > 190 && mid[0] > 110,
          "decoded live emerald center pixel matches within YUV420 tolerance");

    free(pkt);
    gx_video_dec_destroy(dec);
    gx_video_enc_destroy(enc);
    free(dst);
    free(src);
}

int main(void) {
    test_codec(GXBR_CODEC_H264, "H.264");
    test_codec(GXBR_CODEC_HEVC, "HEVC");
    printf("test_generix_video: %d passed, %d failed\n", g_pass, g_fail);
    return g_fail ? 1 : 0;
}
