/*
 * c/generix_stream_video.h — Low-latency H.264 / HEVC hardware-accelerated
 * video codec wrapper for generix-stream (Milestone 2).
 *
 * Encoder priority:
 *   1. VA-API hardware encode (h264_vaapi / hevc_vaapi via /dev/dri/renderD128)
 *   2. V4L2 M2M hardware encode (h264_v4l2m2m / hevc_v4l2m2m)
 *   3. Low-latency software fallback (libx264 / libx265 ultrafast zerolatency)
 *
 * Decoder priority:
 *   1. V4L2 M2M hardware decode on ARM SBCs (h264_v4l2m2m / hevc_v4l2m2m, e.g. MNT Reform Hantro)
 *   2. Low-latency FFmpeg h264 / hevc decoder (0-frame reorder lag)
 *
 * ZERO Wayland / ZERO wlroots dependencies.
 */

#ifndef GENERIX_STREAM_VIDEO_H
#define GENERIX_STREAM_VIDEO_H

#include "hal_kms_bridge_proto.h"
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct gx_video_enc gx_video_enc_t;
typedef struct gx_video_dec gx_video_dec_t;

/* Create a low-latency encoder for codec_id (GXBR_CODEC_H264 or GXBR_CODEC_HEVC).
 * bitrate_kbps == 0 uses a sensible resolution-scaled default (e.g. 10000 kbps). */
gx_video_enc_t *gx_video_enc_create(uint32_t codec_id,
                                    uint32_t width, uint32_t height,
                                    uint32_t fps, uint32_t bitrate_kbps);
void            gx_video_enc_destroy(gx_video_enc_t *enc);
const char     *gx_video_enc_backend_name(const gx_video_enc_t *enc);
bool            gx_video_enc_is_hardware(const gx_video_enc_t *enc);

/* Encode one BGRA8888 (B,G,R,A in memory = AV_PIX_FMT_BGRA) frame into an
 * Annex-B bitstream packet. Caller supplies reusable *out_buf / *out_cap
 * (grown via realloc as needed). Sets *out_len and *out_is_keyframe.
 * Returns 0 on packet produced, 1 on EAGAIN (no packet yet), -1 on error. */
int gx_video_enc_encode_bgra(gx_video_enc_t *enc,
                             const uint8_t *bgra, uint32_t stride,
                             bool force_idr,
                             uint8_t **out_buf, size_t *out_cap,
                             uint32_t *out_len, bool *out_is_keyframe);

/* Create a low-latency decoder for codec_id (GXBR_CODEC_H264 or GXBR_CODEC_HEVC). */
gx_video_dec_t *gx_video_dec_create(uint32_t codec_id);
void            gx_video_dec_destroy(gx_video_dec_t *dec);
const char     *gx_video_dec_backend_name(const gx_video_dec_t *dec);

/* Decode one Annex-B packet into tightly-packed BGRA8888 (out_w * 4 stride)
 * written into dst_bgra (capacity >= dst_stride * dst_h). Clips to (dst_w, dst_h).
 * Returns 0 on frame decoded, 1 on need more data, -1 on error. */
int gx_video_dec_decode_to_bgra(gx_video_dec_t *dec,
                                const uint8_t *bitstream, uint32_t len,
                                uint8_t *dst_bgra, uint32_t dst_w, uint32_t dst_h,
                                uint32_t dst_stride);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_STREAM_VIDEO_H */
