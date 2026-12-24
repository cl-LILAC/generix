/*
 * c/generix_stream_video.c — Low-latency VA-API / V4L2 / x264 H.264 & HEVC
 * hardware-first video encoder & decoder for generix-stream (Milestone 2).
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_stream_video.h"

#include <libavcodec/avcodec.h>
#include <libavutil/hwcontext.h>
#include <libavutil/imgutils.h>
#include <libavutil/log.h>
#include <libavutil/opt.h>
#include <libswscale/swscale.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

struct gx_video_enc {
    uint32_t            codec_id;
    uint32_t            src_w;
    uint32_t            src_h;
    uint32_t            enc_w;
    uint32_t            enc_h;
    uint64_t            pts;
    bool                is_hardware;
    bool                is_vaapi;
    char                backend_name[64];

    AVCodecContext     *avctx;
    AVBufferRef        *hw_dev_ctx;
    AVBufferRef        *hw_frames_ctx;
    AVFrame            *sw_frame;
    AVFrame            *hw_frame;
    AVPacket           *pkt;
    struct SwsContext  *sws;
    uint32_t            sws_src_stride;
};

struct gx_video_dec {
    uint32_t            codec_id;
    char                backend_name[64];

    AVCodecContext     *avctx;
    AVFrame            *frame;
    AVPacket           *pkt;
    struct SwsContext  *sws;
    int                 sws_w;
    int                 sws_h;
    enum AVPixelFormat  sws_fmt;
    uint32_t            sws_dst_w;
    uint32_t            sws_dst_h;
};

static void silence_ffmpeg_once(void) {
    static bool done = false;
    if (!done) {
        av_log_set_level(AV_LOG_ERROR);
        done = true;
    }
}

static uint32_t default_bitrate_bps(uint32_t w, uint32_t h, uint32_t bitrate_kbps) {
    if (bitrate_kbps > 0) return bitrate_kbps * 1000u;
    uint64_t pixels = (uint64_t)w * (uint64_t)h;
    if (pixels >= 1920ULL * 1080ULL) return 12000000u;
    if (pixels >= 1280ULL * 720ULL)  return 8000000u;
    return 4000000u;
}

static bool try_open_vaapi_encoder(gx_video_enc_t *enc, const char *name,
                                   uint32_t fps, uint32_t bps) {
    const char *dev_path = getenv("GENERIX_VAAPI_DEVICE");
    if (!dev_path || !dev_path[0]) dev_path = "/dev/dri/renderD128";
    if (access(dev_path, R_OK | W_OK) != 0) return false;

    const AVCodec *codec = avcodec_find_encoder_by_name(name);
    if (!codec) return false;

    AVBufferRef *hw_dev = NULL;
    if (av_hwdevice_ctx_create(&hw_dev, AV_HWDEVICE_TYPE_VAAPI, dev_path, NULL, 0) < 0) {
        return false;
    }

    AVBufferRef *hw_frames_ref = av_hwframe_ctx_alloc(hw_dev);
    if (!hw_frames_ref) {
        av_buffer_unref(&hw_dev);
        return false;
    }

    AVHWFramesContext *fctx = (AVHWFramesContext *)hw_frames_ref->data;
    fctx->format = AV_PIX_FMT_VAAPI;
    fctx->sw_format = AV_PIX_FMT_NV12;
    fctx->width = (int)enc->enc_w;
    fctx->height = (int)enc->enc_h;
    fctx->initial_pool_size = 8;
    if (av_hwframe_ctx_init(hw_frames_ref) < 0) {
        av_buffer_unref(&hw_frames_ref);
        av_buffer_unref(&hw_dev);
        return false;
    }

    AVCodecContext *avctx = avcodec_alloc_context3(codec);
    if (!avctx) {
        av_buffer_unref(&hw_frames_ref);
        av_buffer_unref(&hw_dev);
        return false;
    }

    avctx->width = (int)enc->enc_w;
    avctx->height = (int)enc->enc_h;
    avctx->time_base = (AVRational){ 1, (int)(fps ? fps : 60u) };
    avctx->framerate = (AVRational){ (int)(fps ? fps : 60u), 1 };
    avctx->pix_fmt = AV_PIX_FMT_VAAPI;
    avctx->sw_pix_fmt = AV_PIX_FMT_NV12;
    avctx->hw_frames_ctx = av_buffer_ref(hw_frames_ref);
    avctx->bit_rate = (int64_t)bps;
    avctx->rc_max_rate = (int64_t)bps + (int64_t)(bps / 2u);
    avctx->rc_buffer_size = (int64_t)(bps / 4u);
    avctx->gop_size = (int)(fps ? fps : 60u);
    avctx->max_b_frames = 0;
    avctx->flags |= AV_CODEC_FLAG_LOW_DELAY;
    avctx->flags &= ~AV_CODEC_FLAG_GLOBAL_HEADER;

    av_opt_set(avctx->priv_data, "rc_mode", "VBR", 0);
    av_opt_set(avctx->priv_data, "async_depth", "1", 0);
    av_opt_set(avctx->priv_data, "aud", "0", 0);

    if (avcodec_open2(avctx, codec, NULL) < 0) {
        avcodec_free_context(&avctx);
        av_buffer_unref(&hw_frames_ref);
        av_buffer_unref(&hw_dev);
        return false;
    }

    enc->avctx = avctx;
    enc->hw_dev_ctx = hw_dev;
    enc->hw_frames_ctx = hw_frames_ref;
    enc->is_hardware = true;
    enc->is_vaapi = true;
    snprintf(enc->backend_name, sizeof(enc->backend_name), "%s", name);
    return true;
}

static bool try_open_sw_or_m2m_encoder(gx_video_enc_t *enc, const char *name,
                                       bool is_hw, uint32_t fps, uint32_t bps) {
    const AVCodec *codec = avcodec_find_encoder_by_name(name);
    if (!codec) return false;

    AVCodecContext *avctx = avcodec_alloc_context3(codec);
    if (!avctx) return false;

    avctx->width = (int)enc->enc_w;
    avctx->height = (int)enc->enc_h;
    avctx->time_base = (AVRational){ 1, (int)(fps ? fps : 60u) };
    avctx->framerate = (AVRational){ (int)(fps ? fps : 60u), 1 };
    avctx->pix_fmt = is_hw ? AV_PIX_FMT_NV12 : AV_PIX_FMT_YUV420P;
    avctx->bit_rate = (int64_t)bps;
    avctx->gop_size = (int)(fps ? fps : 60u);
    avctx->max_b_frames = 0;
    avctx->thread_count = is_hw ? 1 : 4;
    avctx->flags |= AV_CODEC_FLAG_LOW_DELAY;
    avctx->flags &= ~AV_CODEC_FLAG_GLOBAL_HEADER;

    if (!is_hw) {
        av_opt_set(avctx->priv_data, "preset", "ultrafast", 0);
        av_opt_set(avctx->priv_data, "tune", "zerolatency", 0);
        if (enc->codec_id == GXBR_CODEC_HEVC) {
            av_opt_set(avctx->priv_data, "x265-params",
                       "log-level=none:repeat-headers=1:bframes=0", 0);
        }
    }

    if (avcodec_open2(avctx, codec, NULL) < 0) {
        avcodec_free_context(&avctx);
        return false;
    }

    enc->avctx = avctx;
    enc->is_hardware = is_hw;
    enc->is_vaapi = false;
    snprintf(enc->backend_name, sizeof(enc->backend_name), "%s", name);
    return true;
}

gx_video_enc_t *gx_video_enc_create(uint32_t codec_id,
                                    uint32_t width, uint32_t height,
                                    uint32_t fps, uint32_t bitrate_kbps) {
    if ((codec_id != GXBR_CODEC_H264 && codec_id != GXBR_CODEC_HEVC) ||
        width == 0 || height == 0) {
        return NULL;
    }
    silence_ffmpeg_once();

    gx_video_enc_t *enc = (gx_video_enc_t *)calloc(1, sizeof(*enc));
    if (!enc) return NULL;
    enc->codec_id = codec_id;
    enc->src_w = width;
    enc->src_h = height;
    /* NV12 / YUV420P require even dimensions */
    enc->enc_w = (width + 1u) & ~1u;
    enc->enc_h = (height + 1u) & ~1u;
    if (enc->enc_w < 16u) enc->enc_w = 16u;
    if (enc->enc_h < 16u) enc->enc_h = 16u;

    uint32_t bps = default_bitrate_bps(enc->enc_w, enc->enc_h, bitrate_kbps);
    bool force_sw = (getenv("GENERIX_VIDEO_FORCE_SW") &&
                     strcmp(getenv("GENERIX_VIDEO_FORCE_SW"), "1") == 0);

    bool ok = false;
    if (codec_id == GXBR_CODEC_H264) {
        if (!force_sw) ok = try_open_vaapi_encoder(enc, "h264_vaapi", fps, bps);
        if (!ok && !force_sw) ok = try_open_sw_or_m2m_encoder(enc, "h264_v4l2m2m", true, fps, bps);
        if (!ok) ok = try_open_sw_or_m2m_encoder(enc, "libx264", false, fps, bps);
    } else {
        if (!force_sw) ok = try_open_vaapi_encoder(enc, "hevc_vaapi", fps, bps);
        if (!ok && !force_sw) ok = try_open_sw_or_m2m_encoder(enc, "hevc_v4l2m2m", true, fps, bps);
        if (!ok) ok = try_open_sw_or_m2m_encoder(enc, "libx265", false, fps, bps);
    }

    if (!ok) {
        gx_video_enc_destroy(enc);
        return NULL;
    }

    enc->sw_frame = av_frame_alloc();
    enc->pkt = av_packet_alloc();
    if (!enc->sw_frame || !enc->pkt) {
        gx_video_enc_destroy(enc);
        return NULL;
    }

    enc->sw_frame->width = (int)enc->enc_w;
    enc->sw_frame->height = (int)enc->enc_h;
    enc->sw_frame->format = enc->is_vaapi ? AV_PIX_FMT_NV12 : enc->avctx->pix_fmt;
    if (av_frame_get_buffer(enc->sw_frame, 32) < 0) {
        gx_video_enc_destroy(enc);
        return NULL;
    }

    if (enc->is_vaapi) {
        enc->hw_frame = av_frame_alloc();
        if (!enc->hw_frame) {
            gx_video_enc_destroy(enc);
            return NULL;
        }
    }

    enc->sws = sws_getContext((int)enc->src_w, (int)enc->src_h, AV_PIX_FMT_BGRA,
                              (int)enc->enc_w, (int)enc->enc_h,
                              (enum AVPixelFormat)enc->sw_frame->format,
                              SWS_FAST_BILINEAR, NULL, NULL, NULL);
    if (!enc->sws) {
        gx_video_enc_destroy(enc);
        return NULL;
    }

    return enc;
}

void gx_video_enc_destroy(gx_video_enc_t *enc) {
    if (!enc) return;
    if (enc->sws) sws_freeContext(enc->sws);
    if (enc->pkt) av_packet_free(&enc->pkt);
    if (enc->hw_frame) av_frame_free(&enc->hw_frame);
    if (enc->sw_frame) av_frame_free(&enc->sw_frame);
    if (enc->avctx) avcodec_free_context(&enc->avctx);
    if (enc->hw_frames_ctx) av_buffer_unref(&enc->hw_frames_ctx);
    if (enc->hw_dev_ctx) av_buffer_unref(&enc->hw_dev_ctx);
    free(enc);
}

const char *gx_video_enc_backend_name(const gx_video_enc_t *enc) {
    return enc ? enc->backend_name : "";
}

bool gx_video_enc_is_hardware(const gx_video_enc_t *enc) {
    return enc ? enc->is_hardware : false;
}

int gx_video_enc_encode_bgra(gx_video_enc_t *enc,
                             const uint8_t *bgra, uint32_t stride,
                             bool force_idr,
                             uint8_t **out_buf, size_t *out_cap,
                             uint32_t *out_len, bool *out_is_keyframe) {
    if (!enc || !bgra || !out_buf || !out_cap || !out_len) return -1;
    if (av_frame_make_writable(enc->sw_frame) < 0) return -1;

    const uint8_t *src_slices[1] = { bgra };
    int src_strides[1] = { (int)stride };
    sws_scale(enc->sws, src_slices, src_strides, 0, (int)enc->src_h,
              enc->sw_frame->data, enc->sw_frame->linesize);

    AVFrame *submit = enc->sw_frame;
    if (enc->is_vaapi) {
        av_frame_unref(enc->hw_frame);
        if (av_hwframe_get_buffer(enc->hw_frames_ctx, enc->hw_frame, 0) < 0) return -1;
        if (av_hwframe_transfer_data(enc->hw_frame, enc->sw_frame, 0) < 0) return -1;
        submit = enc->hw_frame;
    }

    submit->pts = (int64_t)enc->pts++;
    submit->pict_type = force_idr ? AV_PICTURE_TYPE_I : AV_PICTURE_TYPE_NONE;
    if (force_idr) submit->flags |= AV_FRAME_FLAG_KEY;
    else           submit->flags &= ~AV_FRAME_FLAG_KEY;

    int rv = avcodec_send_frame(enc->avctx, submit);
    if (rv < 0) return -1;

    av_packet_unref(enc->pkt);
    rv = avcodec_receive_packet(enc->avctx, enc->pkt);
    if (rv == AVERROR(EAGAIN)) return 1;
    if (rv < 0) return -1;

    size_t need = (size_t)enc->pkt->size;
    if (need > *out_cap) {
        uint8_t *nb = (uint8_t *)realloc(*out_buf, need);
        if (!nb) {
            av_packet_unref(enc->pkt);
            return -1;
        }
        *out_buf = nb;
        *out_cap = need;
    }
    memcpy(*out_buf, enc->pkt->data, need);
    *out_len = (uint32_t)need;
    if (out_is_keyframe) *out_is_keyframe = (enc->pkt->flags & AV_PKT_FLAG_KEY) != 0;
    av_packet_unref(enc->pkt);
    return 0;
}

/* --------------------------------------------------------------------------
 * Low-Latency H.264 / HEVC Decoder (V4L2 M2M hardware-first on ARM -> FFmpeg)
 * -------------------------------------------------------------------------- */
static bool try_open_decoder(gx_video_dec_t *dec, const char *name, enum AVCodecID cid) {
    const AVCodec *codec = name ? avcodec_find_decoder_by_name(name)
                                : avcodec_find_decoder(cid);
    if (!codec) return false;

    AVCodecContext *avctx = avcodec_alloc_context3(codec);
    if (!avctx) return false;

    avctx->flags |= AV_CODEC_FLAG_LOW_DELAY;
    avctx->flags2 |= AV_CODEC_FLAG2_FAST;
    avctx->thread_count = 1; /* zero frame-threading latency */

    if (avcodec_open2(avctx, codec, NULL) < 0) {
        avcodec_free_context(&avctx);
        return false;
    }
    dec->avctx = avctx;
    snprintf(dec->backend_name, sizeof(dec->backend_name), "%s", codec->name);
    return true;
}

gx_video_dec_t *gx_video_dec_create(uint32_t codec_id) {
    if (codec_id != GXBR_CODEC_H264 && codec_id != GXBR_CODEC_HEVC) return NULL;
    silence_ffmpeg_once();

    gx_video_dec_t *dec = (gx_video_dec_t *)calloc(1, sizeof(*dec));
    if (!dec) return NULL;
    dec->codec_id = codec_id;
    dec->sws_fmt = AV_PIX_FMT_NONE;

    bool ok = false;
#if defined(__aarch64__) || defined(__arm__)
    /* On ARM SBCs (e.g. MNT Reform i.MX8MQ Hantro VPU), prefer V4L2 M2M hardware decode */
    if (!getenv("GENERIX_VIDEO_FORCE_SW")) {
        ok = try_open_decoder(dec,
                              (codec_id == GXBR_CODEC_H264) ? "h264_v4l2m2m" : "hevc_v4l2m2m",
                              AV_CODEC_ID_NONE);
    }
#endif
    if (!ok) {
        ok = try_open_decoder(dec, NULL,
                              (codec_id == GXBR_CODEC_H264) ? AV_CODEC_ID_H264 : AV_CODEC_ID_HEVC);
    }
    if (!ok) {
        gx_video_dec_destroy(dec);
        return NULL;
    }

    dec->frame = av_frame_alloc();
    dec->pkt = av_packet_alloc();
    if (!dec->frame || !dec->pkt) {
        gx_video_dec_destroy(dec);
        return NULL;
    }
    return dec;
}

void gx_video_dec_destroy(gx_video_dec_t *dec) {
    if (!dec) return;
    if (dec->sws) sws_freeContext(dec->sws);
    if (dec->pkt) av_packet_free(&dec->pkt);
    if (dec->frame) av_frame_free(&dec->frame);
    if (dec->avctx) avcodec_free_context(&dec->avctx);
    free(dec);
}

const char *gx_video_dec_backend_name(const gx_video_dec_t *dec) {
    return dec ? dec->backend_name : "";
}

int gx_video_dec_decode_to_bgra(gx_video_dec_t *dec,
                                const uint8_t *bitstream, uint32_t len,
                                uint8_t *dst_bgra, uint32_t dst_w, uint32_t dst_h,
                                uint32_t dst_stride) {
    if (!dec || !bitstream || len == 0 || !dst_bgra || dst_w == 0 || dst_h == 0) {
        return -1;
    }

    av_packet_unref(dec->pkt);
    if (av_new_packet(dec->pkt, (int)len) < 0) return -1;
    memcpy(dec->pkt->data, bitstream, len);

    int rv = avcodec_send_packet(dec->avctx, dec->pkt);
    av_packet_unref(dec->pkt);
    if (rv < 0) return -1;

    av_frame_unref(dec->frame);
    rv = avcodec_receive_frame(dec->avctx, dec->frame);
    if (rv == AVERROR(EAGAIN)) return 1;
    if (rv < 0) return -1;

    enum AVPixelFormat sfmt = (enum AVPixelFormat)dec->frame->format;
    if (!dec->sws || dec->sws_w != dec->frame->width || dec->sws_h != dec->frame->height ||
        dec->sws_fmt != sfmt || dec->sws_dst_w != dst_w || dec->sws_dst_h != dst_h) {
        if (dec->sws) sws_freeContext(dec->sws);
        dec->sws = sws_getContext(dec->frame->width, dec->frame->height, sfmt,
                                  (int)dst_w, (int)dst_h, AV_PIX_FMT_BGRA,
                                  SWS_FAST_BILINEAR, NULL, NULL, NULL);
        if (!dec->sws) return -1;
        dec->sws_w = dec->frame->width;
        dec->sws_h = dec->frame->height;
        dec->sws_fmt = sfmt;
        dec->sws_dst_w = dst_w;
        dec->sws_dst_h = dst_h;
    }

    uint8_t *dst_slices[1] = { dst_bgra };
    int dst_strides[1] = { (int)dst_stride };
    sws_scale(dec->sws, (const uint8_t *const *)dec->frame->data,
              dec->frame->linesize, 0, dec->frame->height,
              dst_slices, dst_strides);
    return 0;
}
