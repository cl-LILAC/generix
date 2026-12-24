/*
 * c/generix_stream_wire.h — GXBR v2 over QUIC wire framing shared between
 * generix-stream (client/server), generix-wl-bridge, and native Generix
 * stream exporters.
 *
 * Control messages travel on QUIC bidirectional stream 0 as exact
 * (kms_bridge_hdr_t + payload) packets.
 *
 * Frame payloads travel on per-frame QUIC unidirectional streams as
 * (gx_stream_frame_hdr_t + codec payload bytes) so stale frames can be
 * aborted with QUIC RESET_STREAM without head-of-line blocking.
 */

#ifndef GENERIX_STREAM_WIRE_H
#define GENERIX_STREAM_WIRE_H

#include "hal_kms_bridge_proto.h"
#include <stdint.h>

#define GX_STREAM_FRAME_MAGIC       0x52465847u /* "GXFR" */
#define GX_STREAM_FRAME_FLAG_FULL   (1u << 0)   /* keyframe / full surface */

#define GX_STREAM_DEFAULT_CREDITS   2u
#define GX_STREAM_GRACE_MS          15000u

typedef struct gx_stream_frame_hdr {
    uint32_t magic;        /* GX_STREAM_FRAME_MAGIC */
    uint32_t bridge_id;
    uint64_t frame_seq;
    uint32_t width;
    uint32_t height;
    uint32_t full_stride;
    uint32_t pixel_format; /* KMS_BRIDGE_SHM_ARGB8888 / XRGB8888 */
    uint32_t codec_id;     /* GXBR_CODEC_RAW / GXBR_CODEC_LZ4_RECT / ... */
    uint32_t flags;        /* GX_STREAM_FRAME_FLAG_* */
    int32_t  damage_x;
    int32_t  damage_y;
    uint32_t damage_w;
    uint32_t damage_h;
    uint32_t raw_len;      /* uncompressed bytes of damaged rect */
    uint32_t payload_len;  /* compressed (or raw) payload bytes following header */
} gx_stream_frame_hdr_t;

#endif /* GENERIX_STREAM_WIRE_H */
