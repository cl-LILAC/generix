/*
 * c/generix_stream_wl_sink.h — Lightweight Wayland xdg-shell + wl_shm fallback
 * receiver for generix-stream, enabling streamed remote windows to display
 * natively on libhal_wlroots.so (or any Wayland compositor) without forcing
 * --backend kms on the receiving host.
 */

#ifndef GENERIX_STREAM_WL_SINK_H
#define GENERIX_STREAM_WL_SINK_H

#include "hal_kms_bridge_proto.h"
#include <stdbool.h>
#include <stdint.h>

typedef struct gx_wl_sink gx_wl_sink_t;

typedef struct gx_wl_sink_cbs {
    void (*on_k2b_msg)(void *user, uint16_t kind, uint32_t bridge_id,
                       const void *payload, uint32_t payload_len);
} gx_wl_sink_cbs_t;

gx_wl_sink_t *gx_wl_sink_create(const char *host_label,
                                gx_wl_sink_cbs_t cbs,
                                void *user_data);
void          gx_wl_sink_destroy(gx_wl_sink_t *sink);
int           gx_wl_sink_fd(const gx_wl_sink_t *sink);
int           gx_wl_sink_dispatch(gx_wl_sink_t *sink);
void          gx_wl_sink_flush(gx_wl_sink_t *sink);

/* Surface operations driven by incoming GXBR control + decoded pixel buffers */
int  gx_wl_sink_map_surface(gx_wl_sink_t *sink, uint32_t bridge_id,
                            const char *app_id, const char *title,
                            uint32_t init_w, uint32_t init_h);
void gx_wl_sink_update_meta(gx_wl_sink_t *sink, uint32_t bridge_id,
                            const char *app_id, const char *title);
void gx_wl_sink_unmap_surface(gx_wl_sink_t *sink, uint32_t bridge_id);
void gx_wl_sink_unmap_all(gx_wl_sink_t *sink);

/* Commit full or partial RGBA/BGRA damage update into surface's wl_shm buffer */
int  gx_wl_sink_commit_pixels(gx_wl_sink_t *sink, uint32_t bridge_id,
                              uint32_t width, uint32_t height,
                              uint32_t pixel_format,
                              int32_t dmg_x, int32_t dmg_y,
                              uint32_t dmg_w, uint32_t dmg_h,
                              const uint8_t *rect_pixels, uint32_t rect_stride);

#endif /* GENERIX_STREAM_WL_SINK_H */
