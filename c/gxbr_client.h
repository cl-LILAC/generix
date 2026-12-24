/*
 * c/gxbr_client.h — Zero-allocation C11 GXBR v2 client shim for SBCL CFFI
 * (build/libgenerix_gxbr_client.so).
 *
 * Lets a live (or headless) Generix Lisp desktop export a native-lisp-window
 * directly into a generix-stream server's AF_UNIX SOCK_SEQPACKET GXBR socket
 * with persistent memfd SHM and zero Lisp heap allocation on idle polls.
 *
 * ZERO Wayland / ZERO wlroots dependencies.
 */

#ifndef GENERIX_GXBR_CLIENT_H
#define GENERIX_GXBR_CLIENT_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct gxbr_client gxbr_client_t;

/* Flat C event record returned by gxbr_client_poll_event (zero allocation). */
typedef struct gxbr_client_event {
    uint32_t kind;        /* KMS_K2B_* or 0 (none) / 0xFFFFFFFF (EOF) */
    uint32_t bridge_id;
    uint32_t u0;          /* width / keycode / button / source */
    uint32_t u1;          /* height / keysym / state / discrete(bitcast) */
    uint32_t u2;          /* state_flags / modifiers */
    uint32_t u3;          /* key_state / refresh_mhz */
    float    f0;          /* sx / dx / scale */
    float    f1;          /* sy / dy */
} gxbr_client_event_t;

gxbr_client_t *gxbr_client_connect(const char *sock_path, const char *host_label);
void           gxbr_client_destroy(gxbr_client_t *c);
int            gxbr_client_is_alive(const gxbr_client_t *c);

int gxbr_client_surface_map(gxbr_client_t *c, uint32_t bridge_id,
                            const char *app_id, const char *title,
                            uint32_t init_w, uint32_t init_h);
int gxbr_client_surface_meta(gxbr_client_t *c, uint32_t bridge_id,
                             const char *app_id, const char *title);
int gxbr_client_surface_unmap(gxbr_client_t *c, uint32_t bridge_id);

/* Copy BGRA8888 premultiplied pixels from src_pixels (canvas-sap) into the
 * persistent memfd and commit the damaged rectangle over GXBR. */
int gxbr_client_commit_bgra(gxbr_client_t *c, uint32_t bridge_id,
                            uint32_t width, uint32_t height, uint32_t src_stride,
                            int32_t dmg_x, int32_t dmg_y,
                            uint32_t dmg_w, uint32_t dmg_h,
                            const uint8_t *src_pixels);

/* Non-blocking poll of next KMS_K2B_* event.
 * Returns: 1 = event filled, 0 = EAGAIN (idle), -1 = EOF/disconnected. */
int gxbr_client_poll_event(gxbr_client_t *c, gxbr_client_event_t *out_ev);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_GXBR_CLIENT_H */
