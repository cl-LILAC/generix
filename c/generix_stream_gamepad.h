/*
 * c/generix_stream_gamepad.h — Zero-dependency Linux evdev gamepad reader
 * (receiver side) and optional /dev/uinput virtual gamepad emitter (sender side)
 * for generix-stream (Milestone 2).
 *
 * Emits kms_k2b_gamepad_t ONLY on state change (0 bytes on idle).
 * ZERO Wayland / ZERO wlroots dependencies.
 */

#ifndef GENERIX_STREAM_GAMEPAD_H
#define GENERIX_STREAM_GAMEPAD_H

#include "hal_kms_bridge_proto.h"
#include <stdbool.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Bitmask layout for kms_k2b_gamepad_t.buttons */
#define GX_GPAD_BTN_A       (1u << 0)
#define GX_GPAD_BTN_B       (1u << 1)
#define GX_GPAD_BTN_X       (1u << 2)
#define GX_GPAD_BTN_Y       (1u << 3)
#define GX_GPAD_BTN_L1      (1u << 4)
#define GX_GPAD_BTN_R1      (1u << 5)
#define GX_GPAD_BTN_SELECT  (1u << 6)
#define GX_GPAD_BTN_START   (1u << 7)
#define GX_GPAD_BTN_MODE    (1u << 8)
#define GX_GPAD_BTN_L3      (1u << 9)
#define GX_GPAD_BTN_R3      (1u << 10)
#define GX_GPAD_BTN_UP      (1u << 11)
#define GX_GPAD_BTN_DOWN    (1u << 12)
#define GX_GPAD_BTN_LEFT    (1u << 13)
#define GX_GPAD_BTN_RIGHT   (1u << 14)

typedef struct gx_gpad_reader gx_gpad_reader_t;
typedef struct gx_gpad_uinput gx_gpad_uinput_t;

gx_gpad_reader_t *gx_gpad_reader_create(void);
void              gx_gpad_reader_destroy(gx_gpad_reader_t *r);

/* Non-blocking evdev poll. Returns true and fills *out ONLY when gamepad state
 * changed since the previous poll (0 bytes transmitted when idle). */
bool              gx_gpad_reader_poll(gx_gpad_reader_t *r, kms_k2b_gamepad_t *out);

/* Optional /dev/uinput virtual gamepad on sender host (returns NULL cleanly if
 * /dev/uinput is unavailable or lacks permissions). */
gx_gpad_uinput_t *gx_gpad_uinput_create(const char *name);
void              gx_gpad_uinput_destroy(gx_gpad_uinput_t *u);
void              gx_gpad_uinput_apply(gx_gpad_uinput_t *u, const kms_k2b_gamepad_t *st);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_STREAM_GAMEPAD_H */
