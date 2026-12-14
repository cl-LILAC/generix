/*
 * Generix GBC Studio Linux evdev Gamepad Library (ABI v1)
 *
 * Pure C11, zero external dependencies (Linux <linux/input.h> evdev only).
 * Scans /dev/input/event* non-blockingly for connected gamepads and produces
 * the 8-bit Game Boy / Game Boy Color joypad bitmask (matching SameBoy's
 * GB_key_mask_t) plus an auxiliary action bitmask (bit 0 = L1 / Rewind).
 */

#ifndef GENERIX_GBC_GAMEPAD_H
#define GENERIX_GBC_GAMEPAD_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define GX_PAD_ABI_VERSION 1u
#define GX_PAD_MAX_DEVICES 16u

/* GBC joypad bitmask (matches GX_GBC_KEY_* / SameBoy GB_key_mask_t) */
enum gx_pad_gbc_key {
    GX_PAD_GBC_RIGHT  = (1u << 0),
    GX_PAD_GBC_LEFT   = (1u << 1),
    GX_PAD_GBC_UP     = (1u << 2),
    GX_PAD_GBC_DOWN   = (1u << 3),
    GX_PAD_GBC_A      = (1u << 4),
    GX_PAD_GBC_B      = (1u << 5),
    GX_PAD_GBC_SELECT = (1u << 6),
    GX_PAD_GBC_START  = (1u << 7)
};

/* Auxiliary studio action bitmask returned by gx_pad_poll_extra_mask */
enum gx_pad_extra_key {
    GX_PAD_EXTRA_REWIND       = (1u << 0), /* BTN_TL / L1 */
    GX_PAD_EXTRA_FAST_FORWARD = (1u << 1)  /* BTN_TR / R1 */
};

typedef struct gx_pad_ctx gx_pad_ctx_t;

/* Returns GX_PAD_ABI_VERSION (1). */
uint32_t gx_pad_abi_version(void);

/* Allocates gamepad context and performs an initial /dev/input/event* scan. */
gx_pad_ctx_t *gx_pad_create(void);

/* Closes all open evdev file descriptors and frees CTX (safe on NULL). */
void gx_pad_destroy(gx_pad_ctx_t *ctx);

/*
 * Rescans /dev/input/event* non-blockingly for gamepads.
 * Returns number of connected gamepads (>= 0), or -1 if CTX is NULL.
 */
int32_t gx_pad_rescan(gx_pad_ctx_t *ctx);

/* Returns current count of connected gamepads (0 if CTX is NULL). */
uint32_t gx_pad_device_count(gx_pad_ctx_t *ctx);

/*
 * Copies NUL-terminated device name for gamepad IDX into OUT (capacity CAP).
 * Returns string length written (excluding NUL), or -1 on invalid args.
 */
int32_t gx_pad_device_name(gx_pad_ctx_t *ctx, uint32_t idx, char *out, size_t cap);

/*
 * Zero-allocation non-blocking evdev poll returning the combined 8-bit GBC
 * joypad bitmask across all connected gamepads (0 if CTX is NULL or none).
 * Automatically recovers from hot-unplug (ENODEV).
 */
uint8_t gx_pad_poll_gbc_mask(gx_pad_ctx_t *ctx);

/*
 * Zero-allocation non-blocking evdev poll returning the combined 32-bit extra
 * action mask across all connected gamepads (bit 0 = BTN_TL / L1 Rewind).
 */
uint32_t gx_pad_poll_extra_mask(gx_pad_ctx_t *ctx);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_GBC_GAMEPAD_H */
