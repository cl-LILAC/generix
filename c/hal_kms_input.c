/*
 * c/hal_kms_input.c — Input, XKB, hardware cursor bitmaps, clipboard, and
 * synthetic input injection for build/libhal_kms.so.
 *
 * ZERO Wayland / ZERO wlroots dependencies: talks directly to libinput,
 * libxkbcommon, and libseat (for hardware VT switching Ctrl+Alt+F1..F12).
 */

#include "hal_kms_priv.h"
#include "hal_kms_bridge_proto.h"

#include <errno.h>
#include <linux/input-event-codes.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <xkbcommon/xkbcommon-keysyms.h>

/* Modifier bitmask matching wlroots / Generix Lisp ABI */
#define KMS_MOD_SHIFT (1u << 0)
#define KMS_MOD_CAPS  (1u << 1)
#define KMS_MOD_CTRL  (1u << 2)
#define KMS_MOD_ALT   (1u << 3)
#define KMS_MOD_MOD2  (1u << 4)
#define KMS_MOD_MOD3  (1u << 5)
#define KMS_MOD_LOGO  (1u << 6)
#define KMS_MOD_MOD5  (1u << 7)

#define KMS_MAX_LI_DEVICES 64u
#define KMS_CLIP_TEXT_MAX  65535u
#define KMS_CLIP_DATA_MAX  (32u * 1024u * 1024u)

static struct libinput_device *g_li_devices[KMS_MAX_LI_DEVICES];
static bool g_vt_down[12];
static uint32_t g_swipe_fingers = 0;
static uint32_t g_pinch_fingers = 0;

/* --------------------------------------------------------------------------
 * XKB keymap + modifier translation
 * -------------------------------------------------------------------------- */
static uint32_t xkb_state_to_mods(struct xkb_state *st) {
    if (!st) return 0u;
    uint32_t m = 0u;
    if (xkb_state_mod_name_is_active(st, XKB_MOD_NAME_SHIFT, XKB_STATE_MODS_EFFECTIVE) > 0) m |= KMS_MOD_SHIFT;
    if (xkb_state_mod_name_is_active(st, XKB_MOD_NAME_CAPS,  XKB_STATE_MODS_EFFECTIVE) > 0) m |= KMS_MOD_CAPS;
    if (xkb_state_mod_name_is_active(st, XKB_MOD_NAME_CTRL,  XKB_STATE_MODS_EFFECTIVE) > 0) m |= KMS_MOD_CTRL;
    if (xkb_state_mod_name_is_active(st, XKB_MOD_NAME_ALT,   XKB_STATE_MODS_EFFECTIVE) > 0) m |= KMS_MOD_ALT;
    if (xkb_state_mod_name_is_active(st, XKB_MOD_NAME_NUM,   XKB_STATE_MODS_EFFECTIVE) > 0) m |= KMS_MOD_MOD2;
    if (xkb_state_mod_name_is_active(st, XKB_MOD_NAME_LOGO,  XKB_STATE_MODS_EFFECTIVE) > 0) m |= KMS_MOD_LOGO;
    return m;
}

void kms_input_apply_xkb(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    if (!ctx->xkb_ctx) {
        ctx->xkb_ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    }
    if (!ctx->xkb_ctx) {
        pthread_mutex_unlock(&ctx->input_lock);
        return;
    }

    struct xkb_rule_names rules = {0};
    if (ctx->xkb_layout[0] != '\0')  rules.layout  = ctx->xkb_layout;
    if (ctx->xkb_variant[0] != '\0') rules.variant = ctx->xkb_variant;
    if (ctx->xkb_options[0] != '\0') rules.options = ctx->xkb_options;

    struct xkb_keymap *km =
        xkb_keymap_new_from_names(ctx->xkb_ctx, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
    if (!km && (ctx->xkb_layout[0] != '\0' || ctx->xkb_variant[0] != '\0')) {
        struct xkb_rule_names fb = {0};
        if (ctx->xkb_options[0] != '\0') fb.options = ctx->xkb_options;
        km = xkb_keymap_new_from_names(ctx->xkb_ctx, &fb, XKB_KEYMAP_COMPILE_NO_FLAGS);
    }
    if (!km) {
        km = xkb_keymap_new_from_names(ctx->xkb_ctx, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS);
    }
    if (km) {
        struct xkb_state *st = xkb_state_new(km);
        if (st) {
            if (ctx->xkb_state)  xkb_state_unref(ctx->xkb_state);
            if (ctx->xkb_keymap) xkb_keymap_unref(ctx->xkb_keymap);
            ctx->xkb_keymap = km;
            ctx->xkb_state  = st;
            ctx->modifiers  = 0u;
        } else {
            xkb_keymap_unref(km);
        }
    }
    pthread_mutex_unlock(&ctx->input_lock);
}

/* --------------------------------------------------------------------------
 * libinput device policy application
 * -------------------------------------------------------------------------- */
static void sync_leds_locked(hal_ctx_t *ctx) {
    if (!ctx || !ctx->xkb_state) return;
    enum libinput_led leds = 0;
    if (xkb_state_led_name_is_active(ctx->xkb_state, XKB_LED_NAME_CAPS) > 0)
        leds |= LIBINPUT_LED_CAPS_LOCK;
    if (xkb_state_led_name_is_active(ctx->xkb_state, XKB_LED_NAME_NUM) > 0)
        leds |= LIBINPUT_LED_NUM_LOCK;
    if (xkb_state_led_name_is_active(ctx->xkb_state, XKB_LED_NAME_SCROLL) > 0)
        leds |= LIBINPUT_LED_SCROLL_LOCK;
    if ((uint32_t)leds == ctx->kb_leds) return;
    ctx->kb_leds = (uint32_t)leds;
    for (uint32_t i = 0; i < KMS_MAX_LI_DEVICES; i++) {
        if (g_li_devices[i] && libinput_device_has_capability(g_li_devices[i], LIBINPUT_DEVICE_CAP_KEYBOARD)) {
            libinput_device_led_update(g_li_devices[i], leds);
        }
    }
}

void kms_input_sync_leds(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    sync_leds_locked(ctx);
    pthread_mutex_unlock(&ctx->input_lock);
}

static void apply_policy_to_device(hal_ctx_t *ctx, struct libinput_device *dev) {
    if (!ctx || !dev) return;
    if (libinput_device_has_capability(dev, LIBINPUT_DEVICE_CAP_KEYBOARD)) {
        libinput_device_led_update(dev, (enum libinput_led)ctx->kb_leds);
    }
    if (libinput_device_config_tap_get_finger_count(dev) > 0) {
        libinput_device_config_tap_set_enabled(
            dev, ctx->tp_tap ? LIBINPUT_CONFIG_TAP_ENABLED : LIBINPUT_CONFIG_TAP_DISABLED);
        libinput_device_config_tap_set_button_map(dev, LIBINPUT_CONFIG_TAP_MAP_LRM);
        libinput_device_config_tap_set_drag_enabled(dev, LIBINPUT_CONFIG_DRAG_ENABLED);
    }
    if (libinput_device_config_scroll_has_natural_scroll(dev)) {
        libinput_device_config_scroll_set_natural_scroll_enabled(dev, ctx->tp_natural_scroll ? 1 : 0);
    }
    if (libinput_device_config_dwt_is_available(dev)) {
        libinput_device_config_dwt_set_enabled(
            dev, ctx->tp_dwt ? LIBINPUT_CONFIG_DWT_ENABLED : LIBINPUT_CONFIG_DWT_DISABLED);
    }
    if (libinput_device_config_accel_is_available(dev)) {
        libinput_device_config_accel_set_speed(dev, ctx->ptr_accel_speed);
        uint32_t profiles = libinput_device_config_accel_get_profiles(dev);
        enum libinput_config_accel_profile want =
            ctx->ptr_accel_flat ? LIBINPUT_CONFIG_ACCEL_PROFILE_FLAT
                                : LIBINPUT_CONFIG_ACCEL_PROFILE_ADAPTIVE;
        if (profiles & want) {
            libinput_device_config_accel_set_profile(dev, want);
        }
    }
    if (libinput_device_config_left_handed_is_available(dev)) {
        libinput_device_config_left_handed_set(dev, ctx->ptr_left_handed ? 1 : 0);
    }
}

void kms_input_apply_pointer_policy(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    for (uint32_t i = 0; i < KMS_MAX_LI_DEVICES; i++) {
        if (g_li_devices[i]) {
            apply_policy_to_device(ctx, g_li_devices[i]);
        }
    }
    pthread_mutex_unlock(&ctx->input_lock);
}

static void track_li_device_add(hal_ctx_t *ctx, struct libinput_device *dev) {
    if (!dev) return;
    pthread_mutex_lock(&ctx->input_lock);
    for (uint32_t i = 0; i < KMS_MAX_LI_DEVICES; i++) {
        if (g_li_devices[i] == dev) {
            apply_policy_to_device(ctx, dev);
            pthread_mutex_unlock(&ctx->input_lock);
            return;
        }
    }
    for (uint32_t i = 0; i < KMS_MAX_LI_DEVICES; i++) {
        if (!g_li_devices[i]) {
            g_li_devices[i] = libinput_device_ref(dev);
            apply_policy_to_device(ctx, dev);
            break;
        }
    }
    pthread_mutex_unlock(&ctx->input_lock);
}

static void track_li_device_remove(hal_ctx_t *ctx, struct libinput_device *dev) {
    if (!dev) return;
    pthread_mutex_lock(&ctx->input_lock);
    for (uint32_t i = 0; i < KMS_MAX_LI_DEVICES; i++) {
        if (g_li_devices[i] == dev) {
            libinput_device_unref(g_li_devices[i]);
            g_li_devices[i] = NULL;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->input_lock);
}

/* --------------------------------------------------------------------------
 * libinput lifecycle (backed by libseat device opening)
 * -------------------------------------------------------------------------- */
static int li_open_restricted(const char *path, int flags, void *user_data) {
    (void)flags;
    hal_ctx_t *ctx = (hal_ctx_t *)user_data;
    int fd = kms_seat_open_dev(ctx, path);
    return fd >= 0 ? fd : -errno;
}

static void li_close_restricted(int fd, void *user_data) {
    hal_ctx_t *ctx = (hal_ctx_t *)user_data;
    kms_seat_close_dev(ctx, fd);
}

static const struct libinput_interface k_li_iface = {
    .open_restricted  = li_open_restricted,
    .close_restricted = li_close_restricted,
};

bool kms_input_init(hal_ctx_t *ctx) {
    kms_input_apply_xkb(ctx);
    memset(g_li_devices, 0, sizeof(g_li_devices));
    memset(g_vt_down, 0, sizeof(g_vt_down));
    g_swipe_fingers = 0;
    g_pinch_fingers = 0;

    if (ctx->cfg.headless_p) {
        ctx->li = NULL;
        ctx->li_fd = -1;
        return true;
    }
    if (!ctx->udev) {
        ctx->udev = udev_new();
        if (!ctx->udev) return false;
    }
    ctx->li = libinput_udev_create_context(&k_li_iface, ctx, ctx->udev);
    if (!ctx->li) {
        fprintf(stderr, "[hal_kms] libinput_udev_create_context failed\n");
        return false;
    }
    const char *seat_name = ctx->seat ? libseat_seat_name(ctx->seat) : NULL;
    if (!seat_name || seat_name[0] == '\0') seat_name = "seat0";
    if (libinput_udev_assign_seat(ctx->li, seat_name) != 0) {
        fprintf(stderr, "[hal_kms] libinput_udev_assign_seat(%s) failed\n", seat_name);
        libinput_unref(ctx->li);
        ctx->li = NULL;
        return false;
    }
    ctx->li_fd = libinput_get_fd(ctx->li);
    /* Drain initial DEVICE_ADDED events immediately so pointer policies apply right away. */
    kms_input_dispatch(ctx);
    return true;
}

void kms_input_shutdown(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    for (uint32_t i = 0; i < KMS_MAX_LI_DEVICES; i++) {
        if (g_li_devices[i]) {
            libinput_device_unref(g_li_devices[i]);
            g_li_devices[i] = NULL;
        }
    }
    if (ctx->xkb_state)  { xkb_state_unref(ctx->xkb_state);   ctx->xkb_state = NULL; }
    if (ctx->xkb_keymap) { xkb_keymap_unref(ctx->xkb_keymap); ctx->xkb_keymap = NULL; }
    if (ctx->xkb_ctx)    { xkb_context_unref(ctx->xkb_ctx);   ctx->xkb_ctx = NULL; }
    pthread_mutex_unlock(&ctx->input_lock);

    if (ctx->li) {
        libinput_unref(ctx->li);
        ctx->li = NULL;
        ctx->li_fd = -1;
    }
}

void kms_input_on_seat_active(hal_ctx_t *ctx, bool active) {
    if (!ctx || !ctx->li) return;
    if (active) {
        libinput_resume(ctx->li);
        /* Reset held modifiers on VT return so no stuck Alt/Ctrl lingers across switch. */
        kms_input_apply_xkb(ctx);
        memset(g_vt_down, 0, sizeof(g_vt_down));
    } else {
        libinput_suspend(ctx->li);
    }
}

/* --------------------------------------------------------------------------
 * libinput event dispatch -> Tier 0 lock-free event ring
 * -------------------------------------------------------------------------- */
static void clamp_pointer(hal_ctx_t *ctx, float *x, float *y) {
    float min_x = 0.0f, min_y = 0.0f, max_x = 1280.0f, max_y = 720.0f;
    kms_get_desktop_bounds(ctx, &min_x, &min_y, &max_x, &max_y);
    if (*x < min_x) *x = min_x;
    if (*y < min_y) *y = min_y;
    if (*x > max_x - 1.0f) *x = max_x - 1.0f;
    if (*y > max_y - 1.0f) *y = max_y - 1.0f;
}

static void emit_gesture(hal_ctx_t *ctx, hal_event_kind_t kind, hal_gesture_phase_t phase,
                         uint32_t fingers, float dx, float dy, float scale, float rotation,
                         bool cancelled) {
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = kind;
    ev.time_ns = kms_monotonic_ns();
    ev.target = 1u;
    ev.u.gesture.phase = phase;
    ev.u.gesture.fingers = fingers;
    ev.u.gesture.cancelled = cancelled ? 1u : 0u;
    ev.u.gesture.dx = dx;
    ev.u.gesture.dy = dy;
    ev.u.gesture.scale = scale;
    ev.u.gesture.rotation = rotation;
    kms_push_event(ctx, &ev);
}

void kms_input_dispatch(hal_ctx_t *ctx) {
    if (!ctx || !ctx->li) return;
    if (libinput_dispatch(ctx->li) != 0) return;

    struct libinput_event *lev;
    while ((lev = libinput_get_event(ctx->li)) != NULL) {
        enum libinput_event_type type = libinput_event_get_type(lev);
        switch (type) {
        case LIBINPUT_EVENT_DEVICE_ADDED:
            track_li_device_add(ctx, libinput_event_get_device(lev));
            break;

        case LIBINPUT_EVENT_DEVICE_REMOVED:
            track_li_device_remove(ctx, libinput_event_get_device(lev));
            break;

        case LIBINPUT_EVENT_KEYBOARD_KEY: {
            struct libinput_event_keyboard *kev = libinput_event_get_keyboard_event(lev);
            uint32_t keycode = libinput_event_keyboard_get_key(kev);
            enum libinput_key_state kstate = libinput_event_keyboard_get_key_state(kev);
            uint32_t state = (kstate == LIBINPUT_KEY_STATE_PRESSED)
                                 ? HAL_KEY_PRESSED : HAL_KEY_RELEASED;

            uint32_t keysym = 0u;
            uint32_t mods = 0u;
            pthread_mutex_lock(&ctx->input_lock);
            if (ctx->xkb_state) {
                xkb_keycode_t xk = (xkb_keycode_t)(keycode + 8u);
                const xkb_keysym_t *syms = NULL;
                int nsyms = xkb_state_key_get_syms(ctx->xkb_state, xk, &syms);
                if (nsyms > 0 && syms) keysym = (uint32_t)syms[0];
                mods = xkb_state_to_mods(ctx->xkb_state);
                xkb_state_update_key(ctx->xkb_state, xk,
                                     (kstate == LIBINPUT_KEY_STATE_PRESSED)
                                         ? XKB_KEY_DOWN : XKB_KEY_UP);
                ctx->modifiers = xkb_state_to_mods(ctx->xkb_state);
                sync_leds_locked(ctx);
            }
            uint32_t em_code = ctx->emergency_keycode;
            uint32_t em_mods = ctx->emergency_mods;
            pthread_mutex_unlock(&ctx->input_lock);
            if (state == HAL_KEY_PRESSED) kms_wake_outputs_if_blanked(ctx);

            /* Hardware VT switching: Ctrl+Alt+F1..F12 handled directly in Tier 0. */
            unsigned vt = 0u;
            if (keycode >= KEY_F1 && keycode <= KEY_F10) vt = keycode - KEY_F1 + 1u;
            else if (keycode == KEY_F11 || keycode == KEY_F12) vt = keycode - KEY_F11 + 11u;
            uint32_t chord = mods & (KMS_MOD_SHIFT | KMS_MOD_CTRL | KMS_MOD_ALT | KMS_MOD_LOGO);
            if (vt && ctx->seat) {
                if (state == HAL_KEY_RELEASED && g_vt_down[vt - 1u]) {
                    g_vt_down[vt - 1u] = false;
                    break;
                }
                if (state == HAL_KEY_PRESSED && chord == (KMS_MOD_CTRL | KMS_MOD_ALT)) {
                    g_vt_down[vt - 1u] = true;
                    libseat_switch_session(ctx->seat, (int)vt);
                    break;
                }
            }

            /* Normalize Super+Space / Super+Escape / Super+Arrows like hal_input.c. */
            if (mods & KMS_MOD_LOGO) {
                if (keycode == KEY_SPACE)      keysym = XKB_KEY_space;
                else if (keycode == KEY_ESC)   keysym = XKB_KEY_Escape;
                else if (keycode == KEY_LEFT)  keysym = XKB_KEY_Left;
                else if (keycode == KEY_RIGHT) keysym = XKB_KEY_Right;
                else if (keycode == KEY_UP)    keysym = XKB_KEY_Up;
                else if (keycode == KEY_DOWN)  keysym = XKB_KEY_Down;
            }

            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.time_ns = kms_monotonic_ns();
            ev.target = 1u;
            if (state == HAL_KEY_PRESSED && em_code != 0u &&
                keycode == em_code && mods == em_mods) {
                ev.kind = HAL_EV_EMERGENCY_RESET;
            } else {
                ev.kind = HAL_EV_KEY;
                ev.u.key.keycode = keycode;
                ev.u.key.keysym = keysym;
                ev.u.key.modifiers = mods;
                ev.u.key.state = state;
            }
            kms_push_event(ctx, &ev);
            if (ev.kind == HAL_EV_KEY) {
                kms_bridge_forward_key(ctx, keycode, keysym, mods, state);
            }
            break;
        }

        case LIBINPUT_EVENT_POINTER_MOTION: {
            struct libinput_event_pointer *pev = libinput_event_get_pointer_event(lev);
            float dx = (float)libinput_event_pointer_get_dx(pev);
            float dy = (float)libinput_event_pointer_get_dy(pev);
            float udx = (float)libinput_event_pointer_get_dx_unaccelerated(pev);
            float udy = (float)libinput_event_pointer_get_dy_unaccelerated(pev);
            pthread_mutex_lock(&ctx->input_lock);
            float nx = ctx->pointer_x + dx;
            float ny = ctx->pointer_y + dy;
            clamp_pointer(ctx, &nx, &ny);
            ctx->pointer_x = nx;
            ctx->pointer_y = ny;
            pthread_mutex_unlock(&ctx->input_lock);
            kms_wake_outputs_if_blanked(ctx);
            atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
            if (atomic_load_explicit(&ctx->sw_cursor_active, memory_order_acquire)) {
                atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
            }

            float wx = nx, wy = ny;
            kms_warp_pointer_for_display(ctx, nx, ny, &wx, &wy);
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_POINTER_MOTION;
            ev.time_ns = kms_monotonic_ns();
            ev.target = 1u;
            ev.u.pointer_motion.dx = dx;
            ev.u.pointer_motion.dy = dy;
            ev.u.pointer_motion.abs_x = wx;
            ev.u.pointer_motion.abs_y = wy;
            kms_push_event(ctx, &ev);
            kms_bridge_forward_pointer_motion(ctx, wx, wy);
            kms_bridge_forward_pointer_rel(ctx, dx, dy, udx, udy);
            break;
        }

        case LIBINPUT_EVENT_POINTER_MOTION_ABSOLUTE: {
            struct libinput_event_pointer *pev = libinput_event_get_pointer_event(lev);
            float min_x = 0.0f, min_y = 0.0f, max_x = 1280.0f, max_y = 720.0f;
            kms_get_desktop_bounds(ctx, &min_x, &min_y, &max_x, &max_y);
            uint32_t span_w = (max_x > min_x) ? (uint32_t)(max_x - min_x) : 1280u;
            uint32_t span_h = (max_y > min_y) ? (uint32_t)(max_y - min_y) : 720u;
            float nx = min_x + (float)libinput_event_pointer_get_absolute_x_transformed(pev, span_w);
            float ny = min_y + (float)libinput_event_pointer_get_absolute_y_transformed(pev, span_h);
            pthread_mutex_lock(&ctx->input_lock);
            float dx = nx - ctx->pointer_x;
            float dy = ny - ctx->pointer_y;
            ctx->pointer_x = nx;
            ctx->pointer_y = ny;
            pthread_mutex_unlock(&ctx->input_lock);
            kms_wake_outputs_if_blanked(ctx);
            atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
            if (atomic_load_explicit(&ctx->sw_cursor_active, memory_order_acquire)) {
                atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
            }

            float wx = nx, wy = ny;
            kms_warp_pointer_for_display(ctx, nx, ny, &wx, &wy);
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_POINTER_MOTION;
            ev.time_ns = kms_monotonic_ns();
            ev.target = 1u;
            ev.u.pointer_motion.dx = dx;
            ev.u.pointer_motion.dy = dy;
            ev.u.pointer_motion.abs_x = wx;
            ev.u.pointer_motion.abs_y = wy;
            kms_push_event(ctx, &ev);
            kms_bridge_forward_pointer_motion(ctx, wx, wy);
            break;
        }

        case LIBINPUT_EVENT_TOUCH_DOWN: {
            struct libinput_event_touch *tev = libinput_event_get_touch_event(lev);
            if (libinput_event_touch_get_slot(tev) != 0) break;
            float min_x = 0.0f, min_y = 0.0f, max_x = 1280.0f, max_y = 720.0f;
            kms_get_desktop_bounds(ctx, &min_x, &min_y, &max_x, &max_y);
            uint32_t span_w = (max_x > min_x) ? (uint32_t)(max_x - min_x) : 1280u;
            uint32_t span_h = (max_y > min_y) ? (uint32_t)(max_y - min_y) : 720u;
            float nx = min_x + (float)libinput_event_touch_get_x_transformed(tev, span_w);
            float ny = min_y + (float)libinput_event_touch_get_y_transformed(tev, span_h);
            pthread_mutex_lock(&ctx->input_lock);
            float dx = nx - ctx->pointer_x;
            float dy = ny - ctx->pointer_y;
            uint32_t mods = ctx->modifiers;
            ctx->pointer_x = nx;
            ctx->pointer_y = ny;
            pthread_mutex_unlock(&ctx->input_lock);
            kms_wake_outputs_if_blanked(ctx);
            atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
            if (atomic_load_explicit(&ctx->sw_cursor_active, memory_order_acquire)) {
                atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
            }

            hal_event_t mev;
            memset(&mev, 0, sizeof(mev));
            mev.kind = HAL_EV_POINTER_MOTION;
            mev.time_ns = kms_monotonic_ns();
            mev.target = 1u;
            mev.u.pointer_motion.dx = dx;
            mev.u.pointer_motion.dy = dy;
            mev.u.pointer_motion.abs_x = nx;
            mev.u.pointer_motion.abs_y = ny;
            kms_push_event(ctx, &mev);
            kms_bridge_forward_pointer_motion(ctx, nx, ny);

            hal_event_t bev;
            memset(&bev, 0, sizeof(bev));
            bev.kind = HAL_EV_POINTER_BUTTON;
            bev.time_ns = kms_monotonic_ns();
            bev.target = 1u;
            bev.u.pointer_button.button = BTN_LEFT;
            bev.u.pointer_button.state = 1u;
            bev.u.pointer_button.modifiers = mods;
            kms_push_event(ctx, &bev);
            kms_bridge_forward_pointer_button(ctx, BTN_LEFT, 1u, mods);
            break;
        }

        case LIBINPUT_EVENT_TOUCH_MOTION: {
            struct libinput_event_touch *tev = libinput_event_get_touch_event(lev);
            if (libinput_event_touch_get_slot(tev) != 0) break;
            float min_x = 0.0f, min_y = 0.0f, max_x = 1280.0f, max_y = 720.0f;
            kms_get_desktop_bounds(ctx, &min_x, &min_y, &max_x, &max_y);
            uint32_t span_w = (max_x > min_x) ? (uint32_t)(max_x - min_x) : 1280u;
            uint32_t span_h = (max_y > min_y) ? (uint32_t)(max_y - min_y) : 720u;
            float nx = min_x + (float)libinput_event_touch_get_x_transformed(tev, span_w);
            float ny = min_y + (float)libinput_event_touch_get_y_transformed(tev, span_h);
            pthread_mutex_lock(&ctx->input_lock);
            float dx = nx - ctx->pointer_x;
            float dy = ny - ctx->pointer_y;
            ctx->pointer_x = nx;
            ctx->pointer_y = ny;
            pthread_mutex_unlock(&ctx->input_lock);
            atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
            if (atomic_load_explicit(&ctx->sw_cursor_active, memory_order_acquire)) {
                atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
            }

            hal_event_t mev;
            memset(&mev, 0, sizeof(mev));
            mev.kind = HAL_EV_POINTER_MOTION;
            mev.time_ns = kms_monotonic_ns();
            mev.target = 1u;
            mev.u.pointer_motion.dx = dx;
            mev.u.pointer_motion.dy = dy;
            mev.u.pointer_motion.abs_x = nx;
            mev.u.pointer_motion.abs_y = ny;
            kms_push_event(ctx, &mev);
            kms_bridge_forward_pointer_motion(ctx, nx, ny);
            break;
        }

        case LIBINPUT_EVENT_TOUCH_UP: {
            struct libinput_event_touch *tev = libinput_event_get_touch_event(lev);
            if (libinput_event_touch_get_slot(tev) != 0) break;
            pthread_mutex_lock(&ctx->input_lock);
            uint32_t mods = ctx->modifiers;
            pthread_mutex_unlock(&ctx->input_lock);
            hal_event_t bev;
            memset(&bev, 0, sizeof(bev));
            bev.kind = HAL_EV_POINTER_BUTTON;
            bev.time_ns = kms_monotonic_ns();
            bev.target = 1u;
            bev.u.pointer_button.button = BTN_LEFT;
            bev.u.pointer_button.state = 0u;
            bev.u.pointer_button.modifiers = mods;
            kms_push_event(ctx, &bev);
            kms_bridge_forward_pointer_button(ctx, BTN_LEFT, 0u, mods);
            break;
        }

        case LIBINPUT_EVENT_SWITCH_TOGGLE: {
            struct libinput_event_switch *sev = libinput_event_get_switch_event(lev);
            if (libinput_event_switch_get_switch(sev) == LIBINPUT_SWITCH_LID) {
                bool closed = (libinput_event_switch_get_switch_state(sev) == LIBINPUT_SWITCH_STATE_ON);
                kms_set_output_power_on_render_thread(ctx, HAL_HANDLE_NULL, closed ? 0 : 1);
            }
            break;
        }

        case LIBINPUT_EVENT_POINTER_BUTTON: {
            struct libinput_event_pointer *pev = libinput_event_get_pointer_event(lev);
            uint32_t btn = libinput_event_pointer_get_button(pev);
            uint32_t st = (libinput_event_pointer_get_button_state(pev) == LIBINPUT_BUTTON_STATE_PRESSED)
                              ? 1u : 0u;
            pthread_mutex_lock(&ctx->input_lock);
            uint32_t mods = ctx->modifiers;
            pthread_mutex_unlock(&ctx->input_lock);
            if (st) kms_wake_outputs_if_blanked(ctx);

            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_POINTER_BUTTON;
            ev.time_ns = kms_monotonic_ns();
            ev.target = 1u;
            ev.u.pointer_button.button = btn;
            ev.u.pointer_button.state = st;
            ev.u.pointer_button.modifiers = mods;
            kms_push_event(ctx, &ev);
            kms_bridge_forward_pointer_button(ctx, btn, st, mods);
            break;
        }

        case LIBINPUT_EVENT_POINTER_SCROLL_WHEEL:
        case LIBINPUT_EVENT_POINTER_SCROLL_FINGER:
        case LIBINPUT_EVENT_POINTER_SCROLL_CONTINUOUS: {
            struct libinput_event_pointer *pev = libinput_event_get_pointer_event(lev);
            uint32_t src = (type == LIBINPUT_EVENT_POINTER_SCROLL_WHEEL) ? 0u
                         : (type == LIBINPUT_EVENT_POINTER_SCROLL_FINGER) ? 1u : 2u;
            kms_wake_outputs_if_blanked(ctx);

            bool has_v = libinput_event_pointer_has_axis(pev, LIBINPUT_POINTER_AXIS_SCROLL_VERTICAL) != 0;
            bool has_h = libinput_event_pointer_has_axis(pev, LIBINPUT_POINTER_AXIS_SCROLL_HORIZONTAL) != 0;
            float dx = 0.0f, dy = 0.0f;
            int32_t v120_v = 0, v120_h = 0;
            int32_t lisp_discrete = 0;

            if (has_v) {
                dy = (float)libinput_event_pointer_get_scroll_value(
                    pev, LIBINPUT_POINTER_AXIS_SCROLL_VERTICAL);
                if (type == LIBINPUT_EVENT_POINTER_SCROLL_WHEEL) {
                    double v120 = libinput_event_pointer_get_scroll_value_v120(
                        pev, LIBINPUT_POINTER_AXIS_SCROLL_VERTICAL);
                    v120_v = (int32_t)lround(v120);
                    if (dy == 0.0f && v120_v != 0) dy = (float)(v120 * (15.0 / 120.0));
                    int32_t steps = (int32_t)(v120 / 120.0);
                    if (steps == 0 && v120 != 0.0) steps = (v120 > 0.0) ? 1 : -1;
                    lisp_discrete = steps;
                }
            }
            if (has_h) {
                dx = (float)libinput_event_pointer_get_scroll_value(
                    pev, LIBINPUT_POINTER_AXIS_SCROLL_HORIZONTAL);
                if (type == LIBINPUT_EVENT_POINTER_SCROLL_WHEEL) {
                    double v120 = libinput_event_pointer_get_scroll_value_v120(
                        pev, LIBINPUT_POINTER_AXIS_SCROLL_HORIZONTAL);
                    v120_h = (int32_t)lround(v120);
                    if (dx == 0.0f && v120_h != 0) dx = (float)(v120 * (15.0 / 120.0));
                    if (lisp_discrete == 0) {
                        int32_t steps = (int32_t)(v120 / 120.0);
                        if (steps == 0 && v120 != 0.0) steps = (v120 > 0.0) ? 1 : -1;
                        lisp_discrete = steps;
                    }
                }
            }

            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_POINTER_AXIS;
            ev.time_ns = kms_monotonic_ns();
            ev.target = 1u;
            ev.u.pointer_axis.source = src;
            ev.u.pointer_axis.discrete = lisp_discrete;
            ev.u.pointer_axis.dx = dx;
            ev.u.pointer_axis.dy = dy;
            kms_push_event(ctx, &ev);

            /* Forward vertical & horizontal axes independently with exact v120 and
             * explicit axis_stop flags so Wayland clients (Firefox/GTK3) get smooth
             * hi-res wheel detents and proper touchpad kinetic scroll termination. */
            if (has_v) {
                uint32_t bsrc = src;
                if (type == LIBINPUT_EVENT_POINTER_SCROLL_WHEEL) {
                    bsrc |= KMS_AXIS_FLAG_V120;
                } else if (dy == 0.0f) {
                    bsrc |= KMS_AXIS_FLAG_STOP_V;
                }
                kms_bridge_forward_pointer_axis(ctx, bsrc, v120_v, 0.0f, dy);
            }
            if (has_h) {
                uint32_t bsrc = src;
                if (type == LIBINPUT_EVENT_POINTER_SCROLL_WHEEL) {
                    bsrc |= KMS_AXIS_FLAG_V120;
                } else if (dx == 0.0f) {
                    bsrc |= KMS_AXIS_FLAG_STOP_H;
                }
                kms_bridge_forward_pointer_axis(ctx, bsrc, v120_h, dx, 0.0f);
            }
            break;
        }

        case LIBINPUT_EVENT_GESTURE_SWIPE_BEGIN: {
            struct libinput_event_gesture *gev = libinput_event_get_gesture_event(lev);
            g_swipe_fingers = (uint32_t)libinput_event_gesture_get_finger_count(gev);
            emit_gesture(ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_BEGIN,
                         g_swipe_fingers, 0.0f, 0.0f, 1.0f, 0.0f, false);
            break;
        }
        case LIBINPUT_EVENT_GESTURE_SWIPE_UPDATE: {
            struct libinput_event_gesture *gev = libinput_event_get_gesture_event(lev);
            emit_gesture(ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_UPDATE,
                         (uint32_t)libinput_event_gesture_get_finger_count(gev),
                         (float)libinput_event_gesture_get_dx(gev),
                         (float)libinput_event_gesture_get_dy(gev),
                         1.0f, 0.0f, false);
            break;
        }
        case LIBINPUT_EVENT_GESTURE_SWIPE_END: {
            struct libinput_event_gesture *gev = libinput_event_get_gesture_event(lev);
            emit_gesture(ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_END,
                         g_swipe_fingers, 0.0f, 0.0f, 1.0f, 0.0f,
                         libinput_event_gesture_get_cancelled(gev) != 0);
            g_swipe_fingers = 0u;
            break;
        }
        case LIBINPUT_EVENT_GESTURE_PINCH_BEGIN: {
            struct libinput_event_gesture *gev = libinput_event_get_gesture_event(lev);
            g_pinch_fingers = (uint32_t)libinput_event_gesture_get_finger_count(gev);
            emit_gesture(ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_BEGIN,
                         g_pinch_fingers, 0.0f, 0.0f, 1.0f, 0.0f, false);
            break;
        }
        case LIBINPUT_EVENT_GESTURE_PINCH_UPDATE: {
            struct libinput_event_gesture *gev = libinput_event_get_gesture_event(lev);
            emit_gesture(ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_UPDATE,
                         (uint32_t)libinput_event_gesture_get_finger_count(gev),
                         (float)libinput_event_gesture_get_dx(gev),
                         (float)libinput_event_gesture_get_dy(gev),
                         (float)libinput_event_gesture_get_scale(gev),
                         (float)libinput_event_gesture_get_angle_delta(gev),
                         false);
            break;
        }
        case LIBINPUT_EVENT_GESTURE_PINCH_END: {
            struct libinput_event_gesture *gev = libinput_event_get_gesture_event(lev);
            emit_gesture(ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_END,
                         g_pinch_fingers, 0.0f, 0.0f, 1.0f, 0.0f,
                         libinput_event_gesture_get_cancelled(gev) != 0);
            g_pinch_fingers = 0u;
            break;
        }
        default:
            break;
        }
        libinput_event_destroy(lev);
    }
}

/* --------------------------------------------------------------------------
 * Hardware DRM 64x64 ARGB8888 cursor bitmap painter (HiDPI scale-aware!)
 * -------------------------------------------------------------------------- */
static void put_px_scaled(uint32_t *buf, int x, int y, int s, uint32_t argb) {
    for (int dy = 0; dy < s; dy++) {
        for (int dx = 0; dx < s; dx++) {
            int px = x * s + dx;
            int py = y * s + dy;
            if (px >= 0 && px < 64 && py >= 0 && py < 64) {
                buf[py * 64 + px] = argb;
            }
        }
    }
}

void kms_cursor_paint_pixels(uint32_t *px, uint32_t shape, float scale) {
    if (!px) return;
    memset(px, 0, 64u * 64u * sizeof(uint32_t));

    int s = (scale >= 2.5f) ? 3 : ((scale >= 1.4f) ? 2 : 1);
    const uint32_t white = 0xFFFFFFFFu;
    const uint32_t black = 0xFF101216u;

    switch (shape) {
    case HAL_CURSOR_HIDDEN:
        break;
    case HAL_CURSOR_TEXT:
        /* Crisp I-beam centered around x=8, y=1..19 */
        for (int y = 2; y <= 18; y++) {
            put_px_scaled(px, 7, y, s, black);
            put_px_scaled(px, 8, y, s, white);
            put_px_scaled(px, 9, y, s, black);
        }
        for (int x = 5; x <= 11; x++) {
            put_px_scaled(px, x, 1, s, black);
            put_px_scaled(px, x, 2, s, white);
            put_px_scaled(px, x, 18, s, white);
            put_px_scaled(px, x, 19, s, black);
        }
        break;
    case HAL_CURSOR_PROBE:
        /* Crosshair centered at (10, 10) */
        for (int i = 2; i <= 18; i++) {
            if (i >= 8 && i <= 12) continue;
            put_px_scaled(px, i, 9, s, black);
            put_px_scaled(px, i, 10, s, white);
            put_px_scaled(px, i, 11, s, black);
            put_px_scaled(px, 9, i, s, black);
            put_px_scaled(px, 10, i, s, white);
            put_px_scaled(px, 11, i, s, black);
        }
        put_px_scaled(px, 10, 10, s, 0xFFE84830u);
        break;
    case HAL_CURSOR_RESIZE:
        /* Double-headed diagonal/horizontal arrow */
        for (int x = 2; x <= 18; x++) {
            put_px_scaled(px, x, 9, s, black);
            put_px_scaled(px, x, 10, s, white);
            put_px_scaled(px, x, 11, s, black);
        }
        for (int d = 1; d <= 4; d++) {
            put_px_scaled(px, 2 + d, 10 - d, s, white);
            put_px_scaled(px, 2 + d, 10 + d, s, white);
            put_px_scaled(px, 18 - d, 10 - d, s, white);
            put_px_scaled(px, 18 - d, 10 + d, s, white);
        }
        break;
    case HAL_CURSOR_POINTER:
    case HAL_CURSOR_DEFAULT:
    default:
        /* Classic crisp pointer arrow with dark outline, hotspot (0, 0) */
        for (int y = 0; y < 18; y++) {
            int max_x = (y < 12) ? y : (y == 12 ? 7 : (y == 13 ? 5 : (17 - y)));
            if (max_x < 0) max_x = 0;
            for (int x = 0; x <= max_x; x++) {
                bool edge = (x == 0 || x == max_x || y == 0 || (y == 12 && x >= 5));
                put_px_scaled(px, x, y, s, edge ? black : white);
            }
        }
        break;
    }
}

void kms_cursor_render_bo(struct gbm_bo *bo, uint32_t shape, float scale) {
    if (!bo) return;
    uint32_t px[64 * 64];
    kms_cursor_paint_pixels(px, shape, scale);
    gbm_bo_write(bo, px, sizeof(px));
}

/* --------------------------------------------------------------------------
 * Public C HAL API: input policy, XKB, cursor, clipboard, synthetic injection
 * -------------------------------------------------------------------------- */
void hal_set_emergency_chord(hal_ctx_t *ctx, uint32_t modifiers, uint32_t keycode) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->emergency_mods = modifiers;
    ctx->emergency_keycode = keycode;
    pthread_mutex_unlock(&ctx->input_lock);
}

void hal_set_input_grab(hal_ctx_t *ctx, uint32_t grab_flags) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->input_grab = grab_flags;
    pthread_mutex_unlock(&ctx->input_lock);
}

void hal_cursor_set_shape(hal_ctx_t *ctx, hal_handle_t seat_id, uint32_t shape) {
    (void)seat_id;
    if (!ctx) return;
    atomic_store_explicit(&ctx->pending_cursor_shape, shape, memory_order_release);
    atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
    if (atomic_load_explicit(&ctx->sw_cursor_active, memory_order_acquire)) {
        atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
    }
    kms_wake_render_thread(ctx);
}

int hal_set_touchpad_tap(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->tp_tap = enabled ? 1 : 0;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_pointer_policy(ctx);
    return 0;
}

int hal_get_touchpad_tap(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    int v = ctx->tp_tap;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_touchpad_natural_scroll(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->tp_natural_scroll = enabled ? 1 : 0;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_pointer_policy(ctx);
    return 0;
}

int hal_get_touchpad_natural_scroll(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    int v = ctx->tp_natural_scroll;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_touchpad_dwt(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->tp_dwt = enabled ? 1 : 0;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_pointer_policy(ctx);
    return 0;
}

int hal_get_touchpad_dwt(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    int v = ctx->tp_dwt;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_pointer_accel_speed(hal_ctx_t *ctx, double speed) {
    if (!ctx) return -1;
    if (isnan(speed)) return -1;
    if (speed < -1.0) speed = -1.0;
    if (speed > 1.0)  speed = 1.0;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->ptr_accel_speed = speed;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_pointer_policy(ctx);
    return 0;
}

double hal_get_pointer_accel_speed(hal_ctx_t *ctx) {
    if (!ctx) return 0.0;
    pthread_mutex_lock(&ctx->input_lock);
    double v = ctx->ptr_accel_speed;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_pointer_accel_profile(hal_ctx_t *ctx, int flat_p) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->ptr_accel_flat = flat_p ? 1 : 0;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_pointer_policy(ctx);
    return 0;
}

int hal_get_pointer_accel_profile(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    int v = ctx->ptr_accel_flat;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_pointer_left_handed(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->ptr_left_handed = enabled ? 1 : 0;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_pointer_policy(ctx);
    return 0;
}

int hal_get_pointer_left_handed(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    int v = ctx->ptr_left_handed;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_xwayland_scale(hal_ctx_t *ctx, int native_p) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->xw_scale_native = native_p ? 1 : 0;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_bridge_forward_xwayland_scale(ctx, native_p ? 1 : 0);
    return 0;
}

int hal_get_xwayland_scale(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    int v = ctx->xw_scale_native;
    pthread_mutex_unlock(&ctx->input_lock);
    return v;
}

int hal_set_xkb_options(hal_ctx_t *ctx, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_xkb(ctx);
    kms_bridge_forward_xkb(ctx);
    return 0;
}

int hal_set_xkb_config(hal_ctx_t *ctx, const char *layout,
                       const char *variant, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    snprintf(ctx->xkb_layout,  sizeof(ctx->xkb_layout),  "%s", layout  ? layout  : "");
    snprintf(ctx->xkb_variant, sizeof(ctx->xkb_variant), "%s", variant ? variant : "");
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->input_lock);
    kms_input_apply_xkb(ctx);
    kms_bridge_forward_xkb(ctx);
    return 0;
}

int hal_set_keyboard_repeat(hal_ctx_t *ctx, int rate_hz, int delay_ms) {
    if (!ctx) return -1;
    if (rate_hz < 0) rate_hz = 0;
    if (rate_hz > 200) rate_hz = 200;
    if (delay_ms < 50) delay_ms = 50;
    if (delay_ms > 2000) delay_ms = 2000;
    pthread_mutex_lock(&ctx->input_lock);
    ctx->repeat_rate_hz = rate_hz;
    ctx->repeat_delay_ms = delay_ms;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_bridge_forward_xkb(ctx);
    return 0;
}

int hal_get_keyboard_repeat(hal_ctx_t *ctx, int *out_rate_hz, int *out_delay_ms) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->input_lock);
    if (out_rate_hz)  *out_rate_hz  = ctx->repeat_rate_hz;
    if (out_delay_ms) *out_delay_ms = ctx->repeat_delay_ms;
    pthread_mutex_unlock(&ctx->input_lock);
    return 0;
}

/* --------------------------------------------------------------------------
 * In-process clipboard (text + binary MIME)
 * -------------------------------------------------------------------------- */
int hal_clipboard_set_text(hal_ctx_t *ctx, const char *utf8, uint32_t len) {
    if (!ctx || (!utf8 && len > 0) || len > KMS_CLIP_TEXT_MAX) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    free(ctx->clip_data);
    ctx->clip_data = NULL;
    ctx->clip_data_len = 0;
    ctx->clip_mime[0] = '\0';
    if (len > 0) memcpy(ctx->clip_text, utf8, len);
    ctx->clip_text[len] = '\0';
    ctx->clip_text_len = len;
    pthread_mutex_unlock(&ctx->clip_lock);
    kms_bridge_forward_clipboard_text(ctx, utf8, len);
    return (int)len;
}

int hal_clipboard_get_text(hal_ctx_t *ctx, char *out_buf, uint32_t cap) {
    if (!ctx || !out_buf || cap == 0) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    uint32_t len = ctx->clip_text_len;
    if (len >= cap) len = cap - 1u;
    if (len > 0) memcpy(out_buf, ctx->clip_text, len);
    out_buf[len] = '\0';
    pthread_mutex_unlock(&ctx->clip_lock);
    return (int)len;
}

int hal_clipboard_set_data(hal_ctx_t *ctx, const char *mime_type,
                           const uint8_t *data, uint32_t len) {
    if (!ctx || !mime_type || mime_type[0] == '\0' || (!data && len > 0) ||
        len > KMS_CLIP_DATA_MAX) {
        return -1;
    }
    uint8_t *copy = NULL;
    if (len > 0) {
        copy = (uint8_t *)malloc(len);
        if (!copy) return -1;
        memcpy(copy, data, len);
    }
    pthread_mutex_lock(&ctx->clip_lock);
    free(ctx->clip_data);
    ctx->clip_data = copy;
    ctx->clip_data_len = len;
    snprintf(ctx->clip_mime, sizeof(ctx->clip_mime), "%s", mime_type);
    ctx->clip_text[0] = '\0';
    ctx->clip_text_len = 0;
    pthread_mutex_unlock(&ctx->clip_lock);
    kms_bridge_forward_clipboard_data(ctx, mime_type, data, len);
    return (int)len;
}

int hal_clipboard_get_data(hal_ctx_t *ctx, const char *mime_type,
                           uint8_t *out_buf, uint32_t cap) {
    if (!ctx || !mime_type) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    if (ctx->clip_mime[0] == '\0' || strcmp(ctx->clip_mime, mime_type) != 0) {
        pthread_mutex_unlock(&ctx->clip_lock);
        return 0;
    }
    uint32_t len = ctx->clip_data_len;
    if (!out_buf || cap == 0) {
        pthread_mutex_unlock(&ctx->clip_lock);
        return (int)len;
    }
    if (len > cap) {
        pthread_mutex_unlock(&ctx->clip_lock);
        return -1;
    }
    if (len > 0 && ctx->clip_data) memcpy(out_buf, ctx->clip_data, len);
    pthread_mutex_unlock(&ctx->clip_lock);
    return (int)len;
}

static void kms_clip_ext_drop_head_locked(hal_ctx_t *ctx) {
    if (!ctx || ctx->clip_ext_count == 0) return;
    free(ctx->clip_ext_history[0]);
    ctx->clip_ext_count--;
    if (ctx->clip_ext_count > 0) {
        memmove(ctx->clip_ext_history, ctx->clip_ext_history + 1,
                ctx->clip_ext_count * sizeof(ctx->clip_ext_history[0]));
    }
    ctx->clip_ext_history[ctx->clip_ext_count] = NULL;
}

int hal_clipboard_watch_external(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    ctx->clip_ext_enabled = (enabled != 0);
    while (ctx->clip_ext_count > 0) kms_clip_ext_drop_head_locked(ctx);
    pthread_mutex_unlock(&ctx->clip_lock);
    return 0;
}

int hal_clipboard_take_external(hal_ctx_t *ctx, char *out_buf, uint32_t cap) {
    if (!ctx || !out_buf) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    int result = 0;
    if (ctx->clip_ext_count > 0 && ctx->clip_ext_history[0]) {
        const char *s = ctx->clip_ext_history[0];
        size_t len = strlen(s);
        if (len <= cap) {
            if (len > 0) memcpy(out_buf, s, len);
            result = (int)len;
            kms_clip_ext_drop_head_locked(ctx);
        } else {
            result = -1;
        }
    }
    pthread_mutex_unlock(&ctx->clip_lock);
    return result;
}

/* --------------------------------------------------------------------------
 * Synthetic Input Injection (for headless automation & replay)
 * -------------------------------------------------------------------------- */
void hal_inject_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    float dx = abs_x - ctx->pointer_x;
    float dy = abs_y - ctx->pointer_y;
    ctx->pointer_x = abs_x;
    ctx->pointer_y = abs_y;
    pthread_mutex_unlock(&ctx->input_lock);
    if (atomic_load_explicit(&ctx->sw_cursor_active, memory_order_acquire)) {
        atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        kms_wake_render_thread(ctx);
    }

    float wx = abs_x, wy = abs_y;
    kms_warp_pointer_for_display(ctx, abs_x, abs_y, &wx, &wy);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_MOTION;
    ev.time_ns = kms_monotonic_ns();
    ev.target = 1u;
    ev.u.pointer_motion.dx = dx;
    ev.u.pointer_motion.dy = dy;
    ev.u.pointer_motion.abs_x = wx;
    ev.u.pointer_motion.abs_y = wy;
    kms_push_event(ctx, &ev);
    kms_bridge_forward_pointer_motion(ctx, wx, wy);
}

void hal_inject_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                               uint32_t modifiers) {
    if (!ctx) return;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_BUTTON;
    ev.time_ns = kms_monotonic_ns();
    ev.target = 1u;
    ev.u.pointer_button.button = button;
    ev.u.pointer_button.state = state;
    ev.u.pointer_button.modifiers = modifiers;
    kms_push_event(ctx, &ev);
    kms_bridge_forward_pointer_button(ctx, button, state, modifiers);
}

void hal_kms_inject_pointer_axis(hal_ctx_t *ctx, uint32_t source, int32_t discrete,
                                 float dx, float dy) {
    if (!ctx) return;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_AXIS;
    ev.time_ns = kms_monotonic_ns();
    ev.target = 1u;
    ev.u.pointer_axis.source = source & KMS_AXIS_SOURCE_MASK;
    ev.u.pointer_axis.discrete = (source & KMS_AXIS_FLAG_V120) ? (discrete / 120) : discrete;
    ev.u.pointer_axis.dx = dx;
    ev.u.pointer_axis.dy = dy;
    kms_push_event(ctx, &ev);
    kms_bridge_forward_pointer_axis(ctx, source, discrete, dx, dy);
}

void hal_inject_gesture_swipe(hal_ctx_t *ctx, uint32_t phase, uint32_t fingers,
                              float dx, float dy, uint32_t cancelled) {
    if (!ctx) return;
    emit_gesture(ctx, HAL_EV_GESTURE_SWIPE, (hal_gesture_phase_t)phase,
                 fingers, dx, dy, 1.0f, 0.0f, cancelled != 0u);
}

void hal_inject_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                    uint32_t modifiers, uint32_t state) {
    if (!ctx) return;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_KEY;
    ev.time_ns = kms_monotonic_ns();
    ev.target = 1u;
    ev.u.key.keycode = keycode;
    ev.u.key.keysym = keysym;
    ev.u.key.modifiers = modifiers;
    ev.u.key.state = state;
    kms_push_event(ctx, &ev);
    kms_bridge_forward_key(ctx, keycode, keysym, modifiers, state);
}
