#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <unistd.h>
#include <xkbcommon/xkbcommon.h>
#include <xkbcommon/xkbcommon-keysyms.h>

#include <wlr/backend.h>
#include <wlr/config.h>
#if WLR_HAS_LIBINPUT_BACKEND
#include <wlr/backend/libinput.h>
/* wlroots loads libinput with its backend. Keep headless embedders from
 * acquiring a separate link-time dependency on its transitive library. */
#pragma weak libinput_device_config_tap_get_finger_count
#pragma weak libinput_device_config_tap_set_enabled
#pragma weak libinput_device_config_tap_set_button_map
#pragma weak libinput_device_config_tap_set_drag_enabled
#pragma weak libinput_device_config_scroll_has_natural_scroll
#pragma weak libinput_device_config_scroll_set_natural_scroll_enabled
#pragma weak libinput_device_config_dwt_is_available
#pragma weak libinput_device_config_dwt_set_enabled
#pragma weak libinput_device_config_accel_is_available
#pragma weak libinput_device_config_accel_set_speed
#pragma weak libinput_device_config_accel_get_profiles
#pragma weak libinput_device_config_accel_set_profile
#pragma weak libinput_device_config_left_handed_is_available
#pragma weak libinput_device_config_left_handed_set
#endif
#include <wlr/backend/session.h>
#include <wlr/types/wlr_cursor.h>
#include <wlr/types/wlr_cursor_shape_v1.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_idle_notify_v1.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_output_layout.h>
#include <wlr/types/wlr_pointer.h>
#include <wlr/types/wlr_primary_selection.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/types/wlr_xcursor_manager.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/xwayland.h>

static void on_request_set_primary_selection(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_primary_selection);
    struct wlr_seat_request_set_primary_selection_event *ev = data;
    wlr_seat_set_primary_selection(ctx->seat, ev->source, ev->serial);
}

/* --------------------------------------------------------------------------
 * Input Listeners (Keyboard)
 * -------------------------------------------------------------------------- */
static void apply_xkb_keymap_to_keyboard(hal_ctx_t *ctx, struct hal_keyboard *kb) {
    if (!ctx || !kb || !kb->wlr_keyboard) return;
    char layout[64];
    char variant[64];
    char opts[256];
    pthread_mutex_lock(&ctx->xkb_lock);
    snprintf(layout, sizeof(layout), "%s", ctx->xkb_layout);
    snprintf(variant, sizeof(variant), "%s", ctx->xkb_variant);
    snprintf(opts, sizeof(opts), "%s", ctx->xkb_options);
    pthread_mutex_unlock(&ctx->xkb_lock);

    struct xkb_rule_names rules = {0};
    if (layout[0] != '\0') rules.layout = layout;
    if (variant[0] != '\0') rules.variant = variant;
    if (opts[0] != '\0') rules.options = opts;
    struct xkb_context *xkb_ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    if (!xkb_ctx) return;
    struct xkb_keymap *keymap =
        xkb_keymap_new_from_names(xkb_ctx, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
    if (!keymap && (layout[0] != '\0' || variant[0] != '\0')) {
        struct xkb_rule_names fallback_rules = {0};
        if (opts[0] != '\0') fallback_rules.options = opts;
        keymap = xkb_keymap_new_from_names(xkb_ctx, &fallback_rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
    }
    if (!keymap) {
        keymap = xkb_keymap_new_from_names(xkb_ctx, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS);
    }
    if (keymap) {
        wlr_keyboard_set_keymap(kb->wlr_keyboard, keymap);
        xkb_keymap_unref(keymap);
    }
    xkb_context_unref(xkb_ctx);
}

void hal_priv_update_keyboard_repeat(hal_ctx_t *ctx) {
    if (!ctx) return;
    int rate = atomic_load(&ctx->kb_repeat_rate);
    int delay = atomic_load(&ctx->kb_repeat_delay);
    struct hal_keyboard *kb;
    wl_list_for_each(kb, &ctx->keyboards, link) {
        if (kb->wlr_keyboard) {
            wlr_keyboard_set_repeat_info(kb->wlr_keyboard, rate, delay);
        }
    }
}

void hal_priv_on_session_active(struct wl_listener *listener, void *data) {
    (void)data;
    hal_ctx_t *ctx = wl_container_of(listener, ctx, session_active);
    if (ctx->wlr_session && ctx->wlr_session->active) {
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use && ctx->outputs[i].wlr_output) {
                wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
            }
        }
    }
}

static void on_keyboard_modifiers(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_keyboard *kb = wl_container_of(listener, kb, modifiers);
    wlr_seat_set_keyboard(kb->ctx->seat, kb->wlr_keyboard);
    wlr_seat_keyboard_notify_modifiers(kb->ctx->seat, &kb->wlr_keyboard->modifiers);
}

static uint32_t combined_keyboard_modifiers(hal_ctx_t *ctx, struct wlr_keyboard *primary) {
    uint32_t mods = primary ? wlr_keyboard_get_modifiers(primary) : 0u;
    struct hal_keyboard *k;
    wl_list_for_each(k, &ctx->keyboards, link) {
        if (k->wlr_keyboard) {
            mods |= wlr_keyboard_get_modifiers(k->wlr_keyboard);
        }
    }
    return mods;
}

static void on_keyboard_key(struct wl_listener *listener, void *data) {
    struct hal_keyboard *kb = wl_container_of(listener, kb, key);
    struct wlr_keyboard_key_event *kev = data;
    hal_ctx_t *ctx = kb->ctx;

    uint32_t mods = combined_keyboard_modifiers(ctx, kb->wlr_keyboard);
    uint32_t keycode = kev->keycode + 8u;
    const xkb_keysym_t *syms = NULL;
    int nsyms = xkb_state_key_get_syms(kb->wlr_keyboard->xkb_state, keycode, &syms);
    uint32_t keysym = (nsyms > 0 && syms) ? (uint32_t)syms[0] : 0u;
    /* Normalize Space (evdev 57) & Escape (evdev 1) when Super is held so XKB shift-levels never break WM chords */
    if (mods & WLR_MODIFIER_LOGO) {
        if (kev->keycode == 57u) keysym = XKB_KEY_space;
        else if (kev->keycode == 1u) keysym = XKB_KEY_Escape;
    }
    uint32_t state = (kev->state == WL_KEYBOARD_KEY_STATE_PRESSED) ? HAL_KEY_PRESSED : HAL_KEY_RELEASED;

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;

    if (ctx->idle_notifier && ctx->seat) {
        wlr_idle_notifier_v1_notify_activity(ctx->idle_notifier, ctx->seat);
    }

    /* XKB options can translate an arbitrary key to XF86Switch_VT_n. Only a
     * physical function key with Ctrl+Alt is a seat-switch gesture. */
    unsigned vt = 0;
    if (kev->keycode >= KEY_F1 && kev->keycode <= KEY_F10) vt = kev->keycode - KEY_F1 + 1;
    else if (kev->keycode == KEY_F11 || kev->keycode == KEY_F12) vt = kev->keycode - KEY_F11 + 11;
    uint32_t chord = mods & (WLR_MODIFIER_SHIFT | WLR_MODIFIER_CTRL | WLR_MODIFIER_ALT | WLR_MODIFIER_LOGO);
    if (vt && ctx->wlr_session) {
        if (state == HAL_KEY_RELEASED && kb->vt_down[vt - 1]) {
            kb->vt_down[vt - 1] = false;
            return;
        }
        if (state == HAL_KEY_PRESSED && chord == (WLR_MODIFIER_CTRL | WLR_MODIFIER_ALT)) {
            kb->vt_down[vt - 1] = true;
            wlr_session_change_vt(ctx->wlr_session, vt);
            return;
        }
    }
    /* Modern XKB keymaps can assign a VT keysym to Logo+arrow. Deliver the
     * physical direction to the WM and consume its release even if Logo is up. */
    unsigned arrow = 4;
    switch (kev->keycode) {
    case KEY_LEFT: arrow = 0; break;
    case KEY_RIGHT: arrow = 1; break;
    case KEY_UP: arrow = 2; break;
    case KEY_DOWN: arrow = 3; break;
    }
    bool reserved_arrow = arrow < 4 && ((mods & WLR_MODIFIER_LOGO) ||
                                       kb->delivery[kev->keycode] == KEY_WM_DOWN);
    if (reserved_arrow) {
        static const uint32_t arrows[] = { XKB_KEY_Left, XKB_KEY_Right, XKB_KEY_Up, XKB_KEY_Down };
        keysym = arrows[arrow];
    }

    uint32_t em_code = atomic_load_explicit(&ctx->emergency_keycode, memory_order_relaxed);
    uint32_t em_mods = atomic_load_explicit(&ctx->emergency_mods, memory_order_relaxed);
    if (state == HAL_KEY_PRESSED && em_code != 0u && kev->keycode == em_code && mods == em_mods) {
        ev.kind = HAL_EV_EMERGENCY_RESET;
    } else {
        ev.kind = HAL_EV_KEY;
        ev.u.key.keycode = kev->keycode;
        ev.u.key.keysym = keysym;
        ev.u.key.modifiers = mods;
        ev.u.key.state = state;
    }
    /* Snapshot before publishing: Lisp may drop a modal grab on this very event. */
    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    hal_priv_ring_push_event(ctx, &ev);

    /* Route the press once. Modifier and grab changes cannot split a key pair. */
    bool is_super = (mods & WLR_MODIFIER_LOGO) != 0;
    bool switch_chord = kev->keycode == KEY_TAB && (mods & WLR_MODIFIER_ALT);
    bool is_print = (keysym == XKB_KEY_Print);
    bool is_media = (keysym == 0x1008ff14u || keysym == 0x1008ff31u ||
                     keysym == 0x1008ff15u || keysym == 0x1008ff16u ||
                     keysym == 0x1008ff17u);
    bool forward = !(is_super || reserved_arrow || switch_chord || is_print || is_media || (grab & HAL_GRAB_KEYBOARD));
    if (kev->keycode < KEY_CNT) {
        if (state == HAL_KEY_PRESSED && kb->delivery[kev->keycode] == KEY_UP_IDLE)
            kb->delivery[kev->keycode] = forward ? KEY_CLIENT_DOWN : KEY_WM_DOWN;
        forward = kb->delivery[kev->keycode] == KEY_CLIENT_DOWN;
        if (state == HAL_KEY_RELEASED) kb->delivery[kev->keycode] = KEY_UP_IDLE;
    }
    if (forward) {
        wlr_seat_set_keyboard(ctx->seat, kb->wlr_keyboard);
        wlr_seat_keyboard_notify_key(ctx->seat, kev->time_msec, kev->keycode, kev->state);
    }
}

static void on_keyboard_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_keyboard *kb = wl_container_of(listener, kb, destroy);
    wl_list_remove(&kb->link);
    wl_list_remove(&kb->modifiers.link);
    wl_list_remove(&kb->key.link);
    wl_list_remove(&kb->destroy.link);
    free(kb);
}

static void emit_pointer_motion(hal_ctx_t *ctx, float dx, float dy, float abs_x, float abs_y) {
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_MOTION;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_motion.dx = dx;
    ev.u.pointer_motion.dy = dy;
    ev.u.pointer_motion.abs_x = abs_x;
    ev.u.pointer_motion.abs_y = abs_y;
    hal_priv_ring_push_event(ctx, &ev);
}

static const char *hal_cursor_shape_to_xcursor(uint32_t shape) {
    switch (shape) {
    case HAL_CURSOR_POINTER: return "pointer";
    case HAL_CURSOR_TEXT:    return "text";
    case HAL_CURSOR_PROBE:   return "crosshair";
    case HAL_CURSOR_RESIZE:  return "grabbing";
    case HAL_CURSOR_DEFAULT:
    default:                 return "default";
    }
}

static void on_request_set_cursor(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_cursor);
    struct wlr_seat_pointer_request_set_cursor_event *ev = data;
    if (ctx->seat->pointer_state.focused_client == ev->seat_client) {
        wlr_cursor_set_surface(ctx->cursor, ev->surface, ev->hotspot_x, ev->hotspot_y);
    }
}

static void on_request_set_cursor_shape(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_cursor_shape);
    struct wlr_cursor_shape_manager_v1_request_set_shape_event *ev = data;
    if (ev->device_type == WLR_CURSOR_SHAPE_MANAGER_V1_DEVICE_TYPE_POINTER &&
        ctx->seat->pointer_state.focused_client == ev->seat_client) {
        const char *name = wlr_cursor_shape_v1_name(ev->shape);
        wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr, name ? name : "default");
    }
}

static void forward_pointer_to_surfaces(hal_ctx_t *ctx, uint32_t time_msec) {
    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    if (grab & HAL_GRAB_POINTER) {
        wlr_seat_pointer_clear_focus(ctx->seat);
        ctx->pointer_on_foreign = false;
        return;
    }
    /* Unified painter's-order hit-test: XWayland popups (if visible) above layer_windows. */
    double sx = 0.0, sy = 0.0;
    struct wlr_scene_node *node = NULL;
    if (ctx->layer_xw_popups && ctx->layer_xw_popups->node.enabled) {
        node = wlr_scene_node_at(&ctx->layer_xw_popups->node, ctx->cursor->x, ctx->cursor->y, &sx, &sy);
    }
    if (!node) {
        node = wlr_scene_node_at(&ctx->layer_windows->node, ctx->cursor->x, ctx->cursor->y, &sx, &sy);
    }
    if (node && node->type == WLR_SCENE_NODE_BUFFER) {
        struct wlr_scene_buffer *sbuf = wlr_scene_buffer_from_node(node);
        struct wlr_scene_surface *ssurf = wlr_scene_surface_try_from_buffer(sbuf);
        if (ssurf && ssurf->surface) {
            if (ctx->xw_scale > 1.001f &&
                wlr_xwayland_surface_try_from_wlr_surface(ssurf->surface) != NULL) {
                sx *= (double)ctx->xw_scale;
                sy *= (double)ctx->xw_scale;
            }
            ctx->pointer_on_foreign = true;
            wlr_seat_pointer_notify_enter(ctx->seat, ssurf->surface, sx, sy);
            wlr_seat_pointer_notify_motion(ctx->seat, time_msec, sx, sy);
            wlr_seat_pointer_notify_frame(ctx->seat);
            return;
        }
    }
    if (ctx->pointer_on_foreign) {
        ctx->pointer_on_foreign = false;
        wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr, "default");
    }
    wlr_seat_pointer_clear_focus(ctx->seat);
}

static void on_cursor_motion(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_motion);
    struct wlr_pointer_motion_event *ev = data;
    if (ctx->idle_notifier && ctx->seat) {
        wlr_idle_notifier_v1_notify_activity(ctx->idle_notifier, ctx->seat);
    }
    wlr_cursor_move(ctx->cursor, &ev->pointer->base, ev->delta_x, ev->delta_y);
    emit_pointer_motion(ctx, (float)ev->delta_x, (float)ev->delta_y,
                        (float)ctx->cursor->x, (float)ctx->cursor->y);
    forward_pointer_to_surfaces(ctx, ev->time_msec);
}

static void on_cursor_motion_absolute(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_motion_absolute);
    struct wlr_pointer_motion_absolute_event *ev = data;
    double old_x = ctx->cursor->x, old_y = ctx->cursor->y;
    wlr_cursor_warp_absolute(ctx->cursor, &ev->pointer->base, ev->x, ev->y);
    emit_pointer_motion(ctx, (float)(ctx->cursor->x - old_x), (float)(ctx->cursor->y - old_y),
                        (float)ctx->cursor->x, (float)ctx->cursor->y);
    forward_pointer_to_surfaces(ctx, ev->time_msec);
}

static void on_cursor_button(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_button);
    struct wlr_pointer_button_event *bev = data;
    struct wlr_keyboard *kb = wlr_seat_get_keyboard(ctx->seat);
    uint32_t mods = kb ? wlr_keyboard_get_modifiers(kb) : 0u;

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_BUTTON;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_button.button = bev->button;
    ev.u.pointer_button.state = (bev->state == WL_POINTER_BUTTON_STATE_PRESSED) ? 1u : 0u;
    ev.u.pointer_button.modifiers = mods;
    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    hal_priv_ring_push_event(ctx, &ev);

    bool pressed = bev->state == WL_POINTER_BUTTON_STATE_PRESSED;
    if (bev->button == BTN_RIGHT && (pressed ? (mods & WLR_MODIFIER_LOGO) : ctx->super_right_down)) {
        ctx->super_right_down = pressed;
        return;
    }
    if (!(grab & HAL_GRAB_POINTER)) {
        forward_pointer_to_surfaces(ctx, bev->time_msec);
        if (ctx->seat->pointer_state.focused_surface) {
            wlr_seat_pointer_notify_button(ctx->seat, bev->time_msec, bev->button, bev->state);
            wlr_seat_pointer_notify_frame(ctx->seat);
        }
    }
}

static void on_cursor_axis(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_axis);
    struct wlr_pointer_axis_event *aev = data;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_AXIS;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_axis.source = (uint32_t)aev->source;
    /* wlroots 0.20 reports delta_discrete in 120ths of a wheel detent (WLR_POINTER_AXIS_DISCRETE_STEP).
     * Normalize to whole detents for Lisp while forwarding the raw value120 untouched to Wayland clients. */
    int32_t steps = 0;
    if (aev->delta_discrete != 0) {
        steps = aev->delta_discrete / WLR_POINTER_AXIS_DISCRETE_STEP;
        if (steps == 0) steps = (aev->delta_discrete > 0) ? 1 : -1;
    }
    ev.u.pointer_axis.discrete = steps;
    ev.u.pointer_axis.dx = (aev->orientation == WL_POINTER_AXIS_HORIZONTAL_SCROLL) ? (float)aev->delta : 0.0f;
    ev.u.pointer_axis.dy = (aev->orientation == WL_POINTER_AXIS_VERTICAL_SCROLL) ? (float)aev->delta : 0.0f;
    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    hal_priv_ring_push_event(ctx, &ev);

    if (!(grab & HAL_GRAB_POINTER) && ctx->seat->pointer_state.focused_surface) {
        wlr_seat_pointer_notify_axis(ctx->seat, aev->time_msec, aev->orientation,
                                     aev->delta, aev->delta_discrete, aev->source,
                                     aev->relative_direction);
        wlr_seat_pointer_notify_frame(ctx->seat);
    }
}

static void emit_gesture(hal_ctx_t *ctx, hal_event_kind_t kind, hal_gesture_phase_t phase,
                         uint32_t fingers, float dx, float dy, float scale, float rotation,
                         bool cancelled) {
    hal_event_t ev = {.kind = kind, .time_ns = monotonic_ns(), .target = ctx->primary_seat,
                      .u.gesture = {phase, fingers, cancelled, dx, dy, scale, rotation}};
    hal_priv_ring_push_event(ctx, &ev);
}

static void on_swipe_begin(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, swipe_begin);
    const struct wlr_pointer_swipe_begin_event *ev = data;
    pad->swipe_fingers = ev->fingers;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_BEGIN,
                 ev->fingers, 0, 0, 1, 0, false);
}

static void on_swipe_update(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, swipe_update);
    const struct wlr_pointer_swipe_update_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_UPDATE,
                 ev->fingers, ev->dx, ev->dy, 1, 0, false);
}

static void on_swipe_end(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, swipe_end);
    const struct wlr_pointer_swipe_end_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_END,
                 pad->swipe_fingers, 0, 0, 1, 0, ev->cancelled);
    pad->swipe_fingers = 0;
}

static void on_pinch_begin(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, pinch_begin);
    const struct wlr_pointer_pinch_begin_event *ev = data;
    pad->pinch_fingers = ev->fingers;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_BEGIN,
                 ev->fingers, 0, 0, 1, 0, false);
}

static void on_pinch_update(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, pinch_update);
    const struct wlr_pointer_pinch_update_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_UPDATE,
                 ev->fingers, ev->dx, ev->dy, ev->scale, ev->rotation, false);
}

static void on_pinch_end(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, pinch_end);
    const struct wlr_pointer_pinch_end_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_END,
                 pad->pinch_fingers, 0, 0, 1, 0, ev->cancelled);
    pad->pinch_fingers = 0;
}

#if WLR_HAS_LIBINPUT_BACKEND
static void apply_pointer_policy(hal_ctx_t *ctx, struct libinput_device *device) {
    if (!ctx || !device) return;
    if (libinput_device_config_tap_get_finger_count &&
        libinput_device_config_tap_set_enabled &&
        libinput_device_config_tap_set_button_map &&
        libinput_device_config_tap_set_drag_enabled &&
        libinput_device_config_tap_get_finger_count(device) > 0) {
        bool enabled = atomic_load(&ctx->tap_enabled);
        libinput_device_config_tap_set_button_map(device, LIBINPUT_CONFIG_TAP_MAP_LRM);
        libinput_device_config_tap_set_drag_enabled(device, LIBINPUT_CONFIG_DRAG_ENABLED);
        libinput_device_config_tap_set_enabled(device, enabled ? LIBINPUT_CONFIG_TAP_ENABLED
                                                               : LIBINPUT_CONFIG_TAP_DISABLED);
    }
    if (libinput_device_config_scroll_has_natural_scroll &&
        libinput_device_config_scroll_set_natural_scroll_enabled &&
        libinput_device_config_scroll_has_natural_scroll(device)) {
        bool nat = atomic_load(&ctx->natural_scroll_enabled);
        libinput_device_config_scroll_set_natural_scroll_enabled(device, nat ? 1 : 0);
    }
    if (libinput_device_config_dwt_is_available &&
        libinput_device_config_dwt_set_enabled &&
        libinput_device_config_dwt_is_available(device)) {
        bool dwt = atomic_load(&ctx->dwt_enabled);
        libinput_device_config_dwt_set_enabled(device, dwt ? LIBINPUT_CONFIG_DWT_ENABLED
                                                           : LIBINPUT_CONFIG_DWT_DISABLED);
    }
    if (libinput_device_config_accel_is_available &&
        libinput_device_config_accel_set_speed &&
        libinput_device_config_accel_is_available(device)) {
        double speed = (double)atomic_load(&ctx->pointer_accel_micro) / 1000000.0;
        libinput_device_config_accel_set_speed(device, speed);
    }
    if (libinput_device_config_accel_get_profiles &&
        libinput_device_config_accel_set_profile) {
        uint32_t profiles = libinput_device_config_accel_get_profiles(device);
        bool flat_p = atomic_load(&ctx->pointer_accel_flat);
        enum libinput_config_accel_profile want = flat_p
            ? LIBINPUT_CONFIG_ACCEL_PROFILE_FLAT
            : LIBINPUT_CONFIG_ACCEL_PROFILE_ADAPTIVE;
        if (profiles & (uint32_t)want) {
            libinput_device_config_accel_set_profile(device, want);
        }
    }
    if (libinput_device_config_left_handed_is_available &&
        libinput_device_config_left_handed_set &&
        libinput_device_config_left_handed_is_available(device)) {
        bool left = atomic_load(&ctx->pointer_left_handed);
        libinput_device_config_left_handed_set(device, left ? 1 : 0);
    }
}
#endif

void hal_priv_update_touchpads(hal_ctx_t *ctx) {
#if WLR_HAS_LIBINPUT_BACKEND
    struct hal_touchpad *pad;
    wl_list_for_each(pad, &ctx->touchpads, tap_link)
        apply_pointer_policy(ctx, pad->tap_device);
#else
    (void)ctx;
#endif
}

static void on_touchpad_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_touchpad *pad = wl_container_of(listener, pad, destroy);
    if (pad->swipe_fingers)
        emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_END,
                     pad->swipe_fingers, 0, 0, 1, 0, true);
    if (pad->pinch_fingers)
        emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_END,
                     pad->pinch_fingers, 0, 0, 1, 0, true);
    wl_list_remove(&pad->swipe_begin.link);
    wl_list_remove(&pad->swipe_update.link);
    wl_list_remove(&pad->swipe_end.link);
    wl_list_remove(&pad->pinch_begin.link);
    wl_list_remove(&pad->pinch_update.link);
    wl_list_remove(&pad->pinch_end.link);
    wl_list_remove(&pad->destroy.link);
    if (pad->tap_device) wl_list_remove(&pad->tap_link);
    free(pad);
}

static void listen_for_gestures(hal_ctx_t *ctx, struct wlr_pointer *pointer) {
    struct hal_touchpad *pad = calloc(1, sizeof(*pad));
    if (!pad) return;
    pad->ctx = ctx;
#if WLR_HAS_LIBINPUT_BACKEND
    if (wlr_input_device_is_libinput(&pointer->base)) {
        struct libinput_device *li = wlr_libinput_get_device_handle(&pointer->base);
        if (li) {
            pad->tap_device = li;
            wl_list_insert(&ctx->touchpads, &pad->tap_link);
            apply_pointer_policy(ctx, li);
        }
    }
#endif
    pad->swipe_begin.notify = on_swipe_begin;
    wl_signal_add(&pointer->events.swipe_begin, &pad->swipe_begin);
    pad->swipe_update.notify = on_swipe_update;
    wl_signal_add(&pointer->events.swipe_update, &pad->swipe_update);
    pad->swipe_end.notify = on_swipe_end;
    wl_signal_add(&pointer->events.swipe_end, &pad->swipe_end);
    pad->pinch_begin.notify = on_pinch_begin;
    wl_signal_add(&pointer->events.pinch_begin, &pad->pinch_begin);
    pad->pinch_update.notify = on_pinch_update;
    wl_signal_add(&pointer->events.pinch_update, &pad->pinch_update);
    pad->pinch_end.notify = on_pinch_end;
    wl_signal_add(&pointer->events.pinch_end, &pad->pinch_end);
    pad->destroy.notify = on_touchpad_destroy;
    wl_signal_add(&pointer->base.events.destroy, &pad->destroy);
}

static void on_new_input(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, new_input);
    struct wlr_input_device *device = data;
    if (device->type == WLR_INPUT_DEVICE_POINTER) {
        listen_for_gestures(ctx, wlr_pointer_from_input_device(device));
        wlr_cursor_attach_input_device(ctx->cursor, device);
        wlr_seat_set_capabilities(ctx->seat, WL_SEAT_CAPABILITY_KEYBOARD | WL_SEAT_CAPABILITY_POINTER);
    } else if (device->type == WLR_INPUT_DEVICE_KEYBOARD) {
        struct wlr_keyboard *wlr_kb = wlr_keyboard_from_input_device(device);
        struct hal_keyboard *kb = calloc(1, sizeof(*kb));
        if (!kb) return;
        kb->ctx = ctx;
        kb->wlr_keyboard = wlr_kb;
        wl_list_insert(&ctx->keyboards, &kb->link);

        apply_xkb_keymap_to_keyboard(ctx, kb);
        wlr_keyboard_set_repeat_info(wlr_kb,
                                     atomic_load(&ctx->kb_repeat_rate),
                                     atomic_load(&ctx->kb_repeat_delay));

        kb->modifiers.notify = on_keyboard_modifiers;
        wl_signal_add(&wlr_kb->events.modifiers, &kb->modifiers);
        kb->key.notify = on_keyboard_key;
        wl_signal_add(&wlr_kb->events.key, &kb->key);
        kb->destroy.notify = on_keyboard_destroy;
        wl_signal_add(&device->events.destroy, &kb->destroy);

        wlr_seat_set_keyboard(ctx->seat, wlr_kb);
        wlr_seat_set_capabilities(ctx->seat, WL_SEAT_CAPABILITY_KEYBOARD | WL_SEAT_CAPABILITY_POINTER);
    }
}

/* --------------------------------------------------------------------------
 * Wayland Clipboard (wlr_data_device): Lisp <-> Foreign Wayland Clients
 * -------------------------------------------------------------------------- */
struct hal_clip_source {
    struct wlr_data_source base;
    char                  *text;
    uint32_t               len;
    hal_ctx_t             *ctx;
    unsigned               refs; /* the seat and each paste already in progress */
};

/* A screenshot can be much larger than a pipe. A slow paste must not
 * block the compositor, or change halfway through when the user copies
 * something else. Only the Wayland thread handles published offers. */
struct clip_write {
    struct wl_list link;
    struct hal_clip_source *source;
    struct wl_event_source *ready, *timeout;
    size_t offset;
    int fd;
};

static void release_offer(struct hal_clip_source *source) {
    if (--source->refs == 0) {
        free(source->text);
        free(source);
    }
}

static int end_clip_write(void *data) {
    struct clip_write *job = data;
    if (job->ready) wl_event_source_remove(job->ready);
    if (job->timeout) wl_event_source_remove(job->timeout);
    wl_list_remove(&job->link);
    release_offer(job->source);
    close(job->fd);
    free(job);
    return 0;
}

void hal_priv_cancel_clip_writes(hal_ctx_t *ctx) {
    struct clip_write *job, *tmp;
    wl_list_for_each_safe(job, tmp, &ctx->clip_writes, link) end_clip_write(job);
}

/* A client can close its end at any point. Don't change the embedding
 * Lisp's signal handlers or consume an already pending SIGPIPE. */
static ssize_t clip_write_bytes(int fd, const char *data, size_t count) {
    sigset_t block, before, pending;
    sigemptyset(&block);
    sigaddset(&block, SIGPIPE);
    if (pthread_sigmask(SIG_BLOCK, &block, &before)) {
        errno = EIO;
        return -1;
    }
    bool was_pending = sigpending(&pending) || sigismember(&pending, SIGPIPE);
    ssize_t n;
    do n = write(fd, data, count); while (n < 0 && errno == EINTR);
    int saved = errno;
    if (n < 0 && saved == EPIPE && !was_pending) {
        const struct timespec now = {0};
        while (sigtimedwait(&block, NULL, &now) < 0 && errno == EINTR) {}
    }
    pthread_sigmask(SIG_SETMASK, &before, NULL);
    errno = saved;
    return n;
}

static int flush_clip_write(int fd, uint32_t mask, void *data) {
    struct clip_write *job = data;
    struct hal_clip_source *src = job->source;
    if (mask & (WL_EVENT_ERROR | WL_EVENT_HANGUP)) return end_clip_write(job);
    while (job->offset < src->len) {
        ssize_t n = clip_write_bytes(fd, src->text + job->offset, src->len - job->offset);
        if (n > 0) {
            job->offset += (size_t)n;
            continue;
        }
        if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
            struct wl_event_loop *loop = src->ctx->wl_event_loop;
            if (!job->ready) {
                job->ready = wl_event_loop_add_fd(loop, fd, WL_EVENT_WRITABLE, flush_clip_write, job);
                job->timeout = wl_event_loop_add_timer(loop, end_clip_write, job);
            }
            if (job->ready && job->timeout && !wl_event_source_timer_update(job->timeout, 15000))
                return 0;
        }
        break;
    }
    return end_clip_write(job);
}

static void hal_clip_source_send(struct wlr_data_source *wlr_src,
                                 const char *mime_type, int32_t fd) {
    (void)mime_type;
    struct hal_clip_source *src = wl_container_of(wlr_src, src, base);
    int flags = fcntl(fd, F_GETFL);
    /* Bound retained offers, including simultaneous stalled PNG transfers. */
    if (!src->len || wl_list_length(&src->ctx->clip_writes) >= 4 ||
        flags < 0 || fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0) {
        close(fd);
        return;
    }
    struct clip_write *job = calloc(1, sizeof(*job));
    if (!job) {
        close(fd);
        return;
    }
    job->fd = fd;
    job->source = src;
    ++src->refs;
    wl_list_insert(&src->ctx->clip_writes, &job->link);
    flush_clip_write(fd, 0, job);
}

static void hal_clip_source_destroy(struct wlr_data_source *wlr_src) {
    struct hal_clip_source *src = wl_container_of(wlr_src, src, base);
    release_offer(src);
}

static const struct wlr_data_source_impl hal_clip_source_impl = {
    .send = hal_clip_source_send,
    .destroy = hal_clip_source_destroy,
};

/* Build a private immutable offer before accepting the write. Only the
 * Wayland thread may attach an offer or touch the seat and its listeners. */
struct wlr_data_source *hal_priv_clip_source(const char *mime, const void *bytes, uint32_t len) {
    struct hal_clip_source *src = calloc(1, sizeof(*src));
    if (!src) return NULL;
    src->refs = 1;
    wlr_data_source_init(&src->base, &hal_clip_source_impl);
    if (len) {
        src->text = malloc(len);
        if (!src->text) goto fail;
        memcpy(src->text, bytes, len);
        src->len = len;
    }
    const char *types[] = { "text/plain;charset=utf-8", "text/plain", "UTF8_STRING" };
    for (size_t i = 0; i < (mime ? 1 : sizeof(types) / sizeof(*types)); ++i) {
        char **slot = wl_array_add(&src->base.mime_types, sizeof(*slot));
        if (!slot) goto fail;
        *slot = strdup(mime ? mime : types[i]);
        if (!*slot) goto fail;
    }
    return &src->base;
fail:
    wlr_data_source_destroy(&src->base);
    return NULL;
}

static void cancel_clip_reader(hal_ctx_t *ctx);

void hal_priv_stop_watching_clip(hal_ctx_t *ctx) {
    cancel_clip_reader(ctx);
    if (ctx->clip_destroy.notify) {
        wl_list_remove(&ctx->clip_destroy.link);
        ctx->clip_destroy.notify = NULL;
    }
}

static void on_clip_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    hal_ctx_t *ctx = wl_container_of(listener, ctx, clip_destroy);
    hal_priv_stop_watching_clip(ctx);
    pthread_mutex_lock(&ctx->clip_lock);
    if (ctx->clip_generation == ctx->clip_read_generation)
        hal_priv_clear_clip_locked(ctx);
    pthread_mutex_unlock(&ctx->clip_lock);
}

static void publish_clip(hal_ctx_t *ctx, uint64_t generation) {
    pthread_mutex_lock(&ctx->clip_lock);
    if (ctx->seat && ctx->clip_generation == generation && ctx->clip_pending) {
        hal_priv_stop_watching_clip(ctx);
        struct wlr_data_source *source = ctx->clip_pending;
        ctx->clip_pending = NULL;
        struct hal_clip_source *offer = wl_container_of(source, offer, base);
        offer->ctx = ctx;
        wlr_seat_set_selection(ctx->seat, source, wl_display_next_serial(ctx->wl_display));
    }
    pthread_mutex_unlock(&ctx->clip_lock);
}

static void cancel_clip_reader(hal_ctx_t *ctx) {
    if (ctx->clip_read_source) {
        wl_event_source_remove(ctx->clip_read_source);
        ctx->clip_read_source = NULL;
    }
    if (ctx->clip_read_fd >= 0) {
        close(ctx->clip_read_fd);
        ctx->clip_read_fd = -1;
    }
    ctx->clip_read_len = 0;
}

/* External history is a separate opt-in feed. Never sample the shared paste
 * buffer: it can contain private native writes, including vault secrets.
 * All queue state and eligibility for the current pipe are under clip_lock. */
static bool private_offer(struct wlr_data_source *source) {
    char **mime;
    wl_array_for_each(mime, &source->mime_types) {
        if (!*mime) continue;
        /* A marker can follow the preferred text MIME. Do not request the
         * marker's payload or depend on a particular value inside it. */
        if (!strcasecmp(*mime, "x-kde-passwordManagerHint") ||
            !strcasecmp(*mime, "application/x-kde-passwordManagerHint") ||
            !strcasecmp(*mime, "application/x-keepassxc") ||
            !strcasecmp(*mime, "application/x-keepass") ||
            !strcasecmp(*mime, "application/x-sensitive")) return true;
    }
    return false;
}

static void drop_history_head(hal_ctx_t *ctx) {
    free(ctx->clip_history[0]);
    --ctx->clip_history_count;
    memmove(ctx->clip_history, ctx->clip_history + 1,
            ctx->clip_history_count * sizeof(ctx->clip_history[0]));
    ctx->clip_history[ctx->clip_history_count] = NULL;
}

int hal_clipboard_watch_external(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    ctx->clip_history_enabled = enabled != 0;
    ctx->clip_read_collect = false;
    while (ctx->clip_history_count) drop_history_head(ctx);
    pthread_mutex_unlock(&ctx->clip_lock);
    return 0;
}

static void remember_external_locked(hal_ctx_t *ctx, uint32_t n) {
    if (!ctx->clip_read_collect || !n || memchr(ctx->clip_text, 0, n)) return;
    char *copy = strdup(ctx->clip_text);
    if (!copy) return;
    if (ctx->clip_history_count == MAX_CLIP_HISTORY) drop_history_head(ctx);
    ctx->clip_history[ctx->clip_history_count++] = copy;
    hal_wake(ctx);
}

int hal_clipboard_take_external(hal_ctx_t *ctx, char *out_buf, uint32_t cap) {
    if (!ctx || !out_buf) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    int result = 0;
    if (ctx->clip_history_count) {
        const char *s = ctx->clip_history[0];
        size_t len = strlen(s);
        if (len <= cap) {
            memcpy(out_buf, s, len);
            result = (int)len;
            drop_history_head(ctx);
        } else {
            result = -1;
        }
    }
    pthread_mutex_unlock(&ctx->clip_lock);
    return result;
}

static int on_clip_pipe_readable(int fd, uint32_t mask, void *data) {
    hal_ctx_t *ctx = data;
    bool eof = false;
    /* The last byte distinguishes a full, terminated 65535-byte offer
     * from a longer one. Never expose a silently truncated program. */
    while (ctx->clip_read_len < sizeof(ctx->clip_read_buf)) {
        ssize_t n = read(fd, ctx->clip_read_buf + ctx->clip_read_len,
                         sizeof(ctx->clip_read_buf) - ctx->clip_read_len);
        if (n > 0) {
            ctx->clip_read_len += (uint32_t)n;
        } else if (n == 0) {
            eof = true;
            break;
        } else {
            if (errno == EINTR) continue;
            if ((errno == EAGAIN || errno == EWOULDBLOCK) &&
                !(mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR))) return 0;
            break;
        }
    }
    if (eof && !(mask & WL_EVENT_ERROR)) {
        pthread_mutex_lock(&ctx->clip_lock);
        /* A local write is visible immediately, before its control message runs. */
        if (ctx->clip_read_generation == ctx->clip_generation) {
            uint32_t n = ctx->clip_read_len;
            memcpy(ctx->clip_text, ctx->clip_read_buf, n);
            ctx->clip_text[n] = '\0';
            ctx->clip_len = n;
            remember_external_locked(ctx, n);
        }
        pthread_mutex_unlock(&ctx->clip_lock);
    }
    cancel_clip_reader(ctx);
    return 0;
}

static void on_request_set_selection(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_selection);
    struct wlr_seat_request_set_selection_event *ev = data;
    wlr_seat_set_selection(ctx->seat, ev->source, ev->serial);
    if (ctx->seat->selection_source != ev->source ||
        (ev->source && ev->source->impl == &hal_clip_source_impl)) return;

    /* Ownership changes even when no supported MIME type can be imported.
     * While the pipe is pending, readers must see an empty clipboard. */
    hal_priv_stop_watching_clip(ctx);
    pthread_mutex_lock(&ctx->clip_lock);
    hal_priv_clear_clip_locked(ctx);
    ctx->clip_read_generation = ctx->clip_generation;
    ctx->clip_read_collect = ctx->clip_history_enabled && ev->source && !private_offer(ev->source);
    pthread_mutex_unlock(&ctx->clip_lock);
    if (!ev->source) return;
    const char *chosen_mime = NULL;
    char **p;
    wl_array_for_each(p, &ev->source->mime_types) {
        if (*p && (strcmp(*p, "text/plain;charset=utf-8") == 0 ||
                   strcmp(*p, "UTF8_STRING") == 0 ||
                   strcmp(*p, "text/plain") == 0)) {
            chosen_mime = *p;
            if (strcmp(*p, "text/plain;charset=utf-8") == 0) break;
        }
    }
    if (!chosen_mime) return;

    int fds[2];
    if (pipe(fds) != 0) return;
    int fl = fcntl(fds[0], F_GETFL, 0);
    if (fl < 0 || fcntl(fds[0], F_SETFL, fl | O_NONBLOCK) < 0) {
        close(fds[0]);
        close(fds[1]);
        return;
    }
    fcntl(fds[0], F_SETFD, FD_CLOEXEC);
    fcntl(fds[1], F_SETFD, FD_CLOEXEC);

    ctx->clip_read_fd = fds[0];
    ctx->clip_read_len = 0;
    ctx->clip_read_source = wl_event_loop_add_fd(ctx->wl_event_loop, fds[0],
                                                 WL_EVENT_READABLE, on_clip_pipe_readable, ctx);
    if (!ctx->clip_read_source) {
        cancel_clip_reader(ctx);
        close(fds[1]);
        return;
    }
    ctx->clip_destroy.notify = on_clip_destroy;
    wl_signal_add(&ev->source->events.destroy, &ctx->clip_destroy);
    wlr_data_source_send(ev->source, chosen_mime, fds[1]); /* takes ownership */
}

void hal_priv_init_clipboard(hal_ctx_t *ctx) {
    wl_list_init(&ctx->clip_writes);
    ctx->request_set_selection.notify = on_request_set_selection;
    wl_signal_add(&ctx->seat->events.request_set_selection, &ctx->request_set_selection);
}

void hal_priv_init_seat(hal_ctx_t *ctx) {
    ctx->seat = wlr_seat_create(ctx->wl_display, "seat0");
    hal_priv_init_clipboard(ctx);
    ctx->request_set_primary_selection.notify = on_request_set_primary_selection;
    wl_signal_add(&ctx->seat->events.request_set_primary_selection, &ctx->request_set_primary_selection);
    ctx->request_set_cursor.notify = on_request_set_cursor;
    wl_signal_add(&ctx->seat->events.request_set_cursor, &ctx->request_set_cursor);
    ctx->cursor = wlr_cursor_create();
    wlr_cursor_attach_output_layout(ctx->cursor, ctx->output_layout);
    ctx->cursor_mgr = wlr_xcursor_manager_create(NULL, 24);
    wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr, "default");
    ctx->cursor_shape_mgr = wlr_cursor_shape_manager_v1_create(ctx->wl_display, 1);
    ctx->request_set_cursor_shape.notify = on_request_set_cursor_shape;
    wl_signal_add(&ctx->cursor_shape_mgr->events.request_set_shape, &ctx->request_set_cursor_shape);

    ctx->cursor_motion.notify = on_cursor_motion;
    wl_signal_add(&ctx->cursor->events.motion, &ctx->cursor_motion);
    ctx->cursor_motion_absolute.notify = on_cursor_motion_absolute;
    wl_signal_add(&ctx->cursor->events.motion_absolute, &ctx->cursor_motion_absolute);
    ctx->cursor_button.notify = on_cursor_button;
    wl_signal_add(&ctx->cursor->events.button, &ctx->cursor_button);
    ctx->cursor_axis.notify = on_cursor_axis;
    wl_signal_add(&ctx->cursor->events.axis, &ctx->cursor_axis);

    ctx->new_input.notify = on_new_input;
    wl_signal_add(&ctx->backend->events.new_input, &ctx->new_input);
}

void hal_priv_input_command(hal_ctx_t *ctx, ctrl_msg_t msg) {
    switch (msg.kind) {
    case CTRL_INJECT_POINTER_MOTION:
        emit_pointer_motion(ctx, 0.0f, 0.0f, msg.fx, msg.fy);
        break;
    case CTRL_INJECT_POINTER_BUTTON: {
        hal_event_t ev;
        memset(&ev, 0, sizeof(ev));
        ev.kind = HAL_EV_POINTER_BUTTON;
        ev.time_ns = monotonic_ns();
        ev.target = ctx->primary_seat;
        ev.u.pointer_button.button = msg.a;
        ev.u.pointer_button.state = msg.b;
        ev.u.pointer_button.modifiers = msg.c;
        hal_priv_ring_push_event(ctx, &ev);
        break;
    }
    case CTRL_INJECT_SWIPE:
        emit_gesture(ctx, HAL_EV_GESTURE_SWIPE, msg.a, msg.b, msg.fx, msg.fy, 1, 0, msg.c);
        break;
    case CTRL_INJECT_KEY: {
        hal_event_t ev;
        memset(&ev, 0, sizeof(ev));
        ev.time_ns = monotonic_ns();
        ev.target = ctx->primary_seat;
        uint32_t em_code = atomic_load_explicit(&ctx->emergency_keycode, memory_order_relaxed);
        uint32_t em_mods = atomic_load_explicit(&ctx->emergency_mods, memory_order_relaxed);
        if (msg.d == HAL_KEY_PRESSED && em_code != 0u && msg.a == em_code && msg.c == em_mods) {
            ev.kind = HAL_EV_EMERGENCY_RESET;
        } else {
            ev.kind = HAL_EV_KEY;
            ev.u.key.keycode = msg.a;
            ev.u.key.keysym = msg.b;
            ev.u.key.modifiers = msg.c;
            ev.u.key.state = msg.d;
        }
        hal_priv_ring_push_event(ctx, &ev);
        break;
    }
    case CTRL_CLIPBOARD_SET:
    case CTRL_CLIPBOARD_SET_DATA:
        publish_clip(ctx, msg.handle);
        break;
    case CTRL_CURSOR_SHAPE:
        if (msg.a == HAL_CURSOR_HIDDEN && ctx->cursor) {
            wlr_seat_pointer_clear_focus(ctx->seat);
            ctx->pointer_on_foreign = false;
            wlr_cursor_unset_image(ctx->cursor);
        } else if (!ctx->pointer_on_foreign && ctx->cursor && ctx->cursor_mgr) {
            wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr,
                                   hal_cursor_shape_to_xcursor(msg.a));
        }
        break;
    case CTRL_SET_XKB_OPTIONS: {
        struct wlr_keyboard *active = wlr_seat_get_keyboard(ctx->seat);
        struct hal_keyboard *kb;
        wl_list_for_each(kb, &ctx->keyboards, link) {
            apply_xkb_keymap_to_keyboard(ctx, kb);
        }
        /* Refresh the selected device without replacing it with the last
         * keyboard enumerated (often an idle consumer-control interface). */
        if (active) {
            wlr_seat_set_keyboard(ctx->seat, active);
            wlr_seat_keyboard_notify_modifiers(ctx->seat, &active->modifiers);
        }
        break;
    }
    default:
        break;
    }
}
