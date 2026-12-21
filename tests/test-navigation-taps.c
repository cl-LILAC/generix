/* Real control queue and wlroots seat. Record outgoing notifications at
 * the client boundary without attaching a device or opening a socket. */
#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"
#include <assert.h>
#include <stdlib.h>
#include <sys/eventfd.h>
#include <unistd.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <xkbcommon/xkbcommon-keysyms.h>

static unsigned step, expected_code;
void __wrap_wlr_seat_keyboard_notify_key(struct wlr_seat *seat, uint32_t time,
                       uint32_t code, uint32_t state) {
    (void)seat; (void)time;
    assert(code == expected_code);
    assert((step == 1 && state == WL_KEYBOARD_KEY_STATE_PRESSED) ||
           (step == 2 && state == WL_KEYBOARD_KEY_STATE_RELEASED));
    step++;
}
void __wrap_wlr_seat_keyboard_notify_modifiers(struct wlr_seat *seat,
                        const struct wlr_keyboard_modifiers *mods) {
    (void)seat;
    assert(mods->locked == 2 && mods->group == 1);
    assert((step == 0 && !mods->depressed && !mods->latched) ||
           (step == 3 && mods->depressed == 0x48 && mods->latched == 1));
    step++;
}

static void deliver(hal_ctx_t *ctx, unsigned events) {
    assert(ctx->ctrl_head != ctx->ctrl_tail);
    ctrl_msg_t msg = ctx->ctrl_q[ctx->ctrl_tail++];
    assert(msg.kind == CTRL_TAP_NAVIGATION_KEY);
    step = 0;
    hal_priv_surface_command(ctx, msg);
    assert(step == events);
}

int main(void) {
    hal_ctx_t *ctx = calloc(1, sizeof(*ctx));
    assert(ctx);
    ctx->ctrl_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    assert(ctx->ctrl_fd >= 0 && !pthread_mutex_init(&ctx->ctrl_lock, NULL));
    wl_list_init(&ctx->keyboards);
    struct hal_keyboard device = {0};
    wl_list_insert(&ctx->keyboards, &device.link);
    struct wlr_keyboard keyboard = { .modifiers = {
        .depressed = 0x48, .latched = 1, .locked = 2, .group = 1 } };
    ctx->wl_display = wl_display_create();
    assert(ctx->wl_display);
    ctx->seat = wlr_seat_create(ctx->wl_display, "navigation");
    assert(ctx->seat);
    ctx->seat->keyboard_state.keyboard = &keyboard;
    struct wlr_surface surface = {0};
    ctx->seat->keyboard_state.focused_surface = &surface;
    struct wlr_xdg_surface xdg = { .surface = &surface };
    struct wlr_xdg_toplevel top = { .base = &xdg };
    hal_handle_t id = make_handle(3, 0);
    ctx->surfaces[0] = (struct hal_surface_slot){
        .handle = id, .gen = 3, .in_use = true, .mapped = true, .toplevel = &top };
    assert(!hal_tap_navigation_key(ctx, id, XKB_KEY_Return));
    assert(!hal_tap_navigation_key(ctx, 0, XKB_KEY_Home));
    const uint32_t keys[][2] = {
        {XKB_KEY_Page_Up, KEY_PAGEUP}, {XKB_KEY_Page_Down, KEY_PAGEDOWN},
        {XKB_KEY_Home, KEY_HOME}, {XKB_KEY_End, KEY_END} };
    for (size_t i = 0; i < 4; i++) {
        expected_code = keys[i][1];
        assert(hal_tap_navigation_key(ctx, id, keys[i][0]));
        deliver(ctx, 4);
        assert(keyboard.modifiers.depressed == 0x48 && keyboard.modifiers.latched == 1);
    }
    assert(hal_tap_navigation_key(ctx, id, XKB_KEY_End));
    ctx->seat->keyboard_state.focused_surface = NULL;
    deliver(ctx, 0);
    ctx->seat->keyboard_state.focused_surface = &surface;
    assert(hal_tap_navigation_key(ctx, id, XKB_KEY_End));
    atomic_store(&ctx->input_grab_flags, HAL_GRAB_KEYBOARD);
    deliver(ctx, 0);
    atomic_store(&ctx->input_grab_flags, 0);
    assert(hal_tap_navigation_key(ctx, id, XKB_KEY_End));
    device.delivery[KEY_END] = KEY_CLIENT_DOWN;
    deliver(ctx, 0);
    device.delivery[KEY_END] = KEY_UP_IDLE;
    assert(hal_tap_navigation_key(ctx, id, XKB_KEY_End));
    ctx->surfaces[0].gen++;
    deliver(ctx, 0);
    ctx->seat->keyboard_state.keyboard = NULL;
    ctx->seat->keyboard_state.focused_surface = NULL;
    wl_display_destroy(ctx->wl_display);
    close(ctx->ctrl_fd);
    pthread_mutex_destroy(&ctx->ctrl_lock);
    free(ctx);
    return 0;
}
