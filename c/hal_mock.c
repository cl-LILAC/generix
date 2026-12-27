#define _POSIX_C_SOURCE 200809L

#include "hal.h"

#include <errno.h>
#include <fenv.h>
#include "hal_poll.h"
#include <math.h>
#include <stdio.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <time.h>
#include <unistd.h>

struct hal_ctx {
    hal_config_t     cfg;
    hal_event_ring_t ring;
    hal_frame_swap_t swap;

    int              wake_fd;
    pthread_t        scanout_thread;
    _Atomic bool     running;
    _Atomic bool     tap_enabled;
    _Atomic bool     natural_scroll_enabled;
    _Atomic bool     dwt_enabled;
    _Atomic bool     pointer_accel_flat;
    _Atomic bool     pointer_left_handed;
    _Atomic int      pointer_accel_micro;
    _Atomic int      kb_repeat_rate;
    _Atomic int      kb_repeat_delay;
    _Atomic bool     xw_native_scale;
    char             xkb_layout[64];
    char             xkb_variant[64];
    char             xkb_options[256];
    bool             thread_started;

    pthread_mutex_t  producer_lock;
    uint32_t         next_surface_idx;
    uint32_t         next_texture_idx;
    uint32_t         emergency_mods;
    uint32_t         emergency_keycode;
    hal_output_config_t outputs[HAL_MAX_OUTPUTS];
    uint32_t output_count;
    hal_handle_t     primary_output;
    hal_handle_t     primary_seat;
    uint64_t         frame_seq;
    char             clip_text[65536];
    uint32_t         clip_len;
    char             clip_mime[128];
    uint8_t         *clip_data;
    uint32_t         clip_data_len;
};

static uint64_t monotonic_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

static hal_handle_t make_handle(uint32_t gen, uint32_t idx) {
    return (((uint64_t)gen) << 32) | (uint64_t)idx;
}

static void notify_lisp(hal_ctx_t *ctx) {
    uint64_t one = 1;
    ssize_t r = write(ctx->wake_fd, &one, sizeof(one));
    (void)r;
}

/* Write UTF-8 string into the ring-backed string arena without malloc.
 * Wraps cleanly to offset 0 if remaining tail space is smaller than len. */
static void ring_push_string_locked(hal_event_ring_t *ring, const char *s,
                                    uint32_t *out_off, uint32_t *out_len) {
    if (!s || s[0] == '\0') {
        *out_off = 0;
        *out_len = 0;
        return;
    }
    size_t len = strlen(s);
    if (len > HAL_STRING_ARENA_SIZE - 1u) {
        len = HAL_STRING_ARENA_SIZE - 1u;
    }
    uint32_t pos = atomic_load_explicit(&ring->str_write_pos, memory_order_relaxed);
    if (pos + (uint32_t)len + 1u > HAL_STRING_ARENA_SIZE) {
        pos = 0;
    }
    memcpy(&ring->strings[pos], s, len);
    ring->strings[pos + len] = '\0';
    atomic_store_explicit(&ring->str_write_pos, pos + (uint32_t)len + 1u, memory_order_release);
    *out_off = pos;
    *out_len = (uint32_t)len;
}

static bool ring_push_event_locked(hal_ctx_t *ctx, const hal_event_t *ev) {
    hal_event_ring_t *ring = &ctx->ring;
    uint32_t w = atomic_load_explicit(&ring->write_idx, memory_order_relaxed);
    uint32_t r = atomic_load_explicit(&ring->read_idx, memory_order_acquire);
    if ((w - r) >= HAL_EVENT_RING_CAPACITY) {
        atomic_fetch_add_explicit(&ring->dropped_events, 1, memory_order_relaxed);
        return false;
    }
    ring->events[w & HAL_EVENT_RING_MASK] = *ev;
    atomic_store_explicit(&ring->write_idx, w + 1u, memory_order_release);
    notify_lisp(ctx);
    return true;
}

/* Tier 0 non-Lisp scanout thread: ticks continuously and is NEVER stopped by SBCL GC. */
static void *scanout_thread_main(void *arg) {
    hal_ctx_t *ctx = (hal_ctx_t *)arg;
    fesetenv(FE_DFL_ENV);
    uint32_t hz = ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz : 120u;
    uint64_t period_ns = 1000000000ULL / (uint64_t)hz;

    while (atomic_load_explicit(&ctx->running, memory_order_acquire)) {
        uint64_t now = monotonic_ns();

        /* Read currently active frame buffer (non-blocking atomic acquire) */
        uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire);
        (void)ctx->swap.buffers[active & 1u].op_count;
        atomic_fetch_add_explicit(&ctx->swap.scanout_count, 1, memory_order_release);

        pthread_mutex_lock(&ctx->producer_lock);
        ctx->frame_seq++;
        hal_event_t ev;
        memset(&ev, 0, sizeof(ev));
        ev.kind = HAL_EV_FRAME_TICK;
        ev.time_ns = now;
        ev.target = ctx->primary_output;
        ev.u.frame.frame_seq = ctx->frame_seq;
        ev.u.frame.present_time_ns = now;
        ev.u.frame.next_deadline_ns = now + period_ns;
        ring_push_event_locked(ctx, &ev);
        pthread_mutex_unlock(&ctx->producer_lock);

        struct timespec req;
        req.tv_sec = (time_t)(period_ns / 1000000000ULL);
        req.tv_nsec = (long)(period_ns % 1000000000ULL);
        nanosleep(&req, NULL);
    }
    return NULL;
}

uint32_t hal_abi_check(uint32_t *out_event_size,
                       uint32_t *out_op_size,
                       uint32_t *out_ring_off_write,
                       uint32_t *out_ring_off_read,
                       uint32_t *out_ring_off_events,
                       uint32_t *out_ring_off_strings,
                       uint32_t *out_swap_off_active,
                       uint32_t *out_swap_off_buf0,
                       uint32_t *out_swap_buf_stride,
                       uint32_t *out_fbuf_off_ops) {
    if (out_event_size)       *out_event_size       = (uint32_t)sizeof(hal_event_t);
    if (out_op_size)          *out_op_size          = (uint32_t)sizeof(hal_draw_op_t);
    if (out_ring_off_write)   *out_ring_off_write   = (uint32_t)offsetof(hal_event_ring_t, write_idx);
    if (out_ring_off_read)    *out_ring_off_read    = (uint32_t)offsetof(hal_event_ring_t, read_idx);
    if (out_ring_off_events)  *out_ring_off_events  = (uint32_t)offsetof(hal_event_ring_t, events);
    if (out_ring_off_strings) *out_ring_off_strings = (uint32_t)offsetof(hal_event_ring_t, strings);
    if (out_swap_off_active)  *out_swap_off_active  = (uint32_t)offsetof(hal_frame_swap_t, active_idx);
    if (out_swap_off_buf0)    *out_swap_off_buf0    = (uint32_t)offsetof(hal_frame_swap_t, buffers);
    if (out_swap_buf_stride)  *out_swap_buf_stride  = (uint32_t)sizeof(hal_frame_buffer_t);
    if (out_fbuf_off_ops)     *out_fbuf_off_ops     = (uint32_t)offsetof(hal_frame_buffer_t, ops);
    return HAL_ABI_VERSION;
}

hal_ctx_t *hal_create(const hal_config_t *cfg) {
    hal_ctx_t *ctx = NULL;
    if (posix_memalign((void **)&ctx, 64, sizeof(hal_ctx_t)) != 0 || !ctx) {
        return NULL;
    }
    memset(ctx, 0, sizeof(hal_ctx_t));
    atomic_init(&ctx->tap_enabled, true);
    atomic_init(&ctx->natural_scroll_enabled, false);
    atomic_init(&ctx->dwt_enabled, true);
    atomic_init(&ctx->pointer_accel_flat, false);
    atomic_init(&ctx->pointer_left_handed, false);
    atomic_init(&ctx->pointer_accel_micro, 0);
    atomic_init(&ctx->kb_repeat_rate, 35);
    atomic_init(&ctx->kb_repeat_delay, 250);
    atomic_init(&ctx->xw_native_scale, false);

    if (cfg) {
        ctx->cfg = *cfg;
    } else {
        ctx->cfg.headless_p = 1;
        ctx->cfg.init_width = 1920;
        ctx->cfg.init_height = 1080;
        ctx->cfg.refresh_hz = 120;
    }
    if (ctx->cfg.init_width == 0)  ctx->cfg.init_width = 1920;
    if (ctx->cfg.init_height == 0) ctx->cfg.init_height = 1080;
    if (ctx->cfg.refresh_hz == 0)  ctx->cfg.refresh_hz = 120;

    ctx->ring.magic = HAL_MAGIC;
    ctx->ring.abi_version = HAL_ABI_VERSION;
    ctx->ring.capacity = HAL_EVENT_RING_CAPACITY;
    ctx->ring.string_arena_size = HAL_STRING_ARENA_SIZE;

    ctx->swap.magic = HAL_MAGIC;
    ctx->swap.abi_version = HAL_ABI_VERSION;

    ctx->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (ctx->wake_fd < 0) {
        free(ctx);
        return NULL;
    }

    pthread_mutex_init(&ctx->producer_lock, NULL);
    ctx->primary_output = make_handle(1, 1);
    ctx->primary_seat = make_handle(1, 1);
    return ctx;
}

void hal_destroy(hal_ctx_t *ctx) {
    if (!ctx) return;
    hal_stop(ctx);
    free(ctx->clip_data);
    ctx->clip_data = NULL;
    ctx->clip_data_len = 0;
    pthread_mutex_destroy(&ctx->producer_lock);
    if (ctx->wake_fd >= 0) {
        close(ctx->wake_fd);
    }
    free(ctx);
}

static void publish_mock_output(hal_ctx_t *ctx, hal_output_config_t *c, uint32_t kind) {
    hal_event_t ev = {.kind = kind, .time_ns = monotonic_ns(), .target = c->id};
    ev.u.output.x = c->x;
    ev.u.output.y = c->y;
    ev.u.output.width = lroundf((c->transform % 2 ? c->height : c->width) / c->scale);
    ev.u.output.height = lroundf((c->transform % 2 ? c->width : c->height) / c->scale);
    ev.u.output.refresh_mhz = c->refresh_mhz;
    ev.u.output.scale_fp = (uint32_t)(c->scale * 65536);
    ring_push_event_locked(ctx, &ev);
}

int hal_probe_output(hal_ctx_t *ctx, uint32_t slot, hal_output_info_t *info,
                     hal_output_mode_t *modes, uint32_t capacity) {
    if (!ctx || !info || (!modes && capacity)) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    int n = -1;
    if (slot < ctx->output_count) {
        hal_output_config_t c = ctx->outputs[slot];
        *info = (hal_output_info_t){.config = c, .make = "Generix", .model = "Mock"};
        snprintf(info->name, sizeof(info->name), "MOCK-%u", slot + 1);
        snprintf(info->serial, sizeof(info->serial), "%u", slot + 1);
        if (capacity) modes[0] = (hal_output_mode_t){c.width, c.height, c.refresh_mhz, 1};
        n = 1;
    }
    pthread_mutex_unlock(&ctx->producer_lock);
    return n;
}

int hal_apply_output_config(hal_ctx_t *ctx, const hal_output_config_t *heads, uint32_t count) {
    if (!ctx || !heads || !count || count > HAL_MAX_OUTPUTS) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    int rc = -1;
    bool seen[HAL_MAX_OUTPUTS] = {false};
    uint32_t enabled = 0;
    if (count != ctx->output_count) goto done;
    for (uint32_t i = 0; i < count; i++) {
        const hal_output_config_t *c = &heads[i];
        uint32_t slot = (uint32_t)c->id - 1;
        if (slot >= count || ctx->outputs[slot].id != c->id || seen[slot] || c->enabled > 1 ||
            !(c->scale >= .125f && c->scale <= 16) || c->transform > 7 ||
            c->width <= 0 || c->height <= 0 || c->width > 32768 || c->height > 32768 ||
            c->refresh_mhz < 0) goto done;
        seen[slot] = true;
        enabled += c->enabled;
    }
    if (!enabled) goto done;
    for (uint32_t i = 0; i < count; i++) {
        hal_output_config_t *old = &ctx->outputs[(uint32_t)heads[i].id - 1];
        bool was_enabled = old->enabled;
        *old = heads[i];
        if (old->enabled || was_enabled)
            publish_mock_output(ctx, old, !old->enabled ? HAL_EV_OUTPUT_REMOVED :
                                was_enabled ? HAL_EV_OUTPUT_CHANGED : HAL_EV_OUTPUT_ADDED);
    }
    rc = 0;
done:
    pthread_mutex_unlock(&ctx->producer_lock);
    return rc;
}

int hal_set_output_power(hal_ctx_t *ctx, hal_handle_t output_id, int on) {
    (void)output_id; (void)on;
    return ctx ? 0 : -1;
}

int hal_get_output_power(hal_ctx_t *ctx, hal_handle_t output_id) {
    (void)output_id;
    return ctx ? 1 : -1;
}

int hal_start(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    if (atomic_exchange(&ctx->running, true)) return 0;

    pthread_mutex_lock(&ctx->producer_lock);
    const char *requested = getenv("GENERIX_HEADLESS_OUTPUTS");
    long count = requested ? strtol(requested, NULL, 10) : 1;
    ctx->output_count = count > 0 && count <= HAL_MAX_OUTPUTS ? (uint32_t)count : 1;
    for (unsigned i = 0; i < ctx->output_count; i++) {
        ctx->outputs[i] = (hal_output_config_t){make_handle(1, i + 1), i * ctx->cfg.init_width, 0,
            ctx->cfg.init_width, ctx->cfg.init_height, ctx->cfg.refresh_hz * 1000, 1.0f, 0, 1};
        publish_mock_output(ctx, &ctx->outputs[i], HAL_EV_OUTPUT_ADDED);
    }
    pthread_mutex_unlock(&ctx->producer_lock);

    if (pthread_create(&ctx->scanout_thread, NULL, scanout_thread_main, ctx) != 0) {
        atomic_store(&ctx->running, false);
        return -1;
    }
    ctx->thread_started = true;
    return 0;
}

void hal_stop(hal_ctx_t *ctx) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->running, false, memory_order_release);
    if (ctx->thread_started) {
        pthread_join(ctx->scanout_thread, NULL);
        ctx->thread_started = false;
    }
}

int hal_wait_events(hal_ctx_t *ctx, int timeout_ms) {
    return hal_wait_events_io(ctx, timeout_ms, NULL, 0);
}

int hal_wait_events_io(hal_ctx_t *ctx, int timeout_ms, const int32_t *pairs, uint32_t count) {
    if (!ctx) return -1;
    uint32_t w = atomic_load_explicit(&ctx->ring.write_idx, memory_order_acquire);
    uint32_t r = atomic_load_explicit(&ctx->ring.read_idx, memory_order_relaxed);
    if (w != r) {
        return 1;
    }
    int wake_ready = 0;
    int rc = hal_poll_io(ctx->wake_fd, timeout_ms, pairs, count, &wake_ready);
    if (wake_ready) {
        uint64_t val = 0;
        ssize_t n = read(ctx->wake_fd, &val, sizeof(val));
        (void)n;
    }
    return rc;
}

hal_event_ring_t *hal_get_event_ring(hal_ctx_t *ctx) {
    return ctx ? &ctx->ring : NULL;
}

hal_frame_swap_t *hal_get_frame_swap(hal_ctx_t *ctx) {
    return ctx ? &ctx->swap : NULL;
}

hal_frame_buffer_t *hal_begin_frame(hal_ctx_t *ctx, hal_handle_t output_id) {
    if (!ctx) return NULL;
    uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire);
    uint32_t back = (active ^ 1u) & 1u;
    hal_frame_buffer_t *buf = &ctx->swap.buffers[back];
    buf->output_id = output_id;
    buf->op_count = 0;
    buf->glyph_count = 0;
    return buf;
}

void hal_commit_frame(hal_ctx_t *ctx, hal_frame_buffer_t *buf) {
    if (!ctx || !buf) return;
    uint32_t idx = (buf == &ctx->swap.buffers[1]) ? 1u : 0u;
    atomic_store_explicit(&ctx->swap.active_idx, idx, memory_order_release);
    atomic_fetch_add_explicit(&ctx->swap.commit_count, 1, memory_order_release);
}

void hal_surface_configure(hal_ctx_t *ctx, hal_handle_t surface_id,
                           uint32_t width, uint32_t height, uint32_t state_flags) {
    (void)ctx; (void)surface_id; (void)width; (void)height; (void)state_flags;
}

void hal_surface_focus(hal_ctx_t *ctx, hal_handle_t seat_id, hal_handle_t surface_id) {
    (void)ctx; (void)seat_id; (void)surface_id;
}

void hal_surface_close(hal_ctx_t *ctx, hal_handle_t surface_id) {
    (void)ctx; (void)surface_id;
}

void hal_cursor_set_shape(hal_ctx_t *ctx, hal_handle_t seat_id, uint32_t shape) {
    (void)ctx; (void)seat_id; (void)shape;
}

hal_handle_t hal_texture_create(hal_ctx_t *ctx, uint32_t width, uint32_t height, uint32_t format) {
    (void)width; (void)height; (void)format;
    if (!ctx) return HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->producer_lock);
    uint32_t idx = ++ctx->next_texture_idx;
    pthread_mutex_unlock(&ctx->producer_lock);
    return make_handle(1, idx);
}

void hal_texture_upload_region(hal_ctx_t *ctx, hal_handle_t texture_id,
                               uint32_t x, uint32_t y, uint32_t w, uint32_t h,
                               const void *pixels, uint32_t stride) {
    (void)ctx; (void)texture_id; (void)x; (void)y; (void)w; (void)h; (void)pixels; (void)stride;
}

void hal_texture_destroy(hal_ctx_t *ctx, hal_handle_t texture_id) {
    (void)ctx; (void)texture_id;
}

void hal_set_emergency_chord(hal_ctx_t *ctx, uint32_t modifiers, uint32_t keycode) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->producer_lock);
    ctx->emergency_mods = modifiers;
    ctx->emergency_keycode = keycode;
    pthread_mutex_unlock(&ctx->producer_lock);
}

int hal_get_touchpad_tap(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->tap_enabled) : -1;
}

int hal_set_touchpad_tap(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->tap_enabled, enabled != 0);
    return 0;
}

int hal_get_touchpad_natural_scroll(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->natural_scroll_enabled) : -1;
}

int hal_set_touchpad_natural_scroll(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->natural_scroll_enabled, enabled != 0);
    return 0;
}

int hal_get_touchpad_dwt(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->dwt_enabled) : -1;
}

int hal_set_touchpad_dwt(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->dwt_enabled, enabled != 0);
    return 0;
}

double hal_get_pointer_accel_speed(hal_ctx_t *ctx) {
    return ctx ? ((double)atomic_load(&ctx->pointer_accel_micro) / 1000000.0) : 0.0;
}

int hal_set_pointer_accel_speed(hal_ctx_t *ctx, double speed) {
    if (!ctx) return -1;
    if (speed != speed) speed = 0.0;
    if (speed < -1.0) speed = -1.0;
    if (speed > 1.0) speed = 1.0;
    double scaled = speed * 1000000.0;
    int micro = (int)(scaled >= 0.0 ? (scaled + 0.5) : (scaled - 0.5));
    atomic_store(&ctx->pointer_accel_micro, micro);
    return 0;
}

int hal_get_pointer_accel_profile(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->pointer_accel_flat) : -1;
}

int hal_set_pointer_accel_profile(hal_ctx_t *ctx, int flat_p) {
    if (!ctx) return -1;
    atomic_store(&ctx->pointer_accel_flat, flat_p != 0);
    return 0;
}

int hal_get_pointer_left_handed(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->pointer_left_handed) : -1;
}

int hal_set_pointer_left_handed(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->pointer_left_handed, enabled != 0);
    return 0;
}

int hal_get_xwayland_scale(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->xw_native_scale) : -1;
}

int hal_set_xwayland_scale(hal_ctx_t *ctx, int native_p) {
    if (!ctx) return -1;
    atomic_store(&ctx->xw_native_scale, native_p != 0);
    return 0;
}

void hal_set_input_grab(hal_ctx_t *ctx, uint32_t grab_flags) {
    (void)ctx; (void)grab_flags;
}

const char *hal_get_display_name(hal_ctx_t *ctx) {
    (void)ctx;
    return "mock";
}

const char *hal_get_xwayland_display(hal_ctx_t *ctx) {
    (void)ctx;
    return "";
}

int hal_set_xkb_options(hal_ctx_t *ctx, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->producer_lock);
    return 0;
}

int hal_set_xkb_config(hal_ctx_t *ctx, const char *layout,
                       const char *variant, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    snprintf(ctx->xkb_layout, sizeof(ctx->xkb_layout), "%s", layout ? layout : "");
    snprintf(ctx->xkb_variant, sizeof(ctx->xkb_variant), "%s", variant ? variant : "");
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->producer_lock);
    return 0;
}

int hal_set_keyboard_repeat(hal_ctx_t *ctx, int rate_hz, int delay_ms) {
    if (!ctx) return -1;
    if (rate_hz < 5) rate_hz = 5;
    if (rate_hz > 120) rate_hz = 120;
    if (delay_ms < 100) delay_ms = 100;
    if (delay_ms > 1500) delay_ms = 1500;
    atomic_store(&ctx->kb_repeat_rate, rate_hz);
    atomic_store(&ctx->kb_repeat_delay, delay_ms);
    return 0;
}

int hal_get_keyboard_repeat(hal_ctx_t *ctx, int *out_rate_hz, int *out_delay_ms) {
    if (!ctx) return -1;
    if (out_rate_hz) *out_rate_hz = atomic_load(&ctx->kb_repeat_rate);
    if (out_delay_ms) *out_delay_ms = atomic_load(&ctx->kb_repeat_delay);
    return 0;
}

int hal_capture_rgba(hal_ctx_t *ctx, hal_handle_t output_id,
                     uint8_t *out_rgba, uint32_t max_bytes,
                     uint32_t *out_width, uint32_t *out_height) {
    (void)ctx; (void)output_id; (void)out_rgba; (void)max_bytes;
    if (out_width) *out_width = 0;
    if (out_height) *out_height = 0;
    return -1;
}

void hal_inject_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->producer_lock);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_MOTION;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_motion.abs_x = abs_x;
    ev.u.pointer_motion.abs_y = abs_y;
    ring_push_event_locked(ctx, &ev);
    pthread_mutex_unlock(&ctx->producer_lock);
}

void hal_inject_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                               uint32_t modifiers) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->producer_lock);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_BUTTON;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_button.button = button;
    ev.u.pointer_button.state = state;
    ev.u.pointer_button.modifiers = modifiers;
    ring_push_event_locked(ctx, &ev);
    pthread_mutex_unlock(&ctx->producer_lock);
}

void hal_inject_gesture_swipe(hal_ctx_t *ctx, uint32_t phase, uint32_t fingers,
                              float dx, float dy, uint32_t cancelled) {
    if (!ctx || phase > HAL_GESTURE_END) return;
    hal_event_t ev = {.kind = HAL_EV_GESTURE_SWIPE, .target = ctx->primary_seat,
                      .time_ns = monotonic_ns(), .u.gesture = {phase, fingers, !!cancelled, dx, dy, 1, 0}};
    pthread_mutex_lock(&ctx->producer_lock);
    ring_push_event_locked(ctx, &ev);
    pthread_mutex_unlock(&ctx->producer_lock);
}

void hal_inject_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                    uint32_t modifiers, uint32_t state) {
    hal_mock_inject_key(ctx, keycode, keysym, modifiers, state);
}

hal_handle_t hal_mock_inject_surface_map(hal_ctx_t *ctx, const char *app_id,
                                         const char *title, uint32_t w, uint32_t h) {
    if (!ctx) return HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->producer_lock);
    uint32_t idx = ++ctx->next_surface_idx;
    hal_handle_t sid = make_handle(1, idx);

    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    ring_push_string_locked(&ctx->ring, app_id, &app_off, &app_len);
    ring_push_string_locked(&ctx->ring, title, &title_off, &title_len);

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_MAP;
    ev.time_ns = monotonic_ns();
    ev.target = sid;
    ev.u.surface_map.parent = HAL_HANDLE_NULL;
    ev.u.surface_map.kind = HAL_SURFACE_TOPLEVEL;
    ev.u.surface_map.init_w = w;
    ev.u.surface_map.init_h = h;
    ev.u.surface_map.app_id_off = app_off;
    ev.u.surface_map.app_id_len = app_len;
    ev.u.surface_map.title_off = title_off;
    ev.u.surface_map.title_len = title_len;
    ring_push_event_locked(ctx, &ev);
    pthread_mutex_unlock(&ctx->producer_lock);
    return sid;
}

void hal_mock_inject_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                         uint32_t modifiers, uint32_t state) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->producer_lock);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    if (state == HAL_KEY_PRESSED &&
        ctx->emergency_keycode != 0 &&
        keycode == ctx->emergency_keycode &&
        modifiers == ctx->emergency_mods) {
        ev.kind = HAL_EV_EMERGENCY_RESET;
    } else {
        ev.kind = HAL_EV_KEY;
        ev.u.key.keycode = keycode;
        ev.u.key.keysym = keysym;
        ev.u.key.modifiers = modifiers;
        ev.u.key.state = state;
    }
    ring_push_event_locked(ctx, &ev);
    pthread_mutex_unlock(&ctx->producer_lock);
}

uint64_t hal_mock_get_scanout_count(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->swap.scanout_count, memory_order_acquire);
}

uint32_t hal_mock_get_last_op_count(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire);
    return ctx->swap.buffers[active & 1u].op_count;
}

uint64_t hal_get_commit_count(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
}

int hal_clipboard_watch_external(hal_ctx_t *ctx, int enabled) {
    (void)ctx; (void)enabled;
    return -1;
}

int hal_clipboard_take_external(hal_ctx_t *ctx, char *out_buf, uint32_t cap) {
    (void)ctx; (void)out_buf; (void)cap;
    return -1;
}

int hal_clipboard_set_text(hal_ctx_t *ctx, const char *utf8, uint32_t len) {
    if (!ctx || !utf8 || len >= sizeof(ctx->clip_text)) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    uint32_t n = len;
    if (n > 0) memcpy(ctx->clip_text, utf8, n);
    ctx->clip_text[n] = '\0';
    ctx->clip_len = n;
    free(ctx->clip_data);
    ctx->clip_data = NULL;
    ctx->clip_mime[0] = '\0';
    ctx->clip_data_len = 0;
    pthread_mutex_unlock(&ctx->producer_lock);
    return (int)n;
}

int hal_clipboard_get_text(hal_ctx_t *ctx, char *out_buf, uint32_t cap) {
    if (!ctx || !out_buf || cap == 0) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    uint32_t n = ctx->clip_len < (cap - 1u) ? ctx->clip_len : (cap - 1u);
    if (n > 0) memcpy(out_buf, ctx->clip_text, n);
    out_buf[n] = '\0';
    pthread_mutex_unlock(&ctx->producer_lock);
    return (int)n;
}

int hal_clipboard_set_data(hal_ctx_t *ctx, const char *mime_type,
                           const uint8_t *data, uint32_t len) {
    if (!ctx || !mime_type || !mime_type[0] || strlen(mime_type) >= sizeof(ctx->clip_mime) ||
        (!data && len > 0)) return -1;
    const uint32_t max_bytes = 32u * 1024u * 1024u;
    if (len > max_bytes) return -1;
    uint8_t *copy = NULL;
    if (len > 0) {
        copy = malloc(len);
        if (!copy) return -1;
        memcpy(copy, data, len);
    }
    pthread_mutex_lock(&ctx->producer_lock);
    free(ctx->clip_data);
    ctx->clip_text[0] = '\0';
    ctx->clip_len = 0;
    ctx->clip_data = copy;
    ctx->clip_data_len = len;
    snprintf(ctx->clip_mime, sizeof(ctx->clip_mime), "%s", mime_type);
    pthread_mutex_unlock(&ctx->producer_lock);
    return (int)len;
}

int hal_clipboard_get_data(hal_ctx_t *ctx, const char *mime_type,
                           uint8_t *out_buf, uint32_t cap) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->producer_lock);
    if (!ctx->clip_data || ctx->clip_data_len == 0 ||
        (mime_type && mime_type[0] && strcmp(ctx->clip_mime, mime_type) != 0)) {
        pthread_mutex_unlock(&ctx->producer_lock);
        return 0;
    }
    if (!out_buf || cap == 0) {
        uint32_t total = ctx->clip_data_len;
        pthread_mutex_unlock(&ctx->producer_lock);
        return (int)total;
    }
    uint32_t n = ctx->clip_data_len < cap ? ctx->clip_data_len : cap;
    memcpy(out_buf, ctx->clip_data, n);
    pthread_mutex_unlock(&ctx->producer_lock);
    return (int)n;
}

int hal_shader_supported(hal_ctx_t *ctx) {
    (void)ctx;
    return 0;
}

int hal_shader_gles_version(hal_ctx_t *ctx) {
    (void)ctx;
    return 0;
}

hal_handle_t hal_shader_create(hal_ctx_t *ctx, const char *frag_glsl,
                               char *err_buf, uint32_t err_cap) {
    (void)ctx;
    (void)frag_glsl;
    if (err_buf && err_cap > 0) {
        snprintf(err_buf, err_cap, "%s", "Mock backend has no GPU shader pipeline");
    }
    return HAL_HANDLE_NULL;
}

void hal_shader_destroy(hal_ctx_t *ctx, hal_handle_t shader_id) {
    (void)ctx;
    (void)shader_id;
}

hal_handle_t hal_shader_target_create(hal_ctx_t *ctx, uint32_t width, uint32_t height) {
    (void)ctx;
    (void)width;
    (void)height;
    return HAL_HANDLE_NULL;
}

int hal_shader_render(hal_ctx_t *ctx, hal_handle_t shader_id,
                      hal_handle_t target_tex_id,
                      float time_sec, float scale,
                      const hal_shader_uniform_t *uniforms, uint32_t uniform_count) {
    (void)ctx;
    (void)shader_id;
    (void)target_tex_id;
    (void)time_sec;
    (void)scale;
    (void)uniforms;
    (void)uniform_count;
    return -1;
}

hal_handle_t hal_shader_import_dmabuf(hal_ctx_t *ctx, hal_handle_t existing_tex_id,
                                      int dmabuf_fd, uint32_t width, uint32_t height,
                                      uint32_t drm_format, uint32_t stride,
                                      uint32_t offset, uint64_t modifier) {
    (void)ctx;
    (void)existing_tex_id;
    (void)dmabuf_fd;
    (void)width;
    (void)height;
    (void)drm_format;
    (void)stride;
    (void)offset;
    (void)modifier;
    return HAL_HANDLE_NULL;
}

hal_handle_t hal_shader_create_pipeline(hal_ctx_t *ctx,
                                        const char *vert_glsl,
                                        const char *frag_glsl,
                                        char *err_buf, uint32_t err_cap) {
    (void)ctx;
    (void)vert_glsl;
    (void)frag_glsl;
    if (err_buf && err_cap > 0) {
        snprintf(err_buf, err_cap, "%s", "Mock backend has no GPU shader pipeline");
    }
    return HAL_HANDLE_NULL;
}

uint32_t hal_shader_upload_atlas(hal_ctx_t *ctx, uint32_t existing_tex,
                                 uint32_t width, uint32_t height,
                                 const uint8_t *rgba_pixels) {
    (void)ctx;
    (void)existing_tex;
    (void)width;
    (void)height;
    (void)rgba_pixels;
    return 0;
}

int hal_shader_draw_ui_batch(hal_ctx_t *ctx, hal_handle_t pipe_id,
                             hal_handle_t target_tex_id,
                             uint32_t atlas_tex,
                             const float *instances,
                             uint32_t instance_count,
                             uint32_t flags,
                             float cr, float cg, float cb, float ca) {
    (void)ctx;
    (void)pipe_id;
    (void)target_tex_id;
    (void)atlas_tex;
    (void)instances;
    (void)instance_count;
    (void)flags;
    (void)cr;
    (void)cg;
    (void)cb;
    (void)ca;
    return -1;
}

void hal_shader_set_ui_env(hal_ctx_t *ctx, float x, float y, float z, float w) {
    (void)ctx;
    (void)x;
    (void)y;
    (void)z;
    (void)w;
}

void hal_shader_set_ui_ptr(hal_ctx_t *ctx, float style, float radius_px,
                           float intensity, float flags) {
    (void)ctx;
    (void)style;
    (void)radius_px;
    (void)intensity;
    (void)flags;
}

int hal_set_display_filter(hal_ctx_t *ctx, const hal_display_filter_cfg_t *cfg) {
    (void)ctx;
    (void)cfg;
    return -1;
}
