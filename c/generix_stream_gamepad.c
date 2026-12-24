/*
 * c/generix_stream_gamepad.c — Linux evdev gamepad reader & optional /dev/uinput
 * virtual gamepad injector for generix-stream (Milestone 2).
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_stream_gamepad.h"

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <linux/input.h>
#include <linux/uinput.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>

#define MAX_GPAD_DEVS 4u
#define TEST_BIT(bit, arr) (((arr)[(bit) / 8u] >> ((bit) % 8u)) & 1u)

struct gpad_dev {
    int  fd;
    int  min_v[6];
    int  max_v[6];
    kms_k2b_gamepad_t state;
};

struct gx_gpad_reader {
    struct gpad_dev   devs[MAX_GPAD_DEVS];
    uint32_t          count;
    kms_k2b_gamepad_t last_sent;
    bool              has_sent;
};

static int16_t normalize_axis(int val, int min_v, int max_v) {
    if (max_v <= min_v) return 0;
    double norm = ((double)(val - min_v) / (double)(max_v - min_v)) * 2.0 - 1.0;
    if (norm > 1.0) norm = 1.0;
    if (norm < -1.0) norm = -1.0;
    int32_t scaled = (int32_t)(norm * 32767.0);
    if (scaled > -2000 && scaled < 2000) scaled = 0; /* quiet deadzone */
    if (scaled > 32767) scaled = 32767;
    if (scaled < -32767) scaled = -32767;
    return (int16_t)scaled;
}

static bool is_gamepad_fd(int fd) {
    uint8_t ev_bits[(EV_MAX + 7) / 8] = {0};
    uint8_t key_bits[(KEY_MAX + 7) / 8] = {0};
    if (ioctl(fd, EVIOCGBIT(0, sizeof(ev_bits)), ev_bits) < 0) return false;
    if (!TEST_BIT(EV_KEY, ev_bits)) return false;
    if (ioctl(fd, EVIOCGBIT(EV_KEY, sizeof(key_bits)), key_bits) < 0) return false;
    return TEST_BIT(BTN_SOUTH, key_bits) || TEST_BIT(BTN_GAMEPAD, key_bits);
}

static void read_abs_bounds(int fd, int abs_code, int *out_min, int *out_max) {
    struct input_absinfo ai;
    memset(&ai, 0, sizeof(ai));
    if (ioctl(fd, EVIOCGABS(abs_code), &ai) == 0) {
        *out_min = ai.minimum;
        *out_max = ai.maximum;
    } else {
        *out_min = -32768;
        *out_max = 32767;
    }
}

gx_gpad_reader_t *gx_gpad_reader_create(void) {
    gx_gpad_reader_t *r = (gx_gpad_reader_t *)calloc(1, sizeof(*r));
    if (!r) return NULL;
    for (uint32_t i = 0; i < MAX_GPAD_DEVS; i++) r->devs[i].fd = -1;

    DIR *dir = opendir("/dev/input");
    if (!dir) return r;

    struct dirent *de;
    while ((de = readdir(dir)) != NULL && r->count < MAX_GPAD_DEVS) {
        if (strncmp(de->d_name, "event", 5) != 0) continue;
        char path[280];
        snprintf(path, sizeof(path), "/dev/input/%.255s", de->d_name);
        int fd = open(path, O_RDONLY | O_NONBLOCK | O_CLOEXEC);
        if (fd < 0) continue;
        if (!is_gamepad_fd(fd)) {
            close(fd);
            continue;
        }
        struct gpad_dev *d = &r->devs[r->count++];
        d->fd = fd;
        d->state.pad_id = r->count - 1u;
        static const int codes[6] = { ABS_X, ABS_Y, ABS_RX, ABS_RY, ABS_Z, ABS_RZ };
        for (int a = 0; a < 6; a++) {
            read_abs_bounds(fd, codes[a], &d->min_v[a], &d->max_v[a]);
        }
    }
    closedir(dir);
    return r;
}

void gx_gpad_reader_destroy(gx_gpad_reader_t *r) {
    if (!r) return;
    for (uint32_t i = 0; i < r->count; i++) {
        if (r->devs[i].fd >= 0) close(r->devs[i].fd);
    }
    free(r);
}

static uint32_t btn_code_to_bit(uint16_t code) {
    switch (code) {
    case BTN_SOUTH:  return GX_GPAD_BTN_A;
    case BTN_EAST:   return GX_GPAD_BTN_B;
    case BTN_NORTH:  return GX_GPAD_BTN_X;
    case BTN_WEST:   return GX_GPAD_BTN_Y;
    case BTN_TL:     return GX_GPAD_BTN_L1;
    case BTN_TR:     return GX_GPAD_BTN_R1;
    case BTN_SELECT: return GX_GPAD_BTN_SELECT;
    case BTN_START:  return GX_GPAD_BTN_START;
    case BTN_MODE:   return GX_GPAD_BTN_MODE;
    case BTN_THUMBL: return GX_GPAD_BTN_L3;
    case BTN_THUMBR: return GX_GPAD_BTN_R3;
    case BTN_DPAD_UP:    return GX_GPAD_BTN_UP;
    case BTN_DPAD_DOWN:  return GX_GPAD_BTN_DOWN;
    case BTN_DPAD_LEFT:  return GX_GPAD_BTN_LEFT;
    case BTN_DPAD_RIGHT: return GX_GPAD_BTN_RIGHT;
    default: return 0u;
    }
}

bool gx_gpad_reader_poll(gx_gpad_reader_t *r, kms_k2b_gamepad_t *out) {
    if (!r || !out || r->count == 0) return false;

    for (uint32_t i = 0; i < r->count; i++) {
        struct gpad_dev *d = &r->devs[i];
        if (d->fd < 0) continue;
        struct input_event ev;
        for (;;) {
            ssize_t n = read(d->fd, &ev, sizeof(ev));
            if (n != (ssize_t)sizeof(ev)) {
                if (n < 0 && errno == ENODEV) { close(d->fd); d->fd = -1; }
                break;
            }
            if (ev.type == EV_KEY) {
                uint32_t bit = btn_code_to_bit(ev.code);
                if (bit) {
                    if (ev.value) d->state.buttons |= bit;
                    else          d->state.buttons &= ~bit;
                }
            } else if (ev.type == EV_ABS) {
                switch (ev.code) {
                case ABS_X:  d->state.axes[0] = normalize_axis(ev.value, d->min_v[0], d->max_v[0]); break;
                case ABS_Y:  d->state.axes[1] = normalize_axis(ev.value, d->min_v[1], d->max_v[1]); break;
                case ABS_RX: d->state.axes[2] = normalize_axis(ev.value, d->min_v[2], d->max_v[2]); break;
                case ABS_RY: d->state.axes[3] = normalize_axis(ev.value, d->min_v[3], d->max_v[3]); break;
                case ABS_Z:  d->state.axes[4] = normalize_axis(ev.value, d->min_v[4], d->max_v[4]); break;
                case ABS_RZ: d->state.axes[5] = normalize_axis(ev.value, d->min_v[5], d->max_v[5]); break;
                case ABS_HAT0X:
                    d->state.buttons &= ~(GX_GPAD_BTN_LEFT | GX_GPAD_BTN_RIGHT);
                    if (ev.value < 0) d->state.buttons |= GX_GPAD_BTN_LEFT;
                    else if (ev.value > 0) d->state.buttons |= GX_GPAD_BTN_RIGHT;
                    break;
                case ABS_HAT0Y:
                    d->state.buttons &= ~(GX_GPAD_BTN_UP | GX_GPAD_BTN_DOWN);
                    if (ev.value < 0) d->state.buttons |= GX_GPAD_BTN_UP;
                    else if (ev.value > 0) d->state.buttons |= GX_GPAD_BTN_DOWN;
                    break;
                default: break;
                }
            }
        }
    }

    /* Combine pad 0 state (or first alive pad) */
    kms_k2b_gamepad_t cur;
    memset(&cur, 0, sizeof(cur));
    for (uint32_t i = 0; i < r->count; i++) {
        if (r->devs[i].fd >= 0) {
            cur = r->devs[i].state;
            break;
        }
    }

    if (r->has_sent && memcmp(&cur, &r->last_sent, sizeof(cur)) == 0) {
        return false;
    }
    r->last_sent = cur;
    r->has_sent = true;
    *out = cur;
    return true;
}

/* --------------------------------------------------------------------------
 * Optional /dev/uinput Virtual Gamepad Injector (Remote Sender Host)
 * -------------------------------------------------------------------------- */
struct gx_gpad_uinput {
    int               fd;
    kms_k2b_gamepad_t last;
};

gx_gpad_uinput_t *gx_gpad_uinput_create(const char *name) {
    int fd = open("/dev/uinput", O_WRONLY | O_NONBLOCK | O_CLOEXEC);
    if (fd < 0) return NULL;

    ioctl(fd, UI_SET_EVBIT, EV_KEY);
    ioctl(fd, UI_SET_EVBIT, EV_ABS);
    static const int btns[] = {
        BTN_SOUTH, BTN_EAST, BTN_NORTH, BTN_WEST, BTN_TL, BTN_TR,
        BTN_SELECT, BTN_START, BTN_MODE, BTN_THUMBL, BTN_THUMBR,
        BTN_DPAD_UP, BTN_DPAD_DOWN, BTN_DPAD_LEFT, BTN_DPAD_RIGHT
    };
    for (size_t i = 0; i < sizeof(btns) / sizeof(btns[0]); i++) {
        ioctl(fd, UI_SET_KEYBIT, btns[i]);
    }
    static const int axes[6] = { ABS_X, ABS_Y, ABS_RX, ABS_RY, ABS_Z, ABS_RZ };
    for (int a = 0; a < 6; a++) {
        ioctl(fd, UI_SET_ABSBIT, axes[a]);
        struct uinput_abs_setup as;
        memset(&as, 0, sizeof(as));
        as.code = (uint16_t)axes[a];
        as.absinfo.minimum = -32767;
        as.absinfo.maximum = 32767;
        ioctl(fd, UI_ABS_SETUP, &as);
    }

    struct uinput_setup us;
    memset(&us, 0, sizeof(us));
    us.id.bustype = BUS_VIRTUAL;
    us.id.vendor = 0x1D6B;
    us.id.product = 0x4758;
    us.id.version = 1;
    snprintf(us.name, sizeof(us.name), "%.79s",
             (name && name[0]) ? name : "Generix Stream Virtual Gamepad");

    if (ioctl(fd, UI_DEV_SETUP, &us) < 0 || ioctl(fd, UI_DEV_CREATE) < 0) {
        close(fd);
        return NULL;
    }

    gx_gpad_uinput_t *u = (gx_gpad_uinput_t *)calloc(1, sizeof(*u));
    if (!u) { ioctl(fd, UI_DEV_DESTROY); close(fd); return NULL; }
    u->fd = fd;
    return u;
}

void gx_gpad_uinput_destroy(gx_gpad_uinput_t *u) {
    if (!u) return;
    if (u->fd >= 0) {
        ioctl(u->fd, UI_DEV_DESTROY);
        close(u->fd);
    }
    free(u);
}

static void uinput_emit(int fd, uint16_t type, uint16_t code, int32_t val) {
    struct input_event ev;
    memset(&ev, 0, sizeof(ev));
    ev.type = type;
    ev.code = code;
    ev.value = val;
    if (write(fd, &ev, sizeof(ev)) < 0) {}
}

void gx_gpad_uinput_apply(gx_gpad_uinput_t *u, const kms_k2b_gamepad_t *st) {
    if (!u || u->fd < 0 || !st) return;
    static const struct { uint32_t bit; uint16_t code; } map[] = {
        { GX_GPAD_BTN_A, BTN_SOUTH },       { GX_GPAD_BTN_B, BTN_EAST },
        { GX_GPAD_BTN_X, BTN_NORTH },       { GX_GPAD_BTN_Y, BTN_WEST },
        { GX_GPAD_BTN_L1, BTN_TL },         { GX_GPAD_BTN_R1, BTN_TR },
        { GX_GPAD_BTN_SELECT, BTN_SELECT }, { GX_GPAD_BTN_START, BTN_START },
        { GX_GPAD_BTN_MODE, BTN_MODE },     { GX_GPAD_BTN_L3, BTN_THUMBL },
        { GX_GPAD_BTN_R3, BTN_THUMBR },     { GX_GPAD_BTN_UP, BTN_DPAD_UP },
        { GX_GPAD_BTN_DOWN, BTN_DPAD_DOWN },{ GX_GPAD_BTN_LEFT, BTN_DPAD_LEFT },
        { GX_GPAD_BTN_RIGHT, BTN_DPAD_RIGHT },
    };
    for (size_t i = 0; i < sizeof(map) / sizeof(map[0]); i++) {
        uint32_t was = u->last.buttons & map[i].bit;
        uint32_t now = st->buttons & map[i].bit;
        if (was != now) {
            uinput_emit(u->fd, EV_KEY, map[i].code, now ? 1 : 0);
        }
    }
    static const uint16_t axes[6] = { ABS_X, ABS_Y, ABS_RX, ABS_RY, ABS_Z, ABS_RZ };
    for (int a = 0; a < 6; a++) {
        if (u->last.axes[a] != st->axes[a]) {
            uinput_emit(u->fd, EV_ABS, axes[a], st->axes[a]);
        }
    }
    uinput_emit(u->fd, EV_SYN, SYN_REPORT, 0);
    u->last = *st;
}
