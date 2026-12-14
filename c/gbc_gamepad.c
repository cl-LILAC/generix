/*
 * Generix GBC Studio Linux evdev Gamepad Implementation (ABI v1)
 *
 * Compiles cleanly with:
 *   cc -std=c11 -O2 -fPIC -Wall -Wextra -Werror -shared c/gbc_gamepad.c -o build/libgenerix_gamepad.so
 *
 * Zero external library dependencies; uses only POSIX + Linux <linux/input.h>.
 */

#define _POSIX_C_SOURCE 200809L

#include "gbc_gamepad.h"

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <linux/input.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>

#define GX_BITS_PER_LONG (sizeof(unsigned long) * 8u)
#define GX_NLONGS(nbits) (((nbits) + GX_BITS_PER_LONG - 1u) / GX_BITS_PER_LONG)
#define GX_PAD_NAME_CAP  128u
#define GX_PAD_DEADZONE_PCT 35

typedef struct gx_pad_axis {
    bool    present;
    int32_t min_val;
    int32_t max_val;
    int32_t center;
    int32_t threshold;
    int32_t value;
} gx_pad_axis_t;

typedef struct gx_pad_device {
    int           fd;
    int           event_num;
    char          name[GX_PAD_NAME_CAP];
    gx_pad_axis_t abs_x;
    gx_pad_axis_t abs_y;
    uint8_t       dpad_btn_mask;
    uint8_t       hat_mask;
    uint8_t       stick_mask;
    uint8_t       face_mask;
    uint32_t      extra_mask;
} gx_pad_device_t;

struct gx_pad_ctx {
    gx_pad_device_t devices[GX_PAD_MAX_DEVICES];
    uint32_t        device_count;
};

static bool gx_test_bit(const unsigned long *bits, size_t nbits, unsigned int bit) {
    if (bit >= nbits) {
        return false;
    }
    return (bits[bit / GX_BITS_PER_LONG] & (1UL << (bit % GX_BITS_PER_LONG))) != 0UL;
}

static bool gx_parse_event_num(const char *dname, int *out_num) {
    if (strncmp(dname, "event", 5) != 0 || dname[5] == '\0') {
        return false;
    }
    int val = 0;
    for (const char *p = dname + 5; *p != '\0'; ++p) {
        if (*p < '0' || *p > '9') {
            return false;
        }
        if (val > 100000) {
            return false;
        }
        val = val * 10 + (*p - '0');
    }
    *out_num = val;
    return true;
}

static bool gx_is_gamepad_fd(int fd) {
    unsigned long ev_bits[GX_NLONGS((size_t)EV_MAX + 1u)];
    unsigned long key_bits[GX_NLONGS((size_t)KEY_MAX + 1u)];
    unsigned long abs_bits[GX_NLONGS((size_t)ABS_MAX + 1u)];

    memset(ev_bits, 0, sizeof(ev_bits));
    memset(key_bits, 0, sizeof(key_bits));
    memset(abs_bits, 0, sizeof(abs_bits));

    if (ioctl(fd, EVIOCGBIT(0, sizeof(ev_bits)), ev_bits) < 0) {
        return false;
    }
    if (!gx_test_bit(ev_bits, (size_t)EV_MAX + 1u, EV_KEY)) {
        return false;
    }
    if (ioctl(fd, EVIOCGBIT(EV_KEY, sizeof(key_bits)), key_bits) < 0) {
        return false;
    }

    bool has_abs = false;
    if (gx_test_bit(ev_bits, (size_t)EV_MAX + 1u, EV_ABS)) {
        if (ioctl(fd, EVIOCGBIT(EV_ABS, sizeof(abs_bits)), abs_bits) >= 0) {
            has_abs = true;
        }
    }

    if (gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_SOUTH) ||
        gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_GAMEPAD) ||
        gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_JOYSTICK)) {
        return true;
    }

#ifdef BTN_DPAD_UP
    if (gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_DPAD_UP) &&
        gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_DPAD_DOWN)) {
        return true;
    }
#endif

    if (has_abs &&
        gx_test_bit(abs_bits, (size_t)ABS_MAX + 1u, ABS_HAT0X) &&
        gx_test_bit(abs_bits, (size_t)ABS_MAX + 1u, ABS_HAT0Y) &&
        (gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_EAST) ||
         gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_START) ||
         gx_test_bit(key_bits, (size_t)KEY_MAX + 1u, BTN_SELECT))) {
        return true;
    }

    return false;
}

static void gx_init_axis(int fd, unsigned int code, gx_pad_axis_t *ax) {
    struct input_absinfo info;
    memset(ax, 0, sizeof(*ax));
    memset(&info, 0, sizeof(info));

    if (ioctl(fd, EVIOCGABS(code), &info) >= 0 && info.maximum > info.minimum) {
        int64_t lo = (int64_t)info.minimum;
        int64_t hi = (int64_t)info.maximum;
        int64_t half_range = (hi - lo) / 2;
        int64_t thresh = (half_range * GX_PAD_DEADZONE_PCT) / 100;
        if (thresh < 1) {
            thresh = 1;
        }
        ax->present   = true;
        ax->min_val   = info.minimum;
        ax->max_val   = info.maximum;
        ax->center    = (int32_t)((lo + hi) / 2);
        ax->threshold = (int32_t)thresh;
        ax->value     = info.value;
    }
}

static void gx_update_stick_mask(gx_pad_device_t *dev) {
    uint8_t mask = 0u;
    if (dev->abs_x.present) {
        int64_t dx = (int64_t)dev->abs_x.value - (int64_t)dev->abs_x.center;
        if (dx > (int64_t)dev->abs_x.threshold) {
            mask |= (uint8_t)GX_PAD_GBC_RIGHT;
        } else if (dx < -(int64_t)dev->abs_x.threshold) {
            mask |= (uint8_t)GX_PAD_GBC_LEFT;
        }
    }
    if (dev->abs_y.present) {
        int64_t dy = (int64_t)dev->abs_y.value - (int64_t)dev->abs_y.center;
        if (dy > (int64_t)dev->abs_y.threshold) {
            mask |= (uint8_t)GX_PAD_GBC_DOWN;
        } else if (dy < -(int64_t)dev->abs_y.threshold) {
            mask |= (uint8_t)GX_PAD_GBC_UP;
        }
    }
    dev->stick_mask = mask;
}

static void gx_apply_key_state(gx_pad_device_t *dev, uint16_t code, bool pressed) {
    switch (code) {
        case BTN_SOUTH:
            if (pressed) {
                dev->face_mask |= (uint8_t)GX_PAD_GBC_A;
            } else {
                dev->face_mask &= (uint8_t)~GX_PAD_GBC_A;
            }
            break;
        case BTN_EAST:
            if (pressed) {
                dev->face_mask |= (uint8_t)GX_PAD_GBC_B;
            } else {
                dev->face_mask &= (uint8_t)~GX_PAD_GBC_B;
            }
            break;
        case BTN_SELECT:
            if (pressed) {
                dev->face_mask |= (uint8_t)GX_PAD_GBC_SELECT;
            } else {
                dev->face_mask &= (uint8_t)~GX_PAD_GBC_SELECT;
            }
            break;
        case BTN_START:
            if (pressed) {
                dev->face_mask |= (uint8_t)GX_PAD_GBC_START;
            } else {
                dev->face_mask &= (uint8_t)~GX_PAD_GBC_START;
            }
            break;
#ifdef BTN_DPAD_RIGHT
        case BTN_DPAD_RIGHT:
            if (pressed) {
                dev->dpad_btn_mask |= (uint8_t)GX_PAD_GBC_RIGHT;
            } else {
                dev->dpad_btn_mask &= (uint8_t)~GX_PAD_GBC_RIGHT;
            }
            break;
#endif
#ifdef BTN_DPAD_LEFT
        case BTN_DPAD_LEFT:
            if (pressed) {
                dev->dpad_btn_mask |= (uint8_t)GX_PAD_GBC_LEFT;
            } else {
                dev->dpad_btn_mask &= (uint8_t)~GX_PAD_GBC_LEFT;
            }
            break;
#endif
#ifdef BTN_DPAD_UP
        case BTN_DPAD_UP:
            if (pressed) {
                dev->dpad_btn_mask |= (uint8_t)GX_PAD_GBC_UP;
            } else {
                dev->dpad_btn_mask &= (uint8_t)~GX_PAD_GBC_UP;
            }
            break;
#endif
#ifdef BTN_DPAD_DOWN
        case BTN_DPAD_DOWN:
            if (pressed) {
                dev->dpad_btn_mask |= (uint8_t)GX_PAD_GBC_DOWN;
            } else {
                dev->dpad_btn_mask &= (uint8_t)~GX_PAD_GBC_DOWN;
            }
            break;
#endif
        case BTN_TL:
            if (pressed) {
                dev->extra_mask |= (uint32_t)GX_PAD_EXTRA_REWIND;
            } else {
                dev->extra_mask &= ~(uint32_t)GX_PAD_EXTRA_REWIND;
            }
            break;
        case BTN_TR:
            if (pressed) {
                dev->extra_mask |= (uint32_t)GX_PAD_EXTRA_FAST_FORWARD;
            } else {
                dev->extra_mask &= ~(uint32_t)GX_PAD_EXTRA_FAST_FORWARD;
            }
            break;
        default:
            break;
    }
}

static void gx_apply_abs_event(gx_pad_device_t *dev, uint16_t code, int32_t value) {
    switch (code) {
        case ABS_HAT0X:
            dev->hat_mask &= (uint8_t)~(GX_PAD_GBC_LEFT | GX_PAD_GBC_RIGHT);
            if (value < 0) {
                dev->hat_mask |= (uint8_t)GX_PAD_GBC_LEFT;
            } else if (value > 0) {
                dev->hat_mask |= (uint8_t)GX_PAD_GBC_RIGHT;
            }
            break;
        case ABS_HAT0Y:
            dev->hat_mask &= (uint8_t)~(GX_PAD_GBC_UP | GX_PAD_GBC_DOWN);
            if (value < 0) {
                dev->hat_mask |= (uint8_t)GX_PAD_GBC_UP;
            } else if (value > 0) {
                dev->hat_mask |= (uint8_t)GX_PAD_GBC_DOWN;
            }
            break;
        case ABS_X:
            if (dev->abs_x.present) {
                dev->abs_x.value = value;
                gx_update_stick_mask(dev);
            }
            break;
        case ABS_Y:
            if (dev->abs_y.present) {
                dev->abs_y.value = value;
                gx_update_stick_mask(dev);
            }
            break;
        default:
            break;
    }
}

static void gx_seed_initial_state(gx_pad_device_t *dev) {
    struct input_absinfo info;
    memset(&info, 0, sizeof(info));
    if (ioctl(dev->fd, EVIOCGABS(ABS_HAT0X), &info) >= 0) {
        gx_apply_abs_event(dev, ABS_HAT0X, info.value);
    }
    memset(&info, 0, sizeof(info));
    if (ioctl(dev->fd, EVIOCGABS(ABS_HAT0Y), &info) >= 0) {
        gx_apply_abs_event(dev, ABS_HAT0Y, info.value);
    }
    gx_update_stick_mask(dev);

    unsigned long key_state[GX_NLONGS((size_t)KEY_MAX + 1u)];
    memset(key_state, 0, sizeof(key_state));
    if (ioctl(dev->fd, EVIOCGKEY(sizeof(key_state)), key_state) >= 0) {
        static const uint16_t tracked_keys[] = {
            BTN_SOUTH, BTN_EAST, BTN_SELECT, BTN_START,
            BTN_TL, BTN_TR
#ifdef BTN_DPAD_UP
            , BTN_DPAD_UP, BTN_DPAD_DOWN, BTN_DPAD_LEFT, BTN_DPAD_RIGHT
#endif
        };
        for (size_t i = 0; i < sizeof(tracked_keys) / sizeof(tracked_keys[0]); ++i) {
            uint16_t code = tracked_keys[i];
            if (gx_test_bit(key_state, (size_t)KEY_MAX + 1u, code)) {
                gx_apply_key_state(dev, code, true);
            }
        }
    }
}

static void gx_close_all_devices(gx_pad_ctx_t *ctx) {
    for (uint32_t i = 0; i < ctx->device_count; ++i) {
        if (ctx->devices[i].fd >= 0) {
            close(ctx->devices[i].fd);
            ctx->devices[i].fd = -1;
        }
    }
    ctx->device_count = 0;
}

static void gx_remove_device_at(gx_pad_ctx_t *ctx, uint32_t idx) {
    if (idx >= ctx->device_count) {
        return;
    }
    if (ctx->devices[idx].fd >= 0) {
        close(ctx->devices[idx].fd);
    }
    for (uint32_t j = idx + 1u; j < ctx->device_count; ++j) {
        ctx->devices[j - 1u] = ctx->devices[j];
    }
    ctx->device_count--;
    ctx->devices[ctx->device_count].fd = -1;
}

static void gx_drain_all_devices(gx_pad_ctx_t *ctx) {
    struct input_event evs[32];
    uint32_t i = 0;

    while (i < ctx->device_count) {
        gx_pad_device_t *dev = &ctx->devices[i];
        bool disconnected = false;

        for (;;) {
            ssize_t n = read(dev->fd, evs, sizeof(evs));
            if (n > 0) {
                size_t count = (size_t)n / sizeof(struct input_event);
                for (size_t k = 0; k < count; ++k) {
                    if (evs[k].type == EV_KEY) {
                        gx_apply_key_state(dev, evs[k].code, evs[k].value != 0);
                    } else if (evs[k].type == EV_ABS) {
                        gx_apply_abs_event(dev, evs[k].code, evs[k].value);
                    }
                }
                if (count < 32u) {
                    break;
                }
            } else if (n == 0) {
                break;
            } else {
                int err = errno;
                if (err == EAGAIN || err == EWOULDBLOCK) {
                    break;
                }
                if (err == EINTR) {
                    continue;
                }
                /* ENODEV / EBADF / EIO: controller hot-unplugged */
                disconnected = true;
                break;
            }
        }

        if (disconnected) {
            gx_remove_device_at(ctx, i);
        } else {
            ++i;
        }
    }
}

uint32_t gx_pad_abi_version(void) {
    return GX_PAD_ABI_VERSION;
}

gx_pad_ctx_t *gx_pad_create(void) {
    gx_pad_ctx_t *ctx = (gx_pad_ctx_t *)calloc(1u, sizeof(gx_pad_ctx_t));
    if (!ctx) {
        return NULL;
    }
    for (uint32_t i = 0; i < GX_PAD_MAX_DEVICES; ++i) {
        ctx->devices[i].fd = -1;
    }
    (void)gx_pad_rescan(ctx);
    return ctx;
}

void gx_pad_destroy(gx_pad_ctx_t *ctx) {
    if (!ctx) {
        return;
    }
    gx_close_all_devices(ctx);
    free(ctx);
}

int32_t gx_pad_rescan(gx_pad_ctx_t *ctx) {
    if (!ctx) {
        return -1;
    }
    gx_close_all_devices(ctx);

    DIR *dir = opendir("/dev/input");
    if (!dir) {
        return 0;
    }

    struct dirent *ent;
    while ((ent = readdir(dir)) != NULL && ctx->device_count < GX_PAD_MAX_DEVICES) {
        int ev_num = -1;
        if (!gx_parse_event_num(ent->d_name, &ev_num)) {
            continue;
        }

        char path[320];
        int plen = snprintf(path, sizeof(path), "/dev/input/%s", ent->d_name);
        if (plen < 0 || (size_t)plen >= sizeof(path)) {
            continue;
        }

        int fd = open(path, O_RDONLY | O_NONBLOCK | O_CLOEXEC);
        if (fd < 0) {
            continue;
        }

        if (!gx_is_gamepad_fd(fd)) {
            close(fd);
            continue;
        }

        gx_pad_device_t dev;
        memset(&dev, 0, sizeof(dev));
        dev.fd = fd;
        dev.event_num = ev_num;

        if (ioctl(fd, EVIOCGNAME(sizeof(dev.name) - 1u), dev.name) < 0 || dev.name[0] == '\0') {
            (void)snprintf(dev.name, sizeof(dev.name), "Linux Gamepad (event%d)", ev_num);
        }
        dev.name[sizeof(dev.name) - 1u] = '\0';

        gx_init_axis(fd, ABS_X, &dev.abs_x);
        gx_init_axis(fd, ABS_Y, &dev.abs_y);
        gx_seed_initial_state(&dev);

        /* Insert sorted by event_num for deterministic device indexing */
        uint32_t pos = ctx->device_count;
        while (pos > 0 && ctx->devices[pos - 1u].event_num > ev_num) {
            ctx->devices[pos] = ctx->devices[pos - 1u];
            --pos;
        }
        ctx->devices[pos] = dev;
        ctx->device_count++;
    }

    closedir(dir);
    return (int32_t)ctx->device_count;
}

uint32_t gx_pad_device_count(gx_pad_ctx_t *ctx) {
    if (!ctx) {
        return 0u;
    }
    return ctx->device_count;
}

int32_t gx_pad_device_name(gx_pad_ctx_t *ctx, uint32_t idx, char *out, size_t cap) {
    if (!ctx || !out || cap == 0u || idx >= ctx->device_count) {
        return -1;
    }
    const char *src = ctx->devices[idx].name;
    size_t slen = strlen(src);
    size_t copy_len = (slen < cap - 1u) ? slen : (cap - 1u);
    if (copy_len > 0u) {
        memcpy(out, src, copy_len);
    }
    out[copy_len] = '\0';
    return (int32_t)copy_len;
}

uint8_t gx_pad_poll_gbc_mask(gx_pad_ctx_t *ctx) {
    if (!ctx) {
        return 0u;
    }
    gx_drain_all_devices(ctx);
    uint8_t combined = 0u;
    for (uint32_t i = 0; i < ctx->device_count; ++i) {
        const gx_pad_device_t *dev = &ctx->devices[i];
        combined |= (uint8_t)(dev->dpad_btn_mask | dev->hat_mask |
                              dev->stick_mask | dev->face_mask);
    }
    return combined;
}

uint32_t gx_pad_poll_extra_mask(gx_pad_ctx_t *ctx) {
    if (!ctx) {
        return 0u;
    }
    gx_drain_all_devices(ctx);
    uint32_t combined = 0u;
    for (uint32_t i = 0; i < ctx->device_count; ++i) {
        combined |= ctx->devices[i].extra_mask;
    }
    return combined;
}
