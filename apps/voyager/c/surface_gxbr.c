/*
 * surface_gxbr.c — Direct zero-Wayland WPEPlatform -> GXBR v2 surface adapter.
 *
 * Uses WPEPlatform's WPEDisplayHeadless (which handles DRM/GBM/EGL/DMA-BUF/SHM
 * negotiation cleanly inside WebKit) and streams each tab's rendered WPEBuffer
 * directly into libhal_kms.so's AF_UNIX SOCK_SEQPACKET GXBR socket:
 *   - Fast path: WPEBufferDMABuf -> KMS_B2K_SURFACE_COMMIT_DMABUF (zero-copy SCM_RIGHTS)
 *   - Fallback:  WPEBufferSHM    -> persistent memfd + KMS_B2K_SURFACE_COMMIT_SHM
 * And translates incoming KMS_K2B_* events (keys, pointer, scroll, configure,
 * focus, clipboard) directly into WPEView / WPEClipboard.
 *
 * ZERO Wayland / ZERO wlroots linkage.
 */

#include "voyager_wpe.h"
#include "../../../c/hal_kms_bridge_proto.h"

#include <errno.h>
#include <fcntl.h>
#include <glib-unix.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>
#include <wpe/headless/wpe-headless.h>

static uint32_t monotonic_ms(void) {
    return (uint32_t)(g_get_monotonic_time() / 1000);
}

static WPEModifiers hal_mods_to_wpe(uint32_t m) {
    WPEModifiers out = 0;
    if (m & 0x01u) out |= WPE_MODIFIER_KEYBOARD_SHIFT;
    if (m & 0x02u) out |= WPE_MODIFIER_KEYBOARD_CAPS_LOCK;
    if (m & 0x04u) out |= WPE_MODIFIER_KEYBOARD_CONTROL;
    if (m & 0x08u) out |= WPE_MODIFIER_KEYBOARD_ALT;
    if (m & 0x40u) out |= WPE_MODIFIER_KEYBOARD_META;
    return out;
}

static guint evdev_button_to_wpe(uint32_t btn) {
    switch (btn) {
        case 272: return WPE_BUTTON_PRIMARY;
        case 273: return WPE_BUTTON_SECONDARY;
        case 274: return WPE_BUTTON_MIDDLE;
        default:  return btn;
    }
}

static void tab_release_shm(VoyagerTab *tab) {
    if (tab->shm_map && tab->shm_size > 0) {
        munmap(tab->shm_map, tab->shm_size);
    }
    if (tab->shm_fd >= 0) {
        close(tab->shm_fd);
    }
    tab->shm_map = NULL;
    tab->shm_fd = -1;
    tab->shm_size = 0;
    tab->shm_w = 0;
    tab->shm_h = 0;
    tab->shm_stride = 0;
    tab->shm_has_frame = FALSE;
}

static gboolean tab_ensure_shm(VoyagerTab *tab, uint32_t w, uint32_t h, uint32_t stride,
                               gboolean *out_fresh_fd) {
    *out_fresh_fd = FALSE;
    size_t need = (size_t)stride * (size_t)h;
    if (need == 0) return FALSE;
    if (tab->shm_fd >= 0 && tab->shm_map && tab->shm_size >= need &&
        tab->shm_w == w && tab->shm_h == h && tab->shm_stride == stride) {
        return TRUE;
    }
    tab_release_shm(tab);
    int fd = memfd_create("voyager-tab-shm", MFD_CLOEXEC);
    if (fd < 0) return FALSE;
    if (ftruncate(fd, (off_t)need) < 0) {
        close(fd);
        return FALSE;
    }
    void *ptr = mmap(NULL, need, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (ptr == MAP_FAILED) {
        close(fd);
        return FALSE;
    }
    tab->shm_fd = fd;
    tab->shm_map = (uint8_t *)ptr;
    tab->shm_size = need;
    tab->shm_w = w;
    tab->shm_h = h;
    tab->shm_stride = stride;
    *out_fresh_fd = TRUE;
    return TRUE;
}

static void gxbr_commit_pixels(VoyagerTab *tab, int w, int h,
                               const uint8_t *src, size_t data_len, uint32_t stride) {
    if (!src || data_len == 0 || stride == 0 || w <= 0 || h <= 0) return;
    gboolean fresh_fd = FALSE;
    if (!tab_ensure_shm(tab, (uint32_t)w, (uint32_t)h, stride, &fresh_fd)) return;

    uint32_t rows = (uint32_t)h;
    size_t avail_rows = data_len / (size_t)stride;
    if (avail_rows < rows) rows = (uint32_t)avail_rows;
    if (rows == 0) return;

    uint32_t y_min = 0;
    uint32_t y_max = rows - 1u;

    if (!fresh_fd && tab->shm_has_frame) {
        /* Scan top & bottom for dirty rows so static/cursor-blink repaints avoid
         * full 8.3 MB memcpys and full-screen GPU uploads on MNT Reform etnaviv. */
        uint32_t top = 0;
        while (top < rows &&
               memcmp(tab->shm_map + (size_t)top * stride,
                      src + (size_t)top * stride, stride) == 0) {
            top++;
        }
        if (top == rows) {
            /* Byte-identical frame: skip copy and skip compositor upload! */
            return;
        }
        uint32_t bot = rows - 1u;
        while (bot > top &&
               memcmp(tab->shm_map + (size_t)bot * stride,
                      src + (size_t)bot * stride, stride) == 0) {
            bot--;
        }
        y_min = top;
        y_max = bot;
    }

    size_t copy_off = (size_t)y_min * (size_t)stride;
    size_t copy_len = (size_t)(y_max - y_min + 1u) * (size_t)stride;
    if (copy_off + copy_len > tab->shm_size) copy_len = tab->shm_size - copy_off;
    memcpy(tab->shm_map + copy_off, src + copy_off, copy_len);
    tab->shm_has_frame = TRUE;

    kms_b2k_commit_shm_t msg;
    memset(&msg, 0, sizeof(msg));
    msg.width = (uint32_t)w;
    msg.height = (uint32_t)h;
    msg.stride = stride;
    msg.format = KMS_BRIDGE_SHM_XRGB8888;
    msg.shm_size = (uint32_t)tab->shm_size;
    msg.has_fd = fresh_fd ? 1u : 0u;
    msg.damage_x = 0;
    msg.damage_y = y_min;
    msg.damage_w = (uint32_t)w;
    msg.damage_h = y_max - y_min + 1u;
    msg.logical_w = (uint32_t)tab->width;
    msg.logical_h = (uint32_t)tab->height;
    kms_bridge_send_msg(tab->daemon->gxbr_fd, KMS_B2K_SURFACE_COMMIT_SHM,
                        tab->id, &msg, sizeof(msg),
                        fresh_fd ? tab->shm_fd : -1);
}

static void on_gxbr_buffer_rendered(WPEView *view, WPEBuffer *buffer, gpointer user_data) {
    (void)view;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (!tab || !tab->daemon || tab->daemon->gxbr_fd < 0 || !tab->gxbr_mapped || !tab->visible) {
        return;
    }

    int w = wpe_buffer_get_width(buffer);
    int h = wpe_buffer_get_height(buffer);
    if (w <= 0 || h <= 0) return;

    gboolean use_shm = tab->daemon->force_shm || (getenv("VOYAGER_GXBR_SHM") != NULL);

    if (!use_shm && WPE_IS_BUFFER_DMA_BUF(buffer)) {
        WPEBufferDMABuf *db = WPE_BUFFER_DMA_BUF(buffer);
        uint32_t n_planes = wpe_buffer_dma_buf_get_n_planes(db);
        if (n_planes == 0) return;
        if (n_planes > KMS_BRIDGE_MAX_FDS) n_planes = KMS_BRIDGE_MAX_FDS;
        if (getenv("VOYAGER_DEBUG")) {
            fprintf(stderr, "voyager-gxbr: dmabuf tab=%u %dx%d fmt=0x%x planes=%u stride0=%u mod=0x%llx\n",
                    tab->id, w, h, wpe_buffer_dma_buf_get_format(db), n_planes,
                    wpe_buffer_dma_buf_get_stride(db, 0),
                    (unsigned long long)wpe_buffer_dma_buf_get_modifier(db));
        }

        int fds[KMS_BRIDGE_MAX_FDS];
        kms_b2k_commit_dmabuf_t msg;
        memset(&msg, 0, sizeof(msg));
        msg.width = (uint32_t)w;
        msg.height = (uint32_t)h;
        msg.drm_format = wpe_buffer_dma_buf_get_format(db);
        msg.stride = wpe_buffer_dma_buf_get_stride(db, 0);
        msg.offset = wpe_buffer_dma_buf_get_offset(db, 0);
        msg.modifier = wpe_buffer_dma_buf_get_modifier(db);
        msg.damage_x = 0;
        msg.damage_y = 0;
        msg.damage_w = (uint32_t)w;
        msg.damage_h = (uint32_t)h;
        msg.logical_w = (uint32_t)tab->width;
        msg.logical_h = (uint32_t)tab->height;
        msg.n_planes = n_planes;
        for (uint32_t p = 0; p < n_planes; p++) {
            fds[p] = wpe_buffer_dma_buf_get_fd(db, p);
            msg.strides[p] = wpe_buffer_dma_buf_get_stride(db, p);
            msg.offsets[p] = wpe_buffer_dma_buf_get_offset(db, p);
        }
        kms_bridge_send_msg_fds(tab->daemon->gxbr_fd, KMS_B2K_SURFACE_COMMIT_DMABUF,
                                tab->id, &msg, sizeof(msg), fds, (int)n_planes);
    } else if (WPE_IS_BUFFER_SHM(buffer)) {
        WPEBufferSHM *shm = WPE_BUFFER_SHM(buffer);
        GBytes *bytes = wpe_buffer_shm_get_data(shm);
        uint32_t stride = wpe_buffer_shm_get_stride(shm);
        if (!bytes || stride == 0) return;
        gsize data_len = 0;
        const uint8_t *src = (const uint8_t *)g_bytes_get_data(bytes, &data_len);
        gxbr_commit_pixels(tab, w, h, src, (size_t)data_len, stride);
    } else {
        /* Explicit SHM mode or non-SHM fallback: linearize via WPEBuffer pixel import.
         * IMPORTANT: wpe_buffer_import_to_pixels() is (transfer none) — the returned
         * GBytes is owned/cached by the WPEBuffer itself (never call g_bytes_unref!). */
        GError *perr = NULL;
        GBytes *bytes = wpe_buffer_import_to_pixels(buffer, &perr);
        if (bytes) {
            gsize data_len = 0;
            const uint8_t *src = (const uint8_t *)g_bytes_get_data(bytes, &data_len);
            gsize row_bytes = (gsize)w * 4u;
            uint32_t stride = (data_len >= row_bytes * (gsize)h)
                ? (uint32_t)row_bytes
                : ((h > 0) ? (uint32_t)(data_len / (gsize)h) : (uint32_t)row_bytes);
            gxbr_commit_pixels(tab, w, h, src, (size_t)data_len, stride);
        }
        g_clear_error(&perr);
    }
}

static void gxbr_apply_size(VoyagerTab *tab) {
    if (!tab || !tab->wpe_view) return;
    int lw = (tab->width >= 32) ? tab->width : 1020;
    int lh = (tab->height >= 32) ? tab->height : 607;
    WPEToplevel *tl = wpe_view_get_toplevel(tab->wpe_view);
    if (tl) {
        wpe_toplevel_resize(tl, lw, lh);
    }
    wpe_view_resized(tab->wpe_view, lw, lh);
}

static void on_wpe_clipboard_changed(WPEClipboard *cb, GParamSpec *pspec, gpointer user_data) {
    (void)pspec;
    VoyagerDaemon *d = (VoyagerDaemon *)user_data;
    if (!d || d->gxbr_fd < 0 || d->syncing_clipboard_from_host || !cb) return;
    gsize sz = 0;
    char *txt = wpe_clipboard_read_text(cb, "text/plain;charset=utf-8", &sz);
    if (!txt) txt = wpe_clipboard_read_text(cb, "text/plain", &sz);
    if (txt && sz > 0) {
        if (sz > KMS_BRIDGE_MAX_CLIP) sz = KMS_BRIDGE_MAX_CLIP;
        kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_CLIPBOARD_TEXT, 0, txt, (uint32_t)sz, -1);
    }
    g_free(txt);
}

static void gxbr_handle_k2b(VoyagerDaemon *d, const kms_bridge_hdr_t *hdr,
                            const uint8_t *payload, uint32_t len) {
    if (hdr->kind == KMS_K2B_CLIPBOARD_TEXT) {
        if (len > 0 && d->display) {
            char *txt = g_strndup((const char *)payload, len);
            WPEClipboard *cb = wpe_display_get_clipboard(d->display);
            if (cb) {
                d->syncing_clipboard_from_host = TRUE;
                WPEClipboardContent *c = wpe_clipboard_content_new();
                wpe_clipboard_content_set_text(c, txt);
                wpe_clipboard_set_content(cb, c);
                wpe_clipboard_content_unref(c);
                d->syncing_clipboard_from_host = FALSE;
            }
            g_free(txt);
        }
        return;
    }

    if (hdr->kind == KMS_K2B_SURFACE_FOCUS) {
        if (len >= sizeof(uint32_t)) {
            VoyagerTab *ftab = voyager_engine_find_tab(d, hdr->bridge_id);
            if (ftab && ftab->wpe_view) {
                uint32_t focused = 0;
                memcpy(&focused, payload, sizeof(uint32_t));
                if (focused) wpe_view_focus_in(ftab->wpe_view);
                else wpe_view_focus_out(ftab->wpe_view);
            }
        } else if (d->tabs) {
            /* hal_kms_bridge.c sends 0-byte KMS_K2B_SURFACE_FOCUS with bridge_id=target (or 0 to unfocus all). */
            GHashTableIter iter;
            gpointer k, v;
            g_hash_table_iter_init(&iter, d->tabs);
            while (g_hash_table_iter_next(&iter, &k, &v)) {
                VoyagerTab *t = (VoyagerTab *)v;
                if (!t || !t->wpe_view) continue;
                if (hdr->bridge_id != 0 && t->id == hdr->bridge_id) {
                    wpe_view_focus_in(t->wpe_view);
                } else {
                    wpe_view_focus_out(t->wpe_view);
                }
            }
        }
        return;
    }

    VoyagerTab *tab = voyager_engine_find_tab(d, hdr->bridge_id);
    if (!tab || !tab->wpe_view) return;

    switch (hdr->kind) {
        case KMS_K2B_SURFACE_CONFIGURE:
            /* Embedded Voyager viewports are sized authoritatively by Lisp via :tab-resize,
             * not by top-level WM configure broadcasts. */
            break;
        case KMS_K2B_INPUT_POINTER_MOTION:
            if (len >= sizeof(kms_k2b_pointer_motion_t)) {
                const kms_k2b_pointer_motion_t *pm = (const kms_k2b_pointer_motion_t *)payload;
                double dx = (double)pm->sx - tab->last_px;
                double dy = (double)pm->sy - tab->last_py;
                tab->last_px = (double)pm->sx;
                tab->last_py = (double)pm->sy;
                WPEEvent *ev = wpe_event_pointer_move_new(
                    WPE_EVENT_POINTER_MOVE, tab->wpe_view, WPE_INPUT_SOURCE_MOUSE,
                    monotonic_ms(), tab->last_mods, tab->last_px, tab->last_py, dx, dy);
                if (ev) {
                    wpe_view_event(tab->wpe_view, ev);
                    wpe_event_unref(ev);
                }
            }
            break;
        case KMS_K2B_INPUT_POINTER_BUTTON:
            if (len >= sizeof(kms_k2b_pointer_button_t)) {
                const kms_k2b_pointer_button_t *pb = (const kms_k2b_pointer_button_t *)payload;
                if (pb->state) wpe_view_focus_in(tab->wpe_view);
                /* Middle-click on a hovered http(s) link opens it in a single background tab. */
                if (pb->button == 274u && pb->state == 0u &&
                    tab->last_hover_url && tab->last_hover_url[0]) {
                    voyager_engine_open_background(d, tab->id, tab->last_hover_url);
                    break;
                }
                WPEEventType et = pb->state ? WPE_EVENT_POINTER_DOWN : WPE_EVENT_POINTER_UP;
                guint btn = evdev_button_to_wpe(pb->button);
                WPEModifiers wmods = hal_mods_to_wpe(pb->modifiers);
                tab->last_mods = wmods;
                uint32_t ts = monotonic_ms();
                guint count = pb->state
                    ? wpe_view_compute_press_count(tab->wpe_view, tab->last_px, tab->last_py, btn, ts)
                    : 0;
                WPEEvent *ev = wpe_event_pointer_button_new(
                    et, tab->wpe_view, WPE_INPUT_SOURCE_MOUSE,
                    ts, wmods, btn,
                    tab->last_px, tab->last_py, count);
                if (ev) {
                    wpe_view_event(tab->wpe_view, ev);
                    wpe_event_unref(ev);
                }
            }
            break;
        case KMS_K2B_INPUT_POINTER_AXIS:
            if (len >= sizeof(kms_k2b_pointer_axis_t)) {
                const kms_k2b_pointer_axis_t *pa = (const kms_k2b_pointer_axis_t *)payload;
                gboolean precise = (pa->discrete == 0);
                double sdx = precise ? -(double)pa->dx : 0.0;
                double sdy = precise ? -(double)pa->dy : -(double)pa->discrete;
                WPEEvent *ev = wpe_event_scroll_new(
                    tab->wpe_view, WPE_INPUT_SOURCE_MOUSE, monotonic_ms(), tab->last_mods,
                    sdx, sdy, precise, FALSE,
                    tab->last_px, tab->last_py);
                if (ev) {
                    wpe_view_event(tab->wpe_view, ev);
                    wpe_event_unref(ev);
                }
            }
            break;
        case KMS_K2B_INPUT_KEY:
            if (len >= sizeof(kms_k2b_input_key_t)) {
                const kms_k2b_input_key_t *ik = (const kms_k2b_input_key_t *)payload;
                WPEEventType et = (ik->state != 0)
                    ? WPE_EVENT_KEYBOARD_KEY_DOWN : WPE_EVENT_KEYBOARD_KEY_UP;
                WPEModifiers wmods = hal_mods_to_wpe(ik->modifiers);
                tab->last_mods = wmods;
                WPEEvent *ev = wpe_event_keyboard_new(
                    et, tab->wpe_view, WPE_INPUT_SOURCE_KEYBOARD,
                    monotonic_ms(), wmods,
                    ik->keycode + 8u, ik->keysym);
                if (ev) {
                    wpe_view_event(tab->wpe_view, ev);
                    wpe_event_unref(ev);
                }
            }
            break;
        default:
            break;
    }
}

static gboolean on_gxbr_io(int fd, GIOCondition cond, gpointer user_data) {
    VoyagerDaemon *d = (VoyagerDaemon *)user_data;
    if (cond & (G_IO_ERR | G_IO_HUP | G_IO_NVAL)) {
        close(d->gxbr_fd);
        d->gxbr_fd = -1;
        return G_SOURCE_REMOVE;
    }
    uint8_t payload[65536];
    for (;;) {
        kms_bridge_hdr_t hdr;
        int got_fd = -1;
        int rc = kms_bridge_recv_msg(fd, &hdr, payload, sizeof(payload), &got_fd);
        if (got_fd >= 0) close(got_fd);
        if (rc == 0) {
            close(d->gxbr_fd);
            d->gxbr_fd = -1;
            return G_SOURCE_REMOVE;
        }
        if (rc < 0) {
            if (errno == EAGAIN || errno == EWOULDBLOCK) break;
            close(d->gxbr_fd);
            d->gxbr_fd = -1;
            return G_SOURCE_REMOVE;
        }
        uint32_t plen = (hdr.payload_len <= sizeof(payload)) ? hdr.payload_len : (uint32_t)sizeof(payload);
        gxbr_handle_k2b(d, &hdr, payload, plen);
    }
    return G_SOURCE_CONTINUE;
}

static gboolean gxbr_init(VoyagerDaemon *d, const char *sock_path, GError **err) {
    if (!sock_path || !sock_path[0]) {
        g_set_error_literal(err, WPE_DISPLAY_ERROR, WPE_DISPLAY_ERROR_CONNECTION_FAILED,
                            "GXBR socket path not specified");
        return FALSE;
    }
    int fd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0) {
        g_set_error(err, WPE_DISPLAY_ERROR, WPE_DISPLAY_ERROR_CONNECTION_FAILED,
                    "socket(AF_UNIX, SOCK_SEQPACKET) failed: %s", g_strerror(errno));
        return FALSE;
    }
    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    g_strlcpy(addr.sun_path, sock_path, sizeof(addr.sun_path));
    if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        g_set_error(err, WPE_DISPLAY_ERROR, WPE_DISPLAY_ERROR_CONNECTION_FAILED,
                    "connect(%s) failed: %s", sock_path, g_strerror(errno));
        close(fd);
        return FALSE;
    }

    /* Prevent WebKit/EGL from probing any ambient host WAYLAND_DISPLAY in GXBR mode. */
    unsetenv("WAYLAND_DISPLAY");
    unsetenv("WAYLAND_SOCKET");

    d->display = wpe_display_headless_new();
    if (!d->display || !wpe_display_connect(d->display, err)) {
        close(fd);
        g_clear_object(&d->display);
        return FALSE;
    }
    wpe_display_set_primary(d->display);

    d->gxbr_fd = fd;
    g_strlcpy(d->gxbr_sock_path, sock_path, sizeof(d->gxbr_sock_path));

    kms_b2k_hello_v2_t hello;
    memset(&hello, 0, sizeof(hello));
    hello.peer_kind = GXBR_PEER_NATIVE_GENERIX;
    g_strlcpy(hello.host_label, "voyager-wpe", sizeof(hello.host_label));
    kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_HELLO_V2, 0, &hello, sizeof(hello), -1);

    d->gxbr_src = g_unix_fd_source_new(d->gxbr_fd, G_IO_IN | G_IO_HUP | G_IO_ERR);
    g_source_set_callback(d->gxbr_src, G_SOURCE_FUNC(on_gxbr_io), d, NULL);
    g_source_attach(d->gxbr_src, NULL);

    WPEClipboard *cb = wpe_display_get_clipboard(d->display);
    if (cb) {
        g_signal_connect(cb, "notify::change-count", G_CALLBACK(on_wpe_clipboard_changed), d);
    }
    return TRUE;
}

static void gxbr_attach_tab(VoyagerDaemon *d, VoyagerTab *tab) {
    if (!d || d->gxbr_fd < 0 || !tab || !tab->wpe_view) return;
    kms_b2k_surface_map_t sm;
    memset(&sm, 0, sizeof(sm));
    sm.kind = 1; /* HAL_SURFACE_TOPLEVEL */
    sm.init_w = (uint32_t)tab->width;
    sm.init_h = (uint32_t)tab->height;
    sm.flags = 6u; /* bit1=CSD, bit2=deco-valid */
    g_strlcpy(sm.app_id, tab->surface_tag, sizeof(sm.app_id));
    g_strlcpy(sm.title, tab->surface_tag, sizeof(sm.title));
    if (kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_SURFACE_MAP, tab->id, &sm, sizeof(sm), -1) == 0) {
        tab->gxbr_mapped = TRUE;
    }
    gxbr_apply_size(tab);
    g_signal_connect(tab->wpe_view, "buffer-rendered", G_CALLBACK(on_gxbr_buffer_rendered), tab);
    if (tab->visible) wpe_view_map(tab->wpe_view);
}

static void gxbr_detach_tab(VoyagerDaemon *d, VoyagerTab *tab) {
    if (!tab) return;
    if (tab->wpe_view) {
        g_signal_handlers_disconnect_by_func(tab->wpe_view, G_CALLBACK(on_gxbr_buffer_rendered), tab);
        wpe_view_unmap(tab->wpe_view);
    }
    if (d && d->gxbr_fd >= 0 && tab->gxbr_mapped) {
        kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_SURFACE_UNMAP, tab->id, NULL, 0, -1);
    }
    tab->gxbr_mapped = FALSE;
    tab_release_shm(tab);
}

static void gxbr_resize_tab(VoyagerDaemon *d, VoyagerTab *tab, int w, int h, double scale) {
    (void)d;
    (void)scale;
    if (tab) {
        tab->width = w;
        tab->height = h;
        gxbr_apply_size(tab);
    }
}

static void gxbr_set_visible(VoyagerDaemon *d, VoyagerTab *tab, gboolean visible) {
    (void)d;
    if (!tab || !tab->wpe_view) return;
    if (visible) wpe_view_map(tab->wpe_view);
    else wpe_view_unmap(tab->wpe_view);
}

static void gxbr_set_clipboard(VoyagerDaemon *d, const char *text) {
    if (!d || d->gxbr_fd < 0 || !text) return;
    size_t len = strlen(text);
    if (len > KMS_BRIDGE_MAX_CLIP) len = KMS_BRIDGE_MAX_CLIP;
    kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_CLIPBOARD_TEXT, 0, text, (uint32_t)len, -1);
}

static void gxbr_shutdown(VoyagerDaemon *d) {
    if (!d) return;
    if (d->gxbr_src) {
        g_source_destroy(d->gxbr_src);
        g_source_unref(d->gxbr_src);
        d->gxbr_src = NULL;
    }
    if (d->gxbr_fd >= 0) {
        close(d->gxbr_fd);
        d->gxbr_fd = -1;
    }
    g_clear_object(&d->display);
}

const VoyagerSurfaceOps voyager_surface_gxbr_ops = {
    .name          = "gxbr",
    .init          = gxbr_init,
    .attach_tab    = gxbr_attach_tab,
    .detach_tab    = gxbr_detach_tab,
    .resize_tab    = gxbr_resize_tab,
    .set_visible   = gxbr_set_visible,
    .set_clipboard = gxbr_set_clipboard,
    .shutdown      = gxbr_shutdown,
};
