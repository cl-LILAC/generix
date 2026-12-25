/*
 * surface_wayland.c — WPEPlatform Wayland & Headless surface adapters for voyager-wpe.
 *
 * - Wayland mode: uses built-in WPEDisplayWayland (zero-copy zwp_linux_dmabuf_v1),
 *   works out of the box on both libhal_wlroots.so and libhal_kms.so + generix-wl-bridge.
 * - Headless mode: uses built-in WPEDisplayHeadless for CI, tests, and headless scraping.
 */

#include "voyager_wpe.h"

#include <wpe/headless/wpe-headless.h>
#include <wpe/wayland/wpe-wayland.h>

/* --------------------------------------------------------------------------
 * Wayland Surface Backend
 * -------------------------------------------------------------------------- */
static gboolean wl_init(VoyagerDaemon *d, const char *display_name, GError **err) {
    d->display = wpe_display_wayland_new();
    if (!d->display) {
        g_set_error_literal(err, WPE_DISPLAY_ERROR, WPE_DISPLAY_ERROR_CONNECTION_FAILED,
                            "wpe_display_wayland_new returned NULL");
        return FALSE;
    }
    if (!wpe_display_wayland_connect(WPE_DISPLAY_WAYLAND(d->display),
                                     (display_name && display_name[0]) ? display_name : NULL,
                                     err)) {
        g_clear_object(&d->display);
        return FALSE;
    }
    wpe_display_set_primary(d->display);
    return TRUE;
}

static void wl_attach_tab(VoyagerDaemon *d, VoyagerTab *tab) {
    if (!tab || !tab->wpe_view || !d->display) return;
    tab->toplevel = wpe_display_create_toplevel(d->display, 1);
    if (tab->toplevel) {
        wpe_toplevel_set_title(tab->toplevel, tab->surface_tag);
        wpe_view_set_toplevel(tab->wpe_view, tab->toplevel);
        wpe_toplevel_resize(tab->toplevel, tab->width, tab->height);
    }
    wpe_view_resized(tab->wpe_view, tab->width, tab->height);
    if (tab->visible) {
        wpe_view_map(tab->wpe_view);
    }
}

static void wl_detach_tab(VoyagerDaemon *d, VoyagerTab *tab) {
    (void)d;
    if (!tab) return;
    if (tab->wpe_view) {
        wpe_view_unmap(tab->wpe_view);
        wpe_view_set_toplevel(tab->wpe_view, NULL);
    }
    g_clear_object(&tab->toplevel);
}

static void wl_resize_tab(VoyagerDaemon *d, VoyagerTab *tab, int w, int h, double scale) {
    (void)d;
    (void)scale;
    if (!tab) return;
    if (tab->toplevel) {
        wpe_toplevel_resize(tab->toplevel, w, h);
    }
    if (tab->wpe_view) {
        wpe_view_resized(tab->wpe_view, w, h);
    }
}

static void wl_set_visible(VoyagerDaemon *d, VoyagerTab *tab, gboolean visible) {
    (void)d;
    if (!tab || !tab->wpe_view) return;
    if (visible) wpe_view_map(tab->wpe_view);
    else wpe_view_unmap(tab->wpe_view);
}

static void wl_set_clipboard(VoyagerDaemon *d, const char *text) {
    if (!d || !d->display || !text) return;
    WPEClipboard *cb = wpe_display_get_clipboard(d->display);
    if (!cb) return;
    WPEClipboardContent *content = wpe_clipboard_content_new();
    wpe_clipboard_content_set_text(content, text);
    wpe_clipboard_set_content(cb, content);
    wpe_clipboard_content_unref(content);
}

static void wl_shutdown(VoyagerDaemon *d) {
    if (!d) return;
    g_clear_object(&d->display);
}

const VoyagerSurfaceOps voyager_surface_wayland_ops = {
    .name          = "wayland",
    .init          = wl_init,
    .attach_tab    = wl_attach_tab,
    .detach_tab    = wl_detach_tab,
    .resize_tab    = wl_resize_tab,
    .set_visible   = wl_set_visible,
    .set_clipboard = wl_set_clipboard,
    .shutdown      = wl_shutdown,
};

/* --------------------------------------------------------------------------
 * Headless Surface Backend (tests, CI, offscreen verification)
 * -------------------------------------------------------------------------- */
static gboolean hl_init(VoyagerDaemon *d, const char *target_sock, GError **err) {
    (void)target_sock;
    unsetenv("WAYLAND_DISPLAY");
    unsetenv("WAYLAND_SOCKET");
    d->display = wpe_display_headless_new();
    if (!d->display || !wpe_display_connect(d->display, err)) {
        g_clear_object(&d->display);
        return FALSE;
    }
    wpe_display_set_primary(d->display);
    return TRUE;
}

static void hl_attach_tab(VoyagerDaemon *d, VoyagerTab *tab) {
    (void)d;
    if (!tab || !tab->wpe_view) return;
    wpe_view_resized(tab->wpe_view, tab->width, tab->height);
    if (tab->visible) wpe_view_map(tab->wpe_view);
}

static void hl_detach_tab(VoyagerDaemon *d, VoyagerTab *tab) {
    (void)d;
    if (!tab || !tab->wpe_view) return;
    wpe_view_unmap(tab->wpe_view);
}

static void hl_resize_tab(VoyagerDaemon *d, VoyagerTab *tab, int w, int h, double scale) {
    (void)d;
    (void)scale;
    if (!tab || !tab->wpe_view) return;
    wpe_view_resized(tab->wpe_view, w, h);
}

const VoyagerSurfaceOps voyager_surface_headless_ops = {
    .name          = "headless",
    .init          = hl_init,
    .attach_tab    = hl_attach_tab,
    .detach_tab    = hl_detach_tab,
    .resize_tab    = hl_resize_tab,
    .set_visible   = wl_set_visible,
    .set_clipboard = wl_set_clipboard,
    .shutdown      = wl_shutdown,
};
