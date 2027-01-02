/*
 * tests/x11-bridge-client.c — Live XWayland (X11/XCB) integration test client
 * for generix-wl-bridge + build/libhal_kms.so.
 *
 * Reproduces the Steam + Properties + override-redirect dropdown scenario:
 *   1. Maps Window A ("Steam Main", managed toplevel)
 *   2. Maps Window B ("Steam Properties", WM_TRANSIENT_FOR Window A) overlapping A
 *   3. Reports authoritative X11 root coordinates via xcb_translate_coordinates
 *   4. Logs clicks with window-local (ex, ey) and root (rx, ry) coordinates
 *   5. On right-click in Window B, maps an override-redirect X11 popup positioned
 *      relative to Window B's X11 root coords, then moves it (+20, +20) via
 *      xcb_configure_window to verify live set_geometry propagation & hit-testing
 */

#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <xcb/xcb.h>

static volatile sig_atomic_t g_quit = 0;

static void on_sig(int sig) {
    (void)sig;
    g_quit = 1;
}

static void set_wm_strings(xcb_connection_t *c, xcb_window_t w,
                           const char *title, const char *wm_class, size_t class_len) {
    xcb_change_property(c, XCB_PROP_MODE_REPLACE, w,
                        XCB_ATOM_WM_NAME, XCB_ATOM_STRING, 8,
                        (uint32_t)strlen(title), title);
    xcb_change_property(c, XCB_PROP_MODE_REPLACE, w,
                        XCB_ATOM_WM_CLASS, XCB_ATOM_STRING, 8,
                        (uint32_t)class_len, wm_class);
}

static void query_root_pos(xcb_connection_t *c, xcb_window_t root, xcb_window_t w,
                           int16_t *out_x, int16_t *out_y) {
    xcb_translate_coordinates_cookie_t ck = xcb_translate_coordinates(c, w, root, 0, 0);
    xcb_translate_coordinates_reply_t *rep = xcb_translate_coordinates_reply(c, ck, NULL);
    if (rep) {
        *out_x = rep->dst_x;
        *out_y = rep->dst_y;
        free(rep);
    }
}

static void fill_win(xcb_connection_t *c, xcb_window_t w, xcb_gcontext_t gc,
                     uint32_t color, uint16_t width, uint16_t height) {
    uint32_t val = color;
    xcb_change_gc(c, gc, XCB_GC_FOREGROUND, &val);
    xcb_rectangle_t rect = { 0, 0, width, height };
    xcb_poly_fill_rectangle(c, w, gc, 1, &rect);
}

int main(void) {
    signal(SIGTERM, on_sig);
    signal(SIGINT, on_sig);
    setvbuf(stdout, NULL, _IOLBF, 0);

    int screen_num = 0;
    xcb_connection_t *c = xcb_connect(NULL, &screen_num);
    if (!c || xcb_connection_has_error(c)) {
        fprintf(stderr, "x11-bridge-client: xcb_connect failed\n");
        return 1;
    }

    const xcb_setup_t *setup = xcb_get_setup(c);
    xcb_screen_iterator_t it = xcb_setup_roots_iterator(setup);
    for (int i = 0; i < screen_num; i++) xcb_screen_next(&it);
    xcb_screen_t *scr = it.data;

    xcb_gcontext_t gc = xcb_generate_id(c);
    uint32_t gc_vals[1] = { 0x002255AAu };
    xcb_create_gc(c, gc, scr->root, XCB_GC_FOREGROUND, gc_vals);

    uint32_t ev_mask = XCB_EVENT_MASK_EXPOSURE |
                       XCB_EVENT_MASK_STRUCTURE_NOTIFY |
                       XCB_EVENT_MASK_BUTTON_PRESS |
                       XCB_EVENT_MASK_BUTTON_RELEASE |
                       XCB_EVENT_MASK_FOCUS_CHANGE |
                       XCB_EVENT_MASK_ENTER_WINDOW;

    /* Window A: Steam Main */
    xcb_window_t win_a = xcb_generate_id(c);
    uint32_t a_vals[2] = { 0x002255AAu, ev_mask };
    xcb_create_window(c, XCB_COPY_FROM_PARENT, win_a, scr->root,
                      0, 0, 500, 400, 0,
                      XCB_WINDOW_CLASS_INPUT_OUTPUT, scr->root_visual,
                      XCB_CW_BACK_PIXEL | XCB_CW_EVENT_MASK, a_vals);
    static const char k_class[] = "steam\0Steam";
    set_wm_strings(c, win_a, "Steam Main", k_class, sizeof(k_class));
    xcb_map_window(c, win_a);

    /* Window B: Steam Properties (transient child of Window A -> floats over A!) */
    xcb_window_t win_b = xcb_generate_id(c);
    uint32_t b_vals[2] = { 0x00E8B44Cu, ev_mask };
    xcb_create_window(c, XCB_COPY_FROM_PARENT, win_b, scr->root,
                      40, 40, 340, 240, 0,
                      XCB_WINDOW_CLASS_INPUT_OUTPUT, scr->root_visual,
                      XCB_CW_BACK_PIXEL | XCB_CW_EVENT_MASK, b_vals);
    set_wm_strings(c, win_b, "Steam Properties", k_class, sizeof(k_class));
    xcb_change_property(c, XCB_PROP_MODE_REPLACE, win_b,
                        XCB_ATOM_WM_TRANSIENT_FOR, XCB_ATOM_WINDOW, 32, 1, &win_a);
    xcb_map_window(c, win_b);
    xcb_flush(c);

    uint16_t a_w = 500, a_h = 400;
    uint16_t b_w = 340, b_h = 240;
    int16_t  b_rx = 40, b_ry = 40;
    bool b_clicked = false;

    xcb_window_t win_p = XCB_NONE;
    uint16_t p_w = 160, p_h = 90;

    xcb_generic_event_t *ev;
    while (!g_quit && (ev = xcb_wait_for_event(c)) != NULL) {
        uint8_t rtype = ev->response_type & ~0x80u;
        switch (rtype) {
        case XCB_CONFIGURE_NOTIFY: {
            xcb_configure_notify_event_t *ce = (xcb_configure_notify_event_t *)ev;
            int16_t rx = ce->x, ry = ce->y;
            query_root_pos(c, scr->root, ce->window, &rx, &ry);
            if (ce->window == win_a) {
                a_w = ce->width;
                a_h = ce->height;
                printf("EVENT:WIN_A_GEOM %d %d %u %u\n", (int)rx, (int)ry, (unsigned)a_w, (unsigned)a_h);
            } else if (ce->window == win_b) {
                b_w = ce->width;
                b_h = ce->height;
                b_rx = rx;
                b_ry = ry;
                printf("EVENT:WIN_B_GEOM %d %d %u %u\n", (int)rx, (int)ry, (unsigned)b_w, (unsigned)b_h);
            }
            break;
        }
        case XCB_EXPOSE: {
            xcb_expose_event_t *ee = (xcb_expose_event_t *)ev;
            if (ee->window == win_a) {
                fill_win(c, win_a, gc, 0x002255AAu, a_w, a_h);
            } else if (ee->window == win_b) {
                fill_win(c, win_b, gc, b_clicked ? 0x004EE896u : 0x00E8B44Cu, b_w, b_h);
            } else if (win_p != XCB_NONE && ee->window == win_p) {
                fill_win(c, win_p, gc, 0x0030E8E8u, p_w, p_h);
            }
            xcb_flush(c);
            break;
        }
        case XCB_FOCUS_IN: {
            xcb_focus_in_event_t *fe = (xcb_focus_in_event_t *)ev;
            if (fe->event == win_a) {
                printf("EVENT:WIN_A_FOCUS_IN\n");
            } else if (fe->event == win_b) {
                printf("EVENT:WIN_B_FOCUS_IN\n");
            }
            break;
        }
        case XCB_BUTTON_PRESS: {
            xcb_button_press_event_t *be = (xcb_button_press_event_t *)ev;
            if (be->event == win_a) {
                printf("EVENT:WIN_A_CLICK %u %d %d %d %d\n",
                       (unsigned)be->detail, (int)be->event_x, (int)be->event_y,
                       (int)be->root_x, (int)be->root_y);
            } else if (be->event == win_b) {
                printf("EVENT:WIN_B_CLICK %u %d %d %d %d\n",
                       (unsigned)be->detail, (int)be->event_x, (int)be->event_y,
                       (int)be->root_x, (int)be->root_y);
                if (be->detail == 1) {
                    b_clicked = true;
                    fill_win(c, win_b, gc, 0x004EE896u, b_w, b_h);
                    xcb_flush(c);
                } else if (be->detail == 3 && win_p == XCB_NONE) {
                    /* Refresh Window B's authoritative X11 root coords, spawn override-redirect
                     * popup relative to it (Steam CEF pattern), then move it (+20,+20) to
                     * exercise live events.set_geometry propagation! */
                    query_root_pos(c, scr->root, win_b, &b_rx, &b_ry);
                    int16_t px0 = (int16_t)(b_rx + 20);
                    int16_t py0 = (int16_t)(b_ry + 20);
                    int16_t px1 = (int16_t)(b_rx + 40);
                    int16_t py1 = (int16_t)(b_ry + 40);
                    win_p = xcb_generate_id(c);
                    uint32_t p_vals[3] = {
                        0x0030E8E8u,
                        1u, /* override_redirect = true */
                        XCB_EVENT_MASK_EXPOSURE | XCB_EVENT_MASK_BUTTON_PRESS |
                        XCB_EVENT_MASK_BUTTON_RELEASE | XCB_EVENT_MASK_ENTER_WINDOW
                    };
                    xcb_create_window(c, XCB_COPY_FROM_PARENT, win_p, scr->root,
                                      px0, py0, p_w, p_h, 0,
                                      XCB_WINDOW_CLASS_INPUT_OUTPUT, scr->root_visual,
                                      XCB_CW_BACK_PIXEL | XCB_CW_OVERRIDE_REDIRECT | XCB_CW_EVENT_MASK,
                                      p_vals);
                    xcb_map_window(c, win_p);
                    fill_win(c, win_p, gc, 0x0030E8E8u, p_w, p_h);
                    xcb_flush(c);

                    uint32_t move_vals[2] = { (uint32_t)(int32_t)px1, (uint32_t)(int32_t)py1 };
                    xcb_configure_window(c, win_p, XCB_CONFIG_WINDOW_X | XCB_CONFIG_WINDOW_Y, move_vals);
                    xcb_flush(c);
                    printf("EVENT:POPUP_MAPPED %d %d %u %u\n", (int)px1, (int)py1, (unsigned)p_w, (unsigned)p_h);
                }
            } else if (win_p != XCB_NONE && be->event == win_p) {
                printf("EVENT:POPUP_CLICK %u %d %d\n",
                       (unsigned)be->detail, (int)be->event_x, (int)be->event_y);
                xcb_unmap_window(c, win_p);
                xcb_destroy_window(c, win_p);
                win_p = XCB_NONE;
                xcb_flush(c);
                printf("EVENT:POPUP_UNMAPPED\n");
            }
            break;
        }
        default:
            break;
        }
        free(ev);
    }

    if (win_p != XCB_NONE) xcb_destroy_window(c, win_p);
    xcb_destroy_window(c, win_b);
    xcb_destroy_window(c, win_a);
    xcb_free_gc(c, gc);
    xcb_disconnect(c);
    return 0;
}
