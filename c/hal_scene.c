#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <drm_fourcc.h>
#include <errno.h>
#include <pixman.h>
#include <stdlib.h>
#include <string.h>

#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/xwayland.h>

/* --------------------------------------------------------------------------
 * Custom CPU-backed wlr_buffer for Lisp-uploaded textures (ARGB8888)
 * -------------------------------------------------------------------------- */
struct hal_wlr_buffer {
    struct wlr_buffer base;
    uint8_t          *data;
    size_t            stride;
    uint32_t          format;
};

static void hal_buf_destroy(struct wlr_buffer *wlr_buf) {
    struct hal_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    free(buf->data);
    free(buf);
}

static bool hal_buf_begin_data_ptr_access(struct wlr_buffer *wlr_buf,
                                          uint32_t flags,
                                          void **data,
                                          uint32_t *format,
                                          size_t *stride) {
    if (flags & WLR_BUFFER_DATA_PTR_ACCESS_WRITE) {
        return false;
    }
    struct hal_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    *data = buf->data;
    *format = buf->format;
    *stride = buf->stride;
    return true;
}

static void hal_buf_end_data_ptr_access(struct wlr_buffer *wlr_buf) {
    (void)wlr_buf;
}

static const struct wlr_buffer_impl hal_wlr_buffer_impl = {
    .destroy = hal_buf_destroy,
    .begin_data_ptr_access = hal_buf_begin_data_ptr_access,
    .end_data_ptr_access = hal_buf_end_data_ptr_access,
};

static struct hal_wlr_buffer *hal_wlr_buffer_create_copy(const uint8_t *argb_src,
                                                         uint32_t width,
                                                         uint32_t height) {
    struct hal_wlr_buffer *buf = calloc(1, sizeof(*buf));
    if (!buf) return NULL;
    size_t stride = (size_t)width * 4u;
    buf->data = malloc(stride * (size_t)height);
    if (!buf->data) {
        free(buf);
        return NULL;
    }
    memcpy(buf->data, argb_src, stride * (size_t)height);
    buf->stride = stride;
    buf->format = DRM_FORMAT_ARGB8888;
    wlr_buffer_init(&buf->base, &hal_wlr_buffer_impl, (int)width, (int)height);
    return buf;
}

static void rgba_u32_to_float4(uint32_t rgba, float out[4]) {
    out[0] = (float)((rgba >> 24) & 0xFFu) / 255.0f;
    out[1] = (float)((rgba >> 16) & 0xFFu) / 255.0f;
    out[2] = (float)((rgba >>  8) & 0xFFu) / 255.0f;
    out[3] = (float)((rgba >>  0) & 0xFFu) / 255.0f;
}

static bool rgba_eq(const float a[4], const float b[4]) {
    return a[0] == b[0] && a[1] == b[1] && a[2] == b[2] && a[3] == b[3];
}

static void union_dirty_rect(bool *valid,
                             uint32_t *rx0, uint32_t *ry0,
                             uint32_t *rx1, uint32_t *ry1,
                             uint32_t x0, uint32_t y0,
                             uint32_t x1, uint32_t y1) {
    if (!*valid) {
        *rx0 = x0;
        *ry0 = y0;
        *rx1 = x1;
        *ry1 = y1;
        *valid = true;
    } else {
        if (x0 < *rx0) *rx0 = x0;
        if (y0 < *ry0) *ry0 = y0;
        if (x1 > *rx1) *rx1 = x1;
        if (y1 > *ry1) *ry1 = y1;
    }
}

static void copy_argb_subrect(uint8_t *dst, size_t dst_stride,
                              const uint8_t *src, size_t src_stride,
                              uint32_t x0, uint32_t y0,
                              uint32_t x1, uint32_t y1) {
    if (x1 <= x0 || y1 <= y0) return;
    size_t row_bytes = (size_t)(x1 - x0) * 4u;
    if (x0 == 0 && row_bytes == dst_stride && dst_stride == src_stride) {
        memcpy(dst + (size_t)y0 * dst_stride,
               src + (size_t)y0 * src_stride,
               dst_stride * (size_t)(y1 - y0));
        return;
    }
    size_t x_off = (size_t)x0 * 4u;
    for (uint32_t row = y0; row < y1; row++) {
        memcpy(dst + (size_t)row * dst_stride + x_off,
               src + (size_t)row * src_stride + x_off,
               row_bytes);
    }
}

static struct hal_texture_slot *find_texture(hal_ctx_t *ctx, hal_handle_t h) {
    uint32_t idx = handle_index(h);
    if (idx >= MAX_TEXTURES) return NULL;
    struct hal_texture_slot *slot = &ctx->textures[idx];
    if (!slot->in_use || slot->gen != handle_gen(h)) return NULL;
    return slot;
}

static struct wlr_buffer *find_texture_buf_locked(hal_ctx_t *ctx, hal_handle_t h) {
    struct wlr_buffer *buf = NULL;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *ts = find_texture(ctx, h);
    if (ts && !ts->pending_destroy) {
        buf = ts->is_gpu_target
                  ? ts->gpu_current_buf
                  : (ts->wlr_buf ? &ts->wlr_buf->base : NULL);
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    return buf;
}

/* --------------------------------------------------------------------------
 * Persistent Retained Scene Node Pools & Painter's-Order Reconciliation
 * -------------------------------------------------------------------------- */
static void place_scene_node_in_order(struct wlr_scene_tree *parent,
                                      struct wlr_scene_node *node,
                                      struct wlr_scene_node *prev_node) {
    if (!parent || !node || node->parent != parent) return;
    if (prev_node == NULL) {
        if (parent->children.next != &node->link) {
            wlr_scene_node_lower_to_bottom(node);
        }
    } else if (prev_node->parent == parent &&
               node != prev_node &&
               node->link.prev != &prev_node->link) {
        wlr_scene_node_place_above(node, prev_node);
    }
}

static struct wlr_scene_node *acquire_retained_rect(hal_ctx_t *ctx,
                                                    uint32_t *rect_cursor,
                                                    int x, int y, int w, int h,
                                                    const float rgba[4],
                                                    struct wlr_scene_node *prev_node) {
    struct hal_retained_rect *r = NULL;
    if (*rect_cursor < ctx->retained_rect_count) {
        r = &ctx->retained_rects[*rect_cursor];
        (*rect_cursor)++;
        r->used = true;
        if (r->w != w || r->h != h) {
            wlr_scene_rect_set_size(r->rect, w, h);
            r->w = w;
            r->h = h;
        }
        if (!rgba_eq(r->rgba, rgba)) {
            wlr_scene_rect_set_color(r->rect, rgba);
            memcpy(r->rgba, rgba, sizeof(r->rgba));
        }
        if (r->x != x || r->y != y) {
            wlr_scene_node_set_position(&r->rect->node, x, y);
            r->x = x;
            r->y = y;
        }
        place_scene_node_in_order(ctx->layer_windows, &r->rect->node, prev_node);
        if (!r->rect->node.enabled) {
            wlr_scene_node_set_enabled(&r->rect->node, true);
        }
        return &r->rect->node;
    }

    if (ctx->retained_rect_count == ctx->retained_rect_cap) {
        uint32_t new_cap = ctx->retained_rect_cap ? (ctx->retained_rect_cap * 2u) : 32u;
        struct hal_retained_rect *arr = realloc(ctx->retained_rects,
                                                (size_t)new_cap * sizeof(*arr));
        if (!arr) return NULL;
        ctx->retained_rects = arr;
        ctx->retained_rect_cap = new_cap;
    }

    struct wlr_scene_rect *rect = wlr_scene_rect_create(ctx->layer_windows, w, h, rgba);
    if (!rect) return NULL;
    r = &ctx->retained_rects[ctx->retained_rect_count++];
    (*rect_cursor)++;
    r->rect = rect;
    r->x = 0;
    r->y = 0;
    r->w = w;
    r->h = h;
    memcpy(r->rgba, rgba, sizeof(r->rgba));
    r->used = true;
    if (x != 0 || y != 0) {
        wlr_scene_node_set_position(&rect->node, x, y);
        r->x = x;
        r->y = y;
    }
    place_scene_node_in_order(ctx->layer_windows, &rect->node, prev_node);
    return &rect->node;
}

static struct hal_retained_quad *find_or_create_retained_quad(hal_ctx_t *ctx,
                                                              hal_handle_t tex_handle,
                                                              struct wlr_buffer *buf) {
    /* Pass 1: match existing retained node by texture handle to preserve wlroots'
     * cached GPU texture and per-node damage history across frames. */
    for (uint32_t i = 0; i < ctx->retained_quad_count; i++) {
        struct hal_retained_quad *q = &ctx->retained_quads[i];
        if (!q->used && q->sbuf && q->tex_handle == tex_handle) {
            q->used = true;
            return q;
        }
    }
    /* Pass 2: reuse a detached idle slot without stealing a warm slot belonging
     * to another texture that may appear later in the same frame's draw ops. */
    for (uint32_t i = 0; i < ctx->retained_quad_count; i++) {
        struct hal_retained_quad *q = &ctx->retained_quads[i];
        if (!q->used && q->sbuf && q->tex_handle == HAL_HANDLE_NULL) {
            q->used = true;
            return q;
        }
    }
    /* Pass 3: grow pool and allocate a new persistent wlr_scene_buffer node. */
    if (ctx->retained_quad_count == ctx->retained_quad_cap) {
        uint32_t new_cap = ctx->retained_quad_cap ? (ctx->retained_quad_cap * 2u) : 16u;
        struct hal_retained_quad *arr = realloc(ctx->retained_quads,
                                                (size_t)new_cap * sizeof(*arr));
        if (!arr) return NULL;
        ctx->retained_quads = arr;
        ctx->retained_quad_cap = new_cap;
    }
    struct wlr_scene_buffer *sb = wlr_scene_buffer_create(ctx->layer_windows, buf);
    if (!sb) return NULL;
    struct hal_retained_quad *q = &ctx->retained_quads[ctx->retained_quad_count++];
    memset(q, 0, sizeof(*q));
    q->sbuf = sb;
    q->tex_handle = tex_handle;
    q->attached_buf = buf;
    q->opacity = 1.0f;
    q->used = true;
    return q;
}

/* --------------------------------------------------------------------------
 * Texture Ping-Pong Sub-Rect Refresh & Scene Application
 * -------------------------------------------------------------------------- */
static bool refresh_dirty_textures_on_wlr_thread(hal_ctx_t *ctx) {
    uint32_t n_updates = 0;
    struct hal_tex_update *updates = ctx->tex_updates;

    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        struct hal_texture_slot *slot = &ctx->textures[i];
        if (slot->pending_destroy) {
            struct hal_tex_update *u = &updates[n_updates++];
            memset(u, 0, sizeof(*u));
            u->tex_handle = slot->handle;
            if (slot->is_gpu_target) {
                u->prev_buf = slot->gpu_current_buf;
                u->drop_bufs[0] = slot->gpu_bufs[0];
                u->drop_bufs[1] = slot->gpu_bufs[1];
                slot->gpu_current_buf = NULL;
                slot->gpu_bufs[0] = NULL;
                slot->gpu_bufs[1] = NULL;
                slot->gpu_active = 0;
                slot->gpu_dirty = false;
                slot->is_gpu_target = false;
            } else {
                u->prev_buf = slot->wlr_buf ? &slot->wlr_buf->base : NULL;
                u->drop_bufs[0] = slot->wlr_bufs[0] ? &slot->wlr_bufs[0]->base : NULL;
                u->drop_bufs[1] = slot->wlr_bufs[1] ? &slot->wlr_bufs[1]->base : NULL;
                u->old_pixels = slot->argb_pixels;
            }
            u->width = slot->width;
            u->height = slot->height;
            u->destroyed = true;

            slot->wlr_buf = NULL;
            slot->wlr_bufs[0] = NULL;
            slot->wlr_bufs[1] = NULL;
            slot->active_buf = 0;
            slot->buf_dirty[0] = false;
            slot->buf_dirty[1] = false;
            slot->argb_pixels = NULL;
            slot->dirty = false;
            slot->dirty_box_valid = false;
            slot->pending_destroy = false;
            slot->in_use = false;
            continue;
        }
        if (slot->in_use && slot->is_gpu_target && slot->gpu_dirty && slot->gpu_current_buf) {
            struct hal_tex_update *u = &updates[n_updates++];
            memset(u, 0, sizeof(*u));
            u->tex_handle = slot->handle;
            struct wlr_buffer *other_buf = slot->gpu_bufs[1 - slot->gpu_active];
            u->prev_buf = other_buf ? other_buf : slot->gpu_current_buf;
            u->new_buf = slot->gpu_current_buf;
            u->dx0 = 0;
            u->dy0 = 0;
            u->dx1 = slot->width;
            u->dy1 = slot->height;
            u->width = slot->width;
            u->height = slot->height;
            u->dirty_box_valid = true;
            u->destroyed = false;
            slot->gpu_dirty = false;
            continue;
        }
        if (slot->in_use && !slot->is_gpu_target && slot->dirty && slot->argb_pixels) {
            uint32_t dx0 = 0, dy0 = 0, dx1 = slot->width, dy1 = slot->height;
            bool partial_dmg = false;
            if (slot->dirty_box_valid &&
                slot->dirty_x1 > slot->dirty_x0 &&
                slot->dirty_y1 > slot->dirty_y0) {
                dx0 = slot->dirty_x0;
                dy0 = slot->dirty_y0;
                dx1 = slot->dirty_x1 <= slot->width  ? slot->dirty_x1 : slot->width;
                dy1 = slot->dirty_y1 <= slot->height ? slot->dirty_y1 : slot->height;
                if (dx1 > dx0 && dy1 > dy0) {
                    partial_dmg = !(dx0 == 0 && dy0 == 0 &&
                                    dx1 == slot->width && dy1 == slot->height);
                } else {
                    dx0 = 0; dy0 = 0; dx1 = slot->width; dy1 = slot->height;
                }
            }

            /* Union this update's dirty rect into BOTH ping-pong buffers so the
             * inactive buffer catches up on every edit since it was last synced. */
            union_dirty_rect(&slot->buf_dirty[0],
                             &slot->buf_dirty_x0[0], &slot->buf_dirty_y0[0],
                             &slot->buf_dirty_x1[0], &slot->buf_dirty_y1[0],
                             dx0, dy0, dx1, dy1);
            union_dirty_rect(&slot->buf_dirty[1],
                             &slot->buf_dirty_x0[1], &slot->buf_dirty_y0[1],
                             &slot->buf_dirty_x1[1], &slot->buf_dirty_y1[1],
                             dx0, dy0, dx1, dy1);

            struct hal_wlr_buffer *prev_buf = slot->wlr_buf;
            int cand = prev_buf ? (1 - slot->active_buf) : 0;
            struct hal_wlr_buffer *cb = slot->wlr_bufs[cand];
            struct hal_wlr_buffer *nb = NULL;
            struct hal_wlr_buffer *drop_buf = NULL;

            if (cb &&
                cb->base.width == (int)slot->width &&
                cb->base.height == (int)slot->height &&
                cb->base.n_locks == 0 &&
                !cb->base.accessing_data_ptr) {
                /* Zero-allocation ping-pong fast path: copy only the accumulated
                 * sub-rect changed since this buffer was last updated. */
                size_t src_stride = (size_t)slot->width * 4u;
                copy_argb_subrect(cb->data, cb->stride,
                                  slot->argb_pixels, src_stride,
                                  slot->buf_dirty_x0[cand], slot->buf_dirty_y0[cand],
                                  slot->buf_dirty_x1[cand], slot->buf_dirty_y1[cand]);
                slot->buf_dirty[cand] = false;
                nb = cb;
            } else {
                /* Cold path (initial buffer creation) or rare 3-deep lock burst:
                 * never mutate a locked wlr_buffer; allocate a fresh copy and drop
                 * any displaced buffer outside tex_lock. */
                nb = hal_wlr_buffer_create_copy(slot->argb_pixels, slot->width, slot->height);
                if (nb) {
                    drop_buf = cb;
                    slot->wlr_bufs[cand] = nb;
                    slot->buf_dirty[cand] = false;
                }
            }

            if (nb) {
                struct hal_tex_update *u = &updates[n_updates++];
                memset(u, 0, sizeof(*u));
                u->tex_handle = slot->handle;
                u->prev_buf = prev_buf ? &prev_buf->base : NULL;
                u->new_buf = &nb->base;
                u->drop_bufs[0] = drop_buf ? &drop_buf->base : NULL;
                u->dx0 = dx0;
                u->dy0 = dy0;
                u->dx1 = dx1;
                u->dy1 = dy1;
                u->width = slot->width;
                u->height = slot->height;
                u->dirty_box_valid = partial_dmg;
                u->destroyed = false;

                slot->active_buf = cand;
                slot->wlr_buf = nb;
                slot->dirty = false;
                slot->dirty_box_valid = false;
            }
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);

    if (n_updates == 0) return false;

    bool scene_touched = false;
    if (ctx->layer_windows) {
        for (uint32_t j = 0; j < n_updates; j++) {
            struct hal_tex_update *u = &updates[j];
            for (uint32_t q_idx = 0; q_idx < ctx->retained_quad_count; q_idx++) {
                struct hal_retained_quad *q = &ctx->retained_quads[q_idx];
                if (!q->sbuf) continue;
                bool match = (q->tex_handle == u->tex_handle);
                if (!match && u->destroyed && q->attached_buf != NULL) {
                    if ((u->drop_bufs[0] && q->attached_buf == u->drop_bufs[0]) ||
                        (u->drop_bufs[1] && q->attached_buf == u->drop_bufs[1])) {
                        match = true;
                    }
                }
                if (!match) continue;

                if (u->destroyed) {
                    if (q->sbuf->node.enabled) {
                        wlr_scene_node_set_enabled(&q->sbuf->node, false);
                    }
                    if (q->attached_buf != NULL) {
                        wlr_scene_buffer_set_buffer(q->sbuf, NULL);
                        q->attached_buf = NULL;
                    }
                    q->tex_handle = HAL_HANDLE_NULL;
                    scene_touched = true;
                } else if (u->new_buf && q->attached_buf != NULL &&
                           (q->attached_buf != u->new_buf ||
                            (u->prev_buf == u->new_buf && u->dirty_box_valid))) {
                    if (u->prev_buf && q->attached_buf == u->prev_buf &&
                        u->dirty_box_valid && u->dx1 > u->dx0 && u->dy1 > u->dy0) {
                        pixman_region32_t dmg;
                        pixman_region32_init_rect(&dmg,
                                                  (int)u->dx0, (int)u->dy0,
                                                  (unsigned int)(u->dx1 - u->dx0),
                                                  (unsigned int)(u->dy1 - u->dy0));
                        wlr_scene_buffer_set_buffer_with_damage(q->sbuf, u->new_buf, &dmg);
                        pixman_region32_fini(&dmg);
                    } else {
                        wlr_scene_buffer_set_buffer(q->sbuf, u->new_buf);
                    }
                    q->attached_buf = u->new_buf;
                    scene_touched = true;
                }
            }
        }
    }

    /* Drop displaced/destroyed wlroots buffers and free destroyed pixel arrays outside tex_lock. */
    for (uint32_t j = 0; j < n_updates; j++) {
        if (updates[j].drop_bufs[0]) {
            wlr_buffer_drop(updates[j].drop_bufs[0]);
        }
        if (updates[j].drop_bufs[1]) {
            wlr_buffer_drop(updates[j].drop_bufs[1]);
        }
        if (updates[j].old_pixels) {
            free(updates[j].old_pixels);
        }
    }
    return scene_touched;
}

static void apply_frame_packet(hal_ctx_t *ctx, bool force) {
    if (ctx->layer_xw_popups) {
        bool popups_en = !(atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed) & HAL_HIDE_POPUPS);
        if (ctx->layer_xw_popups->node.enabled != popups_en) {
            wlr_scene_node_set_enabled(&ctx->layer_xw_popups->node, popups_en);
        }
    }

    uint32_t count = 0;
    bool rebuild = false;
    pthread_mutex_lock(&ctx->swap_lock);
    uint64_t commits = atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
    if (force || commits != ctx->last_applied_commit) {
        ctx->last_applied_commit = commits;
        uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire) & 1u;
        const hal_frame_buffer_t *fb = &ctx->swap.buffers[active];
        count = fb->op_count;
        if (count > HAL_MAX_DRAW_OPS) count = HAL_MAX_DRAW_OPS;
        if (count > 0) {
            memcpy(ctx->frame_ops_snap, fb->ops, (size_t)count * sizeof(hal_draw_op_t));
        }
        rebuild = true;
    }
    pthread_mutex_unlock(&ctx->swap_lock);

    /* Always refresh dirty textures in-place on retained scene buffers so even a
     * simultaneous frame commit preserves sub-rect damage on unchanged quads. */
    refresh_dirty_textures_on_wlr_thread(ctx);

    if (!rebuild || !ctx->layer_windows) {
        return;
    }

    for (uint32_t i = 0; i < ctx->retained_rect_count; i++) {
        ctx->retained_rects[i].used = false;
    }
    for (uint32_t i = 0; i < ctx->retained_quad_count; i++) {
        ctx->retained_quads[i].used = false;
    }

    /* Track which foreign surfaces were explicitly placed this frame */
    bool surface_placed[MAX_SURFACES];
    memset(surface_placed, 0, sizeof(surface_placed));

    uint32_t rect_cursor = 0;
    struct wlr_scene_node *prev_node = NULL;

    for (uint32_t i = 0; i < count; i++) {
        const hal_draw_op_t *op = &ctx->frame_ops_snap[i];
        struct wlr_scene_tree *target_layer = ctx->layer_windows;

        switch (op->kind) {
        case HAL_OP_CLEAR: {
            float c[4];
            rgba_u32_to_float4(op->color_rgba, c);
            if (ctx->bg_rect && (!ctx->bg_color_valid || !rgba_eq(ctx->bg_color, c))) {
                wlr_scene_rect_set_color(ctx->bg_rect, c);
                memcpy(ctx->bg_color, c, sizeof(ctx->bg_color));
                ctx->bg_color_valid = true;
            }
            break;
        }
        case HAL_OP_RECT: {
            int x = (int)op->x, y = (int)op->y;
            int w = (int)op->w, h = (int)op->h;
            if (w <= 0 || h <= 0) break;

            if ((op->color_rgba & 0xFFu) > 0u) {
                float fill[4];
                rgba_u32_to_float4(op->color_rgba, fill);
                struct wlr_scene_node *n =
                    acquire_retained_rect(ctx, &rect_cursor, x, y, w, h, fill, prev_node);
                if (n) prev_node = n;
            }
            int bw = (int)op->u0;
            if (bw > 0 && (op->border_rgba & 0xFFu) > 0u) {
                float bc[4];
                rgba_u32_to_float4(op->border_rgba, bc);
                struct wlr_scene_node *n;
                n = acquire_retained_rect(ctx, &rect_cursor, x, y, w, bw, bc, prev_node);
                if (n) prev_node = n;
                n = acquire_retained_rect(ctx, &rect_cursor, x, y + h - bw, w, bw, bc, prev_node);
                if (n) prev_node = n;
                n = acquire_retained_rect(ctx, &rect_cursor, x, y, bw, h, bc, prev_node);
                if (n) prev_node = n;
                n = acquire_retained_rect(ctx, &rect_cursor, x + w - bw, y, bw, h, bc, prev_node);
                if (n) prev_node = n;
            }
            break;
        }
        case HAL_OP_FOREIGN_SURFACE: {
            struct hal_surface_slot *slot = hal_priv_find_surface(ctx, op->handle);
            if (slot && slot->mapped && slot->scene_tree && !(slot->is_xwayland && slot->xw_popup)) {
                uint32_t idx = handle_index(op->handle);
                surface_placed[idx] = true;
                int px = (int)op->x;
                int py = (int)op->y;
                /* scene_xdg_surface_create already positions the surface relative
                 * to xdg_surface.geometry. The node origin is the window origin. */
                if (slot->is_xwayland && slot->xsurface) {
                    float s = ctx->xw_scale;
                    slot->xw_has_pos = true;
                    slot->xw_x = (int16_t)px;
                    slot->xw_y = (int16_t)py;
                    int16_t nx = (int16_t)hal_scale_to_xw(px, s);
                    int16_t ny = (int16_t)hal_scale_to_xw(py, s);
                    uint16_t nw = slot->xw_has_size
                        ? (uint16_t)hal_scale_dim_to_xw(slot->xw_w, s)
                        : slot->xsurface->width;
                    uint16_t nh = slot->xw_has_size
                        ? (uint16_t)hal_scale_dim_to_xw(slot->xw_h, s)
                        : slot->xsurface->height;
                    if (!slot->xsurface->override_redirect && nw > 0 && nh > 0 &&
                        (slot->xsurface->x != nx || slot->xsurface->y != ny)) {
                        wlr_xwayland_surface_configure(slot->xsurface, nx, ny, nw, nh);
                    }
                }
                if (slot->scene_tree->node.x != px || slot->scene_tree->node.y != py) {
                    wlr_scene_node_set_position(&slot->scene_tree->node, px, py);
                }
                place_scene_node_in_order(target_layer, &slot->scene_tree->node, prev_node);
                if (!slot->scene_tree->node.enabled) {
                    wlr_scene_node_set_enabled(&slot->scene_tree->node, true);
                }
                prev_node = &slot->scene_tree->node;
            }
            break;
        }
        case HAL_OP_TEXTURED_QUAD: {
            struct wlr_buffer *wlr_buf = find_texture_buf_locked(ctx, op->handle);
            if (wlr_buf) {
                struct hal_retained_quad *q =
                    find_or_create_retained_quad(ctx, op->handle, wlr_buf);
                if (q) {
                    int qx = (int)op->x;
                    int qy = (int)op->y;
                    int dw = (int)op->w;
                    int dh = (int)op->h;
                    if (dw <= 0 || dh <= 0) {
                        dw = 0;
                        dh = 0;
                    }
                    float opacity = (op->color_rgba != 0u)
                                    ? ((float)(op->color_rgba & 0xFFu) / 255.0f)
                                    : 1.0f;

                    q->tex_handle = op->handle;
                    if (q->attached_buf != wlr_buf) {
                        wlr_scene_buffer_set_buffer(q->sbuf, wlr_buf);
                        q->attached_buf = wlr_buf;
                    }
                    if (q->x != qx || q->y != qy) {
                        wlr_scene_node_set_position(&q->sbuf->node, qx, qy);
                        q->x = qx;
                        q->y = qy;
                    }
                    if (q->w != dw || q->h != dh) {
                        wlr_scene_buffer_set_dest_size(q->sbuf, dw, dh);
                        q->w = dw;
                        q->h = dh;
                    }
                    if (q->opacity != opacity) {
                        wlr_scene_buffer_set_opacity(q->sbuf, opacity);
                        q->opacity = opacity;
                    }
                    place_scene_node_in_order(target_layer, &q->sbuf->node, prev_node);
                    if (!q->sbuf->node.enabled) {
                        wlr_scene_node_set_enabled(&q->sbuf->node, true);
                    }
                    prev_node = &q->sbuf->node;
                }
            }
            break;
        }
        default:
            break;
        }
    }

    /* Disable unused retained rects; trim excess above soft cap */
    uint32_t rect_write = 0;
    for (uint32_t i = 0; i < ctx->retained_rect_count; i++) {
        struct hal_retained_rect *r = &ctx->retained_rects[i];
        if (r->used) {
            if (rect_write != i) {
                ctx->retained_rects[rect_write] = *r;
            }
            rect_write++;
        } else if (rect_write < HAL_RETAINED_RECT_SOFT_CAP) {
            if (r->rect && r->rect->node.enabled) {
                wlr_scene_node_set_enabled(&r->rect->node, false);
            }
            if (rect_write != i) {
                ctx->retained_rects[rect_write] = *r;
            }
            rect_write++;
        } else {
            if (r->rect) {
                wlr_scene_node_destroy(&r->rect->node);
            }
        }
    }
    ctx->retained_rect_count = rect_write;

    /* Disable & detach unused retained quads; trim excess above soft cap */
    uint32_t quad_write = 0;
    for (uint32_t i = 0; i < ctx->retained_quad_count; i++) {
        struct hal_retained_quad *q = &ctx->retained_quads[i];
        if (q->used) {
            if (quad_write != i) {
                ctx->retained_quads[quad_write] = *q;
            }
            quad_write++;
        } else if (quad_write < HAL_RETAINED_QUAD_SOFT_CAP) {
            if (q->sbuf) {
                if (q->sbuf->node.enabled) {
                    wlr_scene_node_set_enabled(&q->sbuf->node, false);
                }
                if (q->attached_buf != NULL) {
                    wlr_scene_buffer_set_buffer(q->sbuf, NULL);
                    q->attached_buf = NULL;
                }
            }
            q->tex_handle = HAL_HANDLE_NULL;
            if (quad_write != i) {
                ctx->retained_quads[quad_write] = *q;
            }
            quad_write++;
        } else {
            if (q->sbuf) {
                wlr_scene_node_destroy(&q->sbuf->node);
            }
        }
    }
    ctx->retained_quad_count = quad_write;

    /* Hide mapped surfaces not included in the current Lisp frame packet */
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        struct hal_surface_slot *slot = &ctx->surfaces[i];
        if (slot->in_use && slot->scene_tree && !(slot->is_xwayland && slot->xw_popup) && !surface_placed[i]) {
            if (slot->scene_tree->node.enabled) {
                wlr_scene_node_set_enabled(&slot->scene_tree->node, false);
            }
        }
    }
}

/* --------------------------------------------------------------------------
 * Output Render + Optional Pixel Readback (Screenshot Capture)
 * -------------------------------------------------------------------------- */
void hal_priv_render_output_slot(struct hal_output_slot *oslot) {
    hal_ctx_t *ctx = oslot->ctx;
    if (!oslot->wlr_output->enabled) return;
    apply_frame_packet(ctx, false);

    struct wlr_output *out = oslot->wlr_output;
    struct wlr_scene_output *sout = oslot->scene_output;

    uint8_t *dst = NULL;
    uint32_t capacity = 0;
    pthread_mutex_lock(&ctx->cap_lock);
    if (ctx->cap_pending && !ctx->cap_in_progress &&
        (ctx->cap_output == HAL_HANDLE_NULL || ctx->cap_output == oslot->handle)) {
        ctx->cap_in_progress = true;
        dst = ctx->cap_dst;
        capacity = ctx->cap_max_bytes;
    }
    pthread_mutex_unlock(&ctx->cap_lock);

    if (dst) {
        int rc = -1;
        uint32_t width = 0, height = 0;
        struct wlr_output_state state;
        wlr_output_state_init(&state);
        if (wlr_scene_output_build_state(sout, &state, NULL) && state.buffer) {
            int bw = state.buffer->width;
            int bh = state.buffer->height;
            uint64_t needed = (uint64_t)(uint32_t)bw * (uint32_t)bh * 4u;

            if (bw > 0 && bh > 0 && needed <= capacity) {
                struct wlr_texture *tex = wlr_texture_from_buffer(ctx->renderer, state.buffer);
                if (tex) {
                    uint8_t *tmp = malloc(needed);
                    if (tmp) {
                        struct wlr_texture_read_pixels_options opts = {
                            .data = tmp,
                            .format = DRM_FORMAT_ARGB8888,
                            .stride = (uint32_t)bw * 4u,
                            .dst_x = 0,
                            .dst_y = 0,
                        };
                        if (wlr_texture_read_pixels(tex, &opts)) {
                            /* Convert little-endian ARGB8888 (B,G,R,A bytes) -> R,G,B,A */
                            for (uint32_t p = 0; p < needed; p += 4u) {
                                dst[p + 0] = tmp[p + 2];
                                dst[p + 1] = tmp[p + 1];
                                dst[p + 2] = tmp[p + 0];
                                dst[p + 3] = tmp[p + 3];
                            }
                            width = (uint32_t)bw;
                            height = (uint32_t)bh;
                            rc = 0;
                        }
                        free(tmp);
                    }
                    wlr_texture_destroy(tex);
                }
            }
            wlr_output_commit_state(out, &state);
        }
        pthread_mutex_lock(&ctx->cap_lock);
        ctx->cap_rc = rc;
        ctx->cap_w = width;
        ctx->cap_h = height;
        ctx->cap_pending = false;
        ctx->cap_done = true;
        ctx->cap_in_progress = false;
        pthread_cond_broadcast(&ctx->cap_cond);
        pthread_mutex_unlock(&ctx->cap_lock);
        wlr_output_state_finish(&state);
    } else {
        wlr_scene_output_commit(sout, NULL);
    }

    struct timespec now_ts;
    clock_gettime(CLOCK_MONOTONIC, &now_ts);
    wlr_scene_output_send_frame_done(sout, &now_ts);

    atomic_fetch_add_explicit(&ctx->swap.scanout_count, 1, memory_order_release);
    oslot->frame_seq++;
}

int hal_priv_on_headless_timer(void *data) {
    hal_ctx_t *ctx = data;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            hal_priv_render_output_slot(&ctx->outputs[i]);
        }
    }
    uint32_t hz = ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz : 60u;
    int ms = (int)(1000u / hz);
    if (ms < 1) ms = 1;
    wl_event_source_timer_update(ctx->headless_timer, ms);
    return 0;
}

void hal_priv_drop_scene_buffers(hal_ctx_t *ctx) {
    if (ctx->retained_quads) {
        for (uint32_t i = 0; i < ctx->retained_quad_count; i++) {
            struct hal_retained_quad *q = &ctx->retained_quads[i];
            if (q->sbuf && q->attached_buf != NULL) {
                wlr_scene_buffer_set_buffer(q->sbuf, NULL);
                q->attached_buf = NULL;
            }
        }
        free(ctx->retained_quads);
        ctx->retained_quads = NULL;
        ctx->retained_quad_count = 0;
        ctx->retained_quad_cap = 0;
    }
    free(ctx->retained_rects);
    ctx->retained_rects = NULL;
    ctx->retained_rect_count = 0;
    ctx->retained_rect_cap = 0;
    ctx->bg_color_valid = false;

    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        for (int k = 0; k < 2; k++) {
            if (ctx->textures[i].wlr_bufs[k]) {
                wlr_buffer_drop(&ctx->textures[i].wlr_bufs[k]->base);
                ctx->textures[i].wlr_bufs[k] = NULL;
            }
            if (ctx->textures[i].gpu_bufs[k]) {
                wlr_buffer_drop(ctx->textures[i].gpu_bufs[k]);
                ctx->textures[i].gpu_bufs[k] = NULL;
            }
            ctx->textures[i].buf_dirty[k] = false;
        }
        ctx->textures[i].wlr_buf = NULL;
        ctx->textures[i].active_buf = 0;
        ctx->textures[i].gpu_current_buf = NULL;
        ctx->textures[i].gpu_active = 0;
        ctx->textures[i].gpu_dirty = false;
        ctx->textures[i].is_gpu_target = false;
    }
}

struct wlr_buffer *hal_priv_find_texture_buffer(hal_ctx_t *ctx, hal_handle_t h) {
    if (!ctx || h == HAL_HANDLE_NULL) return NULL;
    refresh_dirty_textures_on_wlr_thread(ctx);
    return find_texture_buf_locked(ctx, h);
}

void hal_priv_refresh_textures(hal_ctx_t *ctx) {
    bool touched = refresh_dirty_textures_on_wlr_thread(ctx);
    if (touched && !ctx->cfg.headless_p) {
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use && ctx->outputs[i].wlr_output &&
                ctx->outputs[i].wlr_output->enabled) {
                wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
            }
        }
    }
}

void hal_priv_handle_frame_commit(hal_ctx_t *ctx) {
    apply_frame_packet(ctx, false);
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            if (ctx->cfg.headless_p) {
                hal_priv_render_output_slot(&ctx->outputs[i]);
            } else {
                wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
            }
        }
    }
}

void hal_priv_scene_command(hal_ctx_t *ctx, ctrl_msg_t msg) {
    switch (msg.kind) {
    case CTRL_TEXTURE_REFRESH:
    case CTRL_TEXTURE_DESTROY:
        hal_priv_refresh_textures(ctx);
        break;
    case CTRL_FRAME_COMMIT:
        hal_priv_handle_frame_commit(ctx);
        break;
    case CTRL_CAPTURE_REQUEST: {
        pthread_mutex_lock(&ctx->cap_lock);
        hal_handle_t target = ctx->cap_output;
        pthread_mutex_unlock(&ctx->cap_lock);
        struct hal_output_slot *chosen = NULL;
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (!ctx->outputs[i].in_use || !ctx->outputs[i].wlr_output ||
                !ctx->outputs[i].wlr_output->enabled) {
                continue;
            }
            if (target != HAL_HANDLE_NULL) {
                if (ctx->outputs[i].handle == target) {
                    chosen = &ctx->outputs[i];
                    break;
                }
            } else {
                chosen = &ctx->outputs[i];
                break;
            }
        }
        if (chosen) {
            hal_priv_render_output_slot(chosen);
        } else {
            pthread_mutex_lock(&ctx->cap_lock);
            if (ctx->cap_pending && !ctx->cap_in_progress) {
                ctx->cap_rc = -1;
                ctx->cap_w = 0;
                ctx->cap_h = 0;
                ctx->cap_pending = false;
                ctx->cap_done = true;
                pthread_cond_broadcast(&ctx->cap_cond);
            }
            pthread_mutex_unlock(&ctx->cap_lock);
        }
        break;
    }
    default:
        break;
    }
}

hal_handle_t hal_texture_create(hal_ctx_t *ctx, uint32_t width, uint32_t height, uint32_t format) {
    if (!ctx || width == 0 || height == 0) return HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->tex_lock);
    hal_handle_t h = HAL_HANDLE_NULL;
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        if (!ctx->textures[i].in_use && !ctx->textures[i].pending_destroy) {
            struct hal_texture_slot *s = &ctx->textures[i];
            s->argb_pixels = calloc((size_t)width * (size_t)height, 4u);
            if (!s->argb_pixels) break;
            s->in_use = true;
            s->pending_destroy = false;
            s->gen++;
            s->handle = make_handle(s->gen, i);
            s->width = width;
            s->height = height;
            s->format = format;
            s->wlr_buf = NULL;
            s->wlr_bufs[0] = NULL;
            s->wlr_bufs[1] = NULL;
            s->active_buf = 0;
            s->buf_dirty[0] = false;
            s->buf_dirty[1] = false;
            s->buf_dirty_x0[0] = s->buf_dirty_y0[0] = s->buf_dirty_x1[0] = s->buf_dirty_y1[0] = 0;
            s->buf_dirty_x0[1] = s->buf_dirty_y0[1] = s->buf_dirty_x1[1] = s->buf_dirty_y1[1] = 0;
            s->dirty = true;
            s->dirty_box_valid = true;
            s->dirty_x0 = 0;
            s->dirty_y0 = 0;
            s->dirty_x1 = width;
            s->dirty_y1 = height;
            s->is_gpu_target = false;
            s->gpu_bufs[0] = NULL;
            s->gpu_bufs[1] = NULL;
            s->gpu_current_buf = NULL;
            s->gpu_active = 0;
            s->gpu_dirty = false;
            h = s->handle;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    return h;
}

void hal_texture_upload_region(hal_ctx_t *ctx, hal_handle_t texture_id,
                               uint32_t x, uint32_t y, uint32_t w, uint32_t h,
                               const void *pixels, uint32_t stride) {
    if (!ctx || !pixels || w == 0 || h == 0) return;
    const uint8_t *src = pixels;
    bool updated = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *s = find_texture(ctx, texture_id);
    if (s && !s->pending_destroy && !s->is_gpu_target && s->argb_pixels &&
        x <= s->width && w <= s->width - x &&
        y <= s->height && h <= s->height - y) {
        if (s->format == HAL_TEX_FMT_BGRA8888_PREMUL) {
            /* Zero-swizzle fast path: already premultiplied little-endian ARGB8888 (B,G,R,A) */
            size_t row_bytes = (size_t)w * 4u;
            for (uint32_t row = 0; row < h; row++) {
                const uint8_t *sr = src + (size_t)row * (size_t)stride;
                uint8_t *dr = s->argb_pixels + ((size_t)(y + row) * (size_t)s->width + (size_t)x) * 4u;
                memcpy(dr, sr, row_bytes);
            }
        } else {
            for (uint32_t row = 0; row < h; row++) {
                const uint8_t *sr = src + (size_t)row * (size_t)stride;
                uint8_t *dr = s->argb_pixels + ((size_t)(y + row) * (size_t)s->width + (size_t)x) * 4u;
                /* Convert RGBA8 (straight alpha) -> premultiplied little-endian ARGB8888 (B,G,R,A) */
                for (uint32_t col = 0; col < w; col++) {
                    uint32_t r = sr[col * 4u + 0];
                    uint32_t g = sr[col * 4u + 1];
                    uint32_t b = sr[col * 4u + 2];
                    uint32_t a = sr[col * 4u + 3];
                    dr[col * 4u + 0] = (uint8_t)((b * a + 127u) / 255u);
                    dr[col * 4u + 1] = (uint8_t)((g * a + 127u) / 255u);
                    dr[col * 4u + 2] = (uint8_t)((r * a + 127u) / 255u);
                    dr[col * 4u + 3] = (uint8_t)a;
                }
            }
        }
        if (!s->dirty || !s->dirty_box_valid) {
            s->dirty_x0 = x;
            s->dirty_y0 = y;
            s->dirty_x1 = x + w;
            s->dirty_y1 = y + h;
            s->dirty_box_valid = true;
        } else {
            if (x < s->dirty_x0) s->dirty_x0 = x;
            if (y < s->dirty_y0) s->dirty_y0 = y;
            if (x + w > s->dirty_x1) s->dirty_x1 = x + w;
            if (y + h > s->dirty_y1) s->dirty_y1 = y + h;
        }
        s->dirty = true;
        updated = true;
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (updated) {
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        hal_priv_signal_ctrl(ctx);
    }
}

void hal_texture_destroy(hal_ctx_t *ctx, hal_handle_t texture_id) {
    if (!ctx) return;
    bool queued = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *s = find_texture(ctx, texture_id);
    if (s) {
        if (!s->is_gpu_target &&
            s->wlr_buf == NULL && s->wlr_bufs[0] == NULL && s->wlr_bufs[1] == NULL) {
            /* Never materialized as a wlroots buffer yet: reclaim slot immediately. */
            free(s->argb_pixels);
            s->argb_pixels = NULL;
            s->active_buf = 0;
            s->buf_dirty[0] = false;
            s->buf_dirty[1] = false;
            s->dirty = false;
            s->dirty_box_valid = false;
            s->pending_destroy = false;
            s->in_use = false;
        } else {
            s->pending_destroy = true;
            s->dirty = false;
            s->dirty_box_valid = false;
            queued = true;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (queued) {
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        hal_priv_signal_ctrl(ctx);
    }
}

int hal_capture_rgba(hal_ctx_t *ctx, hal_handle_t output_id,
                     uint8_t *out_rgba, uint32_t max_bytes,
                     uint32_t *out_width, uint32_t *out_height) {
    if (!ctx || !out_rgba || !atomic_load(&ctx->running)) return -1;

    pthread_mutex_lock(&ctx->cap_lock);
    if (ctx->cap_dst || ctx->cap_in_progress) {
        pthread_mutex_unlock(&ctx->cap_lock);
        return -1;
    }
    ctx->cap_output = output_id;
    ctx->cap_dst = out_rgba;
    ctx->cap_max_bytes = max_bytes;
    ctx->cap_w = 0;
    ctx->cap_h = 0;
    ctx->cap_rc = -1;
    ctx->cap_done = false;
    ctx->cap_pending = true;
    pthread_mutex_unlock(&ctx->cap_lock);

    ctrl_msg_t msg = { .kind = CTRL_CAPTURE_REQUEST };
    hal_priv_push_ctrl(ctx, msg);

    struct timespec deadline;
    clock_gettime(CLOCK_REALTIME, &deadline);
    deadline.tv_sec += 2;

    pthread_mutex_lock(&ctx->cap_lock);
    while (!ctx->cap_done) {
        if (pthread_cond_timedwait(&ctx->cap_cond, &ctx->cap_lock, &deadline) == ETIMEDOUT && !ctx->cap_done) {
            ctx->cap_pending = false;
            ctx->cap_dst = NULL;
            while (ctx->cap_in_progress)
                pthread_cond_wait(&ctx->cap_cond, &ctx->cap_lock);
            pthread_mutex_unlock(&ctx->cap_lock);
            return -2;
        }
    }
    int rc = ctx->cap_rc;
    if (out_width) *out_width = ctx->cap_w;
    if (out_height) *out_height = ctx->cap_h;
    ctx->cap_dst = NULL;
    pthread_mutex_unlock(&ctx->cap_lock);
    return rc;
}
