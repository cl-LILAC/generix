/* No display socket, clients, input devices or background thread. Drive
 * publication and pipe completion in a chosen order on an isolated seat. */
#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"
#include <assert.h>
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <unistd.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_seat.h>

static int writer = -1;
static void hold_send(struct wlr_data_source *source, const char *mime, int32_t fd) {
    (void)source;
    assert(!strcmp(mime, "text/plain") && writer == -1);
    writer = fd;
}

static struct wlr_data_source *offer(const char *mime) {
    static const struct wlr_data_source_impl impl = { .send = hold_send };
    struct wlr_data_source *source = calloc(1, sizeof(*source));
    assert(source);
    wlr_data_source_init(source, &impl);
    char **entry = wl_array_add(&source->mime_types, sizeof(*entry));
    assert(entry);
    *entry = strdup(mime);
    assert(*entry);
    return source;
}

static void select_source(hal_ctx_t *ctx, struct wlr_data_source *source) {
    struct wlr_seat_request_set_selection_event ev = {
        .source = source, .serial = wl_display_next_serial(ctx->wl_display)
    };
    wl_signal_emit_mutable(&ctx->seat->events.request_set_selection, &ev);
    assert(ctx->seat->selection_source == source);
}

static void finish_text(hal_ctx_t *ctx, const char *text) {
    assert(writer >= 0);
    assert(write(writer, text, strlen(text)) == (ssize_t)strlen(text));
    close(writer);
    writer = -1;
    assert(wl_event_loop_dispatch(ctx->wl_event_loop, 0) == 0);
    assert(ctx->clip_read_fd == -1);
}

static void dispatch_copy(hal_ctx_t *ctx) {
    assert(ctx->ctrl_tail != ctx->ctrl_head);
    ctrl_msg_t msg = ctx->ctrl_q[ctx->ctrl_tail];
    ctx->ctrl_tail = (ctx->ctrl_tail + 1u) % MAX_CTRL_Q;
    hal_priv_input_command(ctx, msg);
}

static const uint8_t sample[] = {0, 1, 255};
static void expect(hal_ctx_t *ctx, const char *text, bool binary) {
    char buf[64];
    uint8_t data[8];
    assert(hal_clipboard_get_text(ctx, buf, sizeof(buf)) == (int)strlen(text));
    assert(!strcmp(buf, text));
    assert(hal_clipboard_get_data(ctx, "image/png", data, sizeof(data)) == (binary ? 3 : 0));
    if (binary) assert(!memcmp(data, sample, sizeof(sample)));
}

/* Keep the read end idle until the compositor handles a different copy.
 * A blocking send here would stall the entire Wayland dispatch thread. */
static void slow_reader(hal_ctx_t *ctx) {
    enum { size = 2 * 1024 * 1024 };
    uint8_t *payload = malloc(size);
    assert(payload);
    for (size_t i = 0; i < size; ++i) payload[i] = (uint8_t)(i + i / 251);
    assert(hal_clipboard_set_data(ctx, "image/png", payload, size) == size);
    dispatch_copy(ctx);
    int fds[2];
    assert(!pipe(fds));
    assert(!fcntl(fds[0], F_SETFL, O_NONBLOCK));
    alarm(5);
    wlr_data_source_send(ctx->seat->selection_source, "image/png", fds[1]);
    assert(hal_clipboard_set_text(ctx, "next", 4) == 4);
    dispatch_copy(ctx);
    expect(ctx, "next", false);
    size_t got = 0;
    for (;;) {
        assert(!wl_event_loop_dispatch(ctx->wl_event_loop, 0));
        uint8_t block[8192];
        ssize_t n = read(fds[0], block, sizeof(block));
        if (n < 0) {
            assert(errno == EAGAIN);
            continue;
        }
        if (!n) break;
        assert(got + (size_t)n <= size && !memcmp(payload + got, block, n));
        got += n;
    }
    assert(got == size);
    close(fds[0]);
    /* A client may also disappear before its first read. */
    assert(!pipe(fds));
    close(fds[0]);
    assert(signal(SIGPIPE, SIG_DFL) != SIG_ERR);
    wlr_data_source_send(ctx->seat->selection_source, "text/plain", fds[1]);
    assert(!wl_event_loop_dispatch(ctx->wl_event_loop, 0));
    expect(ctx, "next", false);
    /* A stalled client cannot retain unbounded pending requests. Shut
     * the compositor down with all slots occupied and no client reads. */
    assert(hal_clipboard_set_data(ctx, "image/png", payload, size) == size);
    free(payload);
    dispatch_copy(ctx);
    int readers[5];
    for (int i = 0; i < 5; ++i) {
        assert(!pipe(fds));
        readers[i] = fds[0];
        wlr_data_source_send(ctx->seat->selection_source, "image/png", fds[1]);
    }
    assert(wl_list_length(&ctx->clip_writes) == 4);
    char c;
    assert(read(readers[4], &c, 1) == 0);
    hal_priv_cancel_clip_writes(ctx);
    for (int i = 0; i < 5; ++i) close(readers[i]);
    alarm(0);
}

static void import_limit(hal_ctx_t *ctx, size_t count) {
    char block[512];
    memset(block, 'a', sizeof(block));
    select_source(ctx, offer("text/plain"));
    size_t remaining = count;
    while (remaining) {
        size_t n = remaining > sizeof(block) ? sizeof(block) : remaining;
        assert(write(writer, block, n) == (ssize_t)n);
        assert(!wl_event_loop_dispatch(ctx->wl_event_loop, 0));
        expect(ctx, "", false); /* even the last byte alone does not imply EOF */
        remaining -= n;
    }
    close(writer);
    writer = -1;
    assert(!wl_event_loop_dispatch(ctx->wl_event_loop, 0));
    assert(ctx->clip_read_fd == -1);
    char buf[65536];
    assert(hal_clipboard_get_text(ctx, buf, sizeof(buf)) == (count == 65535 ? 65535 : 0));
}

static void history(hal_ctx_t *ctx) {
    char buf[64];
    select_source(ctx, offer("text/plain"));
    finish_text(ctx, "off");
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);
    select_source(ctx, offer("text/plain"));
    assert(!hal_clipboard_watch_external(ctx, 1));
    finish_text(ctx, "before consent");
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);

    struct wlr_data_source *private = offer("text/plain");
    char **hint = wl_array_add(&private->mime_types, sizeof(*hint));
    assert(hint);
    *hint = strdup("x-kde-passwordManagerHint");
    select_source(ctx, private);
    finish_text(ctx, "private");
    expect(ctx, "private", false);
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);
    assert(hal_clipboard_set_text(ctx, "vault", 5) == 5);
    dispatch_copy(ctx);
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);

    select_source(ctx, offer("text/plain"));
    finish_text(ctx, "first");
    select_source(ctx, offer("text/plain"));
    finish_text(ctx, "second");
    assert(hal_clipboard_take_external(ctx, buf, 1) < 0);
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 5 && !memcmp(buf, "first", 5));
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 6 && !memcmp(buf, "second", 6));
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);
    expect(ctx, "second", false);

    select_source(ctx, offer("text/plain"));
    finish_text(ctx, "queued");
    select_source(ctx, offer("text/plain"));
    assert(!hal_clipboard_watch_external(ctx, 0));
    assert(!hal_clipboard_watch_external(ctx, 1));
    finish_text(ctx, "during pause");
    expect(ctx, "during pause", false);
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);
    select_source(ctx, offer("text/plain"));
    assert(hal_clipboard_set_text(ctx, "new", 3) == 3);
    finish_text(ctx, "late");
    dispatch_copy(ctx);
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);
    for (unsigned i = 0; i <= MAX_CLIP_HISTORY; ++i) {
        select_source(ctx, offer("text/plain"));
        finish_text(ctx, i == 0 ? "old" : "new");
    }
    for (unsigned i = 0; i < MAX_CLIP_HISTORY; ++i)
        assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 3 && !memcmp(buf, "new", 3));
    assert(hal_clipboard_take_external(ctx, buf, sizeof(buf)) == 0);
    assert(!hal_clipboard_watch_external(ctx, 0));
}

int main(void) {
    hal_ctx_t *ctx = calloc(1, sizeof(*ctx));
    assert(ctx);
    ctx->clip_read_fd = -1;
    ctx->ctrl_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    assert(ctx->ctrl_fd >= 0);
    ctx->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    assert(ctx->wake_fd >= 0);
    assert(!pthread_mutex_init(&ctx->ctrl_lock, NULL));
    assert(!pthread_mutex_init(&ctx->clip_lock, NULL));
    ctx->wl_display = wl_display_create();
    assert(ctx->wl_display);
    ctx->wl_event_loop = wl_display_get_event_loop(ctx->wl_display);
    ctx->seat = wlr_seat_create(ctx->wl_display, "test");
    assert(ctx->seat);
    hal_priv_init_clipboard(ctx);

    assert(hal_clipboard_set_text(ctx, "first", 5) == 5);
    assert(hal_clipboard_set_data(ctx, "", sample, 3) < 0);
    expect(ctx, "first", false);
    assert(hal_clipboard_set_data(ctx, "image/png", sample, 3) == 3);
    expect(ctx, "", true);
    dispatch_copy(ctx); /* stale text publication */
    assert(!ctx->seat->selection_source);
    dispatch_copy(ctx);
    assert(ctx->seat->selection_source);
    assert(!strcmp(*(char **)ctx->seat->selection_source->mime_types.data, "image/png"));

    select_source(ctx, offer("text/plain"));
    expect(ctx, "", false);
    assert(hal_clipboard_set_data(ctx, "image/png", sample, 3) == 3);
    finish_text(ctx, "late reply"); /* EOF beats queued publication */
    expect(ctx, "", true);
    struct wlr_data_source *other = offer("application/octet-stream");
    select_source(ctx, other);
    dispatch_copy(ctx); /* stale PNG cannot reclaim the seat */
    assert(ctx->seat->selection_source == other);
    expect(ctx, "", false);

    assert(hal_clipboard_set_text(ctx, "second", 6) == 6);
    dispatch_copy(ctx);
    select_source(ctx, offer("text/plain"));
    expect(ctx, "", false);
    finish_text(ctx, "foreign");
    expect(ctx, "foreign", false);
    wlr_data_source_destroy(ctx->seat->selection_source);
    expect(ctx, "", false);

    assert(hal_clipboard_set_data(ctx, "image/png", sample, 3) == 3);
    select_source(ctx, NULL);
    dispatch_copy(ctx);
    expect(ctx, "", false);
    assert(hal_clipboard_set_text(ctx, "keep", 4) == 4);
    uint32_t head = ctx->ctrl_head;
    ctx->ctrl_head = (ctx->ctrl_tail + MAX_CTRL_Q - 1u) % MAX_CTRL_Q;
    assert(hal_clipboard_set_data(ctx, "image/png", sample, 3) < 0);
    ctx->ctrl_head = head;
    dispatch_copy(ctx);
    expect(ctx, "keep", false);

    select_source(ctx, offer("text/plain"));
    assert(hal_clipboard_set_text(ctx, "new", 3) == 3);
    dispatch_copy(ctx); /* publication beats EOF */
    assert(ctx->clip_read_fd == -1);
    close(writer);
    writer = -1;
    expect(ctx, "new", false);
    import_limit(ctx, 65535);
    import_limit(ctx, 65536);
    history(ctx);
    slow_reader(ctx);
    assert(wl_list_empty(&ctx->clip_writes));
    hal_priv_stop_watching_clip(ctx);
    hal_priv_cancel_clip_writes(ctx);
    wl_list_remove(&ctx->request_set_selection.link);
    wl_display_destroy(ctx->wl_display);
    close(ctx->ctrl_fd);
    close(ctx->wake_fd);
    pthread_mutex_lock(&ctx->clip_lock);
    hal_priv_clear_clip_locked(ctx);
    pthread_mutex_unlock(&ctx->clip_lock);
    pthread_mutex_destroy(&ctx->ctrl_lock);
    pthread_mutex_destroy(&ctx->clip_lock);
    free(ctx);
    return 0;
}
