/*
 * tests/test_generix_quic.c — Standalone loopback verification for libgenerix_quic.so
 *
 * Proves:
 *   1. Ephemeral Ed25519 cert generation & 64-char SHA-256 fingerprint pinning
 *   2. Strict rejection when client presents wrong SHA-256 cert pin
 *   3. Bidirectional control stream message framing (both client->server & server->client)
 *   4. Per-frame unidirectional stream (512 KiB multi-packet frame reassembly)
 *   5. RESET_STREAM cancellation of an in-flight uni-stream without stalling the next frame
 *   6. RFC 9221 unreliable datagrams (Opus audio lane)
 *   7. Client reconnect to the same server endpoint within grace policy
 */

#include "../c/generix_quic.h"

#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static int g_pass = 0;
static int g_fail = 0;

#define CHECK(cond, msg) do { \
    if (cond) { g_pass++; } \
    else { g_fail++; fprintf(stderr, "FAIL: %s (line %d)\n", msg, __LINE__); } \
} while (0)

struct test_peer {
    int      connects;
    int      disconnects;
    int      ctrl_count;
    uint32_t last_ctrl_len;
    uint8_t  last_ctrl[4096];

    int      frame_count;
    uint32_t last_frame_len;
    uint32_t last_frame_sum;

    int      dgram_count;
    uint32_t last_dgram_len;
    uint8_t  last_dgram[256];
};

static void on_conn(void *u) { ((struct test_peer *)u)->connects++; }
static void on_disc(void *u, int r) { (void)r; ((struct test_peer *)u)->disconnects++; }

static void on_ctrl(void *u, const uint8_t *data, uint32_t len) {
    struct test_peer *p = (struct test_peer *)u;
    p->ctrl_count++;
    p->last_ctrl_len = len;
    if (len <= sizeof(p->last_ctrl)) memcpy(p->last_ctrl, data, len);
}

static void on_frame(void *u, int64_t sid, const uint8_t *data, uint32_t len) {
    (void)sid;
    struct test_peer *p = (struct test_peer *)u;
    p->frame_count++;
    p->last_frame_len = len;
    uint32_t sum = 0;
    for (uint32_t i = 0; i < len; i++) sum = (sum * 131u) ^ data[i];
    p->last_frame_sum = sum;
}

static void on_dgram(void *u, const uint8_t *data, uint32_t len) {
    struct test_peer *p = (struct test_peer *)u;
    p->dgram_count++;
    p->last_dgram_len = len;
    if (len <= sizeof(p->last_dgram)) memcpy(p->last_dgram, data, len);
}

static void pump(gx_quic_endpoint_t *a, gx_quic_endpoint_t *b, int steps) {
    for (int i = 0; i < steps; i++) {
        struct pollfd pfds[2];
        pfds[0].fd = gx_quic_fd(a);
        pfds[0].events = POLLIN;
        pfds[1].fd = gx_quic_fd(b);
        pfds[1].events = POLLIN;
        int ta = gx_quic_next_timeout_ms(a);
        int tb = gx_quic_next_timeout_ms(b);
        int t = ta < tb ? ta : tb;
        if (t > 10) t = 10;
        poll(pfds, 2, t);
        gx_quic_step(a);
        gx_quic_step(b);
    }
}

int main(void) {
    CHECK(gx_quic_abi_version() == GX_QUIC_ABI_VERSION, "ABI version matches");

    struct test_peer srv_p = {0}, cli_p = {0};
    gx_quic_config_t scfg = {0};
    scfg.idle_timeout_ms = 15000;
    scfg.allow_reconnect = true;
    scfg.cbs.on_connected = on_conn;
    scfg.cbs.on_disconnected = on_disc;
    scfg.cbs.on_control_msg = on_ctrl;
    scfg.cbs.on_frame_msg = on_frame;
    scfg.cbs.on_datagram = on_dgram;
    scfg.user_data = &srv_p;

    uint16_t port = 0;
    char pin[65] = {0};
    gx_quic_endpoint_t *srv = gx_quic_server_create("127.0.0.1", 0, &scfg, &port, pin, sizeof(pin));
    CHECK(srv != NULL, "server created");
    if (!srv) { printf("test_generix_quic: %d passed, %d failed\n", g_pass, g_fail); return 1; }
    CHECK(port > 0, "ephemeral UDP port bound");
    CHECK(strlen(pin) == 64u, "64-char SHA-256 cert fingerprint generated");

    /* 1. Wrong pin must fail closed */
    char bad_pin[65];
    memcpy(bad_pin, pin, 65);
    bad_pin[0] = (bad_pin[0] == 'a') ? 'b' : 'a';
    struct test_peer bad_p = {0};
    gx_quic_config_t bcfg = scfg;
    bcfg.user_data = &bad_p;
    gx_quic_endpoint_t *bad_cli = gx_quic_client_create("127.0.0.1", port, bad_pin, &bcfg);
    CHECK(bad_cli != NULL, "bad-pin client allocated");
    gx_quic_step(bad_cli);
    pump(srv, bad_cli, 20);
    CHECK(!gx_quic_is_connected(bad_cli), "wrong pin rejected (not connected)");
    CHECK(gx_quic_pin_failed(bad_cli), "wrong pin flagged pin_failed");
    gx_quic_destroy(bad_cli);

    /* 2. Valid pinned client handshake */
    gx_quic_config_t ccfg = scfg;
    ccfg.user_data = &cli_p;
    gx_quic_endpoint_t *cli = gx_quic_client_create("127.0.0.1", port, pin, &ccfg);
    CHECK(cli != NULL, "pinned client created");
    gx_quic_step(cli);
    for (int i = 0; i < 40 && (!gx_quic_is_connected(cli) || !gx_quic_is_connected(srv)); i++) {
        pump(srv, cli, 2);
    }
    CHECK(gx_quic_is_connected(cli) && gx_quic_is_connected(srv), "pinned QUIC TLS 1.3 handshake succeeded");

    /* 3. Bidirectional control stream messages */
    const char *hello = "GXBR-CTRL-HELLO";
    CHECK(gx_quic_send_control(cli, (const uint8_t *)hello, (uint32_t)strlen(hello)) == 0,
          "client queued control msg");
    for (int i = 0; i < 30 && srv_p.ctrl_count == 0; i++) pump(srv, cli, 2);
    CHECK(srv_p.ctrl_count == 1 && srv_p.last_ctrl_len == strlen(hello) &&
          memcmp(srv_p.last_ctrl, hello, strlen(hello)) == 0,
          "server received exact framed control msg");

    const char *reply = "GXBR-CTRL-ACK-FROM-SERVER";
    CHECK(gx_quic_send_control(srv, (const uint8_t *)reply, (uint32_t)strlen(reply)) == 0,
          "server queued control msg");
    for (int i = 0; i < 30 && cli_p.ctrl_count == 0; i++) pump(srv, cli, 2);
    CHECK(cli_p.ctrl_count == 1 && cli_p.last_ctrl_len == strlen(reply) &&
          memcmp(cli_p.last_ctrl, reply, strlen(reply)) == 0,
          "client received exact framed control reply");

    /* 4. Per-frame unidirectional stream (512 KiB) */
    uint32_t flen = 512u * 1024u;
    uint8_t *fbuf = (uint8_t *)malloc(flen);
    uint32_t expect_sum = 0;
    for (uint32_t i = 0; i < flen; i++) {
        fbuf[i] = (uint8_t)((i * 73u + 19u) & 0xFFu);
        expect_sum = (expect_sum * 131u) ^ fbuf[i];
    }
    int64_t fsid = -1;
    CHECK(gx_quic_send_frame(srv, fbuf, flen, &fsid) == 0 && fsid >= 0,
          "server opened per-frame uni stream");
    for (int i = 0; i < 200 && cli_p.frame_count == 0; i++) pump(srv, cli, 3);
    CHECK(cli_p.frame_count == 1 && cli_p.last_frame_len == flen &&
          cli_p.last_frame_sum == expect_sum,
          "client reassembled 512 KiB frame bit-for-bit");

    /* 5. RESET_STREAM on stale frame + fresh frame still delivers */
    int64_t stale_sid = -1;
    CHECK(gx_quic_send_frame(srv, fbuf, flen, &stale_sid) == 0, "queued stale frame");
    CHECK(gx_quic_reset_stream(srv, stale_sid, 0x42) == 0, "RESET_STREAM on stale frame");
    uint8_t fresh[128];
    uint32_t fresh_sum = 0;
    for (uint32_t i = 0; i < sizeof(fresh); i++) {
        fresh[i] = (uint8_t)(i ^ 0x5Au);
        fresh_sum = (fresh_sum * 131u) ^ fresh[i];
    }
    CHECK(gx_quic_send_frame(srv, fresh, sizeof(fresh), NULL) == 0, "queued fresh frame after reset");
    for (int i = 0; i < 60 && cli_p.frame_count < 2; i++) pump(srv, cli, 2);
    CHECK(cli_p.frame_count == 2 && cli_p.last_frame_len == sizeof(fresh) &&
          cli_p.last_frame_sum == fresh_sum,
          "fresh frame arrived cleanly without HoL stall after RESET_STREAM");

    /* 6. RFC 9221 unreliable datagram (Opus audio lane) */
    const char *opus = "OPUS-20MS-PACKET";
    CHECK(gx_quic_send_datagram(srv, (const uint8_t *)opus, (uint32_t)strlen(opus)) == 0,
          "server queued QUIC datagram");
    for (int i = 0; i < 30 && cli_p.dgram_count == 0; i++) pump(srv, cli, 2);
    CHECK(cli_p.dgram_count == 1 && cli_p.last_dgram_len == strlen(opus) &&
          memcmp(cli_p.last_dgram, opus, strlen(opus)) == 0,
          "client received RFC 9221 datagram");

    /* 7. Client reconnect to same server (grace window resilience) */
    int prev_srv_conn = srv_p.connects;
    CHECK(gx_quic_client_reconnect(cli) == 0, "client initiated reconnect");
    gx_quic_step(cli);
    for (int i = 0; i < 40 && (!gx_quic_is_connected(cli) || srv_p.connects <= prev_srv_conn); i++) {
        pump(srv, cli, 2);
    }
    CHECK(gx_quic_is_connected(cli) && srv_p.connects > prev_srv_conn,
          "client reconnected cleanly to live server");

    free(fbuf);
    gx_quic_close(cli, 0);
    pump(srv, cli, 5);
    gx_quic_destroy(cli);
    gx_quic_destroy(srv);

    printf("test_generix_quic: %d passed, %d failed\n", g_pass, g_fail);
    return g_fail ? 1 : 0;
}
