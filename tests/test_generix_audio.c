/*
 * tests/test_generix_audio.c — End-to-end Opus audio over real QUIC RFC 9221
 * unreliable datagrams (440 Hz stereo tone + simulated dropped packet PLC).
 */

#include "../c/generix_quic.h"
#include "../c/generix_stream_audio.h"

#include <math.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int g_pass = 0;
static int g_fail = 0;

#define CHECK(cond, msg) do { \
    if (cond) { g_pass++; } \
    else { g_fail++; fprintf(stderr, "FAIL: %s (line %d)\n", msg, __LINE__); } \
} while (0)

struct audio_rx_state {
    gx_audio_rx_t *rx;
    double         energy_sum;
    uint64_t       samples_total;
};

static void on_dgram(void *user, const uint8_t *data, uint32_t len) {
    struct audio_rx_state *st = (struct audio_rx_state *)user;
    int16_t pcm[GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS];
    int n = gx_audio_rx_feed_dgram(st->rx, data, len, pcm, GX_AUDIO_FRAME_SAMPLES);
    if (n > 0) {
        for (int i = 0; i < n * 2; i++) {
            double v = (double)pcm[i] / 32768.0;
            st->energy_sum += v * v;
            st->samples_total++;
        }
    }
}

static void pump(gx_quic_endpoint_t *a, gx_quic_endpoint_t *b, int steps) {
    for (int i = 0; i < steps; i++) {
        struct pollfd pfds[2] = {
            { .fd = gx_quic_fd(a), .events = POLLIN },
            { .fd = gx_quic_fd(b), .events = POLLIN },
        };
        poll(pfds, 2, 4);
        gx_quic_step(a);
        gx_quic_step(b);
    }
}

int main(void) {
    gx_audio_tx_t *tx = gx_audio_tx_create(false, NULL, 96000);
    gx_audio_rx_t *rx = gx_audio_rx_create(false, "test");
    CHECK(tx != NULL && rx != NULL, "Opus TX and RX created cleanly");

    struct audio_rx_state rx_st = { .rx = rx, .energy_sum = 0.0, .samples_total = 0 };
    gx_quic_config_t scfg = {0};
    scfg.idle_timeout_ms = 15000;
    gx_quic_config_t ccfg = {0};
    ccfg.idle_timeout_ms = 15000;
    ccfg.cbs.on_datagram = on_dgram;
    ccfg.user_data = &rx_st;

    uint16_t port = 0;
    char pin[65] = {0};
    gx_quic_endpoint_t *srv = gx_quic_server_create("127.0.0.1", 0, &scfg, &port, pin, sizeof(pin));
    gx_quic_endpoint_t *cli = gx_quic_client_create("127.0.0.1", port, pin, &ccfg);
    gx_quic_step(cli);
    for (int i = 0; i < 40 && (!gx_quic_is_connected(cli) || !gx_quic_is_connected(srv)); i++) {
        pump(srv, cli, 2);
    }
    CHECK(gx_quic_is_connected(cli) && gx_quic_is_connected(srv), "QUIC datagram channel connected");

    /* Send 10 frames (200 ms) of 440 Hz stereo sine wave, dropping frame #4 to test PLC! */
    int16_t pcm[GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS];
    uint8_t dgram[GX_AUDIO_MAX_DGRAM];
    double phase = 0.0;
    const double step = 2.0 * 3.14159265358979323846 * 440.0 / (double)GX_AUDIO_RATE;

    for (int f = 0; f < 10; f++) {
        for (uint32_t i = 0; i < GX_AUDIO_FRAME_SAMPLES; i++) {
            int16_t s = (int16_t)(sin(phase) * 16000.0);
            pcm[i * 2u] = s;
            pcm[i * 2u + 1u] = s;
            phase += step;
        }
        int len = gx_audio_tx_encode_pcm(tx, pcm, dgram, sizeof(dgram));
        CHECK(len > (int)sizeof(kms_b2k_audio_opus_t) && len < 600, "Opus 20ms packet fits well inside QUIC MTU");
        if (f == 4) continue; /* simulate 1 dropped datagram */
        CHECK(gx_quic_send_datagram(srv, dgram, (uint32_t)len) == 0, "queued Opus datagram");
        pump(srv, cli, 4);
    }
    pump(srv, cli, 20);

    CHECK(gx_audio_rx_packets_received(rx) == 9u, "received all 9 transmitted Opus datagrams over QUIC");
    CHECK(gx_audio_rx_plc_frames(rx) == 1u, "Opus PLC concealed the 1 dropped datagram cleanly");
    double rms = rx_st.samples_total ? sqrt(rx_st.energy_sum / (double)rx_st.samples_total) : 0.0;
    CHECK(rms > 0.20 && rms < 0.60, "decoded 440 Hz stereo sine wave RMS energy intact");

    gx_quic_close(cli, 0);
    pump(srv, cli, 4);
    gx_quic_destroy(cli);
    gx_quic_destroy(srv);
    gx_audio_rx_destroy(rx);
    gx_audio_tx_destroy(tx);

    printf("test_generix_audio: %d passed, %d failed (rms=%.3f)\n", g_pass, g_fail, rms);
    return g_fail ? 1 : 0;
}
