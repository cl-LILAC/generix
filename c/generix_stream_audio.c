/*
 * c/generix_stream_audio.c — Low-latency Opus audio over QUIC datagrams
 * with dlopen("libpulse-simple.so.0") PipeWire/PulseAudio integration.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_stream_audio.h"

#include <dlfcn.h>
#include <errno.h>
#include <opus/opus.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <unistd.h>

/* Minimal ABI-compatible PulseAudio simple structs (matches pulse/simple.h) */
typedef struct pa_simple pa_simple_t;

typedef struct gx_pa_sample_spec {
    int      format;   /* PA_SAMPLE_S16LE = 3 */
    uint32_t rate;
    uint8_t  channels;
} gx_pa_sample_spec_t;

typedef struct gx_pa_buffer_attr {
    uint32_t maxlength;
    uint32_t tlength;
    uint32_t prebuf;
    uint32_t minreq;
    uint32_t fragsize;
} gx_pa_buffer_attr_t;

#define GX_PA_STREAM_PLAYBACK 1
#define GX_PA_STREAM_RECORD   2
#define GX_PA_SAMPLE_S16LE    3

typedef pa_simple_t *(*fn_pa_simple_new)(const char *, const char *, int, const char *,
                                         const char *, const gx_pa_sample_spec_t *,
                                         const void *, const gx_pa_buffer_attr_t *, int *);
typedef int          (*fn_pa_simple_read)(pa_simple_t *, void *, size_t, int *);
typedef int          (*fn_pa_simple_write)(pa_simple_t *, const void *, size_t, int *);
typedef void         (*fn_pa_simple_free)(pa_simple_t *);

struct gx_pa_vtbl {
    void               *dl;
    fn_pa_simple_new    pa_new;
    fn_pa_simple_read   pa_read;
    fn_pa_simple_write  pa_write;
    fn_pa_simple_free   pa_free;
};

static bool load_pulse_simple(struct gx_pa_vtbl *v) {
    memset(v, 0, sizeof(*v));
    v->dl = dlopen("libpulse-simple.so.0", RTLD_LAZY | RTLD_LOCAL);
    if (!v->dl) return false;
    v->pa_new   = (fn_pa_simple_new)dlsym(v->dl, "pa_simple_new");
    v->pa_read  = (fn_pa_simple_read)dlsym(v->dl, "pa_simple_read");
    v->pa_write = (fn_pa_simple_write)dlsym(v->dl, "pa_simple_write");
    v->pa_free  = (fn_pa_simple_free)dlsym(v->dl, "pa_simple_free");
    if (!v->pa_new || !v->pa_read || !v->pa_write || !v->pa_free) {
        dlclose(v->dl);
        memset(v, 0, sizeof(*v));
        return false;
    }
    return true;
}

static void unload_pulse_simple(struct gx_pa_vtbl *v) {
    if (v && v->dl) {
        dlclose(v->dl);
        memset(v, 0, sizeof(*v));
    }
}

#define GX_AUDIO_Q_CAP 32u /* power of 2 */
#define GX_AUDIO_Q_MASK (GX_AUDIO_Q_CAP - 1u)

struct gx_audio_pkt {
    uint32_t len;
    uint8_t  data[GX_AUDIO_MAX_DGRAM];
};

struct gx_audio_tx {
    OpusEncoder        *enc;
    uint64_t            seq;
    int                 wake_fd;

    struct gx_audio_pkt ring[GX_AUDIO_Q_CAP];
    _Atomic uint32_t    rpos;
    _Atomic uint32_t    wpos;

    bool                has_thread;
    _Atomic bool        stop_req;
    pthread_t           thread;
    struct gx_pa_vtbl   pa;
    pa_simple_t        *pa_rec;
};

struct gx_audio_rx {
    OpusDecoder        *dec;
    bool                has_last_seq;
    uint64_t            last_seq;
    uint64_t            rx_packets;
    uint64_t            plc_frames;

    struct gx_pa_vtbl   pa;
    pa_simple_t        *pa_play;
};

static int encode_frame_into_dgram(gx_audio_tx_t *tx, const int16_t *pcm,
                                   uint8_t *out_dgram, uint32_t out_cap) {
    if (!tx || !tx->enc || !pcm || !out_dgram ||
        out_cap <= sizeof(kms_b2k_audio_opus_t) + 16u) {
        return -1;
    }
    uint32_t max_payload = out_cap - (uint32_t)sizeof(kms_b2k_audio_opus_t);
    int n = opus_encode(tx->enc, pcm, (int)GX_AUDIO_FRAME_SAMPLES,
                        out_dgram + sizeof(kms_b2k_audio_opus_t), (opus_int32)max_payload);
    if (n <= 0) return -1;

    kms_b2k_audio_opus_t hdr;
    memset(&hdr, 0, sizeof(hdr));
    hdr.sample_rate = GX_AUDIO_RATE;
    hdr.channels = (uint16_t)GX_AUDIO_CHANNELS;
    hdr.frame_samples = (uint16_t)GX_AUDIO_FRAME_SAMPLES;
    hdr.seq = ++tx->seq;
    hdr.payload_len = (uint32_t)n;
    memcpy(out_dgram, &hdr, sizeof(hdr));
    return (int)(sizeof(hdr) + (size_t)n);
}

static void *audio_capture_thread(void *arg) {
    gx_audio_tx_t *tx = (gx_audio_tx_t *)arg;
    int16_t pcm[GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS];
    uint8_t dgram[GX_AUDIO_MAX_DGRAM];

    while (!atomic_load_explicit(&tx->stop_req, memory_order_acquire)) {
        int pa_err = 0;
        if (tx->pa.pa_read(tx->pa_rec, pcm, sizeof(pcm), &pa_err) < 0) {
            break;
        }
        /* Skip pure silence frames so idle windows transmit 0 audio datagrams! */
        bool non_zero = false;
        for (size_t i = 0; i < GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS; i++) {
            if (pcm[i] > 2 || pcm[i] < -2) { non_zero = true; break; }
        }
        if (!non_zero) continue;

        int len = encode_frame_into_dgram(tx, pcm, dgram, sizeof(dgram));
        if (len <= 0) continue;

        uint32_t w = atomic_load_explicit(&tx->wpos, memory_order_relaxed);
        uint32_t r = atomic_load_explicit(&tx->rpos, memory_order_acquire);
        if ((w - r) >= GX_AUDIO_Q_CAP) {
            /* Drop oldest if consumer stalled */
            atomic_store_explicit(&tx->rpos, r + 1u, memory_order_release);
        }
        struct gx_audio_pkt *slot = &tx->ring[w & GX_AUDIO_Q_MASK];
        slot->len = (uint32_t)len;
        memcpy(slot->data, dgram, (size_t)len);
        atomic_store_explicit(&tx->wpos, w + 1u, memory_order_release);

        if (tx->wake_fd >= 0) {
            uint64_t one = 1;
            if (write(tx->wake_fd, &one, sizeof(one)) < 0) {}
        }
    }
    return NULL;
}

gx_audio_tx_t *gx_audio_tx_create(bool capture_pulse, const char *pulse_source,
                                  uint32_t bitrate_bps) {
    int err = 0;
    OpusEncoder *enc = opus_encoder_create((opus_int32)GX_AUDIO_RATE,
                                           (int)GX_AUDIO_CHANNELS,
                                           OPUS_APPLICATION_RESTRICTED_LOWDELAY, &err);
    if (!enc || err != OPUS_OK) return NULL;

    opus_encoder_ctl(enc, OPUS_SET_BITRATE(bitrate_bps ? (opus_int32)bitrate_bps : 96000));
    opus_encoder_ctl(enc, OPUS_SET_COMPLEXITY(5));
    opus_encoder_ctl(enc, OPUS_SET_INBAND_FEC(1));

    gx_audio_tx_t *tx = (gx_audio_tx_t *)calloc(1, sizeof(*tx));
    if (!tx) { opus_encoder_destroy(enc); return NULL; }
    tx->enc = enc;
    tx->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);

    if (capture_pulse && load_pulse_simple(&tx->pa)) {
        gx_pa_sample_spec_t ss = { GX_PA_SAMPLE_S16LE, GX_AUDIO_RATE, (uint8_t)GX_AUDIO_CHANNELS };
        uint32_t frag = GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS * sizeof(int16_t);
        gx_pa_buffer_attr_t ba = { (uint32_t)-1, (uint32_t)-1, (uint32_t)-1, (uint32_t)-1, frag };
        int pa_err = 0;
        tx->pa_rec = tx->pa.pa_new(NULL, "generix-stream", GX_PA_STREAM_RECORD,
                                   pulse_source, "remote-audio-capture",
                                   &ss, NULL, &ba, &pa_err);
        if (tx->pa_rec) {
            if (pthread_create(&tx->thread, NULL, audio_capture_thread, tx) == 0) {
                tx->has_thread = true;
            } else {
                tx->pa.pa_free(tx->pa_rec);
                tx->pa_rec = NULL;
            }
        }
    }
    return tx;
}

void gx_audio_tx_destroy(gx_audio_tx_t *tx) {
    if (!tx) return;
    atomic_store_explicit(&tx->stop_req, true, memory_order_release);
    if (tx->has_thread) {
        pthread_cancel(tx->thread);
        pthread_join(tx->thread, NULL);
        tx->has_thread = false;
    }
    if (tx->pa_rec) {
        tx->pa.pa_free(tx->pa_rec);
        tx->pa_rec = NULL;
    }
    unload_pulse_simple(&tx->pa);
    if (tx->wake_fd >= 0) close(tx->wake_fd);
    if (tx->enc) opus_encoder_destroy(tx->enc);
    free(tx);
}

int gx_audio_tx_wake_fd(const gx_audio_tx_t *tx) {
    return tx ? tx->wake_fd : -1;
}

uint32_t gx_audio_tx_pop_dgram(gx_audio_tx_t *tx, uint8_t *out_buf, uint32_t cap) {
    if (!tx || !out_buf) return 0;
    if (tx->wake_fd >= 0) {
        uint64_t val = 0;
        if (read(tx->wake_fd, &val, sizeof(val)) < 0) {}
    }
    uint32_t r = atomic_load_explicit(&tx->rpos, memory_order_relaxed);
    uint32_t w = atomic_load_explicit(&tx->wpos, memory_order_acquire);
    if (r == w) return 0;
    struct gx_audio_pkt *slot = &tx->ring[r & GX_AUDIO_Q_MASK];
    uint32_t len = slot->len;
    if (len <= cap) {
        memcpy(out_buf, slot->data, len);
    } else {
        len = 0;
    }
    atomic_store_explicit(&tx->rpos, r + 1u, memory_order_release);
    return len;
}

int gx_audio_tx_encode_pcm(gx_audio_tx_t *tx,
                           const int16_t *pcm_interleaved_960,
                           uint8_t *out_dgram, uint32_t out_cap) {
    return encode_frame_into_dgram(tx, pcm_interleaved_960, out_dgram, out_cap);
}

int gx_audio_create_virtual_sink(const char *tag,
                                 char *out_sink, size_t sink_cap,
                                 char *out_monitor, size_t mon_cap) {
    if (!tag || !out_sink || !out_monitor) return -1;
    snprintf(out_sink, sink_cap, "gx_stream_%s", tag);
    snprintf(out_monitor, mon_cap, "gx_stream_%s.monitor", tag);
    char cmd[512];
    snprintf(cmd, sizeof(cmd),
             "pactl load-module module-null-sink sink_name=%s "
             "sink_properties=device.description=GenerixStream_%s 2>/dev/null",
             out_sink, tag);
    FILE *fp = popen(cmd, "r");
    if (!fp) return -1;
    int mod_id = -1;
    if (fscanf(fp, "%d", &mod_id) != 1) mod_id = -1;
    pclose(fp);
    return mod_id;
}

void gx_audio_destroy_virtual_sink(int module_id) {
    if (module_id <= 0) return;
    char cmd[128];
    snprintf(cmd, sizeof(cmd), "pactl unload-module %d >/dev/null 2>&1", module_id);
    if (system(cmd) != 0) {}
}

/* --------------------------------------------------------------------------
 * Receiver (Opus decode + PLC + optional PipeWire/PulseAudio playback)
 * -------------------------------------------------------------------------- */
gx_audio_rx_t *gx_audio_rx_create(bool play_pulse, const char *stream_name) {
    int err = 0;
    OpusDecoder *dec = opus_decoder_create((opus_int32)GX_AUDIO_RATE,
                                           (int)GX_AUDIO_CHANNELS, &err);
    if (!dec || err != OPUS_OK) return NULL;

    gx_audio_rx_t *rx = (gx_audio_rx_t *)calloc(1, sizeof(*rx));
    if (!rx) { opus_decoder_destroy(dec); return NULL; }
    rx->dec = dec;

    if (play_pulse && load_pulse_simple(&rx->pa)) {
        gx_pa_sample_spec_t ss = { GX_PA_SAMPLE_S16LE, GX_AUDIO_RATE, (uint8_t)GX_AUDIO_CHANNELS };
        uint32_t tlen = GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS * sizeof(int16_t) * 2u;
        gx_pa_buffer_attr_t ba = { tlen * 2u, tlen, (uint32_t)-1, tlen / 2u, (uint32_t)-1 };
        int pa_err = 0;
        rx->pa_play = rx->pa.pa_new(NULL, "generix-stream", GX_PA_STREAM_PLAYBACK,
                                    NULL, (stream_name && stream_name[0]) ? stream_name : "remote-audio",
                                    &ss, NULL, &ba, &pa_err);
    }
    return rx;
}

void gx_audio_rx_destroy(gx_audio_rx_t *rx) {
    if (!rx) return;
    if (rx->pa_play) {
        rx->pa.pa_free(rx->pa_play);
        rx->pa_play = NULL;
    }
    unload_pulse_simple(&rx->pa);
    if (rx->dec) opus_decoder_destroy(rx->dec);
    free(rx);
}

int gx_audio_rx_feed_dgram(gx_audio_rx_t *rx,
                           const uint8_t *dgram, uint32_t len,
                           int16_t *out_pcm, uint32_t out_pcm_frames) {
    if (!rx || !rx->dec || !dgram || len <= sizeof(kms_b2k_audio_opus_t)) return -1;

    kms_b2k_audio_opus_t hdr;
    memcpy(&hdr, dgram, sizeof(hdr));
    if (hdr.sample_rate != GX_AUDIO_RATE || hdr.channels != GX_AUDIO_CHANNELS ||
        hdr.payload_len == 0 || sizeof(hdr) + hdr.payload_len > len) {
        return -1;
    }

    int16_t tmp_pcm[GX_AUDIO_FRAME_SAMPLES * GX_AUDIO_CHANNELS];

    /* Handle missing packets with Opus Packet Loss Concealment (capped at 3 frames) */
    if (rx->has_last_seq && hdr.seq > rx->last_seq + 1u) {
        uint64_t lost = hdr.seq - (rx->last_seq + 1u);
        if (lost > 3u) lost = 3u;
        for (uint64_t i = 0; i < lost; i++) {
            int plc_n = opus_decode(rx->dec, NULL, 0, tmp_pcm, (int)GX_AUDIO_FRAME_SAMPLES, 0);
            if (plc_n > 0) {
                rx->plc_frames++;
                if (rx->pa_play) {
                    int pa_err = 0;
                    rx->pa.pa_write(rx->pa_play, tmp_pcm,
                                    (size_t)plc_n * GX_AUDIO_CHANNELS * sizeof(int16_t), &pa_err);
                }
            }
        }
    }
    rx->has_last_seq = true;
    rx->last_seq = hdr.seq;

    int decoded = opus_decode(rx->dec,
                              dgram + sizeof(hdr), (opus_int32)hdr.payload_len,
                              tmp_pcm, (int)GX_AUDIO_FRAME_SAMPLES, 0);
    if (decoded <= 0) return -1;
    rx->rx_packets++;

    if (rx->pa_play) {
        int pa_err = 0;
        rx->pa.pa_write(rx->pa_play, tmp_pcm,
                        (size_t)decoded * GX_AUDIO_CHANNELS * sizeof(int16_t), &pa_err);
    }
    if (out_pcm && out_pcm_frames >= (uint32_t)decoded) {
        memcpy(out_pcm, tmp_pcm, (size_t)decoded * GX_AUDIO_CHANNELS * sizeof(int16_t));
    }
    return decoded;
}

uint64_t gx_audio_rx_packets_received(const gx_audio_rx_t *rx) {
    return rx ? rx->rx_packets : 0;
}

uint64_t gx_audio_rx_plc_frames(const gx_audio_rx_t *rx) {
    return rx ? rx->plc_frames : 0;
}
