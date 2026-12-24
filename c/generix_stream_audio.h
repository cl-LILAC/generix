/*
 * c/generix_stream_audio.h — Low-latency 48 kHz stereo Opus audio transport
 * over QUIC RFC 9221 unreliable datagrams for generix-stream (Milestone 2).
 *
 * Uses dlopen("libpulse-simple.so.0") for PipeWire/PulseAudio capture & playback
 * (zero build-time PulseAudio link dependency), plus direct PCM encode/decode
 * APIs for deterministic headless testing.
 *
 * Wire format per QUIC datagram:
 *   [kms_b2k_audio_opus_t (24 bytes)] [raw Opus packet (<= 1150 bytes)]
 */

#ifndef GENERIX_STREAM_AUDIO_H
#define GENERIX_STREAM_AUDIO_H

#include "hal_kms_bridge_proto.h"
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define GX_AUDIO_RATE          48000u
#define GX_AUDIO_CHANNELS      2u
#define GX_AUDIO_FRAME_SAMPLES 960u  /* 20 ms @ 48 kHz */
#define GX_AUDIO_MAX_DGRAM     1180u

typedef struct gx_audio_tx gx_audio_tx_t;
typedef struct gx_audio_rx gx_audio_rx_t;

/* Create an Opus sender.
 * If capture_pulse is true, spawns a background thread capturing 48 kHz stereo
 * PCM from pulse_source (NULL -> default monitor / auto-created virtual sink).
 * If capture_pulse is false, caller pushes PCM directly via gx_audio_tx_encode_pcm. */
gx_audio_tx_t *gx_audio_tx_create(bool capture_pulse, const char *pulse_source,
                                  uint32_t bitrate_bps);
void           gx_audio_tx_destroy(gx_audio_tx_t *tx);

/* Optional: returns an eventfd signaled when captured Opus datagrams are queued. */
int            gx_audio_tx_wake_fd(const gx_audio_tx_t *tx);

/* Pop next queued datagram ready for gx_quic_send_datagram().
 * Returns byte length (> 0) or 0 if queue empty. */
uint32_t       gx_audio_tx_pop_dgram(gx_audio_tx_t *tx, uint8_t *out_buf, uint32_t cap);

/* Direct synchronous encode of one 960-sample stereo int16 PCM frame into a
 * wire datagram (kms_b2k_audio_opus_t + Opus payload). Returns total bytes or -1. */
int            gx_audio_tx_encode_pcm(gx_audio_tx_t *tx,
                                      const int16_t *pcm_interleaved_960,
                                      uint8_t *out_dgram, uint32_t out_cap);

/* Helper: create a per-session PipeWire/PulseAudio null-sink (via pactl if
 * available) so only the remote app's audio (PULSE_SINK=<sink_name>) is captured.
 * Writes sink name and monitor source name; returns module ID (>0) or -1. */
int            gx_audio_create_virtual_sink(const char *tag,
                                            char *out_sink, size_t sink_cap,
                                            char *out_monitor, size_t mon_cap);
void           gx_audio_destroy_virtual_sink(int module_id);

/* Create an Opus receiver.
 * If play_pulse is true, opens PipeWire/PulseAudio playback via dlopen. */
gx_audio_rx_t *gx_audio_rx_create(bool play_pulse, const char *stream_name);
void           gx_audio_rx_destroy(gx_audio_rx_t *rx);

/* Decode one incoming QUIC datagram (handling sequence gaps with Opus PLC) and
 * optionally play to PulseAudio and/or copy decoded PCM to out_pcm (capacity >=
 * GX_AUDIO_FRAME_SAMPLES * 2 int16s). Returns decoded sample count per channel or -1. */
int            gx_audio_rx_feed_dgram(gx_audio_rx_t *rx,
                                      const uint8_t *dgram, uint32_t len,
                                      int16_t *out_pcm, uint32_t out_pcm_frames);

uint64_t       gx_audio_rx_packets_received(const gx_audio_rx_t *rx);
uint64_t       gx_audio_rx_plc_frames(const gx_audio_rx_t *rx);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_STREAM_AUDIO_H */
