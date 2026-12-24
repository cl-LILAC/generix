/*
 * c/generix_quic.h — Clean C11 QUIC transport shim for Generix
 * (libgenerix_quic.so, wrapping libngtcp2 + GnuTLS).
 *
 * Designed for Media-over-QUIC / GXBR v2 rootless window streaming:
 *   - Ephemeral Ed25519 self-signed X.509 certificate + SHA-256 cert pinning
 *     (Mosh-style SSH bootstrap; zero persistent PKI or open daemons).
 *   - Lane 1 (Control): Reliable ordered bidirectional stream (stream 0) with
 *     exact 4-byte length-prefixed message framing.
 *   - Lane 2 (Frames): Per-frame unidirectional streams with FIN framing and
 *     RESET_STREAM cancellation for zero cross-frame head-of-line blocking.
 *   - Lane 3 (Audio/Datagrams): RFC 9221 unreliable QUIC datagrams (Opus M2).
 *   - Bounded reconnect grace (default 15 s idle timeout + server re-accept).
 *
 * ZERO Wayland / ZERO wlroots dependencies.
 */

#ifndef GENERIX_QUIC_H
#define GENERIX_QUIC_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define GX_QUIC_ABI_VERSION          1u
#define GX_QUIC_CERT_SHA256_HEX_LEN  64u
#define GX_QUIC_MAX_CONTROL_MSG      (4u * 1024u * 1024u)
#define GX_QUIC_MAX_FRAME_MSG        (32u * 1024u * 1024u)
#define GX_QUIC_DEFAULT_IDLE_MS      15000u
#define GX_QUIC_DEFAULT_ALPN         "gxbr-v2"

typedef struct gx_quic_endpoint gx_quic_endpoint_t;

typedef struct gx_quic_callbacks {
    void (*on_connected)(void *user);
    void (*on_disconnected)(void *user, int reason_code);
    void (*on_control_msg)(void *user, const uint8_t *data, uint32_t len);
    void (*on_frame_msg)(void *user, int64_t stream_id, const uint8_t *data, uint32_t len);
    void (*on_datagram)(void *user, const uint8_t *data, uint32_t len);
} gx_quic_callbacks_t;

typedef struct gx_quic_config {
    const char         *alpn;            /* NULL -> GX_QUIC_DEFAULT_ALPN */
    uint32_t            idle_timeout_ms; /* 0 -> GX_QUIC_DEFAULT_IDLE_MS (15000) */
    bool                allow_reconnect; /* server: accept fresh client after drop */
    gx_quic_callbacks_t cbs;
    void               *user_data;
} gx_quic_config_t;

/* Runtime ABI check */
uint32_t gx_quic_abi_version(void);

/* Create a QUIC server bound to bind_ip (NULL or "0.0.0.0" or "127.0.0.1" or "::")
 * and port_hint (0 = ephemeral UDP port). Generates an ephemeral Ed25519 cert in
 * memory and writes the bound port to *out_port and 64-char lowercase hex SHA-256
 * fingerprint (+ NUL) to out_cert_sha256_hex (capacity >= 65). */
gx_quic_endpoint_t *gx_quic_server_create(const char *bind_ip,
                                          uint16_t port_hint,
                                          const gx_quic_config_t *cfg,
                                          uint16_t *out_port,
                                          char *out_cert_sha256_hex,
                                          size_t cert_hex_cap);

/* Create a QUIC client connecting to remote_host:remote_port, strictly verifying
 * the server certificate DER SHA-256 matches expected_cert_sha256_hex (64 hex chars). */
gx_quic_endpoint_t *gx_quic_client_create(const char *remote_host,
                                          uint16_t remote_port,
                                          const char *expected_cert_sha256_hex,
                                          const gx_quic_config_t *cfg);

/* Initiate a fresh QUIC handshake on an existing client endpoint (e.g. after a
 * Wi-Fi/Tailscale drop within the grace window). Returns 0 on success, -1 on error. */
int gx_quic_client_reconnect(gx_quic_endpoint_t *ep);

void gx_quic_destroy(gx_quic_endpoint_t *ep);

/* Non-blocking event-loop integration */
int      gx_quic_fd(const gx_quic_endpoint_t *ep);
int      gx_quic_next_timeout_ms(const gx_quic_endpoint_t *ep);
int      gx_quic_step(gx_quic_endpoint_t *ep);

/* State inspection */
bool     gx_quic_is_connected(const gx_quic_endpoint_t *ep);
bool     gx_quic_is_closed(const gx_quic_endpoint_t *ep);
bool     gx_quic_pin_failed(const gx_quic_endpoint_t *ep);
uint64_t gx_quic_last_rx_age_ms(const gx_quic_endpoint_t *ep);

/* Lane 1: Reliable framed control messages on bidirectional stream 0.
 * Returns 0 on queued, -1 on error. */
int gx_quic_send_control(gx_quic_endpoint_t *ep, const uint8_t *data, uint32_t len);

/* Lane 2: Per-frame unidirectional stream (FIN automatically set after payload).
 * Writes allocated stream_id to *out_stream_id if non-NULL. Returns 0 or -1. */
int gx_quic_send_frame(gx_quic_endpoint_t *ep, const uint8_t *data, uint32_t len,
                       int64_t *out_stream_id);

/* Cancel an in-flight outgoing unidirectional frame stream (QUIC RESET_STREAM).
 * Frees pending unsent bytes immediately. Returns 0 or -1. */
int gx_quic_reset_stream(gx_quic_endpoint_t *ep, int64_t stream_id, uint64_t app_err_code);

/* Lane 3: RFC 9221 unreliable QUIC datagram (max ~1180 bytes). Returns 0 or -1. */
int gx_quic_send_datagram(gx_quic_endpoint_t *ep, const uint8_t *data, uint32_t len);

/* Graceful CONNECTION_CLOSE (application error code). */
void gx_quic_close(gx_quic_endpoint_t *ep, uint64_t app_err_code);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_QUIC_H */
