/*
 * c/generix_quic.c — Clean C11 QUIC transport shim (libngtcp2 + GnuTLS).
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_quic.h"

#include <arpa/inet.h>
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/random.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <time.h>
#include <unistd.h>

#include <gnutls/crypto.h>
#include <gnutls/gnutls.h>
#include <gnutls/x509.h>
#include <ngtcp2/ngtcp2.h>
#include <ngtcp2/ngtcp2_crypto.h>
#include <ngtcp2/ngtcp2_crypto_gnutls.h>

#define GX_QUIC_MAX_TX_STREAMS  64u
#define GX_QUIC_MAX_RX_STREAMS  64u
#define GX_QUIC_MAX_DGRAM_QUEUE 32u
#define GX_QUIC_MAX_PKT_SIZE    1452u
#define GX_QUIC_DGRAM_LIMIT     1200u

struct gx_tx_stream {
    bool     in_use;
    bool     is_control;
    bool     fin;
    int64_t  stream_id;
    uint8_t *buf;
    size_t   len;
    size_t   cap;
    size_t   sent_off;
    size_t   acked_off;
};

struct gx_rx_stream {
    bool     in_use;
    int64_t  stream_id;
    uint8_t *buf;
    size_t   len;
    size_t   cap;
};

struct gx_dgram_item {
    uint8_t  data[GX_QUIC_DGRAM_LIMIT];
    uint32_t len;
};

struct gx_quic_endpoint {
    bool                             is_server;
    bool                             allow_reconnect;
    bool                             connected;
    bool                             closed;
    bool                             pin_failed;
    bool                             has_remote_addr;

    int                              fd;
    struct sockaddr_storage          local_addr;
    socklen_t                        local_addrlen;
    struct sockaddr_storage          remote_addr;
    socklen_t                        remote_addrlen;

    char                             alpn[64];
    uint32_t                         idle_timeout_ms;
    uint64_t                         last_rx_ns;

    char                             expected_pin_hex[GX_QUIC_CERT_SHA256_HEX_LEN + 1u];
    char                             server_pin_hex[GX_QUIC_CERT_SHA256_HEX_LEN + 1u];
    char                             remote_host[256];
    uint16_t                         remote_port;

    gx_quic_callbacks_t              cbs;
    void                            *user_data;

    /* GnuTLS credentials (shared across reconnects on server/client) */
    gnutls_certificate_credentials_t cred;
    gnutls_session_t                 tls_session;
    ngtcp2_crypto_conn_ref           conn_ref;
    ngtcp2_conn                     *conn;
    ngtcp2_ccerr                     last_err;

    /* Control stream (bidi stream 0): framed TX + RX reassembly */
    int64_t                          ctrl_stream_id;
    bool                             ctrl_stream_open;
    struct gx_tx_stream              ctrl_tx;
    uint8_t                         *ctrl_rx_buf;
    size_t                           ctrl_rx_len;
    size_t                           ctrl_rx_cap;

    /* Per-frame unidirectional streams */
    struct gx_tx_stream              tx_uni[GX_QUIC_MAX_TX_STREAMS];
    struct gx_rx_stream              rx_uni[GX_QUIC_MAX_RX_STREAMS];

    /* Outgoing datagram ring */
    struct gx_dgram_item             dgram_q[GX_QUIC_MAX_DGRAM_QUEUE];
    uint32_t                         dgram_head;
    uint32_t                         dgram_tail;
    uint32_t                         dgram_count;
    uint64_t                         next_dgram_id;
};

/* --------------------------------------------------------------------------
 * Utilities
 * -------------------------------------------------------------------------- */
static uint64_t quic_now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

static void fill_random(uint8_t *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
        ssize_t r = getrandom(buf + off, len - off, 0);
        if (r > 0) {
            off += (size_t)r;
        } else if (errno != EINTR) {
            gnutls_rnd(GNUTLS_RND_RANDOM, buf + off, len - off);
            return;
        }
    }
}

static void hex_encode_lower(const uint8_t *in, size_t n, char *out) {
    static const char hex[] = "0123456789abcdef";
    for (size_t i = 0; i < n; i++) {
        out[i * 2u]      = hex[(in[i] >> 4) & 0x0Fu];
        out[i * 2u + 1u] = hex[in[i] & 0x0Fu];
    }
    out[n * 2u] = '\0';
}

static bool hex_equal_ci(const char *a, const char *b, size_t n) {
    uint8_t diff = 0;
    for (size_t i = 0; i < n; i++) {
        diff |= (uint8_t)(tolower((unsigned char)a[i]) ^ tolower((unsigned char)b[i]));
    }
    return diff == 0;
}

static void ensure_gnutls_init(void) {
    static bool inited = false;
    if (!inited) {
        gnutls_global_init();
        inited = true;
    }
}

static int set_nonblock_cloexec(int fd) {
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) fcntl(fd, F_SETFL, fl | O_NONBLOCK);
    int fdfl = fcntl(fd, F_GETFD, 0);
    if (fdfl >= 0) fcntl(fd, F_SETFD, fdfl | FD_CLOEXEC);
    return 0;
}

static void free_tx_stream(struct gx_tx_stream *s) {
    free(s->buf);
    memset(s, 0, sizeof(*s));
    s->stream_id = -1;
}

static void free_rx_stream(struct gx_rx_stream *s) {
    free(s->buf);
    memset(s, 0, sizeof(*s));
    s->stream_id = -1;
}

static void reset_session_streams(gx_quic_endpoint_t *ep) {
    free_tx_stream(&ep->ctrl_tx);
    free(ep->ctrl_rx_buf);
    ep->ctrl_rx_buf = NULL;
    ep->ctrl_rx_len = 0;
    ep->ctrl_rx_cap = 0;
    ep->ctrl_stream_id = 0;
    ep->ctrl_stream_open = false;

    for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) {
        free_tx_stream(&ep->tx_uni[i]);
    }
    for (uint32_t i = 0; i < GX_QUIC_MAX_RX_STREAMS; i++) {
        free_rx_stream(&ep->rx_uni[i]);
    }
    ep->dgram_head = 0;
    ep->dgram_tail = 0;
    ep->dgram_count = 0;
}

static void teardown_conn(gx_quic_endpoint_t *ep) {
    if (ep->conn) {
        ngtcp2_conn_del(ep->conn);
        ep->conn = NULL;
    }
    if (ep->tls_session) {
        gnutls_deinit(ep->tls_session);
        ep->tls_session = NULL;
    }
    reset_session_streams(ep);
    ep->connected = false;
}

/* --------------------------------------------------------------------------
 * Ephemeral Ed25519 X.509 certificate generation (server) & SHA-256 pinning
 * -------------------------------------------------------------------------- */
static int generate_ephemeral_cert(gnutls_certificate_credentials_t *out_cred,
                                   char out_sha256_hex[GX_QUIC_CERT_SHA256_HEX_LEN + 1u]) {
    gnutls_x509_privkey_t pkey = NULL;
    gnutls_x509_crt_t crt = NULL;
    gnutls_certificate_credentials_t cred = NULL;
    int rc = -1;

    int grv = 0;
    if ((grv = gnutls_x509_privkey_init(&pkey)) < 0) { fprintf(stderr, "[gx_quic] pkey_init: %s\n", gnutls_strerror(grv)); goto done; }
    if ((grv = gnutls_x509_privkey_generate(pkey, GNUTLS_PK_EDDSA_ED25519,
                                     GNUTLS_CURVE_TO_BITS(GNUTLS_ECC_CURVE_ED25519),
                                     0)) < 0) {
        fprintf(stderr, "[gx_quic] pkey_gen: %s\n", gnutls_strerror(grv));
        goto done;
    }

    if ((grv = gnutls_x509_crt_init(&crt)) < 0) { fprintf(stderr, "[gx_quic] crt_init: %s\n", gnutls_strerror(grv)); goto done; }
    if ((grv = gnutls_x509_crt_set_version(crt, 3)) < 0) goto done;
    uint8_t serial[16];
    fill_random(serial, sizeof(serial));
    serial[0] &= 0x7Fu;
    if ((grv = gnutls_x509_crt_set_serial(crt, serial, sizeof(serial))) < 0) goto done;

    time_t now = time(NULL);
    gnutls_x509_crt_set_activation_time(crt, now - 300);
    gnutls_x509_crt_set_expiration_time(crt, now + 86400 * 7);
    gnutls_x509_crt_set_dn_by_oid(crt, GNUTLS_OID_X520_COMMON_NAME, 0,
                                  "generix-stream", 14);
    gnutls_x509_crt_set_key_usage(crt, GNUTLS_KEY_DIGITAL_SIGNATURE);
    if ((grv = gnutls_x509_crt_set_key(crt, pkey)) < 0) { fprintf(stderr, "[gx_quic] set_key: %s\n", gnutls_strerror(grv)); goto done; }
    if ((grv = gnutls_x509_crt_sign2(crt, crt, pkey, GNUTLS_DIG_SHA512, 0)) < 0) { fprintf(stderr, "[gx_quic] sign2: %s\n", gnutls_strerror(grv)); goto done; }

    uint8_t fp[32];
    size_t fp_len = sizeof(fp);
    if ((grv = gnutls_x509_crt_get_fingerprint(crt, GNUTLS_DIG_SHA256, fp, &fp_len)) < 0 ||
        fp_len != 32u) {
        fprintf(stderr, "[gx_quic] fp: %s\n", gnutls_strerror(grv));
        goto done;
    }
    hex_encode_lower(fp, 32u, out_sha256_hex);

    if ((grv = gnutls_certificate_allocate_credentials(&cred)) < 0) { fprintf(stderr, "[gx_quic] alloc cred: %s\n", gnutls_strerror(grv)); goto done; }
    if ((grv = gnutls_certificate_set_x509_key(cred, &crt, 1, pkey)) < 0) {
        fprintf(stderr, "[gx_quic] set_x509_key: %s\n", gnutls_strerror(grv));
        goto done;
    }

    *out_cred = cred;
    cred = NULL;
    rc = 0;

done:
    if (crt) gnutls_x509_crt_deinit(crt);
    if (pkey) gnutls_x509_privkey_deinit(pkey);
    if (cred) gnutls_certificate_free_credentials(cred);
    return rc;
}

static int client_verify_pin_cb(gnutls_session_t session) {
    ngtcp2_crypto_conn_ref *ref = (ngtcp2_crypto_conn_ref *)gnutls_session_get_ptr(session);
    if (!ref || !ref->user_data) return GNUTLS_E_CERTIFICATE_ERROR;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)ref->user_data;

    unsigned int list_size = 0;
    const gnutls_datum_t *certs = gnutls_certificate_get_peers(session, &list_size);
    if (!certs || list_size == 0) {
        ep->pin_failed = true;
        return GNUTLS_E_CERTIFICATE_ERROR;
    }

    uint8_t digest[32];
    if (gnutls_hash_fast(GNUTLS_DIG_SHA256, certs[0].data, certs[0].size, digest) < 0) {
        ep->pin_failed = true;
        return GNUTLS_E_CERTIFICATE_ERROR;
    }

    char got_hex[GX_QUIC_CERT_SHA256_HEX_LEN + 1u];
    hex_encode_lower(digest, 32u, got_hex);
    if (!hex_equal_ci(got_hex, ep->expected_pin_hex, GX_QUIC_CERT_SHA256_HEX_LEN)) {
        ep->pin_failed = true;
        return GNUTLS_E_CERTIFICATE_ERROR;
    }
    return 0;
}

/* --------------------------------------------------------------------------
 * ngtcp2 Callbacks
 * -------------------------------------------------------------------------- */
static ngtcp2_conn *get_conn_from_ref(ngtcp2_crypto_conn_ref *ref) {
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)ref->user_data;
    return ep ? ep->conn : NULL;
}

static void rand_cb(uint8_t *dest, size_t destlen, const ngtcp2_rand_ctx *rand_ctx) {
    (void)rand_ctx;
    fill_random(dest, destlen);
}

static int get_new_connection_id2_cb(ngtcp2_conn *conn, ngtcp2_cid *cid,
                                     ngtcp2_stateless_reset_token *token,
                                     size_t cidlen, void *user_data) {
    (void)conn;
    (void)user_data;
    fill_random(cid->data, cidlen);
    cid->datalen = cidlen;
    fill_random(token->data, sizeof(token->data));
    return 0;
}

static int handshake_completed_cb(ngtcp2_conn *conn, void *user_data) {
    (void)conn;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)user_data;
    if (!ep->connected) {
        ep->connected = true;
        if (!ep->is_server && !ep->ctrl_stream_open) {
            int64_t sid = -1;
            if (ngtcp2_conn_open_bidi_stream(ep->conn, &sid, NULL) == 0) {
                ep->ctrl_stream_id = sid;
                ep->ctrl_tx.in_use = true;
                ep->ctrl_tx.is_control = true;
                ep->ctrl_tx.stream_id = sid;
                ep->ctrl_stream_open = true;
            }
        }
        if (ep->cbs.on_connected) {
            ep->cbs.on_connected(ep->user_data);
        }
    }
    return 0;
}

static struct gx_rx_stream *find_or_alloc_rx_uni(gx_quic_endpoint_t *ep, int64_t sid) {
    for (uint32_t i = 0; i < GX_QUIC_MAX_RX_STREAMS; i++) {
        if (ep->rx_uni[i].in_use && ep->rx_uni[i].stream_id == sid) {
            return &ep->rx_uni[i];
        }
    }
    for (uint32_t i = 0; i < GX_QUIC_MAX_RX_STREAMS; i++) {
        if (!ep->rx_uni[i].in_use) {
            ep->rx_uni[i].in_use = true;
            ep->rx_uni[i].stream_id = sid;
            ep->rx_uni[i].len = 0;
            return &ep->rx_uni[i];
        }
    }
    return NULL;
}

static bool is_uni_stream(int64_t stream_id) {
    return (stream_id & 0x02) != 0;
}

static int recv_stream_data_cb(ngtcp2_conn *conn, uint32_t flags, int64_t stream_id,
                               uint64_t offset, const uint8_t *data, size_t datalen,
                               void *user_data, void *stream_user_data) {
    (void)offset;
    (void)stream_user_data;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)user_data;
    bool fin = (flags & NGTCP2_STREAM_DATA_FLAG_FIN) != 0;

    if (!is_uni_stream(stream_id)) {
        /* Lane 1: Bidirectional control stream (4-byte LE length-prefixed messages) */
        if (!ep->ctrl_stream_open) {
            ep->ctrl_stream_id = stream_id;
            ep->ctrl_tx.in_use = true;
            ep->ctrl_tx.is_control = true;
            ep->ctrl_tx.stream_id = stream_id;
            ep->ctrl_stream_open = true;
        }
        if (datalen > 0) {
            if (ep->ctrl_rx_len + datalen > ep->ctrl_rx_cap) {
                size_t new_cap = ep->ctrl_rx_cap ? ep->ctrl_rx_cap * 2u : 4096u;
                while (new_cap < ep->ctrl_rx_len + datalen) new_cap *= 2u;
                if (new_cap > GX_QUIC_MAX_CONTROL_MSG + 64u) {
                    return NGTCP2_ERR_CALLBACK_FAILURE;
                }
                uint8_t *nb = (uint8_t *)realloc(ep->ctrl_rx_buf, new_cap);
                if (!nb) return NGTCP2_ERR_CALLBACK_FAILURE;
                ep->ctrl_rx_buf = nb;
                ep->ctrl_rx_cap = new_cap;
            }
            memcpy(ep->ctrl_rx_buf + ep->ctrl_rx_len, data, datalen);
            ep->ctrl_rx_len += datalen;
        }

        while (ep->ctrl_rx_len >= 4u) {
            uint32_t msg_len = (uint32_t)ep->ctrl_rx_buf[0] |
                               ((uint32_t)ep->ctrl_rx_buf[1] << 8) |
                               ((uint32_t)ep->ctrl_rx_buf[2] << 16) |
                               ((uint32_t)ep->ctrl_rx_buf[3] << 24);
            if (msg_len > GX_QUIC_MAX_CONTROL_MSG) {
                return NGTCP2_ERR_CALLBACK_FAILURE;
            }
            if (ep->ctrl_rx_len < 4u + (size_t)msg_len) break;
            if (ep->cbs.on_control_msg) {
                ep->cbs.on_control_msg(ep->user_data, ep->ctrl_rx_buf + 4u, msg_len);
            }
            size_t consumed = 4u + (size_t)msg_len;
            size_t rem = ep->ctrl_rx_len - consumed;
            if (rem > 0) {
                memmove(ep->ctrl_rx_buf, ep->ctrl_rx_buf + consumed, rem);
            }
            ep->ctrl_rx_len = rem;
        }
    } else {
        /* Lane 2: Per-frame unidirectional stream */
        struct gx_rx_stream *rs = find_or_alloc_rx_uni(ep, stream_id);
        if (rs) {
            if (datalen > 0) {
                if (rs->len + datalen > GX_QUIC_MAX_FRAME_MSG) {
                    free_rx_stream(rs);
                    ngtcp2_conn_shutdown_stream_read(conn, 0, stream_id, 1);
                    goto flow_done;
                }
                if (rs->len + datalen > rs->cap) {
                    size_t new_cap = rs->cap ? rs->cap * 2u : 16384u;
                    while (new_cap < rs->len + datalen) new_cap *= 2u;
                    uint8_t *nb = (uint8_t *)realloc(rs->buf, new_cap);
                    if (!nb) {
                        free_rx_stream(rs);
                        return NGTCP2_ERR_CALLBACK_FAILURE;
                    }
                    rs->buf = nb;
                    rs->cap = new_cap;
                }
                memcpy(rs->buf + rs->len, data, datalen);
                rs->len += datalen;
            }
            if (fin) {
                if (ep->cbs.on_frame_msg) {
                    ep->cbs.on_frame_msg(ep->user_data, stream_id, rs->buf, (uint32_t)rs->len);
                }
                free_rx_stream(rs);
            }
        }
    }

flow_done:
    if (datalen > 0) {
        ngtcp2_conn_extend_max_stream_offset(conn, stream_id, datalen);
        ngtcp2_conn_extend_max_offset(conn, datalen);
    }
    return 0;
}

static int acked_stream_data_offset_cb(ngtcp2_conn *conn, int64_t stream_id,
                                       uint64_t offset, uint64_t datalen,
                                       void *user_data, void *stream_user_data) {
    (void)conn;
    (void)stream_user_data;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)user_data;

    if (ep->ctrl_tx.in_use && ep->ctrl_tx.stream_id == stream_id) {
        /* Control stream keeps unacked bytes in buf[0..len), slide on acked prefix */
        if (datalen > 0 && datalen <= ep->ctrl_tx.sent_off) {
            size_t shift = (size_t)datalen;
            size_t rem = ep->ctrl_tx.len - shift;
            if (rem > 0) memmove(ep->ctrl_tx.buf, ep->ctrl_tx.buf + shift, rem);
            ep->ctrl_tx.len = rem;
            ep->ctrl_tx.sent_off -= shift;
        }
        return 0;
    }

    for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) {
        struct gx_tx_stream *ts = &ep->tx_uni[i];
        if (ts->in_use && ts->stream_id == stream_id) {
            uint64_t end = offset + datalen;
            if (end > ts->acked_off) ts->acked_off = (size_t)end;
            if (ts->fin && ts->acked_off >= ts->len) {
                free_tx_stream(ts);
            }
            return 0;
        }
    }
    return 0;
}

static int stream_close_cb(ngtcp2_conn *conn, uint32_t flags, int64_t stream_id,
                           uint64_t app_error_code, void *user_data,
                           void *stream_user_data) {
    (void)conn;
    (void)flags;
    (void)app_error_code;
    (void)stream_user_data;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)user_data;

    for (uint32_t i = 0; i < GX_QUIC_MAX_RX_STREAMS; i++) {
        if (ep->rx_uni[i].in_use && ep->rx_uni[i].stream_id == stream_id) {
            free_rx_stream(&ep->rx_uni[i]);
        }
    }
    for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) {
        if (ep->tx_uni[i].in_use && ep->tx_uni[i].stream_id == stream_id) {
            free_tx_stream(&ep->tx_uni[i]);
        }
    }
    if (is_uni_stream(stream_id)) {
        ngtcp2_conn_extend_max_streams_uni(conn, 1);
    }
    return 0;
}

static int stream_reset_cb(ngtcp2_conn *conn, int64_t stream_id, uint64_t final_size,
                           uint64_t app_error_code, void *user_data,
                           void *stream_user_data) {
    (void)conn;
    (void)final_size;
    (void)app_error_code;
    (void)stream_user_data;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)user_data;
    for (uint32_t i = 0; i < GX_QUIC_MAX_RX_STREAMS; i++) {
        if (ep->rx_uni[i].in_use && ep->rx_uni[i].stream_id == stream_id) {
            free_rx_stream(&ep->rx_uni[i]);
        }
    }
    return 0;
}

static int recv_datagram_cb(ngtcp2_conn *conn, uint32_t flags,
                            const uint8_t *data, size_t datalen,
                            void *user_data) {
    (void)conn;
    (void)flags;
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)user_data;
    if (ep->cbs.on_datagram) {
        ep->cbs.on_datagram(ep->user_data, data, (uint32_t)datalen);
    }
    return 0;
}

static void fill_common_callbacks(ngtcp2_callbacks *cb, bool is_server) {
    memset(cb, 0, sizeof(*cb));
    if (is_server) {
        cb->recv_client_initial = ngtcp2_crypto_recv_client_initial_cb;
    } else {
        cb->client_initial = ngtcp2_crypto_client_initial_cb;
        cb->recv_retry = ngtcp2_crypto_recv_retry_cb;
    }
    cb->recv_crypto_data = ngtcp2_crypto_recv_crypto_data_cb;
    cb->handshake_completed = handshake_completed_cb;
    cb->encrypt = ngtcp2_crypto_encrypt_cb;
    cb->decrypt = ngtcp2_crypto_decrypt_cb;
    cb->hp_mask = ngtcp2_crypto_hp_mask_cb;
    cb->recv_stream_data = recv_stream_data_cb;
    cb->acked_stream_data_offset = acked_stream_data_offset_cb;
    cb->stream_close = stream_close_cb;
    cb->stream_reset = stream_reset_cb;
    cb->rand = rand_cb;
    cb->get_new_connection_id2 = get_new_connection_id2_cb;
    cb->update_key = ngtcp2_crypto_update_key_cb;
    cb->delete_crypto_aead_ctx = ngtcp2_crypto_delete_crypto_aead_ctx_cb;
    cb->delete_crypto_cipher_ctx = ngtcp2_crypto_delete_crypto_cipher_ctx_cb;
    cb->get_path_challenge_data2 = ngtcp2_crypto_get_path_challenge_data2_cb;
    cb->version_negotiation = ngtcp2_crypto_version_negotiation_cb;
    cb->recv_datagram = recv_datagram_cb;
}

static void fill_transport_params(ngtcp2_transport_params *params,
                                  uint32_t idle_timeout_ms) {
    ngtcp2_transport_params_default(params);
    params->initial_max_streams_bidi = 16;
    params->initial_max_streams_uni = 128;
    params->initial_max_stream_data_bidi_local = 4 * 1024 * 1024;
    params->initial_max_stream_data_bidi_remote = 4 * 1024 * 1024;
    params->initial_max_stream_data_uni = 4 * 1024 * 1024;
    params->initial_max_data = 16 * 1024 * 1024;
    params->max_idle_timeout = (uint64_t)idle_timeout_ms * NGTCP2_MILLISECONDS;
    params->max_datagram_frame_size = GX_QUIC_DGRAM_LIMIT;
    params->active_connection_id_limit = 4;
}

static int setup_tls_session(gx_quic_endpoint_t *ep) {
    unsigned int flags = ep->is_server ? GNUTLS_SERVER : GNUTLS_CLIENT;
    if (gnutls_init(&ep->tls_session, flags) < 0) return -1;

    static const char *prio =
        "NORMAL:-VERS-ALL:+VERS-TLS1.3:-CIPHER-ALL:+AES-128-GCM:+AES-256-GCM:"
        "+CHACHA20-POLY1305:+AES-128-CCM:-GROUP-ALL:+GROUP-X25519:+GROUP-SECP256R1";
    if (gnutls_priority_set_direct(ep->tls_session, prio, NULL) < 0) return -1;
    if (gnutls_credentials_set(ep->tls_session, GNUTLS_CRD_CERTIFICATE, ep->cred) < 0) {
        return -1;
    }

    gnutls_datum_t alpn = { (unsigned char *)ep->alpn, (unsigned int)strlen(ep->alpn) };
    if (gnutls_alpn_set_protocols(ep->tls_session, &alpn, 1, GNUTLS_ALPN_MANDATORY) < 0) {
        return -1;
    }

    ep->conn_ref.get_conn = get_conn_from_ref;
    ep->conn_ref.user_data = ep;
    gnutls_session_set_ptr(ep->tls_session, &ep->conn_ref);

    if (ep->is_server) {
        if (ngtcp2_crypto_gnutls_configure_server_session(ep->tls_session) != 0) {
            return -1;
        }
    } else {
        gnutls_server_name_set(ep->tls_session, GNUTLS_NAME_DNS, "generix-stream", 14);
        gnutls_session_set_verify_function(ep->tls_session, client_verify_pin_cb);
        if (ngtcp2_crypto_gnutls_configure_client_session(ep->tls_session) != 0) {
            return -1;
        }
    }
    return 0;
}

static int start_client_conn(gx_quic_endpoint_t *ep) {
    teardown_conn(ep);
    ep->closed = false;
    ep->pin_failed = false;

    if (setup_tls_session(ep) != 0) return -1;

    ngtcp2_cid dcid, scid;
    dcid.datalen = 16;
    fill_random(dcid.data, dcid.datalen);
    scid.datalen = 16;
    fill_random(scid.data, scid.datalen);

    ngtcp2_path path;
    path.local.addr = (struct sockaddr *)&ep->local_addr;
    path.local.addrlen = ep->local_addrlen;
    path.remote.addr = (struct sockaddr *)&ep->remote_addr;
    path.remote.addrlen = ep->remote_addrlen;
    path.user_data = NULL;

    ngtcp2_callbacks cb;
    fill_common_callbacks(&cb, false);

    ngtcp2_settings settings;
    ngtcp2_settings_default(&settings);
    settings.initial_ts = quic_now_ns();
    settings.max_tx_udp_payload_size = GX_QUIC_MAX_PKT_SIZE;
    settings.cc_algo = NGTCP2_CC_ALGO_CUBIC;

    ngtcp2_transport_params params;
    fill_transport_params(&params, ep->idle_timeout_ms);

    int rv = ngtcp2_conn_client_new(&ep->conn, &dcid, &scid, &path,
                                    NGTCP2_PROTO_VER_V1, &cb, &settings, &params,
                                    NULL, ep);
    if (rv != 0) {
        teardown_conn(ep);
        return -1;
    }
    ngtcp2_conn_set_tls_native_handle(ep->conn, ep->tls_session);
    ep->last_rx_ns = quic_now_ns();
    return 0;
}

static int accept_server_conn(gx_quic_endpoint_t *ep, const ngtcp2_pkt_hd *hd,
                              const struct sockaddr *raddr, socklen_t raddrlen) {
    teardown_conn(ep);
    ep->closed = false;

    memcpy(&ep->remote_addr, raddr, raddrlen);
    ep->remote_addrlen = raddrlen;
    ep->has_remote_addr = true;

    if (setup_tls_session(ep) != 0) return -1;

    ngtcp2_cid scid;
    scid.datalen = 16;
    fill_random(scid.data, scid.datalen);

    ngtcp2_path path;
    path.local.addr = (struct sockaddr *)&ep->local_addr;
    path.local.addrlen = ep->local_addrlen;
    path.remote.addr = (struct sockaddr *)&ep->remote_addr;
    path.remote.addrlen = ep->remote_addrlen;
    path.user_data = NULL;

    ngtcp2_callbacks cb;
    fill_common_callbacks(&cb, true);

    ngtcp2_settings settings;
    ngtcp2_settings_default(&settings);
    settings.initial_ts = quic_now_ns();
    settings.max_tx_udp_payload_size = GX_QUIC_MAX_PKT_SIZE;
    settings.cc_algo = NGTCP2_CC_ALGO_CUBIC;

    ngtcp2_transport_params params;
    fill_transport_params(&params, ep->idle_timeout_ms);
    params.original_dcid = hd->dcid;
    params.original_dcid_present = 1;
    fill_random(params.stateless_reset_token, sizeof(params.stateless_reset_token));
    params.stateless_reset_token_present = 1;

    int rv = ngtcp2_conn_server_new(&ep->conn, &hd->scid, &scid, &path,
                                    hd->version, &cb, &settings, &params,
                                    NULL, ep);
    if (rv != 0) {
        teardown_conn(ep);
        return -1;
    }
    ngtcp2_conn_set_tls_native_handle(ep->conn, ep->tls_session);
    ep->last_rx_ns = quic_now_ns();
    return 0;
}

/* --------------------------------------------------------------------------
 * Public Creation & Destruction
 * -------------------------------------------------------------------------- */
uint32_t gx_quic_abi_version(void) {
    return GX_QUIC_ABI_VERSION;
}

static void init_common_ep(gx_quic_endpoint_t *ep, bool is_server,
                           const gx_quic_config_t *cfg) {
    ep->is_server = is_server;
    ep->fd = -1;
    ep->ctrl_stream_id = -1;
    ep->ctrl_tx.stream_id = -1;
    for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) ep->tx_uni[i].stream_id = -1;
    for (uint32_t i = 0; i < GX_QUIC_MAX_RX_STREAMS; i++) ep->rx_uni[i].stream_id = -1;

    const char *alpn = (cfg && cfg->alpn && cfg->alpn[0]) ? cfg->alpn : GX_QUIC_DEFAULT_ALPN;
    snprintf(ep->alpn, sizeof(ep->alpn), "%s", alpn);
    ep->idle_timeout_ms = (cfg && cfg->idle_timeout_ms > 0)
                              ? cfg->idle_timeout_ms
                              : GX_QUIC_DEFAULT_IDLE_MS;
    if (cfg) {
        ep->allow_reconnect = cfg->allow_reconnect;
        ep->cbs = cfg->cbs;
        ep->user_data = cfg->user_data;
    }
}

gx_quic_endpoint_t *gx_quic_server_create(const char *bind_ip,
                                          uint16_t port_hint,
                                          const gx_quic_config_t *cfg,
                                          uint16_t *out_port,
                                          char *out_cert_sha256_hex,
                                          size_t cert_hex_cap) {
    ensure_gnutls_init();
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)calloc(1, sizeof(*ep));
    if (!ep) return NULL;
    init_common_ep(ep, true, cfg);

    if (generate_ephemeral_cert(&ep->cred, ep->server_pin_hex) != 0) {
        free(ep);
        return NULL;
    }

    const char *ip = (bind_ip && bind_ip[0]) ? bind_ip : "0.0.0.0";
    struct addrinfo hints, *res = NULL;
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_DGRAM;
    hints.ai_flags = AI_PASSIVE;
    char port_s[16];
    snprintf(port_s, sizeof(port_s), "%u", (unsigned)port_hint);
    if (getaddrinfo(ip, port_s, &hints, &res) != 0 || !res) {
        gx_quic_destroy(ep);
        return NULL;
    }

    int fd = socket(res->ai_family, SOCK_DGRAM, 0);
    if (fd < 0) {
        freeaddrinfo(res);
        gx_quic_destroy(ep);
        return NULL;
    }
    int one = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
    int rcvbuf = 4 * 1024 * 1024;
    int sndbuf = 4 * 1024 * 1024;
    setsockopt(fd, SOL_SOCKET, SO_RCVBUF, &rcvbuf, sizeof(rcvbuf));
    setsockopt(fd, SOL_SOCKET, SO_SNDBUF, &sndbuf, sizeof(sndbuf));

    if (bind(fd, res->ai_addr, res->ai_addrlen) != 0) {
        close(fd);
        freeaddrinfo(res);
        gx_quic_destroy(ep);
        return NULL;
    }
    freeaddrinfo(res);
    set_nonblock_cloexec(fd);
    ep->fd = fd;

    ep->local_addrlen = sizeof(ep->local_addr);
    if (getsockname(fd, (struct sockaddr *)&ep->local_addr, &ep->local_addrlen) != 0) {
        gx_quic_destroy(ep);
        return NULL;
    }
    uint16_t bound_port = 0;
    if (ep->local_addr.ss_family == AF_INET) {
        bound_port = ntohs(((struct sockaddr_in *)&ep->local_addr)->sin_port);
    } else if (ep->local_addr.ss_family == AF_INET6) {
        bound_port = ntohs(((struct sockaddr_in6 *)&ep->local_addr)->sin6_port);
    }
    if (out_port) *out_port = bound_port;
    if (out_cert_sha256_hex && cert_hex_cap >= GX_QUIC_CERT_SHA256_HEX_LEN + 1u) {
        memcpy(out_cert_sha256_hex, ep->server_pin_hex, GX_QUIC_CERT_SHA256_HEX_LEN + 1u);
    }
    return ep;
}

gx_quic_endpoint_t *gx_quic_client_create(const char *remote_host,
                                          uint16_t remote_port,
                                          const char *expected_cert_sha256_hex,
                                          const gx_quic_config_t *cfg) {
    if (!remote_host || !remote_host[0] || remote_port == 0 ||
        !expected_cert_sha256_hex || strlen(expected_cert_sha256_hex) != GX_QUIC_CERT_SHA256_HEX_LEN) {
        return NULL;
    }
    ensure_gnutls_init();
    gx_quic_endpoint_t *ep = (gx_quic_endpoint_t *)calloc(1, sizeof(*ep));
    if (!ep) return NULL;
    init_common_ep(ep, false, cfg);

    snprintf(ep->remote_host, sizeof(ep->remote_host), "%s", remote_host);
    ep->remote_port = remote_port;
    memcpy(ep->expected_pin_hex, expected_cert_sha256_hex, GX_QUIC_CERT_SHA256_HEX_LEN + 1u);

    if (gnutls_certificate_allocate_credentials(&ep->cred) < 0) {
        gx_quic_destroy(ep);
        return NULL;
    }

    struct addrinfo hints, *res = NULL;
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_DGRAM;
    char port_s[16];
    snprintf(port_s, sizeof(port_s), "%u", (unsigned)remote_port);
    if (getaddrinfo(remote_host, port_s, &hints, &res) != 0 || !res) {
        gx_quic_destroy(ep);
        return NULL;
    }

    int fd = socket(res->ai_family, SOCK_DGRAM, 0);
    if (fd < 0) {
        freeaddrinfo(res);
        gx_quic_destroy(ep);
        return NULL;
    }
    int rcvbuf = 4 * 1024 * 1024;
    int sndbuf = 4 * 1024 * 1024;
    setsockopt(fd, SOL_SOCKET, SO_RCVBUF, &rcvbuf, sizeof(rcvbuf));
    setsockopt(fd, SOL_SOCKET, SO_SNDBUF, &sndbuf, sizeof(sndbuf));

    /* Bind ephemeral local port matching remote address family */
    if (connect(fd, res->ai_addr, res->ai_addrlen) != 0) {
        close(fd);
        freeaddrinfo(res);
        gx_quic_destroy(ep);
        return NULL;
    }
    memcpy(&ep->remote_addr, res->ai_addr, res->ai_addrlen);
    ep->remote_addrlen = (socklen_t)res->ai_addrlen;
    ep->has_remote_addr = true;
    freeaddrinfo(res);

    set_nonblock_cloexec(fd);
    ep->fd = fd;
    ep->local_addrlen = sizeof(ep->local_addr);
    if (getsockname(fd, (struct sockaddr *)&ep->local_addr, &ep->local_addrlen) != 0) {
        gx_quic_destroy(ep);
        return NULL;
    }

    if (start_client_conn(ep) != 0) {
        gx_quic_destroy(ep);
        return NULL;
    }
    return ep;
}

int gx_quic_client_reconnect(gx_quic_endpoint_t *ep) {
    if (!ep || ep->is_server) return -1;
    return start_client_conn(ep);
}

void gx_quic_destroy(gx_quic_endpoint_t *ep) {
    if (!ep) return;
    teardown_conn(ep);
    if (ep->cred) {
        gnutls_certificate_free_credentials(ep->cred);
        ep->cred = NULL;
    }
    if (ep->fd >= 0) {
        close(ep->fd);
        ep->fd = -1;
    }
    free(ep);
}

/* --------------------------------------------------------------------------
 * Packet TX & RX Loop
 * -------------------------------------------------------------------------- */
static int send_udp(gx_quic_endpoint_t *ep, const uint8_t *buf, size_t len) {
    if (ep->fd < 0 || !ep->has_remote_addr) return -1;
    ssize_t n;
    if (ep->is_server) {
        n = sendto(ep->fd, buf, len, 0,
                   (const struct sockaddr *)&ep->remote_addr, ep->remote_addrlen);
    } else {
        n = send(ep->fd, buf, len, 0);
    }
    if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) return 1;
    return (n >= 0) ? 0 : -1;
}

static void mark_disconnected(gx_quic_endpoint_t *ep, int reason) {
    bool was_connected = ep->connected;
    ep->connected = false;
    ep->closed = true;
    if (was_connected && ep->cbs.on_disconnected) {
        ep->cbs.on_disconnected(ep->user_data, reason);
    }
}

static void flush_tx(gx_quic_endpoint_t *ep) {
    if (!ep->conn || ep->closed) return;

    uint8_t pkt[GX_QUIC_MAX_PKT_SIZE];
    ngtcp2_path_storage ps;
    ngtcp2_path_storage_zero(&ps);
    ngtcp2_pkt_info pi;
    ngtcp2_tstamp ts = quic_now_ns();

    /* 1. Flush queued RFC 9221 datagrams */
    while (ep->dgram_count > 0 && ep->connected) {
        struct gx_dgram_item *item = &ep->dgram_q[ep->dgram_head];
        int accepted = 0;
        ngtcp2_ssize n = ngtcp2_conn_write_datagram(
            ep->conn, &ps.path, &pi, pkt, sizeof(pkt), &accepted,
            NGTCP2_WRITE_DATAGRAM_FLAG_NONE, ep->next_dgram_id,
            item->data, item->len, ts);
        if (n < 0) break;
        if (accepted) {
            ep->next_dgram_id++;
            ep->dgram_head = (ep->dgram_head + 1u) % GX_QUIC_MAX_DGRAM_QUEUE;
            ep->dgram_count--;
        }
        if (n == 0) break;
        if (send_udp(ep, pkt, (size_t)n) != 0) break;
    }

    /* 2. Flush stream & control/handshake packets */
    for (int iter = 0; iter < 128; iter++) {
        int64_t sid = -1;
        uint32_t wflags = NGTCP2_WRITE_STREAM_FLAG_NONE;
        ngtcp2_vec vec = { NULL, 0 };
        size_t vcnt = 0;
        struct gx_tx_stream *chosen = NULL;

        if (ep->connected) {
            /* Prioritize reliable control stream first */
            if (ep->ctrl_tx.in_use && ep->ctrl_tx.sent_off < ep->ctrl_tx.len) {
                chosen = &ep->ctrl_tx;
                sid = chosen->stream_id;
                vec.base = chosen->buf + chosen->sent_off;
                vec.len = chosen->len - chosen->sent_off;
                vcnt = 1;
            } else {
                /* Then any pending unidirectional frame stream */
                for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) {
                    struct gx_tx_stream *s = &ep->tx_uni[i];
                    if (s->in_use && (s->sent_off < s->len || !s->fin)) {
                        chosen = s;
                        sid = s->stream_id;
                        if (s->sent_off < s->len) {
                            vec.base = s->buf + s->sent_off;
                            vec.len = s->len - s->sent_off;
                            vcnt = 1;
                        }
                        wflags = NGTCP2_WRITE_STREAM_FLAG_FIN;
                        break;
                    }
                }
            }
        }

        ngtcp2_ssize wdatalen = 0;
        ngtcp2_ssize n = ngtcp2_conn_writev_stream(
            ep->conn, &ps.path, &pi, pkt, sizeof(pkt),
            &wdatalen, wflags, sid, vcnt ? &vec : NULL, vcnt, ts);
        if (n < 0) {
            if (n == NGTCP2_ERR_WRITE_MORE && chosen) {
                if (wdatalen > 0) chosen->sent_off += (size_t)wdatalen;
                if ((wflags & NGTCP2_WRITE_STREAM_FLAG_FIN) && chosen->sent_off >= chosen->len) {
                    chosen->fin = true;
                }
                continue;
            }
            if (n == NGTCP2_ERR_STREAM_DATA_BLOCKED || n == NGTCP2_ERR_STREAM_SHUT_WR) {
                /* Try writing pure ACK / flow-control packet */
                n = ngtcp2_conn_writev_stream(ep->conn, &ps.path, &pi, pkt, sizeof(pkt),
                                              NULL, NGTCP2_WRITE_STREAM_FLAG_NONE, -1, NULL, 0, ts);
                if (n > 0) send_udp(ep, pkt, (size_t)n);
            }
            break;
        }
        if (chosen) {
            if (wdatalen > 0) chosen->sent_off += (size_t)wdatalen;
            if ((wflags & NGTCP2_WRITE_STREAM_FLAG_FIN) && chosen->sent_off >= chosen->len) {
                chosen->fin = true;
            }
        }
        if (n == 0) break;
        if (send_udp(ep, pkt, (size_t)n) != 0) break;
    }
}

int gx_quic_fd(const gx_quic_endpoint_t *ep) {
    return ep ? ep->fd : -1;
}

int gx_quic_next_timeout_ms(const gx_quic_endpoint_t *ep) {
    if (!ep || !ep->conn || ep->closed) return 100;
    ngtcp2_tstamp exp = ngtcp2_conn_get_expiry(ep->conn);
    if (exp == UINT64_MAX) return 100;
    ngtcp2_tstamp now = quic_now_ns();
    if (exp <= now) return 0;
    uint64_t diff_ms = (exp - now) / 1000000ULL;
    if (diff_ms > 1000ULL) return 1000;
    return (int)diff_ms;
}

int gx_quic_step(gx_quic_endpoint_t *ep) {
    if (!ep || ep->fd < 0) return -1;

    uint8_t rx[65536];
    for (int iter = 0; iter < 128; iter++) {
        struct sockaddr_storage from;
        socklen_t fromlen = sizeof(from);
        ssize_t n = recvfrom(ep->fd, rx, sizeof(rx), 0,
                             (struct sockaddr *)&from, &fromlen);
        if (n < 0) {
            if (errno == EAGAIN || errno == EWOULDBLOCK) break;
            if (errno == EINTR) continue;
            break;
        }
        if (n == 0) continue;

        ngtcp2_tstamp ts = quic_now_ns();
        ep->last_rx_ns = ts;

        if (ep->is_server && (!ep->conn || ep->closed)) {
            ngtcp2_pkt_hd hd;
            if (ngtcp2_accept(&hd, rx, (size_t)n) == 0) {
                if (accept_server_conn(ep, &hd, (const struct sockaddr *)&from, fromlen) != 0) {
                    continue;
                }
                ts = quic_now_ns();
            } else {
                continue;
            }
        } else if (ep->is_server && ep->conn && ep->allow_reconnect) {
            /* Also allow a fresh Initial packet from a reconnecting client */
            ngtcp2_pkt_hd hd;
            if (ngtcp2_accept(&hd, rx, (size_t)n) == 0) {
                bool same_conn = false;
                size_t nscids = ngtcp2_conn_get_scid(ep->conn, NULL);
                if (nscids > 0 && nscids <= 8) {
                    ngtcp2_cid scids[8];
                    ngtcp2_conn_get_scid(ep->conn, scids);
                    for (size_t i = 0; i < nscids; i++) {
                        if (ngtcp2_cid_eq(&scids[i], &hd.dcid)) {
                            same_conn = true;
                            break;
                        }
                    }
                }
                if (!same_conn) {
                    if (ep->connected && ep->cbs.on_disconnected) {
                        ep->cbs.on_disconnected(ep->user_data, 0);
                    }
                    if (accept_server_conn(ep, &hd, (const struct sockaddr *)&from, fromlen) != 0) {
                        continue;
                    }
                    ts = quic_now_ns();
                }
            }
        }

        if (!ep->conn) continue;

        ngtcp2_path path;
        path.local.addr = (struct sockaddr *)&ep->local_addr;
        path.local.addrlen = ep->local_addrlen;
        path.remote.addr = (struct sockaddr *)&from;
        path.remote.addrlen = fromlen;
        path.user_data = NULL;
        ngtcp2_pkt_info pi = { 0 };

        int rv = ngtcp2_conn_read_pkt(ep->conn, &path, &pi, rx, (size_t)n, ts);
        if (rv == 0 && ep->is_server) {
            /* Track migrated peer address automatically */
            memcpy(&ep->remote_addr, &from, fromlen);
            ep->remote_addrlen = fromlen;
            ep->has_remote_addr = true;
        } else if (rv != 0) {
            if (rv == NGTCP2_ERR_DRAINING || rv == NGTCP2_ERR_CLOSING ||
                rv == NGTCP2_ERR_CRYPTO || ngtcp2_err_is_fatal(rv)) {
                mark_disconnected(ep, rv);
                if (ep->is_server && ep->allow_reconnect) {
                    teardown_conn(ep);
                }
                break;
            }
        }
    }

    if (ep->conn && !ep->closed) {
        ngtcp2_tstamp ts = quic_now_ns();
        ngtcp2_tstamp exp = ngtcp2_conn_get_expiry(ep->conn);
        if (exp <= ts) {
            int rv = ngtcp2_conn_handle_expiry(ep->conn, ts);
            if (rv != 0) {
                mark_disconnected(ep, rv);
                if (ep->is_server && ep->allow_reconnect) {
                    teardown_conn(ep);
                }
                return 0;
            }
        }
        flush_tx(ep);
    }
    return 0;
}

/* --------------------------------------------------------------------------
 * State Inspection & Lane Send APIs
 * -------------------------------------------------------------------------- */
bool gx_quic_is_connected(const gx_quic_endpoint_t *ep) {
    return ep ? (ep->connected && !ep->closed) : false;
}

bool gx_quic_is_closed(const gx_quic_endpoint_t *ep) {
    return ep ? ep->closed : true;
}

bool gx_quic_pin_failed(const gx_quic_endpoint_t *ep) {
    return ep ? ep->pin_failed : false;
}

uint64_t gx_quic_last_rx_age_ms(const gx_quic_endpoint_t *ep) {
    if (!ep || ep->last_rx_ns == 0) return 0;
    uint64_t now = quic_now_ns();
    return (now > ep->last_rx_ns) ? (now - ep->last_rx_ns) / 1000000ULL : 0;
}

int gx_quic_send_control(gx_quic_endpoint_t *ep, const uint8_t *data, uint32_t len) {
    if (!ep || !ep->conn || !ep->connected || ep->closed) return -1;
    if (len > GX_QUIC_MAX_CONTROL_MSG || (len > 0 && !data)) return -1;

    if (!ep->ctrl_stream_open) {
        int64_t sid = -1;
        if (ngtcp2_conn_open_bidi_stream(ep->conn, &sid, NULL) != 0) return -1;
        ep->ctrl_stream_id = sid;
        ep->ctrl_tx.in_use = true;
        ep->ctrl_tx.is_control = true;
        ep->ctrl_tx.stream_id = sid;
        ep->ctrl_stream_open = true;
    }

    size_t need = ep->ctrl_tx.len + 4u + (size_t)len;
    if (need > ep->ctrl_tx.cap) {
        size_t new_cap = ep->ctrl_tx.cap ? ep->ctrl_tx.cap * 2u : 4096u;
        while (new_cap < need) new_cap *= 2u;
        uint8_t *nb = (uint8_t *)realloc(ep->ctrl_tx.buf, new_cap);
        if (!nb) return -1;
        ep->ctrl_tx.buf = nb;
        ep->ctrl_tx.cap = new_cap;
    }

    uint8_t *dst = ep->ctrl_tx.buf + ep->ctrl_tx.len;
    dst[0] = (uint8_t)(len & 0xFFu);
    dst[1] = (uint8_t)((len >> 8) & 0xFFu);
    dst[2] = (uint8_t)((len >> 16) & 0xFFu);
    dst[3] = (uint8_t)((len >> 24) & 0xFFu);
    if (len > 0) memcpy(dst + 4u, data, len);
    ep->ctrl_tx.len += 4u + (size_t)len;

    flush_tx(ep);
    return 0;
}

int gx_quic_send_frame(gx_quic_endpoint_t *ep, const uint8_t *data, uint32_t len,
                       int64_t *out_stream_id) {
    if (!ep || !ep->conn || !ep->connected || ep->closed) return -1;
    if (len > GX_QUIC_MAX_FRAME_MSG || (len > 0 && !data)) return -1;

    struct gx_tx_stream *slot = NULL;
    for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) {
        if (!ep->tx_uni[i].in_use) {
            slot = &ep->tx_uni[i];
            break;
        }
    }
    if (!slot) return -1;

    int64_t sid = -1;
    if (ngtcp2_conn_open_uni_stream(ep->conn, &sid, NULL) != 0) {
        return -1;
    }

    uint8_t *copy = NULL;
    if (len > 0) {
        copy = (uint8_t *)malloc(len);
        if (!copy) {
            ngtcp2_conn_shutdown_stream_write(ep->conn, 0, sid, 1);
            return -1;
        }
        memcpy(copy, data, len);
    }

    memset(slot, 0, sizeof(*slot));
    slot->in_use = true;
    slot->stream_id = sid;
    slot->buf = copy;
    slot->len = len;
    slot->cap = len;
    if (out_stream_id) *out_stream_id = sid;

    flush_tx(ep);
    return 0;
}

int gx_quic_reset_stream(gx_quic_endpoint_t *ep, int64_t stream_id, uint64_t app_err_code) {
    if (!ep || !ep->conn || stream_id < 0) return -1;
    for (uint32_t i = 0; i < GX_QUIC_MAX_TX_STREAMS; i++) {
        if (ep->tx_uni[i].in_use && ep->tx_uni[i].stream_id == stream_id) {
            free_tx_stream(&ep->tx_uni[i]);
            break;
        }
    }
    int rv = ngtcp2_conn_shutdown_stream_write(ep->conn, 0, stream_id, app_err_code);
    flush_tx(ep);
    return (rv == 0) ? 0 : -1;
}

int gx_quic_send_datagram(gx_quic_endpoint_t *ep, const uint8_t *data, uint32_t len) {
    if (!ep || !ep->conn || !ep->connected || ep->closed) return -1;
    if (len == 0 || len > GX_QUIC_DGRAM_LIMIT || !data) return -1;
    if (ep->dgram_count >= GX_QUIC_MAX_DGRAM_QUEUE) {
        /* Drop oldest datagram (real-time audio prefers newest packet) */
        ep->dgram_head = (ep->dgram_head + 1u) % GX_QUIC_MAX_DGRAM_QUEUE;
        ep->dgram_count--;
    }
    struct gx_dgram_item *item = &ep->dgram_q[ep->dgram_tail];
    memcpy(item->data, data, len);
    item->len = len;
    ep->dgram_tail = (ep->dgram_tail + 1u) % GX_QUIC_MAX_DGRAM_QUEUE;
    ep->dgram_count++;

    flush_tx(ep);
    return 0;
}

void gx_quic_close(gx_quic_endpoint_t *ep, uint64_t app_err_code) {
    if (!ep || !ep->conn || ep->closed) return;
    uint8_t pkt[GX_QUIC_MAX_PKT_SIZE];
    ngtcp2_path_storage ps;
    ngtcp2_path_storage_zero(&ps);
    ngtcp2_pkt_info pi;
    ngtcp2_ccerr ccerr;
    ngtcp2_ccerr_set_application_error(&ccerr, app_err_code, NULL, 0);
    ngtcp2_ssize n = ngtcp2_conn_write_connection_close(
        ep->conn, &ps.path, &pi, pkt, sizeof(pkt), &ccerr, quic_now_ns());
    if (n > 0) {
        send_udp(ep, pkt, (size_t)n);
    }
    ep->connected = false;
    ep->closed = true;
}
