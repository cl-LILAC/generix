/* OpenSSL and descriptor operations for the isolated Relay worker only.
 * One control connection, optional single-use data connection. No Lisp callbacks. */
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <openssl/ssl.h>
#include <openssl/err.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <string.h>
#include <sys/prctl.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>
#if OPENSSL_VERSION_NUMBER < 0x40100000L
#define ASN1_STRING_get_length ASN1_STRING_length
#endif

static SSL_CTX *ctx;
static SSL *control;
static struct sockaddr_in peer;
static struct in_addr local;
static int udp = -1, listener = -1, channel = -1, offer = -1;
static char pin[65], code[9];

static void drop(int *fd) {
    if (*fd >= 0) close(*fd);
    *fd = -1;
}
static int bound(int type, int port) {
    int fd = socket(AF_INET, type | SOCK_CLOEXEC, 0);
    if (fd < 0) return -1;
    int one = 1;
    if (type == SOCK_STREAM) setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
    struct sockaddr_in addr = {.sin_family = AF_INET, .sin_port = htons(port), .sin_addr = local};
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) ||
        (type == SOCK_STREAM && listen(fd, 4))) drop(&fd);
    return fd;
}
static int listen_port(int *fd, int first) {
    drop(fd);
    for (int p = first; p <= 1764; p++)
        if ((*fd = bound(SOCK_STREAM, p)) >= 0) return p;
    return -1;
}
/* Only the designated peer can reach enrollment. A first contact is
 * quarantined until interactive code comparison. Both certificate roles
 * require proof of possession, a current self-signed leaf, and matching CN. */
static int check_chain(int ok, X509_STORE_CTX *store) {
    return ok || (X509_STORE_CTX_get_error_depth(store) == 0 &&
                  X509_STORE_CTX_get_error(store) == X509_V_ERR_DEPTH_ZERO_SELF_SIGNED_CERT);
}
int relay_init(const char *host, const char *cert, const char *key) {
    signal(SIGPIPE, SIG_IGN);
    pid_t parent = getppid();
    if (prctl(PR_SET_PDEATHSIG, SIGKILL) || getppid() != parent) return -1;
    peer.sin_family = AF_INET;
    if (inet_pton(AF_INET, host, &peer.sin_addr) != 1) return -1;
    /* Ask the routing table for the selected local interface without sending.
     * Both listeners and ephemeral payload offers bind to this address only. */
    int route = socket(AF_INET, SOCK_DGRAM | SOCK_CLOEXEC, 0);
    struct sockaddr_in src;
    socklen_t len = sizeof(src);
    peer.sin_port = htons(1716);
    int failed = route < 0 || connect(route, (struct sockaddr *)&peer, sizeof(peer)) ||
                 getsockname(route, (struct sockaddr *)&src, &len);
    drop(&route);
    if (failed || !src.sin_addr.s_addr) return -1;
    local = src.sin_addr;
    ctx = SSL_CTX_new(TLS_method());
    if (!ctx || !SSL_CTX_set_min_proto_version(ctx, TLS1_2_VERSION) ||
        !SSL_CTX_use_certificate_file(ctx, cert, SSL_FILETYPE_PEM) ||
        !SSL_CTX_use_PrivateKey_file(ctx, key, SSL_FILETYPE_PEM) ||
        !SSL_CTX_check_private_key(ctx)) return -1;
    SSL_CTX_set_verify(ctx, SSL_VERIFY_PEER | SSL_VERIFY_FAIL_IF_NO_PEER_CERT, check_chain);
    SSL_CTX_set_options(ctx, SSL_OP_NO_TICKET | SSL_OP_NO_RENEGOTIATION);
    SSL_CTX_set_session_cache_mode(ctx, SSL_SESS_CACHE_OFF);
    udp = bound(SOCK_DGRAM, 1716);
    if (udp < 0) return -2;
    return listen_port(&listener, 1716);
}
int relay_announce(const char *data, int size) {
    peer.sin_port = htons(1716);
    return sendto(udp, data, size, 0, (struct sockaddr *)&peer, sizeof(peer));
}
static int ready(int fd, int timeout) {
    struct pollfd f = {fd, POLLIN, 0};
    return poll(&f, 1, timeout) > 0;
}
static int accept_peer(int server) {
    struct sockaddr_in addr;
    socklen_t len = sizeof(addr);
    int fd = accept4(server, (struct sockaddr *)&addr, &len, SOCK_CLOEXEC);
    if (fd >= 0 && addr.sin_addr.s_addr != peer.sin_addr.s_addr) drop(&fd);
    return fd;
}
static int dial(int port) {
    if (port < 1716 || port > 1764) return -1;
    int fd = socket(AF_INET, SOCK_STREAM | SOCK_CLOEXEC | SOCK_NONBLOCK, 0);
    if (fd < 0) return -1;
    peer.sin_port = htons(port);
    struct pollfd p = {fd, POLLOUT, 0};
    int error;
    socklen_t len = sizeof(error);
    if (connect(fd, (struct sockaddr *)&peer, sizeof(peer)) &&
        (errno != EINPROGRESS || poll(&p, 1, 4500) <= 0 ||
         getsockopt(fd, SOL_SOCKET, SO_ERROR, &error, &len) || error)) drop(&fd);
    if (fd >= 0 && fcntl(fd, F_SETFL, 0)) drop(&fd);
    return fd;
}
static void timeout(int fd) {
    struct timeval t = {.tv_sec = 8};
    setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &t, sizeof(t));
    setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &t, sizeof(t));
}
static SSL *handshake(int fd, int server, const char *id, const char *expected) {
    if (fd < 0 || !*id) return NULL;
    timeout(fd);
    ERR_clear_error();
    SSL *s = SSL_new(ctx);
    if (!s) return NULL;
    if (!SSL_set_fd(s, fd) || (server ? SSL_accept(s) : SSL_connect(s)) != 1) goto bad;
    X509 *cert = SSL_get_peer_certificate(s);
    if (!cert) goto bad;
    char hash[65];
    unsigned char md[32];
    unsigned len = 0;
    const X509_NAME *subject = X509_get_subject_name(cert);
    int idx = X509_NAME_get_index_by_NID(subject, NID_commonName, -1);
    const ASN1_STRING *cn = idx < 0 ? NULL : X509_NAME_ENTRY_get_data(X509_NAME_get_entry(subject, idx));
    int valid = cn && X509_NAME_get_index_by_NID(subject, NID_commonName, idx) < 0 &&
                (size_t)ASN1_STRING_get_length(cn) == strlen(id) &&
                memcmp(ASN1_STRING_get0_data(cn), id, strlen(id)) == 0 &&
                X509_verify(cert, X509_get0_pubkey(cert)) == 1 &&
                X509_digest(cert, EVP_sha256(), md, &len) && len == 32;
    X509_free(cert);
    if (!valid) goto bad;
    for (int i = 0; i < 32; i++) snprintf(hash + 2*i, 3, "%02x", md[i]);
    if (*expected && strcmp(hash, expected)) goto bad;
    memcpy(pin, hash, sizeof(pin));
    return s;
bad:
    SSL_free(s);
    return NULL;
}
void relay_disconnect(void) {
    SSL_free(control);
    control = NULL;
    drop(&channel);
    drop(&offer);
}
const char *relay_pin(void) { return pin; }
const char *relay_code(const char *timestamp) {
    /* Match Android PairingHandler.getVerificationKey (v8). */
    const unsigned char *a, *b;
    unsigned char *left = NULL, *right = NULL, digest[32];
    int m = i2d_PUBKEY(X509_get0_pubkey(SSL_get_certificate(control)), &left);
    X509 *remote = SSL_get_peer_certificate(control);
    int n = i2d_PUBKEY(X509_get0_pubkey(remote), &right);
    X509_free(remote);
    EVP_MD_CTX *hash = EVP_MD_CTX_new();
    code[0] = 0;
    if (m > 0 && n > 0 && hash) {
        int cmp = memcmp(left, right, m < n ? m : n);
        int first = cmp > 0 || (!cmp && m > n);
        a = first ? left : right;
        b = first ? right : left;
        if (EVP_DigestInit_ex(hash, EVP_sha256(), NULL) &&
            EVP_DigestUpdate(hash, a, first ? m : n) &&
            EVP_DigestUpdate(hash, b, first ? n : m) &&
            EVP_DigestUpdate(hash, timestamp, strlen(timestamp)) &&
            EVP_DigestFinal_ex(hash, digest, NULL))
            for (int i = 0; i < 4; i++) snprintf(code + 2*i, 3, "%02X", digest[i]);
    }
    EVP_MD_CTX_free(hash);
    OPENSSL_free(left);
    OPENSSL_free(right);
    return code;
}
/* 1 = parent, 2 = TLS line, 3 = UDP, 4 = TCP. */
int relay_wait(int ms) {
    struct pollfd f[] = {{0,POLLIN,0},{channel,POLLIN,0},{udp,POLLIN,0},{listener,POLLIN,0}};
    int pending = control && SSL_pending(control);
    if (poll(f, 4, pending ? 0 : ms) < 0) return errno == EINTR ? 0 : -1;
    if (f[0].revents) return 1;
    if (pending || f[1].revents) return 2;
    if (f[2].revents) return 3;
    if (f[3].revents) return 4;
    return 0;
}
int relay_udp(char *buf, int cap) {
    struct sockaddr_in addr;
    socklen_t len = sizeof(addr);
    int n = recvfrom(udp, buf, cap, MSG_TRUNC, (struct sockaddr *)&addr, &len);
    return n > 0 && n <= cap && addr.sin_addr.s_addr == peer.sin_addr.s_addr ? n : 0;
}
int relay_accept(void) {
    int fd = accept_peer(listener);
    if (channel >= 0) drop(&fd);
    if (fd < 0) return 0;
    channel = fd;
    timeout(fd);
    return 1;
}
int relay_dial(int port) {
    channel = dial(port);
    if (channel < 0) return 0;
    timeout(channel);
    return 1;
}
int relay_secure(int server, const char *id, const char *expected) {
    control = handshake(channel, server, id, expected);
    return control != NULL;
}
int relay_write(const char *buf, int n) {
    return control ? SSL_write(control, buf, n) : (int)send(channel, buf, n, MSG_NOSIGNAL);
}
int relay_line(char *buf, int cap) {
    /* Never consume bytes beyond the cleartext identity before STARTTLS. */
    time_t start = time(NULL);
    for (int i=0; i<cap; i++) {
        int n = control ? SSL_read(control, buf+i, 1) : (int)recv(channel, buf+i, 1, 0);
        if (n != 1 || (! (i % 128) && time(NULL) - start > 10)) break;
        if (buf[i] == '\n') return i;
    }
    return -1;
}
int relay_offer(void) { return listen_port(&offer, 1739); }
int relay_payload(int port, const char *id, unsigned char *data, int n) {
    if (!control || (port && (port < 1739 || port > 1764))) return 0;
    int fd = port ? dial(port) : (ready(offer, 10000) ? accept_peer(offer) : -1);
    drop(&offer);
    SSL *s = handshake(fd, !port, id, pin);
    int done = 0;
    if (s) {
        time_t start = time(NULL);
        while (done < n && time(NULL)-start < 90) {
            int chunk = n-done > 65536 ? 65536 : n-done;
            int rc = port ? SSL_read(s,data+done,chunk) : SSL_write(s,data+done,chunk);
            if (rc <= 0) break;
            done += rc;
        }
        SSL_shutdown(s);
        SSL_free(s);
    }
    drop(&fd);
    return n > 0 && done == n;
}
