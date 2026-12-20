/* Gemini transport. The caller supplies a verified IPv4 endpoint, the
 * requested host, port and an approved SPKI fingerprint (or "-"). Never
 * release stdin on an unknown key, even after a successful probe. */
#define OPENSSL_API_COMPAT 30000
#include <stdlib.h>
#include <arpa/inet.h>
#include <signal.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include <openssl/ssl.h>
#include <openssl/x509v3.h>

static int exchange(SSL *ssl, const char *host, const char *pin) {
    struct in_addr literal;
    int ip = inet_pton(AF_INET, host, &literal);
    if (!ip && !SSL_set_tlsext_host_name(ssl, host)) return 1;
    if (SSL_connect(ssl) != 1) return 1;
    X509 *cert = SSL_get0_peer_certificate(ssl);
    if (!cert || X509_cmp_current_time(X509_get0_notBefore(cert)) != -1 ||
        X509_cmp_current_time(X509_get0_notAfter(cert)) != 1) return 2;
    if ((ip ? X509_check_ip_asc(cert, host, 0)
            : X509_check_host(cert, host, 0, X509_CHECK_FLAG_NO_PARTIAL_WILDCARDS, NULL)) != 1)
        return 2;
    unsigned char *der = NULL, digest[EVP_MAX_MD_SIZE];
    unsigned int size;
    int len = i2d_X509_PUBKEY(X509_get_X509_PUBKEY(cert), &der);
    if (len <= 0) return 1;
    int ok = EVP_Digest(der, len, digest, &size, EVP_sha256(), NULL);
    OPENSSL_free(der);
    if (!ok || size != 32) return 1;
    char hex[65];
    for (unsigned i = 0; i < size; i++) snprintf(hex + 2*i, 3, "%02x", digest[i]);
    if (strcmp(hex, pin)) {
        printf("KEY %s\n", hex);
        BIO *out = BIO_new_fp(stdout, BIO_NOCLOSE);
        if (!out) return 1;
        ASN1_TIME_print(out, X509_get0_notBefore(cert));
        BIO_puts(out, " to ");
        ASN1_TIME_print(out, X509_get0_notAfter(cert));
        BIO_free(out);
        return 0;
    }
    char buf[16384];
    size_t n = fread(buf, 1, 1027, stdin);
    if (n < 3 || n > 1026 || memcmp(buf+n-2, "\r\n", 2) || memchr(buf, '\n', n-2)
        || memchr(buf, '\r', n-2) || SSL_write(ssl, buf, (int)n) != (int)n) return 1;
    puts("OK");
    size_t total = 0;
    for (;;) {
        int got = SSL_read(ssl, buf, sizeof(buf));
        if (got <= 0) return SSL_get_error(ssl, got) == SSL_ERROR_ZERO_RETURN ? 0 : 3;
        total += got;
        if (total > 1048576 + 1029 || fwrite(buf, 1, got, stdout) != (size_t)got) return 3;
    }
}

int main(int argc, char **argv) {
    if (argc != 5) return 1;
    signal(SIGPIPE, SIG_IGN);
    alarm(20);
    struct sockaddr_in dst = {.sin_family = AF_INET, .sin_port = htons(atoi(argv[3]))};
    if (inet_pton(AF_INET, argv[1], &dst.sin_addr) != 1) return 1;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0 || connect(fd, (struct sockaddr *)&dst, sizeof(dst))) return 1;
    SSL_CTX *ctx = SSL_CTX_new(TLS_client_method());
    if (!ctx || !SSL_CTX_set_min_proto_version(ctx, TLS1_2_VERSION)) return 1;
    SSL *ssl = SSL_new(ctx);
    if (!ssl || !SSL_set_fd(ssl, fd)) return 1;
    int status = exchange(ssl, argv[2], argv[4]);
    SSL_shutdown(ssl);
    SSL_free(ssl);
    SSL_CTX_free(ctx);
    close(fd);
    return status;
}
