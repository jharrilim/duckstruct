/* TLS for the `net` module's connections, over Mbed TLS (see docs/design/https.md): those it
 * makes, and those a listener with a certificate accepts. Linked, with it, into a program
 * that can make or take a TLS connection, along with `net.c`, which calls
 * the functions here, for each connection on one thread at a time, and does the waiting: none of them
 * waits. The socket is `net.c`'s, and non-blocking.
 *
 * Those that can't finish say what to wait for (`TLS_WANT_READ`, `TLS_WANT_WRITE`), and are
 * then called again in the same way. Which one isn't always the obvious one: reading can
 * have to send something first.
 *
 * What went wrong is given as `net.c`'s codes are: an errno name for the socket's own
 * failures, and for TLS's, `TLS ` or `UNTRUSTED ` and the problem in words, for a person. */

#include <errno.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include "mbedtls/ssl.h"
#include "mbedtls/pk.h"
#include "mbedtls/x509_crt.h"
#include "psa/crypto.h"

#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

/* As in `net.c`. */
enum { TLS_WANT_READ = -1, TLS_WANT_WRITE = -2, TLS_END = -3, TLS_FAILED = -4 };
const char *ds_net_errno_name(int err);

void *ds_tls_server_share(void *server);
void ds_tls_server_free(void *server);

/* What the functions Mbed TLS calls give for a socket that failed: no number of its own. */
#define SOCKET_FAILED (-1)

typedef struct {
  mbedtls_ssl_context ssl;
  int fd;
  int err; /* the socket's errno, once it has failed */
  struct server *server; /* the listener's side of it, for one that's accepted */
} tls;

static mbedtls_ssl_config config;
static mbedtls_x509_crt roots;
static int ready;
static pthread_mutex_t setting_up = PTHREAD_MUTEX_INITIALIZER;

/* Where systems keep the certificates they trust, in one file. */
static const char *const ROOTS[] = {
    "/etc/ssl/certs/ca-certificates.crt",                /* Debian, Ubuntu, Arch, Alpine */
    "/etc/pki/tls/certs/ca-bundle.crt",                  /* Fedora, Red Hat */
    "/etc/ssl/ca-bundle.pem",                            /* openSUSE */
    "/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem", /* Red Hat */
    "/etc/ssl/cert.pem",                                 /* macOS, Alpine */
};

/* Reads the trusted certificates, the first time: those in the file `SSL_CERT_FILE` names,
 * or else the system's. Any that can't be read are left out. Gives what's wrong, or NULL. */
static const char *load_roots(void) {
  const char *named = getenv("SSL_CERT_FILE");
  mbedtls_x509_crt_init(&roots);
  if (named && *named) {
    mbedtls_x509_crt_parse_file(&roots, named);
    if (roots.raw.p) return NULL;
    mbedtls_x509_crt_free(&roots);
    return "TLS there are no certificates in the file SSL_CERT_FILE names";
  }
  for (size_t i = 0; i < sizeof ROOTS / sizeof *ROOTS; i++) {
    mbedtls_x509_crt_parse_file(&roots, ROOTS[i]);
    if (roots.raw.p) return NULL;
    mbedtls_x509_crt_free(&roots);
    mbedtls_x509_crt_init(&roots);
  }
  return "TLS no trusted certificates found: install ca-certificates, or set SSL_CERT_FILE";
}

static const char *protocols[] = {"http/1.1", NULL};

/* With the lock. */
static const char *set_up_once(void) {
  if (ready) return NULL;
  if (psa_crypto_init() != PSA_SUCCESS) return "TLS it has no random numbers to use";
  const char *problem = load_roots();
  if (problem) return problem;
  mbedtls_ssl_config_init(&config);
  if (mbedtls_ssl_config_defaults(&config, MBEDTLS_SSL_IS_CLIENT, MBEDTLS_SSL_TRANSPORT_STREAM,
                                  MBEDTLS_SSL_PRESET_DEFAULT) != 0 ||
      mbedtls_ssl_conf_alpn_protocols(&config, protocols) != 0) {
    mbedtls_ssl_config_free(&config);
    mbedtls_x509_crt_free(&roots);
    return "TLS it couldn't be set up";
  }
  mbedtls_ssl_conf_authmode(&config, MBEDTLS_SSL_VERIFY_REQUIRED);
  mbedtls_ssl_conf_ca_chain(&config, &roots, NULL);
  ready = 1;
  return NULL;
}

static const char *set_up(void) {
  pthread_mutex_lock(&setting_up);
  const char *problem = set_up_once();
  pthread_mutex_unlock(&setting_up);
  return problem;
}

static int send_some(void *to, const unsigned char *data, size_t len) {
  tls *t = to;
  ssize_t sent = send(t->fd, data, len, MSG_NOSIGNAL);
  if (sent >= 0) return (int)sent;
  if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return MBEDTLS_ERR_SSL_WANT_WRITE;
  t->err = errno;
  return SOCKET_FAILED;
}

static int receive_some(void *from, unsigned char *data, size_t len) {
  tls *t = from;
  ssize_t got = recv(t->fd, data, len, 0);
  if (got >= 0) return (int)got;
  if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return MBEDTLS_ERR_SSL_WANT_READ;
  t->err = errno;
  return SOCKET_FAILED;
}

/* Why a certificate was refused, from Mbed TLS's flags. There can be several: first what
 * makes the others beside the point. */
static const char *untrusted(uint32_t flags) {
  if (flags & MBEDTLS_X509_BADCERT_EXPIRED) return "UNTRUSTED its certificate has expired";
  if (flags & MBEDTLS_X509_BADCERT_FUTURE) return "UNTRUSTED its certificate isn't valid yet";
  if (flags & (MBEDTLS_X509_BADCERT_BAD_MD | MBEDTLS_X509_BADCERT_BAD_PK | MBEDTLS_X509_BADCERT_BAD_KEY))
    return "UNTRUSTED its certificate is signed in a way that isn't safe any more";
  if (flags & MBEDTLS_X509_BADCERT_NOT_TRUSTED)
    return "UNTRUSTED its certificate isn't signed by anyone this system trusts";
  if (flags & MBEDTLS_X509_BADCERT_CN_MISMATCH) return "UNTRUSTED its certificate is for another name";
  return "UNTRUSTED its certificate isn't one for a server";
}

/* The code for the failure `err` of a call on `t`. */
static const char *why(tls *t, int err) {
  static _Thread_local char other[48];
  if (err == SOCKET_FAILED && t->err) return ds_net_errno_name(t->err);
  switch (err) {
  case MBEDTLS_ERR_X509_CERT_VERIFY_FAILED: return untrusted(mbedtls_ssl_get_verify_result(&t->ssl));
  case MBEDTLS_ERR_SSL_CONN_EOF: return "TLS the other side ended it without saying so, so part may be missing";
  case MBEDTLS_ERR_SSL_FATAL_ALERT_MESSAGE: return "TLS the other side refused it";
  case MBEDTLS_ERR_SSL_BAD_PROTOCOL_VERSION:
  case MBEDTLS_ERR_SSL_HANDSHAKE_FAILURE:
    return "TLS the other side has no version or cipher of it in common";
  case MBEDTLS_ERR_SSL_INVALID_RECORD:
  case MBEDTLS_ERR_SSL_UNEXPECTED_MESSAGE:
  case MBEDTLS_ERR_SSL_UNEXPECTED_RECORD:
  case MBEDTLS_ERR_SSL_DECODE_ERROR:
    return "TLS the other side sent something that isn't TLS";
  case MBEDTLS_ERR_SSL_INVALID_MAC: return "TLS what arrived was changed on its way";
  }
  /* (Two of these at once would both give the later number.) */
  snprintf(other, sizeof other, "TLS Mbed TLS gave error -0x%04x", (unsigned)-err);
  return other;
}

/* What a call on `t` that gave `err` gives `net.c`. */
static int outcome(tls *t, int err, const char **code) {
  if (err == MBEDTLS_ERR_SSL_WANT_READ) return TLS_WANT_READ;
  if (err == MBEDTLS_ERR_SSL_WANT_WRITE) return TLS_WANT_WRITE;
  *code = why(t, err);
  return TLS_FAILED;
}

void ds_tls_free(void *of) {
  tls *t = of;
  if (!t) return;
  mbedtls_ssl_free(&t->ssl);
  ds_tls_server_free(t->server);
  free(t);
}

/* TLS for the connected socket `fd`, with the server `name` (a host's name, or an address),
 * which its certificate must be for. NULL, and why, if it can't be set up. */
void *ds_tls_new(int fd, const char *name, const char **code) {
  *code = set_up();
  if (*code) return NULL;
  tls *t = calloc(1, sizeof *t);
  if (!t) {
    *code = "ENOMEM";
    return NULL;
  }
  t->fd = fd;
  mbedtls_ssl_init(&t->ssl);
  int err = mbedtls_ssl_setup(&t->ssl, &config);
  if (!err) err = mbedtls_ssl_set_hostname(&t->ssl, name);
  if (err) {
    *code = why(t, err);
    ds_tls_free(t);
    return NULL;
  }
  mbedtls_ssl_set_bio(&t->ssl, t, send_some, receive_some, NULL);
  return t;
}

/* What a listener's connections are set up with: its certificate chain, and their key. It's there until
 * the listener and all of those are gone, whichever threads they're on. */
typedef struct server {
  atomic_long users;
  mbedtls_ssl_config config;
  mbedtls_x509_crt chain;
  mbedtls_pk_context key;
} server;

void ds_tls_server_free(void *of) {
  server *s = of;
  if (!s || atomic_fetch_sub(&s->users, 1) > 1) return;
  mbedtls_ssl_config_free(&s->config);
  mbedtls_x509_crt_free(&s->chain);
  mbedtls_pk_free(&s->key);
  free(s);
}

/* It, for one more to use: a connection, or the same listener on another thread. */
void *ds_tls_server_share(void *of) {
  if (of) atomic_fetch_add(&((server *)of)->users, 1);
  return of;
}

/* What's wrong with a private key `key`, from what parsing it gave. Mbed TLS reads no
 * encrypted PKCS#8, so it's known by its PEM label ("ENCRYPTED PRIVATE KEY"), as an older
 * encrypted key is by its header ("Proc-Type: 4,ENCRYPTED"). */
static const char *bad_key(int err, const char *key) {
  if (strstr(key, "ENCRYPTED")) err = MBEDTLS_ERR_PK_PASSWORD_REQUIRED;
  switch (err) {
  case MBEDTLS_ERR_PK_PASSWORD_REQUIRED:
    return "TLS the private key is encrypted: give it decrypted (`openssl pkey -in key.pem`)";
  case MBEDTLS_ERR_PK_UNKNOWN_PK_ALG:
  case MBEDTLS_ERR_PK_FEATURE_UNAVAILABLE:
    return "TLS the private key is of a kind that isn't supported: use RSA or ECDSA (P-256, P-384, P-521)";
  }
  return "TLS the private key can't be read: give it as PEM (PKCS#8, or SEC 1 or PKCS#1)";
}

/* A server's TLS, with the certificate chain `cert` (PEM: its own first, then those that
 * signed it) and the private key `key` (PEM) for its own, each `len` bytes and a NUL. NULL,
 * and why, if they can't be read or don't go together. */
void *ds_tls_server(const char *cert, size_t cert_len, const char *key, size_t key_len,
                    const char **code) {
  if (psa_crypto_init() != PSA_SUCCESS) {
    *code = "TLS it has no random numbers to use";
    return NULL;
  }
  server *s = calloc(1, sizeof *s);
  if (!s) {
    *code = "ENOMEM";
    return NULL;
  }
  atomic_init(&s->users, 1);
  mbedtls_ssl_config_init(&s->config);
  mbedtls_x509_crt_init(&s->chain);
  mbedtls_pk_init(&s->key);
  int err = mbedtls_x509_crt_parse(&s->chain, (const unsigned char *)cert, cert_len);
  if (err || !s->chain.raw.p) {
    *code = "TLS the certificate can't be read: give it as PEM, its own first";
  } else if ((err = mbedtls_pk_parse_key(&s->key, (const unsigned char *)key, key_len, NULL, 0))) {
    *code = bad_key(err, key);
  } else if (mbedtls_pk_check_pair(&s->chain.pk, &s->key) != 0) {
    *code = "TLS the private key isn't the one for the certificate";
  } else if (mbedtls_ssl_config_defaults(&s->config, MBEDTLS_SSL_IS_SERVER, MBEDTLS_SSL_TRANSPORT_STREAM,
                                         MBEDTLS_SSL_PRESET_DEFAULT) != 0 ||
             mbedtls_ssl_conf_alpn_protocols(&s->config, protocols) != 0 ||
             mbedtls_ssl_conf_own_cert(&s->config, &s->chain, &s->key) != 0) {
    *code = "TLS it couldn't be set up";
  } else {
    return s;
  }
  ds_tls_server_free(s);
  return NULL;
}

/* TLS for the socket `fd`, accepted by a listener with `of`'s certificate. NULL, and why, if it
 * can't be set up. */
void *ds_tls_accept(int fd, void *of, const char **code) {
  server *s = of;
  tls *t = calloc(1, sizeof *t);
  if (!t) {
    *code = "ENOMEM";
    return NULL;
  }
  t->fd = fd;
  t->server = ds_tls_server_share(s);
  mbedtls_ssl_init(&t->ssl);
  int err = mbedtls_ssl_setup(&t->ssl, &s->config);
  if (err) {
    *code = why(t, err);
    ds_tls_free(t);
    return NULL;
  }
  mbedtls_ssl_set_bio(&t->ssl, t, send_some, receive_some, NULL);
  return t;
}

/* 0 once the two sides have agreed, and the server has proved who it is. */
int ds_tls_handshake(void *of, const char **code) {
  tls *t = of;
  int err = mbedtls_ssl_handshake(&t->ssl);
  if (err == MBEDTLS_ERR_SSL_CONN_EOF) {
    *code = "TLS the other side ended it";
    return TLS_FAILED;
  }
  return err ? outcome(t, err, code) : 0;
}

/* Up to `len` bytes: how many, or `TLS_END` once the other side has said it's done. One that
 * just stops is a failure: someone on the way could have cut off what it sent. */
int ds_tls_read(void *of, char *to, int len, const char **code) {
  tls *t = of;
  int got;
  do got = mbedtls_ssl_read(&t->ssl, (unsigned char *)to, (size_t)len);
  while (got == MBEDTLS_ERR_SSL_RECEIVED_NEW_SESSION_TICKET);
  if (got > 0) return got;
  if (got == MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY) return TLS_END;
  return outcome(t, got ? got : MBEDTLS_ERR_SSL_CONN_EOF, code);
}

/* Whether `ds_tls_read` has something to go on with that the socket no longer shows. */
int ds_tls_pending(void *of) { return mbedtls_ssl_check_pending(&((tls *)of)->ssl); }

/* Writes some of the `len` bytes (more than 0): how many. After a `TLS_WANT_...`, the next
 * write must be of the same ones. */
int ds_tls_write(void *of, const char *from, int64_t len, const char **code) {
  tls *t = of;
  int sent = mbedtls_ssl_write(&t->ssl, (const unsigned char *)from, (size_t)len);
  return sent >= 0 ? sent : outcome(t, sent, code);
}

/* Says there's no more to come: 0 once it's sent. */
int ds_tls_goodbye(void *of, const char **code) {
  tls *t = of;
  int err = mbedtls_ssl_close_notify(&t->ssl);
  return err ? outcome(t, err, code) : 0;
}
