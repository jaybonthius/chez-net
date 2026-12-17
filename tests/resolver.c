#include <arpa/inet.h>
#include <assert.h>
#include <netdb.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

/* DNS cannot reliably stall on demand, or guarantee which loopback
   addresses localhost names. */
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t changed = PTHREAD_COND_INITIALIZER;
static int entered, allowed, freed;

void await_lookups(int started, int finished)
{
    pthread_mutex_lock(&lock);
    while (entered < started || freed < finished) pthread_cond_wait(&changed, &lock);
    assert(entered == started && freed == finished);
    pthread_mutex_unlock(&lock);
}

void allow_lookups(int count)
{
    pthread_mutex_lock(&lock);
    allowed = count;
    pthread_cond_broadcast(&changed);
    pthread_mutex_unlock(&lock);
}

struct response {
    struct addrinfo first, second;
    struct sockaddr_in6 v6;
    struct sockaddr_in v4;
};

int getaddrinfo(const char *host, const char *service, const struct addrinfo *hints, struct addrinfo **result)
{
    if (strcmp(host, "bad name:") == 0) return EAI_NONAME;
    pthread_mutex_lock(&lock);
    int ticket = ++entered;
    pthread_cond_broadcast(&changed);
    while (ticket > allowed) pthread_cond_wait(&changed, &lock);
    pthread_mutex_unlock(&lock);

    /* Read every argument after the caller can abandon it and collect. */
    assert(strcmp(host, "localhost") == 0);
    assert(hints->ai_family == AF_UNSPEC && hints->ai_socktype == SOCK_STREAM && hints->ai_protocol == IPPROTO_TCP);
    struct response *r = calloc(1, sizeof *r);
    assert(r);
    r->v6.sin6_family = AF_INET6;
    r->v6.sin6_addr = in6addr_loopback;
    r->v4.sin_family = AF_INET;
    r->v4.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    r->v4.sin_port = r->v6.sin6_port = htons(atoi(service));
#ifdef __APPLE__
    r->v6.sin6_len = sizeof r->v6;
    r->v4.sin_len = sizeof r->v4;
#endif
    r->first.ai_family = AF_INET6;
    r->first.ai_addrlen = sizeof r->v6;
    r->first.ai_addr = (struct sockaddr *)&r->v6;
    r->first.ai_next = &r->second;
    r->second.ai_family = AF_INET;
    r->second.ai_addrlen = sizeof r->v4;
    r->second.ai_addr = (struct sockaddr *)&r->v4;
    *result = &r->first;
    return 0;
}

void freeaddrinfo(struct addrinfo *result)
{
    free(result);
    pthread_mutex_lock(&lock);
    ++freed;
    pthread_cond_broadcast(&changed);
    pthread_mutex_unlock(&lock);
}
