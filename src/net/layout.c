#define _GNU_SOURCE
#include <arpa/inet.h>
#include <netdb.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <limits.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <sys/types.h>
#include <sys/uio.h>
#include <sys/un.h>
#include <unistd.h>
#ifdef __APPLE__
#include <sys/ucred.h>
#include <sys/event.h>
#endif

#define CONSTANT(name, value) printf("(define %s %lld)\n", name, (long long)(value))
#define OFFSET(name, type, member) printf("(define %s %zu)\n", name, offsetof(type, member))
#define ABSENT(name) printf("(define %s #f)\n", name)

struct field {
    const char *name;
    size_t offset;
    size_t size;
    int is_signed;
};

#define FIELD(type, name, member)                                                                              \
    {name, offsetof(type, member), sizeof(((type *)0)->member), (__typeof__(((type *)0)->member))-1 < 0}

static int by_offset(const void *a, const void *b)
{
    size_t x = ((const struct field *)a)->offset, y = ((const struct field *)b)->offset;
    return (x > y) - (x < y);
}

static void padding(size_t *at, size_t to)
{
    if (to > *at) printf("\n    [pad-%zu (array %zu unsigned-8)]", *at, to - *at);
    *at = to;
}

/* Fields the Scheme side never reads are padding, so the ftype has the
   size and offsets of this system's struct whatever else it holds. A
   pointer is an unsigned field of its width. */
static void ftype(const char *name, struct field *fields, size_t count, size_t size)
{
    size_t at = 0;
    qsort(fields, count, sizeof fields[0], by_offset);
    printf("(define-ftype %s\n  (struct", name);
    for (size_t i = 0; i != count; ++i) {
        padding(&at, fields[i].offset);
        printf("\n    [%s %s-%zu]", fields[i].name, fields[i].is_signed ? "integer" : "unsigned",
               fields[i].size * 8);
        at += fields[i].size;
    }
    padding(&at, size);
    printf("))\n");
}

static const struct {
    int number;
    const char *name;
} errnos[] = {
#ifdef EPERM
    {EPERM, "eperm"},
#endif
#ifdef ENOENT
    {ENOENT, "enoent"},
#endif
#ifdef ESRCH
    {ESRCH, "esrch"},
#endif
#ifdef EINTR
    {EINTR, "eintr"},
#endif
#ifdef EIO
    {EIO, "eio"},
#endif
#ifdef ENXIO
    {ENXIO, "enxio"},
#endif
#ifdef E2BIG
    {E2BIG, "e2big"},
#endif
#ifdef ENOEXEC
    {ENOEXEC, "enoexec"},
#endif
#ifdef EBADF
    {EBADF, "ebadf"},
#endif
#ifdef ECHILD
    {ECHILD, "echild"},
#endif
#ifdef EAGAIN
    {EAGAIN, "eagain"},
#endif
#ifdef ENOMEM
    {ENOMEM, "enomem"},
#endif
#ifdef EACCES
    {EACCES, "eacces"},
#endif
#ifdef EFAULT
    {EFAULT, "efault"},
#endif
#ifdef ENOTBLK
    {ENOTBLK, "enotblk"},
#endif
#ifdef EBUSY
    {EBUSY, "ebusy"},
#endif
#ifdef EEXIST
    {EEXIST, "eexist"},
#endif
#ifdef EXDEV
    {EXDEV, "exdev"},
#endif
#ifdef ENODEV
    {ENODEV, "enodev"},
#endif
#ifdef ENOTDIR
    {ENOTDIR, "enotdir"},
#endif
#ifdef EISDIR
    {EISDIR, "eisdir"},
#endif
#ifdef EINVAL
    {EINVAL, "einval"},
#endif
#ifdef ENFILE
    {ENFILE, "enfile"},
#endif
#ifdef EMFILE
    {EMFILE, "emfile"},
#endif
#ifdef ENOTTY
    {ENOTTY, "enotty"},
#endif
#ifdef ETXTBSY
    {ETXTBSY, "etxtbsy"},
#endif
#ifdef EFBIG
    {EFBIG, "efbig"},
#endif
#ifdef ENOSPC
    {ENOSPC, "enospc"},
#endif
#ifdef ESPIPE
    {ESPIPE, "espipe"},
#endif
#ifdef EROFS
    {EROFS, "erofs"},
#endif
#ifdef EMLINK
    {EMLINK, "emlink"},
#endif
#ifdef EPIPE
    {EPIPE, "epipe"},
#endif
#ifdef EDOM
    {EDOM, "edom"},
#endif
#ifdef ERANGE
    {ERANGE, "erange"},
#endif
#ifdef EDEADLK
    {EDEADLK, "edeadlk"},
#endif
#ifdef ENAMETOOLONG
    {ENAMETOOLONG, "enametoolong"},
#endif
#ifdef ENOLCK
    {ENOLCK, "enolck"},
#endif
#ifdef ENOSYS
    {ENOSYS, "enosys"},
#endif
#ifdef ENOTEMPTY
    {ENOTEMPTY, "enotempty"},
#endif
#ifdef ELOOP
    {ELOOP, "eloop"},
#endif
#ifdef ENOMSG
    {ENOMSG, "enomsg"},
#endif
#ifdef EIDRM
    {EIDRM, "eidrm"},
#endif
#ifdef ECHRNG
    {ECHRNG, "echrng"},
#endif
#ifdef EL2NSYNC
    {EL2NSYNC, "el2nsync"},
#endif
#ifdef EL3HLT
    {EL3HLT, "el3hlt"},
#endif
#ifdef EL3RST
    {EL3RST, "el3rst"},
#endif
#ifdef ELNRNG
    {ELNRNG, "elnrng"},
#endif
#ifdef EUNATCH
    {EUNATCH, "eunatch"},
#endif
#ifdef ENOCSI
    {ENOCSI, "enocsi"},
#endif
#ifdef EL2HLT
    {EL2HLT, "el2hlt"},
#endif
#ifdef EBADE
    {EBADE, "ebade"},
#endif
#ifdef EBADR
    {EBADR, "ebadr"},
#endif
#ifdef EXFULL
    {EXFULL, "exfull"},
#endif
#ifdef ENOANO
    {ENOANO, "enoano"},
#endif
#ifdef EBADRQC
    {EBADRQC, "ebadrqc"},
#endif
#ifdef EBADSLT
    {EBADSLT, "ebadslt"},
#endif
#ifdef EBFONT
    {EBFONT, "ebfont"},
#endif
#ifdef ENOSTR
    {ENOSTR, "enostr"},
#endif
#ifdef ENODATA
    {ENODATA, "enodata"},
#endif
#ifdef ETIME
    {ETIME, "etime"},
#endif
#ifdef ENOSR
    {ENOSR, "enosr"},
#endif
#ifdef ENONET
    {ENONET, "enonet"},
#endif
#ifdef ENOPKG
    {ENOPKG, "enopkg"},
#endif
#ifdef EREMOTE
    {EREMOTE, "eremote"},
#endif
#ifdef ENOLINK
    {ENOLINK, "enolink"},
#endif
#ifdef EADV
    {EADV, "eadv"},
#endif
#ifdef ESRMNT
    {ESRMNT, "esrmnt"},
#endif
#ifdef ECOMM
    {ECOMM, "ecomm"},
#endif
#ifdef EPROTO
    {EPROTO, "eproto"},
#endif
#ifdef EMULTIHOP
    {EMULTIHOP, "emultihop"},
#endif
#ifdef EDOTDOT
    {EDOTDOT, "edotdot"},
#endif
#ifdef EBADMSG
    {EBADMSG, "ebadmsg"},
#endif
#ifdef EOVERFLOW
    {EOVERFLOW, "eoverflow"},
#endif
#ifdef ENOTUNIQ
    {ENOTUNIQ, "enotuniq"},
#endif
#ifdef EBADFD
    {EBADFD, "ebadfd"},
#endif
#ifdef EREMCHG
    {EREMCHG, "eremchg"},
#endif
#ifdef ELIBACC
    {ELIBACC, "elibacc"},
#endif
#ifdef ELIBBAD
    {ELIBBAD, "elibbad"},
#endif
#ifdef ELIBSCN
    {ELIBSCN, "elibscn"},
#endif
#ifdef ELIBMAX
    {ELIBMAX, "elibmax"},
#endif
#ifdef ELIBEXEC
    {ELIBEXEC, "elibexec"},
#endif
#ifdef EILSEQ
    {EILSEQ, "eilseq"},
#endif
#ifdef ERESTART
    {ERESTART, "erestart"},
#endif
#ifdef ESTRPIPE
    {ESTRPIPE, "estrpipe"},
#endif
#ifdef EUSERS
    {EUSERS, "eusers"},
#endif
#ifdef ENOTSOCK
    {ENOTSOCK, "enotsock"},
#endif
#ifdef EDESTADDRREQ
    {EDESTADDRREQ, "edestaddrreq"},
#endif
#ifdef EMSGSIZE
    {EMSGSIZE, "emsgsize"},
#endif
#ifdef EPROTOTYPE
    {EPROTOTYPE, "eprototype"},
#endif
#ifdef ENOPROTOOPT
    {ENOPROTOOPT, "enoprotoopt"},
#endif
#ifdef EPROTONOSUPPORT
    {EPROTONOSUPPORT, "eprotonosupport"},
#endif
#ifdef ESOCKTNOSUPPORT
    {ESOCKTNOSUPPORT, "esocktnosupport"},
#endif
#ifdef EOPNOTSUPP
    {EOPNOTSUPP, "eopnotsupp"},
#endif
#ifdef EPFNOSUPPORT
    {EPFNOSUPPORT, "epfnosupport"},
#endif
#ifdef EAFNOSUPPORT
    {EAFNOSUPPORT, "eafnosupport"},
#endif
#ifdef EADDRINUSE
    {EADDRINUSE, "eaddrinuse"},
#endif
#ifdef EADDRNOTAVAIL
    {EADDRNOTAVAIL, "eaddrnotavail"},
#endif
#ifdef ENETDOWN
    {ENETDOWN, "enetdown"},
#endif
#ifdef ENETUNREACH
    {ENETUNREACH, "enetunreach"},
#endif
#ifdef ENETRESET
    {ENETRESET, "enetreset"},
#endif
#ifdef ECONNABORTED
    {ECONNABORTED, "econnaborted"},
#endif
#ifdef ECONNRESET
    {ECONNRESET, "econnreset"},
#endif
#ifdef ENOBUFS
    {ENOBUFS, "enobufs"},
#endif
#ifdef EISCONN
    {EISCONN, "eisconn"},
#endif
#ifdef ENOTCONN
    {ENOTCONN, "enotconn"},
#endif
#ifdef ESHUTDOWN
    {ESHUTDOWN, "eshutdown"},
#endif
#ifdef ETOOMANYREFS
    {ETOOMANYREFS, "etoomanyrefs"},
#endif
#ifdef ETIMEDOUT
    {ETIMEDOUT, "etimedout"},
#endif
#ifdef ECONNREFUSED
    {ECONNREFUSED, "econnrefused"},
#endif
#ifdef EHOSTDOWN
    {EHOSTDOWN, "ehostdown"},
#endif
#ifdef EHOSTUNREACH
    {EHOSTUNREACH, "ehostunreach"},
#endif
#ifdef EALREADY
    {EALREADY, "ealready"},
#endif
#ifdef EINPROGRESS
    {EINPROGRESS, "einprogress"},
#endif
#ifdef ESTALE
    {ESTALE, "estale"},
#endif
#ifdef EUCLEAN
    {EUCLEAN, "euclean"},
#endif
#ifdef ENOTNAM
    {ENOTNAM, "enotnam"},
#endif
#ifdef ENAVAIL
    {ENAVAIL, "enavail"},
#endif
#ifdef EISNAM
    {EISNAM, "eisnam"},
#endif
#ifdef EREMOTEIO
    {EREMOTEIO, "eremoteio"},
#endif
#ifdef EDQUOT
    {EDQUOT, "edquot"},
#endif
#ifdef ENOMEDIUM
    {ENOMEDIUM, "enomedium"},
#endif
#ifdef EMEDIUMTYPE
    {EMEDIUMTYPE, "emediumtype"},
#endif
#ifdef ECANCELED
    {ECANCELED, "ecanceled"},
#endif
#ifdef ENOKEY
    {ENOKEY, "enokey"},
#endif
#ifdef EKEYEXPIRED
    {EKEYEXPIRED, "ekeyexpired"},
#endif
#ifdef EKEYREVOKED
    {EKEYREVOKED, "ekeyrevoked"},
#endif
#ifdef EKEYREJECTED
    {EKEYREJECTED, "ekeyrejected"},
#endif
#ifdef EOWNERDEAD
    {EOWNERDEAD, "eownerdead"},
#endif
#ifdef ENOTRECOVERABLE
    {ENOTRECOVERABLE, "enotrecoverable"},
#endif
#ifdef ERFKILL
    {ERFKILL, "erfkill"},
#endif
#ifdef EHWPOISON
    {EHWPOISON, "ehwpoison"},
#endif
};

static void errno_names(void)
{
    int largest = 0;
    for (size_t i = 0; i != sizeof errnos / sizeof errnos[0]; ++i)
        if (errnos[i].number > largest) largest = errnos[i].number;
    printf("(define errno-names '#(");
    for (int n = 0; n <= largest; ++n) {
        const char *name = "#f";
        for (size_t i = 0; i != sizeof errnos / sizeof errnos[0]; ++i)
            if (errnos[i].number == n) {
                name = errnos[i].name;
                break;
            }
        printf("%s%s", n ? " " : "", name);
    }
    printf("))\n");
}

int main(void)
{
    _Static_assert(offsetof(struct sockaddr_un, sun_family) == offsetof(struct sockaddr_in, sin_family)
                   && offsetof(struct sockaddr_in, sin_family) == offsetof(struct sockaddr_in6, sin6_family),
                   "socket family offsets differ");
    _Static_assert(sizeof(socklen_t) == 4 && sizeof(int) == 4, "expected 32-bit socklen_t and int");
    CONSTANT("af-inet", AF_INET);
    CONSTANT("af-inet6", AF_INET6);
    CONSTANT("af-unspec", AF_UNSPEC);
    CONSTANT("ipproto-tcp", IPPROTO_TCP);
    CONSTANT("so-error", SO_ERROR);
    CONSTANT("so-reuseaddr", SO_REUSEADDR);
    CONSTANT("einprogress", EINPROGRESS);
    CONSTANT("ealready", EALREADY);
    CONSTANT("eisconn", EISCONN);
    CONSTANT("eafnosupport", EAFNOSUPPORT);
    CONSTANT("eai-system", EAI_SYSTEM);
    CONSTANT("eai-noname", EAI_NONAME);
    printf("(define eai-names '((%d . eai-again) (%d . eai-fail) (%d . eai-memory) "
           "(%d . eai-noname) (%d . eai-family) (%d . eai-service) (%d . eai-socktype)))\n",
           EAI_AGAIN, EAI_FAIL, EAI_MEMORY, EAI_NONAME, EAI_FAMILY, EAI_SERVICE, EAI_SOCKTYPE);
    CONSTANT("inet6-addrstrlen", INET6_ADDRSTRLEN);
    CONSTANT("address-size", sizeof(struct sockaddr_storage));
    CONSTANT("inet-size", sizeof(struct sockaddr_in));
    CONSTANT("inet6-size", sizeof(struct sockaddr_in6));
    OFFSET("inet-addr", struct sockaddr_in, sin_addr);
    OFFSET("inet6-addr", struct sockaddr_in6, sin6_addr);
    OFFSET("inet6-scope", struct sockaddr_in6, sin6_scope_id);
    OFFSET("inet-port", struct sockaddr_in, sin_port);
    _Static_assert(offsetof(struct sockaddr_in, sin_port) == offsetof(struct sockaddr_in6, sin6_port),
                   "IPv4 and IPv6 port offsets differ");
    {
        struct field fields[] = {
            FIELD(struct addrinfo, "family", ai_family),
            FIELD(struct addrinfo, "socktype", ai_socktype),
            FIELD(struct addrinfo, "protocol", ai_protocol),
            FIELD(struct addrinfo, "addrlen", ai_addrlen),
            FIELD(struct addrinfo, "addr", ai_addr),
            FIELD(struct addrinfo, "next", ai_next),
        };
        ftype("addrinfo", fields, sizeof fields / sizeof fields[0], sizeof(struct addrinfo));
    }
    CONSTANT("int-max", INT_MAX);
    CONSTANT("ecanceled", ECANCELED);
    CONSTANT("etimedout", ETIMEDOUT);
    CONSTANT("epipe", EPIPE);
    CONSTANT("eagain", EAGAIN);
    CONSTANT("ewouldblock", EWOULDBLOCK);
    CONSTANT("msg-dontwait", MSG_DONTWAIT);
    CONSTANT("poll-size", sizeof(struct pollfd));
    OFFSET("poll-fd", struct pollfd, fd);
    OFFSET("poll-events", struct pollfd, events);
    OFFSET("poll-revents", struct pollfd, revents);
#ifdef __linux__
    CONSTANT("pollrdhup", POLLRDHUP);
#else
    ABSENT("pollrdhup");
#endif
    CONSTANT("af-unix", AF_UNIX);
    CONSTANT("sock-stream", SOCK_STREAM);
    CONSTANT("sock-dgram", SOCK_DGRAM);
    CONSTANT("sock-seqpacket", SOCK_SEQPACKET);
    CONSTANT("sol-socket", SOL_SOCKET);
    CONSTANT("so-type", SO_TYPE);
    CONSTANT("so-acceptconn", SO_ACCEPTCONN);
    CONSTANT("so-sndbuf", SO_SNDBUF);
    CONSTANT("so-sndtimeo", SO_SNDTIMEO);
    CONSTANT("timeval-size", sizeof(struct timeval));
    OFFSET("timeval-usec", struct timeval, tv_usec);
    CONSTANT("timeval-usec-size", sizeof(((struct timeval *)0)->tv_usec));
    CONSTANT("so-rcvbuf", SO_RCVBUF);
    CONSTANT("scm-rights", SCM_RIGHTS);
#ifdef __APPLE__
    CONSTANT("stream-control-full-errno", EMSGSIZE);
    CONSTANT("so-sndlowat", SO_SNDLOWAT);
    CONSTANT("event-size", sizeof(struct kevent64_s));
    OFFSET("event-ident", struct kevent64_s, ident);
    OFFSET("event-filter", struct kevent64_s, filter);
    OFFSET("event-flags", struct kevent64_s, flags);
    OFFSET("event-data", struct kevent64_s, data);
    CONSTANT("evfilt-write", EVFILT_WRITE);
    CONSTANT("ev-add", EV_ADD);
    CONSTANT("ev-error", EV_ERROR);
    CONSTANT("ev-eof", EV_EOF);
    CONSTANT("kevent-immediate", KEVENT_FLAG_IMMEDIATE);
#else
    ABSENT("stream-control-full-errno");
    ABSENT("so-sndlowat");
    ABSENT("event-size");
    ABSENT("event-ident");
    ABSENT("event-filter");
    ABSENT("event-flags");
    ABSENT("event-data");
    ABSENT("evfilt-write");
    ABSENT("ev-add");
    ABSENT("ev-error");
    ABSENT("ev-eof");
    ABSENT("kevent-immediate");
#endif
    CONSTANT("msg-trunc", MSG_TRUNC);
    CONSTANT("shut-rd", SHUT_RD);
    CONSTANT("shut-wr", SHUT_WR);
    CONSTANT("shut-rdwr", SHUT_RDWR);
    CONSTANT("sigusr1", SIGUSR1);
    CONSTANT("sigusr2", SIGUSR2);
    CONSTANT("sigpipe", SIGPIPE);
    CONSTANT("sig-default", SIG_DFL);
    CONSTANT("f-getfd", F_GETFD);
    CONSTANT("f-setfd", F_SETFD);
    CONSTANT("f-getfl", F_GETFL);
    CONSTANT("f-setfl", F_SETFL);
    CONSTANT("o-nonblock", O_NONBLOCK);
    CONSTANT("fd-cloexec", FD_CLOEXEC);
    CONSTANT("f-dupfd-cloexec", F_DUPFD_CLOEXEC);
    CONSTANT("pollin", POLLIN);
    CONSTANT("pollout", POLLOUT);

    /* Where a descriptor cannot be made close-on-exec, or a send kept from
       raising SIGPIPE, by a flag to the call that makes or sends, the
       library sets it on the descriptor after the call. */
#ifdef SOCK_CLOEXEC
    CONSTANT("sock-cloexec", SOCK_CLOEXEC);
#else
    ABSENT("sock-cloexec");
#endif
#ifdef MSG_CMSG_CLOEXEC
    CONSTANT("msg-cmsg-cloexec", MSG_CMSG_CLOEXEC);
#else
    CONSTANT("msg-cmsg-cloexec", 0);
#endif
#ifdef MSG_NOSIGNAL
    CONSTANT("msg-nosignal", MSG_NOSIGNAL);
#else
    CONSTANT("msg-nosignal", 0);
#endif
#ifdef SO_NOSIGPIPE
    CONSTANT("so-nosigpipe", SO_NOSIGPIPE);
#else
    ABSENT("so-nosigpipe");
#endif

    printf("(define sockaddr-size %zu)\n", sizeof(struct sockaddr_un));
    OFFSET("sockaddr-path", struct sockaddr_un, sun_path);
    printf("(define sockaddr-path-size %zu)\n", sizeof(((struct sockaddr_un *)0)->sun_path));
    OFFSET("sockaddr-family", struct sockaddr_un, sun_family);
    printf("(define sockaddr-family-size %zu)\n", sizeof(((struct sockaddr_un *)0)->sun_family));
#ifdef __APPLE__
    OFFSET("sockaddr-length", struct sockaddr_un, sun_len);
#else
    ABSENT("sockaddr-length");
#endif

    {
        struct field fields[] = {
            FIELD(struct iovec, "base", iov_base),
            FIELD(struct iovec, "length", iov_len),
        };
        ftype("iovec", fields, sizeof fields / sizeof fields[0], sizeof(struct iovec));
    }
    {
        struct field fields[] = {
            FIELD(struct msghdr, "name", msg_name),
            FIELD(struct msghdr, "name-length", msg_namelen),
            FIELD(struct msghdr, "iov", msg_iov),
            FIELD(struct msghdr, "iov-length", msg_iovlen),
            FIELD(struct msghdr, "control", msg_control),
            FIELD(struct msghdr, "control-length", msg_controllen),
            FIELD(struct msghdr, "flags", msg_flags),
        };
        ftype("msghdr", fields, sizeof fields / sizeof fields[0], sizeof(struct msghdr));
    }
    OFFSET("cmsg-length", struct cmsghdr, cmsg_len);
    printf("(define cmsg-length-size %zu)\n", sizeof(((struct cmsghdr *)0)->cmsg_len));
    OFFSET("cmsg-level", struct cmsghdr, cmsg_level);
    OFFSET("cmsg-type", struct cmsghdr, cmsg_type);
    /* A control message's data starts, and the next message starts, at the
       system's alignment, which is not the header's size on macOS. */
    printf("(define cmsg-data-offset %zu)\n", (size_t)CMSG_LEN(0));
    printf("(define cmsg-alignment %zu)\n", (size_t)(CMSG_SPACE(1) - CMSG_SPACE(0)));

    /* Linux reads a peer's process, user and group in one struct ucred;
       macOS reads the user and groups in a struct xucred, and the process
       by a second option. Linux also passes credentials with each message,
       and has seqpacket sockets and the abstract namespace, which macOS
       lacks. */
#ifdef SO_PEERCRED
    CONSTANT("peer-credentials-level", SOL_SOCKET);
    CONSTANT("peer-credentials-option", SO_PEERCRED);
    printf("(define peer-credentials-size %zu)\n", sizeof(struct ucred));
    OFFSET("peer-credentials-pid", struct ucred, pid);
    OFFSET("peer-credentials-uid", struct ucred, uid);
    OFFSET("peer-credentials-gid", struct ucred, gid);
    ABSENT("peer-pid-option");
    CONSTANT("so-passcred", SO_PASSCRED);
    CONSTANT("scm-credentials", SCM_CREDENTIALS);
    printf("(define credentials-size %zu)\n", sizeof(struct ucred));
    printf("(define features '(seqpacket abstract-names credentials-passing))\n");
#else
    CONSTANT("peer-credentials-level", SOL_LOCAL);
    CONSTANT("peer-credentials-option", LOCAL_PEERCRED);
    printf("(define peer-credentials-size %zu)\n", sizeof(struct xucred));
    ABSENT("peer-credentials-pid");
    OFFSET("peer-credentials-uid", struct xucred, cr_uid);
    OFFSET("peer-credentials-gid", struct xucred, cr_groups);
    CONSTANT("peer-pid-option", LOCAL_PEERPID);
    ABSENT("so-passcred");
    ABSENT("scm-credentials");
    CONSTANT("credentials-size", 0);
    printf("(define features '())\n");
#endif

    CONSTANT("eintr", EINTR);
    CONSTANT("einval", EINVAL);
    CONSTANT("eperm", EPERM);
    CONSTANT("enoent", ENOENT);
    CONSTANT("eacces", EACCES);
    CONSTANT("eaddrinuse", EADDRINUSE);
    CONSTANT("enametoolong", ENAMETOOLONG);
    CONSTANT("enotconn", ENOTCONN);
    CONSTANT("enoprotoopt", ENOPROTOOPT);
    CONSTANT("eprotonosupport", EPROTONOSUPPORT);
    errno_names();
    return 0;
}
