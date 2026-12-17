;; Every number is read at build time; these are each machine type's
;; headers' values, and Linux's are the ones the library held by hand.
(import (chezscheme) (test))

(define-record-type system-layout
  (fields constants sockaddr messages control peer errnos features))

(define linux-errno-names
  '#(#f eperm enoent esrch eintr eio enxio e2big enoexec ebadf echild eagain enomem eacces efault
   enotblk ebusy eexist exdev enodev enotdir eisdir einval enfile emfile enotty etxtbsy efbig
   enospc espipe erofs emlink epipe edom erange edeadlk enametoolong enolck enosys enotempty
   eloop #f enomsg eidrm echrng el2nsync el3hlt el3rst elnrng eunatch enocsi el2hlt ebade ebadr
   exfull enoano ebadrqc ebadslt #f ebfont enostr enodata etime enosr enonet enopkg eremote
   enolink eadv esrmnt ecomm eproto emultihop edotdot ebadmsg eoverflow enotuniq ebadfd eremchg
   elibacc elibbad elibscn elibmax elibexec eilseq erestart estrpipe eusers enotsock
   edestaddrreq emsgsize eprototype enoprotoopt eprotonosupport esocktnosupport eopnotsupp
   epfnosupport eafnosupport eaddrinuse eaddrnotavail enetdown enetunreach enetreset
   econnaborted econnreset enobufs eisconn enotconn eshutdown etoomanyrefs etimedout
   econnrefused ehostdown ehostunreach ealready einprogress estale euclean enotnam enavail
   eisnam eremoteio edquot enomedium emediumtype ecanceled enokey ekeyexpired ekeyrevoked
   ekeyrejected eownerdead enotrecoverable erfkill ehwpoison))

(define layouts
  (let ([linux (make-system-layout
                 '(1 1 2 5 1 3 30 7 8 1 #x20 0 1 2 2 1 1030 1 4 #o2000000 #x40000000 #x4000 #f)
                 '(110 2 108 0 2 #f)
                 '(16 56 0 8 16 24 32 40 48)
                 '(0 8 8 12 16 8)
                 '(1 17 12 0 4 8 #f 16 2 12)
                 '(4 1 2 13 98 36 107 92 93)
                 '(seqpacket abstract-names credentials-passing))]
        [macos (make-system-layout
                 '(1 1 2 5 #xffff #x1008 2 #x1001 #x1002 1 #x10 0 1 2 2 1 67 1 4 #f 0 #x80000 #x1022)
                 '(106 2 104 1 1 0)
                 '(16 48 0 8 16 24 32 40 44)
                 '(0 4 4 8 12 4)
                 '(0 1 76 #f 4 12 2 #f #f 0)
                 '(4 1 2 13 48 63 57 42 43)
                 '())])
    `([ta6le . ,linux] [tarm64le . ,linux] [ta6osx . ,macos] [tarm64osx . ,macos])))

(define generated
  (let ()
    (include "build/net/layout.ss")
    (let ([m (make-ftype-pointer msghdr 0)])
      (define (at p) (ftype-pointer-address p))
      (make-system-layout
        (list af-unix sock-stream sock-dgram sock-seqpacket sol-socket so-type so-acceptconn so-sndbuf so-rcvbuf
              scm-rights msg-trunc shut-rd shut-wr shut-rdwr f-setfd fd-cloexec f-dupfd-cloexec pollin pollout
              sock-cloexec msg-cmsg-cloexec msg-nosignal so-nosigpipe)
        (list sockaddr-size sockaddr-path sockaddr-path-size sockaddr-family sockaddr-family-size sockaddr-length)
        (list (ftype-sizeof iovec) (ftype-sizeof msghdr) (at (ftype-&ref msghdr (name) m))
              (at (ftype-&ref msghdr (name-length) m)) (at (ftype-&ref msghdr (iov) m))
              (at (ftype-&ref msghdr (iov-length) m)) (at (ftype-&ref msghdr (control) m))
              (at (ftype-&ref msghdr (control-length) m)) (at (ftype-&ref msghdr (flags) m)))
        (list cmsg-length cmsg-length-size cmsg-level cmsg-type cmsg-data-offset cmsg-alignment)
        (list peer-credentials-level peer-credentials-option peer-credentials-size peer-credentials-pid
              peer-credentials-uid peer-credentials-gid peer-pid-option so-passcred scm-credentials credentials-size)
        (list eintr eperm enoent eacces eaddrinuse enametoolong enotconn enoprotoopt eprotonosupport)
        (cons errno-names features)))))

(test "the generated numbers and layouts are the ones each machine type's headers give"
  (let ([known (cond [(assq (machine-type) layouts) => cdr] [else #f])])
    (check known)
    (when known
      (check-equal? (system-layout-constants known) (system-layout-constants generated))
      (check-equal? (system-layout-sockaddr known) (system-layout-sockaddr generated))
      (check-equal? (system-layout-messages known) (system-layout-messages generated))
      (check-equal? (system-layout-control known) (system-layout-control generated))
      (check-equal? (system-layout-peer known) (system-layout-peer generated))
      (check-equal? (system-layout-errnos known) (system-layout-errnos generated))
      (check-equal? (system-layout-features known) (cdr (system-layout-features generated))))))

(test "the errno names are the system's: Linux's as the library held them, and macOS's own numbers"
  (let ([names (car (system-layout-features generated))])
    (if (memq (machine-type) '(ta6le tarm64le))
        (check-equal? linux-errno-names names)
        (check-equal? '(enoent epipe eaddrinuse emsgsize enotconn econnrefused eopnotsupp)
          (map (lambda (n) (vector-ref names n)) '(2 32 48 40 57 61 102))))))
