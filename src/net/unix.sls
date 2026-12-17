(library (net unix)
  (export unix-socket-type make-unix-socket unix-socket-pair unix-socket?
          unix-socket-bind! unix-socket-connect! unix-listen unix-connect
          unix-socket-send-to unix-socket-receive-from
          unix-socket-send-message unix-socket-receive-message
          unix-message? unix-message-data unix-message-descriptors unix-message-sender
          unix-message-credentials unix-message-truncated?

          unix-socket-address unix-socket-peer-address unix-socket-peer-credentials
          unix-credentials? unix-credentials-pid unix-credentials-uid unix-credentials-gid
          unix-socket-pass-credentials? unix-socket-pass-credentials-set!
          descriptor->unix-socket unix-socket-path-limit
          unix-socket-feature unix-socket-features unix-socket-supported?)
  (import (chezscheme) (net private))

  (include "build/net/layout.ss")

  (define (unix-socket? s)
    (and (socket? s) (fx= (socket-family s) af-unix)))

  (define-syntax with-unix
    (syntax-rules ()
      [(_ who s body ...)
       (begin
         (unless (unix-socket? s) (assertion-violation who "not a Unix socket" s))
         (with-socket who s body ...))]))

  (define-enumeration unix-socket-type (stream datagram seqpacket) unix-socket-types)

  (define-enumeration unix-socket-feature (seqpacket abstract-names credentials-passing) unix-socket-features)

  (define (unix-socket-supported? feature)
    (unless (enum-set-member? feature (enum-set-universe (unix-socket-features)))
      (assertion-violation 'unix-socket-supported? "not a Unix socket feature" feature))
    (and (memq feature features) #t))

  (define (unix-socket-path-limit) (fx- sockaddr-path-size 1))

  (define-record-type (unix-credentials make-credentials unix-credentials?)
    (sealed #t)
    (fields pid uid gid))

  (define-record-type (unix-message make-message unix-message?)
    (sealed #t)
    (fields data descriptors sender credentials truncated?))

  (define c-sendmsg (foreign-procedure __collect_safe __errno "sendmsg" (int uptr int) ssize_t))
  (define c-recvmsg (foreign-procedure __collect_safe __errno "recvmsg" (int uptr int) ssize_t))
  (define no-credentials #xFFFFFFFF)
  ;; Linux's limit of descriptors in one message; macOS takes more.
  (define max-descriptors 253)
  (define msghdr-size (ftype-sizeof msghdr))
  (define iovec-size (ftype-sizeof iovec))

  (define (cmsg-align n) (fxlogand (fx+ n (fx- cmsg-alignment 1)) (fxlognot (fx- cmsg-alignment 1))))

  ;; Room for the kernel's limit of descriptors in one message and a
  ;; credentials message besides, so the kernel never closes descriptors
  ;; for lack of room.
  (define receive-control-size
    (fx+ (cmsg-align (fx+ cmsg-data-offset (fx* 4 max-descriptors)))
         (if (fxzero? credentials-size) 0 (cmsg-align (fx+ cmsg-data-offset credentials-size)))))

  (define type-codes `((stream . ,sock-stream) (datagram . ,sock-dgram) (seqpacket . ,sock-seqpacket)))

  (define (type->code type) (cdr (assq type type-codes)))

  (define (code->type code)
    (let ([entry (find (lambda (e) (fx= (cdr e) code)) type-codes)])
      (and entry (car entry))))

  (define (address-error who address errno)
    (raise (condition (cond
                        [(fx= errno enoent) (make-i/o-file-does-not-exist-error address)]
                        [(or (fx= errno eacces) (fx= errno eperm)) (make-i/o-file-protection-error address)]
                        [(fx= errno eaddrinuse) (make-i/o-file-already-exists-error address)]
                        [else (make-i/o-filename-error address)])
                      (make-socket-error (errno-name errno))
                      (make-who-condition who)
                      (make-message-condition (c-strerror errno))
                      (make-irritants-condition (list address)))))

  (define (check-type who type)
    (unless (assq type type-codes)
      (assertion-violation who "not a Unix socket type" type)))

  (define (check-descriptor who fd)
    (unless (and (fixnum? fd) (fx>= fd 0))
      (assertion-violation who "not a file descriptor" fd)))

  (define (empty-address? address)
    (or (equal? address "") (equal? address #vu8())))

  (define (address->bytes who address)
    (let ([bytes (cond
                   [(string? address)
                    (when (memv #\nul (string->list address))
                      (assertion-violation who "a path holds a NUL character" address))
                    (string->utf8 address)]
                   [(bytevector? address) address]
                   [else (assertion-violation who "not a Unix socket address" address)])])
      (when (fxzero? (bytevector-length bytes))
        (assertion-violation who "an empty Unix socket address" address))
      (let ([abstract? (fxzero? (bytevector-u8-ref bytes 0))])
        (when (and abstract? (not (unix-socket-supported? (unix-socket-feature abstract-names))))
          (address-error who address eprotonosupport))
        (when (fx> (bytevector-length bytes) (if abstract? sockaddr-path-size (unix-socket-path-limit)))
          (address-error who address enametoolong))
        bytes)))

  ;; A path's length counts its terminating NUL; an abstract name's NULs are
  ;; part of the name, so its length is exact. A sockaddr of the family
  ;; alone asks Linux to bind an unused abstract name.
  (define (address->sockaddr who address)
    (let ([sa (make-bytevector sockaddr-size 0)])
      (define (sockaddr length)
        (bytevector-uint-set! sa sockaddr-family af-unix (native-endianness) sockaddr-family-size)
        (when sockaddr-length (bytevector-u8-set! sa sockaddr-length length))
        (values sa length))
      (if (empty-address? address)
          (begin
            (unless (unix-socket-supported? (unix-socket-feature abstract-names))
              (address-error who address eprotonosupport))
            (sockaddr sockaddr-path))
          (let* ([bytes (address->bytes who address)] [n (bytevector-length bytes)])
            (bytevector-copy! bytes 0 sa sockaddr-path n)
            (sockaddr (fx+ sockaddr-path n (if (fxzero? (bytevector-u8-ref bytes 0)) 0 1)))))))

  (define (valid-utf8? bytes)
    (bytevector=? bytes (string->utf8 (utf8->string bytes))))

  (define (sockaddr->address sa sa-length)
    (let ([n (fx- (fxmin sa-length sockaddr-size) sockaddr-path)])
      (and (fx> n 0)
           (if (fxzero? (bytevector-u8-ref sa sockaddr-path))
               (and (unix-socket-supported? (unix-socket-feature abstract-names))
                    (let ([name (make-bytevector n)])
                      (bytevector-copy! sa sockaddr-path name 0 n)
                      name))
               (let* ([end (let loop ([end n])
                             (if (and (fx> end 0) (fxzero? (bytevector-u8-ref sa (fx+ sockaddr-path end -1))))
                                 (loop (fx- end 1))
                                 end))]
                      [path (make-bytevector end)])
                 (bytevector-copy! sa sockaddr-path path 0 end)
                 (if (valid-utf8? path) (utf8->string path) path))))))

  (define (make-unix-socket type)
    (check-type 'make-unix-socket type)
    (open-socket 'make-unix-socket af-unix type (type->code type)))

  (define (unix-socket-pair type)
    (check-type 'unix-socket-pair type)
    (close-dropped-sockets!)
    (with-interrupts-disabled
      (let-values ([(a b errno) (new-pair (type->code type))])
        (unless a (system-error 'unix-socket-pair errno '()))
        (values (own-descriptor a af-unix type) (own-descriptor b af-unix type)))))

  (define (unix-socket-bind! s address)
    (with-unix 'unix-socket-bind! s
      (let-values ([(sa sa-length) (address->sockaddr 'unix-socket-bind! address)])
        (let-values ([(result errno) (with-locked ([sa-address sa])
                                       (c-bind (socket-fd s) sa-address sa-length))])
          (when (fx< result 0) (address-error 'unix-socket-bind! address errno))))))

  (define (unix-socket-connect! s address)
    (define who 'unix-socket-connect!)
    (with-unix who s
      (unless (descriptor-blocking? who (socket-fd s))
        (assertion-violation who "connect needs a blocking socket" s))
      ;; A full Unix backlog has no pollable connect completion. Keep the
      ;; descriptor blocking until the system has established the connection.
      (let-values ([(sa length) (address->sockaddr who (check-address who address))])
        (let-values ([(n errno)
                      (call-retrying-interrupted
                        (lambda ()
                          (with-locked ([base sa])
                            (let-values ([(n errno) (c-connect (socket-fd s) base length)])
                              (when (and (fxzero? n) (eq? (socket-type s) 'stream))
                                (set-nonblocking! who s))
                              (values n errno)))))])
          (when (fx< n 0) (address-error who address errno))))))

  (define (check-address who address)
    (when (empty-address? address)
      (assertion-violation who "an empty Unix socket address" address))
    address)

  (define unix-listen
    (case-lambda
      [(address) (unix-listen address int-max)]
      [(address backlog)
       (call-closing-on-failure (make-unix-socket 'stream)
         (lambda (s)
           (unix-socket-bind! s address)
           (socket-listen! s backlog)
           s))]))

  (define (unix-connect address)
    (call-closing-on-failure (make-unix-socket 'stream)
      (lambda (s)
        (unix-socket-connect! s address)
        s)))

  ;; After the first successful sendmsg, a second control message would
  ;; deliver a second set of descriptors. Only the unsent bytes remain.
  (define (send-payload who s bv address events attempt)
    (let-values ([(n errno) (transfer-result who s events #f #f attempt)])
      (unless n
        (if address (address-error who address errno) (system-error who errno (list s))))
      (when (fx< n (bytevector-length bv))
        (send-bytes who s bv n (bytevector-length bv) #f #f))))

  (define (unix-socket-send-to s bv address)
    (define who 'unix-socket-send-to)
    (with-unix who s
      (check-bytevector who bv)
      (let-values ([(sa length) (address->sockaddr who (check-address who address))])
        (send-payload who s bv address pollout
          (lambda ()
            (with-locked ([base bv] [dest sa])
              (c-sendto (socket-fd s) base (bytevector-length bv) msg-nosignal dest length)))))))

  (define (receive-into who s size)
    (let* ([bv (make-bytevector size)] [sa (make-bytevector sockaddr-size)] [sa-length (make-length-cell sockaddr-size)]
           [n (transfer who s pollin #f #f
                (lambda ()
                  (with-locked ([base bv] [sa-address sa] [length-address sa-length])
                    (c-recvfrom (socket-fd s) base size 0 sa-address length-address))))])
      (values (received s bv n) (sockaddr->address sa (bytevector-u32-native-ref sa-length 0)))))

  (define (unix-socket-receive-from s size)
    (with-unix 'unix-socket-receive-from s
      (check-size 'unix-socket-receive-from size)
      (receive-into 'unix-socket-receive-from s size)))

  ;; One bytevector holds the msghdr, its iovec, the control buffer and the
  ;; sender's address, so one lock covers every pointer the call follows.
  (define (message-buffer control-size)
    (make-bytevector (fx+ msghdr-size iovec-size control-size sockaddr-size) 0))

  (define control-offset (fx+ msghdr-size iovec-size))

  (define (name-offset control-size) (fx+ msghdr-size iovec-size control-size))

  (define (fill-message! base data-address data-length control-size name-length)
    (let ([message (make-ftype-pointer msghdr base)]
          [iov (make-ftype-pointer iovec (fx+ base msghdr-size))])
      (ftype-set! iovec (base) iov data-address)
      (ftype-set! iovec (length) iov data-length)
      (ftype-set! msghdr (name) message (if (fxzero? name-length) 0 (fx+ base (name-offset control-size))))
      (ftype-set! msghdr (name-length) message name-length)
      (ftype-set! msghdr (iov) message (fx+ base msghdr-size))
      (ftype-set! msghdr (iov-length) message 1)
      (ftype-set! msghdr (control) message (if (fxzero? control-size) 0 (fx+ base control-offset)))
      (ftype-set! msghdr (control-length) message control-size)
      (ftype-set! msghdr (flags) message 0)))

  (define unix-socket-send-message
    (case-lambda
      [(s bv descriptors) (send-message s bv descriptors #f)]
      [(s bv descriptors address) (send-message s bv descriptors (check-address 'unix-socket-send-message address))]))

  (define c-kqueue (and stream-control-full-errno (foreign-procedure __errno "kqueue" () int)))
  (define c-kevent64
    (and stream-control-full-errno
         (foreign-procedure __errno "kevent64" (int u8* int u8* int unsigned uptr) int)))

  ;; Darwin can lower SO_SNDLOWAT on a resize and leave it low when the
  ;; buffer grows again. POLLOUT then says less than the filter's byte count.
  (define (write-room who s)
    (let ([change (make-bytevector event-size 0)] [event (make-bytevector event-size)] [queue #f])
      (bytevector-u64-native-set! change event-ident (socket-fd s))
      (bytevector-s16-native-set! change event-filter evfilt-write)
      (bytevector-u16-native-set! change event-flags ev-add)
      (with-interrupts-disabled
        (dynamic-wind
          void
          (lambda ()
            (let-values ([(fd errno) (call-retrying-interrupted c-kqueue)])
              (when (fx< fd 0) (system-error who errno (list s)))
              (set! queue fd))
            (let ([errno (mark-cloexec! queue)])
              (when errno (system-error who errno (list s))))
            (let-values ([(n errno) (call-retrying-interrupted
                                      (lambda () (c-kevent64 queue change 1 event 1 kevent-immediate 0)))])
              (cond
                [(fx< n 0) (system-error who errno (list s))]
                [(fxzero? n)
                 ;; An unconnected socket has no write event. Let sendmsg
                 ;; distinguish it from a disconnected peer.
                 (let ([name (make-bytevector sockaddr-size)] [size (make-length-cell sockaddr-size)])
                   (let-values ([(n errno) (call-retrying-interrupted
                                             (lambda () (c-getpeername (socket-fd s) name size)))])
                     (cond
                       [(fxzero? n) 0]
                       [(fx= errno enotconn) #f]
                       [else (system-error who errno (list s))])))]
                [else
                 (let ([flags (bytevector-u16-native-ref event event-flags)]
                       [data (bytevector-s64-native-ref event event-data)])
                   (cond
                     [(fxlogtest flags ev-error) (system-error who data (list s))]
                     [(fxlogtest flags ev-eof) #f]
                     [else data]))])))
          (lambda () (when queue (c-close queue) (set! queue #f)))))))

  ;; At equality XNU can enqueue control without a payload byte. A later
  ;; EAGAIN would not tell us that the descriptors already crossed. Wait
  ;; on close alone when the write filter would keep signaling too early.
  (define (send-control who s bv address control-size attempt)
    (define early-writable? (fx<= (int-option who (socket-fd s) so-sndlowat) control-size))
    (define measure? early-writable?)
    (send-payload who s bv address (if early-writable? 0 pollout)
      (lambda ()
        (let* ([capacity (int-option who (socket-fd s) so-sndbuf)]
               [room (and measure? (write-room who s))])
          (cond
            [(and room (fx= capacity control-size)) (values #f stream-control-full-errno)]
            [(and early-writable? room (fx<= room control-size) (fx< control-size capacity))
             (values #f eagain)]
            [else
             ;; sendmsg compares control length to the remaining high-water
             ;; mark. SO_SNDBUF adds queued bytes back while a peer exists.
             (let-values ([(n errno) (attempt)])
               (cond
                 [(and (fx< n 0) (fx= errno stream-control-full-errno)
                       (fx< control-size capacity) (not (and room (fx> room control-size))))
                  (set! measure? #t)
                  (values #f eagain)]
                 [else (values n errno)]))])))))

  (define (send-message s bv descriptors address)
    (define who 'unix-socket-send-message)
    (with-unix who s
      (check-bytevector who bv)
      (unless (and (list? descriptors) (for-all (lambda (fd) (and (fixnum? fd) (fx>= fd 0))) descriptors))
        (assertion-violation who "not a list of file descriptors" descriptors))
      (unless (fx<= (length descriptors) max-descriptors)
        (assertion-violation who "more than 253 descriptors" descriptors))
      ;; A stream socket sends no control message with no data.
      (when (and (eq? (socket-type s) 'stream) (fxzero? (bytevector-length bv)) (pair? descriptors))
        (assertion-violation who "a stream socket needs at least one byte to carry descriptors" bv))
      (let*-values ([(sa sa-length) (if address (address->sockaddr who address) (values #f 0))]
                    [(data-length) (fx* 4 (length descriptors))]
                    [(control-size) (if (null? descriptors) 0 (cmsg-align (fx+ cmsg-data-offset data-length)))]
                    [(message) (message-buffer control-size)])
        (when sa (bytevector-copy! sa 0 message (name-offset control-size) sockaddr-size))
        (unless (null? descriptors)
          (let ([at control-offset])
            (bytevector-uint-set! message (fx+ at cmsg-length) (fx+ cmsg-data-offset data-length) (native-endianness)
              cmsg-length-size)
            (bytevector-s32-native-set! message (fx+ at cmsg-level) sol-socket)
            (bytevector-s32-native-set! message (fx+ at cmsg-type) scm-rights)
            (let loop ([fds descriptors] [at (fx+ at cmsg-data-offset)])
              (unless (null? fds)
                (bytevector-s32-native-set! message at (car fds))
                (loop (cdr fds) (fx+ at 4))))))
        (let ([attempt (lambda ()
                         (with-locked ([base message] [data-address bv])
                           (fill-message! base data-address (bytevector-length bv) control-size sa-length)
                           (c-sendmsg (socket-fd s) base msg-nosignal)))])
          (if (and stream-control-full-errno (fxpositive? control-size) (eq? (socket-type s) 'stream))
              (send-control who s bv address control-size attempt)
              (send-payload who s bv address pollout attempt))))))

  (define (control-messages message control-length)
    (let loop ([at control-offset] [fds '()] [credentials #f])
      (let ([end (fx+ control-offset control-length)])
        (if (fx> (fx+ at cmsg-data-offset) end)
            (values (reverse fds) credentials)
            (let ([length (bytevector-uint-ref message (fx+ at cmsg-length) (native-endianness) cmsg-length-size)]
                  [level (bytevector-s32-native-ref message (fx+ at cmsg-level))]
                  [type (bytevector-s32-native-ref message (fx+ at cmsg-type))]
                  [data (fx+ at cmsg-data-offset)])
              (cond
                [(fx< length cmsg-data-offset) (values (reverse fds) credentials)]
                [(and (fx= level sol-socket) (fx= type scm-rights))
                 (loop (fx+ at (cmsg-align length))
                       (let next ([i 0] [fds fds])
                         (if (fx= i (fxquotient (fx- length cmsg-data-offset) 4))
                             fds
                             (next (fx+ i 1) (cons (bytevector-s32-native-ref message (fx+ data (fx* 4 i))) fds))))
                       credentials)]
                [(and scm-credentials (fx= level sol-socket) (fx= type scm-credentials))
                 (loop (fx+ at (cmsg-align length)) fds
                       (make-credentials (bytevector-s32-native-ref message data)
                                         (bytevector-u32-native-ref message (fx+ data 4))
                                         (bytevector-u32-native-ref message (fx+ data 8))))]
                [else (loop (fx+ at (cmsg-align length)) fds credentials)]))))))

  ;; Linux attaches credentials, all zero, to a stream's end of file, so on a
  ;; stream no byte means the end whatever came with it. A seqpacket end
  ;; carries nothing, which tells it from an empty message.
  (define (end-of-message-stream? s n fds credentials)
    (and (fxzero? n)
         (case (socket-type s)
           [(stream) #t]
           [(seqpacket) (and (null? fds) (not credentials))]
           [else #f])))

  ;; The call and the reading of the descriptors it delivers are one section
  ;; with interrupts off, so an escaping handler cannot drop them inside the
  ;; library. A handler that escapes as the section ends can still lose the
  ;; returned message and its descriptors, as any raw value on its way to a
  ;; caller; a caller that must not lose them receives inside its own
  ;; with-interrupts-disabled.
  (define (receive-message-once s bv message)
    (with-interrupts-disabled
      (let-values ([(n errno control-length name-length flags)
                    (with-locked ([base message] [data-address bv])
                      (fill-message! base data-address (bytevector-length bv) receive-control-size sockaddr-size)
                      (let-values ([(n errno) (c-recvmsg (socket-fd s) base msg-cmsg-cloexec)]
                                   [(header) (make-ftype-pointer msghdr base)])
                        (values n errno
                                (ftype-ref msghdr (control-length) header)
                                (ftype-ref msghdr (name-length) header)
                                (ftype-ref msghdr (flags) header))))])
        (if (fx< n 0)
            (values #f errno)
            (let*-values ([(fds credentials) (control-messages message control-length)]
                          [(end?) (end-of-message-stream? s n fds credentials)])
              (when (fxzero? msg-cmsg-cloexec)
                (let ([error (exists mark-cloexec! fds)])
                  (when error
                    (for-each c-close fds)
                    (system-error 'unix-socket-receive-message error (list s)))))
              (values
                (make-message
                  (if end? (eof-object) (filled bv n))
                  fds
                  (let ([sa (make-bytevector sockaddr-size)])
                    (bytevector-copy! message (name-offset receive-control-size) sa 0 sockaddr-size)
                    (sockaddr->address sa name-length))
                  (and (not end?) credentials)
                  (fxlogtest flags msg-trunc))
                0))))))

  (define (unix-socket-receive-message s size)
    (define who 'unix-socket-receive-message)
    (with-unix who s
      (check-size who size)
      (let ([bv (make-bytevector size)] [message (message-buffer receive-control-size)])
        (transfer who s pollin #f #f (lambda () (receive-message-once s bv message))))))

  (define (read-name who s get-name)
    (with-unix who s
      (let ([sa (make-bytevector sockaddr-size)] [sa-length (make-length-cell sockaddr-size)])
        (let-values ([(result errno) (get-name (socket-fd s) sa sa-length)])
          (when (fx< result 0) (system-error who errno (list s)))
          (sockaddr->address sa (bytevector-u32-native-ref sa-length 0))))))

  (define (unix-socket-address s) (read-name 'unix-socket-address s c-getsockname))

  (define (descriptor-family who fd)
    (let ([sa (make-bytevector sockaddr-size 0)] [sa-length (make-length-cell sockaddr-size)])
      (let-values ([(result errno) (c-getsockname fd sa sa-length)])
        (when (fx< result 0) (system-error who errno (list fd)))
        (bytevector-uint-ref sa sockaddr-family (native-endianness) sockaddr-family-size))))
  (define (unix-socket-peer-address s) (read-name 'unix-socket-peer-address s c-getpeername))

  ;; Linux answers for a socket with no peer too: a listener gets its own
  ;; credentials from listen, and an unconnected socket or a datagram socket
  ;; given a default address gets user -1, which an unmapped user never
  ;; reads as (it reads as the overflow id). macOS refuses the option, with
  ;; EINVAL, on a socket that has no peer credentials, such as a datagram
  ;; socket.
  (define (unix-socket-peer-credentials s)
    (define who 'unix-socket-peer-credentials)
    (with-unix who s
      (let ([fd (socket-fd s)]
            [value (make-bytevector peer-credentials-size 0)]
            [value-length (make-length-cell peer-credentials-size)])
        (let-values ([(result errno)
                      (c-getsockopt fd peer-credentials-level peer-credentials-option value value-length)])
          (when (fx< result 0) (system-error who (if (fx= errno einval) enotconn errno) (list s))))
        (when (or (= (bytevector-u32-native-ref value peer-credentials-uid) no-credentials) (listening? s))
          (system-error who enotconn (list s)))
        (make-credentials (if peer-credentials-pid
                              (bytevector-s32-native-ref value peer-credentials-pid)
                              (bytevector-s32-native-ref (get-option who fd peer-credentials-level peer-pid-option 4) 0))
                          (bytevector-u32-native-ref value peer-credentials-uid)
                          (bytevector-u32-native-ref value peer-credentials-gid)))))

  (define (check-passing-credentials who s)
    (unless so-passcred (system-error who enoprotoopt (list s))))

  (define (unix-socket-pass-credentials? s)
    (with-unix 'unix-socket-pass-credentials? s
      (check-passing-credentials 'unix-socket-pass-credentials? s)
      (not (fxzero? (int-option 'unix-socket-pass-credentials? (socket-fd s) so-passcred)))))

  (define (unix-socket-pass-credentials-set! s pass?)
    (with-unix 'unix-socket-pass-credentials-set! s
      (unless (boolean? pass?)
        (assertion-violation 'unix-socket-pass-credentials-set! "not a boolean" pass?))
      (check-passing-credentials 'unix-socket-pass-credentials-set! s)
      (set-int-option! 'unix-socket-pass-credentials-set! s so-passcred (if pass? 1 0))))

  ;; O_NONBLOCK belongs to the open file description, not the descriptor.
  ;; Changing it on adoption would change every duplicate in other processes.
  (define (check-descriptor-mode who fd type)
    (let ([listener? (and (eq? type 'seqpacket) (not (fxzero? (int-option who fd so-acceptconn))))])
      (if (or listener? (eq? type 'stream))
          (when (descriptor-blocking? who fd)
            (assertion-violation who "a stream or listener needs a nonblocking descriptor" fd))
          (unless (descriptor-blocking? who fd)
            (assertion-violation who "a packet socket needs a blocking descriptor" fd)))))

  ;; The family is read from the socket's own address: macOS has no
  ;; SO_DOMAIN.
  (define (descriptor->unix-socket fd)
    (define who 'descriptor->unix-socket)
    (check-descriptor who fd)
    (unless (fx= (descriptor-family who fd) af-unix)
      (assertion-violation who "not a Unix socket" fd))
    (let ([type (code->type (int-option who fd so-type))])
      (unless type
        (assertion-violation who "not a stream, datagram or seqpacket socket" fd))
      (check-descriptor-mode who fd type)
      (let ([error (or (mark-cloexec! fd) (prepare-descriptor! fd))])
        (when error (system-error who error (list fd))))
      (close-dropped-sockets!)
      (with-interrupts-disabled (adopt-descriptor fd type))))

  (record-writer (record-type-descriptor unix-credentials)
    (lambda (c p wr)
      (fprintf p "#<unix-credentials pid ~a uid ~a gid ~a>"
        (unix-credentials-pid c) (unix-credentials-uid c) (unix-credentials-gid c)))))
