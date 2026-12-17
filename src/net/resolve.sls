(library (net resolve)
  (export resolve address-family address-host address-port
          lookup-limit)
  (import (chezscheme) (net private))

  (include "build/net/layout.ss")

  (define c-pton (foreign-procedure "inet_pton" (int string uptr) int))
  (define c-ntop (foreign-procedure "inet_ntop" (int uptr u8* unsigned-32) string))
  (define c-getaddrinfo (foreign-procedure __collect_safe __errno "getaddrinfo" (uptr uptr uptr uptr) int))
  (define c-freeaddrinfo (foreign-procedure "freeaddrinfo" (uptr) void))
  (define c-gai-strerror (foreign-procedure "gai_strerror" (int) string))
  (define c-copy (foreign-procedure "memcpy" (u8* uptr size_t) void))

  (define (address-family sa)
    (bytevector-uint-ref sa sockaddr-family (native-endianness) sockaddr-family-size))

  (define (address-port sa)
    (bytevector-u16-ref sa inet-port (endianness big)))

  (define (address-host sa)
    (let* ([family (address-family sa)] [v6? (fx= family af-inet6)]
           [scope (if v6? (bytevector-u32-native-ref sa inet6-scope) 0)]
           [text (make-bytevector inet6-addrstrlen)]
           [host (with-locked ([base sa])
                   (c-ntop family (+ base (if v6? inet6-addr inet-addr)) text inet6-addrstrlen))])
      (if (fxzero? scope) host (format "~a%~a" host scope))))

  ;; Literal addresses must still work when every resolver thread is stuck.
  (define (numeric-address host port)
    (define (parse family size offset)
      (let ([sa (make-bytevector size 0)])
        (and (fx= 1 (with-locked ([base sa]) (c-pton family host (+ base offset))))
             (begin
               (when sockaddr-length (bytevector-u8-set! sa sockaddr-length size))
               (bytevector-uint-set! sa sockaddr-family family (native-endianness) sockaddr-family-size)
               (bytevector-u16-set! sa inet-port port (endianness big))
               sa))))
    (or (parse af-inet inet-size inet-addr) (parse af-inet6 inet6-size inet6-addr)))

  (define (lookup-error who code errno host port)
    (if (fx= code eai-system)
        (system-error who errno (list host port))
        (raise (condition
                 (make-socket-error (cond [(assv code eai-names) => cdr] [else 'eai-unknown]))
                 (make-who-condition who) (make-message-condition (c-gai-strerror code))
                 (make-irritants-condition (list host port))))))

  (define (copy-addresses head)
    (let loop ([ptr head] [addresses '()])
      (if (zero? ptr)
          (reverse addresses)
          (let* ([ai (make-ftype-pointer addrinfo ptr)] [family (ftype-ref addrinfo (family) ai)]
                 [next (ftype-ref addrinfo (next) ai)])
            (cond
              [(or (fx= family af-inet) (fx= family af-inet6))
               (let* ([size (ftype-ref addrinfo (addrlen) ai)] [sa (make-bytevector size)])
                 (c-copy sa (ftype-ref addrinfo (addr) ai) size)
                 (loop next (cons sa addresses)))]
              [else (loop next addresses)])))))

  (define (lookup who host port)
    (define (cstring text) (string->utf8 (string-append text "\x0;")))
    (let ([name (cstring host)] [service (cstring (number->string port))]
          [hints (make-bytevector (ftype-sizeof addrinfo) 0)]
          [result (make-bytevector (foreign-sizeof 'uptr) 0)])
      (let-values ([(code errno)
                    (with-locked ([h hints] [r result] [n name] [s service])
                      (let ([ai (make-ftype-pointer addrinfo h)])
                        (ftype-set! addrinfo (family) ai af-unspec)
                        (ftype-set! addrinfo (socktype) ai sock-stream)
                        (ftype-set! addrinfo (protocol) ai ipproto-tcp)
                        (c-getaddrinfo n s h r)))])
        (unless (fxzero? code) (lookup-error who code errno host port))
        (let ([head (bytevector-uint-ref result 0 (native-endianness) (bytevector-length result))])
          (when (zero? head) (lookup-error who eai-noname 0 host port))
          (dynamic-wind
            void
            (lambda () (copy-addresses head))
            (lambda ()
              (unless (zero? head)
                (c-freeaddrinfo head)
                (set! head 0))))))))

  ;; libc cannot cancel getaddrinfo. A caller abandons only its own wait;
  ;; the worker owns the result and the slot until libc returns.
  (define lookup-limit 8)
  (define active 0)
  (define slot-available (make-socket-cancellation))

  (define (run-lookup who deadline cancel thunk)
    (define done (make-socket-cancellation))
    (define answer #f)
    (define (worker)
      (let ([result (guard (c [#t (lambda () (raise c))])
                      (let ([v (thunk)]) (lambda () v)))])
        (with-mutex wait-lock
          (set! active (fx- active 1))
          (set! answer result)
          (socket-cancel! done)
          (socket-cancel! slot-available)
          (set! slot-available (make-socket-cancellation)))))
    (let acquire ()
      (let ([busy (with-mutex wait-lock
                    (check-deadline who deadline cancel)
                    (cond
                      [(fx= active lookup-limit) slot-available]
                      [else
                       (with-interrupts-disabled
                         (fork-thread worker)
                         (set! active (fx+ active 1)))
                       #f]))])
        (when busy
          (wait-for-signal who busy deadline cancel)
          (acquire))))
    (wait-for-signal who done deadline cancel)
    (answer))

  (define (resolve who host port deadline cancel)
    (check-deadline who deadline cancel)
    (let ([host (string->immutable-string host)])
      (cond
        [(numeric-address host port) => list]
        [else (run-lookup who deadline cancel (lambda () (lookup who host port)))]))))
