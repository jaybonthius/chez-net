(import (chezscheme) (net) (net unix))

(include "tests/progress.ss")
(include "build/net/layout.ss")

(define-syntax errno-raised
  (syntax-rules ()
    [(_ e) (guard (c [(socket-error? c) (socket-error-errno c)]) e #f)]))

(test "deadline and cancellation leave a stream usable and do not consume bytes"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([cancel (make-socket-cancellation)])
      (check (socket-cancellation? cancel))
      (check-equal? 'etimedout (errno-raised (socket-receive a 1 0.01 cancel)))
      (socket-cancel! cancel)
      (socket-cancel! cancel)
      (check-equal? 'ecanceled (errno-raised (socket-send a #vu8(0) #f cancel)))
      (check (not (socket-wait-input b 0)))
      (socket-send b #vu8(1))
      (check-equal? 'ecanceled (errno-raised (socket-receive a 1 #f cancel)))
      (check-equal? #vu8(1) (socket-receive a 1 1))
      (check-raises assertion-violation? (socket-send a #vu8() -1))
      (check-raises assertion-violation? (socket-receive a 1 #f 'cancel))
      (check-raises assertion-violation? (socket-cancel! 'other)))
    (socket-close! a)
    (socket-close! b)))

(test "a timeout on an incomplete write leaves exactly the transferred prefix"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-send-buffer-size-set! a 8192)
    (let ([data (make-bytevector (* 8 1024 1024) 37)])
      (check-equal? 'etimedout (errno-raised (socket-send a data 0.1)))
      (socket-shutdown-output! a)
      (let* ([in (socket-input-port b)] [bytes (get-bytevector-all in)])
        (check (< 0 (bytevector-length bytes) (bytevector-length data)))
        (check-equal? (make-bytevector (bytevector-length bytes) 37) bytes)
        (close-port in)))
    (socket-close! a)
    (socket-close! b)))

(define (blocked-send interrupt)
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-send-buffer-size-set! a 8192)
    ;; The first readable chunk need not have filled the send buffer.
    (let ([bytes (make-bytevector (* 8 1024 1024) 1)] [cancel (make-socket-cancellation)] [result 'pending])
      (check-equal? 'etimedout (errno-raised (socket-send a bytes 0.1)))
      (check (socket-wait-input b 1))
      (let ([writer (fork-thread (lambda () (set! result (errno-raised (socket-send a bytes 1 cancel)))))])
        (check (not (socket-wait-output a 0.02)))
        (interrupt a b cancel)
        (thread-join writer))
      (socket-close! a)
      (socket-close! b)
      result)))

(test "local output shutdown breaks a Unix send even when the peer never drains the buffer"
  (check-equal? 'epipe (blocked-send (lambda (a b cancel) (socket-shutdown-output! a)))))

(define (native-peer-shutdown)
  (define fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
  (define send (foreign-procedure __errno "send" (int u8* size_t int) ssize_t))
  (define shutdown (foreign-procedure "shutdown" (int int) int))
  (define poll (foreign-procedure __collect_safe "poll" (uptr unsigned-long int) int))
  (define (send-error fd bytes)
    (let-values ([(n errno) (send fd bytes (bytevector-length bytes) msg-nosignal)])
      (and (negative? n) errno)))
  (define (full? errno) (memv errno (list eagain ewouldblock)))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (dynamic-wind
      void
      (lambda ()
        (socket-send-buffer-size-set! a 8192)
        (let ([fd (socket-descriptor a)] [bytes (make-bytevector (* 8 1024 1024) 1)])
          (assert (fxlogtest (fcntl fd f-getfl 0) o-nonblock))
          (assert (not (send-error fd bytes)))
          (assert (full? (send-error fd bytes)))
          (assert (zero? (shutdown (socket-descriptor b) shut-rd)))
          (let ([errno (send-error fd bytes)])
            (cond
              [(eqv? errno epipe) 'epipe]
              [else
               (assert (full? errno))
               (let ([fds (make-immobile-bytevector poll-size 0)])
                 (bytevector-s32-native-set! fds poll-fd fd)
                 (bytevector-s16-native-set! fds poll-events pollout)
                 (assert (zero? (poll (object->reference-address fds) 1 100)))
                 (keep-live fds))
               'etimedout]))))
      (lambda () (socket-close! a) (socket-close! b)))))

(test "a blocked Unix send after peer input shutdown matches native send and poll"
  (let ([expected (native-peer-shutdown)])
    (printf "    native send after peer SHUT_RD: ~a\n" expected)
    (flush-output-port)
    (when (memq (machine-type) '(ta6le tarm64le)) (check-equal? 'epipe expected))
    (check-equal? expected (blocked-send (lambda (a b cancel) (socket-shutdown-input! b))))))

(test "a blocked Unix send wakes on cancellation or local close"
  (check-equal? 'ecanceled (blocked-send (lambda (a b cancel) (socket-cancel! cancel))))
  (check-equal? 'ecanceled (blocked-send (lambda (a b cancel) (socket-close! a)))))

(define (packet n)
  (let ([bytes (make-bytevector 1024 42)])
    (bytevector-u32-native-set! bytes 0 n)
    bytes))

(define (check-packets s count)
  (do ([i 0 (fx+ i 1)]) ((fx= i count))
    (check-equal? (packet i) (socket-receive s 2048 1)))
  (check (not (socket-wait-input s 0))))

(define (with-full-queue type proc)
  (let-values ([(a b) (unix-socket-pair type)])
    (dynamic-wind
      void
      (lambda ()
        (socket-send-buffer-size-set! a 8192)
        (socket-receive-buffer-size-set! b 8192)
        (let fill ([n 0])
          (let ([error (errno-raised (socket-send a (packet n) 0.1))])
            (cond
              [error (check (positive? n)) (proc a b n error)]
              [else (fill (fx+ n 1))]))))
      (lambda () (socket-close! a) (socket-close! b)))))

(define (blocked-packet type interrupt)
  (with-full-queue type
    (lambda (a b count error)
      (check-equal? 'etimedout error)
      (let* ([cancel (make-socket-cancellation)] [result 'pending]
             [writer (fork-thread
                       (lambda ()
                         (set! result (errno-raised (socket-send a (packet count) 1 cancel)))))])
        (check (not (socket-wait-output a 0.1)))
        (interrupt a b cancel count)
        (thread-join writer)
        (when (eq? result 'ecanceled) (check-packets b count))
        (unless result (check (not (socket-wait-input b 0))))
        result))))

(define (check-packet-backpressure type)
  (check-equal? 'epipe (blocked-packet type (lambda (a b cancel n) (socket-shutdown-output! a))))
  (check-equal? 'ecanceled (blocked-packet type (lambda (a b cancel n) (socket-cancel! cancel))))
  (check-equal? #f (blocked-packet type (lambda (a b cancel n) (check-packets b (fx+ n 1))))))

(when (unix-socket-supported? (unix-socket-feature seqpacket))
  (test "a full sequenced-packet queue preserves messages across output shutdown, cancellation and resumption"
    (check-packet-backpressure (unix-socket-type seqpacket)))
  (test "peer input shutdown breaks a blocked sequenced-packet send"
    (check-equal? 'epipe
      (blocked-packet (unix-socket-type seqpacket) (lambda (a b cancel n) (socket-shutdown-input! b))))))

;; macOS rejects a datagram when the receive queue fills instead of blocking the sender.
(if (memq (machine-type) '(ta6osx tarm64osx))
    (test "a full datagram queue rejects the excess message without losing earlier ones"
      (with-full-queue (unix-socket-type datagram)
        (lambda (a b count error)
          (check-equal? 'enobufs error)
          (check-packets b count))))
    (begin
      (test "a full datagram queue preserves messages across output shutdown, cancellation and resumption"
        (check-packet-backpressure (unix-socket-type datagram)))
      (test "peer input shutdown leaves a full datagram sender waiting for its deadline"
        (check-equal? 'etimedout
          (blocked-packet (unix-socket-type datagram) (lambda (a b cancel n) (socket-shutdown-input! b)))))))

(test "writability can go stale before even a one-byte send"
  (define send (foreign-procedure __collect_safe __errno "send" (int uptr size_t int) ssize_t))
  (define set-option (foreign-procedure "setsockopt" (int int int u8* unsigned-32) int))
  (define fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([fd (socket-descriptor a)] [guard-time (make-bytevector timeval-size 0)]
          [byte (make-immobile-bytevector 1 17)])
      (define (send-one)
        (let-values ([(n errno) (send fd (object->reference-address byte) 1 msg-nosignal)])
          (keep-live byte)
          (cond [(fx= n 1) #t]
                [(and (fx< n 0) (memv errno (list eagain ewouldblock))) #f]
                [else (error 'send "unexpected result" n errno)])))
      (socket-send-buffer-size-set! a 8192)
      ;; A blocking descriptor must fail this test rather than hang the process.
      (bytevector-uint-set! guard-time timeval-usec 500000 (native-endianness) timeval-usec-size)
      (assert (zero? (set-option fd sol-socket so-sndtimeo guard-time timeval-size)))
      (check (socket-wait-output a 0))
      (let ([queued (let fill ([n 0]) (if (send-one) (fill (fx+ n 1)) n))])
        (check (positive? queued))
        (check (fxlogtest o-nonblock (fcntl fd f-getfl 0)))
        (check (not (send-one)))
        (check-equal? 'etimedout (errno-raised (socket-send a #vu8(18) 0.05)))
        (let* ([cancel (make-socket-cancellation)] [result 'pending]
               [writer (fork-thread
                         (lambda () (set! result (errno-raised (socket-send a #vu8(19) #f cancel)))))])
          (check (not (socket-wait-output a 0.02)))
          (socket-cancel! cancel)
          (thread-join writer)
          (check-equal? 'ecanceled result))
        (let ([in (socket-input-port b)] [out (socket-output-port a (buffer-mode none))])
          (check-equal? (make-bytevector queued 17) (get-bytevector-n in queued))
          (put-u8 out 20)
          (socket-send a #vu8(21) 1)
          (socket-shutdown-output! a)
          (check-equal? #vu8(20 21) (get-bytevector-all in))
          (close-port out)
          (close-port in))))
    (for-each socket-close! (list a b))))

(define (slow-drain cancel)
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-send-buffer-size-set! a 8192)
    (check-equal? 'etimedout (errno-raised (socket-send a (make-bytevector (* 8 1024 1024) 1) 0.05)))
    (let* ([result 'pending]
           [writer (fork-thread
                     (lambda ()
                       (set! result (errno-raised (socket-send a (make-bytevector 100 2)
                                                   (and (not cancel) 0.05) cancel)))))])
      ;; A partial read can wake a sender without reaching the low-water mark.
      (do ([i 0 (fx+ i 1)]) ((fx= i 100))
        (check-equal? #vu8(1) (socket-receive b 1 1))
        (check (not (socket-wait-output a 0.002)))
        (when (and cancel (fx= i 9)) (socket-cancel! cancel)))
      (thread-join writer)
      (for-each socket-close! (list a b))
      result)))

(test "a peer draining one byte at a time cannot restart a send deadline or postpone cancellation"
  (check-equal? 'etimedout (slow-drain #f))
  (check-equal? 'ecanceled (slow-drain (make-socket-cancellation))))

(define (check-datagram-port-shutdown shutdown)
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))]
               [(notify observer) (unix-socket-pair (unix-socket-type stream))])
    (let* ([in (socket-input-port a)] [result #f]
           [reader (fork-thread
                     (lambda ()
                       (socket-send notify #vu8(1))
                       (set! result (guard (c [#t c]) (get-u8 in)))
                       (socket-send notify #vu8(2))))])
      (check-equal? #vu8(1) (socket-receive observer 1 1))
      (check (not (socket-wait-input observer 0.02)))
      (shutdown a)
      (check-equal? #vu8(2) (socket-receive observer 1 1))
      (thread-join reader)
      (when (condition? result) (raise result))
      (check (eof-object? result))
      (close-port in))
    (for-each socket-close! (list a b notify observer))))

(test "input shutdown returns EOF to a blocked datagram port"
  (check-datagram-port-shutdown socket-shutdown-input!))

(test "full shutdown returns EOF to a blocked datagram port"
  (check-datagram-port-shutdown socket-shutdown!))

(test "direct datagram reads preserve queued bytes and return an empty bytevector after local shutdown"
  (for-each
    (lambda (shutdown)
      (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
        (dynamic-wind
          void
          (lambda ()
            (socket-send b #vu8())
            (check-equal? #vu8() (socket-receive a 16 1))
            ;; Linux retains queued datagrams across read shutdown. Darwin flushes them.
            (when (memq (machine-type) '(ta6le tarm64le)) (socket-send b #vu8(7)))
            (shutdown a)
            (when (memq (machine-type) '(ta6le tarm64le))
              (check-equal? #vu8(7) (socket-receive a 16 1)))
            (check-equal? #vu8() (socket-receive a 16 0.1)))
          (lambda () (socket-close! a) (socket-close! b)))))
    (list socket-shutdown-input! socket-shutdown!)))
