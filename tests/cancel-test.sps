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
          (assert (zero? (fcntl fd f-setfl (fxior (fcntl fd f-getfl 0) o-nonblock))))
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
