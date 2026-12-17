(import (chezscheme) (test) (net) (net unix))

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
    (let* ([cancel (make-socket-cancellation)] [result #f]
           [writer (fork-thread
                     (lambda ()
                       (set! result (errno-raised (socket-send a (make-bytevector (* 8 1024 1024) 1) 1 cancel)))))])
      (check (socket-wait-input b 1))
      (check (not (socket-wait-output a 0.02)))
      (interrupt a b cancel)
      (thread-join writer)
      (socket-close! a)
      (socket-close! b)
      result)))

(test "local output shutdown breaks a Unix send even when the peer never drains the buffer"
  (check-equal? 'epipe (blocked-send (lambda (a b cancel) (socket-shutdown-output! a)))))

(test "peer input shutdown breaks a Unix send even when the buffer is full"
  (check-equal? 'epipe (blocked-send (lambda (a b cancel) (socket-shutdown-input! b)))))

(test "a blocked Unix send wakes on cancellation or local close"
  (check-equal? 'ecanceled (blocked-send (lambda (a b cancel) (socket-cancel! cancel))))
  (check-equal? 'ecanceled (blocked-send (lambda (a b cancel) (socket-close! a)))))
