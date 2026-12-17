(import (chezscheme) (test) (net) (net tcp) (net resolve))

(define lock (make-mutex))
(define changed (make-condition))
(define entered 0)
(define release? #f)

;; No public DNS server or resolver configuration can be relied upon to
;; stall a lookup until the test lets it return.
(define (stall)
  (with-mutex lock
    (set! entered (+ entered 1))
    (condition-broadcast changed)
    (let wait ()
      (unless release? (condition-wait changed lock) (wait))))
  (resolve 'late "127.0.0.1" 0 #f #f))

(define (await n)
  (with-mutex lock
    (let wait ()
      (unless (= n entered) (condition-wait changed lock) (wait)))))

(define-syntax errno-raised
  (syntax-rules ()
    [(_ e) (guard (c [(socket-error? c) (socket-error-errno c)]) e #f)]))

(define (start cancel)
  (fork-thread
    (lambda ()
      (check-equal? 'ecanceled (errno-raised (run-lookup 'test #f cancel stall))))))

(test "abandoned lookups keep their slots, not their callers; literals bypass the limit"
  (let* ([cancel (make-socket-cancellation)]
         [callers (map (lambda (i) (start cancel)) (iota lookup-limit))])
    (await lookup-limit)
    (socket-cancel! cancel)
    (for-each thread-join callers)
    (collect-rendezvous)
    (check-equal? 'etimedout (errno-raised (tcp-listen "localhost" 0 0.05)))
    (let* ([cancel (make-socket-cancellation)] [caller (start cancel)])
      (socket-cancel! cancel)
      (thread-join caller))
    (for-each
      (lambda (host)
        (let* ([server (tcp-listen host 0 1)]
               [client (call-with-values (lambda () (tcp-socket-address server)) tcp-connect)]
               [served (socket-accept server 1)])
          (for-each socket-close! (list served client server))))
      '("127.0.0.1" "::1"))
    (with-mutex lock
      (check-equal? lookup-limit entered)
      (set! release? #t)
      (condition-broadcast changed))
    (socket-close! (tcp-listen "localhost" 0 2))))

(test "a timed-out lookup cannot keep the process alive"
  (with-mutex lock (set! release? #f) (set! entered 0))
  (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 100000000 0))])
    (check-equal? 'etimedout (errno-raised (run-lookup 'test deadline #f stall)))
    (await 1)))
