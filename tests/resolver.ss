(import (chezscheme) (net))

(include "tests/progress.ss")

;; Only the TCP bindings should see the controlled getaddrinfo instead of libc.
(assert (not (socket? #f)))
(load-shared-object "build/resolver.so")
(import (net tcp) (only (net resolve) lookup-limit))

(define await (foreign-procedure __collect_safe "await_lookups" (int int) void))
(define allow (foreign-procedure "allow_lookups" (int) void))

(define-syntax errno-raised
  (syntax-rules ()
    [(_ e) (guard (c [(socket-error? c) (socket-error-errno c)]) e #f)]))

(define (start cancel)
  (fork-thread
    (lambda ()
      (check-equal? 'ecanceled (errno-raised (tcp-connect "localhost" 1 #f cancel))))))

(test "lookup errors identify the endpoint"
  (let ([c (guard (c [(socket-error? c) c]) (tcp-connect "bad name:" 1 2))])
    (check (i/o-error? c))
    (check-equal? 'tcp-connect (condition-who c))
    (check-equal? '("bad name:" 1) (condition-irritants c))
    (check-equal? 'eai-noname (socket-error-errno c))))

(define (check-timeout seconds operation)
  (let ([start (current-time 'time-monotonic)])
    (check-equal? 'etimedout (errno-raised (operation seconds)))
    (let ([elapsed (time-difference (current-time 'time-monotonic) start)])
      (check (>= (+ (time-second elapsed) (/ (time-nanosecond elapsed) 1000000000)) seconds)))))

(test "abandoned lookups keep their slots, not their callers; literals bypass the limit"
  (let* ([before (length (directory-list "/dev/fd"))] [cancel (make-socket-cancellation)]
         [callers (map (lambda (i) (start cancel)) (iota (- lookup-limit 1)))])
    (await (- lookup-limit 1) 0)
    (check-timeout 1/10 (lambda (seconds) (tcp-listen "localhost" 0 seconds)))
    (await lookup-limit 0)
    (socket-cancel! cancel)
    (for-each thread-join callers)
    (collect-rendezvous)
    (check-timeout 1/20 (lambda (seconds) (tcp-connect "localhost" 1 seconds)))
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
    (await lookup-limit 0)
    (check-equal? before (length (directory-list "/dev/fd")))
    (allow lookup-limit)
    (await lookup-limit lookup-limit)))

(test "a fresh lookup falls back to the second address after the first refuses"
  (allow (+ lookup-limit 1))
  (let* ([server (tcp-listen "127.0.0.1" 0)]
         [n (let-values ([(host n) (tcp-socket-address server)]) n)]
         [reserved (tcp-bind "::1" n)])
    (socket-close! reserved)
    (check-equal? 'econnrefused (errno-raised (tcp-connect "::1" n 2)))
    (let* ([client (tcp-connect "localhost" n 2)] [served (socket-accept server 1)])
      (socket-send client #vu8(5))
      (check-equal? #vu8(5) (socket-receive served 1 1))
      (for-each socket-close! (list served client server))))
  (await (+ lookup-limit 1) (+ lookup-limit 1)))

(test "when both addresses listen, the first resolver result wins"
  (allow (+ lookup-limit 2))
  (let* ([v4 (tcp-listen "127.0.0.1" 0)]
         [n (let-values ([(host n) (tcp-socket-address v4)]) n)]
         [v6 (tcp-listen "::1" n)]
         [client (tcp-connect "localhost" n 2)])
    (let-values ([(host port) (tcp-socket-peer-address client)])
      (check-equal? "::1" host)
      (check-equal? n port))
    (socket-close! (socket-accept v6 1))
    (check (not (socket-wait-input v4 0)))
    (for-each socket-close! (list client v6 v4)))
  (await (+ lookup-limit 2) (+ lookup-limit 2)))

(test "a stalled system lookup cannot keep the process alive"
  (let* ([cancel (make-socket-cancellation)] [caller (start cancel)])
    (await (+ lookup-limit 3) (+ lookup-limit 2))
    (socket-cancel! cancel)
    (thread-join caller)))
