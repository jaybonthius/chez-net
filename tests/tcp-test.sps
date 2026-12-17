(import (chezscheme) (net) (net unix) (net tcp))

(include "tests/progress.ss")
(include "build/net/layout.ss")

(define (local s) (call-with-values (lambda () (tcp-socket-address s)) list))
(define (peer s) (call-with-values (lambda () (tcp-socket-peer-address s)) list))
(define (port s) (let-values ([(host port) (tcp-socket-address s)]) port))

(define-syntax errno-raised
  (syntax-rules ()
    [(_ e) (guard (c [(socket-error? c) (socket-error-errno c)]) e #f)]))

(test "ephemeral IPv4 and IPv6 listeners and each end report the actual endpoints"
  (for-each
    (lambda (host)
      (let* ([server (tcp-listen host 0)] [client (tcp-connect host (port server) 2)]
             [served (socket-accept server 2)])
        (check (<= 1 (port server) 65535))
        (check-equal? host (car (local server)))
        (check-equal? (local server) (local served))
        (check-equal? (local served) (peer client))
        (check-equal? (local client) (peer served))
        (check-equal? 'enotconn (errno-raised (tcp-socket-peer-address server)))
        (check (for-all socket? (list client server served)))
        (check (for-all tcp-socket? (list client server served)))
        (check (not (unix-socket? client)))
        (check-raises assertion-violation? (unix-socket-peer-credentials client))
        (check-raises assertion-violation? (descriptor->unix-socket (socket-descriptor client)))
        (for-each socket-close! (list served client server))))
    '("127.0.0.1" "::1")))

(test "a released loopback port refuses a connection and names the endpoint"
  (for-each
    (lambda (host)
      (let* ([server (tcp-bind host 0)] [n (port server)])
        (socket-close! server)
        (let ([c (guard (c [(socket-error? c) c]) (tcp-connect host n 2))])
          (check-equal? 'econnrefused (socket-error-errno c))
          (check-equal? (list host n) (condition-irritants c)))))
    '("127.0.0.1" "::1")))

(test "a bound socket does not accept until listen"
  (let* ([server (tcp-bind "localhost" 0 2)] [n (port server)] [host (car (local server))])
    ;; Darwin drops SYNs for an existing TCP endpoint in the CLOSED state.
    (check-equal? (if (memq (machine-type) '(ta6osx tarm64osx)) 'etimedout 'econnrefused)
      (errno-raised (tcp-connect host n 2)))
    (socket-listen! server 2)
    (let* ([client (tcp-connect "localhost" n 2)] [served (socket-accept server 2)])
      (check-equal? (local server) (peer client))
      (for-each socket-close! (list client served server)))))

(test "bound source selects the same family as the peer"
  (let* ([server (tcp-listen "localhost" 0 2)] [n (port server)] [host (car (local server))]
         [client (tcp-connect-from "localhost" n host 0 2)] [served (socket-accept server 2)])
    (check-equal? host (car (peer served)))
    (check-equal? (local client) (peer served))
    (check-equal? 'eafnosupport
      (errno-raised (tcp-connect-from "127.0.0.1" n "::1" 0 2)))
    (for-each socket-close! (list served client server))))

(test "bad endpoint arguments are rejected"
  (for-each (lambda (host) (check-raises assertion-violation? (tcp-connect host 1)))
            '("" "localhost\x0;more" #f ip))
  (for-each (lambda (n) (check-raises assertion-violation? (tcp-connect "localhost" n)))
            '(0 -1 65536 1.0 #f))
  (check-raises assertion-violation? (tcp-bind "::1" -1))
  (check-raises assertion-violation? (tcp-listen "::1" 65536))
  (check-raises assertion-violation? (tcp-connect-from "::1" 1 #f 0)))

(test "TCP port copies stay blocking; only the socket owns its descriptor"
  (let* ([server (tcp-listen "127.0.0.1" 0)] [client (tcp-connect "127.0.0.1" (port server))]
         [served (socket-accept server)] [in (socket-input-port served)] [out (socket-output-port client)])
    (let ()
      (define fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
      (for-each
        (lambda (fd)
          (check (fxlogtest (fcntl fd f-getfd 0) fd-cloexec))
          (check (not (fxlogtest (fcntl fd f-getfl 0) o-nonblock))))
        (list (socket-descriptor served) (socket-descriptor client)
              (port-file-descriptor in) (port-file-descriptor out)))
      (check (fxlogtest (fcntl (socket-descriptor server) f-getfd 0) fd-cloexec)))
    (socket-close! client)
    (put-bytevector out #vu8(1 2 3))
    (close-port out)
    (check-equal? #vu8(1 2 3) (get-bytevector-all in))
    (close-port in)
    (for-each socket-close! (list served server))))

(test "timeout and cancellation stop a TCP operation without ending the connection"
  (let* ([server (tcp-listen "::1" 0)] [n (port server)] [cancel (make-socket-cancellation)])
    (check-equal? 'etimedout (errno-raised (tcp-connect "::1" n 0)))
    (check-equal? 'etimedout (errno-raised (socket-accept server 0.02)))
    (socket-cancel! cancel)
    (check-equal? 'ecanceled (errno-raised (tcp-connect "::1" n 1 cancel)))
    (check-equal? 'ecanceled (errno-raised (tcp-listen "localhost" 0 #f cancel)))
    (check-equal? 'ecanceled (errno-raised (socket-accept server #f cancel)))
    (check (not (socket-wait-input server 0)))
    (let* ([client (tcp-connect "::1" n)] [served (socket-accept server)])
      (check-equal? 'etimedout (errno-raised (socket-receive served 8 0.01)))
      (socket-send client #vu8(1 2 3))
      (socket-shutdown-output! client)
      (check-equal? #vu8(1 2 3) (socket-receive served 8 1))
      (check (eof-object? (socket-receive served 8 1)))
      (socket-send served #vu8(4) 1)
      (check-equal? #vu8(4) (socket-receive client 1 1))
      (for-each socket-close! (list client served server)))))

(define port-timeout-usec 500000)

(define (send-timeout fd)
  (import (only (net private) get-option))
  (get-option 'send-timeout fd sol-socket so-sndtimeo timeval-size))

(define (use-port-timeout! fd)
  (let ([value (make-bytevector timeval-size 0)]
        [set (foreign-procedure "setsockopt" (int int int u8* unsigned-32) int)])
    (bytevector-uint-set! value timeval-usec port-timeout-usec (native-endianness) timeval-usec-size)
    (assert (zero? (set fd sol-socket so-sndtimeo value timeval-size)))
    (send-timeout fd)))

(define (check-before-port-timeout start)
  (check (time<? (time-difference (current-time 'time-monotonic) start)
                 (make-time 'time-duration (fx* port-timeout-usec 1000) 0))))

(test "a writable observation that goes stale cannot pin a send or leave its port timed out"
  (let* ([server (tcp-listen "127.0.0.1" 0)] [client (tcp-connect "127.0.0.1" (port server))]
         [served (socket-accept server)] [out (socket-output-port client)] [fd (port-file-descriptor out)]
         [original (use-port-timeout! fd)] [cancel (make-socket-cancellation)]
         [data (make-bytevector (* 8 1024 1024) 55)])
    (socket-send-buffer-size-set! client 8192)
    (socket-receive-buffer-size-set! served 8192)
    (socket-send client #vu8(7) 1)
    (check-equal? original (send-timeout fd))
    (check (socket-wait-output client 0))
    (let ([start (current-time 'time-monotonic)])
      (check-equal? 'etimedout (errno-raised (socket-send client data 0.05)))
      (check-before-port-timeout start))
    (check-equal? original (send-timeout fd))
    (let* ([result 'pending] [start (current-time 'time-monotonic)]
           [writer (fork-thread
                     (lambda () (set! result (errno-raised (socket-send client data #f cancel)))))])
      (check (not (socket-wait-output client 0.02)))
      (socket-cancel! cancel)
      (thread-join writer)
      (check-before-port-timeout start)
      (check-equal? 'ecanceled result))
    (check-equal? original (send-timeout fd))
    ;; The writer must have returned before the peer makes any room.
    (let ([reader (fork-thread
                    (lambda ()
                      (let* ([in (socket-input-port served)] [received (get-bytevector-all in)])
                        (check-equal? 7 (bytevector-u8-ref received 0))
                        (check-equal? 3 (bytevector-u8-ref received (fx- (bytevector-length received) 1)))
                        (close-port in))))])
      (check (socket-wait-output client 1))
      (put-u8 out 3)
      (flush-output-port out)
      (socket-shutdown-output! client)
      (thread-join reader))
    (close-port out)
    (for-each socket-close! (list client served server))))

(test "a timed-out TCP send leaves its port blocking and the transferred prefix intact"
  (let* ([server (tcp-listen "127.0.0.1" 0)] [client (tcp-connect "127.0.0.1" (port server))]
         [served (socket-accept server)] [out (socket-output-port client)]
         [in (socket-input-port served)] [data (make-bytevector (* 8 1024 1024) 23)])
    (socket-send-buffer-size-set! client 8192)
    (socket-receive-buffer-size-set! served 8192)
    (check-equal? 'etimedout (errno-raised (socket-send client data 0.1)))
    (let ()
      (define fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
      (check (not (fxlogtest (fcntl (port-file-descriptor out) f-getfl 0) o-nonblock))))
    (socket-shutdown-output! client)
    (let ([prefix (get-bytevector-all in)])
      (check (< 0 (bytevector-length prefix) (bytevector-length data)))
      (check-equal? (make-bytevector (bytevector-length prefix) 23) prefix))
    (close-port in)
    (close-port out)
    (for-each socket-close! (list client served server))))

(test "cancellation wakes a blocked write and concurrent waits sharing its token"
  (let* ([server (tcp-listen "127.0.0.1" 0)] [client (tcp-connect "127.0.0.1" (port server))]
         [served (socket-accept server)] [cancel (make-socket-cancellation)])
    (socket-send-buffer-size-set! client 8192)
    (socket-receive-buffer-size-set! served 8192)
    (let ([threads
           (map (lambda (op)
                  (fork-thread (lambda () (check-equal? 'ecanceled (errno-raised (op))))))
                (list (lambda () (socket-accept server 5 cancel))
                      (lambda () (socket-receive client 1 5 cancel))
                      (lambda () (socket-wait-input client 5 cancel))
                      (lambda () (socket-send client (make-bytevector (* 8 1024 1024) 19) 5 cancel))))])
      (check-equal? #vu8(19) (socket-receive served 1 2))
      (collect-rendezvous)
      (socket-cancel! cancel)
      (for-each thread-join threads))
    (socket-send served #vu8(9))
    (check-equal? #vu8(9) (socket-receive client 1 1))
    (for-each socket-close! (list client served server))))

(test "repeated refusal, timeout, cancellation and close leave no descriptors behind"
  (let* ([before (length (directory-list "/dev/fd"))] [host "127.0.0.1"]
         [server (tcp-listen host 0)] [n (port server)] [data (make-bytevector (* 8 1024 1024) 42)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 20))
      (check-equal? 'eaddrinuse (errno-raised (tcp-listen host n)))
      (check-equal? 'etimedout (errno-raised (socket-accept server 0.001)))
      (let* ([client (tcp-connect host n)] [served (socket-accept server)])
        (socket-send-buffer-size-set! client 8192)
        (socket-receive-buffer-size-set! served 8192)
        (let ([writer (fork-thread
                        (lambda () (check-equal? 'ecanceled (errno-raised (socket-send client data 5)))))])
          (check-equal? #vu8(42) (socket-receive served 1 2))
          (socket-close! client)
          (let ([again (tcp-connect host n 2)])
            (thread-join writer)
            (socket-close! client)
            (let ([other (socket-accept server 2)])
              (socket-send again #vu8(7))
              (check-equal? #vu8(7) (socket-receive other 1 2))
              (for-each socket-close! (list served again other)))))))
    (socket-close! server)
    (do ([i 0 (fx+ i 1)]) ((fx= i 20))
      (check-equal? 'econnrefused (errno-raised (tcp-connect host n 1))))
    (check-equal? before (length (directory-list "/dev/fd")))))
