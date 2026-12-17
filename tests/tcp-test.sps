(import (chezscheme) (test) (net) (net unix) (net tcp))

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

(test "a bound socket does not accept until listen; a refused connection names the endpoint"
  (let* ([server (tcp-bind "localhost" 0 2)] [n (port server)] [host (car (local server))])
    (check-equal? 'econnrefused (errno-raised (tcp-connect host n 2)))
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

(test "bad inputs fail before opening a descriptor; lookup errors identify the endpoint"
  (for-each (lambda (host) (check-raises assertion-violation? (tcp-connect host 1)))
            '("" "localhost\x0;more" #f ip))
  (for-each (lambda (n) (check-raises assertion-violation? (tcp-connect "localhost" n)))
            '(0 -1 65536 1.0 #f))
  (check-raises assertion-violation? (tcp-bind "::1" -1))
  (check-raises assertion-violation? (tcp-listen "::1" 65536))
  (check-raises assertion-violation? (tcp-connect-from "::1" 1 #f 0))
  (let ([c (guard (c [(socket-error? c) c]) (tcp-connect "bad name:" 1 2))])
    (check (i/o-error? c))
    (check-equal? 'tcp-connect (condition-who c))
    (check-equal? '("bad name:" 1) (condition-irritants c))
    (check-equal? 'eai-noname (socket-error-errno c))))
