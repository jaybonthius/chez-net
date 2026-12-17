(import (chezscheme) (net) (net tcp) (net unix) (net resolve))

;; A broken connection must not kill even a process that does not use
;; Chez's default disposition for SIGPIPE.
(let ()
  (include "build/net/layout.ss")
  ((foreign-procedure "signal" (int uptr) uptr) sigpipe sig-default))

(define (announce host port)
  (printf "~a ~a\n" host port)
  (flush-output-port (current-output-port)))

(define (exchange s)
  (let ([in (socket-input-port s)])
    (socket-send s (make-bytevector 1048576 11) 5)
    (socket-shutdown-output! s)
    (socket-close! s)
    (assert (equal? (make-bytevector 1048576 17) (get-bytevector-all in)))
    (close-port in)))

(let ([addresses (resolve 'interop "localhost" 0 #f #f)])
  (printf "~{~a~^ ~}\n" (map address-host addresses)))

(let* ([args (command-line-arguments)] [host (car args)] [port (string->number (cadr args))]
       [client (tcp-connect host port 5)])
  (call-with-values (lambda () (tcp-socket-address client)) announce)
  (call-with-values (lambda () (tcp-socket-peer-address client)) announce)
  (exchange client)
  (let ([server (tcp-listen host 0)])
    (call-with-values (lambda () (tcp-socket-address server)) announce)
    (let ([served (socket-accept server 5)])
      (call-with-values (lambda () (tcp-socket-peer-address served)) announce)
      (exchange served))
    (let ([served (socket-accept server 5)])
      (socket-send served #vu8(1))
      (assert (guard (c [(socket-error? c) (eq? 'econnreset (socket-error-errno c))])
                (socket-receive served 1 5) #f))
      (assert (guard (c [(socket-error? c) (memq (socket-error-errno c) '(epipe econnreset enotconn))])
                (socket-send served #vu8(1) 5) #f))
      (socket-close! served))
    (socket-close! server))
  (exchange (unix-connect (caddr args))))
