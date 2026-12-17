(library (net tcp)
  (export tcp-socket? tcp-bind tcp-listen tcp-connect tcp-connect-from
          tcp-socket-address tcp-socket-peer-address)
  (import (chezscheme) (net private) (net resolve))

  (include "build/net/layout.ss")

  (define (tcp-socket? s)
    (and (socket? s) (or (fx= (socket-family s) af-inet) (fx= (socket-family s) af-inet6))))

  (define (read-name who s get-name)
    (unless (tcp-socket? s) (assertion-violation who "not a TCP socket" s))
    (with-socket who s
      (let ([sa (make-bytevector address-size)] [size (make-length-cell address-size)])
        (let-values ([(result errno) (get-name (socket-fd s) sa size)])
          (when (fx< result 0) (system-error who errno (list s)))
          (values (address-host sa) (address-port sa))))))

  (define (tcp-socket-address s) (read-name 'tcp-socket-address s c-getsockname))
  (define (tcp-socket-peer-address s) (read-name 'tcp-socket-peer-address s c-getpeername))

  (define (check-endpoint who host port minimum)
    (unless (and (string? host) (positive? (string-length host)) (not (memv #\nul (string->list host))))
      (assertion-violation who "not a nonempty host name or IP address without NUL" host))
    (unless (and (fixnum? port) (fx<= minimum port 65535))
      (assertion-violation who "not a TCP port number" port)))

  (define (try-addresses who host port deadline cancel proc)
    (let loop ([addresses (resolve who host port deadline cancel)])
      (check-deadline who deadline cancel)
      (when (null? addresses) (system-error who eafnosupport (list host port)))
      (guard (c [(and (socket-error? c) (pair? (cdr addresses))
                      (not (memq (socket-error-errno c) '(ecanceled etimedout))))
                 (loop (cdr addresses))])
        (let ([sa (car addresses)])
          (call-closing-on-failure (open-socket who (address-family sa) 'stream sock-stream)
            (lambda (s)
              (proc s sa)
              (check-deadline who deadline cancel)
              s))))))

  (define (bind! who s sa)
    (let-values ([(n errno) (with-locked ([base sa]) (c-bind (socket-fd s) base (bytevector-length sa)))])
      (when (fx< n 0) (system-error who errno (list (address-host sa) (address-port sa))))))

  (define (bind who host port seconds cancel finish)
    (check-endpoint who host port 0)
    (try-addresses who host port (make-deadline who seconds cancel) cancel
      (lambda (s sa)
        (set-int-option! who s so-reuseaddr 1)
        (bind! who s sa)
        (finish s))))

  (define tcp-bind
    (case-lambda
      [(host port) (tcp-bind host port #f)]
      [(host port seconds) (tcp-bind host port seconds #f)]
      [(host port seconds cancel) (bind 'tcp-bind host port seconds cancel (lambda (s) (void)))]))

  (define tcp-listen
    (case-lambda
      [(host port) (tcp-listen host port #f)]
      [(host port seconds) (tcp-listen host port seconds #f)]
      [(host port seconds cancel) (bind 'tcp-listen host port seconds cancel socket-listen!)]))

  ;; Writability also reports refused connections. SO_ERROR distinguishes
  ;; them, and getpeername rules out a spurious readiness notification.
  (define (connect! who s sa deadline cancel)
    (define (pending? errno) (or (fx= errno einprogress) (fx= errno ealready) (fx= errno eintr)))
    (define (fail errno) (system-error who errno (list (address-host sa) (address-port sa))))
    (define (wait)
      (unless (wait-ready who s pollout deadline cancel) (fail etimedout))
      (check-deadline who deadline cancel)
      (let ([errno (int-option who (socket-fd s) so-error)])
        (cond
          [(pending? errno) (wait)]
          [(fx= errno eisconn) (void)]
          [(not (fxzero? errno)) (fail errno)]
          [else
           (let-values ([(n errno) (c-getpeername (socket-fd s) (make-bytevector address-size)
                                                 (make-length-cell address-size))])
             (when (fx< n 0) (if (fx= errno enotconn) (wait) (fail errno))))])))
    (set-blocking! who s #f)
    (let-values ([(n errno) (with-locked ([base sa]) (c-connect (socket-fd s) base (bytevector-length sa)))])
      (when (and (fx< n 0) (not (fx= errno eisconn)))
        (if (pending? errno) (wait) (fail errno))))
    (set-blocking! who s #t))

  (define (connect who host port local-host local-port seconds cancel)
    (check-endpoint who host port 1)
    (let* ([deadline (make-deadline who seconds cancel)]
           [locals (and local-host (resolve who local-host local-port deadline cancel))])
      (try-addresses who host port deadline cancel
        (lambda (s sa)
          (when locals
            (cond
              [(find (lambda (local) (fx= (address-family local) (socket-family s))) locals)
               => (lambda (local) (bind! who s local))]
              [else (system-error who eafnosupport (list local-host host))]))
          (connect! who s sa deadline cancel)))))

  (define tcp-connect
    (case-lambda
      [(host port) (tcp-connect host port #f)]
      [(host port seconds) (tcp-connect host port seconds #f)]
      [(host port seconds cancel) (connect 'tcp-connect host port #f #f seconds cancel)]))

  (define tcp-connect-from
    (case-lambda
      [(host port local-host local-port) (tcp-connect-from host port local-host local-port #f)]
      [(host port local-host local-port seconds) (tcp-connect-from host port local-host local-port seconds #f)]
      [(host port local-host local-port seconds cancel)
       (check-endpoint 'tcp-connect-from local-host local-port 0)
       (connect 'tcp-connect-from host port local-host local-port seconds cancel)])))
