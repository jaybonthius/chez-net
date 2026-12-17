(import (chezscheme) (net) (net unix))

(include "tests/progress.ss")

(define folder
  (let ([f (format "~a/chez-net-errors-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))])
    (mkdir f)
    f))

(define (in-folder name) (string-append folder "/" name))

(define-syntax raised
  (syntax-rules ()
    [(_ e) (guard (c [#t c]) e #f)]))

(test "connecting to a missing path raises does-not-exist with ENOENT, who, message and the path"
  (let ([c (raised (unix-connect (in-folder "missing")))])
    (check (i/o-file-does-not-exist-error? c))
    (check (socket-error? c))
    (check (i/o-error? c))
    (check-equal? 'enoent (socket-error-errno c))
    (check-equal? 'unix-socket-connect! (condition-who c))
    (check-equal? "No such file or directory" (condition-message c))
    (check-equal? (list (in-folder "missing")) (condition-irritants c))))

(test "connecting to a file that is not a socket is refused; binding over it finds it there"
  (let ([path (in-folder "plain.txt")])
    (call-with-output-file path (lambda (p) (put-string p "x")))
    (let ([c (raised (unix-connect path))])
      (check (i/o-filename-error? c))
      ;; Linux refuses the connection; macOS says the file is no socket.
      (check (memq (socket-error-errno c) '(econnrefused enotsock))))
    (check (i/o-file-already-exists-error? (raised (unix-listen path))))
    (check-equal? "x" (call-with-input-file path get-string-all))
    (delete-file path)))

(test "binding in a folder that does not exist raises does-not-exist"
  (check (i/o-file-does-not-exist-error? (raised (unix-listen (in-folder "no/such/folder"))))))

(test "addresses too long for the system raise ENAMETOOLONG naming the address, before any call"
  (let* ([limit (unix-socket-path-limit)]
         [long (in-folder (make-string (- (+ limit 1) (string-length folder)) #\a))]
         [c (raised (unix-listen long))])
    (check (memv limit '(103 107)))
    (check (> (bytevector-length (string->utf8 long)) limit))
    (check (i/o-filename-error? c))
    (check-equal? 'enametoolong (socket-error-errno c))
    (check-equal? long (i/o-error-filename c))
    (check (not (file-exists? long))))
  (let ([longest (in-folder (make-string (- (unix-socket-path-limit) (string-length folder) 1) #\b))])
    (check-equal? (unix-socket-path-limit) (bytevector-length (string->utf8 longest)))
    (socket-close! (unix-listen longest))
    (delete-file longest))
  (when (unix-socket-supported? (unix-socket-feature abstract-names))
    (let ([name (make-bytevector 108 0)])
      (bytevector-u8-set! name 107 (char->integer #\z))
      (socket-close! (unix-listen name))
      (check-equal? 'enametoolong (socket-error-errno (raised (unix-listen (make-bytevector 109 0))))))))

(test "a system without the abstract namespace refuses its names, and the empty address, as unsupported"
  (unless (unix-socket-supported? (unix-socket-feature abstract-names))
    (check-equal? 'eprotonosupport (socket-error-errno (raised (unix-listen (bytevector 0 1 2)))))
    (let ([s (make-unix-socket (unix-socket-type datagram))])
      (check-equal? 'eprotonosupport (socket-error-errno (raised (unix-socket-bind! s ""))))
      (socket-close! s)))
  (unless (unix-socket-supported? (unix-socket-feature seqpacket))
    (check-equal? 'eprotonosupport (socket-error-errno (raised (make-unix-socket (unix-socket-type seqpacket))))))
  (unless (unix-socket-supported? (unix-socket-feature credentials-passing))
    (let ([s (make-unix-socket (unix-socket-type datagram))])
      (check-equal? 'enoprotoopt (socket-error-errno (raised (unix-socket-pass-credentials-set! s #t))))
      (socket-close! s)))
  (check-raises assertion-violation? (unix-socket-supported? 'seqpacket-ish)))

(test "a bad address, type, size, backlog or descriptor is an assertion violation naming the procedure"
  (check-raises assertion-violation? (unix-connect ""))
  (check-raises assertion-violation? (unix-connect (bytevector)))
  (check-raises assertion-violation? (unix-connect "a\x0;b"))
  (check-raises assertion-violation? (unix-connect 'path))
  (check-raises assertion-violation? (make-unix-socket 'raw))
  (check-raises assertion-violation? (unix-socket-pair 'stream-ish))
  (check-raises assertion-violation? (descriptor->unix-socket -1))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (check-raises assertion-violation? (socket-receive a 0))
    (check-raises assertion-violation? (unix-socket-receive-from a 'ten))
    (check-raises assertion-violation? (unix-socket-receive-message a -1))
    (check-raises assertion-violation? (socket-send a "text"))
    (check-raises assertion-violation? (socket-wait-input a -1))
    (check-raises assertion-violation? (socket-wait-output a +inf.0))
    (check-raises assertion-violation? (socket-listen! a -1))
    (check-raises assertion-violation? (socket-input-port a 'blocky))
    (check-raises assertion-violation? (socket-output-port a (buffer-mode block) 'utf-8))
    (check-equal? 'socket-input-port (condition-who (raised (socket-input-port a 'blocky))))
    (check-equal? 'socket-send (condition-who (raised (socket-send a "text"))))
    (socket-close! a)
    (socket-close! b)))

(test "a closed socket refuses every use with an assertion violation; closing again does nothing"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-close! a)
    (socket-close! a)
    (check (string=? "#<unix-socket stream closed>" (format "~a" a)))
    (for-each
      (lambda (use) (check-raises assertion-violation? (use a)))
      (list (lambda (s) (socket-send s (bytevector 1)))
            (lambda (s) (socket-receive s 1))
            socket-accept socket-input-port socket-output-port socket-shutdown!
            unix-socket-address unix-socket-peer-credentials socket-descriptor
            (lambda (s) (socket-wait-input s 0))
            (lambda (s) (socket-wait-output s 0))
            (lambda (s) (unix-socket-receive-message s 1))
            (lambda (s) (unix-socket-send-message s (bytevector 1) '()))
            socket-send-buffer-size socket-receive-buffer-size unix-socket-pass-credentials?
            (lambda (s) (unix-socket-bind! s (in-folder "x")))))
    (check-raises assertion-violation? (socket-close! 'socket))
    (socket-close! b)))

(test "the system's refusals raise &socket-error with the error's name"
  (let ([d (make-unix-socket (unix-socket-type datagram))])
    (check-equal? 'eopnotsupp (socket-error-errno (raised (socket-listen! d))))
    (check-equal? 'eopnotsupp (socket-error-errno (raised (socket-accept d))))
    (socket-close! d))
  (let ([s (make-unix-socket (unix-socket-type stream))])
    (check-equal? 'einval (socket-error-errno (raised (socket-accept s))))
    (check-equal? 'enotconn (socket-error-errno (raised (socket-send s (bytevector 1)))))
    (check-equal? 'enotconn (socket-error-errno (raised (unix-socket-peer-address s))))
    (socket-close! s)))

(test "descriptor->unix-socket refuses a descriptor that is not a socket; socket-descriptor gives the socket's own"
  (let ([p (open-file-output-port (in-folder "file") (file-options no-fail))])
    (check-equal? 'enotsock
      (socket-error-errno (raised (descriptor->unix-socket (port-file-descriptor p)))))
    (close-port p)
    (delete-file (in-folder "file")))
  (let ([s (make-unix-socket (unix-socket-type datagram))])
    (check (fixnum? (socket-descriptor s)))
    (check (string=? (format "#<unix-socket datagram ~a>" (socket-descriptor s)) (format "~a" s)))
    (socket-close! s)))

(test "unix-socket-type checks its name when expanded and gives the symbol"
  (check-equal? 'seqpacket (unix-socket-type seqpacket))
  (check (unix-socket? (let ([s (make-unix-socket 'stream)]) (socket-close! s) s)))
  (check (not (unix-socket? 3))))

(delete-directory folder)
