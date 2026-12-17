(import (chezscheme) (net) (net unix))

(include "tests/progress.ss")

(include "build/net/layout.ss")

(define folder
  (let ([f (format "~a/chez-net-messages-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))])
    (mkdir f)
    f))

(define (in-folder name) (string-append folder "/" name))

(define-syntax test-with
  (syntax-rules ()
    [(_ (feature ...) name body ...)
     (if (for-all unix-socket-supported? (list (unix-socket-feature feature) ...))
         (test name body ...)
         (printf "skipped, this system has no ~{~a~^ or ~}: ~a\n" '(feature ...) name))]))

(define-syntax errno-raised
  (syntax-rules ()
    [(_ e) (guard (c [(socket-error? c) (socket-error-errno c)]) e #f)]))

(define (bound-datagram-socket name)
  (let ([s (make-unix-socket (unix-socket-type datagram))])
    (unix-socket-bind! s (in-folder name))
    s))

(test "datagrams: each send is one message, received whole with its sender's path"
  (let ([a (bound-datagram-socket "a")] [b (bound-datagram-socket "b")])
    (unix-socket-send-to a (string->utf8 "one") (in-folder "b"))
    (unix-socket-send-to a (string->utf8 "two") (in-folder "b"))
    (let-values ([(data sender) (unix-socket-receive-from b 100)])
      (check-equal? (string->utf8 "one") data)
      (check-equal? (in-folder "a") sender))
    (check-equal? (string->utf8 "two") (socket-receive b 100))
    (socket-close! a)
    (socket-close! b)
    (delete-file (in-folder "a"))
    (delete-file (in-folder "b"))))

(test "a datagram longer than the size asked for loses its tail; an empty datagram is an empty bytevector"
  (let ([a (bound-datagram-socket "c")] [b (bound-datagram-socket "d")])
    (unix-socket-send-to a (string->utf8 "abcdef") (in-folder "d"))
    (check-equal? (string->utf8 "abc") (socket-receive b 3))
    (unix-socket-send-to a (bytevector) (in-folder "d"))
    (check-equal? (bytevector) (socket-receive b 3))
    (check-equal? #f (socket-wait-input b 0))
    (socket-close! a)
    (socket-close! b)
    (delete-file (in-folder "c"))
    (delete-file (in-folder "d"))))

(test "a connected datagram socket sends without an address; an unbound sender is received as #f"
  (let ([b (bound-datagram-socket "e")] [a (make-unix-socket (unix-socket-type datagram))])
    (unix-socket-connect! a (in-folder "e"))
    (socket-send a (bytevector 5))
    (let-values ([(data sender) (unix-socket-receive-from b 10)])
      (check-equal? (bytevector 5) data)
      (check-equal? #f sender))
    (check-equal? (in-folder "e") (unix-socket-peer-address a))
    (socket-close! a)
    (socket-close! b)
    (delete-file (in-folder "e"))))

(test "sending a datagram to a path with no socket raises does-not-exist naming the path"
  (let ([a (make-unix-socket (unix-socket-type datagram))])
    (let ([c (guard (c [#t c]) (unix-socket-send-to a (bytevector 1) (in-folder "nobody")))])
      (check (i/o-file-does-not-exist-error? c))
      (check-equal? (in-folder "nobody") (i/o-error-filename c))
      (check-equal? 'enoent (socket-error-errno c)))
    ;; Linux says the socket is not connected; macOS that it has no address
    ;; to send to.
    (check (memq (errno-raised (socket-send a (bytevector 1))) '(enotconn edestaddrreq)))
    (socket-close! a)))

(test "a datagram pair keeps message boundaries in both directions"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    (socket-send a (bytevector 1 2))
    (socket-send a (bytevector 3))
    (socket-send b (bytevector 4))
    (check-equal? (bytevector 1 2) (socket-receive b 10))
    (check-equal? (bytevector 3) (socket-receive b 10))
    (check-equal? (bytevector 4) (socket-receive a 10))
    (socket-close! a)
    (socket-close! b)))

(test-with (seqpacket) "seqpacket: a listener accepts connections that keep message boundaries and end with end of file"
  (let* ([path (in-folder "packets")] [server (make-unix-socket (unix-socket-type seqpacket))])
    (unix-socket-bind! server path)
    (socket-listen! server)
    (let ([client (make-unix-socket (unix-socket-type seqpacket))])
      (unix-socket-connect! client path)
      (let ([served (socket-accept server)])
        (socket-send client (bytevector 1 2 3))
        (socket-send client (bytevector 4))
        (check-equal? (bytevector 1 2 3) (socket-receive served 10))
        (check-equal? (bytevector 4) (socket-receive served 10))
        (socket-close! client)
        (check (eof-object? (socket-receive served 10)))
        (socket-close! served)))
    (socket-close! server)
    (delete-file path)))

(define (read-file path) (call-with-input-file path get-string-all))

(load-shared-object #f)
(define fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
(define (close-on-exec? fd) (fxlogtest fd-cloexec (fcntl fd f-getfd 0)))

(define (receive-message s size)
  (let ([m (unix-socket-receive-message s size)])
    (values (unix-message-data m) (unix-message-descriptors m))))

(test "descriptors pass over a stream pair with their bytes; the received copies are close-on-exec"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let* ([path (in-folder "passed.txt")]
           [file (open-file-output-port path (file-options no-fail) (buffer-mode none))]
           [other (open-file-output-port (in-folder "other.txt") (file-options no-fail) (buffer-mode none))])
      (unix-socket-send-message a (string->utf8 "files")
        (list (port-file-descriptor file) (port-file-descriptor other)))
      (close-port file)
      (close-port other)
      (let ([m (unix-socket-receive-message b 100)])
        (check-equal? (string->utf8 "files") (unix-message-data m))
        (check-equal? #f (unix-message-sender m))
        (check-equal? #f (unix-message-credentials m))
        (check-equal? #f (unix-message-truncated? m))
        (let ([fds (unix-message-descriptors m)])
          (check-equal? 2 (length fds))
          (check (for-all close-on-exec? fds))
          (let ([out (open-fd-output-port (car fds) (buffer-mode block) (native-transcoder))])
            (put-string out "written through a passed descriptor")
            (close-port out))
          (close-port (open-fd-output-port (cadr fds)))))
      (check-equal? "written through a passed descriptor" (read-file path))
      (delete-file path)
      (delete-file (in-folder "other.txt")))
    (unix-socket-send-message a (bytevector 1) '())
    (let-values ([(data fds) (receive-message b 10)])
      (check-equal? (bytevector 1) data)
      (check-equal? '() fds))
    (socket-close! a)
    (let-values ([(data fds) (receive-message b 10)])
      (check (eof-object? data))
      (check-equal? '() fds))
    (socket-close! b)))

(test "a socket passed as a descriptor is adopted with descriptor->unix-socket and keeps its type"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))]
               [(x y) (unix-socket-pair (unix-socket-type datagram))])
    (unix-socket-send-message a (bytevector 0) (list (socket-descriptor x)))
    (socket-close! x)
    (let-values ([(data fds) (receive-message b 1)])
      (let ([adopted (descriptor->unix-socket (car fds))])
        (socket-send adopted (bytevector 1 2))
        (socket-send adopted (bytevector 3))
        (check-equal? (bytevector 1 2) (socket-receive y 10))
        (check-equal? (bytevector 3) (socket-receive y 10))
        (check (string=? "#<unix-socket datagram" (substring (format "~a" adopted) 0 22)))
        (socket-close! adopted)))
    (for-each socket-close! (list a b y))))

(test "an adopted descriptor becomes close-on-exec, as every descriptor the library makes"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([plain ((foreign-procedure "dup" (int) int) (socket-descriptor a))])
      (check (not (close-on-exec? plain)))
      (let ([adopted (descriptor->unix-socket plain)])
        (check (close-on-exec? (socket-descriptor adopted)))
        (socket-close! adopted)))
    (socket-close! a)
    (socket-close! b)))

(test "descriptor passing preserves size errors on oversized datagrams"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    (socket-send-buffer-size-set! a 8192)
    (check-equal? 'emsgsize
      (errno-raised (unix-socket-send-message a (make-bytevector 65536 1) (list (socket-descriptor b)))))
    (check (not (socket-wait-input b 0)))
    (for-each socket-close! (list a b))))

(define (with-stream-pair proc)
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (dynamic-wind void (lambda () (proc a b))
      (lambda () (socket-close! a) (socket-close! b)))))

(define (with-message-writer s payload fd proc)
  (with-stream-pair
    (lambda (notify observer)
      (let ([writer #f] [failure #f])
        (define (finish)
          (thread-join writer)
          (set! writer #f)
          (when failure (raise failure)))
        (dynamic-wind
          void
          (lambda ()
            (set! writer
              (fork-thread
                (lambda ()
                  (socket-send notify #vu8(1))
                  (guard (c [#t (set! failure c) (socket-close! s)])
                    (unix-socket-send-message s payload (list fd))
                    (socket-shutdown-output! s))
                  (socket-close! notify))))
            (check-equal? #vu8(1) (socket-receive observer 1 1))
            (proc finish (lambda (seconds) (socket-wait-input observer seconds))))
          (lambda ()
            (when writer
              (socket-close! s)
              (thread-join writer)
              (set! writer #f))))))))

(define close-fd (foreign-procedure "close" (int) int))

(define (check-transfer queued payload a b x y check-writer)
  (let ([fds '()])
    (dynamic-wind
      void
      (lambda ()
        (with-message-writer a payload (socket-descriptor x)
          (lambda (finish done?)
            (check-writer done?)
            (let loop ([left queued])
              (when (positive? left)
                (let ([part (socket-receive b left 2)])
                  (check-equal? (make-bytevector (bytevector-length part) 11) part)
                  (loop (- left (bytevector-length part))))))
            (let loop ([n 0])
              (let-values ([(part more) (receive-message b 16384)])
                (set! fds (append more fds))
                (cond
                  [(eof-object? part)
                   (finish)
                   (check-equal? (bytevector-length payload) n)
                   (check-equal? 1 (length fds))]
                  [else
                   (check-equal? (make-bytevector (bytevector-length part) 12) part)
                   (loop (+ n (bytevector-length part)))])))))
        (let ([adopted (descriptor->unix-socket (car fds))])
          (set! fds (cdr fds))
          (dynamic-wind void
            (lambda ()
              (socket-send adopted #vu8(13))
              (check-equal? #vu8(13) (socket-receive y 1 1)))
            (lambda () (socket-close! adopted)))))
      (lambda () (for-each close-fd fds) (set! fds '())))))

(define (fill-stream a)
  (define send (foreign-procedure __errno "send" (int u8* size_t int) ssize_t))
  (let ([fd (socket-descriptor a)] [prefix (make-bytevector 8192 11)])
    (assert (fxlogtest o-nonblock (fcntl fd f-getfl 0)))
    (let fill ([n 0])
      (let-values ([(sent errno) (send fd prefix (bytevector-length prefix) msg-nosignal)])
        (cond
          [(fx> sent 0) (fill (fx+ n sent))]
          [(memv errno (list eagain ewouldblock)) n]
          [else (error 'send "could not fill stream" errno)])))))

(test "backpressure delivers one descriptor, one payload and no repeated control message"
  (with-stream-pair
    (lambda (a b)
      (with-stream-pair
        (lambda (x y)
          (socket-send-buffer-size-set! a 8192)
          (let ([queued (fill-stream a)])
            (check (not (socket-wait-output a 0)))
            (check-transfer queued (make-bytevector 1048576 12) a b x y
              (lambda (done?) (check (not (done? 0.02)))))))))))

(define (write-threshold s)
  (import (only (net private) int-option))
  (int-option 'getsockopt (socket-descriptor s) so-sndlowat))

(test "a descriptor fits the sender even when the peer receive buffer is smaller than the control message"
  (with-stream-pair
    (lambda (a b)
      (with-stream-pair
        (lambda (x y)
          (socket-send-buffer-size-set! a 8)
          (socket-send-buffer-size-set! a 8192)
          (socket-receive-buffer-size-set! b 8)
          (let ([threshold (write-threshold a)])
            (when stream-control-full-errno
              (check-equal? 8 threshold)
              (check-equal? 8 (socket-receive-buffer-size b)))
            (check-transfer 0 #vu8(12) a b x y
              (lambda (done?)
                (unless (done? 1) (error 'sendmsg "waited for space on an empty stream"))))
            (check-equal? threshold (write-threshold a))))))))

(test "disconnect after filling a stream reports EPIPE rather than a control size error"
  (with-stream-pair
    (lambda (a b)
      (socket-send-buffer-size-set! a 8)
      (socket-send-buffer-size-set! a 8192)
      (fill-stream a)
      (socket-close! b)
      (let ([threshold (write-threshold a)])
        (check-equal? 'epipe (errno-raised (unix-socket-send-message a #vu8(1) (list (socket-descriptor a)))))
        (check-equal? threshold (write-threshold a))))))

(test "closing a full stream wakes a pending descriptor send"
  (with-stream-pair
    (lambda (a b)
      (socket-send-buffer-size-set! a 8)
      (socket-send-buffer-size-set! a 8192)
      (fill-stream a)
      (let ([threshold (write-threshold a)]
            [copy (descriptor->unix-socket (fcntl (socket-descriptor a) f-dupfd-cloexec 0))])
        (dynamic-wind
          void
          (lambda ()
            (with-message-writer a #vu8(1) (socket-descriptor b)
              (lambda (finish done?)
                (check (not (done? 0.02)))
                (socket-close! a)
                (check (done? 1))
                (check-equal? 'ecanceled (errno-raised (finish)))))
            (check-equal? threshold (write-threshold copy)))
          (lambda () (socket-close! copy)))))))

;; Linux raises small send buffers to a minimum larger than a rights message.
(when (memq (machine-type) '(ta6osx tarm64osx))
  (let ([rights-size (fx+ cmsg-data-offset 4)])
    (test "a Unix stream control message needs room for at least one payload byte"
      (for-each
        (lambda (capacity)
          (with-stream-pair
            (lambda (a b)
              (socket-send-buffer-size-set! a capacity)
              (check-equal? 'emsgsize
                (errno-raised (unix-socket-send-message a #vu8(1) (list (socket-descriptor b)))))
              (check (not (socket-wait-input b 0))))))
        (list 8 rights-size)))
    (test "a resized writable stream may still lack room for control plus one byte"
      (for-each
        (lambda (room)
          (with-stream-pair
            (lambda (a b)
              (with-stream-pair
                (lambda (x y)
                  (socket-send-buffer-size-set! a 8)
                  (socket-send-buffer-size-set! a 8192)
                  (socket-receive-buffer-size-set! b 16384)
                  (let ([queued (fx- 8192 room)] [threshold (write-threshold a)])
                    (socket-send a (make-bytevector queued 11) 1)
                    (check (socket-wait-output a 0))
                    (check-transfer queued #vu8(12) a b x y
                      (lambda (done?)
                        (if (fx> room rights-size)
                            (check (done? 1))
                            (check (not (done? 0.02))))))
                    (check-equal? threshold (write-threshold a))))))))
        (list 8 rights-size (fx+ rights-size 1))))))

(test "descriptors sent with a megabyte on a stream arrive with its first bytes; the rest follows"
  (with-stream-pair
    (lambda (a b)
      (let* ([path (in-folder "big.txt")] [size (* 1024 1024)] [data (make-bytevector size 42)]
             [file (open-file-output-port path (file-options no-fail))] [fds '()])
        (dynamic-wind
          void
          (lambda ()
            (with-message-writer a data (port-file-descriptor file)
              (lambda (finish done?)
                (let-values ([(first descriptors) (receive-message b size)])
                  (set! fds descriptors)
                  (when (eof-object? first) (finish))
                  (let loop ([total (bytevector-length first)])
                    (let ([piece (socket-receive b 65536)])
                      (if (eof-object? piece)
                          (begin (finish) (check-equal? size total))
                          (loop (+ total (bytevector-length piece))))))
                  (check-equal? 1 (length fds))))))
          (lambda ()
            (for-each close-fd fds)
            (set! fds '())
            (close-port file)
            (delete-file path #f)))))))

(test "a datagram may carry descriptors with no bytes; a stream may not"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    (let ([file (open-file-output-port (in-folder "empty.txt") (file-options no-fail))])
      (unix-socket-send-message a (bytevector) (list (port-file-descriptor file)))
      (let-values ([(data fds) (receive-message b 10)])
        (check-equal? (bytevector) data)
        (check-equal? 1 (length fds))
        (close-port (open-fd-output-port (car fds))))
      (close-port file)
      (delete-file (in-folder "empty.txt")))
    (socket-close! a)
    (socket-close! b))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (check-raises assertion-violation? (unix-socket-send-message a (bytevector) (list 0)))
    (check-raises assertion-violation? (unix-socket-send-message a (bytevector 1) (list -1)))
    (check-raises assertion-violation? (unix-socket-send-message a (bytevector 1) (iota 254)))
    (check-raises assertion-violation? (unix-socket-send-message a (bytevector 1) '() ""))
    (check-equal? 'ebadf (errno-raised (unix-socket-send-message a (bytevector 1) (list 9999))))
    (socket-close! a)
    (socket-close! b)))

(test "a message sent to an address reaches that datagram socket with descriptors and the sender's path"
  (let ([a (bound-datagram-socket "message-a")] [b (bound-datagram-socket "message-b")]
        [file (open-file-output-port (in-folder "addressed.txt") (file-options no-fail))])
    (unix-socket-send-message a (bytevector 1 2) (list (port-file-descriptor file)) (in-folder "message-b"))
    (let ([m (unix-socket-receive-message b 10)])
      (check-equal? (bytevector 1 2) (unix-message-data m))
      (check-equal? (in-folder "message-a") (unix-message-sender m))
      (check-equal? 1 (length (unix-message-descriptors m)))
      (close-port (open-fd-output-port (car (unix-message-descriptors m)))))
    (check (i/o-file-does-not-exist-error?
             (guard (c [#t c]) (unix-socket-send-message a (bytevector 1) '() (in-folder "nobody")))))
    (close-port file)
    (for-each socket-close! (list a b))
    (for-each (lambda (name) (delete-file (in-folder name))) '("message-a" "message-b" "addressed.txt"))))

(test "unix-socket-receive-message reports a datagram cut short to the size asked for"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    (socket-send a (make-bytevector 100 7))
    (let ([m (unix-socket-receive-message b 10)])
      (check-equal? (make-bytevector 10 7) (unix-message-data m))
      (check-equal? #t (unix-message-truncated? m)))
    (socket-send a (make-bytevector 10 7))
    (check-equal? #f (unix-message-truncated? (unix-socket-receive-message b 10)))
    (socket-close! a)
    (socket-close! b)))

(define getuid (foreign-procedure "getuid" () unsigned-32))
(define getgid (foreign-procedure "getgid" () unsigned-32))

(define (credentials->list c)
  (list (unix-credentials-pid c) (unix-credentials-uid c) (unix-credentials-gid c)))

(test-with (credentials-passing) "a datagram socket that passes credentials learns each sender's process, user and group"
  (let ([b (bound-datagram-socket "passcred")] [a (make-unix-socket (unix-socket-type datagram))])
    (check-equal? #f (unix-socket-pass-credentials? b))
    (unix-socket-pass-credentials-set! b #t)
    (check-equal? #t (unix-socket-pass-credentials? b))
    (unix-socket-send-to a (bytevector 3) (in-folder "passcred"))
    (let ([m (unix-socket-receive-message b 10)])
      (check-equal? (bytevector 3) (unix-message-data m))
      (check-equal? (list (get-process-id) (getuid) (getgid)) (credentials->list (unix-message-credentials m))))
    (unix-socket-pass-credentials-set! b #f)
    (unix-socket-send-to a (bytevector 4) (in-folder "passcred"))
    (check-equal? #f (unix-message-credentials (unix-socket-receive-message b 10)))
    (check-raises assertion-violation? (unix-socket-pass-credentials-set! b 1))
    (socket-close! a)
    (socket-close! b)
    (delete-file (in-folder "passcred"))))

(test "peer credentials: a datagram pair answers where the system gives it any, else raises ENOTCONN; a connected datagram socket has none"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    ;; macOS gives a datagram socket no peer credentials.
    (check (member (guard (c [(socket-error? c) (socket-error-errno c)])
                     (credentials->list (unix-socket-peer-credentials a)))
                   (list (list (get-process-id) (getuid) (getgid)) 'enotconn)))
    (socket-close! a)
    (socket-close! b))
  (let ([b (bound-datagram-socket "creds")] [a (make-unix-socket (unix-socket-type datagram))])
    (unix-socket-connect! a (in-folder "creds"))
    (check-equal? 'enotconn (errno-raised (unix-socket-peer-credentials a)))
    (socket-close! a)
    (socket-close! b)
    (delete-file (in-folder "creds"))))

(test-with (abstract-names) "an empty address binds a datagram socket to an unused abstract name, to which replies come"
  (let ([client (make-unix-socket (unix-socket-type datagram))] [server (bound-datagram-socket "replies")])
    (unix-socket-bind! client "")
    (let ([name (unix-socket-address client)])
      (check (bytevector? name))
      (check-equal? 0 (bytevector-u8-ref name 0))
      (check (> (bytevector-length name) 1))
      (unix-socket-send-to client (bytevector 1) (in-folder "replies"))
      (let-values ([(data sender) (unix-socket-receive-from server 10)])
        (check-equal? name sender)
        (unix-socket-send-to server (bytevector 2) sender))
      (check-equal? (bytevector 2) (socket-receive client 10)))
    (let ([other (make-unix-socket (unix-socket-type datagram))])
      (unix-socket-bind! other (bytevector))
      (check (not (equal? (unix-socket-address client) (unix-socket-address other))))
      (socket-close! other))
    (check-raises assertion-violation? (unix-connect ""))
    (check-raises assertion-violation? (unix-socket-send-to client (bytevector 1) ""))
    (socket-close! client)
    (socket-close! server)
    (delete-file (in-folder "replies"))))

(test "buffer sizes: at least the size set, which Linux doubles; a datagram larger than the default send buffer needs a larger one"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    (let ([big (make-bytevector 300000 1)])
      (check-equal? 'emsgsize (errno-raised (socket-send a big)))
      (socket-send-buffer-size-set! a 400000)
      (check (>= (socket-send-buffer-size a) 400000))
      (socket-receive-buffer-size-set! b 400000)
      (check (>= (socket-receive-buffer-size b) 400000))
      (socket-send a big)
      (check-equal? big (socket-receive b 400000)))
    (socket-send-buffer-size-set! a 8192)
    (check (memv (socket-send-buffer-size a) '(8192 16384)))
    (check-raises assertion-violation? (socket-send-buffer-size-set! a 0))
    (check-raises assertion-violation? (socket-receive-buffer-size-set! a #x40000000))
    (socket-close! a)
    (socket-close! b)))

(test-with (credentials-passing) "end of file on a stream socket that passes credentials is the end-of-file object, with no credentials"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (unix-socket-pass-credentials-set! b #t)
    (socket-send a (bytevector 5))
    (socket-close! a)
    (let ([m (unix-socket-receive-message b 10)])
      (check-equal? (bytevector 5) (unix-message-data m))
      (check-equal? (list (get-process-id) (getuid) (getgid)) (credentials->list (unix-message-credentials m))))
    (let ([m (unix-socket-receive-message b 10)])
      (check (eof-object? (unix-message-data m)))
      (check-equal? #f (unix-message-credentials m)))
    (socket-close! b)))

(test-with (seqpacket credentials-passing) "a seqpacket socket that passes credentials tells an empty message from end of file"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type seqpacket))])
    (unix-socket-pass-credentials-set! b #t)
    (socket-send a (bytevector))
    (socket-close! a)
    (let ([m (unix-socket-receive-message b 10)])
      (check-equal? (bytevector) (unix-message-data m))
      (check-equal? (get-process-id) (unix-credentials-pid (unix-message-credentials m))))
    (let ([m (unix-socket-receive-message b 10)])
      (check (eof-object? (unix-message-data m)))
      (check-equal? #f (unix-message-credentials m)))
    (socket-close! b)))

(define pthread-self (foreign-procedure "pthread_self" () unsigned-long))
(define pthread-kill (foreign-procedure "pthread_kill" (unsigned-long int) int))
(define (open-descriptor-count) (length (directory-list "/dev/fd")))

;; The README's remedy for the window in which an escaping handler can lose
;; received descriptors: receive inside the caller's own section.
(test "a receive inside the caller's with-interrupts-disabled keeps every descriptor when a handler escapes"
  (register-signal-handler sigusr2 (lambda (signal) (raise 'stop)))
  (let ([main (pthread-self)] [before (open-descriptor-count)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 20))
      (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
        (let* ([file (open-file-output-port (in-folder "kept.txt") (file-options no-fail))]
               [received #f]
               [sender (fork-thread
                         (lambda ()
                           (socket-receive a 1)
                           (pthread-kill main sigusr2)
                           (unix-socket-send-message a (bytevector 1) (list (port-file-descriptor file)))))])
          (check-equal? 'stop
            (guard (c [(eq? c 'stop) c])
              (with-interrupts-disabled
                (socket-send b #vu8(0))
                (set! received (unix-socket-receive-message b 10)))
              ;; Chez handles a pending signal at a procedure call boundary.
              (let wait () (wait))))
          (thread-join sender)
          (check (unix-message? received))
          (for-each (lambda (fd) (close-port (open-fd-output-port fd))) (unix-message-descriptors received))
          (close-port file))
        (socket-close! a)
        (socket-close! b)))
    (delete-file (in-folder "kept.txt"))
    (check-equal? before (open-descriptor-count))))

(delete-directory folder)
