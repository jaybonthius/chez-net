(import (chezscheme) (net) (net unix))

(include "tests/progress.ss")

(include "build/net/layout.ss")

(define folder
  (let ([f (format "~a/chez-net-stream-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))])
    (mkdir f)
    f))

(define (in-folder name) (string-append folder "/" name))

(define-syntax test-with
  (syntax-rules ()
    [(_ (feature ...) name body ...)
     (if (for-all unix-socket-supported? (list (unix-socket-feature feature) ...))
         (test name body ...)
         (printf "skipped, this system has no ~{~a~^ or ~}: ~a\n" '(feature ...) name))]))

(define text (make-transcoder (utf-8-codec) (eol-style lf)))

(define (text-ports s)
  (values (socket-input-port s (buffer-mode block) text)
          (socket-output-port s (buffer-mode block) text)))

(define (say! out line) (put-string out line) (newline out) (flush-output-port out))

(define (bytevector-append . parts)
  (let ([whole (make-bytevector (fold-left + 0 (map bytevector-length parts)))])
    (fold-left (lambda (at part)
                 (bytevector-copy! part 0 whole at (bytevector-length part))
                 (+ at (bytevector-length part)))
               0 parts)
    whole))

(define (errno-of c) (and (socket-error? c) (socket-error-errno c)))

(define-syntax errno-raised
  (syntax-rules ()
    [(_ e) (guard (c [(socket-error? c) (socket-error-errno c)]) e #f)]))

(define (elapsed thunk)
  (let ([start (current-time 'time-monotonic)])
    (thunk)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (+ (time-second d) (/ (time-nanosecond d) 1e9)))))

(define (start-operation start wait)
  (let ([mutex (make-mutex)] [ready (make-condition)] [started? #f])
    (with-mutex mutex
      (let ([thread (fork-thread
                      (lambda ()
                        (with-mutex mutex
                          (start)
                          (set! started? #t)
                          (condition-signal ready))
                        (wait)))])
        (let await ()
          (unless started? (condition-wait ready mutex) (await)))
        thread))))

(test "unix-listen and unix-connect: lines go both ways through textual ports"
  (let* ([path (in-folder "echo")] [server (unix-listen path)] [client (unix-connect path)]
         [served (socket-accept server)])
    (let-values ([(client-in client-out) (text-ports client)] [(served-in served-out) (text-ports served)])
      (say! client-out "hello")
      (check-equal? "hello" (get-line served-in))
      (say! served-out "héllo back")
      (check-equal? "héllo back" (get-line client-in))
      (for-each close-port (list client-in client-out served-in served-out)))
    (for-each socket-close! (list client served server))
    (delete-file path)))

(test "unix-socket-address names the listener's and the accepted socket's path; the client is unnamed"
  (let* ([path (in-folder "names")] [server (unix-listen path)] [client (unix-connect path)]
         [served (socket-accept server)])
    (check-equal? path (unix-socket-address server))
    (check-equal? path (unix-socket-address served))
    (check-equal? #f (unix-socket-address client))
    (check-equal? path (unix-socket-peer-address client))
    (check-equal? #f (unix-socket-peer-address served))
    (check-equal? 'enotconn (errno-raised (unix-socket-peer-address server)))
    (for-each socket-close! (list client served server))
    (delete-file path)))

(define getuid (begin (load-shared-object #f) (foreign-procedure "getuid" () unsigned-32)))
(define getgid (foreign-procedure "getgid" () unsigned-32))

(define (credentials->list c)
  (list (unix-credentials-pid c) (unix-credentials-uid c) (unix-credentials-gid c)))

(test "peer credentials give this process's id, user and group at both ends of a connection and of a pair; a listener has no peer"
  (let* ([path (in-folder "credentials")] [server (unix-listen path)] [client (unix-connect path)]
         [served (socket-accept server)])
    (check-equal? (list (get-process-id) (getuid) (getgid))
      (credentials->list (unix-socket-peer-credentials served)))
    (check-equal? (list (get-process-id) (getuid) (getgid))
      (credentials->list (unix-socket-peer-credentials client)))
    (check-equal? 'enotconn (errno-raised (unix-socket-peer-credentials server)))
    (for-each socket-close! (list client served server))
    (delete-file path))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (check-equal? (list (get-process-id) (getuid) (getgid))
      (credentials->list (unix-socket-peer-credentials b)))
    (socket-close! a)
    (socket-close! b)))

(define fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
(define (close-on-exec? fd) (fxlogtest fd-cloexec (fcntl fd f-getfd 0)))

(define (check-broken-pipe s)
  (import (only (net private) int-option))
  ;; MSG_NOSIGNAL on send can hide a missing socket option on port writes.
  (when so-nosigpipe
    (check (not (zero? (int-option 'getsockopt (socket-descriptor s) so-nosigpipe)))))
  (let ([signal (foreign-procedure "signal" (int iptr) iptr)] [previous #f])
    (dynamic-wind
      (lambda ()
        (set! previous (signal sigpipe sig-default))
        (assert (not (= previous -1))))
      (lambda ()
        (check-equal? 'epipe (errno-raised (socket-send s #vu8(1) 1)))
        (let ([out (socket-output-port s (buffer-mode none))])
          (check-equal? 'epipe (errno-raised (put-u8 out 1)))
          (clear-output-port out)
          (close-port out)))
      (lambda () (check-equal? sig-default (signal sigpipe previous))))))

(test "a Unix client closes before accept"
  (let* ([path (in-folder "probe")] [server (unix-listen path)])
    (socket-close! (unix-connect path))
    (test "accept returns a close-on-exec socket with EOF and EPIPE without SIGPIPE"
      (let ([served (socket-accept server 1)])
        (dynamic-wind
          void
          (lambda ()
            (check (close-on-exec? (socket-descriptor served)))
            (check (eof-object? (socket-receive served 1 1)))
            (check-broken-pipe served))
          (lambda () (socket-close! served)))))
    (test "the same listener serves the next client"
      (let* ([client (unix-connect path)] [served (socket-accept server 1)])
        (socket-send client #vu8(2) 1)
        (check-equal? #vu8(2) (socket-receive served 1 1))
        (socket-send served #vu8(3) 1)
        (check-equal? #vu8(3) (socket-receive client 1 1))
        (for-each socket-close! (list served client))))
    (socket-close! server)
    (delete-file path)))

(test "a server thread accepts clients from eight threads and answers each on a thread of its own"
  (let* ([path (in-folder "many")] [server (unix-listen path)] [clients 8])
    (define (serve s)
      (let-values ([(in out) (text-ports s)])
        (say! out (string-upcase (get-line in)))
        (close-port in)
        (close-port out)
        (socket-close! s)))
    (define (ask n)
      (let ([s (unix-connect path)])
        (let-values ([(in out) (text-ports s)])
          (say! out (format "client ~a" n))
          (let ([answer (get-line in)])
            (close-port in)
            (close-port out)
            (socket-close! s)
            answer))))
    (let* ([acceptor (fork-thread
                       (lambda ()
                         (let loop ([n 0] [handlers '()])
                           (if (= n clients)
                               (for-each thread-join handlers)
                               (let ([s (socket-accept server)])
                                 (loop (+ n 1) (cons (fork-thread (lambda () (serve s))) handlers)))))))]
           [answers (make-vector clients #f)]
           [askers (map (lambda (n) (fork-thread (lambda () (vector-set! answers n (ask n)))))
                        (iota clients))])
      (for-each thread-join askers)
      (thread-join acceptor)
      (check-equal? (list->vector (map (lambda (n) (format "CLIENT ~a" n)) (iota clients))) answers))
    (socket-close! server)
    (delete-file path)))

(test "two threads talk over a pair: a hundred pings, each answered in order"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([ponger (fork-thread
                    (lambda ()
                      (let-values ([(in out) (text-ports b)])
                        (let loop ()
                          (let ([line (get-line in)])
                            (unless (eof-object? line)
                              (say! out (string-append "pong" (substring line 4 (string-length line))))
                              (loop))))
                        (close-port in)
                        (close-port out)
                        (socket-close! b))))])
      (let-values ([(in out) (text-ports a)])
        (check-equal? (map (lambda (n) (format "pong ~a" n)) (iota 100))
          (map (lambda (n) (say! out (format "ping ~a" n)) (get-line in)) (iota 100)))
        (close-port out)
        (socket-shutdown-output! a)
        (thread-join ponger)
        (check (eof-object? (get-line in)))
        (close-port in)))
    (socket-close! a)))

(test "a closed peer: reading gives end of file; sending raises EPIPE; a port's write raises an i/o error"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-close! b)
    (check (eof-object? (socket-receive a 10)))
    (let ([in (socket-input-port a)])
      (check (eof-object? (get-u8 in)))
      (close-port in))
    (check-equal? 'epipe (errno-raised (socket-send a (bytevector 1 2 3))))
    (let ([out (socket-output-port a)])
      (put-bytevector out (bytevector 1 2 3))
      (check-raises i/o-error? (flush-output-port out))
      (guard (c [(i/o-error? c) #t]) (close-port out)))
    (socket-close! a)))

(test "the socket and its ports each hold the connection: the peer sees the end only when all are closed"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([out (socket-output-port a)])
      (socket-close! a)
      (check-equal? #f (socket-wait-input b 0.05))
      (put-bytevector out (bytevector 7))
      (flush-output-port out)
      (check-equal? (bytevector 7) (socket-receive b 10))
      (close-port out)
      (check (eof-object? (socket-receive b 10))))
    (socket-close! b)))

(test "shutting down the output ends the peer's input while the peer can still answer"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-send a (string->utf8 "question"))
    (socket-shutdown-output! a)
    (let ([in (socket-input-port b)])
      (check-equal? (string->utf8 "question") (get-bytevector-all in))
      (close-port in))
    (socket-send b (string->utf8 "answer"))
    (check-equal? (string->utf8 "answer") (socket-receive a 100))
    (check-equal? 'epipe (errno-raised (socket-send a (bytevector 1))))
    (socket-close! a)
    (socket-close! b)))

(test "shutting down the input makes the socket's own reads end"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-shutdown-input! a)
    (check (eof-object? (socket-receive a 10)))
    (socket-send a (bytevector 1))
    (check-equal? (bytevector 1) (socket-receive b 10))
    (socket-close! a)
    (socket-close! b)))

(test "socket-shutdown! from another thread wakes a thread blocked in accept and one blocked in a port read"
  (let* ([path (in-folder "wake")] [server (unix-listen path)] [accept-result #f])
    (let ([acceptor (start-operation void
                      (lambda ()
                        (set! accept-result (errno-raised (socket-accept server)))))])
      (socket-shutdown! server)
      (thread-join acceptor)
      (check-equal? 'einval accept-result))
    (socket-close! server)
    (delete-file path))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let* ([read-result #f]
           [reader (start-operation void
                     (lambda ()
                       (let ([in (socket-input-port a)])
                         (set! read-result (get-u8 in))
                         (close-port in))))])
      (socket-shutdown! a)
      (thread-join reader)
      (check (eof-object? read-result)))
    (socket-close! a)
    (socket-close! b)))

(test "socket-shutdown! wakes a thread blocked in a send to a peer that reads nothing"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let* ([result #f]
           [sender (start-operation void
                     (lambda ()
                       (set! result (errno-raised (socket-send a (make-bytevector (* 8 1024 1024) 1))))))])
      (check (socket-wait-input b 2))
      (check-equal? #f result)
      (socket-shutdown! a)
      (thread-join sender)
      (check-equal? 'epipe result))
    (socket-close! a)
    (socket-close! b)))

(test "threads blocked in accept, a port read, a receive and a wait do not hold up a collection"
  (let* ([path (in-folder "collect")] [server (unix-listen path)])
    (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))]
                 [(x y) (unix-socket-pair (unix-socket-type datagram))])
      (let ([blocked (list (start-operation void (lambda () (errno-raised (socket-accept server))))
                           (start-operation void (lambda () (let ([in (socket-input-port a)]) (get-u8 in) (close-port in))))
                           (start-operation void (lambda () (socket-receive b 10)))
                           (start-operation void (lambda () (socket-wait-input x #f))))])
        (check (< (elapsed (lambda () (collect-rendezvous) (collect-rendezvous))) 0.5))
        (socket-shutdown! server)
        (socket-shutdown! a)
        (socket-shutdown! b)
        (socket-send y (bytevector 1))
        (for-each thread-join blocked))
      (for-each socket-close! (list a b x y)))
    (socket-close! server)
    (delete-file path)))

(test "socket-wait-input: #f after its time with nothing ready; #t for a client to accept and for bytes to read"
  (let* ([path (in-folder "wait")] [server (unix-listen path)])
    (check-equal? #f (socket-wait-input server 0.05))
    (let ([client (unix-connect path)])
      (check-equal? #t (socket-wait-input server #f))
      (let ([served (socket-accept server)])
        (check-equal? #f (socket-wait-input served 0))
        (socket-send client (bytevector 1))
        (check-equal? #t (socket-wait-input served 5))
        (socket-close! served))
      (socket-close! client))
    (socket-close! server)
    (delete-file path)))

(test "binary input may be buffered after the descriptor stops reporting readiness"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([in (socket-input-port a)])
      (check-raises i/o-error? (input-port-ready? in))
      (socket-send b #vu8(1 2))
      (check-equal? 1 (get-u8 in))
      (check (positive? (port-input-count in)))
      (check (not (socket-wait-input a 0)))
      (check-equal? 2 (get-u8 in))
      (socket-close! a)
      (socket-close! b)
      (check (eof-object? (get-u8 in)))
      (close-port in))))

(test "line and unbuffered text ports flush multibyte characters and close independently"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([line (socket-output-port a (buffer-mode line) text)]
          [direct (socket-output-port a (buffer-mode none) text)]
          [in (socket-input-port b (buffer-mode block) text)])
      (put-string line "界")
      (check (not (socket-wait-input b 0)))
      (put-char line #\newline)
      (check (socket-wait-input b 1))
      (check-equal? "界" (get-line in))
      (put-string line "☃")
      (flush-output-port line)
      (check (socket-wait-input b 1))
      (check (char=? #\☃ (lookahead-char in)))
      (check (char=? #\☃ (get-char in)))
      (put-string line "discard")
      (clear-output-port line)
      (put-string line "à")
      (close-port line)
      (check (socket-wait-input b 1))
      (check (char=? #\à (get-char in)))
      (socket-close! a)
      (put-string direct "🚀")
      (check (socket-wait-input b 1))
      (close-port direct)
      (check (char=? #\🚀 (get-char in)))
      (check (eof-object? (get-char in)))
      (close-port in)
      (socket-close! b))))

(test "an unbuffered UTF-8 reader combines split bytes and leaves the following character in the socket"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let ([in (socket-input-port a (buffer-mode none) text)])
      (socket-send b #vu8(226 152))
      (socket-send b #vu8(131 65))
      (check-equal? #\☃ (lookahead-char in))
      (check-equal? #\☃ (get-char in))
      (check (socket-wait-input a 0))
      (check-equal? #\A (get-char in))
      (socket-shutdown-output! b)
      (check (eof-object? (lookahead-char in)))
      (check (eof-object? (get-char in)))
      (close-port in))
    (for-each socket-close! (list a b))))

(test "socket-wait-input sees the socket, not a port's buffer: input-port-ready? does"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-send b (string->utf8 "one\ntwo\n"))
    (let ([in (socket-input-port a (buffer-mode block) text)])
      (check-equal? "one" (get-line in))
      (check-equal? #f (socket-wait-input a 0))
      (check (input-port-ready? in))
      (check-equal? "two" (get-line in))
      (close-port in))
    (socket-close! a)
    (socket-close! b)))

(test "a one-byte send fits even when the peer receive buffer is smaller than the write low-water mark"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-receive-buffer-size-set! b 1024)
    (socket-send a #vu8(73) 1)
    (check-equal? #vu8(73) (socket-receive b 1 1))
    (for-each socket-close! (list a b))))

(define (fill-send-buffer s)
  (let ([chunk (make-bytevector 512 1)])
    (let loop ([sent 0])
      (cond
        [(and (fx< sent 10000000) (socket-wait-output s 0))
         (socket-send s chunk 1)
         (loop (fx+ sent (bytevector-length chunk)))]
        [else sent]))))

(test "socket-send writes a whole large bytevector to a stream; socket-receive reads it in pieces"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (socket-send-buffer-size-set! a 8192)
    (let* ([prefix (make-bytevector (fill-send-buffer a) 1)]
           [size (* 4 1024 1024)]
           [data (let ([bv (make-bytevector size)])
                   (do ([i 0 (fx+ i 1)]) ((fx= i size) bv) (bytevector-u8-set! bv i (fxand i 255))))]
           [sender (fork-thread (lambda () (socket-send a data) (socket-shutdown-output! a)))]
           [received (begin
                       (check (socket-wait-input b 1))
                       (check (not (socket-wait-output a 0.1)))
                       (let loop ([pieces '()])
                         (let ([piece (socket-receive b 65536)])
                           (if (eof-object? piece)
                               (apply bytevector-append (reverse pieces))
                               (loop (cons piece pieces))))))])
      (thread-join sender)
      (check (bytevector=? (bytevector-append prefix data) received)))
    (socket-close! a)
    (socket-close! b)))

(test "the socket file stays after close: connecting is refused, binding again finds it, deleting it frees the path"
  (let* ([path (in-folder "stale")] [server (unix-listen path)])
    (socket-close! server)
    (check (file-exists? path))
    (let ([c (guard (c [#t c]) (unix-connect path))])
      (check (i/o-filename-error? c))
      (check-equal? path (i/o-error-filename c))
      (check-equal? 'econnrefused (errno-of c)))
    (let ([c (guard (c [#t c]) (unix-listen path))])
      (check (i/o-file-already-exists-error? c))
      (check-equal? 'eaddrinuse (errno-of c)))
    (delete-file path)
    (let ([again (unix-listen path)])
      (socket-close! again))
    (delete-file path)))

(test "an unlinked path: new clients find nothing, while connections already made carry on"
  (let* ([path (in-folder "unlinked")] [server (unix-listen path)] [client (unix-connect path)]
         [served (socket-accept server)])
    (delete-file path)
    (check-raises i/o-file-does-not-exist-error? (unix-connect path))
    (check-equal? 'enoent (errno-raised (unix-connect path)))
    (socket-send client (bytevector 1 2))
    (check-equal? (bytevector 1 2) (socket-receive served 10))
    (check-equal? path (unix-socket-address server))
    (for-each socket-close! (list client served server))))

(test "binding, setting the mode, then listening: the file is private before any client can connect"
  (let* ([path (in-folder "private")] [s (make-unix-socket (unix-socket-type stream))])
    (unix-socket-bind! s path)
    (check-equal? 'econnrefused (errno-raised (unix-connect path)))
    (chmod path #o600)
    (socket-listen! s 1)
    (check-equal? #o600 (fxand (get-mode path) #o777))
    (let ([client (unix-connect path)])
      (socket-close! (socket-accept s))
      (socket-close! client))
    (chmod path #o000)
    (let ([c (guard (c [#t c]) (unix-connect path))])
      (check (i/o-file-protection-error? c))
      (check-equal? 'eacces (errno-of c)))
    (socket-close! s)
    (delete-file path)))

(test-with (abstract-names) "the abstract namespace: a name starting with byte 0 listens and connects with no file, and reads back as that bytevector"
  (let* ([name (bytevector-append (bytevector 0) (string->utf8 (format "chez-net-~a" (get-process-id))))]
         [server (unix-listen name)]
         [client (unix-connect name)]
         [served (socket-accept server)])
    (check-equal? name (unix-socket-address server))
    (check-equal? name (unix-socket-peer-address client))
    (socket-send client (bytevector 9))
    (check-equal? (bytevector 9) (socket-receive served 1))
    (check-equal? 'eaddrinuse (errno-raised (unix-listen name)))
    (for-each socket-close! (list client served server))
    (check-equal? 'econnrefused (errno-raised (unix-connect name)))))

(define unlink (foreign-procedure "unlink" (u8*) int))

(define raw-path (bytevector-append (string->utf8 (in-folder "raw-")) (bytevector #xff)))

;; APFS, macOS's file system, takes only UTF-8 names.
(if (eq? 'eilseq (errno-raised (socket-close! (unix-listen raw-path))))
    (display "skipped, this file system takes only UTF-8 names: a path given as a bytevector\n")
    (test "a path given as a bytevector is a path in any encoding, read back as a bytevector when it is not UTF-8"
      (unlink (bytevector-append raw-path (bytevector 0)))
      (let ([server (unix-listen raw-path)])
        (check-equal? raw-path (unix-socket-address server))
        (socket-close! server)
        (let ([client (guard (c [#t c]) (unix-connect raw-path))])
          (check-equal? 'econnrefused (errno-of client)))
        (check-equal? 0 (unlink (bytevector-append raw-path (bytevector 0)))))))

(define (open-fds)
  (filter (lambda (fd) (and (fixnum? fd) (fx>= (fcntl fd f-getfd 0) 0)))
          (map string->number (directory-list "/dev/fd"))))

(test "Unix streams are nonblocking and close-on-exec; their ports are not file ports"
  (let* ([path (in-folder "cloexec")] [server (unix-listen path)] [client (unix-connect path)]
         [served (socket-accept server)])
    (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))]
                 [(d e) (unix-socket-pair (unix-socket-type datagram))])
      (let* ([before (open-fds)] [in (socket-input-port served)] [out (socket-output-port client)]
             [copies (remp (lambda (fd) (memv fd before)) (open-fds))])
        (check-equal? 2 (length copies))
        (check (for-all close-on-exec? copies))
        (for-each (lambda (s) (check (close-on-exec? (socket-descriptor s))))
                  (list server client served a b d e))
        (for-each (lambda (s) (check (fxlogtest o-nonblock (fcntl (socket-descriptor s) f-getfl 0))))
                  (list server client served a b))
        (check (not (file-port? in)))
        (check (not (file-port? out)))
        (check-raises assertion-violation? (port-file-descriptor in))
        (close-port in)
        (close-port out))
      (for-each socket-close! (list a b d e)))
    (for-each socket-close! (list client served server))
    (delete-file path)))

(test "socket-wait-output: #f while the peer reads nothing and the buffer is full, #t once it reads"
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (check-equal? #t (socket-wait-output a 0))
    (socket-send-buffer-size-set! a 4096)
    (check (positive? (fill-send-buffer a)))
    (check-equal? #f (socket-wait-output a 0.05))
    (let loop ()
      (when (socket-wait-input b 0)
        (socket-receive b 65536)
        (loop)))
    (check-equal? #t (socket-wait-output a 1))
    (socket-close! a)
    (socket-close! b)))

(define (this-scheme) (getenv "SCHEME"))

(define (library-path)
  (fold-right (lambda (entry rest)
                (string-append (car entry) "::" (cdr entry) (if (string=? rest "") "" ":") rest))
              "" (library-directories)))

(test "peer credentials name another process that connects: its own process id, and this user"
  (let* ([path (in-folder "other-process")] [script (in-folder "client.ss")] [server (unix-listen path)])
    (call-with-output-file script
      (lambda (p)
        (write `(import (chezscheme) (net) (net unix)) p)
        (write `(let ([s (unix-connect ,path)])
                  (socket-send s (string->utf8 (number->string (get-process-id))))
                  (socket-receive s 1)
                  (socket-close! s))
               p)))
    (let-values ([(from-child to-child pid)
                  (apply values (process (format "exec ~a -q --libdirs '~a' --script ~a"
                                           (this-scheme) (library-path) script)))])
      (let* ([served (socket-accept server)]
             [said (string->number (utf8->string (socket-receive served 32)))]
             [credentials (unix-socket-peer-credentials served)])
        (check-equal? said (unix-credentials-pid credentials))
        (check-equal? pid (unix-credentials-pid credentials))
        (check (not (= (get-process-id) (unix-credentials-pid credentials))))
        (check-equal? (list (getuid) (getgid))
          (list (unix-credentials-uid credentials) (unix-credentials-gid credentials)))
        (socket-send served (bytevector 0))
        (check (eof-object? (socket-receive served 1)))
        (socket-close! served))
      (close-port from-child)
      (close-port to-child))
    (socket-close! server)
    (delete-file path)
    (delete-file script)))

(define pthread-self (foreign-procedure "pthread_self" () unsigned-long))
(define pthread-kill (foreign-procedure "pthread_kill" (unsigned-long int) int))

(test "a signal reaching a thread in socket-wait-input or socket-receive does not end the call"
  (register-signal-handler sigusr1 (lambda (signal) (void)))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
    (let* ([thread-id #f] [result 'waiting]
           [waiter (start-operation
                     (lambda () (set! thread-id (pthread-self)))
                     (lambda () (set! result (socket-wait-input a #f))))])
      (check-equal? 0 (pthread-kill thread-id sigusr1))
      (collect-rendezvous)
      (check-equal? 'waiting result)
      (socket-send b (bytevector 1))
      (thread-join waiter)
      (check-equal? #t result))
    (socket-receive a 1)
    (let* ([thread-id #f] [result 'waiting]
           [receiver (start-operation
                       (lambda () (set! thread-id (pthread-self)))
                       (lambda () (set! result (socket-receive a 10))))])
      (check-equal? 0 (pthread-kill thread-id sigusr1))
      (collect-rendezvous)
      (check-equal? 'waiting result)
      (socket-send b (bytevector 2))
      (thread-join receiver)
      (check-equal? (bytevector 2) result))
    (socket-close! a)
    (socket-close! b)))

(test "a second listener cannot replace a live socket"
  (let* ([path (in-folder "taken")] [server (unix-listen path)])
    (check-raises i/o-file-already-exists-error? (unix-listen path))
    (let* ([client (unix-connect path)] [served (socket-accept server 1)])
      (for-each socket-close! (list served client server)))
    (delete-file path)))

(define (check-rejected-copy original flags)
  (let ([fd ((foreign-procedure "dup" (int) int) original)])
    (check-raises assertion-violation? (descriptor->unix-socket fd))
    (check-equal? flags (fcntl original f-getfl 0))
    (check-equal? flags (fcntl fd f-getfl 0))
    (check (not (close-on-exec? fd)))
    (check-equal? 0 ((foreign-procedure "close" (int) int) fd))))

(test "rejecting an incompatible descriptor leaves its flags and ownership with the caller"
  (let ([pair (foreign-procedure "socketpair" (int int int u8*) int)]
        [close (foreign-procedure "close" (int) int)] [fds (make-bytevector 8)])
    (assert (zero? (pair af-unix sock-stream 0 fds)))
    (let ([fd (bytevector-s32-native-ref fds 0)])
      (check-rejected-copy fd (fcntl fd f-getfl 0))
      (close fd)
      (close (bytevector-s32-native-ref fds 4))))
  (let-values ([(a b) (unix-socket-pair (unix-socket-type datagram))])
    (let* ([fd (socket-descriptor a)] [flags (fxior (fcntl fd f-getfl 0) o-nonblock)])
      (check-equal? 0 (fcntl fd f-setfl flags))
      (check-rejected-copy fd flags))
    (for-each socket-close! (list a b))))

(test "adopting an unconnected nonblocking stream cannot switch its other holder to blocking"
  (let* ([original (make-unix-socket (unix-socket-type stream))] [fd (socket-descriptor original)]
         [flags (fxior (fcntl fd f-getfl 0) o-nonblock)])
    (check-equal? 0 (fcntl fd f-setfl flags))
    (let ([copy (descriptor->unix-socket ((foreign-procedure "dup" (int) int) fd))])
      (check-raises assertion-violation? (unix-socket-connect! copy (in-folder "unconnected")))
      (check-equal? flags (fcntl fd f-getfl 0))
      (for-each socket-close! (list original copy)))))

(test "an inherited nonblocking listener stays nonblocking and yields nonblocking connections"
  (let* ([path (in-folder "nonblocking")] [original (unix-listen path)]
         [fd ((foreign-procedure "dup" (int) int) (socket-descriptor original))]
         [server (descriptor->unix-socket fd)])
    (check-raises assertion-violation? (unix-socket-connect! server path))
    (check-equal? 'etimedout (errno-raised (socket-accept server 0.01)))
    (let* ([client (unix-connect path)] [served (socket-accept server 2)])
      (check (fxlogtest o-nonblock (fcntl (socket-descriptor original) f-getfl 0)))
      (check (fxlogtest o-nonblock (fcntl (socket-descriptor served) f-getfl 0)))
      (for-each socket-close! (list original server client served)))
    (delete-file path)))

(test "a blocking listener cannot be adopted behind another holder"
  (let* ([path (in-folder "adopted")] [original (unix-listen path)]
         [fd ((foreign-procedure "dup" (int) int) (socket-descriptor original))])
    (socket-close! original)
    (let ([flags (fxand (fcntl fd f-getfl 0) (fxnot o-nonblock))])
      (check-equal? 0 (fcntl fd f-setfl flags))
      (check-rejected-copy fd flags))
    (check-equal? 0 ((foreign-procedure "close" (int) int) fd))
    (delete-file path)))

(test-with (seqpacket) "adopted sequenced-packet connections stay blocking; only nonblocking listeners can accept"
  (define dup (foreign-procedure "dup" (int) int))
  (let* ([path (in-folder "adopted-packets")] [server (make-unix-socket (unix-socket-type seqpacket))]
         [fd (socket-descriptor server)] [flags (fcntl fd f-getfl 0)])
    (unix-socket-bind! server path)
    (let ([copy (descriptor->unix-socket (dup fd))])
      (check-raises assertion-violation? (socket-listen! copy))
      (check-equal? flags (fcntl fd f-getfl 0))
      (check-equal? flags (fcntl (socket-descriptor copy) f-getfl 0))
      (socket-close! copy))
    (socket-listen! server)
    (let ([listener (descriptor->unix-socket (dup fd))]
          [client (make-unix-socket (unix-socket-type seqpacket))])
      (unix-socket-connect! client path)
      (let* ([served (socket-accept listener 1)] [copy (descriptor->unix-socket (dup (socket-descriptor served)))])
        (check (not (fxlogtest o-nonblock (fcntl (socket-descriptor copy) f-getfl 0))))
        (socket-send copy #vu8(1 2))
        (check-equal? #vu8(1 2) (socket-receive client 10 1))
        (for-each socket-close! (list copy served client listener))))
    (let ([raw (dup fd)])
      (socket-close! server)
      (check-equal? 0 (fcntl raw f-setfl flags))
      (check-rejected-copy raw flags)
      (check-equal? 0 ((foreign-procedure "close" (int) int) raw)))
    (delete-file path)))

(delete-directory folder)
