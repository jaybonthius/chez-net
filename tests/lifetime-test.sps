(import (chezscheme) (net) (net unix))

(include "tests/progress.ss")

(define (open-descriptor-count) (length (directory-list "/dev/fd")))

;; Only the main thread runs here, which a full collection requires.
(define (collect-everything) (collect (collect-maximum-generation)))

(test "sockets dropped without a close have their descriptors closed after a collection"
  (let ([before (open-descriptor-count)])
    (do ([i 0 (fx+ i 1)]) ((fx= i 200)) (unix-socket-pair (unix-socket-type stream)))
    (collect-everything)
    (socket-close! (make-unix-socket (unix-socket-type stream)))
    (check-equal? before (open-descriptor-count))))

(test "a socket dropped with its ports closed ends the connection for its peer"
  (let ([b (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
             (close-port (socket-input-port a))
             (close-port (socket-output-port a))
             b)])
    (collect-everything)
    (socket-close! (make-unix-socket (unix-socket-type stream)))
    (check-equal? #t (socket-wait-input b 1))
    (check (eof-object? (socket-receive b 10)))
    (socket-close! b)))

(define folder
  (let ([f (format "~a/chez-net-lifetime-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))])
    (mkdir f)
    f))

(define text (make-transcoder (utf-8-codec) (eol-style lf)))

;; The README's handler: a failed write leaves the output port's buffer full,
;; so it is cleared before the port is closed.
(define (serve client)
  (let ([in (socket-input-port client (buffer-mode block) text)]
        [out (socket-output-port client (buffer-mode block) text)])
    (dynamic-wind
      void
      (lambda ()
        (put-string out (format "hello, ~a\n" (get-line in)))
        (flush-output-port out))
      (lambda ()
        (clear-output-port out)
        (close-port out)
        (close-port in)
        (socket-close! client)))))

(test "the README's server leaves no descriptor open when its clients leave before the answer"
  (let* ([path (string-append folder "/server")] [before (open-descriptor-count)] [clients 50]
         [server (unix-listen path 64)]
         [failures 0]
         [acceptor (fork-thread
                     (lambda ()
                       (do ([i 0 (fx+ i 1)]) ((fx= i clients))
                         (let ([client (socket-accept server)])
                           (guard (c [(i/o-error? c) (set! failures (+ failures 1))])
                             (serve client))))))])
    (do ([i 0 (fx+ i 1)]) ((fx= i clients))
      (let ([s (unix-connect path)])
        (socket-send s (string->utf8 "a client that leaves\n"))
        (socket-close! s)))
    (thread-join acceptor)
    (check (> failures 0))
    (socket-close! server)
    (delete-file path)
    (collect-everything)
    (check-equal? before (open-descriptor-count))))

(delete-directory folder)

(test "collection releases a dropped port, not the socket or a surviving port"
  (let ([before (open-descriptor-count)])
    (let-values ([(a b) (unix-socket-pair (unix-socket-type stream))])
      (let ([in (socket-input-port a)])
        (socket-output-port a)
        (socket-close! a)
        (collect-everything)
        (socket-close! (make-unix-socket (unix-socket-type stream)))
        (check-equal? (+ before 2) (open-descriptor-count))
        (socket-send b #vu8(8))
        (check-equal? 8 (get-u8 in))
        (close-port in)
        (check (eof-object? (socket-receive b 1 1)))
        (socket-close! b)))
    (check-equal? before (open-descriptor-count))))
