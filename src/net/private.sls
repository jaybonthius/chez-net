(library (net private)
  (export socket? socket-listen! socket-accept socket-descriptor socket-close!
          socket-shutdown! socket-shutdown-input! socket-shutdown-output!
          socket-input-port socket-output-port socket-send socket-receive
          socket-wait-input socket-wait-output
          make-socket-cancellation socket-cancellation? socket-cancel!
          socket-send-buffer-size socket-send-buffer-size-set!
          socket-receive-buffer-size socket-receive-buffer-size-set!

          &socket-error socket-error? socket-error-errno

          socket-family socket-type socket-fd with-socket check-bytevector check-size
          make-socket-error errno-name system-error make-length-cell
          own-descriptor adopt-descriptor prepare-descriptor! mark-cloexec! new-pair open-socket c-close
          call-closing-on-failure close-dropped-sockets! listening?
          make-deadline check-deadline wait-ready poll-until set-nonblocking! descriptor-blocking?
          wait-lock wait-for-signal
          with-locked call-retrying-interrupted transfer transfer-result filled received send-bytes
          int-option set-int-option! get-option c-getsockopt c-setsockopt c-strerror
          c-bind c-connect c-getsockname c-getpeername c-sendto c-recvfrom)
  (import (chezscheme))

  (include "build/net/layout.ss")

  (define-condition-type &socket-error &i/o
    make-socket-error socket-error?
    (errno socket-error-errno))

  (define-record-type socket-cancellation
    (sealed #t)
    (fields (mutable canceled?) (mutable waiters))
    (protocol (lambda (new) (lambda () (new #f '())))))

  (define-record-type descriptor-cell
    (sealed #t)
    (fields descriptor stop users (mutable listening?))
    (protocol (lambda (new) (lambda (fd) (new fd (make-socket-cancellation) (box 0) #f)))))

  (define-record-type socket
    (sealed #t)
    (fields cell family type adopted?))

  (define (socket-fd s) (descriptor-cell-descriptor (socket-cell s)))
  (define (cell-open? cell) (fx>= (unbox (descriptor-cell-users cell)) 0))
  (define (socket-open? s) (cell-open? (socket-cell s)))

  (define c-socket
    (begin
      (load-shared-object #f)
      (foreign-procedure __errno "socket" (int int int) int)))
  (define c-listen (foreign-procedure __errno "listen" (int int) int))
  (define c-shutdown (foreign-procedure __errno "shutdown" (int int) int))
  (define c-close (foreign-procedure "close" (int) int))
  (define c-fcntl (foreign-procedure __errno (__varargs_after 2) "fcntl" (int int int) int))
  (define c-getsockopt (foreign-procedure __errno "getsockopt" (int int int u8* u8*) int))
  (define c-setsockopt (foreign-procedure __errno "setsockopt" (int int int u8* unsigned-32) int))
  (define c-getsockname (foreign-procedure __errno "getsockname" (int u8* u8*) int))
  (define c-getpeername (foreign-procedure __errno "getpeername" (int u8* u8*) int))
  (define c-strerror (foreign-procedure "strerror" (int) string))
  (define c-socketpair (foreign-procedure __errno "socketpair" (int int int u8*) int))
  ;; These can wait, on a peer or on a slow file system, so other threads
  ;; may collect meanwhile; they take only integers and locked bytevectors.
  (define c-bind (foreign-procedure __collect_safe __errno "bind" (int uptr unsigned-32) int))
  (define c-accept
    (if sock-cloexec
        (let ([accept4 (foreign-procedure __collect_safe __errno "accept4" (int uptr uptr int) int)])
          (lambda (fd) (accept4 fd 0 0 sock-cloexec)))
        (let ([accept (foreign-procedure __collect_safe __errno "accept" (int uptr uptr) int)])
          (lambda (fd) (accept fd 0 0)))))
  (define c-connect (foreign-procedure __collect_safe __errno "connect" (int uptr unsigned-32) int))
  (define c-sendto
    (foreign-procedure __collect_safe __errno "sendto" (int uptr size_t int uptr unsigned-32) ssize_t))
  (define c-recvfrom
    (foreign-procedure __collect_safe __errno "recvfrom" (int uptr size_t int uptr uptr) ssize_t))
  (define c-poll (foreign-procedure __collect_safe __errno "poll" (uptr unsigned-long int) int))

  (define (errno-name errno)
    (or (and (fx< 0 errno (vector-length errno-names)) (vector-ref errno-names errno))
        (string->symbol (format "errno-~a" errno))))

  (define (system-error who errno irritants)
    (raise (condition (make-socket-error (errno-name errno)) (make-who-condition who)
                      (make-message-condition (c-strerror errno)) (make-irritants-condition irritants))))

  (define (check-open who s)
    (unless (socket? s)
      (assertion-violation who "not a socket" s))
    (unless (socket-open? s)
      (assertion-violation who "the socket is closed" s)))

  (define (check-bytevector who bv)
    (unless (bytevector? bv)
      (assertion-violation who "not a bytevector" bv)))

  (define (check-size who size)
    (unless (and (fixnum? size) (fx> size 0))
      (assertion-violation who "not a positive size" size)))

  (define (check-seconds who seconds)
    (unless (or (not seconds) (and (real? seconds) (>= seconds 0) (not (infinite? seconds))))
      (assertion-violation who "not a number of seconds" seconds)))

  ;; A socket is registered with its cell as the representative, so the
  ;; guardian keeps only the descriptor, never the socket, reachable.
  (define socket-guardian (make-guardian))
  (define guardian-mutex (make-mutex))

  ;; Callers run this with interrupts disabled, from the call that made the
  ;; descriptor, so no escaping handler can come between and leak it.
  (define (register-descriptor fd family type adopted?)
    (let* ([cell (make-descriptor-cell fd)] [s (make-socket cell family type adopted?)])
      (socket-guardian s cell)
      s))

  (define (own-descriptor fd family type) (register-descriptor fd family type #f))
  (define (adopt-descriptor fd type) (register-descriptor fd af-unix type #t))

  (define wait-lock (make-mutex))

  (define (cancel! token)
    (unless (socket-cancellation-canceled? token)
      (socket-cancellation-canceled?-set! token #t)
      (for-each
        (lambda (fd) (call-retrying-interrupted (lambda () (c-shutdown fd shut-wr))))
        (socket-cancellation-waiters token))))

  (define (socket-cancel! token)
    (unless (socket-cancellation? token)
      (assertion-violation 'socket-cancel! "not a socket cancellation" token))
    (with-mutex wait-lock (with-interrupts-disabled (cancel! token))))

  ;; A message receiver may have interrupts disabled to protect incoming
  ;; descriptors. Taking a contended mutex there can deadlock collection.
  ;; A nonnegative count admits users; its complement withholds the number
  ;; from reuse until the last user leaves.
  (define (acquire-user! users)
    (let loop ()
      (let ([n (unbox users)])
        (and (fx>= n 0) (or (box-cas! users n (fx+ n 1)) (loop))))))

  (define (release-user! cell)
    (let ([users (descriptor-cell-users cell)])
      (let loop ()
        (let* ([n (unbox users)] [next (if (fx< n 0) (fx+ n 1) (fx- n 1))])
          (if (box-cas! users n next)
              (when (fx= next (fxnot 0)) (c-close (descriptor-cell-descriptor cell)))
              (loop))))))

  (define (call-with-open-socket who s thunk)
    (unless (socket? s) (assertion-violation who "not a socket" s))
    (let ([cell (socket-cell s)] [held? #f])
      (dynamic-wind #t
        (lambda () (set! held? (acquire-user! (descriptor-cell-users cell))))
        (lambda ()
          (unless held? (assertion-violation who "the socket is closed" s))
          (thunk))
        (lambda ()
          (when held? (release-user! cell))
          (keep-live s)))))

  (define-syntax with-socket
    (syntax-rules ()
      [(_ who s body ...) (call-with-open-socket who s (lambda () body ...))]))

  ;; Taking from a guardian is not atomic, so one thread drains at a time;
  ;; a thread that finds another draining skips it. Interrupts stay off so
  ;; an escaping handler cannot leave the mutex held.
  (define (close-dropped-sockets!)
    (with-interrupts-disabled
      (when (mutex-acquire guardian-mutex #f)
        (let loop ()
          (let ([cell (socket-guardian)])
            (when cell
              (when (cell-open? cell) (c-close (descriptor-cell-descriptor cell)))
              (loop))))
        (mutex-release guardian-mutex))))

  ;; A bytevector handed to a __collect_safe call must not move while the
  ;; call runs. Interrupts stay off from the lock to the unlock, so an
  ;; escaping handler cannot leave a bytevector locked for good.
  (define-syntax with-locked
    (lambda (x)
      (syntax-case x ()
        [(_ ([address bv] ...) body1 body2 ...)
         (for-all identifier? #'(bv ...))
         #'(with-interrupts-disabled
             (dynamic-wind
               (lambda () (lock-object bv) ...)
               (lambda () (let ([address (object->reference-address bv)] ...) body1 body2 ...))
               (lambda () (unlock-object bv) ...)))])))

  (define (failed? result)
    (or (not result) (and (fixnum? result) (fxnegative? result))))

  ;; Each attempt is its own section, so between attempts interrupts are on
  ;; and a handler due, such as a keyboard interrupt, runs before the retry.
  (define (call-retrying-interrupted attempt)
    (let retry ()
      (let-values ([(result errno) (attempt)])
        (if (and (failed? result) (fx= errno eintr))
            (retry)
            (values result errno)))))

  (define (make-length-cell n)
    (let ([cell (make-bytevector 4)])
      (bytevector-u32-native-set! cell 0 n)
      cell))

  (define creation-flags (or sock-cloexec 0))

  (define (mark-cloexec! fd)
    (let-values ([(n errno) (call-retrying-interrupted (lambda () (c-fcntl fd f-setfd fd-cloexec)))])
      (and (fx< n 0) errno)))

  ;; Darwin inherits SO_NOSIGPIPE from the listener and refuses to set
  ;; options after disconnect, even if the peer closed before accept.
  (define (prepare-descriptor! fd)
    (and so-nosigpipe
         (let ([value (make-bytevector 4)] [size (make-length-cell 4)])
           (let-values ([(n errno) (call-retrying-interrupted
                                     (lambda () (c-getsockopt fd sol-socket so-nosigpipe value size)))])
             (cond
               [(fx< n 0) errno]
               [(not (fxzero? (bytevector-s32-native-ref value 0))) #f]
               [else
                (bytevector-s32-native-set! value 0 1)
                (let-values ([(n errno) (call-retrying-interrupted
                                          (lambda () (c-setsockopt fd sol-socket so-nosigpipe value 4)))])
                  (and (fx< n 0) errno))])))))

  (define (new-descriptor-error fd)
    (or (and (not sock-cloexec) (mark-cloexec! fd)) (prepare-descriptor! fd)))

  (define (new-pair code)
    (let ([fds (make-bytevector 8)])
      (let-values ([(n errno) (call-retrying-interrupted
                                (lambda () (c-socketpair af-unix (fxior code creation-flags) 0 fds)))])
        (if (fx< n 0)
            (values #f #f errno)
            (let* ([a (bytevector-s32-native-ref fds 0)] [b (bytevector-s32-native-ref fds 4)]
                   [error (or (new-descriptor-error a) (new-descriptor-error b)
                              (and (fx= code sock-stream) (or (nonblocking-error a) (nonblocking-error b))))])
              (cond
                [error (c-close a) (c-close b) (values #f #f error)]
                [else (values a b 0)]))))))

  (define (take-descriptor fd errno family type)
    (cond
      [(fx< fd 0) (values #f errno)]
      [(new-descriptor-error fd) => (lambda (error) (c-close fd) (values #f error))]
      [else (values (own-descriptor fd family type) 0)]))

  (define (open-socket who family type code)
    (close-dropped-sockets!)
    (let-values ([(s errno)
                  (with-interrupts-disabled
                    (let-values ([(fd errno) (c-socket family (fxior code creation-flags) 0)])
                      (take-descriptor fd errno family type)))])
      (unless s (system-error who errno '()))
      s))

  (define (call-closing-on-failure s proc)
    (let ([done? #f])
      (dynamic-wind
        void
        (lambda () (let ([v (proc s)]) (set! done? #t) v))
        (lambda () (unless done? (socket-close! s))))))

  (define socket-listen!
    (case-lambda
      [(s) (socket-listen! s int-max)]
      [(s backlog)
       (with-socket 'socket-listen! s
         (unless (and (fixnum? backlog) (fx<= 0 backlog int-max))
           (assertion-violation 'socket-listen! "not a backlog" backlog))
         ;; An adopted packet socket may still share its blocking mode with
         ;; another holder. Refuse before listen changes the endpoint.
         (when (and (socket-adopted? s) (not (eq? (socket-type s) 'datagram))
                    (descriptor-blocking? 'socket-listen! (socket-fd s)))
           (assertion-violation 'socket-listen! "an adopted listener must be nonblocking" s))
         (let-values ([(result errno) (c-listen (socket-fd s) backlog)])
           (when (fx< result 0) (system-error 'socket-listen! errno (list s))))
         (unless (socket-adopted? s) (set-nonblocking! 'socket-listen! s))
         (descriptor-cell-listening?-set! (socket-cell s) #t))]))

  ;; macOS answers SO_ACCEPTCONN for no Unix socket, so a socket this
  ;; library made listen is known by its cell.
  (define (listening? s)
    (or (descriptor-cell-listening? (socket-cell s))
        (let ([value (make-bytevector 4 0)] [value-length (make-length-cell 4)])
          (let-values ([(result errno) (c-getsockopt (socket-fd s) sol-socket so-acceptconn value value-length)])
            (and (fx= result 0) (fx= 1 (bytevector-s32-native-ref value 0)))))))

  (define (descriptor-flags fd)
    (call-retrying-interrupted (lambda () (c-fcntl fd f-getfl 0))))

  (define (descriptor-blocking? who fd)
    (let-values ([(flags errno) (descriptor-flags fd)])
      (when (fx< flags 0) (system-error who errno (list fd)))
      (not (fxlogtest flags o-nonblock))))

  (define (nonblocking-error fd)
    (let-values ([(flags errno) (descriptor-flags fd)])
      (cond
        [(fx< flags 0) errno]
        [(fxlogtest flags o-nonblock) #f]
        [else
         (let-values ([(n errno) (call-retrying-interrupted
                                   (lambda () (c-fcntl fd f-setfl (fxior flags o-nonblock))))])
           (and (fx< n 0) errno))])))

  (define (set-nonblocking! who s)
    (let ([errno (nonblocking-error (socket-fd s))])
      (when errno (system-error who errno (list s)))))

  (define (would-block? errno)
    (or (fx= errno eagain) (fx= errno ewouldblock)))

  (define (accept-once s)
    (with-interrupts-disabled
      (let-values ([(fd errno) (c-accept (socket-fd s))])
        (when (or (fx>= fd 0) (would-block? errno))
          (descriptor-cell-listening?-set! (socket-cell s) #t))
        (take-descriptor fd errno (socket-family s) (socket-type s)))))

  ;; Another acceptor may take a pending connection after poll. A blocking
  ;; accept would then ignore both cancellation and the deadline.
  (define socket-accept
    (case-lambda
      [(s) (socket-accept s #f)]
      [(s seconds) (socket-accept s seconds #f)]
      [(s seconds cancel)
       (define who 'socket-accept)
       (define deadline (make-deadline who seconds cancel))
       (with-socket who s
         (close-dropped-sockets!)
         (let ([accepted (transfer who s pollin deadline cancel (lambda () (accept-once s)))])
           (call-closing-on-failure accepted
             (lambda (client)
               (when (eq? (socket-type client) 'stream) (set-nonblocking! who client))
               client))))]))

  ;; A port may outlive the original socket. Its private copy shares the
  ;; connection but has its own close, waiters and guardian registration.
  (define (open-port who open s b-mode transcoder)
    (with-socket who s
      (unless (buffer-mode? b-mode)
        (assertion-violation who "not a buffer mode" b-mode))
      (unless (or (not transcoder) (transcoder? transcoder))
        (assertion-violation who "not a transcoder" transcoder))
      (close-dropped-sockets!)
      (let ([copy (with-interrupts-disabled
                    (let-values ([(fd errno) (call-retrying-interrupted
                                               (lambda () (c-fcntl (socket-fd s) f-dupfd-cloexec 0)))])
                      (when (fx< fd 0) (system-error who errno (list s)))
                      (own-descriptor fd (socket-family s) (socket-type s))))])
        (call-closing-on-failure copy
          (lambda (copy)
            (parameterize ([custom-port-buffer-size (if (eq? b-mode (buffer-mode none)) 1 (file-buffer-size))])
              (open copy b-mode transcoder)))))))

  (define (open-input s b-mode transcoder)
    (define single? (and transcoder (eq? b-mode (buffer-mode none))))
    ;; After datagram input shutdown Linux reports POLLIN but a nonblocking
    ;; receive returns EAGAIN. A blocking receive reports EOF instead.
    (define flags (if (eq? (socket-type s) 'datagram) 0 msg-dontwait))
    (define (read! bv start count)
      (with-socket 'socket-input-port s
        (receive-bytes 'socket-input-port s bv start (if single? (fxmin 1 count) count) flags #f #f)))
    (let ([p (make-custom-binary-input-port "socket" read! #f #f (lambda () (socket-close! s)))])
      (if transcoder (transcoded-port p transcoder) p)))

  ;; Chez gives a transcoded custom port block buffering. A generic port
  ;; can also forward explicit flush and clear requests to the codec.
  (define (text-output out b-mode)
    (define immediate? (eq? b-mode (buffer-mode none)))
    (define (eol? ch) (memv ch '(#\newline #\return #\x85 #\x2028)))
    (define (handle message . args)
      (record-case (cons message args)
        [port-name (p) "socket"]
        [write-char (ch p)
         (put-char out ch)
         (when (or immediate? (eol? ch)) (flush-output-port out))]
        [block-write (p str count)
         (put-string out str 0 count)
         (when (or immediate?
                   (let loop ([i 0])
                     (and (fx< i count) (or (eol? (string-ref str i)) (loop (fx+ i 1))))))
           (flush-output-port out))]
        [flush-output-port (p) (flush-output-port out)]
        [clear-output-port (p) (clear-output-port out)]
        [close-port (p) (close-port out) (mark-port-closed! p)]
        [else (assertion-violation 'socket-output-port "unsupported port operation" message)]))
    (make-output-port handle ""))

  (define (open-output s b-mode transcoder)
    (define (write! bv start count)
      (with-socket 'socket-output-port s
        (send-bytes 'socket-output-port s bv start (fx+ start count) #f #f)
        count))
    (let ([p (make-custom-binary-output-port "socket" write! #f #f (lambda () (socket-close! s)))])
      (cond
        [(not transcoder) p]
        [(eq? b-mode (buffer-mode block)) (transcoded-port p transcoder)]
        [else (text-output (transcoded-port p transcoder) b-mode)])))

  (define socket-input-port
    (case-lambda
      [(s) (socket-input-port s (buffer-mode block) #f)]
      [(s b-mode) (socket-input-port s b-mode #f)]
      [(s b-mode transcoder) (open-port 'socket-input-port open-input s b-mode transcoder)]))

  (define socket-output-port
    (case-lambda
      [(s) (socket-output-port s (buffer-mode block) #f)]
      [(s b-mode) (socket-output-port s b-mode #f)]
      [(s b-mode transcoder) (open-port 'socket-output-port open-output s b-mode transcoder)]))

  (define (send-bytes who s bv start end deadline cancel)
    (let loop ([sent start])
      (let ([n (transfer who s pollout deadline cancel
                 (lambda ()
                   (with-locked ([base bv])
                     (c-sendto (socket-fd s) (+ base sent) (fx- end sent)
                       (fxior msg-nosignal msg-dontwait) 0 0))))])
        (when (fx< (fx+ sent n) end)
          (when (fxzero? n) (system-error who epipe (list s)))
          (loop (fx+ sent n))))))

  (define socket-send
    (case-lambda
      [(s bv) (socket-send s bv #f)]
      [(s bv seconds) (socket-send s bv seconds #f)]
      [(s bv seconds cancel)
       (define who 'socket-send)
       (with-socket who s
         (check-bytevector who bv)
         (send-bytes who s bv 0 (bytevector-length bv) (make-deadline who seconds cancel) cancel))]))

  (define (filled bv n)
    (if (fx= n (bytevector-length bv)) bv (bytevector-truncate! bv n)))

  (define (received s bv n)
    (if (and (fxzero? n) (not (eq? (socket-type s) 'datagram)))
        (eof-object)
        (filled bv n)))

  (define (datagram-input-shut? who s)
    (let ([fds (make-bytevector poll-size 0)])
      (bytevector-s32-native-set! fds poll-fd (socket-fd s))
      (bytevector-s16-native-set! fds poll-events pollrdhup)
      (let-values ([(n errno) (call-retrying-interrupted
                                (lambda () (with-locked ([base fds]) (c-poll base 1 0))))])
        (when (fx< n 0) (system-error who errno (list s)))
        (fxlogtest (bytevector-s16-native-ref fds poll-revents) pollrdhup))))

  (define (receive-bytes who s bv start count flags deadline cancel)
    (define (receive flags)
      (with-locked ([base bv])
        (c-recvfrom (socket-fd s) (+ base start) count flags 0 0)))
    (transfer who s pollin deadline cancel
      (lambda ()
        (let-values ([(n errno) (receive flags)])
          ;; Linux can report POLLIN forever after shutdown but return EAGAIN.
          ;; A final receive then cannot block and still honors queued data.
          (cond
            [(and (fx< n 0) (would-block? errno) pollrdhup (eq? (socket-type s) 'datagram)
                  (datagram-input-shut? who s))
             (check-stop who s cancel)
             (check-deadline who deadline cancel)
             (receive 0)]
            [else (values n errno)])))))

  (define socket-receive
    (case-lambda
      [(s size) (socket-receive s size #f)]
      [(s size seconds) (socket-receive s size seconds #f)]
      [(s size seconds cancel)
       (define who 'socket-receive)
       (with-socket who s
         (check-size who size)
         (let* ([deadline (make-deadline who seconds cancel)] [bv (make-bytevector size)]
                [n (receive-bytes who s bv 0 size msg-dontwait deadline cancel)])
           (received s bv n)))]))

  (define (check-cancellation who cancel)
    (when (and cancel (socket-cancellation-canceled? cancel))
      (system-error who ecanceled '())))

  (define (make-deadline who seconds cancel)
    (check-seconds who seconds)
    (unless (or (not cancel) (socket-cancellation? cancel))
      (assertion-violation who "not a socket cancellation" cancel))
    (check-cancellation who cancel)
    (and seconds
         (let* ([ns (ceiling (* (exact seconds) 1000000000))]
                [duration (make-time 'time-duration (remainder ns 1000000000) (quotient ns 1000000000))])
           (add-duration (current-time 'time-monotonic) duration))))

  (define (check-deadline who deadline cancel)
    (check-cancellation who cancel)
    (when (and deadline (time>=? (current-time 'time-monotonic) deadline))
      (system-error who etimedout '())))

  (define (milliseconds-until deadline)
    (let ([left (time-difference deadline (current-time 'time-monotonic))])
      (max 0 (min int-max (+ (* (time-second left) 1000) (ceiling (/ (time-nanosecond left) 1000000)))))))

  (define (check-stop who s cancel)
    (check-cancellation who cancel)
    (unless (socket-open? s) (system-error who ecanceled (list s)))
    (when (socket-cancellation-canceled? (descriptor-cell-stop (socket-cell s)))
      (system-error who einval (list s))))

  ;; A private pair lets the same poll wait for I/O and for a signal
  ;; from another thread. Registration and signaling share the lock so a
  ;; signal arriving before the poll cannot be lost.
  (define (call-with-wake who signal cancel proc)
    (let ([tokens (if cancel (list signal cancel) (list signal))]
          [reader #f] [writer #f])
      (dynamic-wind
        void
        (lambda ()
          (with-mutex wait-lock
            (check-cancellation who cancel)
            (unless (socket-cancellation-canceled? signal)
              (with-interrupts-disabled
                (let-values ([(a b errno) (new-pair sock-stream)])
                  (unless a (system-error who errno '()))
                  (set! reader a)
                  (set! writer b))
                (for-each
                  (lambda (token)
                    (socket-cancellation-waiters-set! token (cons writer (socket-cancellation-waiters token))))
                  tokens))))
          (if reader (proc reader) #t))
        (lambda ()
          (when writer
            (with-mutex wait-lock
              (with-interrupts-disabled
                (for-each
                  (lambda (token)
                    (socket-cancellation-waiters-set! token (remv writer (socket-cancellation-waiters token))))
                  tokens)
                (c-close writer)
                (c-close reader)
                (set! writer #f))))))))

  (define (poll-until who s events wake deadline)
    (let ([fds (make-bytevector (fx* 2 poll-size) 0)])
      (bytevector-s32-native-set! fds poll-fd (if s (socket-fd s) -1))
      (bytevector-s16-native-set! fds poll-events events)
      (bytevector-s32-native-set! fds (fx+ poll-size poll-fd) wake)
      (bytevector-s16-native-set! fds (fx+ poll-size poll-events) pollin)
      (let retry ()
        (let-values ([(n errno) (with-locked ([base fds])
                                  (c-poll base 2 (if deadline (milliseconds-until deadline) -1)))])
          (cond
            [(fx> n 0) #t]
            [(fxzero? n) (if (and deadline (time<? (current-time 'time-monotonic) deadline)) (retry) #f)]
            [(fx= errno eintr) (retry)]
            [else (system-error who errno (if s (list s) '()))])))))

  ;; Chez converts a timed condition wait to an absolute wall-clock time.
  ;; A clock adjustment must not extend a resolver deadline.
  (define (wait-for-signal who signal deadline cancel)
    (call-with-wake who signal cancel (lambda (wake) (poll-until who #f 0 wake deadline)))
    (check-deadline who deadline cancel))

  (define (wait-ready who s events deadline cancel)
    (define (poll wake) (poll-until who s events wake deadline))
    (let ([ready? (if (and deadline (time>=? (current-time 'time-monotonic) deadline))
                      (poll -1)
                      (call-with-wake who (descriptor-cell-stop (socket-cell s)) cancel poll))])
      (with-mutex wait-lock (check-stop who s cancel))
      ready?))

  ;; A receiver can mask interrupts to keep incoming descriptors safe.
  ;; A contended Chez mutex can then deadlock collection, so poll without
  ;; registering a wake and check for close between waits. Linux may also
  ;; omit POLLOUT on Unix shutdown even when a send would report EPIPE.
  (define (wait-for-transfer who s events deadline cancel)
    (disable-interrupts)
    (let* ([masked? (fxpositive? (enable-interrupts))]
           [until (if (or masked? (fxzero? events) (and (fx= events pollout) (fx= (socket-family s) af-unix)))
                      (let ([probe (add-duration (current-time 'time-monotonic) (make-time 'time-duration 50000000 0))])
                        (if (and deadline (time<? deadline probe)) deadline probe))
                      deadline)])
      (if masked?
          (poll-until who s events -1 until)
          (wait-ready who s events until cancel))))

  (define (transfer-result who s events deadline cancel attempt)
    (let retry ()
      (check-stop who s cancel)
      (check-deadline who deadline cancel)
      (let-values ([(n errno) (attempt)])
        (cond
          [(not (failed? n)) (values n 0)]
          [(fx= errno eintr) (retry)]
          [(would-block? errno)
           (wait-for-transfer who s events deadline cancel)
           (retry)]
          [else (values #f errno)]))))

  (define (transfer who s events deadline cancel attempt)
    (let-values ([(n errno) (transfer-result who s events deadline cancel attempt)])
      (unless n (system-error who errno (list s)))
      n))

  (define (wait who s seconds events cancel)
    (with-socket who s
      (wait-ready who s events (make-deadline who seconds cancel) cancel)))

  (define socket-wait-input
    (case-lambda
      [(s seconds) (socket-wait-input s seconds #f)]
      [(s seconds cancel) (wait 'socket-wait-input s seconds pollin cancel)]))

  (define socket-wait-output
    (case-lambda
      [(s seconds) (socket-wait-output s seconds #f)]
      [(s seconds cancel) (wait 'socket-wait-output s seconds pollout cancel)]))

  ;; A connection already gone is shut down: macOS refuses to shut down a
  ;; listener, or a socket whose peer has shut the connection down, with
  ;; ENOTCONN, where Linux does it.
  (define (shutdown who s how)
    (with-socket who s
      (let-values ([(result errno) (c-shutdown (socket-fd s) how)])
        (when (and (not (fx= how shut-wr)) (descriptor-cell-listening? (socket-cell s)))
          (socket-cancel! (descriptor-cell-stop (socket-cell s))))
        (when (and (fx< result 0) (not (fx= errno enotconn)))
          (system-error who errno (list s))))))

  (define (socket-shutdown! s) (shutdown 'socket-shutdown! s shut-rdwr))
  (define (socket-shutdown-input! s) (shutdown 'socket-shutdown-input! s shut-rd))
  (define (socket-shutdown-output! s) (shutdown 'socket-shutdown-output! s shut-wr))

  (define (socket-close! s)
    (unless (socket? s)
      (assertion-violation 'socket-close! "not a socket" s))
    (let* ([cell (socket-cell s)] [users (descriptor-cell-users cell)])
      (with-mutex wait-lock
        (with-interrupts-disabled
          (let loop ()
            (let ([n (unbox users)])
              (when (fx>= n 0)
                (cond
                  [(not (box-cas! users n (fxnot n))) (loop)]
                  [(fxzero? n) (c-close (socket-fd s))]
                  [else (cancel! (descriptor-cell-stop cell))]))))))
      (keep-live s)))

  (define (get-option who fd level option size)
    (let ([value (make-bytevector size 0)] [value-length (make-length-cell size)])
      (let-values ([(result errno) (c-getsockopt fd level option value value-length)])
        (when (fx< result 0) (system-error who errno (list fd)))
        value)))

  (define (int-option who fd option)
    (bytevector-s32-native-ref (get-option who fd sol-socket option 4) 0))

  (define (set-int-option! who s option n)
    (let ([value (make-bytevector 4)])
      (bytevector-s32-native-set! value 0 n)
      (let-values ([(result errno) (c-setsockopt (socket-fd s) sol-socket option value 4)])
        (when (fx< result 0) (system-error who errno (list s n))))))

  (define (buffer-size who s option)
    (with-socket who s
      (int-option who (socket-fd s) option)))

  (define (buffer-size-set! who s option size)
    (with-socket who s
      (unless (and (fixnum? size) (fx< 0 size #x40000000))
        (assertion-violation who "not a buffer size" size))
      (set-int-option! who s option size)))

  (define (socket-send-buffer-size s)
    (buffer-size 'socket-send-buffer-size s so-sndbuf))
  (define (socket-send-buffer-size-set! s size)
    (buffer-size-set! 'socket-send-buffer-size-set! s so-sndbuf size))
  (define (socket-receive-buffer-size s)
    (buffer-size 'socket-receive-buffer-size s so-rcvbuf))
  (define (socket-receive-buffer-size-set! s size)
    (buffer-size-set! 'socket-receive-buffer-size-set! s so-rcvbuf size))

  (define (socket-descriptor s)
    (check-open 'socket-descriptor s)
    (socket-fd s))

  (record-writer (record-type-descriptor socket)
    (lambda (s p wr)
      (fprintf p "#<~a-socket ~a ~a>" (if (fx= (socket-family s) af-unix) 'unix 'tcp)
        (socket-type s) (if (socket-open? s) (socket-fd s) 'closed)))))
