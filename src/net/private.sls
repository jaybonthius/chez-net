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
          own-descriptor prepare-descriptor! creation-flags open-socket
          call-closing-on-failure close-dropped-sockets! listening?
          make-deadline check-deadline check-cancellation wait-ready set-blocking!
          wait-lock resolver-change c-socketpair
          with-locked call-retrying-interrupted filled received send-bytes
          int-option set-int-option! get-option c-getsockopt c-fcntl c-strerror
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
    (fields descriptor stop (mutable open?) (mutable users) (mutable listening?))
    (protocol (lambda (new) (lambda (fd) (new fd (make-socket-cancellation) #t 0 #f)))))

  (define-record-type socket
    (sealed #t)
    (fields cell family type))

  (define (socket-fd s) (descriptor-cell-descriptor (socket-cell s)))
  (define (socket-open? s) (descriptor-cell-open? (socket-cell s)))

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
  (define (own-descriptor fd family type)
    (let* ([cell (make-descriptor-cell fd)] [s (make-socket cell family type)])
      (socket-guardian s cell)
      s))

  (define wait-lock (make-mutex))
  (define resolver-change (make-condition))

  (define (cancel! token)
    (unless (socket-cancellation-canceled? token)
      (socket-cancellation-canceled?-set! token #t)
      (for-each (lambda (fd) (c-shutdown fd shut-wr)) (socket-cancellation-waiters token))
      (condition-broadcast resolver-change)))

  (define (socket-cancel! token)
    (unless (socket-cancellation? token)
      (assertion-violation 'socket-cancel! "not a socket cancellation" token))
    (with-mutex wait-lock (with-interrupts-disabled (cancel! token))))

  ;; A waiting thread may still pass its descriptor to a system call.
  ;; Only its last user can safely return the number for reuse.
  (define (call-with-open-socket who s thunk)
    (unless (socket? s) (assertion-violation who "not a socket" s))
    (let ([cell (socket-cell s)])
      (dynamic-wind
        (lambda ()
          (with-mutex wait-lock
            (check-open who s)
            (descriptor-cell-users-set! cell (fx+ (descriptor-cell-users cell) 1))))
        thunk
        (lambda ()
          (with-mutex wait-lock
            (with-interrupts-disabled
              (descriptor-cell-users-set! cell (fx- (descriptor-cell-users cell) 1))
              (when (and (not (socket-open? s)) (fxzero? (descriptor-cell-users cell)))
                (c-close (socket-fd s)))))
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
              (when (descriptor-cell-open? cell) (c-close (descriptor-cell-descriptor cell)))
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

  ;; Each attempt is its own section, so between attempts interrupts are on
  ;; and a handler due, such as a keyboard interrupt, runs before the retry.
  (define (call-retrying-interrupted attempt)
    (let retry ()
      (let-values ([(result errno) (attempt)])
        (if (and (or (not result) (and (fixnum? result) (fx< result 0))) (fx= errno eintr))
            (retry)
            (values result errno)))))

  (define (make-length-cell n)
    (let ([cell (make-bytevector 4)])
      (bytevector-u32-native-set! cell 0 n)
      cell))

  ;; Where the call that makes a descriptor cannot make it close-on-exec,
  ;; or a send cannot be kept from raising SIGPIPE, the descriptor is set
  ;; so as soon as it is made. Neither call fails on a new socket.
  (define (prepare-descriptor! fd)
    (unless sock-cloexec (c-fcntl fd f-setfd fd-cloexec))
    (when so-nosigpipe
      (let ([one (make-bytevector 4)])
        (bytevector-s32-native-set! one 0 1)
        (c-setsockopt fd sol-socket so-nosigpipe one 4))))

  (define creation-flags (or sock-cloexec 0))

  (define (open-socket who family type code)
    (close-dropped-sockets!)
    (let-values ([(s errno) (with-interrupts-disabled
                              (let-values ([(fd errno) (c-socket family (fxior code creation-flags) 0)])
                                (values (and (fx>= fd 0) (begin (prepare-descriptor! fd) (own-descriptor fd family type))) errno)))])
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
      [(s) (socket-listen! s largest-backlog)]
      [(s backlog)
       (with-socket 'socket-listen! s
         (unless (and (fixnum? backlog) (fx<= 0 backlog largest-backlog))
           (assertion-violation 'socket-listen! "not a backlog" backlog))
         (let-values ([(result errno) (c-listen (socket-fd s) backlog)])
           (when (fx< result 0) (system-error 'socket-listen! errno (list s))))
         (set-blocking! 'socket-listen! s #f)
         (descriptor-cell-listening?-set! (socket-cell s) #t))]))

  ;; macOS answers SO_ACCEPTCONN for no Unix socket, so a socket this
  ;; library made listen is known by its cell.
  (define (listening? s)
    (or (descriptor-cell-listening? (socket-cell s))
        (let ([value (make-bytevector 4 0)] [value-length (make-length-cell 4)])
          (let-values ([(result errno) (c-getsockopt (socket-fd s) sol-socket so-acceptconn value value-length)])
            (and (fx= result 0) (fx= 1 (bytevector-s32-native-ref value 0)))))))

  (define (set-blocking! who s blocking?)
    (define (fcntl op arg)
      (let-values ([(n errno) (call-retrying-interrupted (lambda () (c-fcntl (socket-fd s) op arg)))])
        (when (fx< n 0) (system-error who errno (list s)))
        n))
    (let* ([old (fcntl f-getfl 0)]
           [flags (if blocking? (fxand old (fxnot o-nonblock)) (fxior old o-nonblock))])
      (unless (fx= old flags) (fcntl f-setfl flags))))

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
         (when (and (not (descriptor-cell-listening? (socket-cell s))) (listening? s))
           (set-blocking! who s #f)
           (descriptor-cell-listening?-set! (socket-cell s) #t))
         (let ([accepted
                (transfer who s pollin deadline cancel
                  (lambda ()
                    (with-interrupts-disabled
                      (let-values ([(fd errno) (c-accept (socket-fd s))])
                        (cond
                          [(fx< fd 0) (values #f errno)]
                          [else
                           (prepare-descriptor! fd)
                           (values (own-descriptor fd (socket-family s) (socket-type s)) 0)])))))])
           ;; macOS inherits the listener's nonblocking flag. Chez fd ports need blocking I/O.
           (call-closing-on-failure accepted
             (lambda (client) (set-blocking! who client #t) client))))]))

  ;; The copy is made and handed to its port in one section with interrupts
  ;; off, so the port, which Chez closes when it is closed or collected, is
  ;; its only holder.
  (define (open-port who open s b-mode transcoder)
    (with-socket who s
      (unless (buffer-mode? b-mode)
        (assertion-violation who "not a buffer mode" b-mode))
      (unless (or (not transcoder) (transcoder? transcoder))
        (assertion-violation who "not a transcoder" transcoder))
      (let-values ([(port errno)
                    (with-interrupts-disabled
                      (let-values ([(copy errno) (c-fcntl (socket-fd s) f-dupfd-cloexec 0)])
                        (if (fx< copy 0)
                            (values #f errno)
                            (let ([done? #f])
                              (dynamic-wind
                                void
                                (lambda () (let ([p (open copy b-mode transcoder)]) (set! done? #t) (values p 0)))
                                (lambda () (unless done? (c-close copy))))))))])
        (unless port (system-error who errno (list s)))
        port)))

  (define socket-input-port
    (case-lambda
      [(s) (socket-input-port s (buffer-mode block) #f)]
      [(s b-mode) (socket-input-port s b-mode #f)]
      [(s b-mode transcoder) (open-port 'socket-input-port open-fd-input-port s b-mode transcoder)]))

  (define socket-output-port
    (case-lambda
      [(s) (socket-output-port s (buffer-mode block) #f)]
      [(s b-mode) (socket-output-port s b-mode #f)]
      [(s b-mode transcoder) (open-port 'socket-output-port open-fd-output-port s b-mode transcoder)]))

  (define (send-bytes who s bv start deadline cancel)
    (let ([count (bytevector-length bv)])
      (let loop ([sent start])
        (let ([n (transfer who s pollout deadline cancel
                   (lambda ()
                     (with-locked ([base bv])
                       (c-sendto (socket-fd s) (+ base sent) (fx- count sent)
                         (fxior msg-nosignal msg-dontwait) 0 0))))])
          (when (fx< (fx+ sent n) count)
            (when (fxzero? n) (system-error who epipe (list s)))
            (loop (fx+ sent n)))))))

  (define socket-send
    (case-lambda
      [(s bv) (socket-send s bv #f)]
      [(s bv seconds) (socket-send s bv seconds #f)]
      [(s bv seconds cancel)
       (define who 'socket-send)
       (with-socket who s
         (check-bytevector who bv)
         (send-bytes who s bv 0 (make-deadline who seconds cancel) cancel))]))

  (define (filled bv n)
    (if (fx= n (bytevector-length bv)) bv (bytevector-truncate! bv n)))

  (define (received s bv n)
    (if (and (fxzero? n) (not (eq? (socket-type s) 'datagram)))
        (eof-object)
        (filled bv n)))

  (define socket-receive
    (case-lambda
      [(s size) (socket-receive s size #f)]
      [(s size seconds) (socket-receive s size seconds #f)]
      [(s size seconds cancel)
       (define who 'socket-receive)
       (with-socket who s
         (check-size who size)
         (let* ([deadline (make-deadline who seconds cancel)] [bv (make-bytevector size)]
                [n (transfer who s pollin deadline cancel
                     (lambda ()
                       (with-locked ([base bv])
                         (c-recvfrom (socket-fd s) base size msg-dontwait 0 0))))])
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
      (max 0 (min largest-backlog (+ (* (time-second left) 1000) (ceiling (/ (time-nanosecond left) 1000000)))))))

  (define (check-stop who s cancel)
    (check-cancellation who cancel)
    (unless (socket-open? s) (system-error who ecanceled (list s)))
    (when (socket-cancellation-canceled? (descriptor-cell-stop (socket-cell s)))
      (system-error who einval (list s))))

  ;; Closing a listener does not interrupt accept on every system. A
  ;; private pair wakes poll on close, listener shutdown or cancellation.
  (define (call-with-wake who s cancel proc)
    (let ([tokens (cons (descriptor-cell-stop (socket-cell s)) (if cancel (list cancel) '()))]
          [fds (make-bytevector 8)] [reader #f] [writer #f])
      (dynamic-wind
        (lambda ()
          (with-mutex wait-lock
            (check-stop who s cancel)
            (with-interrupts-disabled
              (let-values ([(n errno) (c-socketpair af-unix (fxior sock-stream creation-flags) 0 fds)])
                (when (fx< n 0) (system-error who errno '())))
              (set! reader (bytevector-s32-native-ref fds 0))
              (set! writer (bytevector-s32-native-ref fds 4))
              (unless sock-cloexec
                (c-fcntl reader f-setfd fd-cloexec)
                (c-fcntl writer f-setfd fd-cloexec))
              (for-each
                (lambda (token)
                  (socket-cancellation-waiters-set! token (cons writer (socket-cancellation-waiters token))))
                tokens))))
        (lambda () (proc reader))
        (lambda ()
          (with-mutex wait-lock
            (with-interrupts-disabled
              (for-each
                (lambda (token)
                  (socket-cancellation-waiters-set! token (remv writer (socket-cancellation-waiters token))))
                tokens)
              (c-close writer)
              (c-close reader)))))))

  (define (wait-ready who s events deadline cancel)
    (define (poll wake)
      (let ([fds (make-bytevector (fx* 2 poll-size) 0)])
        (bytevector-s32-native-set! fds poll-fd (socket-fd s))
        (bytevector-s16-native-set! fds poll-events events)
        (bytevector-s32-native-set! fds (fx+ poll-size poll-fd) wake)
        (bytevector-s16-native-set! fds (fx+ poll-size poll-events) pollin)
        (let retry ()
          (let-values ([(n errno) (with-locked ([base fds])
                                    (c-poll base 2 (if deadline (milliseconds-until deadline) -1)))])
            (with-mutex wait-lock (check-stop who s cancel))
            (cond
              [(fx> n 0) #t]
              [(fxzero? n) (if (and deadline (time<? (current-time 'time-monotonic) deadline)) (retry) #f)]
              [(fx= errno eintr) (retry)]
              [else (system-error who errno (list s))])))))
    (if (and deadline (time>=? (current-time 'time-monotonic) deadline))
        (poll -1)
        (call-with-wake who s cancel poll)))

  ;; MSG_DONTWAIT is local to a call. O_NONBLOCK would affect every port
  ;; sharing this connection, including ports in other threads.
  (define (transfer who s events deadline cancel attempt)
    (let retry ()
      (check-stop who s cancel)
      (check-deadline who deadline cancel)
      (let-values ([(n errno) (attempt)])
        (cond
          [(and n (or (socket? n) (fx>= n 0))) n]
          [(fx= errno eintr) (retry)]
          [(or (fx= errno eagain) (fx= errno ewouldblock))
           (unless (wait-ready who s events deadline cancel) (system-error who etimedout (list s)))
           (retry)]
          [else (system-error who errno (list s))]))))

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
    (let ([cell (socket-cell s)])
      (with-mutex wait-lock
        (with-interrupts-disabled
          (when (socket-open? s)
            (descriptor-cell-open?-set! cell #f)
            (if (fxzero? (descriptor-cell-users cell))
                (c-close (socket-fd s))
                (cancel! (descriptor-cell-stop cell))))))))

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
