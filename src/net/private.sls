(library (net private)
  (export socket? socket-listen! socket-accept socket-descriptor socket-close!
          socket-shutdown! socket-shutdown-input! socket-shutdown-output!
          socket-input-port socket-output-port socket-send socket-receive
          socket-wait-input socket-wait-output
          socket-send-buffer-size socket-send-buffer-size-set!
          socket-receive-buffer-size socket-receive-buffer-size-set!

          &socket-error socket-error? socket-error-errno

          socket-family socket-type socket-fd check-open check-bytevector check-size
          make-socket-error errno-name system-error make-length-cell
          own-descriptor prepare-descriptor! creation-flags open-socket
          call-closing-on-failure close-dropped-sockets! largest-backlog listening?
          with-locked call-retrying-interrupted filled received send-bytes
          int-option set-int-option! get-option c-getsockopt c-fcntl c-strerror
          c-bind c-connect c-getsockname c-getpeername c-sendto c-recvfrom)
  (import (chezscheme))

  (include "build/net/layout.ss")

  (define-condition-type &socket-error &i/o
    make-socket-error socket-error?
    (errno socket-error-errno))

  ;; A listener's wake is a pipe that socket-shutdown! writes to, and
  ;; that socket-accept waits on with the socket: macOS refuses to shut
  ;; a listener down, which on Linux returns a thread blocked in accept.
  (define-record-type descriptor-cell
    (sealed #t)
    (fields descriptor (mutable open?) (mutable wake) (mutable listening?))
    (protocol (lambda (new) (lambda (descriptor open?) (new descriptor open? #f #f)))))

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
  (define c-pipe (foreign-procedure __errno "pipe" (u8*) int))
  (define c-write (foreign-procedure "write" (int u8* size_t) ssize_t))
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

  ;; The system lowers any larger backlog to its limit, whatever it is set to.
  (define largest-backlog #x7FFFFFFF)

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
    (let* ([cell (make-descriptor-cell fd #t)] [s (make-socket cell family type)])
      (socket-guardian s cell)
      s))

  (define (close-cell! cell)
    (when (descriptor-cell-open? cell)
      (descriptor-cell-open?-set! cell #f)
      (c-close (descriptor-cell-descriptor cell))
      (let ([wake (descriptor-cell-wake cell)])
        (when wake
          (c-close (car wake))
          (c-close (cdr wake))))))

  (define wake-mutex (make-mutex))

  ;; The pipe is made once, by the first listen or accept, with interrupts
  ;; off so an escaping handler cannot leak it.
  (define (cell-wake who cell)
    (let-values ([(wake errno)
                  (with-interrupts-disabled
                    (with-mutex wake-mutex
                      (if (descriptor-cell-wake cell)
                          (values (descriptor-cell-wake cell) 0)
                          (let ([fds (make-bytevector 8)])
                            (let-values ([(result errno) (c-pipe fds)])
                              (if (fx< result 0)
                                  (values #f errno)
                                  (let ([wake (cons (bytevector-s32-native-ref fds 0) (bytevector-s32-native-ref fds 4))])
                                    (c-fcntl (car wake) f-setfd fd-cloexec)
                                    (c-fcntl (cdr wake) f-setfd fd-cloexec)
                                    (let-values ([(flags errno) (c-fcntl (cdr wake) f-getfl 0)])
                                      (c-fcntl (cdr wake) f-setfl (fxior flags o-nonblock)))
                                    (descriptor-cell-wake-set! cell wake)
                                    (values wake 0))))))))])
      (unless wake (system-error who errno '()))
      wake))

  (define (wake-acceptors! s)
    (let ([wake (descriptor-cell-wake (socket-cell s))])
      (when wake (c-write (cdr wake) (bytevector 1) 1))))

  ;; Taking from a guardian is not atomic, so one thread drains at a time;
  ;; a thread that finds another draining skips it. Interrupts stay off so
  ;; an escaping handler cannot leave the mutex held.
  (define (close-dropped-sockets!)
    (with-interrupts-disabled
      (when (mutex-acquire guardian-mutex #f)
        (let loop ()
          (let ([cell (socket-guardian)])
            (when cell
              (close-cell! cell)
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
       (check-open 'socket-listen! s)
       (unless (and (fixnum? backlog) (fx<= 0 backlog largest-backlog))
         (assertion-violation 'socket-listen! "not a backlog" backlog))
       (let-values ([(result errno) (c-listen (socket-fd s) backlog)])
         (when (fx< result 0) (system-error 'socket-listen! errno (list s))))
       (cell-wake 'socket-listen! (socket-cell s))
       (descriptor-cell-listening?-set! (socket-cell s) #t)]))

  ;; macOS answers SO_ACCEPTCONN for no Unix socket, so a socket this
  ;; library made listen is known by its cell.
  (define (listening? s)
    (or (descriptor-cell-listening? (socket-cell s))
        (let ([value (make-bytevector 4 0)] [value-length (make-length-cell 4)])
          (let-values ([(result errno) (c-getsockopt (socket-fd s) sol-socket so-acceptconn value value-length)])
            (and (fx= result 0) (fx= 1 (bytevector-s32-native-ref value 0)))))))

  ;; A socket that is not listening is handed to accept at once, which
  ;; refuses it.
  (define (wait-to-accept s)
    (when (listening? s)
      (let ([wake (cell-wake 'socket-accept (socket-cell s))] [fds (make-bytevector 16 0)])
        (bytevector-s32-native-set! fds 0 (socket-fd s))
        (bytevector-s16-native-set! fds 4 pollin)
        (bytevector-s32-native-set! fds 8 (car wake))
        (bytevector-s16-native-set! fds 12 pollin)
        (let-values ([(n errno) (call-retrying-interrupted
                                  (lambda () (with-locked ([address fds]) (c-poll address 2 -1))))])
          (when (fx< n 0) (system-error 'socket-accept errno (list s)))
          (unless (fxzero? (bytevector-s16-native-ref fds 14))
            (system-error 'socket-accept einval (list s)))))))

  ;; The wait and the socket's registration are one section with interrupts
  ;; off, so an escaping handler cannot drop an accepted descriptor; the
  ;; thread still lets others collect while it waits.
  (define (socket-accept s)
    (check-open 'socket-accept s)
    (close-dropped-sockets!)
    (wait-to-accept s)
    (let-values ([(accepted errno)
                  (call-retrying-interrupted
                    (lambda ()
                      (with-interrupts-disabled
                        (let-values ([(fd errno) (c-accept (socket-fd s))])
                          (values (and (fx>= fd 0) (begin (prepare-descriptor! fd) (own-descriptor fd (socket-family s) (socket-type s))))
                                  errno)))))])
      (unless accepted (system-error 'socket-accept errno (list s)))
      accepted))

  ;; The copy is made and handed to its port in one section with interrupts
  ;; off, so the port, which Chez closes when it is closed or collected, is
  ;; its only holder.
  (define (open-port who open s b-mode transcoder)
    (check-open who s)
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
      port))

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

  (define (send-bytes who s bv start)
    (let ([count (bytevector-length bv)])
      (let loop ([sent start])
        (let-values ([(n errno) (call-retrying-interrupted
                                  (lambda ()
                                    (with-locked ([base bv])
                                      (c-sendto (socket-fd s) (+ base sent) (fx- count sent) msg-nosignal 0 0))))])
          (when (fx< n 0) (system-error who errno (list s)))
          (when (fx< (fx+ sent n) count) (loop (fx+ sent n)))))))

  (define (socket-send s bv)
    (check-open 'socket-send s)
    (check-bytevector 'socket-send bv)
    (send-bytes 'socket-send s bv 0))

  (define (filled bv n)
    (if (fx= n (bytevector-length bv)) bv (bytevector-truncate! bv n)))

  (define (received s bv n)
    (if (and (fxzero? n) (not (eq? (socket-type s) 'datagram)))
        (eof-object)
        (filled bv n)))

  (define (socket-receive s size)
    (check-open 'socket-receive s)
    (check-size 'socket-receive size)
    (let ([bv (make-bytevector size)])
      (let-values ([(n errno) (call-retrying-interrupted
                                (lambda ()
                                  (with-locked ([base bv])
                                    (c-recvfrom (socket-fd s) base size 0 0 0))))])
        (when (fx< n 0) (system-error 'socket-receive errno (list s)))
        (received s bv n))))

  (define (milliseconds-until deadline)
    (let ([left (time-difference deadline (current-time 'time-monotonic))])
      (if (< (time-second left) 0)
          0
          (exact (min #x7FFFFFFF (ceiling (+ (* (time-second left) 1000) (/ (time-nanosecond left) 1000000))))))))

  (define (seconds->deadline seconds)
    (let* ([nanoseconds (exact (ceiling (* seconds 1000000000)))]
           [duration (make-time 'time-duration (remainder nanoseconds 1000000000) (quotient nanoseconds 1000000000))])
      (add-duration (current-time 'time-monotonic) duration)))

  ;; Linux never restarts poll after a signal handler runs, so the wait
  ;; starts again with the time left.
  (define (wait who s seconds events)
    (check-open who s)
    (check-seconds who seconds)
    (let ([deadline (and seconds (seconds->deadline seconds))] [fds (make-bytevector 8 0)])
      (bytevector-s32-native-set! fds 0 (socket-fd s))
      (bytevector-s16-native-set! fds 4 events)
      (let retry ()
        (let-values ([(n errno) (with-locked ([address fds])
                                  (c-poll address 1 (if deadline (milliseconds-until deadline) -1)))])
          (cond
            [(fx> n 0) #t]
            [(fxzero? n) #f]
            [(fx= errno eintr) (retry)]
            [else (system-error who errno (list s))])))))

  (define (socket-wait-input s seconds) (wait 'socket-wait-input s seconds pollin))
  (define (socket-wait-output s seconds) (wait 'socket-wait-output s seconds pollout))

  ;; A connection already gone is shut down: macOS refuses to shut down a
  ;; listener, or a socket whose peer has shut the connection down, with
  ;; ENOTCONN, where Linux does it.
  (define (shutdown who s how)
    (check-open who s)
    (let-values ([(result errno) (c-shutdown (socket-fd s) how)])
      (unless (fx= how shut-wr) (wake-acceptors! s))
      (when (and (fx< result 0) (not (fx= errno enotconn)))
        (system-error who errno (list s)))))

  (define (socket-shutdown! s) (shutdown 'socket-shutdown! s shut-rdwr))
  (define (socket-shutdown-input! s) (shutdown 'socket-shutdown-input! s shut-rd))
  (define (socket-shutdown-output! s) (shutdown 'socket-shutdown-output! s shut-wr))

  (define (socket-close! s)
    (unless (socket? s)
      (assertion-violation 'socket-close! "not a socket" s))
    (with-interrupts-disabled (close-cell! (socket-cell s))))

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
    (check-open who s)
    (int-option who (socket-fd s) option))

  (define (buffer-size-set! who s option size)
    (check-open who s)
    (unless (and (fixnum? size) (fx< 0 size #x40000000))
      (assertion-violation who "not a buffer size" size))
    (set-int-option! who s option size))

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
