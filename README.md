# chez-net

TCP and Unix-domain sockets for threaded Chez Scheme 10.4.1 on Linux and macOS. `(net tcp)` and `(net unix)` open sockets. `(net)` accepts connections, moves bytes, makes Chez ports and manages each socket’s lifetime. The library calls the system C library directly.

```scheme
(import (chezscheme) (net) (net tcp))

(let ([listener (tcp-listen "localhost" 0 5)])
  (let-values ([(host port) (tcp-socket-address listener)])
    (let* ([client (tcp-connect host port 5)] [served (socket-accept listener 5)])
      (socket-send client #vu8(1))
      (assert (equal? #vu8(1) (socket-receive served 10 5)))
      (for-each socket-close! (list served client listener)))))
```

## TCP

Hosts are nonempty strings without NUL: host names, IPv4 literals or IPv6 literals without brackets. A remote port is an exact integer from 1 through 65535. Local port 0 asks the system to choose a free port. To listen only on loopback, use `"127.0.0.1"` or `"::1"`.

| Form | Result |
|---|---|
| `(tcp-connect host port [seconds [cancel]])` | A connected stream. Tries the system resolver’s addresses in order until one succeeds or the operation ends. |
| `(tcp-connect-from host port local-host local-port [seconds [cancel]])` | Binds the first matching local address of each family before connecting. |
| `(tcp-bind host port [seconds [cancel]])` | A socket bound with `SO_REUSEADDR`, not listening. Use `socket-listen!` to choose the backlog. |
| `(tcp-listen host port [seconds [cancel]])` | Binds and listens on the first usable address, with the system’s backlog limit. |
| `(tcp-socket-address s)`, `(tcp-socket-peer-address s)` | The actual local or remote numeric address string and port number as two values. A listener has only a local address. |
| `(tcp-socket? s)` | Whether `s` is a TCP socket. |

## Shared operations

| Form | Effect |
|---|---|
| `(socket? s)` | Recognizes both families, including closed sockets. |
| `(socket-listen! s [backlog])` | Starts listening on a bound stream or Unix sequenced-packet socket. The default is the system’s limit. |
| `(socket-accept s [seconds [cancel]])` | Waits for one connection and returns its socket. |
| `(socket-send s bytes [seconds [cancel]])` | Sends the entire bytevector. On failure the peer may already have received a prefix. A Unix datagram or sequenced packet is one message. |
| `(socket-receive s size [seconds [cancel]])` | Waits for some bytes and returns up to `size` as a bytevector. Returns the end-of-file object at stream end. A message longer than `size` loses its tail. An empty datagram gives an empty bytevector; Linux reports an empty sequenced packet as end of file. |
| `(socket-wait-input s seconds [cancel])`, `(socket-wait-output s seconds [cancel])` | Returns `#t` for readiness (including a pending connection or end of file), `#f` on timeout. Pass 0 to check without waiting. These waits see the socket, not data already buffered by a port. |
| `(socket-input-port s [buffer-mode [transcoder]])`, `(socket-output-port s [buffer-mode [transcoder]])` | Independent blocking Scheme ports, binary and block-buffered by default. A transcoder makes a textual port. |
| `(socket-send-buffer-size s)`, `(socket-receive-buffer-size s)` | The kernel buffer sizes in bytes. Their `-set!` forms take `s` and a size. Linux caps and then doubles the requested size. |
| `(socket-descriptor s)` | A borrowed descriptor. Connected streams and listeners are nonblocking. Keep `s` reachable and open for as long as the number is in use. |
| `(socket-shutdown-input! s)`, `(socket-shutdown-output! s)`, `(socket-shutdown! s)` | End reading, writing or both for every holder. Output shutdown lets the peer read the remaining bytes and then end of file. Full shutdown also wakes a blocked accept with `einval`. |
| `(socket-close! s)` | Stops pending shared socket operations and releases the descriptor after its last user leaves. Closing twice does nothing. |

### Timeouts and cancellation

`seconds` is a finite nonnegative duration or `#f` (default, no deadline). One monotonic deadline covers name lookup, all connection attempts or the entire transfer. A zero deadline expires immediately except for the two readiness checks.

`cancel` is `#f` or a token from `(make-socket-cancellation)`. `(socket-cancel! token)` wakes every operation using it. The token stays canceled; use a fresh one for the next attempt. `socket-cancellation?` recognizes tokens. Cancellation leaves an established socket open.

`socket-send` checks cancellation and the deadline before each attempt, including after a wait. If the kernel accepts the remaining bytes during the final attempt, the call succeeds even if cancellation or the deadline intervenes. After a failed send, do not replay the entire bytevector: the peer may already have received a prefix.

Up to eight threads call `getaddrinfo` at once. A canceled or timed-out caller leaves immediately, even while waiting for a slot. A running lookup keeps its slot until the system returns. Its thread frees the result even if nobody waits for it. Literal addresses accepted by `inet_pton` bypass the resolver.

### Ports and readiness

Use `socket-descriptor` for system calls. Socket ports are Scheme adapters, not file ports: `file-port?` returns `#f` and `port-file-descriptor` raises `&assertion`. A read or write waits in the calling thread. Use `socket-receive` and `socket-send` directly when you need a deadline or cancellation. A datagram port treats a zero-byte read as EOF; `socket-receive` returns an empty bytevector for an empty datagram.

While `s` is open, check for buffered bytes before waiting on its socket. For a binary input port `in`:

```scheme
(define (bytes-ready? s in)
  (or (positive? (port-input-count in)) (socket-wait-input s 0)))
```

`input-port-ready?` can report buffered data but may raise an I/O error when a custom port’s buffer is empty. For text, the decoder can hold bytes that `port-input-count` does not count. `lookahead-char` waits for a complete character or EOF without consuming it. Run it on the reader thread if the caller must not block.

`(buffer-mode none)` sends each write immediately. `(buffer-mode line)` flushes textual output on line endings; binary line mode behaves like block mode. `flush-output-port` and `close-port` flush pending output. Chez reports `block` for custom binary ports. For the line and unbuffered text wrappers it reports `none` and `port-transcoder` returns `#f`, even though the underlying port uses the requested transcoder.

### Errors, threads and closing

A failed call raises `&socket-error`, a subtype of `&i/o`. `socket-error?` recognizes it. `socket-error-errno` gives a symbol such as `econnrefused`, `epipe`, `eai-noname`, `etimedout` or `ecanceled`. Unix address failures also carry an R6RS file condition naming the address. Bad arguments and use after close raise `&assertion`.

Use one reader and one writer per connection, including its ports and descriptor copies. A port belongs to one thread at a time. Blocked operations allow other threads to run and collect. The library retries interrupted transfers and waits. Both direct and port writes suppress `SIGPIPE`. Descriptors are close-on-exec. On macOS, setting that flag after creation leaves a window for a concurrent `exec`.

Each port owns a copy of the descriptor. Closing one holder leaves the others open. Use shutdown to interrupt port I/O, then close the ports and socket. After a failed flush, call `clear-output-port` before closing to avoid another write. The library reclaims dropped sockets and port copies after collection when it creates another holder. Close output ports explicitly to send buffered data.

## Unix-domain sockets

An address is a file path string or a bytevector of raw path bytes. A leading zero byte denotes a Linux abstract name, which makes no file. Reading an address gives a string for a UTF-8 path, a bytevector otherwise, or `#f` when unnamed. Closing leaves the socket file in place. Its owner removes it with `delete-file`. A refused connection does not prove the path is a stale socket: it can also name a regular file or a server between bind and listen.

On macOS, `unix-socket-send-message` may raise the stream’s write threshold (`SO_SNDLOWAT`) to keep descriptors with their first data byte. Only the writer should change send options, including through descriptor copies. The library restores the threshold before waiting or sending more bytes. If restoration fails on a live socket after the kernel accepts the descriptors, a completed send still succeeds. The library reports the restoration error on the current error port.

A peer shutting down its input need not wake a blocked Unix stream writer. Linux reports `epipe`. On macOS, use a deadline or cancellation token rather than relying on the peer’s read shutdown to interrupt the write.

Bind before listening to set file permissions with `chmod` before a client can connect. A Unix connect can block on a full backlog until the listener accepts or closes. It has no timeout or cancellation argument: Linux reports `EAGAIN` rather than a pending connection that can be polled.

| Form | Effect |
|---|---|
| `(unix-socket-type name)` | `stream`, `datagram` or `seqpacket` (Linux only), checked when the form is expanded; procedures also take the symbol |
| `(make-unix-socket type)` | a new socket, not yet bound or connected |
| `(unix-socket-pair type)` | two sockets connected to each other, as two values |
| `(unix-socket-bind! s address)` | gives the socket an address: for a path, makes the socket file. The empty address, `""` or `#vu8()`, asks Linux for an unused abstract name, which `unix-socket-address` then reads |
| `(unix-socket-connect! s address)` | connects to a listening socket, or gives a `datagram` socket its default destination |
| `(unix-listen address)`, `(unix-listen address backlog)` | a `stream` socket bound to `address` and listening |
| `(unix-connect address)` | a `stream` socket connected to `address` |
| `(unix-socket-send-to s bytevector address)` | sends to this Unix address |
| `(unix-socket-receive-from s size)` | `socket-receive` and the sender's address, as two values |
| `(unix-socket-send-message s bytevector descriptors)`, `(unix-socket-send-message s bytevector descriptors address)` | sends the bytevector with a list of up to 253 open file descriptors, of which the peer gets copies; on a `stream` socket descriptors need at least one byte to travel with |
| `(unix-socket-receive-message s size)` | waits as `socket-receive` and returns a `unix-message`: `unix-message-data` (a bytevector, or the end-of-file object, which comes with no credentials), `unix-message-descriptors` (new close-on-exec descriptors the caller owns and must close; an interrupt handler that escapes as the message arrives loses them, so a caller that must not lose them receives inside its own `with-interrupts-disabled`), `unix-message-sender` (an address or `#f`), `unix-message-credentials` (the sender's `unix-credentials` when the receiver passes credentials, else `#f`) and `unix-message-truncated?` (`#t` when the message was longer than `size`) |
| `(unix-socket-address s)`, `(unix-socket-peer-address s)` | the socket's own address and its peer's, `#f` when unnamed |
| `(unix-socket-peer-credentials s)` | the peer's `unix-credentials` from when it connected or the pair was made: `unix-credentials-pid`, `-uid`, `-gid`. Raises `enotconn` on a socket with no peer, such as a listener or a `datagram` socket given a default address, and on macOS on any `datagram` socket, which has none there |
| `(unix-socket-pass-credentials? s)`, `(unix-socket-pass-credentials-set! s boolean)` | whether `unix-socket-receive-message` reports each sender's credentials, as `datagram` servers need, since a datagram has no connection to ask; Linux only |
| `(descriptor->unix-socket descriptor)` | Takes ownership of a received or inherited descriptor and makes it close-on-exec. Streams and listeners must already be nonblocking. Datagrams and connected sequenced-packet sockets must be blocking. A mode mismatch raises `&assertion` without changing flags or taking ownership. |
| `(unix-socket-path-limit)` | the longest path, in bytes, a socket can have: 107 on Linux, 103 on macOS |
| `(unix-socket-supported? feature)`, `(unix-socket-feature name)` | whether this system has a feature: `seqpacket`, `abstract-names` or `credentials-passing`, each checked when the form is expanded |
| `unix-socket?`, `unix-message?`, `unix-credentials?` | predicates for Unix sockets, messages and credentials |

`make-unix-socket` starts with a blocking descriptor. Complete `unix-socket-connect!` or `socket-listen!` before duplicating or passing it. A successful stream connect or listen sets nonblocking mode once. Stream pairs and accepted streams are nonblocking from the start. An adopted nonblocking stream cannot be used for a blocking connect. To pass a sequenced-packet listener, call `socket-listen!` before passing it. An adopted blocking sequenced-packet socket cannot switch to listening. Never change the mode on a shared descriptor: duplicates and descriptors passed to another process share it.

Linux has every feature. macOS has stream and datagram sockets by path, peer credentials and descriptor passing, but no `seqpacket` sockets, abstract names or credentials passed with each message: there `make-unix-socket` and `unix-socket-pair` raise `eprotonosupport` for `seqpacket`, an abstract name or the empty address raises `eprotonosupport`, and the credentials-passing procedures raise `enoprotoopt`. `unix-socket-supported?` answers ahead. The BSDs are not supported.

```scheme
(import (chezscheme) (net) (net unix))

(define path "/run/user/1000/echo")
(define text (make-transcoder (utf-8-codec) (eol-style lf)))

(define (serve client)
  (let ([in (socket-input-port client (buffer-mode block) text)]
        [out (socket-output-port client (buffer-mode block) text)])
    (dynamic-wind
      void
      (lambda ()
        (let ([uid (unix-credentials-uid (unix-socket-peer-credentials client))])
          (put-string out (format "hello, user ~a: ~a\n" uid (get-line in)))
          (flush-output-port out)))
      (lambda ()
        (clear-output-port out)
        (close-port out)
        (close-port in)
        (socket-close! client)))))

(define server (unix-listen path))
(let loop ()
  (let ([client (socket-accept server)])
    (fork-thread (lambda () (guard (c [(i/o-error? c) (void)]) (serve client))))
    (loop)))
```

## Build and test

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

`CC` compiles the layout generator against local system headers. Tests use [chez-test](https://github.com/jaybonthius/chez-test) beside this repository or at `TEST_DIR`, and Python 3’s standard library. Use `--libdirs /path/to/chez-net/src::/path/to/chez-net/build/obj/src` to import the compiled libraries.

For an installation that compiles imports outside the source tree, run `make -s layout LAYOUT=src/net/build/net/layout.ss` in the checkout. The including libraries live in `src/net`. Pair source directory `src` with object directory `build/obj/src` and enable `compile-imported-libraries`. `make consumer` checks compilation and an object-only load.

### Behaviour checked

| Reference | Tests |
|---|---|
| [SRFI 106](https://srfi.schemers.org/srfi-106/srfi-106.html) socket operations, [Racket TCP](https://docs.racket-lang.org/reference/tcp.html) addresses and [Java Socket](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/net/Socket.html) half-close | `tcp-test.sps`, `stream-test.sps`, `cancel-test.sps`: stream transfers, deadlines, port ownership, interrupts, shutdown and concurrent close. |
| [Go’s system resolver](https://go.dev/src/net/cgo_unix.go) and [POSIX getaddrinfo](https://pubs.opengroup.org/onlinepubs/9799919799/functions/getaddrinfo.html) | `resolver.ss` holds system calls across cancellation and collection, counts results freed and checks address fallback and exit. `peer.py` compares resolver order and both ends of loopback connections with Python. |
| [Unix sockets](https://man7.org/linux/man-pages/man7/unix.7.html) and [Python socket](https://docs.python.org/3/library/socket.html) | `messages-test.sps`, `errors-test.sps`, `lifetime-test.sps`, `layout-test.sps`: credentials, messages, descriptor passing, permissions, error conditions and system differences. |
