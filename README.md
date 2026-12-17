# chez-net

Unix-domain sockets for threaded Chez Scheme 10.4.1 on Linux and macOS: listen, accept and connect by path or, on Linux, abstract name, read and write through Chez ports, send datagrams, learn who connected or sent, and pass file descriptors. It binds the C library with `foreign-procedure`; a small C program compiled at build time writes the numbers and struct layouts, which differ between systems and machines.

```scheme
(import (chezscheme) (net) (net unix))

(define path "/run/user/1000/echo")
(define text (make-transcoder (utf-8-codec) (eol-style lf)))

;; A file no server answers on was left by an earlier run.
(define (stale? path)
  (guard (c [(and (socket-error? c) (eq? 'econnrefused (socket-error-errno c))) #t])
    (socket-close! (unix-connect path))
    #f))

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

(when (and (file-exists? path) (stale? path))
  (delete-file path))
(define server (unix-listen path))
(let loop ()
  (let ([client (socket-accept server)])
    (fork-thread (lambda () (guard (c [(i/o-error? c) (void)]) (serve client))))
    (loop)))
```

| Form | What it does |
|---|---|
| `(unix-socket-type name)` | `stream`, `datagram` or `seqpacket` (Linux only), checked when the form is expanded; procedures also take the symbol |
| `(make-unix-socket type)` | a new socket, not yet bound or connected |
| `(unix-socket-pair type)` | two sockets connected to each other, as two values |
| `(unix-socket-bind! s address)` | gives the socket an address: for a path, makes the socket file. The empty address, `""` or `#vu8()`, asks Linux for an unused abstract name, which `unix-socket-address` then reads |
| `(socket-listen! s)`, `(socket-listen! s backlog)` | accepts connections on a bound `stream` or `seqpacket` socket; the backlog defaults to the system's limit, `net.core.somaxconn` on Linux and `kern.ipc.somaxconn` on macOS |
| `(socket-accept s)` | waits for a connection and returns a socket for it |
| `(unix-socket-connect! s address)` | connects to a listening socket, or gives a `datagram` socket its default destination |
| `(unix-listen address)`, `(unix-listen address backlog)` | a `stream` socket bound to `address` and listening |
| `(unix-connect address)` | a `stream` socket connected to `address` |
| `(socket-input-port s)`, `(socket-input-port s b-mode)`, `(socket-input-port s b-mode transcoder)` | a Chez file-descriptor port reading the socket, binary or, given a transcoder, textual; the arguments are those of `open-fd-input-port` |
| `(socket-output-port s ...)` | the same for writing, as `open-fd-output-port` |
| `(socket-send s bytevector)`, `(unix-socket-send-to s bytevector address)` | sends the whole bytevector, as one message on a `datagram` or `seqpacket` socket; with an address, to that address |
| `(socket-receive s size)` | up to `size` bytes as a bytevector, waiting for some; the end-of-file object when a `stream` or `seqpacket` peer has gone, and for an empty `seqpacket` message, which Linux does not tell apart. A message longer than `size` loses the rest |
| `(unix-socket-receive-from s size)` | the same, and the sender's address, as two values |
| `(unix-socket-send-message s bytevector descriptors)`, `(unix-socket-send-message s bytevector descriptors address)` | sends the bytevector with a list of up to 253 open file descriptors, of which the peer gets copies; on a `stream` socket descriptors need at least one byte to travel with |
| `(unix-socket-receive-message s size)` | waits as `socket-receive` and returns a `unix-message`: `unix-message-data` (a bytevector, or the end-of-file object, which comes with no credentials), `unix-message-descriptors` (new close-on-exec descriptors the caller owns and must close; an interrupt handler that escapes as the message arrives loses them, so a caller that must not lose them receives inside its own `with-interrupts-disabled`), `unix-message-sender` (an address or `#f`), `unix-message-credentials` (the sender's `unix-credentials` when the receiver passes credentials, else `#f`) and `unix-message-truncated?` (`#t` when the message was longer than `size`) |
| `(socket-wait-input s seconds)`, `(socket-wait-output s seconds)` | waits until the socket has bytes, a connection to accept or an end to read, or until it has room to send, `seconds` at most, or with no limit when `seconds` is `#f`; `#t` when ready, `#f` when the time ran out |
| `(socket-shutdown-input! s)`, `(socket-shutdown-output! s)`, `(socket-shutdown! s)` | ends the connection for reading, writing, or both, for every holder of the socket and its ports: after `shutdown-output!` the peer reads end of file; after `shutdown-input!` reads here end; `shutdown!` also returns a thread blocked in `socket-accept`. A socket with no connection, or one its peer has shut down, is left as it is |
| `(socket-close! s)` | closes the socket's descriptor; closing twice does nothing. The socket file stays: delete it with `delete-file` |
| `(unix-socket-address s)`, `(unix-socket-peer-address s)` | the socket's own address and its peer's, `#f` when unnamed |
| `(unix-socket-peer-credentials s)` | the peer's `unix-credentials` from when it connected or the pair was made: `unix-credentials-pid`, `-uid`, `-gid`. Raises `enotconn` on a socket with no peer, such as a listener or a `datagram` socket given a default address, and on macOS on any `datagram` socket, which has none there |
| `(socket-send-buffer-size s)`, `(socket-receive-buffer-size s)` and their `-set!` forms | the kernel's buffer sizes in bytes. Linux caps the size asked for at `net.core.wmem_max` (or `rmem_max`), then doubles it. A datagram longer than the send buffer raises `emsgsize` |
| `(unix-socket-pass-credentials? s)`, `(unix-socket-pass-credentials-set! s boolean)` | whether `unix-socket-receive-message` reports each sender's credentials, as `datagram` servers need, since a datagram has no connection to ask; Linux only |
| `(socket-descriptor s)` | the socket's descriptor, still the socket's to close |
| `(descriptor->unix-socket descriptor)` | a socket on an open descriptor, such as one received or inherited; the socket owns it from then on and makes it close-on-exec |
| `(unix-socket-path-limit)` | the longest path, in bytes, a socket can have: 107 on Linux, 103 on macOS |
| `(unix-socket-supported? feature)`, `(unix-socket-feature name)` | whether this system has a feature: `seqpacket`, `abstract-names` or `credentials-passing`, each checked when the form is expanded |
| `unix-socket?`, `unix-message?`, `unix-credentials?`, `socket-error?`, `socket-error-errno` | the predicates, and the name of the error in a `&socket-error` condition |

An address is a string, a file path, or a bytevector of raw path bytes; a bytevector whose first byte is 0 is a name in Linux's abstract namespace, which makes no file. Addresses read back are strings for paths in UTF-8 and bytevectors otherwise. A path holds at most `(unix-socket-path-limit)` bytes and an abstract name 108.

A failed call raises `&socket-error`, a subtype of `&i/o`, whose errno is the error's lowercase name, such as `econnrefused` or `epipe`. A failure about an address also carries R6RS's file condition naming it: `&i/o-file-does-not-exist`, `&i/o-file-protection`, `&i/o-file-already-exists` (`eaddrinuse`) or `&i/o-filename`. Bad arguments and closed sockets raise `&assertion`.

Every descriptor the library makes or adopts is close-on-exec, and writes never raise `SIGPIPE`.

## Closing

A socket and each port made from it hold the connection, each through a descriptor of its own, and the connection lasts until every holder is closed. So close each port and the socket, the socket last, or call `socket-shutdown-output!` for the peer to see the end at once. A holder that is dropped unclosed is closed at a later collection, as Chez closes a dropped port: the library closes dropped sockets when it next makes one. Until then the peer sees no end, so close sockets rather than drop them.

The socket owns its descriptor: keep the socket while you use the number `socket-descriptor` gave, since the collector may close it once the socket is dropped.

A write to a peer that has gone fails in `flush-output-port` or `close-port`, and Chez keeps the port's buffer, so `close-port` fails again and the descriptor stays open, even when the collector reclaims the port. Call `clear-output-port` before `close-port`, as the example's handler does.

## Threads

Accepting, connecting, receiving, sending and waiting let other threads run and collect meanwhile, and so do the ports' reads and writes. A signal that interrupts a call lets the thread's due interrupt handlers run, then the call starts again, with the time left for a wait. One socket may be used by several threads at once for different things: one thread accepting while another shuts the listener down, or a reader thread on the input port and a writer thread on the output port. A port belongs to one thread at a time, as every Chez port does.

Chez cannot interrupt a thread, and closing a socket does not wake a thread blocked on it. To stop such a thread, shut the socket down: a thread in `socket-accept` then raises with `einval`, one receiving or reading gets end of file, one sending raises with `epipe`, and one writing through a port raises an i/o error. Close the socket only after every thread using it has returned, since its number may be reused at once for another file. A thread in `unix-socket-connect!` waits only while the listener's backlog is full, and only the listener accepting or closing ends that wait.

`socket-wait-input` sees only the socket, not a port's buffer: a program that reads through a port asks `input-port-ready?` before it waits.

## Systems

Linux has every feature. macOS has stream and datagram sockets by path, peer credentials and descriptor passing, but no `seqpacket` sockets, abstract names or credentials passed with each message: there `make-unix-socket` and `unix-socket-pair` raise `eprotonosupport` for `seqpacket`, an abstract name or the empty address raises `eprotonosupport`, and the credentials-passing procedures raise `enoprotoopt`. `unix-socket-supported?` answers ahead. The BSDs are not supported.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The build needs a C compiler as `cc`. `(net) (net unix)` includes `build/net/layout.ss`, found beside `src/net/private.sls` or in the working folder, so a build that compiles it elsewhere writes the file with `make layout LAYOUT=src/build/net/layout.ss`. The tests need [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `TEST_DIR`, and make their sockets in a folder of their own under `TMPDIR`. Programs import `(net) (net unix)` with `--libdirs /path/to/chez-net/src::/path/to/chez-net/build/obj/src`. `CAP` prefixes every build and test process.
