import os
import socket
import struct
import subprocess
import tempfile


def exchange(conn):
    with conn:
        conn.settimeout(10)
        with conn.makefile('rb') as incoming:
            assert incoming.read() == bytes([11]) * 1048576
        conn.sendall(bytes([17]) * 1048576)
        conn.shutdown(socket.SHUT_WR)


def endpoint(child):
    host, port = child.stdout.readline().split()
    return host, int(port)


def compare(family, host, path):
    print(f'RUN tests/interop.sps ({host})', flush=True)
    addresses = [ai[4][0] for ai in socket.getaddrinfo(
        'localhost', 0, socket.AF_UNSPEC, socket.SOCK_STREAM, socket.IPPROTO_TCP)]
    with socket.socket(family) as server, socket.socket(socket.AF_UNIX) as unix:
        for listener, address in [(server, (host, 0)), (unix, path)]:
            listener.settimeout(10)
            listener.bind(address)
            listener.listen()
        cmd = [os.environ['SCHEME'], '--libdirs', 'build/obj/src', '--program',
               'build/obj/tests/interop.so', host, str(server.getsockname()[1]), path]
        with subprocess.Popen(cmd, stdout=subprocess.PIPE, text=True) as child:
            try:
                assert child.stdout.readline().split() == addresses
                conn, peer = server.accept()
                assert endpoint(child) == peer[:2]
                assert endpoint(child) == server.getsockname()[:2]
                exchange(conn)
                dest = endpoint(child)
                assert dest[0] == host
                conn = socket.create_connection(dest, timeout=10)
                assert endpoint(child) == conn.getsockname()[:2]
                exchange(conn)
                with socket.create_connection(dest, timeout=10) as reset:
                    assert reset.recv(1) == bytes([1])
                    reset.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack('ii', 1, 0))
                exchange(unix.accept()[0])
                assert child.wait(timeout=10) == 0
            finally:
                if child.poll() is None:
                    child.kill()


for family, host in [(socket.AF_INET, '127.0.0.1'), (socket.AF_INET6, '::1')]:
    with tempfile.TemporaryDirectory(dir='build') as folder:
        compare(family, host, os.path.join(folder, 'peer'))
