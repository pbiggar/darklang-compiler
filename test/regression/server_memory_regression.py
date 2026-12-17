#!/usr/bin/env python3
"""A compiled HTTP server runs in flat memory: many keep-alive requests don't grow it,
and a 1 MB request body is read in one pass."""
import os
import pathlib
import signal
import socket
import subprocess
import sys
import tempfile
import time
import darkc_cache

PROGRAM = """
let handler (req: Stdlib.Http.Request) : Stdlib.Http.Response =
  Stdlib.Http.responseWithText 200L (Stdlib.Int64.toString (Stdlib.Blob.length req.body))

match Stdlib.Cli.__Args.int64 0z with
| Ok port ->
    let config = Stdlib.HttpServer.Config.Config {
        address = "127.0.0.1", port = Stdlib.Net.Port { __port = port }, maxBodyBytes = 4194304L, requestTimeoutMs = None, middleware = [] } in
    (match Stdlib.HttpServer.serve config handler (fun _ -> Stdlib.printLine "LISTENING") with
     | Ok () -> Stdlib.printLine "STOPPED"
     | Error message -> Stdlib.printLine message)
| _ -> Stdlib.printLine "usage: server PORT"
"""


def rss_kb(pid):
    for line in open(f"/proc/{pid}/status"):
        if line.startswith("VmRSS"):
            return int(line.split()[1])


def ask(port, requests, body):
    """Send requests on keep-alive connections (the server closes one after 100); return the last answer."""
    head = f"POST /n HTTP/1.1\r\nHost: a\r\nContent-Length: {len(body)}\r\n\r\n".encode()
    answer, sent, connection = b"", 0, None
    while sent < requests:
        if connection is None or sent % 90 == 0:
            if connection:
                connection.close()
            connection = socket.create_connection(("127.0.0.1", port), timeout=30)
        connection.sendall(head + body)
        data = b""
        while b"\r\n\r\n" not in data:
            data += connection.recv(65536)
        header, answer = data.split(b"\r\n\r\n", 1)
        length = int([l.split(b":")[1] for l in header.split(b"\r\n") if l.lower().startswith(b"content-length")][0])
        while len(answer) < length:
            answer += connection.recv(65536)
        sent += 1
    connection.close()
    return answer


def main():
    if sys.platform != "linux":
        print("server memory regression needs /proc; skipped")
        return
    compiler = str(pathlib.Path(sys.argv[1]).resolve())
    with tempfile.TemporaryDirectory(prefix="dark-server-memory-") as directory:
        root = pathlib.Path(directory)
        cache = darkc_cache.flags(compiler, root)
        (root / "server.dark").write_text(PROGRAM, encoding="utf-8")
        binary = root / "server"
        subprocess.run([compiler, *cache, "-q", "--allow-internal", str(root / "server.dark"), "-o", str(binary)], check=True, timeout=600)
        with socket.socket() as probe:
            probe.bind(("127.0.0.1", 0))
            port = probe.getsockname()[1]
        server = subprocess.Popen([str(binary), str(port)], stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
        try:
            assert server.stdout.readline().strip() == b"LISTENING"
            ask(port, 500, b"")
            before = rss_kb(server.pid)
            assert ask(port, 5000, b"") == b"0"
            after = rss_kb(server.pid)
            assert after <= before + 2048, ("keep-alive requests grow the server", before, after)
            body = b"x" * (1 << 20)
            started = time.time()
            assert ask(port, 3, body) == str(len(body)).encode()
            assert time.time() - started < 10, "a 1 MB body is read in one pass"
            assert rss_kb(server.pid) <= after + 16 * 1024, ("1 MB bodies stay small", rss_kb(server.pid))
        finally:
            server.send_signal(signal.SIGINT)
            server.wait(timeout=30)
    print("A compiled HTTP server runs in flat memory and reads a 1 MB body in one pass")


if __name__ == "__main__":
    main()
