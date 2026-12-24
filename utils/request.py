#!/usr/bin/env python3
"""Send a raw HTTP request file, curl style.

Examples:
  request.py req.txt
  request.py req.txt -x 127.0.0.1:8080 -k
  request.py req.txt --https -i
  cat req.txt | request.py -
"""

import argparse
import base64
import http.client
import re
import socket
import ssl
import sys
import zlib
from urllib.parse import unquote, urlsplit


class RequestError(Exception):
    pass


class Request:
    def __init__(self, data, force_scheme=None, raw=False):
        data = data.removeprefix(b"\xef\xbb\xbf").lstrip(b"\r\n")
        parts = re.split(rb"\r?\n\r?\n", data, maxsplit=1)
        lines = parts[0].rstrip(b"\r\n").splitlines()
        self.body = parts[1] if len(parts) > 1 else b""

        if not lines:
            raise RequestError("the request file is empty")
        fields = lines[0].split(b" ")
        if len(fields) < 3 or not fields[-1].startswith(b"HTTP/"):
            raise RequestError(f"invalid request line: {lines[0].decode('latin-1')!r}")
        self.method = fields[0]
        self.target = b" ".join(fields[1:-1])
        self.version = fields[-1]
        self.headers = lines[1:]  # kept as is: order, case and duplicates

        self._resolve_destination(force_scheme)
        if self.version.startswith((b"HTTP/2", b"HTTP/3")):
            self.version = b"HTTP/1.1"
        if not raw:
            self._fix_body()

    def header(self, name):
        for line in self.headers:
            key, sep, value = line.partition(b":")
            if sep and key.strip().lower() == name:
                return value.strip()
        return None

    def _resolve_destination(self, force_scheme):
        """Work out scheme, host and port from the request itself."""
        scheme = None
        if re.match(rb"https?://", self.target, re.I):
            url = urlsplit(self.target.decode("latin-1"))
            scheme, authority = url.scheme, url.netloc
            rest = self.target.split(b"://", 1)[1]
            path = re.search(rb"[/?].*", rest, re.S)
            self.target = path.group() if path else b"/"
            if self.target.startswith(b"?"):
                self.target = b"/" + self.target
        else:
            authority = (self.header(b"host") or b"").decode("latin-1")
        if not authority:
            raise RequestError("missing Host header")

        try:
            parsed = urlsplit("//" + authority)
            self.host, port = parsed.hostname, parsed.port
        except ValueError as exc:
            raise RequestError(f"invalid host {authority!r}: {exc}") from exc
        if not self.host:
            raise RequestError(f"invalid host {authority!r}")

        if force_scheme:
            scheme = force_scheme
        elif scheme is None:
            modern = self.version.startswith((b"HTTP/2", b"HTTP/3"))
            scheme = "https" if port == 443 or (modern and port != 80) else "http"
        self.scheme = scheme
        self.port = port or (443 if scheme == "https" else 80)

    def _fix_body(self):
        """Undo what text editors do to bodies and sync Content-Length."""
        if self.header(b"transfer-encoding") is not None:
            return
        declared = self.header(b"content-length")
        if declared is not None and declared == str(len(self.body)).encode():
            return

        if declared is None and not self.body.strip():
            self.body = b""
            return
        self.body = re.sub(rb"\r?\n\Z", b"", self.body)
        content_type = (self.header(b"content-type") or b"").lower()
        if content_type.startswith(b"multipart/") and b"\r\n" not in self.body:
            self.body = self.body.replace(b"\n", b"\r\n") + b"\r\n"

        length = b"Content-Length: %d" % len(self.body)
        if declared is None:
            self.headers.append(length)
        else:
            self.headers = [
                length if h.partition(b":")[0].strip().lower() == b"content-length" else h
                for h in self.headers
            ]

    def head(self, absolute=False, extra=()):
        target = self.target
        if absolute and target.startswith(b"/"):
            host = f"[{self.host}]" if ":" in self.host else self.host
            target = f"{self.scheme}://{host}:{self.port}".encode() + target
        first = b" ".join((self.method, target, self.version))
        return b"\r\n".join([first, *self.headers, *extra]) + b"\r\n\r\n"


class Proxy:
    def __init__(self, value):
        try:
            url = urlsplit(value if "://" in value else "http://" + value)
            self.scheme, self.host = url.scheme.lower(), url.hostname
            self.port = url.port or 1080  # same default as curl
        except ValueError as exc:
            raise RequestError(f"invalid proxy {value!r}: {exc}") from exc
        if self.scheme not in ("http", "socks4", "socks4a", "socks5", "socks5h"):
            raise RequestError(f"unsupported proxy scheme: {self.scheme}")
        if not self.host:
            raise RequestError(f"invalid proxy: {value!r}")
        self.user = unquote(url.username) if url.username is not None else None
        self.password = unquote(url.password or "")

    @property
    def is_http(self):
        return self.scheme == "http"

    def auth_headers(self):
        if self.user is None:
            return []
        token = base64.b64encode(f"{self.user}:{self.password}".encode())
        return [b"Proxy-Authorization: Basic " + token]

    def connect_socks(self, host, port, timeout):
        try:
            import socks
        except ImportError:
            raise RequestError("SOCKS proxies need PySocks: pip install pysocks") from None
        kind = socks.SOCKS5 if self.scheme.startswith("socks5") else socks.SOCKS4
        remote_dns = self.scheme in ("socks5h", "socks4a")
        return socks.create_connection(
            (host, port), timeout, None, kind, self.host, self.port,
            remote_dns, self.user, self.password or None,
        )

    def open_tunnel(self, sock, host, port):
        host = f"[{host}]" if ":" in host else host
        dest = f"{host}:{port}".encode()
        lines = [b"CONNECT " + dest + b" HTTP/1.1", b"Host: " + dest, *self.auth_headers()]
        sock.sendall(b"\r\n".join(lines) + b"\r\n\r\n")
        reply = b""
        while not reply.endswith(b"\r\n\r\n"):
            byte = sock.recv(1)
            if not byte or len(reply) > 65536:
                raise RequestError("proxy closed the connection during CONNECT")
            reply += byte
        status = reply.split(b"\r\n", 1)[0].decode("latin-1")
        if not re.match(r"HTTP/\S+ 2\d\d", status):
            raise RequestError(f"proxy refused CONNECT: {status}")


def connect(req, proxy, insecure, timeout):
    if proxy is None:
        sock = socket.create_connection((req.host, req.port), timeout)
    elif proxy.is_http:
        sock = socket.create_connection((proxy.host, proxy.port), timeout)
        if req.scheme == "https":
            proxy.open_tunnel(sock, req.host, req.port)
    else:
        sock = proxy.connect_socks(req.host, req.port, timeout)

    if req.scheme == "https":
        context = ssl.create_default_context()
        context.set_alpn_protocols(["http/1.1"])
        if insecure:
            context.check_hostname = False
            context.verify_mode = ssl.CERT_NONE
        sock = context.wrap_socket(sock, server_hostname=req.host)
    return sock


def decompress(data, encoding):
    """Decode a compressed body; return it untouched if that is not possible."""
    try:
        for name in reversed([e.strip().lower() for e in encoding.split(",")]):
            if name in ("gzip", "x-gzip"):
                data = zlib.decompressobj(31).decompress(data)
            elif name == "deflate":
                wbits = 15 if data[:1] and data[0] & 0x0F == 8 else -15
                data = zlib.decompressobj(wbits).decompress(data)
            elif name == "br":
                import brotli
                data = brotli.decompress(data)
            elif name == "zstd":
                import zstandard
                data = zstandard.ZstdDecompressor().decompressobj().decompress(data)
            elif name not in ("", "identity"):
                raise ValueError("unknown encoding")
    except ImportError as exc:
        warn(f"body is {encoding} encoded, to decode it: pip install {exc.name}")
    except Exception as exc:
        warn(f"could not decode {encoding} body: {exc}")
    return data


def warn(message):
    print(f"request.py: {message}", file=sys.stderr)


def show(prefix, data):
    for line in data.decode("latin-1").rstrip("\r\n").split("\r\n"):
        print(prefix, line, file=sys.stderr)
    print(prefix.strip(), file=sys.stderr)


def write_body(resp, out, guard_tty):
    encoding = resp.getheader("Content-Encoding")

    def chunks():
        if encoding:
            try:
                data = resp.read()
            except http.client.IncompleteRead as exc:
                warn("response body was cut short")
                data = exc.partial
            yield decompress(data, encoding) if data else data
            return
        while chunk := resp.read1(65536):
            yield chunk
        if resp.length:
            warn(f"response body was cut short, {resp.length} bytes missing")

    for chunk in chunks():
        if guard_tty and b"\0" in chunk:
            warn("binary output, use -o FILE to save it")
            return
        out.write(chunk)
        out.flush()


def run(args):
    if args.file == "-":
        data = sys.stdin.buffer.read()
    else:
        with open(args.file, "rb") as handle:
            data = handle.read()

    req = Request(data, args.scheme, args.raw)
    proxy = Proxy(args.proxy) if args.proxy else None
    plain_proxy = proxy is not None and proxy.is_http and req.scheme == "http"
    head = req.head(plain_proxy, proxy.auth_headers() if plain_proxy else ())

    with connect(req, proxy, args.insecure, args.max_time) as sock:
        if args.verbose:
            via = f" via {args.proxy.rsplit('@', 1)[-1]}" if proxy else ""
            print(f"* {req.scheme}://{req.host}:{req.port}{via}", file=sys.stderr)
            show(">", head)
        sock.sendall(head + req.body)

        resp = http.client.HTTPResponse(sock, method=req.method.decode("latin-1"))
        resp.begin()
        version = "1.0" if resp.version == 10 else "1.1"
        lines = [f"HTTP/{version} {resp.status} {resp.reason}".rstrip()]
        lines += [f"{key}: {value}" for key, value in resp.getheaders()]
        resp_head = ("\r\n".join(lines) + "\r\n\r\n").encode("latin-1", "replace")
        if args.verbose:
            show("<", resp_head)

        out = open(args.output, "wb") if args.output else sys.stdout.buffer
        try:
            if args.include:
                out.write(resp_head)
                out.flush()
            write_body(resp, out, not args.output and sys.stdout.isatty())
        finally:
            if args.output:
                out.close()


def main():
    parser = argparse.ArgumentParser(
        prog="request.py", description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument("file", help="raw HTTP request file, or - for stdin")
    parser.add_argument("-x", "--proxy", metavar="[SCHEME://][USER:PASS@]HOST[:PORT]",
                        help="http, socks4(a) or socks5(h) proxy; default port 1080")
    parser.add_argument("-k", "--insecure", action="store_true",
                        help="do not verify the TLS certificate")
    parser.add_argument("-i", "--include", action="store_true",
                        help="include response headers in the output")
    parser.add_argument("-v", "--verbose", action="store_true",
                        help="show request and response headers on stderr")
    parser.add_argument("-o", "--output", metavar="FILE", help="write the response to FILE")
    parser.add_argument("-m", "--max-time", type=float, default=30, metavar="SECONDS",
                        help="socket timeout (default: 30)")
    parser.add_argument("--raw", action="store_true",
                        help="send body and Content-Length exactly as in the file")
    scheme = parser.add_mutually_exclusive_group()
    scheme.add_argument("--https", dest="scheme", action="store_const", const="https",
                        help="force HTTPS")
    scheme.add_argument("--http", dest="scheme", action="store_const", const="http",
                        help="force plain HTTP")
    args = parser.parse_args()

    try:
        run(args)
    except KeyboardInterrupt:
        return 130
    except BrokenPipeError:
        sys.stderr.close()
        return 0
    except ssl.SSLCertVerificationError as exc:
        warn(f"{exc.verify_message} (use -k to skip verification)")
        return 60
    except (RequestError, OSError, http.client.HTTPException) as exc:
        warn(str(exc) or type(exc).__name__)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
