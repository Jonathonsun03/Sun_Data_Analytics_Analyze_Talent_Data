"""Loopback-only review HTTP interface."""

import json
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

from py_scripts.lib.model_training.review_batches import Reviews


class Handler(BaseHTTPRequestHandler):
    def reply(self, content, mime="application/json", status=200):
        body = content.encode()
        self.send_response(status)
        self.send_header("Content-Type", mime + "; charset=utf-8")
        self.send_header("Cache-Control", "no-store")
        self.send_header("Content-Security-Policy", "default-src 'self'; frame-ancestors 'none'; style-src 'self' 'unsafe-inline'")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def allowed(self):
        port = self.server.server_port
        return self.headers.get("Host") in (f"localhost:{port}", f"127.0.0.1:{port}")

    def do_GET(self):
        files = {"/": ("review.html", "text/html"), "/review.js": ("review.js", "text/javascript")}
        if not self.allowed() or self.path not in files:
            return self.send_error(404)
        name, mime = files[self.path]
        self.reply(Path(__file__).with_name(name).read_text(), mime)

    def do_POST(self):
        if not self.allowed() or self.path != "/api" or self.headers.get("X-Review") != "1":
            return self.send_error(403)
        try:
            size = int(self.headers["Content-Length"])
            if not 0 < size <= 32768:
                return self.send_error(413)
            data = json.loads(self.rfile.read(size))
            with self.server.lock:
                result = self.server.reviews.process(data)
        except Exception as error:
            self.log_error("Review failed: %s", type(error).__name__)
            self.reply(json.dumps({"error": "Request failed. Refresh to check saved progress. For comparison, check CT 106 and retry."}), status=409)
            return
        self.reply(json.dumps(result))


def serve(reviewer, port):
    with ThreadingHTTPServer(("127.0.0.1", port), Handler) as server:
        server.reviews = Reviews(reviewer)
        server.lock = threading.Lock()
        print(f"Review at http://127.0.0.1:{port}", flush=True)
        server.serve_forever()
