"""CPU embedding service for Cartulary. Run with nix develop .#embeddings -c python embedder/server.py."""

import hashlib
import json
import os
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from threading import Lock

from fastembed import TextEmbedding
from huggingface_hub import snapshot_download


MODEL = "BAAI/bge-small-en-v1.5"
REPOSITORY = "Qdrant/bge-small-en-v1.5-onnx-Q"
REVISION = "aa8f8b060edb00e03bfdd08813a2949946c8ba55"
ONNX_SHA256 = "51f1bd0addd6e859e42c2c8021a5e5461385bb676a649f4b269aa445449f2431"
MAX_BODY = 8 * 1024 * 1024


def load_model():
    directory = snapshot_download(
        REPOSITORY, revision=REVISION, cache_dir=os.environ.get("CARTULARY_EMBEDDER_CACHE_DIR"),
        allow_patterns=["*.json", "vocab.txt", "model_optimized.onnx"],
    )
    with (Path(directory) / "model_optimized.onnx").open("rb") as stream:
        if hashlib.file_digest(stream, "sha256").hexdigest() != ONNX_SHA256:
            raise RuntimeError("ONNX model failed SHA-256 verification")
    return TextEmbedding(MODEL, specific_model_path=directory, providers=["CPUExecutionProvider"], threads=2)


class Handler(BaseHTTPRequestHandler):
    def reply(self, status, value):
        data = json.dumps(value, allow_nan=False, separators=(",", ":")).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        if self.path == "/healthz":
            self.reply(200, {"status": "ok", "model": MODEL, "revision": REVISION})
        else:
            self.reply(404, {"error": "Unknown route"})

    def do_POST(self):
        if self.path != "/v1/embeddings":
            return self.reply(404, {"error": "Unknown route"})
        try:
            size = int(self.headers.get("Content-Length", "0"))
            if not 0 < size <= MAX_BODY:
                return self.reply(413 if size > MAX_BODY else 400, {"error": "Invalid body length"})
            body = json.loads(self.rfile.read(size))
            if not isinstance(body, dict) or body.get("model") != MODEL:
                return self.reply(400, {"error": "Expected model " + MODEL})
            texts = body.get("input")
            if not isinstance(texts, list) or not all(isinstance(text, str) for text in texts):
                return self.reply(400, {"error": "Expected input array of strings"})
        except (ValueError, RecursionError):
            return self.reply(400, {"error": "Invalid JSON request"})

        try:
            with self.server.model_lock:
                rows = [{"index": i, "embedding": vec.tolist()}
                        for i, vec in enumerate(self.server.model.embed(texts))] if texts else []
        except Exception as exc:
            self.log_error("Embedding failed: %s", exc)
            return self.reply(503, {"error": "Embedding unavailable"})
        self.reply(200, {"data": rows})


def serve(model, host, port):
    with ThreadingHTTPServer((host, port), Handler) as server:
        server.model = model
        server.model_lock = Lock()
        server.serve_forever()


if __name__ == "__main__":
    serve(load_model(), os.environ.get("CARTULARY_EMBEDDER_HOST", "127.0.0.1"),
          int(os.environ.get("CARTULARY_EMBEDDER_PORT", "7979")))
