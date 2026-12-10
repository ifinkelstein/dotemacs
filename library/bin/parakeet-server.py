# /// script
# requires-python = ">=3.11"
# dependencies = ["parakeet-mlx"]
# ///
"""Resident Parakeet speech-to-text server for whisper.el.

Speaks the whisper.cpp server protocol that whisper.el's `remote' mode
uses: POST multipart/form-data with a `file' field to /inference, get
back {"text": ...}.  Also exposes POST /warmup so Emacs can fault weights
back into active RAM and warm Metal buffers asynchronously while recording.

Run by launchd (~/Library/LaunchAgents/com.ilya.parakeet-server.plist):
    uv run --script parakeet-server.py [--port 8642]
"""

import argparse
import io
import json
import os
import sys
import tempfile
import time
import wave
from email.parser import BytesParser
from email.policy import HTTP
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path

import mlx.core as mx
import numpy as np
from parakeet_mlx import from_pretrained
from parakeet_mlx.audio import get_logmel, load_audio

MODEL_ID = "mlx-community/parakeet-tdt-0.6b-v3"
CACHE_LIMIT_BYTES = 256 * 1024 * 1024
WARM_TTL_SECONDS = 10.0


def log(msg):
    print(f"{time.strftime('%F %T')} {msg}", file=sys.stderr, flush=True)


def uploaded_file(headers, body):
    """Return the bytes of the `file' field in a multipart BODY."""
    ctype = headers.get("Content-Type", "")
    msg = BytesParser(policy=HTTP).parsebytes(
        b"Content-Type: " + ctype.encode() + b"\r\n\r\n"
    )
    boundary = msg.get_param("boundary")
    if not boundary:
        return None
    delim = b"--" + boundary.encode()
    for part in body.split(delim)[1:]:
        if part.startswith(b"--") or b"\r\n\r\n" not in part:
            continue
        head, payload = part.split(b"\r\n\r\n", 1)
        part_hdr = BytesParser(policy=HTTP).parsebytes(
            head.lstrip(b"\r\n") + b"\r\n\r\n"
        )
        if part_hdr.get_param("name", header="content-disposition") == "file":
            return payload[:-2] if payload.endswith(b"\r\n") else payload
    return None


def decode_audio(audio, sample_rate):
    """Decode audio bytes to a 1-D float32 mono MLX array at SAMPLE_RATE.

    Fast-paths uncompressed 16-bit PCM WAV at SAMPLE_RATE directly in memory
    (what whisper.el uploads), falling back to parakeet_mlx.audio.load_audio
    (ffmpeg) for any other container, sample rate, or sample encoding.
    """
    if audio[:4] == b"RIFF" and audio[8:12] == b"WAVE":
        try:
            with wave.open(io.BytesIO(audio), "rb") as w:
                nchannels = w.getnchannels()
                if (
                    w.getcomptype() == "NONE"
                    and w.getsampwidth() == 2
                    and w.getframerate() == sample_rate
                    and nchannels >= 1
                ):
                    pcm = w.readframes(w.getnframes())
                    frame_bytes = 2 * nchannels
                    usable = (len(pcm) // frame_bytes) * frame_bytes
                    if usable > 0 or len(audio) <= 100:
                        samples = np.frombuffer(
                            memoryview(pcm)[:usable], dtype="<i2"
                        )
                        if nchannels == 1:
                            return mx.array(samples).astype(mx.float32) / 32768.0
                        mono = samples.reshape(-1, nchannels).mean(
                            axis=1, dtype=np.float32
                        )
                        return mx.array(mono) / 32768.0
        except wave.Error:
            pass

    with tempfile.NamedTemporaryFile(suffix=".wav") as f:
        f.write(audio)
        f.flush()
        return load_audio(Path(f.name), sample_rate)


def transcribe(model, audio):
    cfg = model.preprocessor_config
    audio_data = decode_audio(audio, cfg.sample_rate)
    duration = len(audio_data) / cfg.sample_rate
    if len(audio_data) < cfg.hop_length:
        return "", duration
    mel = get_logmel(audio_data, cfg)
    text = model.generate(mel)[0].text.strip()
    return text, duration


def warm_up(model):
    """Fault in all weights and warm Metal kernels (including stateful decoder)."""
    cfg = model.preprocessor_config
    silence = mx.zeros((cfg.sample_rate,), dtype=mx.float32)
    mel = get_logmel(silence, cfg)
    model.generate(mel)
    if hasattr(model, "decoder"):
        _, state = model.decoder(mx.array([[0]]), None)
        out, (h, c) = model.decoder(mx.array([[0]]), state)
        mx.eval(out, h, c)


def make_handler(model):
    last_active = [time.monotonic()]

    class Handler(BaseHTTPRequestHandler):
        def reply(self, status, payload):
            data = json.dumps(payload).encode()
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def do_GET(self):
            self.reply(200, {"status": "ok", "model": MODEL_ID})

        def do_POST(self):
            path = self.path.rstrip("/")
            length = int(self.headers.get("Content-Length", 0))
            body = self.rfile.read(length) if length > 0 else b""

            if path == "/warmup":
                if time.monotonic() - last_active[0] < WARM_TTL_SECONDS:
                    return self.reply(200, {"status": "warm", "cached": True})
                t = time.perf_counter()
                try:
                    warm_up(model)
                except Exception as e:
                    log(f"warmup failed: {e!r}")
                    return self.reply(500, {"error": str(e)})
                last_active[0] = time.monotonic()
                elapsed = time.perf_counter() - t
                if elapsed >= 0.25:
                    log(f"warmed up in {elapsed:.2f}s")
                return self.reply(200, {"status": "warm", "cached": False})

            if path != "/inference":
                return self.reply(404, {"error": "not found"})

            t = time.perf_counter()
            audio = uploaded_file(self.headers, body)
            if not audio:
                return self.reply(400, {"error": "no `file' field"})
            try:
                text, duration = transcribe(model, audio)
            except Exception as e:
                log(f"transcription failed: {e!r}")
                return self.reply(500, {"error": str(e)})
            last_active[0] = time.monotonic()
            log(f"{duration:.1f}s audio in {time.perf_counter() - t:.2f}s")
            self.reply(200, {"text": text})

        def log_message(self, *args):
            pass

    return Handler


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--host", default="127.0.0.1")
    parser.add_argument("--port", type=int, default=8642)
    args = parser.parse_args()

    mx.set_cache_limit(CACHE_LIMIT_BYTES)
    model = from_pretrained(MODEL_ID)
    warm_up(model)
    log(f"{MODEL_ID} ready on {args.host}:{args.port} (pid {os.getpid()})")
    HTTPServer((args.host, args.port), make_handler(model)).serve_forever()


if __name__ == "__main__":
    main()
