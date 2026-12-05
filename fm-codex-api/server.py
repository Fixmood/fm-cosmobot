import base64
import hmac
import re
from email import policy
from email.parser import BytesParser
import json
import os
import subprocess
import tempfile
import threading
import time
import uuid
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from codex_quota import quota
from codex_tools import CodexError, codex_chat, format_codex_model_hint, list_codex_models, load_codex_model_cfg, prepare_chat, save_codex_model_cfg

TOKEN = os.environ["FM_CODEX_TOKEN"]
MODEL = "fm-codex"
IMAGE_SLOTS = threading.BoundedSemaphore(1)
QUOTA_SLOT = threading.BoundedSemaphore(1)
SLOTS = threading.BoundedSemaphore(2)


class Handler(BaseHTTPRequestHandler):
    def reply(self, status, data):
        body = json.dumps(data, ensure_ascii=False).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def error(self, status, message):
        self.reply(status, {"error": {"message": message}})

    def do_GET(self):
        if self.path == "/v1/model-config":
            if not hmac.compare_digest(self.headers.get("Authorization", "").encode(), f"Bearer {TOKEN}".encode()):
                return self.error(401, "Unauthorized")
            return self.reply(200, {"ok": True, **load_codex_model_cfg(), "available_models": list_codex_models()})
        if self.path != "/v1/codex/quota":
            return self.error(404, "Unknown endpoint")
        if not hmac.compare_digest(self.headers.get("Authorization", "").encode(), f"Bearer {TOKEN}".encode()):
            return self.error(401, "Unauthorized")
        if not QUOTA_SLOT.acquire(blocking=False):
            return self.error(429, "Codex quota lookup is busy")
        try:
            data = quota()
        except (ValueError, KeyError, TypeError, OSError, OverflowError):
            return self.error(502, "Codex quota unavailable")
        finally:
            QUOTA_SLOT.release()
        self.reply(200, data)

    def do_POST(self):
        if self.path == "/v1/model-config":
            if not hmac.compare_digest(self.headers.get("Authorization", "").encode(), f"Bearer {TOKEN}".encode()):
                return self.error(401, "Unauthorized")
            try:
                size = int(self.headers.get("Content-Length", "0"))
                body = json.loads(self.rfile.read(min(size, 65536)))
                saved = save_codex_model_cfg(body.get("model") or body.get("model_id") or "", body.get("effort") or "")
                return self.reply(200, {"ok": True, **saved})
            except Exception as exc:
                return self.error(400, str(exc))
        if self.path not in {"/v1/chat/completions", "/v1/images/generations", "/v1/images/edits"}:
            return self.error(404, "Unknown endpoint")
        if not hmac.compare_digest(self.headers.get("Authorization", "").encode(), f"Bearer {TOKEN}".encode()):
            return self.error(401, "Unauthorized")
        if self.path.startswith("/v1/images/"):
            return self.do_image()
        try:
            size = int(self.headers.get("Content-Length", "0"))
            if not 0 < size <= 17 * 1024 * 1024:
                return self.error(413, "Invalid request size")
            self.connection.settimeout(15)
            request = json.loads(self.rfile.read(size))
            if not isinstance(request, dict) or request.get("model") != MODEL:
                return self.error(400, "Unknown model")
            messages = request["messages"]
            if request.get("tools") or any(
                isinstance(message, dict) and (
                    message.get("role") == "tool" or message.get("tool_calls") or isinstance(message.get("content"), list)
                )
                for message in messages
            ):
                return self.do_tool_chat(request)
            if not isinstance(messages, list) or not messages:
                return self.error(400, "Expected messages")
            if any(not isinstance(m, dict) or not isinstance(m.get("content"), str)
                   or m.get("role") not in {"system", "developer", "user", "assistant"} for m in messages):
                return self.error(400, "This model supports text chat only")
        except (ValueError, KeyError, TimeoutError):
            return self.error(400, "Invalid request")
        if not SLOTS.acquire(blocking=False):
            return self.error(429, "Codex is busy")
        try:
            with tempfile.TemporaryDirectory() as directory:
                output = Path(directory) / "answer"
                prompt = ("Reply to the latest user message as the chat assistant. "
                          "Use the conversation instructions and history below. "
                          "Only reply in text. Do not use or claim to use tools.\n"
                          + json.dumps(messages, ensure_ascii=False))
                mcfg = load_codex_model_cfg()
                prompt = format_codex_model_hint(mcfg) + prompt
                subprocess.run(
                    ["/usr/local/bin/codex",
                     "-c", f'model="{mcfg["model"]}"',
                     "-c", f'model_reasoning_effort="{mcfg["effort"]}"',
                     "-c",
                     "model_instructions_file=/opt/fm-codex-api/chat-instructions.txt",
                     "--disable", "shell_snapshot", "-a", "never", "exec", "--ephemeral",
                     "--sandbox", "read-only", "--skip-git-repo-check",
                     "-C", directory, "-o", str(output), "-"],
                    input=prompt.encode(), stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL, timeout=75, check=True,
                )
                answer = output.read_text(encoding="utf-8")
        except subprocess.TimeoutExpired:
            return self.error(504, "Codex timed out")
        except (subprocess.CalledProcessError, OSError):
            return self.error(502, "Codex failed")
        finally:
            SLOTS.release()
        base = {"id": f"chatcmpl-{uuid.uuid4().hex}", "created": int(time.time()), "model": MODEL}
        if not request.get("stream"):
            return self.reply(200, dict(base, object="chat.completion", choices=[
                {"index": 0, "message": {"role": "assistant", "content": answer}, "finish_reason": "stop"}
            ]))
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        for delta, reason in (({"role": "assistant", "content": answer}, None), ({}, "stop")):
            event = dict(base, object="chat.completion.chunk", choices=[
                {"index": 0, "delta": delta, "finish_reason": reason}
            ])
            self.wfile.write(f"data: {json.dumps(event, ensure_ascii=False)}\n\n".encode())
        self.wfile.write(b"data: [DONE]\n\n")


    def do_tool_chat(self, request):
        try:
            prepared = prepare_chat(request)
        except (KeyError, TypeError, AttributeError, ValueError):
            return self.error(400, "Invalid tool chat request")
        if not SLOTS.acquire(blocking=False):
            return self.error(429, "Codex is busy")
        try:
            answer, calls = codex_chat(*prepared)
        except (CodexError, OSError, ValueError, KeyError):
            return self.error(502, "Codex tool chat failed")
        finally:
            SLOTS.release()
        base = {"id": f"chatcmpl-{uuid.uuid4().hex}", "created": int(time.time()), "model": MODEL}
        reason = "tool_calls" if calls else "stop"
        message = {"role": "assistant", "content": answer}
        if calls:
            message["tool_calls"] = calls
        if not request.get("stream"):
            return self.reply(200, dict(base, object="chat.completion", choices=[
                {"index": 0, "message": message, "finish_reason": reason}
            ]))
        if calls:
            message["tool_calls"] = [dict(call, index=index) for index, call in enumerate(calls)]
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        for delta, finish_reason in ((message, None), ({}, reason)):
            event = dict(base, object="chat.completion.chunk", choices=[
                {"index": 0, "delta": delta, "finish_reason": finish_reason}
            ])
            self.wfile.write(f"data: {json.dumps(event, ensure_ascii=False)}\n\n".encode())
        self.wfile.write(b"data: [DONE]\n\n")

    def do_image(self):
        edit = self.path.endswith("/edits")
        try:
            size = int(self.headers.get("Content-Length", "0"))
            if not 0 < size <= 12 * 1024 * 1024:
                return self.error(413, "Invalid image request size")
            self.connection.settimeout(20)
            body = self.rfile.read(size)
            fields, uploads = {}, []
            if edit:
                content_type = self.headers["Content-Type"] or ""
                if not content_type.lower().startswith("multipart/form-data;"):
                    return self.error(415, "Expected multipart form")
                message = BytesParser(policy=policy.default).parsebytes(
                    f"Content-Type: {content_type}\r\n\r\n".encode("ascii") + body
                )
                for part in message.iter_parts():
                    name = part.get_param("name", header="content-disposition")
                    data = part.get_payload(decode=True)
                    if name in {"image", "image[]"}:
                        uploads.append(data)
                    elif name == "mask":
                        return self.error(400, "Mask editing is unavailable")
                    elif name in {"model", "prompt", "size", "quality", "background", "stream"}:
                        fields[name] = data.decode()
            else:
                fields = json.loads(body)
                if not isinstance(fields, dict):
                    return self.error(400, "Invalid image request")
            prompt = fields.get("prompt")
            if fields.get("model") != "fm-codex-image" or not isinstance(prompt, str) or not 0 < len(prompt.strip()) <= 16000:
                return self.error(400, "Invalid image model or prompt")
            if edit and not 1 <= len(uploads) <= 4:
                return self.error(400, "Expected one to four input images")
            if any(not data or not (data.startswith((b"\x89PNG\r\n\x1a\n", b"\xff\xd8\xff", b"GIF87a", b"GIF89a")) or data[:4] == b"RIFF" and data[8:12] == b"WEBP") for data in uploads):
                return self.error(400, "Unsupported input image")
        except (ValueError, TypeError, TimeoutError):
            return self.error(400, "Invalid image request")
        if not IMAGE_SLOTS.acquire(blocking=False):
            return self.error(429, "Codex image generation is busy")
        try:
            with tempfile.TemporaryDirectory() as directory:
                command = ["/usr/local/bin/codex", "-a", "never", "exec", "--json",
                           "--ephemeral", "--sandbox", "read-only", "--skip-git-repo-check",
                           "-C", directory]
                for index, data in enumerate(uploads):
                    source = Path(directory) / f"source-{index}"
                    source.write_bytes(data)
                    command.extend(["--image", str(source)])
                instruction = ("Use the built-in image generation tool. Generate exactly one image"
                               + (" by editing the attached image(s)." if edit else ".")
                               + " Do not generate images with code.\n" + prompt)
                result = subprocess.run(command + ["-"], input=instruction.encode(), stdout=subprocess.PIPE,
                                        stderr=subprocess.DEVNULL, timeout=165, check=True)
                thread = None
                completed = False
                for line in result.stdout.splitlines():
                    event = json.loads(line)
                    if event.get("type") == "thread.started":
                        thread = event.get("thread_id")
                    completed |= event.get("type") == "turn.completed"
                if not completed or not isinstance(thread, str) or not re.fullmatch(r"[0-9a-f-]{36}", thread):
                    return self.error(502, "Codex image turn did not complete")
                folder = Path.home() / ".codex" / "generated_images" / thread
                images = sorted(folder.glob("*.png"), key=lambda file: file.stat().st_mtime, reverse=True)
                if not images or images[0].stat().st_size > 12 * 1024 * 1024:
                    return self.error(502, "Codex did not return a usable image")
                image = base64.b64encode(images[0].read_bytes()).decode("ascii")
                for file in images:
                    file.unlink()
                folder.rmdir()
        except subprocess.TimeoutExpired:
            return self.error(504, "Codex image generation timed out")
        except (subprocess.CalledProcessError, OSError, ValueError):
            return self.error(502, "Codex image generation failed")
        finally:
            IMAGE_SLOTS.release()
        if fields.get("stream") not in (True, "true"):
            return self.reply(200, {"created": int(time.time()), "data": [{"b64_json": image}]})
        event = {"type": "image_edit.completed" if edit else "image_generation.completed", "b64_json": image}
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        self.wfile.write(f"data: {json.dumps(event)}\n\ndata: [DONE]\n\n".encode())

ThreadingHTTPServer(("172.20.0.1", 18787), Handler).serve_forever()
