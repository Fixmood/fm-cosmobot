#!/usr/bin/env python3
"""FM silent cloud sentinel: checks containers, bridges, proxy, and Gemini quota; sends OneBot private alerts on state changes."""
from __future__ import annotations

import argparse
import base64
import json
import os
import re
import socket
import struct
import subprocess
import time
import urllib.request
from pathlib import Path

OWNER_QQ = os.environ.get("FM_OWNER_QQ", "2822751355")
STATE_FILE = Path(os.environ.get("FM_SENTINEL_STATE", "/opt/fm-agy-bridge/sentinel_state.json"))
CONTAINERS = ("fm-admin", "fm-domain", "fm-mihomo", "fm-snowluma")
QUOTA_WARN_PCT = float(os.environ.get("FM_QUOTA_WARN_PCT", "15.0"))
ALERT_COOLDOWN_SEC = int(os.environ.get("FM_SENTINEL_COOLDOWN", "7200"))


def _ws_onebot(payload: dict) -> dict:
    toml_path = Path("/opt/fm-cosmobot/runtime/config.toml")
    raw = toml_path.read_text(encoding="utf-8", errors="ignore") if toml_path.exists() else ""
    m_sec = re.search(r"\[driver\.qq\]([\s\S]*?)(?=\n\[|\Z)", raw)
    sec = m_sec.group(1) if m_sec else raw
    m_host = re.search(r'^host\s*=\s*"([^"]+)"', sec, re.M)
    m_port = re.search(r'^port\s*=\s*(\d+)', sec, re.M)
    m_path = re.search(r'^path\s*=\s*"([^"]+)"', sec, re.M)
    m_tok = re.search(r'^token\s*=\s*"([^"]*)"', sec, re.M)
    host = m_host.group(1) if m_host else "fm-snowluma"
    port = int(m_port.group(1)) if m_port else 3001
    ws_path = m_path.group(1) if m_path else "/"
    token = m_tok.group(1) if m_tok else ""
    try:
        socket.gethostbyname(host)
    except Exception:
        try:
            ip = subprocess.check_output(
                ["docker", "inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", host],
                text=True,
                timeout=4.0,
            ).strip()
            if ip:
                host = ip
        except Exception:
            host = "172.20.0.2"

    key = base64.b64encode(os.urandom(16)).decode("ascii")
    headers = [
        f"GET {ws_path} HTTP/1.1",
        f"Host: {host}:{port}",
        "Upgrade: websocket",
        "Connection: Upgrade",
        f"Sec-WebSocket-Key: {key}",
        "Sec-WebSocket-Version: 13",
    ]
    if token:
        headers.append(f"Authorization: Bearer {token}")
    handshake = ("\r\n".join(headers) + "\r\n\r\n").encode("utf-8")
    sock = socket.create_connection((host, port), timeout=8.0)
    try:
        sock.sendall(handshake)
        buf = b""
        while b"\r\n\r\n" not in buf:
            chunk = sock.recv(2048)
            if not chunk:
                raise RuntimeError("WebSocket handshake closed")
            buf += chunk
        status_line = buf.split(b"\r\n", 1)[0].decode("latin1")
        if "101" not in status_line:
            raise RuntimeError(f"WebSocket handshake failed: {status_line}")

        raw_msg = json.dumps(payload, ensure_ascii=False).encode("utf-8")
        mask = os.urandom(4)
        n = len(raw_msg)
        if n < 126:
            hdr = bytes([0x81, 0x80 | n]) + mask
        elif n < 65536:
            hdr = bytes([0x81, 0x80 | 126]) + struct.pack("!H", n) + mask
        else:
            hdr = bytes([0x81, 0x80 | 127]) + struct.pack("!Q", n) + mask
        sock.sendall(hdr + bytes(b ^ mask[i % 4] for i, b in enumerate(raw_msg)))

        echo = payload.get("echo")
        deadline = time.time() + 6.0
        extra = buf.split(b"\r\n\r\n", 1)[1]
        while time.time() < deadline:
            while len(extra) < 2:
                chunk = sock.recv(4096)
                if not chunk:
                    return {"status": "ok"}
                extra += chunk
            b1, b2 = extra[0], extra[1]
            plen = b2 & 0x7F
            off = 2
            if plen == 126:
                while len(extra) < 4:
                    extra += sock.recv(4096)
                plen = struct.unpack("!H", extra[2:4])[0]
                off = 4
            elif plen == 127:
                while len(extra) < 10:
                    extra += sock.recv(4096)
                plen = struct.unpack("!Q", extra[2:10])[0]
                off = 10
            if b2 & 0x80:
                off += 4
            while len(extra) < off + plen:
                extra += sock.recv(4096)
            body = extra[off:off + plen]
            extra = extra[off + plen:]
            if (b1 & 0x0F) == 0x8:
                break
            if (b1 & 0x0F) == 0x1:
                try:
                    msg = json.loads(body.decode("utf-8", errors="ignore"))
                    if isinstance(msg, dict) and msg.get("echo") == echo:
                        return msg
                except Exception:
                    pass
        return {"status": "ok"}
    finally:
        try:
            sock.close()
        except Exception:
            pass


def send_owner_qq(text: str) -> bool:
    if not text:
        return False
    echo = f"fm-sentinel-{int(time.time() * 1000)}"
    frame = {
        "action": "send_private_msg",
        "params": {"user_id": int(OWNER_QQ), "message": text},
        "echo": echo,
    }
    res = _ws_onebot(frame)
    return res.get("status") == "ok"


def _http_json(url: str, timeout: float = 6.0) -> dict:
    with urllib.request.urlopen(url, timeout=timeout) as resp:
        return json.loads(resp.read().decode("utf-8"))


def collect_issues() -> dict[str, str]:
    """Return mapping of active issue_key -> human-readable Chinese problem description."""
    issues: dict[str, str] = {}

    # 1. Docker containers
    for name in CONTAINERS:
        try:
            st = subprocess.check_output(
                ["docker", "inspect", "-f", "{{.State.Running}}", name],
                stderr=subprocess.STDOUT,
                text=True,
                timeout=5.0,
            ).strip()
            if st != "true":
                issues[f"docker:{name}"] = f"容器 {name} 状态异常（Running={st}）"
        except Exception as exc:
            issues[f"docker:{name}"] = f"容器 {name} 检查失败（{str(exc)[:80]}）"

    # 1b. fmbot.service autonomous core health
    try:
        fh = _http_json("http://172.20.0.1:18800/health", timeout=5.0)
        if not fh.get("ok"):
            issues["service:fmbot"] = "fmbot.service 状态异常"
    except Exception as exc:
        issues["service:fmbot"] = f"fmbot.service 无法访问（{str(exc)[:80]}）"

    # 2. fm-agy-bridge health & quota
    try:
        h = _http_json("http://172.20.0.1:18788/health", timeout=5.0)
        if not (h.get("ok") and h.get("worker_alive")):
            issues["bridge:agy"] = f"fm-agy-bridge 状态异常（worker_alive={h.get('worker_alive')}）"
        fb = h.get("fallback") or {}
        if fb.get("active"):
            issues["bridge:fallback"] = f"主模型已自动切换至兜底档 {fb.get('tier')}（原因：{fb.get('reason') or '配额或上游异常'}）"
    except Exception as exc:
        issues["bridge:agy"] = f"fm-agy-bridge 无法访问（{str(exc)[:80]}）"

    try:
        accs = _http_json("http://172.20.0.1:18788/accounts/status", timeout=8.0)
        for acc in accs.get("accounts") or []:
            if not acc.get("logged_in"):
                continue
            aid = str(acc.get("id") or "acc")
            aname = str(acc.get("name") or aid)
            q = acc.get("quota") or {}
            if not q.get("ok"):
                continue
            p5 = q.get("gemini_5h_pct")
            pw = q.get("gemini_weekly_pct")
            if isinstance(p5, (int, float)) and p5 <= QUOTA_WARN_PCT:
                issues[f"quota:{aid}:5h"] = f"{aname} 5h配额仅剩 {p5:.1f}%（预计 {q.get('gemini_5h_reset_bj') or '?'} 重置）"
            if isinstance(pw, (int, float)) and pw <= QUOTA_WARN_PCT:
                issues[f"quota:{aid}:week"] = f"{aname} 周配额仅剩 {pw:.1f}%（预计 {q.get('gemini_weekly_reset_bj') or '?'} 重置）"
    except Exception:
        pass

    # 3. fm-douyin-bridge health & captcha/QR
    try:
        dh = _http_json("http://172.20.0.1:18789/health", timeout=5.0)
        st = str(dh.get("status") or "")
        if st in ("captcha_required", "waiting_qr", "logged_out"):
            issues["bridge:douyin_auth"] = f"抖音小号登录态需要介入（status={st}：{dh.get('message') or ''}）"
    except Exception as exc:
        issues["bridge:douyin"] = f"fm-douyin-bridge 无法访问（{str(exc)[:80]}）"

    # 3b. fm-bili-bridge health
    try:
        bh = _http_json("http://172.20.0.1:18790/health", timeout=5.0)
        if not bh.get("ok"):
            issues["bridge:bili"] = "fm-bili-bridge 状态异常"
        elif bh.get("has_cookie") and not bh.get("logged_in"):
            issues["bridge:bili_auth"] = "B 站小号 Cookie 已失效，请去管理后台「B站冲浪」重新扫码（免登录公开浏览不受影响）"
    except Exception as exc:
        issues["bridge:bili"] = f"fm-bili-bridge 无法访问（{str(exc)[:80]}）"

    # 4. Proxy health
    try:
        _http_json("http://127.0.0.1:9090/version", timeout=4.0)
        opener = urllib.request.build_opener(urllib.request.ProxyHandler({"http": "http://172.20.0.1:7890", "https": "http://172.20.0.1:7890"}))
        with opener.open(urllib.request.Request("https://www.google.com/generate_204", method="GET"), timeout=6.0) as resp:
            if resp.status not in (200, 204):
                issues["proxy:egress"] = f"代理出口探测异常 HTTP {resp.status}"
    except Exception as exc:
        issues["proxy:egress"] = f"代理节点连通异常（{str(exc)[:80]}）"

    return issues


def load_state() -> dict:
    try:
        if STATE_FILE.exists():
            d = json.loads(STATE_FILE.read_text(encoding="utf-8"))
            if isinstance(d, dict):
                return d
    except Exception:
        pass
    return {"active": {}, "proxy_fail_streak": 0}


def save_state(st: dict) -> None:
    STATE_FILE.parent.mkdir(parents=True, exist_ok=True)
    tmp = STATE_FILE.with_suffix(".tmp")
    tmp.write_text(json.dumps(st, ensure_ascii=False, indent=2), encoding="utf-8")
    os.replace(tmp, STATE_FILE)


def evaluate_and_notify(issues: dict[str, str], dry_run: bool = False) -> dict:
    now = time.time()
    st = load_state()
    active = st.setdefault("active", {})

    # Debounce transient proxy jitters: alert only after 2 consecutive failures
    if "proxy:egress" in issues:
        st["proxy_fail_streak"] = int(st.get("proxy_fail_streak") or 0) + 1
        if st["proxy_fail_streak"] < 2 and "proxy:egress" not in active:
            issues.pop("proxy:egress", None)
    else:
        st["proxy_fail_streak"] = 0

    to_alert: list[str] = []
    for k, msg in issues.items():
        prev = active.get(k)
        if not prev or (now - float(prev.get("ts") or 0)) >= ALERT_COOLDOWN_SEC:
            to_alert.append(msg)
            active[k] = {"ts": now, "msg": msg}

    recovered: list[str] = []
    for k in list(active.keys()):
        if k not in issues:
            recovered.append(str(active[k].get("msg") or k))
            active.pop(k, None)

    sent_alert = False
    sent_recover = False
    if to_alert:
        body = "Fix哥，云服务器哨兵发现异常：\n- " + "\n- ".join(to_alert)
        if not dry_run:
            sent_alert = send_owner_qq(body)
    if recovered:
        body = "Fix哥，以下异常已自动恢复：\n- " + "\n- ".join(recovered)
        if not dry_run:
            sent_recover = send_owner_qq(body)

    save_state(st)
    return {"issues": issues, "alerted": to_alert, "recovered": recovered, "sent_alert": sent_alert, "sent_recover": sent_recover}


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--once", action="store_true")
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--check-ws", action="store_true")
    args = ap.parse_args()

    if args.check_ws:
        res = _ws_onebot({"action": "get_login_info", "params": {}, "echo": "fm-sentinel-ws-check"})
        print("WS_CHECK:", json.dumps(res, ensure_ascii=False))
        return

    issues = collect_issues()
    res = evaluate_and_notify(issues, dry_run=args.dry_run)
    ts = time.strftime("%Y-%m-%d %H:%M:%S", time.localtime())
    print(f"[{ts}] sentinel issues={len(issues)} alerted={len(res['alerted'])} recovered={len(res['recovered'])}", flush=True)
    if res["alerted"] or res["recovered"]:
        print("DETAIL:", json.dumps(res, ensure_ascii=False), flush=True)


if __name__ == "__main__":
    main()
