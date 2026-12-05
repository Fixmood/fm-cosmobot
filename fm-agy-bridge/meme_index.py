#!/usr/bin/env python3
"""从 cosmobot.sqlite3 提取高频群聊表情包并用 gemini-2.5-flash 打标写入 memes.json。"""
import base64, json, os, sqlite3, subprocess, urllib.request
from pathlib import Path

DB_PATH = Path("/opt/fm-cosmobot/runtime/cosmobot.sqlite3")
MEDIA_ROOT = Path("/opt/fm-cosmobot/runtime")
OUT_PATH = Path("/opt/fm-agy-bridge/memes.json")
PROXY_URL = "http://172.20.0.1:7890"


def _get_agy_token() -> tuple[str, Path]:
    for base in (Path("/opt/fm-agy-accounts/acc2"), Path("/root")):
        tp = base / ".gemini" / "antigravity-cli" / "antigravity-oauth-token"
        if tp.exists():
            try:
                tok = str(((json.loads(tp.read_text()).get("token") or {}).get("access_token")) or "")
                if tok:
                    return tok, base
            except Exception:
                pass
    return "", Path("/root")


def _tag_image(img_bytes: bytes, mime: str, tok: str, base: Path) -> dict | None:
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({"https": PROXY_URL, "http": PROXY_URL}))
    payload = {
        "project": "aicode-consumers",
        "model": "gemini-2.5-flash",
        "request": {
            "contents": [{
                "role": "user",
                "parts": [
                    {"inlineData": {"mimeType": mime, "data": base64.b64encode(img_bytes).decode("ascii")}},
                    {"text": "判断这张图是不是适合QQ群聊斗图的表情包/梗图。如果是，输出纯JSON：{\"ok\":true,\"mood\":\"从[笑死,无语,点赞,加油,摸鱼,委屈,震惊,嘲讽,可爱,吃瓜]选1-2个\",\"desc\":\"10字内描述\"}；如果是纯截图/文字长图/二维码/广告/照片，输出{\"ok\":false}。不要markdown。"},
                ],
            }],
        },
    }
    def call(t: str) -> str:
        req = urllib.request.Request(
            "https://daily-cloudcode-pa.googleapis.com/v1internal:generateContent",
            data=json.dumps(payload).encode("utf-8"),
            headers={"Authorization": "Bearer " + t, "Content-Type": "application/json", "User-Agent": "antigravity/1.5.20"},
            method="POST",
        )
        res = json.loads(opener.open(req, timeout=20).read().decode("utf-8"))
        parts = (((res.get("response") or {}).get("candidates") or [{}])[0].get("content") or {}).get("parts") or []
        return "".join(str(p.get("text") or "") for p in parts).strip()
    try:
        txt = call(tok)
    except Exception as exc:
        if "401" in str(exc):
            env_r = dict(os.environ, HOME=str(base), HTTPS_PROXY=PROXY_URL, HTTP_PROXY=PROXY_URL)
            subprocess.run(["/root/.local/bin/agy", "models"], env=env_r, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=15)
            tp = base / ".gemini" / "antigravity-cli" / "antigravity-oauth-token"
            tok = str(((json.loads(tp.read_text()).get("token") or {}).get("access_token")) or "")
            txt = call(tok)
        else:
            return None
    txt = txt.strip().strip("`")
    if txt.startswith("json"):
        txt = txt[4:].strip()
    try:
        obj = json.loads(txt)
        return obj if isinstance(obj, dict) else None
    except Exception:
        return None


def main() -> None:
    existing = []
    if OUT_PATH.exists():
        try:
            existing = json.loads(OUT_PATH.read_text(encoding="utf-8"))
        except Exception:
            existing = []
    seen = {x.get("file_id") for x in existing if isinstance(x, dict)}

    conn = sqlite3.connect(str(DB_PATH))
    rows = conn.execute("""
        SELECT file_id, mime_type, path, size_bytes
        FROM media_files
        WHERE mime_type IN ('image/webp', 'image/gif')
          AND size_bytes BETWEEN 5000 AND 160000
        ORDER BY last_used_at_unix DESC, created_at_unix DESC
        LIMIT 300
    """).fetchall()

    tok, base = _get_agy_token()
    if not tok:
        print("NO_AGY_TOKEN")
        return

    added = 0
    for fid, mime, rel_path, sz in rows:
        if fid in seen:
            continue
        if len(existing) >= 200 or added >= 100:
            break
        fp = MEDIA_ROOT / rel_path
        if not fp.exists():
            continue
        tag = _tag_image(fp.read_bytes(), mime, tok, base)
        desc_s = str((tag or {}).get("desc") or "表情包")
        if tag and tag.get("ok") and not any(k in desc_s for k in ("键盘","教学","截图","表格","图表","代码","界面","成绩","统计","网页","二维码","双拼","五笔","键位","说明","教程")):
            existing.insert(0, {
                "file_id": fid,
                "media_id": "media:" + fid,
                "mood": str(tag.get("mood") or "吃瓜"),
                "desc": str(tag.get("desc") or "表情包"),
            })
            seen.add(fid)
            added += 1

    existing = existing[:200]
    OUT_PATH.write_text(json.dumps(existing, ensure_ascii=False, indent=2), encoding="utf-8")
    print(f"MEME_INDEX_OK total={len(existing)} added={added}")


if __name__ == "__main__":
    main()
