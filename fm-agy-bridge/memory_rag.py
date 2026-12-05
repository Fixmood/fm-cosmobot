#!/usr/bin/env python3
"""Lightweight local RAG over FM memory notes, skills index, owner work notes, and scoped QQ memories."""
from __future__ import annotations

import re
import time
from pathlib import Path

MEMORY_ROOT = Path("/opt/fm-cosmobot/runtime/memory")
SKILLS_ROOT = Path("/opt/fm-cosmobot/runtime/skills")
WORK_ROOT = Path("/opt/fm-cosmobot/work")
_CACHE: dict = {"ts": 0.0, "chunks": []}
_STOPWORDS = {"这个", "那个", "什么", "怎么", "为什么", "现在", "可以", "没有", "一下", "我们", "你们", "自己", "知道", "觉得", "是不是", "有没有"}


def _tokenize(text: str) -> set[str]:
    low = (text or "").lower()
    tokens: set[str] = set(re.findall(r"[a-z0-9_]{2,}", low))
    for seg in re.findall(r"[\u4e00-\u9fff]{2,}", low):
        if seg not in _STOPWORDS:
            tokens.add(seg)
        for n in (2, 3):
            for i in range(0, max(0, len(seg) - n + 1)):
                g = seg[i : i + n]
                if g not in _STOPWORDS:
                    tokens.add(g)
    return tokens


def _split_chunks(path: Path, scope: str, rel: str) -> list[dict]:
    try:
        raw = path.read_text(encoding="utf-8", errors="ignore").strip()
    except Exception:
        return []
    if not raw:
        return []
    paras = [p.strip() for p in re.split(r"\n\s*\n+", raw) if len(p.strip()) >= 12]
    if not paras:
        paras = [raw[:360]]
    out: list[dict] = []
    for idx, p in enumerate(paras):
        snippet = re.sub(r"\s+", " ", p)[:240]
        toks = _tokenize(snippet)
        if toks:
            out.append({"scope": scope, "source": rel, "idx": idx, "text": snippet, "tokens": toks})
    return out


def _ensure_index() -> list[dict]:
    now = time.time()
    if _CACHE["chunks"] and (now - _CACHE["ts"] < 60.0):
        return _CACHE["chunks"]
    chunks: list[dict] = []
    self_dir = MEMORY_ROOT / "self"
    slang_p = self_dir / "cross_group_slang.md"
    if slang_p.is_file():
        try:
            for s_idx, sl in enumerate(slang_p.read_text(encoding="utf-8", errors="ignore").splitlines()):
                sl_s = sl.strip()
                if sl_s.startswith("- ") and len(sl_s) >= 8:
                    toks = _tokenize(sl_s)
                    if toks:
                        chunks.append({"scope": "self", "source": "self/cross_group_slang.md", "idx": s_idx, "text": sl_s[:220], "tokens": toks})
        except Exception:
            pass
    for fn in ("working.md", "reminders.md", "index.md"):
        p = self_dir / fn
        if p.is_file():
            chunks.extend(_split_chunks(p, "self", f"self/{fn}"))
    notes_dir = self_dir / "notes"
    if notes_dir.is_dir():
        note_files = sorted(
            [p for p in notes_dir.glob("*.md") if not p.name.endswith("_metrics.md") and ".bak-" not in p.name],
            key=lambda p: p.stat().st_mtime,
            reverse=True,
        )[:45]
        for p in note_files:
            chunks.extend(_split_chunks(p, "self", f"self/notes/{p.name}"))
    qq_dir = MEMORY_ROOT / "qq"
    for sub in ("chat", "sender", "group_persona"):
        sd = qq_dir / sub
        if not sd.is_dir():
            continue
        for p in sd.glob("*.md"):
            if ".bak-" in p.name or p.name.startswith("_"):
                continue
            chunks.extend(_split_chunks(p, f"qq:{sub}:{p.stem}", f"qq/{sub}/{p.name}"))
    # Index owner-scoped personal work notes & skills directory
    if WORK_ROOT.is_dir():
        for p in sorted(WORK_ROOT.rglob("*.md"), key=lambda x: x.stat().st_mtime, reverse=True)[:25]:
            if p.stat().st_size <= 64_000:
                chunks.extend(_split_chunks(p, "owner", f"work/{p.relative_to(WORK_ROOT)}"))
    if SKILLS_ROOT.is_dir():
        for p in sorted(SKILLS_ROOT.glob("*/SKILL.md")):
            chunks.extend(_split_chunks(p, "owner", f"skills/{p.parent.name}/SKILL.md")[:2])
    _CACHE["chunks"] = chunks
    _CACHE["ts"] = now
    return chunks


def search_memory(
    query: str,
    chat_id: str = "",
    sender_id: str = "",
    is_owner: bool = False,
    top_k: int = 3,
    max_chars: int = 460,
) -> list[dict]:
    q_tokens = _tokenize(query)
    if len(q_tokens) < 2:
        return []
    allowed_scopes = {"self"}
    if is_owner:
        allowed_scopes.add("owner")
    if chat_id:
        allowed_scopes.add(f"qq:chat:{chat_id}")
        allowed_scopes.add(f"qq:group_persona:{chat_id}")
    if sender_id:
        allowed_scopes.add(f"qq:sender:{sender_id}")

    scored: list[tuple[float, dict]] = []
    for ch in _ensure_index():
        if ch["scope"] not in allowed_scopes:
            continue
        overlap = q_tokens & ch["tokens"]
        if not overlap:
            continue
        score = sum(1.5 if len(t) >= 3 else 1.0 for t in overlap)
        if ch["scope"].startswith("qq:chat:") or ch["scope"] == "owner":
            score *= 1.15
        if score >= 2.0:
            scored.append((score, ch))
    scored.sort(key=lambda x: x[0], reverse=True)
    results: list[dict] = []
    used_chars = 0
    for sc, ch in scored[:top_k]:
        if used_chars + len(ch["text"]) > max_chars and results:
            break
        results.append({"source": ch["source"], "text": ch["text"], "score": round(sc, 2)})
        used_chars += len(ch["text"])
    return results
