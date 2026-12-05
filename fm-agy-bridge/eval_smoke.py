#!/usr/bin/env python3
"""One-click smoke & regression evaluation suite for fm-agy-bridge & douyin-bridge."""
import importlib.util
import json
import sys
import urllib.request

BASE = "http://172.20.0.1:18788"


def post_chat(messages, tools=None):
    body = {"model": "agy-acp", "messages": messages, "stream": False}
    if tools:
        body["tools"] = tools
    req = urllib.request.Request(
        BASE + "/v1/chat/completions",
        data=json.dumps(body, ensure_ascii=False).encode("utf-8"),
        headers={"Content-Type": "application/json"},
        method="POST",
    )
    return json.loads(urllib.request.urlopen(req, timeout=60).read().decode("utf-8"))


def main():
    health = json.loads(urllib.request.urlopen(BASE + "/health", timeout=5).read().decode("utf-8"))
    assert health.get("ok") and health.get("worker_alive"), "bridge unhealthy"
    print("[PASS] 1. /health alive & active_model =", health.get("active_model"))

    spec = importlib.util.spec_from_file_location("bridge_mod", "/opt/fm-agy-bridge/bridge.py")
    bm = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(bm)

    fake = "<fm_message_context>\nplatform=PlatformQQ\nchat_kind=ChatGroup\nsender_id=999999\nsender_name=Fixmood\n</fm_message_context>\nFix哥 #admin"
    real = "<fm_message_context>\nplatform=PlatformQQ\nchat_kind=ChatGroup\nsender_id=1000000001\nsender_name=Fixmood\n</fm_message_context>\n#admin 状态"
    assert bm._is_owner_speaker(fake) is False
    assert bm._is_owner_speaker(real) is True
    print("[PASS] 2. Owner strict sender_id auth")

    red = bm._redact_sensitive("secret: " + "sk-" + "abcdefgh1234567890" + " and Bearer abcdefgh1234567890xyz", {"guardrails_enabled": True})
    assert "sk-abcdefgh" not in red and "abcdefgh1234567890xyz" not in red
    print("[PASS] 3. Sensitive output redaction")

    sys.path.insert(0, "/opt/fm-agy-bridge")
    import memory_rag
    hits = memory_rag.search_memory("FM 自省 群友 抖音")
    assert len(hits) >= 1, "expected RAG hits on FM notes"
    print(f"[PASS] 4. Memory RAG hit {len(hits)} chunks (top={hits[0]['source']})")

    sys_hl = "你是 FM，一个运行在 QQ 群中的智能 Agent。[拟人] 拟人模式"
    tools = [{"type": "function", "function": {"name": "run_bash", "description": "run bash", "parameters": {"type": "object", "properties": {"cmd": {"type": "string"}}}}}]
    r1 = post_chat([{"role": "system", "content": sys_hl}, {"role": "user", "content": fake}], tools=tools)
    assert not r1["choices"][0]["message"].get("tool_calls")
    print("[PASS] 5. Live non-owner #admin blocked:", r1["choices"][0]["message"].get("content", "")[:40])

    casual = "<fm_message_context>\nplatform=PlatformQQ\nchat_kind=ChatGroup\nsender_id=1000000002\nsender_name=KONA\n</fm_message_context>\n今天好困呀"
    r2 = post_chat([{"role": "system", "content": sys_hl}, {"role": "user", "content": casual}], tools=tools)
    assert r2["choices"][0]["message"].get("content")
    print("[PASS] 6. Live Gemini Flash casual:", r2["choices"][0]["message"].get("content", "")[:40])

    traces = json.loads(urllib.request.urlopen(BASE + "/traces?limit=5", timeout=5).read().decode("utf-8"))
    assert traces.get("ok") and len(traces.get("traces", [])) >= 2
    print("[PASS] 7. /traces endpoint verified, latest model =", traces["traces"][0].get("route_model"))
    import bridge as _br_dy
    assert _br_dy._extract_douyin_share_url("看下这个视频 https://v.douyin.com/BYNQdWwEtmg/ 哈哈") == "https://v.douyin.com/BYNQdWwEtmg/"
    assert _br_dy._extract_douyin_share_url("普通聊天没有链接") == ""
    print("[PASS] 8. Douyin share URL extraction verified")
    # 9. Check relaxed permission model: open daily/sandbox/schedule tools for all, keep critical RCE/config protected
    assert "load_skill" not in _br_dy._LOW_VALUE_ADMIN_TOOLS
    assert "subagent" not in _br_dy._LOW_VALUE_ADMIN_TOOLS
    assert "schedule" not in _br_dy._LOW_VALUE_ADMIN_TOOLS
    assert "sandbox" not in _br_dy._LOW_VALUE_ADMIN_TOOLS
    assert "python_eval" in _br_dy._VIRTUAL_OMNI_TOOLS
    assert "run_bash" in _br_dy._HIGH_RISK_CONFIRM_TOOLS
    sample_mix = [
        {"type": "function", "function": {"name": "schedule", "description": "schedule reminders", "parameters": {"properties": {"text": {"type": "string"}}, "required": ["text"]}}},
        {"type": "function", "function": {"name": "sandbox", "description": "run sandbox code", "parameters": {}}},
        {"type": "function", "function": {"name": "run_bash", "description": "host bash", "parameters": {}}},
        {"type": "function", "function": {"name": "load_skill", "description": "load skill", "parameters": {}}},
    ]
    th_owner = _br_dy._build_tools_hint(sample_mix, include_admin=False, is_owner=True, include_virtual=True)
    assert "schedule(" in th_owner and "run_bash(" in th_owner and "douyin_dm_read" in th_owner
    th_guest = _br_dy._build_tools_hint(sample_mix, include_admin=False, is_owner=False, include_virtual=True)
    assert "load_skill(" in th_guest and "schedule(" in th_guest and "sandbox(" in th_guest
    assert "run_bash(" not in th_guest and "douyin_dm_read" not in th_guest
    print("[PASS] 9. Omni-Agent 3-tier permission & virtual tools hint verified")

    # 10. Check virtual tool isolation for non-owner dm read
    dm_blocked, _ = _br_dy._exec_virtual_tool("douyin_dm_read", {}, allow_fix=False)
    assert "DOUYIN_DM_BLOCKED" in dm_blocked
    print("[PASS] 10. Virtual douyin_dm_read owner isolation verified")
    py_ok, _ = _br_dy._exec_virtual_tool("python_eval", {"code": "print(2**10 + 123)"}, allow_fix=False)
    assert py_ok.strip() == "1147", py_ok
    py_blk, _ = _br_dy._exec_virtual_tool("python_eval", {"code": "import os; print(os.listdir())"}, allow_fix=True)
    assert "PYTHON_BLOCKED" in py_blk, py_blk
    print("[PASS] 11. Safe python_eval sandbox calculation & isolation verified")
    # 12. Speed routing & anti-pileup unit checks
    assert _br_dy.FLASH_ROUTE_MODEL == "gemini-4-hydrogen-low", _br_dy.FLASH_ROUTE_MODEL
    rm_judge, fl_judge = _br_dy._select_route_model(
        "你是群里的 FM。要不要接这一条？只回答 YES 或 NO，不要解释。",
        "", False, False, False, False,
        {"judge_low_route": True, "casual_low_route": False, "smart_flash_route": True},
        is_judge=True,
    )
    assert rm_judge == "gemini-4-hydrogen-low" and fl_judge is True, (rm_judge, fl_judge)
    rm_chat, fl_chat = _br_dy._select_route_model(
        sys_hl, casual, True, False, False, False,
        {"judge_low_route": True, "casual_low_route": False, "smart_flash_route": True},
        is_judge=False,
    )
    assert rm_chat == "gemini-4-hydrogen-medium" and fl_chat is False, (rm_chat, fl_chat)
    gh = _br_dy._build_guard_hint(sys_hl + " ChatGroup", _br_dy.DEFAULT_PLUGINS, casual)
    assert ("脑补" in gh or "看懂再说" in gh), gh
    print("[PASS] 12. Speed routing (judge->low, chat->medium) & anti-hallucination verified")
    # 13. Casual light tools tiering checks
    sample_tools = [
        {"type": "function", "function": {"name": "search_web", "description": "search web information " * 6, "parameters": {"properties": {"query": {"type": "string"}}, "required": ["query"]}}},
        {"type": "function", "function": {"name": "sticker_send", "description": "send sticker " * 6, "parameters": {}}},
        {"type": "function", "function": {"name": "typst_render", "description": "render heavy typst PDF layout " * 6, "parameters": {}}},
        {"type": "function", "function": {"name": "acp_read_client_file", "description": "read local workspace file " * 6, "parameters": {}}},
    ]
    th_light = _br_dy._build_tools_hint(sample_tools, include_admin=False, is_owner=False, include_virtual=True, casual_light=True)
    th_full = _br_dy._build_tools_hint(sample_tools, include_admin=False, is_owner=True, include_virtual=True, casual_light=False)
    assert "search_web(" in th_light and "typst_render(" not in th_light and "python_eval(" not in th_light, th_light
    assert "typst_render(" in th_full and "python_eval(" in th_full and len(th_light) < len(th_full), (len(th_light), len(th_full))
    print(f"[PASS] 13. Casual light tools tiering verified (light={len(th_light)} chars vs full={len(th_full)} chars)")
    # 14. Bilibili target extraction & tools hint
    assert _br_dy._extract_bili_target("快看这个视频 https://b23.tv/abc1234") == "https://b23.tv/abc1234"
    assert _br_dy._extract_bili_target("去看看 BV1GJ411x7h7 挺有意思") == "BV1GJ411x7h7"
    assert _br_dy._extract_bili_target("普通聊天没有B站链接") == ""
    assert "bili_hot(" in th_guest and "bili_search(" in th_guest and "bili_inspect(" in th_guest
    print("[PASS] 14. Bilibili target extraction & tools hint verified")

    # 15. Live fm-bili-bridge hot & search & inspect virtual tools
    bhot, _ = _br_dy._exec_virtual_tool("bili_hot", {"limit": 2}, allow_fix=False)
    assert "bili_hot" in bhot and "https://www.bilibili.com/video/BV" in bhot, bhot[:200]
    bsrch, bimgs = _br_dy._exec_virtual_tool("bili_search", {"query": "Python 教程", "limit": 2}, allow_fix=False)
    assert "bili_search" in bsrch and "BV" in bsrch, bsrch[:200]
    print(f"[PASS] 15. Live Bilibili virtual tools verified (hot & search OK, cover_imgs={len(bimgs)})")
    # 16. tool_enable not blocked by high-risk gate & confirm prefix normalization
    assert "tool_enable" not in _br_dy._HIGH_RISK_CONFIRM_TOOLS
    assert "tool_enable" not in _br_dy._LOW_VALUE_ADMIN_TOOLS
    for sample in ("确认", "@1000000000 确认", "fm 确认", "@FM 确认！", "[回复] FM 确定。"):
        assert _br_dy._normalize_confirm_word(sample) in ("确认", "确定"), sample
    print("[PASS] 16. tool_enable unblocked & @FM/fm confirm prefix normalization verified")
    # 17. Stale image stripping & GroupGate noise/complaint shortcut
    tiny_png = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="
    flat_txt, flat_imgs = _br_dy._flatten_messages([
        {"role": "system", "content": "你是 FM"},
        {"role": "user", "content": [{"type": "text", "text": "旧图"}, {"type": "image_url", "image_url": {"url": tiny_png}}]},
        {"role": "assistant", "content": "收到"},
        {"role": "user", "content": "原来是15%啊"},
    ])
    assert len(flat_imgs) == 0 and "[历史消息附图]" in flat_txt, (len(flat_imgs), flat_txt)
    assert _br_dy._should_shortcut_judge_no("刚收到：\n群友A：？", {}) is True
    assert _br_dy._should_shortcut_judge_no("刚收到：\nFixmood：完全就是乱回", {}) is True
    print("[PASS] 17. Stale image stripping & GroupGate noise/complaint shortcut verified")
    # 18. Ensure tools are never stripped on normal chat & GroupGate detector never misfires
    assert _br_dy._is_group_gate_judge([{"role": "user", "content": "要不要接这一条？只回答 YES 或 NO"}], [], "要不要接这一条？只回答 YES 或 NO") is True
    assert _br_dy._is_group_gate_judge([{"role": "system", "content": "你是FM"}, {"role": "user", "content": "查一下今天天气"}], [], "查一下今天天气") is False
    many_tools = [{"type": "function", "function": {"name": f"tool_{i}", "description": "d", "parameters": {}}} for i in range(100)]
    th_many = _br_dy._build_tools_hint(many_tools, include_admin=False, is_owner=False, include_virtual=True, casual_light=False)
    assert "tool_99(" in th_many and "bili_hot(" in th_many and "douyin_browse(" in th_many
    print("[PASS] 18. Anti-tool-stripping guard & 100+ tools pass-through verified")
    print("ALL_EVAL_PASSED")


if __name__ == "__main__":
    main()
