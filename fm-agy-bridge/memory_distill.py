#!/usr/bin/env python3
"""全量深度挖掘 + 每日增量蒸馏：61+ 核心群友档案与高密度【跨群黑话/外号/机器人生态/历史名梗词典】。"""
from __future__ import annotations

import argparse
import json
import re
import sqlite3
import time
import urllib.request
from collections import defaultdict
from pathlib import Path

DB_PATH = Path("/opt/fm-cosmobot/runtime/cosmobot.sqlite3")
MEM_ROOT = Path("/opt/fm-cosmobot/runtime/memory")
OUT_PROFILES = MEM_ROOT / "qq/sender_profiles.json"
OUT_SLANG = MEM_ROOT / "self/cross_group_slang.md"
STATE_PATH = MEM_ROOT / "qq/.distill_state.json"
PROXY_URL = "http://172.20.0.1:7890"

NOISE_RE = re.compile(
    r"^(?:第\d+段|〖发文〗|散\d+|\d+字|<cosmobot:forwarded_msg>|\[QQ红包\]|\[图片\]$)",
    re.IGNORECASE,
)
CLUE_KW = (
    "我叫", "叫我", "外号", "老家", "我家", "网名", "我在", "我是",
    "河南", "云南", "广西", "北京", "广东", "上海", "江苏", "浙江",
    "四川", "湖北", "湖南", "安徽", "山东", "福建", "重庆", "漯河",
)
SLANG_KW = (
    "什么意思", "啥意思", "外号", "当家", "黑话", "热梗", "穿甲", "破甲",
    "叫什么", "是谁", "老家", "缩写", "为什么叫", "代称", "怎么叫", "别名",
    "赛文", "跟打", "牛杯", "虎码", "魔然", "讨封", "退群", "小黑屋",
)
# 过滤常见通用词汇与纯数字，只留真正可能是群内黑话/缩写/专有词的高频 token
COMMON_STOP = {
    "什么", "不是", "这个", "那个", "没有", "可以", "现在", "知道", "一下", "我们", "你们", "自己",
    "觉得", "是不是", "有没有", "就是", "还是", "怎么", "为什么", "因为", "所以", "如果", "但是",
    "已经", "一直", "出来", "起来", "这么", "那么", "很多", "多少", "一个", "一样", "可能", "应该",
    "不能", "不要", "需要", "然后", "虽然", "不过", "哈哈", "哈哈哈", "确实", "来了", "去了",
    "好了", "不行", "看看", "真的", "感觉", "时候", "问题", "今天", "昨天", "明天", "晚上",
    "早上", "中午", "下午", "小时", "分钟", "时间", "东西", "地方", "手机", "电脑", "工作",
    "朋友", "大家", "别人", "群里", "聊天", "消息", "发了", "收到", "开始", "结束", "继续",
    "直接", "正常", "完全", "基本", "一般", "比较", "非常", "特别", "其实", "大概", "好像",
    "居然", "竟然", "原来", "以后", "之前", "最近", "刚才", "马上", "已经", "这里", "那里",
    "https", "http", "www", "com", "cn", "org", "net", "html", "png", "jpg", "jpeg", "gif",
    "webp", "json", "true", "false", "null", "none", "test", "ok", "yes", "no", "id",
}


def _get_agy_token() -> tuple[str, Path]:
    for base in (Path("/opt/fm-agy-accounts/acc2"), Path("/root")):
        tp = base / ".gemini" / "antigravity-cli" / "antigravity-oauth-token"
        if tp.exists():
            try:
                tok = str(((json.loads(tp.read_text(encoding="utf-8")).get("token") or {}).get("access_token")) or "")
                if tok:
                    return tok, base
            except Exception:
                pass
    return "", Path("/root")


def _call_flash(prompt: str, tok: str, timeout: float = 45.0) -> str:
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({"https": PROXY_URL, "http": PROXY_URL}))
    payload = {
        "project": "aicode-consumers",
        "model": "gemini-2.5-flash",
        "request": {
            "contents": [{"role": "user", "parts": [{"text": prompt}]}],
            "generationConfig": {"temperature": 0.2},
        },
    }
    req = urllib.request.Request(
        "https://daily-cloudcode-pa.googleapis.com/v1internal:generateContent",
        data=json.dumps(payload, ensure_ascii=False).encode("utf-8"),
        headers={
            "Authorization": "Bearer " + tok,
            "Content-Type": "application/json",
            "User-Agent": "antigravity/1.5.20",
        },
        method="POST",
    )
    res = json.loads(opener.open(req, timeout=timeout).read().decode("utf-8"))
    parts = (((res.get("response") or {}).get("candidates") or [{}])[0].get("content") or {}).get("parts") or []
    return "".join(str(p.get("text") or "") for p in parts).strip()


def _clean_line(s: str, max_len: int = 85) -> str:
    t = re.sub(r"\s+", " ", (s or "")).strip()
    return (t[:max_len] + "…") if len(t) > max_len else t


def _is_usable(txt: str) -> bool:
    t = (txt or "").strip()
    if len(t) < 2 or len(t) > 220:
        return False
    if NOISE_RE.search(t) or "-----第" in t or ("码表" in t[:8] and len(t) > 90):
        return False
    return True


def _summarize_sender(sid: str, names: list[str], self_clues: list[str], peer_clues: list[str], samples: list[str], old_prof: str, tok: str) -> str:
    prompt = (
        f"QQ号: {sid}\n"
        f"用过的群名片/昵称: {', '.join(names) if names else sid}\n"
        f"{('旧档案: ' + old_prof) if old_prof else ''}\n"
        "【本人提到的身份/外号/地域线索】\n" + ("\n".join(f"- {x}" for x in self_clues) or "- 无") + "\n"
        "【别人对其称呼/回复互动】\n" + ("\n".join(f"- {x}" for x in peer_clues) or "- 无") + "\n"
        "【跨越历史与近期的日常发言】\n" + ("\n".join(f"- {x}" for x in samples) or "- 无") + "\n\n"
        "请从以上证据中提炼此人的核心档案，严格输出 1 行（不超过 95 字、纯文本、不要 markdown/客套）：\n"
        "格式示例：外号：xx/yy｜地域或身份：xx（仅确定才写）｜特点与梗：xxx。\n"
        "要求：1) 别人叫过的外号（如穗心、五当家等）务必写入外号；2) 只写有明确证据的内容，不编造；3) 若是纯粹发广告或报数脚本回复 SKIP。"
    )
    return _call_flash(prompt, tok)


def _extract_full_slang(
    rows_all: list[tuple],
    last_msg_id: int,
    full_mode: bool,
    profiles: dict,
    tok: str,
) -> str:
    cur_slang = OUT_SLANG.read_text(encoding="utf-8", errors="ignore").strip() if OUT_SLANG.exists() else ""

    # A. 全库共现黑话词统计 + 例句采样（跨多群多天出现过的非通用短词/缩写）
    tok_days: dict[str, set[tuple[int, str]]] = defaultdict(set)
    tok_examples: dict[str, list[str]] = defaultdict(list)
    slang_discuss: list[str] = []
    group_bursts: dict[int, list[str]] = defaultdict(list)
    target_groups = tuple(int(x) for x in os.environ.get("FM_DISTILL_GROUPS", "").replace(";", ",").split(",") if x.strip().isdigit())

    for row_id, gid, sid, uname, mid, rep_mid, mentions, is_bot, body, dt in rows_all:
        if is_bot != 0 or not sid or not _is_usable(body or ""):
            continue
        clean_b = _clean_line(body, 85)
        sid_s = str(sid)
        # 跳过纯系统指令噪音
        if row_id > last_msg_id:
            if any(k in body for k in SLANG_KW) and len(slang_discuss) < 280:
                slang_discuss.append(f"[{dt} 群{gid}] {uname or sid_s}: {clean_b}")
            elif gid in target_groups and len(body.strip()) >= 4:
                gb = group_bursts[gid]
                # 保留均匀覆盖全周期的多段讨论（每群抽 90 条）
                if len(gb) < 90 or row_id % 45 == 0:
                    gb.append(f"[{dt} 群{gid}] {uname or sid_s}: {clean_b}")
                    if len(gb) > 95:
                        gb.pop(0)

        if full_mode or row_id > last_msg_id:
            # 统计跨群高频短词（英文/拼音缩写、数字+字母黑话如 15r/555/zszm、2-4字专有词）
            words = set(re.findall(r"[a-zA-Z][a-zA-Z0-9*]{1,8}|\d+[a-zA-Z]+|[*][a-zA-Z0-9\u4e00-\u9fff]{1,6}|[\u4e00-\u9fff]{2,4}", body.lower()))
            for w in words:
                if w.isdigit() and len(w) <= 2:
                    continue
                if w in COMMON_STOP:
                    continue
                tok_days[w].add((gid, dt))
                exs = tok_examples[w]
                if len(exs) < 3 and len(clean_b) >= 6:
                    exs.append(f"[{gid}] {uname or sid_s}: {clean_b}")

    # 筛选跨至少 2 个群且出现于 >= 15 个群日的高频群内热词（优先字母缩写/符号/黑话词）
    cand_tokens = []
    for w, gd_set in tok_days.items():
        g_cnt = len({g for g, _ in gd_set})
        gd_cnt = len(gd_set)
        is_abbr_or_special = bool(re.search(r"[a-zA-Z*]", w) or re.match(r"^\d+[a-zA-Z]$", w))
        if (is_abbr_or_special and gd_cnt >= 12) or (g_cnt >= 2 and gd_cnt >= 25):
            score = gd_cnt * (2.2 if is_abbr_or_special else 1.0) + g_cnt * 15
            cand_tokens.append((score, g_cnt, gd_cnt, w))
    cand_tokens.sort(reverse=True)

    # 生成高频黑话与真实语境样本（Top 140 候选词）
    token_ctx_lines = []
    for _sc, gc, gdc, w in cand_tokens[:140]:
        exs = " / ".join(tok_examples[w][:2])
        token_ctx_lines.append(f"- 词条 `{w}` (出现{gdc}群日, 跨{gc}群) 例句：{exs}")

    # B. 收集已有记忆沉淀（qq/chat/*.md 与 self/notes 最近 30 份）
    chat_notes: list[str] = []
    for fp in sorted((MEM_ROOT / "qq/chat").glob("*.md")):
        if ".bak" in fp.name:
            continue
        t = fp.read_text(encoding="utf-8", errors="ignore").strip()
        if len(t) > 160:
            chat_notes.append(f"[{fp.name}] {t[:500]}")
    self_notes: list[str] = []
    note_files = sorted(
        [p for p in (MEM_ROOT / "self/notes").glob("*.md") if not p.name.endswith("_metrics.md") and ".bak" not in p.name],
        key=lambda p: p.stat().st_mtime,
        reverse=True,
    )[:25]
    for fp in note_files:
        t = fp.read_text(encoding="utf-8", errors="ignore").strip()
        if t:
            self_notes.append(f"[{fp.name}] {_clean_line(t, 260)}")

    # C. 分别提炼 4 个专题板块（彻底避免以前 1 次喂 475 行缩成 30 条的问题）
    # 专题 1：高频黑话、字母缩写与打字/生活暗语（喂入 140 个统计热词及例句 + 讨论串）
    p1_res = ""
    if token_ctx_lines or slang_discuss:
        p1_prompt = (
            "以下是从 QQ 群近 50 万条全量历史聊天中自动统计出的【跨群高频专有词、缩写、黑话】及其真实聊天例句：\n\n"
            + "\n".join(token_ctx_lines[:90])
            + "\n\n【补充讨论原句】\n"
            + "\n".join(slang_discuss[:90])
            + "\n\n请你逐条甄别出**真正的群内黑话、缩写、打字/输入法圈术语、AI圈黑话、数字/吃饭暗语（如 sw、hb、15r、zszm、555、牛杯、破甲/穿甲、码表、回改、击键、虎码/86/魔然 等）**，"
            "过滤掉纯粹普通日常词（如“今天/手机”）。\n"
            "要求：\n"
            "1. 只写从例句里能确认含义的黑话（绝不编造）；\n"
            "2. 尽可能全面提取（目标 **35~60 条**），每条格式：`- **黑话/缩写**：含义 + 群内常用语境或例句感`。"
        )
        try:
            p1_res = _call_flash(p1_prompt, tok, timeout=50.0)
        except Exception as exc:
            print(f"[slang p1] err: {exc}", flush=True)

    # 专题 2：各主力群名场面、群固定梗与历史大事件（7 大群样本 + self/notes 近 25 日自省）
    p2_res = ""
    grp_blocks = []
    for gid in target_groups:
        if group_bursts[gid]:
            grp_blocks.append(f"=== 群 {gid} ===\n" + "\n".join(group_bursts[gid][:45]))
    if grp_blocks or self_notes:
        p2_prompt = (
            "以下是过去几个月 7 个主力 QQ 群的历史聊天片段及 FM 每日自省事件笔记：\n\n"
            + "\n\n".join(grp_blocks[:4])
            + "\n\n【近期历史笔记】\n"
            + "\n".join(self_notes[:18])
            + "\n\n请总结出群里**真实流传的固定梗、名场面、行为黑话、群文化与当家/排行生态**（例如讨封、讣告、穿甲大战、牛杯赛、过早收敛、肥嘟嘟、各种跟打梗、某群特色氛围等）。\n"
            "只提取确定有依据的真实梗，目标 **25~40 条**，每条格式：`- **梗名称/事件**：来源与怎么接话`。"
        )
        try:
            p2_res = _call_flash(p2_prompt, tok, timeout=50.0)
        except Exception as exc:
            print(f"[slang p2] err: {exc}", flush=True)

    # 专题 3：同群 AI / 机器人与特殊指令生态（chat_notes + 含机器人词条讨论）
    p3_res = ""
    if chat_notes:
        p3_prompt = (
            "以下是各 QQ 群记录的群内机器人生态与触发指令知识：\n\n"
            + "\n\n".join(chat_notes)
            + "\n\n请整理出一份清晰的【群内 AI / 机器人与指令词典】（涵盖 FM 本身、krkr、atri、大肥鱼、小竹/梦、小落花、哦鲸鲸、echo、`*fix`、`*86`、`*x虎` 等各自的身份、触发方式、前缀习惯和常见调侃梗）。\n"
            "目标 **10~20 条**，每条格式：`- **机器人/指令名**：作用、触发方式与群内梗`。"
        )
        try:
            p3_res = _call_flash(p3_prompt, tok, timeout=45.0)
        except Exception as exc:
            print(f"[slang p3] err: {exc}", flush=True)

    # 专题 4：高价值熟人外号与特征图鉴（直接从全量 61 人 sender_profiles 中提炼，过滤掉没外号/没特色的纯凑数账号）
    prof_lines = []
    for sid, info in profiles.items():
        if not isinstance(info, dict):
            continue
        nm = str(info.get("name") or sid).strip()
        als = [str(a) for a in (info.get("aliases") or []) if str(a) and str(a) != nm][:4]
        sm = str(info.get("summary") or "").strip()
        prof_lines.append(f"- QQ `{sid}` 主昵称 `{nm}` (别名: {', '.join(als) or '无'}) -> {sm}")

    p4_res = ""
    if prof_lines:
        p4_prompt = (
            "以下是基于全量 50 万条聊天记录汇总出的 60+ 位群友档案：\n\n"
            + "\n".join(prof_lines)
            + "\n\n请整理一份【熟人外号、地域与核心特征速查表】。\n"
            "要求：\n"
            "1. **严禁拿只有 QQ 号和普通网名、没有任何外号/地域/特色梗的账号凑数**；只收录**真有外号/代称/当家头衔/地域标签/鲜明性格梗**的活跃群友（大约 25~40 人）；\n"
            "2. 务必确保长期高频活跃且外号/地域特征明确的群友排在靠前；\n"
            "3. 每条格式：`- **外号/主称呼**（QQ `xxx`，曾用名…）：地域/身份与最鲜明的梗或说话特征`。"
        )
        try:
            p4_res = _call_flash(p4_prompt, tok, timeout=50.0)
        except Exception as exc:
            print(f"[slang p4] err: {exc}", flush=True)

    # 最终组装高质量完整 Markdown（若为增量则把现有与新增量合并）
    if full_mode or not cur_slang:
        sections = [
            "# FM 全量跨群黑话与熟人梗词典",
            f"> 基于全量 {len(rows_all)} 条群聊历史与群知识沉淀自动整理，每日凌晨 04:15 增量更新。后台可直接增删编辑，对话时按命中条目自动注入。",
            "## 一、熟人外号、地域与特征速查（跨群识别）",
            p4_res.strip() or "- （待补充）",
            "## 二、跨群高频黑话、缩写与行话",
            p1_res.strip() or "- （待补充）",
            "## 三、群内机器人与特殊指令生态",
            p3_res.strip() or "- （待补充）",
            "## 四、主力群固定梗、名场面与群文化",
            p2_res.strip() or "- （待补充）",
        ]
        # 清理内部多余的标题行重复
        body = "\n\n".join(sections).strip() + "\n"
        return body

    # 增量模式：若有新梗则与现有词典合并
    if not (p1_res or p2_res):
        return cur_slang
    inc_merge = (
        "请把今天新发现的群聊黑话和梗，合并补充进现有【FM 全量跨群黑话与熟人梗词典】对应栏目中（保留全部已有有效条目，只新增或微调、不删减精华内容）：\n\n"
        f"【现有词典】\n{cur_slang}\n\n【今日新发现线索】\n{p1_res}\n{p2_res}"
    )
    try:
        m_res = _call_flash(inc_merge, tok, timeout=55.0)
        if m_res and "# FM" in m_res and len(m_res) >= len(cur_slang) * 0.7:
            return m_res.strip() + "\n"
    except Exception as exc:
        print(f"[slang inc] err: {exc}", flush=True)
    return cur_slang


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--full", action="store_true", help="Full scan of all chat_log records")
    parser.add_argument("--limit", type=int, default=0, help="Max top senders")
    parser.add_argument("--slang-only", action="store_true", help="Rebuild slang dictionary using existing profiles + full scan")
    args = parser.parse_args()

    t_start = time.time()
    tok, _ = _get_agy_token()
    if not tok:
        print("NO_AGY_TOKEN")
        return

    state = {}
    if STATE_PATH.exists():
        try:
            state = json.loads(STATE_PATH.read_text(encoding="utf-8"))
        except Exception:
            state = {}

    profiles = {}
    if OUT_PROFILES.exists():
        try:
            profiles = json.loads(OUT_PROFILES.read_text(encoding="utf-8"))
        except Exception:
            profiles = {}

    conn = sqlite3.connect(str(DB_PATH))
    max_id = int((conn.execute("SELECT MAX(id) FROM chat_log").fetchone() or [0])[0] or 0)
    last_msg_id = 0 if (args.full or args.slang_only) else int(state.get("last_msg_id") or 0)

    rows_all = conn.execute(
        "SELECT id, chat_id, sender_id, sender_username, message_id, reply_to_message_id, mentions, is_bot, body_text, substr(recorded_at,1,10) "
        "FROM chat_log WHERE kind_key='ChatGroup' ORDER BY id ASC"
    ).fetchall()

    updated = 0
    if not args.slang_only:
        msg_index: dict[tuple[int, str], tuple[str, str]] = {}
        sender_counts: dict[str, int] = defaultdict(int)
        sender_names: dict[str, list[str]] = defaultdict(list)
        sender_self_clues: dict[str, list[str]] = defaultdict(list)
        sender_peer_clues: dict[str, list[str]] = defaultdict(list)
        sender_recent: dict[str, list[str]] = defaultdict(list)
        sender_early: dict[str, list[str]] = defaultdict(list)
        recent_active_senders: set[str] = set()

        for row_id, gid, sid, uname, mid, rep_mid, mentions, is_bot, body, dt in rows_all:
            if mid and sid and body:
                msg_index[(gid, str(mid))] = (str(sid), _clean_line(body, 28))
            if is_bot != 0 or not sid or not _is_usable(body or ""):
                continue
            sid_s = str(sid)
            clean_b = _clean_line(body, 85)
            sender_counts[sid_s] += 1
            if row_id > last_msg_id:
                recent_active_senders.add(sid_s)
            if uname and uname not in sender_names[sid_s] and len(sender_names[sid_s]) < 8:
                sender_names[sid_s].append(uname)
            if len(sender_early[sid_s]) < 15 and sender_counts[sid_s] % 11 == 1:
                sender_early[sid_s].append(clean_b)
            rec_list = sender_recent[sid_s]
            rec_list.append(clean_b)
            if len(rec_list) > 20:
                rec_list.pop(0)
            if any(k in body for k in CLUE_KW):
                sc = sender_self_clues[sid_s]
                sc.append(clean_b)
                if len(sc) > 16:
                    sc.pop(0)
            if rep_mid:
                orig = msg_index.get((gid, str(rep_mid)))
                if orig and orig[0] != sid_s:
                    pc = sender_peer_clues[orig[0]]
                    pc.append(f"{uname or sid_s}回复({orig[1]}): {clean_b}")
                    if len(pc) > 16:
                        pc.pop(0)

        top_n = args.limit or (65 if args.full else 25)
        cands = sorted(
            [(sid, cnt) for sid, cnt in sender_counts.items() if cnt >= (15 if args.full else 5) and (args.full or sid in recent_active_senders)],
            key=lambda x: x[1],
            reverse=True,
        )[:top_n]
        for sid, _cnt in cands:
            names = sender_names[sid]
            samples = list(dict.fromkeys(sender_recent[sid][-15:] + sender_early[sid][:10]))
            if len(samples) < 3 and not sender_peer_clues[sid]:
                continue
            old_prof = str((profiles.get(sid) or {}).get("summary") or "")
            try:
                summary = _summarize_sender(sid, names, sender_self_clues[sid], sender_peer_clues[sid], samples, old_prof, tok)
            except Exception as exc:
                print(f"[sender {sid}] err: {exc}", flush=True)
                continue
            if summary and "SKIP" not in summary.upper():
                profiles[sid] = {
                    "name": names[-1] if names else sid,
                    "aliases": names,
                    "summary": summary.replace("\n", " ").strip()[:120],
                }
                updated += 1
            time.sleep(0.1)

        OUT_PROFILES.parent.mkdir(parents=True, exist_ok=True)
        OUT_PROFILES.write_text(json.dumps(profiles, ensure_ascii=False, indent=2), encoding="utf-8")

    slang_md = _extract_full_slang(rows_all, last_msg_id, args.full or args.slang_only or not OUT_SLANG.exists(), profiles, tok)
    if slang_md:
        # Optional pinned region annotations via env: FM_PIN_REGION_RULES="qq1:region1,qq2:region2"
        for rule in [r.strip() for r in os.environ.get("FM_PIN_REGION_RULES", "").split(",") if ":" in r]:
            p_qq, p_reg = [x.strip() for x in rule.split(":", 1)]
            if p_qq and p_reg and p_qq in slang_md and p_reg not in slang_md[max(0, slang_md.find(p_qq) - 40) : slang_md.find(p_qq) + 100]:
                slang_md = re.sub(rf"({re.escape(p_qq)}`?[^\n]*)", rf"\1（坐标{p_reg}）", slang_md, count=1)
        OUT_SLANG.parent.mkdir(parents=True, exist_ok=True)
        OUT_SLANG.write_text(slang_md, encoding="utf-8")

    STATE_PATH.write_text(
        json.dumps({"last_msg_id": max_id, "updated_at": int(time.time()), "full_done": True}, ensure_ascii=False, indent=2),
        encoding="utf-8",
    )
    print(f"DISTILL_OK mode={'slang-only' if args.slang_only else ('full' if args.full else 'inc')} elapsed={time.time()-t_start:.1f}s profiles={len(profiles)} updated={updated} slang_chars={len(slang_md)} max_id={max_id}")


if __name__ == "__main__":
    main()
