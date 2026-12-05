<div align="center">

# FM Cosmobot

**多平台智能机器人 × 全能多模态 Agent × 中文跟打赛事与可视化控制台生态**

[![CI](https://github.com/Fixmood/fm-cosmobot/actions/workflows/ci.yml/badge.svg)](https://github.com/Fixmood/fm-cosmobot/actions/workflows/ci.yml)
![Haskell](https://img.shields.io/badge/Core-Haskell%20(GHC%209.10)-5e5086?logo=haskell&logoColor=white)
![Python](https://img.shields.io/badge/Bridges%20%26%20Domain-Python%203.11-3776AB?logo=python&logoColor=white)
![React](https://img.shields.io/badge/Admin%20UI-React%20%2B%20Shadcn%20UI-61DAFB?logo=react&logoColor=black)
![Platforms](https://img.shields.io/badge/Platforms-QQ%20(OneBot)%20%7C%20Matrix-12B7F5)

面向 **QQ（OneBot v11）** 与 **Matrix** 的生产级 AI Agent 系统：以 **Haskell 核心运行时**为底座，结合 **智能路由中枢、世界足迹漫游、B 站 / 抖音精读、Codex 生图、中文跟打赛事域** 以及 **Shadcn UI 实时管理控制台**，打造高拟人、可扩展的群聊与私聊智能体。

</div>

---

## 核心亮点

- **🎭 活人级拟人对话与无打扰交互**
  - **动态拟人引擎（`Humanlike.hs` + `fm-agy-bridge`）**：区分闲聊/深问自动调节句长与停顿节奏，结合群聊单飞队列锁（`chat_singleflight`）防止多人刷屏时机械抢答。
  - **原消息贴表情确认（`emoji_react_enabled`）**：触发工具执行或长思考时自动在 QQ 群原消息右下角贴上应景系统表情（`set_msg_emoji_like`），零刷屏反馈已接单。
  - **快口活人预告与防复读（`pre_ack_enabled`）**：执行画图、刷视频、联网检索等耗时重活前，通过 Flash 模型现场生成 1 句贴合上下文的口语引用预告并保留，正片结果不重复废话。
  - **自发媒体与文件回声隔离**：自动屏蔽机器人自身历史图片被误当附图分析，静默过滤私聊发送文件后的系统回声。

- **🧠 多模型智能路由 & 记忆蒸馏 RAG**
  - **智能路由降级**：按复杂度与任务场景在 `Pro / Medium / Flash` 模型间动态分发，支持多账号额度监控与自动容灾切换（`sentinel.py`）。
  - **全量记忆蒸馏 & 按需检索（`memory_distill.py` / `memory_rag.py`）**：定时沉淀跨群黑话词典与熟人画像摘要，对话中自动检索匹配切片精准注入上下文。

- **🛠️ 多模态 Agent 工具扩展**
  - **直连生图矩阵（`ai_draw`）**：优先调用本地 **`Codex (fm-codex-image)`**，支持自动重试与多源降级，通过 QQ 原生图片气泡直接出图。
  - **QQ 名片赞自动点满（`qq_like_max`）**：自动识别好友/非好友身份，好友点满 `10` 个赞、非好友连点满 `50` 个赞，并防学舌群友口令。
  - **受控沙箱与原生工具链**：继承并扩展 Cosmobot 原生 `80+` 工具集（模型管理、网页检索、媒体处理、定时/后台任务、隔离沙箱、表情包联想等）。

- **🌍 世界足迹漫游 & 短视频平台精读**
  - **地球漫游系统（`fm-world-bridge`）**：沿真实路网持续漫游，集成高德（GCJ-02 纠偏）/ OSM 双地图引擎、城市/地理特征百科与手账游记去重，支持群内直观返回实景图与定位图。
  - **B 站 & 抖音深度桥接（`fm-bili-bridge` / `fm-douyin-bridge`）**：支持 B 站热门榜、搜索、UP 主视频与弹幕/评论解析，以及抖音热点推荐、链接画面识别与热评精读。

- **⌨️ 中文跟打训练与打字赛事域（`fm-domain`）**
  - 支持多难度/多题材自动分类练功文库、断点续发、乱序/顺序单字与防机器人循环护栏。
  - 完整记录普通跟打、虎杯、群赛文及每日 `555` 赛文成绩，生成深色高分宽幅（`2200×760`）趋势曲线与实时榜单。

- **🎛️ 新一代可视化控制中心（`admin/` + `fm-shadcn-ui/`）**
  - 基于 **React + TypeScript + Vite + Shadcn UI** 构建现代管理后台，覆盖 **20+ 功能视图**（工作台对话与日志、模型调度、拟人模式、插件热开关、记忆编辑、世界足迹大屏与候选搜索、B 站/抖音运营面板、文库赛事、群配置与安全审计）。

---

## 系统架构

```mermaid
flowchart TB
    Users["QQ 群 / 私聊 (OneBot v11) · Matrix 房间"] --> Driver["cosmobot 核心运行时<br/>(Haskell · 上下文/权限/打字/80+ 工具)"]

    Driver -->|"OpenAI 兼容接口"| Bridge["fm-agy-bridge<br/>智能路由 · 预告/贴表情 · RAG 记忆 · 沙箱/工具接管"]
    Driver -->|"领域 RPC / HTTP"| Domain["fm-domain<br/>文库 · 难度分级 · 赛文成绩 · 曲线图"]

    Bridge --> Codex["fm-codex-api<br/>Codex 生图与对话代理"]
    Bridge --> World["fm-world-bridge<br/>高德/OSM 全球漫游地图"]
    Bridge --> Bili["fm-bili-bridge<br/>B 站热榜/检索/精读"]
    Bridge --> Douyin["fm-douyin-bridge<br/>抖音刷片/链接解析"]

    AdminUI["fm-shadcn-ui<br/>(React + Shadcn UI 控制台)"] --> AdminAPI["admin/<br/>API v2 & v4 · 会话持久化 · 运维代理"]
    AdminAPI --> Bridge
    AdminAPI --> Domain
    AdminAPI --> World
```

---

## 仓库目录结构

| 目录 / 文件 | 技术栈 | 核心职责 |
| --- | --- | --- |
| [`cosmobot/`](cosmobot/) | Haskell (GHC 9.10) | 平台驱动、会话路由、中间件、拟人策略（`Humanlike.hs`）、Agent 循环与底层工具集 |
| [`fm-agy-bridge/`](fm-agy-bridge/) | Python | 多模型智能路由、QQ 原消息贴表情、Flash 活人预告、RAG 记忆蒸馏、直连生图与满额点赞、哨兵与烟测 |
| [`fm-world-bridge/`](fm-world-bridge/) | Python | 实时全球位置漫游状态机、双地图瓦片渲染、地标实景抓拍与游记去重 |
| [`fm-bili-bridge/`](fm-bili-bridge/) | Python | B 站全站热门、视频搜索、详情与评论/字幕提取桥接 |
| [`fm-douyin-bridge/`](fm-douyin-bridge/) | Python / Playwright | 抖音推荐流浏览、关键词搜片、链接图文与评论解析及浏览记忆 |
| [`fm-codex-api/`](fm-codex-api/) | Python | 本地 Codex 生图与配额调度 OpenAI 兼容服务 |
| [`fm-domain/`](fm-domain/) | Python / SQLite | 中文跟打文库、赛事排行、成绩趋势图表渲染、SQLite WAL 锁重试与群护栏 |
| [`admin/`](admin/) | Python | FM Control Center 后端服务（认证会话、只读域代理、运行时配置审计与 `ops_agent.py`） |
| [`fm-shadcn-ui/`](fm-shadcn-ui/) | React / TypeScript / Vite | 新一代控制中心前端源码（20+ 管理模块与插件可视化热开关） |
| [`deploy/`](deploy/) & [`ops/`](ops/) | Docker Compose / Bash / Python | 生产容器编排、自动化回归检查、凭据安全扫描（`check_secrets.py`）与发布脚本 |
| [`docs/`](docs/) | Markdown | 工具完整清单（`FM_TOOLS.md`）、部署规范、生产检查与回滚手册 |

---

## 本地构建与测试

仓库配置了完整的 [GitHub Actions CI](.github/workflows/ci.yml)（包含 `Source safety`、`FM Control Center`、`FM Domain` 与 `Cabal` 4 项自动化检查）：

```bash
# 1. 源码凭据安全扫描
python3 ops/check_secrets.py

# 2. FM Domain 领域服务测试（需安装 Pillow，建议启用字体渲染完整测试）
python3 -m unittest discover -s fm-domain -p 'test_*.py' -v

# 3. FM Control Center 后台接口测试（Python 3.11+）
python3 admin/test_app.py -v

# 4. 智能路由桥接层烟测（本地健康检查、安全护栏、工具链路）
python3 fm-agy-bridge/eval_smoke.py

# 5. 新版前端控制面板构建
cd fm-shadcn-ui && npm ci && npm run build

# 6. Cosmobot Haskell 核心构建与全量测试
cabal build --project-file=cabal.project.production cosmobot cosmocode --enable-tests -j all
cabal test --project-file=cabal.project.production all --test-options=--hide-successes
```

生产环境验证与发布脚本详见 [`docs/PRODUCTION_CHECKLIST.md`](docs/PRODUCTION_CHECKLIST.md) 与 [`docs/ROLLBACK.md`](docs/ROLLBACK.md)。

---

## 安全与数据隔离

- 仓库严格遵循**程序源码与生产数据分离**：所有生产 `config.toml`、`config.json`（仅保留脱敏后的示例模板）、`.env`、OAuth 密钥、账号 Cookie、代理订阅、SQLite 数据库、群聊/私聊历史记录、用户记忆切片与本地缓存均由 `.gitignore` 屏蔽，并通过环境变量注入。
- 公开源码中涉及的所有测试/管理员 QQ 号、群号与凭证均已脱敏为占位符或环境变量配置项。

---

## 上游致谢

核心对话运行时框架基于开源项目 [Cosmobot](https://github.com/ksqsf/cosmobot) 演进，在此基础上深度定制并扩展了多模态智能路由、QQ 拟人体验、外部平台桥接生态、中文跟打赛事域以及现代可视化运维控制台。
