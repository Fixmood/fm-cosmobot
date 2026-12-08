import { useCallback, useEffect, useMemo, useState } from 'react'
import { toast } from 'sonner'
import {
  Activity, ArrowRight, Bot, CheckCircle2, Clock, Cpu, Lightbulb, Play, Plus, RefreshCw,
  Search, ShieldAlert, Sparkles, Terminal, Wrench, XCircle, Zap,
} from 'lucide-react'
import { Badge } from '@/components/ui/badge'
import { Button } from '@/components/ui/button'
import { Card, CardContent, CardDescription, CardHeader, CardTitle } from '@/components/ui/card'
import { Input } from '@/components/ui/input'
import { Select, SelectContent, SelectItem, SelectTrigger, SelectValue } from '@/components/ui/select'
import { Tabs, TabsContent, TabsList, TabsTrigger } from '@/components/ui/tabs'
import { cn } from '@/lib/utils'
import { fmGet, fmPost, fmtMs, fmtTime } from '@/lib/fm-api'
import { Empty, PageHeader, PageSkeleton } from './app'

type BuiltinSkill = {
  name: string
  description: string
  category?: string
  owner_only?: boolean
}

type OverviewData = {
  health?: {
    ok?: boolean
    primary_provider?: string
    agy_model?: string
    codex_model?: string
    deepseek_model?: string
    onebot_enabled?: boolean
    matrix_enabled?: boolean
    matrix_active_rooms?: string[]
  }
  config?: {
    primary_provider?: string
    agy_model?: string
    codex_model?: string
    onebot_enabled?: boolean
    active_users?: string[]
    active_groups?: string[]
    matrix_enabled?: boolean
    matrix_active_rooms?: string[]
    autonomy_interval_sec?: number
  }
  skills?: { name: string; version?: number; description?: string; author?: string; created_at?: number }[]
  builtin_skills?: BuiltinSkill[]
  goals?: { id: string; title: string; instruction: string; status: string; interval_min: number; last_result?: string }[]
  approvals?: { id: string; kind: string; title: string; status: string; created_at?: number }[]
  traces?: { id: string; source: string; prompt: string; steps_json?: string; duration_ms?: number; created_at?: number }[]
  reflections?: { id?: string; category?: string; skill_name?: string; lesson: string; created_at?: number }[]
}

const CAT_BADGE: Record<string, string> = {
  '联网与检索': 'bg-sky-500/12 text-sky-600 dark:text-sky-400',
  '沙箱与自造': 'bg-violet-500/12 text-violet-600 dark:text-violet-400',
  '记忆与聊记': 'bg-emerald-500/12 text-emerald-600 dark:text-emerald-400',
  '盯梢与调度': 'bg-amber-500/12 text-amber-600 dark:text-amber-400',
  'QQ 生态': 'bg-blue-500/12 text-blue-600 dark:text-blue-400',
  '冲浪与足迹': 'bg-pink-500/12 text-pink-600 dark:text-pink-400',
  '创作与多媒体': 'bg-orange-500/12 text-orange-600 dark:text-orange-400',
}

function parseSteps(raw?: string): any[] {
  if (!raw) return []
  try {
    const arr = JSON.parse(raw)
    return Array.isArray(arr) ? arr : []
  } catch {
    return []
  }
}

export function FmbotPage() {
  const [data, setData] = useState<OverviewData | null>(null)
  const [loading, setLoading] = useState(true)
  const [busy, setBusy] = useState(false)
  const [tab, setTab] = useState('catalog')

  // 原生工具检索过滤
  const [skillQuery, setSkillQuery] = useState('')
  const [skillCat, setSkillCat] = useState('全部')
  const [onlyOwner, setOnlyOwner] = useState<'all' | 'public' | 'owner'>('all')

  // 推理轨迹选中项
  const [selectedTraceId, setSelectedTraceId] = useState<string>('')

  // 长期盯梢
  const [goalTitle, setGoalTitle] = useState('')
  const [goalInst, setGoalInst] = useState('')
  const [goalMin, setGoalMin] = useState('60')

  // 测试台
  const [askPlat, setAskPlat] = useState<'qq' | 'matrix'>('qq')
  const [askHl, setAskHl] = useState<'auto' | 'true' | 'false'>('auto')
  const [askText, setAskText] = useState('')
  const [askRes, setAskRes] = useState<any>(null)
  const [asking, setAsking] = useState(false)

  const load = useCallback(async (manual = false) => {
    try {
      const res = await fmGet<OverviewData>('/api/v2/fmbot/overview', 15000)
      setData(res || {})
      if (manual) toast.success('已刷新能力与运行快照')
    } catch (e: any) {
      if (manual || !data) toast.error(e?.message || '读取技能与盯梢状态失败')
    } finally {
      setLoading(false)
    }
  }, [data])

  useEffect(() => {
    load(false)
  }, [])

  const runHeartbeat = async () => {
    setBusy(true)
    try {
      const r = await fmPost('/api/v2/fmbot/heartbeat', {}, 60000)
      toast.success(`心跳巡检完成：检查目标 ${r?.checked ?? 0} 项`)
      await load(false)
    } catch (e: any) {
      toast.error(e?.message || '心跳执行失败')
    } finally {
      setBusy(false)
    }
  }

  const addGoal = async () => {
    if (!goalTitle.trim() || !goalInst.trim()) return toast.warning('请填写目标标题和执行指令')
    setBusy(true)
    try {
      await fmPost('/api/v2/fmbot/goals', {
        title: goalTitle.trim(),
        instruction: goalInst.trim(),
        interval_min: Math.max(5, Number(goalMin) || 60),
      }, 10000)
      setGoalTitle('')
      setGoalInst('')
      toast.success('已添加长期盯梢目标')
      await load(false)
    } catch (e: any) {
      toast.error(e?.message || '添加目标失败')
    } finally {
      setBusy(false)
    }
  }

  const completeGoal = async (id: string) => {
    setBusy(true)
    try {
      await fmPost('/api/v2/fmbot/goals/complete', { id }, 10000)
      toast.success('已标记目标完成')
      await load(false)
    } catch (e: any) {
      toast.error(e?.message || '操作失败')
    } finally {
      setBusy(false)
    }
  }

  const decideApproval = async (id: string, approve: boolean) => {
    setBusy(true)
    try {
      await fmPost('/api/v2/fmbot/approvals', { id, approve }, 20000)
      toast.success(approve ? '已批准执行' : '已拒绝请求')
      await load(false)
    } catch (e: any) {
      toast.error(e?.message || '审批失败')
    } finally {
      setBusy(false)
    }
  }

  const runAsk = async (overrideText?: string) => {
    const txt = (overrideText ?? askText).trim()
    if (!txt) return toast.warning('请输入测试指令或问题')
    if (overrideText) setAskText(overrideText)
    setAsking(true)
    try {
      const payload: Record<string, unknown> = {
        text: txt,
        conv_key: 'admin_studio_test',
        platform: askPlat,
        is_owner: true,
      }
      if (askHl === 'true') payload.humanlike = true
      if (askHl === 'false') payload.humanlike = false
      const r = await fmPost('/api/v2/fmbot/ask', payload, 90000)
      setAskRes(r)
      await load(false)
    } catch (e: any) {
      setAskRes({ ok: false, error: e?.message || '调用失败' })
    } finally {
      setAsking(false)
    }
  }

  const h = data?.health || {}
  const c = data?.config || {}
  const builtins = data?.builtin_skills || []
  const skills = data?.skills || []
  const goals = data?.goals || []
  const approvals = data?.approvals || []
  const traces = data?.traces || []
  const refs = data?.reflections || []
  const pendingApprovals = approvals.filter((a) => a.status === 'pending')
  const activeGoals = goals.filter((g) => g.status === 'active')

  const categories = useMemo(() => {
    const counts = new Map<string, number>()
    builtins.forEach((b) => {
      const cat = b.category || '其它能力'
      counts.set(cat, (counts.get(cat) || 0) + 1)
    })
    return [['全部', builtins.length] as const, ...Array.from(counts.entries())]
  }, [builtins])

  const filteredBuiltins = useMemo(() => {
    const q = skillQuery.trim().toLowerCase()
    return builtins.filter((b) => {
      if (skillCat !== '全部' && (b.category || '其它能力') !== skillCat) return false
      if (onlyOwner === 'public' && b.owner_only) return false
      if (onlyOwner === 'owner' && !b.owner_only) return false
      if (!q) return true
      return b.name.toLowerCase().includes(q) || b.description.toLowerCase().includes(q) || (b.category || '').toLowerCase().includes(q)
    })
  }, [builtins, skillQuery, skillCat, onlyOwner])

  const activeTrace = useMemo(() => {
    if (!traces.length) return null
    return traces.find((t) => t.id === selectedTraceId) || traces[0]
  }, [traces, selectedTraceId])

  if (loading && !data) return <PageSkeleton variant='overview' />

  const provider = h.primary_provider || c.primary_provider || 'agy'
  const activeModelName =
    provider === 'codex'
      ? h.codex_model || c.codex_model || 'gpt-6.2-sol'
      : h.agy_model || c.agy_model || 'gemini-4-hydrogen-medium'
  const intervalMin = Math.max(1, Math.round((c.autonomy_interval_sec || 900) / 60))

  return (
    <div className='space-y-5'>
      <PageHeader
        title='技能与盯梢'
        desc='Agent 全量能力目录、自主推理调用轨迹、定时盯梢目标与沙盒对话测试'
        actions={
          <>
            <Button variant='outline' size='sm' onClick={() => setTab('playground')}>
              <Play className='mr-1.5 size-3.5' /> 去测试台
            </Button>
            <Button variant='outline' size='sm' onClick={runHeartbeat} disabled={busy}>
              <Zap className='mr-1.5 size-3.5' /> 立即巡检
            </Button>
            <Button size='sm' onClick={() => load(true)} disabled={busy}>
              <RefreshCw className='mr-1.5 size-3.5' /> 刷新
            </Button>
          </>
        }
      />

      {/* 紧凑单行状态条（取代原有 4 张大片留白卡片） */}
      <Card className='border-primary/20 bg-gradient-to-r from-primary/[0.05] via-card to-card'>
        <CardContent className='flex flex-wrap items-center justify-between gap-4 py-3.5'>
          <div className='flex flex-wrap items-center gap-x-5 gap-y-2 text-xs'>
            <div className='flex items-center gap-2'>
              <span className={cn('size-2 rounded-full', h.ok ? 'bg-emerald-500 animate-pulse' : 'bg-rose-500')} />
              <span className='font-semibold text-foreground'>{h.ok ? 'FMBot 在线' : '离线'}</span>
              <Badge variant='secondary' className='font-mono text-[11px]'>{provider} · {activeModelName}</Badge>
            </div>
            <div className='flex items-center gap-1.5 text-muted-foreground'>
              <Bot className='size-3.5 text-primary/80' />
              <span>通道</span>
              <span className='font-semibold text-foreground tabular-nums'>
                {(c.active_users || []).length} 私 · {(c.active_groups || []).length} 群 · {(c.matrix_active_rooms || []).length} MX
              </span>
            </div>
            <div className='flex items-center gap-1.5 text-muted-foreground'>
              <Wrench className='size-3.5 text-primary/80' />
              <span>技能</span>
              <span className='font-semibold text-foreground tabular-nums'>{builtins.length} 原生 · {skills.length} 自造</span>
            </div>
            <div className='flex items-center gap-1.5 text-muted-foreground'>
              <Clock className='size-3.5 text-primary/80' />
              <span>盯梢 / 审批</span>
              <span className='font-semibold text-foreground tabular-nums'>{activeGoals.length} / {pendingApprovals.length}</span>
              <span className='text-[11px]'>（每 {intervalMin} 分钟巡检）</span>
            </div>
          </div>
          {pendingApprovals.length > 0 && (
            <Button size='sm' variant='destructive' className='h-7 text-xs' onClick={() => setTab('goals')}>
              <ShieldAlert className='mr-1 size-3.5' /> 处理 {pendingApprovals.length} 项待审批
            </Button>
          )}
        </CardContent>
      </Card>

      {/* 核心选项卡 */}
      <Tabs value={tab} onValueChange={setTab}>
        <TabsList className='h-auto flex-wrap gap-1 p-1'>
          <TabsTrigger value='catalog' className='gap-1.5 px-3 py-1.5'>
            <Sparkles className='size-3.5' /> 能力全景 ({builtins.length + skills.length})
          </TabsTrigger>
          <TabsTrigger value='traces' className='gap-1.5 px-3 py-1.5'>
            <Terminal className='size-3.5' /> 推理轨迹 ({traces.length})
          </TabsTrigger>
          <TabsTrigger value='goals' className='gap-1.5 px-3 py-1.5'>
            <Activity className='size-3.5' /> 盯梢与审批 ({activeGoals.length + pendingApprovals.length})
          </TabsTrigger>
          <TabsTrigger value='playground' className='gap-1.5 px-3 py-1.5'>
            <Cpu className='size-3.5' /> 对话测试台
          </TabsTrigger>
        </TabsList>

        {/* Tab 1: 能力全景（原生 38 工具目录 + 自造工具 + 进化经验） */}
        <TabsContent value='catalog' className='mt-4 space-y-5'>
          <Card>
            <CardHeader className='pb-3'>
              <div className='flex flex-wrap items-center justify-between gap-3'>
                <div>
                  <CardTitle className='text-base'>内置技能与工具矩阵（{filteredBuiltins.length} / {builtins.length}）</CardTitle>
                  <CardDescription>Agent 对话期间按需自主调用的原生能力，按用户身份自动约束权限</CardDescription>
                </div>
                <div className='flex flex-wrap items-center gap-2'>
                  <div className='relative w-52'>
                    <Search className='absolute left-2.5 top-2.5 size-3.5 text-muted-foreground' />
                    <Input
                      className='h-8 pl-8 text-xs'
                      placeholder='搜索工具名或用途…'
                      value={skillQuery}
                      onChange={(e) => setSkillQuery(e.target.value)}
                    />
                  </div>
                  <Select value={onlyOwner} onValueChange={(v: any) => setOnlyOwner(v)}>
                    <SelectTrigger className='h-8 w-28 text-xs'><SelectValue /></SelectTrigger>
                    <SelectContent>
                      <SelectItem value='all'>全部权限</SelectItem>
                      <SelectItem value='public'>全员可用</SelectItem>
                      <SelectItem value='owner'>仅主人</SelectItem>
                    </SelectContent>
                  </Select>
                </div>
              </div>
              <div className='mt-3 flex flex-wrap gap-1.5'>
                {categories.map(([cat, count]) => (
                  <button
                    key={cat}
                    type='button'
                    onClick={() => setSkillCat(cat)}
                    className={cn(
                      'rounded-full border px-2.5 py-1 text-xs font-medium transition-colors',
                      skillCat === cat
                        ? 'border-primary bg-primary text-primary-foreground'
                        : 'border-border/70 bg-muted/40 text-muted-foreground hover:bg-muted hover:text-foreground',
                    )}
                  >
                    {cat} ({count})
                  </button>
                ))}
              </div>
            </CardHeader>
            <CardContent>
              {filteredBuiltins.length ? (
                <div className='grid gap-3 md:grid-cols-2 xl:grid-cols-3'>
                  {filteredBuiltins.map((s) => (
                    <div
                      key={s.name}
                      className='group flex flex-col justify-between rounded-xl border border-border/70 bg-card p-3.5 transition-colors hover:border-primary/40 hover:bg-muted/20'
                    >
                      <div>
                        <div className='flex items-center justify-between gap-2'>
                          <span className='truncate font-mono text-xs font-semibold text-foreground'>{s.name}</span>
                          <div className='flex shrink-0 items-center gap-1'>
                            {s.owner_only ? (
                              <Badge variant='outline' className='h-5 border-amber-500/40 px-1.5 text-[10px] text-amber-600 dark:text-amber-400'>
                                仅主人
                              </Badge>
                            ) : (
                              <Badge variant='outline' className='h-5 px-1.5 text-[10px] text-muted-foreground'>
                                全员
                              </Badge>
                            )}
                          </div>
                        </div>
                        <p className='mt-2 line-clamp-2 text-xs leading-relaxed text-muted-foreground'>{s.description}</p>
                      </div>
                      <div className='mt-3 flex items-center justify-between pt-1'>
                        <span className={cn('rounded-md px-2 py-0.5 text-[10px] font-medium', CAT_BADGE[s.category || ''] || 'bg-muted text-muted-foreground')}>
                          {s.category || '其它能力'}
                        </span>
                        <button
                          type='button'
                          onClick={() => { setAskText(`试着演示或说明一下你能用 ${s.name} 做什么`); setTab('playground') }}
                          className='inline-flex items-center gap-0.5 text-[11px] font-medium text-primary opacity-0 transition-opacity group-hover:opacity-100'
                        >
                          试调用 <ArrowRight className='size-3' />
                        </button>
                      </div>
                    </div>
                  ))}
                </div>
              ) : (
                <Empty>未找到匹配的内置工具，尝试清空关键词或切换分类</Empty>
              )}
            </CardContent>
          </Card>

          {/* 底部双列等高卡片：自造工具 & 进化经验 */}
          <div className='grid gap-4 lg:grid-cols-2'>
            <Card className='flex flex-col'>
              <CardHeader className='flex flex-row items-center justify-between pb-3'>
                <div>
                  <CardTitle className='flex items-center gap-2 text-base'>
                    <Wrench className='size-4 text-primary' /> 自造工具库（SkillForge · {skills.length}）
                  </CardTitle>
                  <CardDescription>Agent 现场编写、沙箱验通后热挂载的自定义工具</CardDescription>
                </div>
                <Button variant='ghost' size='sm' className='h-7 text-xs' onClick={() => { setAskText('帮我用 forge_skill 写一个小工具：'); setTab('playground') }}>
                  去打造 <ArrowRight className='ml-1 size-3' />
                </Button>
              </CardHeader>
              <CardContent className='flex-1'>
                {skills.length ? (
                  <div className='space-y-2.5'>
                    {skills.map((s) => (
                      <div key={s.name} className='flex items-start justify-between gap-3 rounded-lg border bg-muted/20 p-3'>
                        <div className='min-w-0'>
                          <div className='flex items-center gap-2'>
                            <span className='font-mono text-xs font-semibold'>{s.name}</span>
                            <Badge variant='outline' className='h-4 px-1.5 text-[10px]'>v{s.version || 1}</Badge>
                          </div>
                          <p className='mt-1 text-xs text-muted-foreground'>{s.description}</p>
                        </div>
                        <span className='shrink-0 font-mono text-[11px] text-muted-foreground'>{s.author || 'agent'}</span>
                      </div>
                    ))}
                  </div>
                ) : (
                  <div className='flex h-full min-h-24 items-center justify-between gap-4 rounded-xl border border-dashed bg-muted/15 px-4 py-3'>
                    <div className='text-xs leading-relaxed text-muted-foreground'>
                      尚未沉淀自定义工具。可在 QQ 或测试台直接对 FM 说「帮我写个工具以后自动做某件事」，验收后会自动收录到这里。
                    </div>
                  </div>
                )}
              </CardContent>
            </Card>

            <Card className='flex flex-col'>
              <CardHeader className='pb-3'>
                <CardTitle className='flex items-center gap-2 text-base'>
                  <Lightbulb className='size-4 text-amber-500' /> 自我改进经验池（Self-Improve · {refs.length}）
                </CardTitle>
                <CardDescription>工具修复、避坑与用户纠偏沉淀（推理时自动注入上下文）</CardDescription>
              </CardHeader>
              <CardContent className='flex-1'>
                {refs.length ? (
                  <div className='space-y-2.5'>
                    {[...refs].reverse().slice(0, 8).map((r, idx) => (
                      <div key={r.id || idx} className='rounded-lg border bg-muted/20 p-3 text-xs'>
                        <div className='mb-1 flex items-center gap-2'>
                          <Badge variant='secondary' className='text-[10px]'>{r.category || 'workflow'}</Badge>
                          {r.skill_name ? <span className='font-mono text-muted-foreground'>{r.skill_name}</span> : null}
                        </div>
                        <p className='leading-relaxed text-foreground'>{r.lesson}</p>
                      </div>
                    ))}
                  </div>
                ) : (
                  <div className='flex h-full min-h-24 items-center justify-between gap-4 rounded-xl border border-dashed bg-muted/15 px-4 py-3'>
                    <div className='text-xs leading-relaxed text-muted-foreground'>
                      暂无经验沉淀记录。当 FM 自修报错工具或收到你的规则纠正并确认有效时，会自动写下结构化避坑规则。
                    </div>
                  </div>
                )}
              </CardContent>
            </Card>
          </div>
        </TabsContent>

        {/* Tab 2: 推理轨迹（左列表 + 右完整工具链详情） */}
        <TabsContent value='traces' className='mt-4'>
          {traces.length ? (
            <div className='grid gap-4 lg:grid-cols-12'>
              <Card className='lg:col-span-5'>
                <CardHeader className='pb-2'>
                  <CardTitle className='text-base'>最近推理记录（{traces.length}）</CardTitle>
                  <CardDescription>点击任意条目查看完整工具调用链</CardDescription>
                </CardHeader>
                <CardContent className='max-h-[600px] space-y-1.5 overflow-y-auto pr-2'>
                  {traces.map((t) => {
                    const steps = parseSteps(t.steps_json)
                    const tools = steps.filter((s) => s.tool || s.name).map((s) => s.tool || s.name)
                    const isSel = activeTrace?.id === t.id
                    return (
                      <button
                        key={t.id}
                        type='button'
                        onClick={() => setSelectedTraceId(t.id)}
                        className={cn(
                          'w-full rounded-xl border p-3 text-left transition-all',
                          isSel
                            ? 'border-primary bg-primary/[0.06] shadow-2xs'
                            : 'border-border/60 hover:border-border hover:bg-muted/35',
                        )}
                      >
                        <div className='flex items-center justify-between gap-2 text-[11px]'>
                          <div className='flex items-center gap-1.5'>
                            <Badge variant='outline' className='h-4 px-1.5 text-[10px] uppercase'>{t.source || 'qq'}</Badge>
                            <span className='font-mono text-muted-foreground'>{fmtTime(t.created_at).slice(6)}</span>
                          </div>
                          <span className='font-mono text-muted-foreground'>{fmtMs(t.duration_ms || 0)}</span>
                        </div>
                        <div className='mt-1.5 line-clamp-2 text-xs font-medium text-foreground'>{t.prompt || '(空)'}</div>
                        <div className='mt-2 flex flex-wrap gap-1'>
                          {tools.length ? (
                            tools.slice(0, 4).map((tn, i) => (
                              <span key={i} className='rounded bg-muted px-1.5 py-0.5 font-mono text-[10px] text-muted-foreground'>{tn}</span>
                            ))
                          ) : (
                            <span className='text-[10px] text-muted-foreground/70'>直接回复（未调工具）</span>
                          )}
                          {tools.length > 4 && <span className='text-[10px] text-muted-foreground'>+{tools.length - 4}</span>}
                        </div>
                      </button>
                    )
                  })}
                </CardContent>
              </Card>

              <Card className='lg:col-span-7'>
                <CardHeader className='pb-3'>
                  <div className='flex flex-wrap items-center justify-between gap-2'>
                    <CardTitle className='text-base'>调用链详情</CardTitle>
                    {activeTrace && (
                      <div className='flex items-center gap-2 font-mono text-xs text-muted-foreground'>
                        <Badge variant='secondary'>{activeTrace.source}</Badge>
                        <span>{fmtTime(activeTrace.created_at)}</span>
                        <span>· {fmtMs(activeTrace.duration_ms || 0)}</span>
                      </div>
                    )}
                  </div>
                </CardHeader>
                <CardContent className='max-h-[600px] space-y-4 overflow-y-auto'>
                  {activeTrace ? (
                    <>
                      <div className='rounded-xl border bg-muted/30 p-3.5'>
                        <div className='text-[11px] font-medium text-muted-foreground'>输入提示 / 对话上下文</div>
                        <p className='mt-1 whitespace-pre-wrap break-words text-xs leading-relaxed text-foreground'>{activeTrace.prompt}</p>
                      </div>
                      <div className='space-y-2.5'>
                        <div className='text-xs font-semibold text-muted-foreground'>工具执行流水线</div>
                        {(() => {
                          const steps = parseSteps(activeTrace.steps_json)
                          if (!steps.length) return <Empty>本次对话未调用外部工具，由模型直接作答</Empty>
                          return steps.map((st, idx) => (
                            <div key={idx} className='rounded-xl border border-border/80 bg-card p-3 text-xs'>
                              <div className='flex items-center justify-between gap-2'>
                                <div className='flex items-center gap-2'>
                                  <span className='flex size-5 items-center justify-center rounded-full bg-primary/12 font-mono text-[10px] font-bold text-primary'>{idx + 1}</span>
                                  <span className='font-mono font-semibold text-foreground'>{st.tool || st.name || 'step'}</span>
                                </div>
                                {st.ok !== undefined && (
                                  <Badge variant={st.ok ? 'default' : 'destructive'} className='h-4 px-1.5 text-[10px]'>
                                    {st.ok ? '成功' : '失败'}
                                  </Badge>
                                )}
                              </div>
                              {st.args && (
                                <pre className='mt-2 max-h-32 overflow-auto rounded-md bg-muted/50 p-2 font-mono text-[11px] text-muted-foreground'>
                                  {typeof st.args === 'string' ? st.args : JSON.stringify(st.args, null, 2)}
                                </pre>
                              )}
                              {st.result_preview && (
                                <div className='mt-2 rounded-md border border-border/50 bg-background p-2 font-mono text-[11px] text-foreground/85 break-all'>
                                  {String(st.result_preview)}
                                </div>
                              )}
                            </div>
                          ))
                        })()}
                      </div>
                    </>
                  ) : <Empty>暂无推理详情</Empty>}
                </CardContent>
              </Card>
            </div>
          ) : (
            <Empty>暂无推理轨迹记录，在群里 @FM 提问或去对话测试台运行一次即可生成</Empty>
          )}
        </TabsContent>

        {/* Tab 3: 盯梢与审批（合并原本两个经常为空的独立 Tab） */}
        <TabsContent value='goals' className='mt-4 grid gap-4 lg:grid-cols-12'>
          <Card className='lg:col-span-7'>
            <CardHeader className='pb-3'>
              <CardTitle className='text-base'>后台长期盯梢目标（{activeGoals.length} 进行中）</CardTitle>
              <CardDescription>Agent 自主心跳按周期巡检执行，发现关键变化时主动通知主人</CardDescription>
            </CardHeader>
            <CardContent className='space-y-4'>
              <div className='space-y-2 rounded-xl border bg-muted/20 p-3'>
                <div className='flex flex-wrap gap-2'>
                  <Input className='h-8 w-44 text-xs' value={goalTitle} onChange={(e) => setGoalTitle(e.target.value)} placeholder='目标标题（如：盯某价格/更新）' />
                  <Input className='h-8 min-w-48 flex-1 text-xs' value={goalInst} onChange={(e) => setGoalInst(e.target.value)} placeholder='巡检指令（发现变动做什么）' />
                </div>
                <div className='flex flex-wrap items-center justify-between gap-2 pt-1'>
                  <div className='flex items-center gap-1.5 text-xs text-muted-foreground'>
                    <span>周期(分)：</span>
                    {['15', '60', '360', '1440'].map((m) => (
                      <button
                        key={m}
                        type='button'
                        onClick={() => setGoalMin(m)}
                        className={cn(
                          'rounded border px-2 py-0.5 text-[11px]',
                          goalMin === m ? 'border-primary bg-primary/10 font-semibold text-primary' : 'border-border/60 hover:bg-muted',
                        )}
                      >
                        {m === '60' ? '1h' : m === '360' ? '6h' : m === '1440' ? '24h' : m + 'm'}
                      </button>
                    ))}
                    <Input className='h-7 w-16 text-xs' type='number' value={goalMin} onChange={(e) => setGoalMin(e.target.value)} />
                  </div>
                  <Button size='sm' className='h-7 text-xs' onClick={addGoal} disabled={busy}>
                    <Plus className='mr-1 size-3.5' /> 添加目标
                  </Button>
                </div>
              </div>

              <div className='space-y-2'>
                {goals.length ? goals.map((g) => (
                  <div key={g.id} className='flex items-start justify-between gap-3 rounded-xl border p-3'>
                    <div className='min-w-0'>
                      <div className='flex items-center gap-2'>
                        <span className='text-sm font-medium'>{g.title}</span>
                        <Badge variant={g.status === 'active' ? 'default' : 'secondary'} className='h-4 px-1.5 text-[10px]'>
                          {g.status === 'active' ? `进行中 · ${g.interval_min}m` : '已结束'}
                        </Badge>
                      </div>
                      <p className='mt-1 text-xs text-muted-foreground'>{g.instruction}</p>
                      {g.last_result && <p className='mt-1.5 rounded bg-muted/40 px-2 py-1 text-[11px] text-muted-foreground'>最近结果：{g.last_result}</p>}
                    </div>
                    {g.status === 'active' && (
                      <Button variant='outline' size='sm' className='h-7 shrink-0 text-xs' onClick={() => completeGoal(g.id)} disabled={busy}>
                        标为完成
                      </Button>
                    )}
                  </div>
                )) : <Empty>暂无长期盯梢目标，在上方输入指令即可新建</Empty>}
              </div>
            </CardContent>
          </Card>

          <Card className='lg:col-span-5'>
            <CardHeader className='pb-3'>
              <CardTitle className='flex items-center gap-2 text-base'>
                <ShieldAlert className='size-4 text-amber-500' /> 高危操作审批队列（{pendingApprovals.length}）
              </CardTitle>
              <CardDescription>Agent 申请写系统工具或敏感操作时进入此队列</CardDescription>
            </CardHeader>
            <CardContent className='space-y-2.5'>
              {approvals.length ? approvals.map((a) => (
                <div key={a.id} className='flex flex-wrap items-center justify-between gap-3 rounded-xl border p-3'>
                  <div className='min-w-0'>
                    <div className='truncate text-sm font-medium'>{a.title}</div>
                    <div className='font-mono text-[11px] text-muted-foreground'>{a.kind} · {a.id}</div>
                  </div>
                  {a.status === 'pending' ? (
                    <div className='flex gap-1.5'>
                      <Button size='sm' className='h-7 text-xs' onClick={() => decideApproval(a.id, true)} disabled={busy}>
                        <CheckCircle2 className='mr-1 size-3.5' /> 批准
                      </Button>
                      <Button size='sm' variant='outline' className='h-7 text-xs' onClick={() => decideApproval(a.id, false)} disabled={busy}>
                        <XCircle className='mr-1 size-3.5' /> 拒绝
                      </Button>
                    </div>
                  ) : <Badge variant='secondary'>{a.status}</Badge>}
                </div>
              )) : <Empty>当前无需人工审批的高危操作</Empty>}
            </CardContent>
          </Card>
        </TabsContent>

        {/* Tab 4: 对话测试台 */}
        <TabsContent value='playground' className='mt-4 grid gap-4 lg:grid-cols-12'>
          <Card className='lg:col-span-5'>
            <CardHeader className='pb-3'>
              <CardTitle className='text-base'>沙盒交互测试台</CardTitle>
              <CardDescription>直接触发线上 `fmbot` 推理循环，验证工具调用与分段排版</CardDescription>
            </CardHeader>
            <CardContent className='space-y-3'>
              <div className='flex flex-wrap gap-2'>
                <Select value={askPlat} onValueChange={(v: any) => setAskPlat(v)}>
                  <SelectTrigger className='h-8 w-28 text-xs'><SelectValue /></SelectTrigger>
                  <SelectContent>
                    <SelectItem value='qq'>QQ 渠道</SelectItem>
                    <SelectItem value='matrix'>Matrix 房间</SelectItem>
                  </SelectContent>
                </Select>
                <Select value={askHl} onValueChange={(v: any) => setAskHl(v)}>
                  <SelectTrigger className='h-8 w-32 text-xs'><SelectValue /></SelectTrigger>
                  <SelectContent>
                    <SelectItem value='auto'>拟人：按设定</SelectItem>
                    <SelectItem value='true'>拟人：强制开</SelectItem>
                    <SelectItem value='false'>拟人：强制关</SelectItem>
                  </SelectContent>
                </Select>
              </div>

              <div className='flex flex-wrap gap-1.5'>
                {[
                  { label: '自我介绍', q: 'fm 你能干嘛' },
                  { label: '实时搜索', q: '帮我查一下今天科技圈大新闻' },
                  { label: '查世界定位', q: 'fm 你现在在哪，吃的啥' },
                  { label: 'B站热榜', q: '看看今天B站热门前3是什么' },
                ].map((p) => (
                  <button
                    key={p.label}
                    type='button'
                    onClick={() => setAskText(p.q)}
                    className='rounded-full border border-border/70 bg-muted/40 px-2.5 py-1 text-[11px] text-muted-foreground hover:bg-muted hover:text-foreground'
                  >
                    {p.label}
                  </button>
                ))}
              </div>

              <div className='flex gap-2'>
                <Input
                  value={askText}
                  onChange={(e) => setAskText(e.target.value)}
                  onKeyDown={(e) => { if (e.key === 'Enter' && !asking) runAsk() }}
                  placeholder='输入指令（如：帮我查……）'
                />
                <Button onClick={() => runAsk()} disabled={asking}>
                  <Play className='mr-1 size-4' /> {asking ? '推理中…' : '发送'}
                </Button>
              </div>
            </CardContent>
          </Card>

          <Card className='lg:col-span-7'>
            <CardHeader className='pb-3'>
              <div className='flex items-center justify-between'>
                <CardTitle className='text-base'>实测输出与调用步骤</CardTitle>
                {askRes && (
                  <Badge variant={askRes.ok !== false ? 'default' : 'destructive'}>
                    {askRes.ok !== false ? `${fmtMs(askRes.duration_ms || 0)} · ${askRes.model || askRes.provider || 'ok'}` : '执行失败'}
                  </Badge>
                )}
              </div>
            </CardHeader>
            <CardContent>
              {askRes ? (
                <div className='space-y-3'>
                  {askRes.error ? (
                    <div className='rounded-lg border border-destructive/40 bg-destructive/5 p-3 text-xs text-destructive'>{askRes.error}</div>
                  ) : (
                    <>
                      <pre className='whitespace-pre-wrap break-words rounded-xl border bg-muted/25 p-4 text-sm leading-relaxed'>
                        {askRes.reply || askRes.text || JSON.stringify(askRes, null, 2)}
                      </pre>
                      {Array.isArray(askRes.steps) && askRes.steps.length > 0 && (
                        <div className='space-y-1.5'>
                          <div className='text-xs font-medium text-muted-foreground'>触发工具（{askRes.steps.length}）</div>
                          <div className='flex flex-wrap gap-1.5'>
                            {askRes.steps.map((s: any, i: number) => (
                              <Badge key={i} variant='outline' className='font-mono text-[11px]'>{s.tool || s.name || 'step'}</Badge>
                            ))}
                          </div>
                        </div>
                      )}
                    </>
                  )}
                </div>
              ) : (
                <Empty>在左侧选择预设或输入测试问题，实时查看 FM 的回答与工具执行链</Empty>
              )}
            </CardContent>
          </Card>
        </TabsContent>
      </Tabs>
    </div>
  )
}
