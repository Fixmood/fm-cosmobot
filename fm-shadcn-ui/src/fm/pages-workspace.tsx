import { useCallback, useEffect, useRef, useState } from 'react'
import { toast } from 'sonner'
import {
  Area, AreaChart, Bar, BarChart, CartesianGrid, ResponsiveContainer, Tooltip, XAxis, YAxis,
} from 'recharts'
import {
  ArrowUpRight, Compass, Cpu, MessagesSquare, RefreshCw, Search, Send, ShieldCheck, Sparkles, Trash2, Trophy, Users,
} from 'lucide-react'
import { Badge } from '@/components/ui/badge'
import { Button } from '@/components/ui/button'
import { Card, CardContent, CardDescription, CardHeader, CardTitle } from '@/components/ui/card'
import { Input } from '@/components/ui/input'
import { Sheet, SheetContent, SheetDescription, SheetHeader, SheetTitle } from '@/components/ui/sheet'
import { Textarea } from '@/components/ui/textarea'
import { cn } from '@/lib/utils'
import { fmGet, fmPost, fmtMs, fmtNum, fmtTime, imgSrc } from '@/lib/fm-api'
import { confirmAsk, Empty, go, PageHeader, PageSkeleton, QQAvatar } from './app'

function msgSender(m: any) {
  if (m && (m.is_bot || String(m.sender_id || '') === '3471095459')) return 'FM'
  return m?.sender_username || m?.sender_name || m?.sender_id || '未知'
}
function msgText(m: any) {
  const t = String(m?.body_text || m?.content || m?.text || '').trim()
  if (t) return t
  const imgs = m?.images || []
  return imgs.length ? `[图片 ×${imgs.length}]` : '[多媒体消息]'
}

function MessageSheet({ msg, groupMap, onClose }: { msg: any; groupMap: Record<string, string>; onClose: () => void }) {
  const imgs = (msg?.images || []).map(imgSrc).filter(Boolean)
  const cid = String(msg?.chat_id || msg?.group_id || '')
  return (
    <Sheet open={!!msg} onOpenChange={(o) => { if (!o) onClose() }}>
      <SheetContent className='w-full sm:max-w-lg'>
        <SheetHeader>
          <SheetTitle className='flex items-center gap-2'>
            <QQAvatar id={msg?.is_bot ? '3471095459' : msg?.sender_id} name={msgSender(msg)} />
            <span>{msgSender(msg)}</span>
          </SheetTitle>
          <SheetDescription>{(cid && groupMap[cid]) || (cid ? `会话 ${cid}` : '私聊')} · {fmtTime(msg?.recorded_at || msg?.created_at)}</SheetDescription>
        </SheetHeader>
        <div className='mt-4 space-y-4 overflow-y-auto px-4 pb-6'>
          <div className='grid grid-cols-2 gap-3 text-xs'>
            <div className='rounded-lg border bg-muted/40 p-3'>
              <div className='text-muted-foreground'>发送者 ID</div>
              <div className='mt-1 font-mono font-medium'>{msg?.sender_id || '—'}</div>
            </div>
            <div className='rounded-lg border bg-muted/40 p-3'>
              <div className='text-muted-foreground'>会话 ID</div>
              <div className='mt-1 font-mono font-medium'>{cid || '私聊'}</div>
            </div>
          </div>
          <pre className='whitespace-pre-wrap break-words rounded-lg border bg-muted/30 p-3.5 text-sm leading-relaxed'>{msgText(msg)}</pre>
          {imgs.length > 0 && (
            <div className='space-y-2'>
              {imgs.map((u: string, i: number) => (
                <img key={i} src={u} alt='图片' className='max-h-96 w-full rounded-lg border object-contain bg-muted/20' />
              ))}
            </div>
          )}
        </div>
      </SheetContent>
    </Sheet>
  )
}

/* ── 1. 概览 ── */
export function OverviewPage() {
  const [data, setData] = useState<any>(null)
  const [doctor, setDoctor] = useState<any>(null)
  const [activeMsg, setActiveMsg] = useState<any>(null)

  const load = useCallback(async () => {
    const [mod, hl, grp, msgs, aMsg, aLat, lb, fmbot] = await Promise.all([
      fmGet('/api/v2/models').catch(() => ({})),
      fmGet('/api/v2/humanlike').catch(() => ({ scopes: [] })),
      fmGet('/api/v2/groups').catch(() => ({ items: [] })),
      fmGet('/api/v2/messages?limit=7').catch(() => ({ rows: [] })),
      fmGet('/api/v2/analytics/messages?days=7').catch(() => ({ daily: [] })),
      fmGet('/api/v2/analytics/latency?days=7').catch(() => ({ ms: {}, histogram: [] })),
      fmGet('/api/v2/members/leaderboard?days=7&limit=6').catch(() => ({})),
      fmGet('/api/v2/fmbot/overview', 4000).catch(() => null),
    ])
    const groups = grp.items || grp.groups || []
    const groupMap: Record<string, string> = {}
    groups.forEach((g: any) => { if (g.group_id != null) groupMap[String(g.group_id)] = g.name || String(g.group_id) })
    setData({ mod, hl, groups, groupMap, msgs, aMsg, aLat, lb, quota: null, world: null, fmbot })
    fmGet('/api/v2/models/quota', 6000).then((q) => setData((prev: any) => (prev ? { ...prev, quota: q } : prev))).catch(() => {})
    fmGet('/api/v2/world/state', 5000).then((w) => setData((prev: any) => (prev ? { ...prev, world: w } : prev))).catch(() => {})
  }, [])

  useEffect(() => { load() }, [load])

  const runSleep = async () => {
    if (!(await confirmAsk('执行夜间记忆整理 (Sleep)？', '去重记忆文件、压缩空行并清理过期备份。'))) return
    try {
      const r = await fmPost('/api/v2/memory/sleep', {})
      toast.success(`整理完成：清理 ${r.cleaned_files || 0} 个文件，节省 ${r.lines_saved || 0} 行`)
    } catch (e: any) { toast.error('整理失败：' + e.message) }
  }

  const runDoctor = async () => {
    try { setDoctor(await fmGet('/api/v2/doctor')) }
    catch (e: any) { toast.error('体检失败：' + e.message) }
  }

  if (!data) return <PageSkeleton variant='overview' />

  const daily = (data.aMsg?.daily || []).map((d: any) => ({ ...d, day: String(d.date || '').slice(5) }))
  const hist = data.aLat?.histogram || []
  const todayTotal = daily.length ? daily[daily.length - 1].total || 0 : 0
  const p50 = data.aLat?.ms?.p50 || 0
  const p90 = data.aLat?.ms?.p90 || 0
  const curProvider = data.mod?.active_model_label || data.mod?.current_provider || '—'
  const msgList = data.msgs?.rows || []
  const ranks = data.lb?.items || []
  const curAccCard = (data.quota?.account_cards || []).find((c: any) => c.is_current) || (data.quota?.account_cards || [])[0]
  const wState = data.world?.state || data.world || {}

  return (
    <div className='space-y-6'>
      <PageHeader
        title='概览'
        desc={
          <span className='inline-flex flex-wrap items-center gap-2'>
            <span className='inline-flex items-center gap-1.5 rounded-full bg-emerald-500/10 px-2 py-0.5 text-xs font-medium text-emerald-600 dark:text-emerald-400'>
              <span className='size-1.5 rounded-full bg-emerald-500 animate-pulse' />
              FMBot 在线 · {((data.fmbot?.builtin_skills || []).length || 38)} 项原生能力
            </span>
            <span>· 7 日中位延迟 {fmtMs(p50)}</span>
          </span>
        }
        actions={
          <>
            <Button variant='outline' size='sm' onClick={runSleep}><Sparkles className='mr-1.5 size-3.5' />记忆整理</Button>
            <Button variant='outline' size='sm' onClick={runDoctor}><ShieldCheck className='mr-1.5 size-3.5' />系统体检</Button>
            <Button size='sm' className='shadow-xs shadow-primary/20' onClick={() => go('models')}>切换模型</Button>
          </>
        }
      />

      {/* 顶部实时态势驾驶舱 */}
      <Card className='relative overflow-hidden border-primary/25 bg-gradient-to-br from-primary/[0.06] via-card to-card'>
        <CardContent className='flex flex-wrap items-center justify-between gap-4 py-4'>
          <div className='flex flex-wrap items-center gap-5 min-w-0'>
            <div className='flex items-center gap-3 min-w-0'>
              <div className='flex size-10 shrink-0 items-center justify-center rounded-xl bg-primary/12 text-primary ring-1 ring-primary/25'>
                <Cpu className='size-5' />
              </div>
              <div className='min-w-0'>
                <div className='text-[11px] font-medium text-muted-foreground'>当前主通道模型</div>
                <div className='truncate font-mono text-sm font-semibold text-foreground'>{curProvider}</div>
              </div>
            </div>

            {curAccCard?.bars?.length > 0 && (
              <div className='flex flex-wrap items-center gap-3 border-l border-border/70 pl-4'>
                {curAccCard.bars.slice(0, 2).map((b: any) => {
                  const pct = Math.max(0, Math.min(100, Number(b.pct ?? 0)))
                  const cls = b.status === 'danger' ? 'bg-rose-500' : b.status === 'warn' ? 'bg-amber-500' : 'bg-emerald-500'
                  return (
                    <div key={b.label} onClick={() => go('models')} className='w-28 cursor-pointer'>
                      <div className='flex items-center justify-between text-[11px]'>
                        <span className='truncate text-muted-foreground'>{b.label}</span>
                        <span className='font-mono font-semibold'>{b.pct_text}</span>
                      </div>
                      <div className='mt-1 h-1.5 overflow-hidden rounded-full bg-muted'>
                        <div className={cn('h-full rounded-full transition-all', cls)} style={{ width: `${pct}%` }} />
                      </div>
                    </div>
                  )
                })}
              </div>
            )}

            {wState?.city && (
              <div onClick={() => go('world')} className='flex cursor-pointer items-center gap-2.5 border-l border-border/70 pl-4 transition-opacity hover:opacity-80'>
                <div className='flex size-8 shrink-0 items-center justify-center rounded-lg bg-emerald-500/12 text-emerald-600 dark:text-emerald-400'>
                  <Compass className='size-4' />
                </div>
                <div className='min-w-0'>
                  <div className='text-[11px] text-muted-foreground'>此刻地球足迹</div>
                  <div className='truncate text-xs font-medium'>{wState.city} · {wState.road || wState.place || '漫游中'}</div>
                </div>
              </div>
            )}
          </div>

          <div className='flex items-center gap-2'>
            <Button variant='outline' size='sm' className='h-8 text-xs' onClick={() => go('skills')}>技能与盯梢</Button>
            <Button variant='outline' size='sm' className='h-8 text-xs' onClick={() => go('chat')}>实时聊天</Button>
          </div>
        </CardContent>
      </Card>

      <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-4'>
        {[
          { k: '活跃群聊', v: fmtNum(data.groups.length), s: '管理群备注与能力', to: 'groups', icon: Users, tint: 'bg-indigo-500/12 text-indigo-600 dark:text-indigo-400' },
          { k: '拟人模式开启', v: fmtNum((data.hl?.scopes || []).length), s: '真人短句与口癖防重', to: 'humanlike', icon: Sparkles, tint: 'bg-violet-500/12 text-violet-600 dark:text-violet-400' },
          { k: '今日消息量', v: fmtNum(todayTotal), s: `全量归档 ${fmtNum(data.msgs?.total || 0)} 条`, to: 'chat', icon: MessagesSquare, tint: 'bg-emerald-500/12 text-emerald-600 dark:text-emerald-400' },
          { k: '7 日跟打成绩', v: fmtNum(data.lb?.records || 0), s: `全群均速 ${data.lb?.avg_speed ? Number(data.lb.avg_speed).toFixed(1) : '—'} 字/分`, to: 'typing', icon: Trophy, tint: 'bg-amber-500/12 text-amber-600 dark:text-amber-400' },
        ].map((it) => {
          const Icon = it.icon
          return (
            <Card key={it.k} onClick={() => go(it.to)} className='fm-card-elevated group cursor-pointer'>
              <CardHeader className='flex flex-row items-center justify-between space-y-0 pb-2'>
                <CardTitle className='text-sm font-medium text-muted-foreground'>{it.k}</CardTitle>
                <div className={cn('flex size-8 items-center justify-center rounded-lg', it.tint)}>
                  <Icon className='size-4' />
                </div>
              </CardHeader>
              <CardContent>
                <div className='flex items-baseline justify-between'>
                  <div className='text-2xl font-bold tracking-tight tabular-nums'>{it.v}</div>
                  <ArrowUpRight className='size-4 text-muted-foreground/50 transition-transform group-hover:translate-x-0.5 group-hover:-translate-y-0.5 group-hover:text-primary' />
                </div>
                <p className='mt-1 text-xs text-muted-foreground'>{it.s}</p>
              </CardContent>
            </Card>
          )
        })}
      </div>

      <div className='grid gap-4 lg:grid-cols-7'>
        <Card className='lg:col-span-4'>
          <CardHeader className='flex flex-row items-center justify-between'>
            <div>
              <CardTitle className='text-base'>近 7 天群聊消息趋势</CardTitle>
              <CardDescription>累计 {fmtNum(daily.reduce((s: number, r: any) => s + (r.total || 0), 0))} 条消息</CardDescription>
            </div>
          </CardHeader>
          <CardContent className='h-64'>
            <ResponsiveContainer width='100%' height='100%'>
              <AreaChart data={daily} margin={{ top: 8, right: 8, left: -16, bottom: 0 }}>
                <defs>
                  <linearGradient id='fmMsgFill' x1='0' y1='0' x2='0' y2='1'>
                    <stop offset='0%' stopColor='var(--chart-1)' stopOpacity={0.28} />
                    <stop offset='100%' stopColor='var(--chart-1)' stopOpacity={0} />
                  </linearGradient>
                </defs>
                <CartesianGrid strokeDasharray='3 3' vertical={false} className='stroke-border/70' />
                <XAxis dataKey='day' tickLine={false} axisLine={false} fontSize={12} className='fill-muted-foreground' />
                <YAxis tickLine={false} axisLine={false} fontSize={12} className='fill-muted-foreground' />
                <Tooltip contentStyle={{ borderRadius: 10, fontSize: 12, border: '1px solid var(--border)', background: 'var(--popover)', color: 'var(--popover-foreground)' }} />
                <Area type='monotone' dataKey='total' name='消息数' stroke='var(--chart-1)' strokeWidth={2.25} fill='url(#fmMsgFill)' />
              </AreaChart>
            </ResponsiveContainer>
          </CardContent>
        </Card>

        <Card className='lg:col-span-3'>
          <CardHeader>
            <CardTitle className='text-base'>响应耗时分布</CardTitle>
            <CardDescription>P50 {fmtMs(p50)} · P90 {fmtMs(p90)}</CardDescription>
          </CardHeader>
          <CardContent className='h-64'>
            <ResponsiveContainer width='100%' height='100%'>
              <BarChart data={hist} margin={{ top: 8, right: 4, left: -20, bottom: 0 }}>
                <CartesianGrid strokeDasharray='3 3' vertical={false} className='stroke-border/70' />
                <XAxis dataKey='bucket' tickLine={false} axisLine={false} fontSize={11} className='fill-muted-foreground' />
                <YAxis tickLine={false} axisLine={false} fontSize={11} className='fill-muted-foreground' />
                <Tooltip contentStyle={{ borderRadius: 10, fontSize: 12, border: '1px solid var(--border)', background: 'var(--popover)', color: 'var(--popover-foreground)' }} />
                <Bar dataKey='count' name='次数' fill='var(--chart-2)' radius={[6, 6, 0, 0]} maxBarSize={26} />
              </BarChart>
            </ResponsiveContainer>
          </CardContent>
        </Card>
      </div>

      <div className='grid gap-4 lg:grid-cols-2'>
        <Card>
          <CardHeader className='flex flex-row items-center justify-between'>
            <CardTitle className='text-base'>最新消息</CardTitle>
            <Button variant='ghost' size='sm' onClick={() => go('chat')}>进入聊天室 →</Button>
          </CardHeader>
          <CardContent className='divide-y'>
            {msgList.length ? msgList.slice(0, 6).map((m: any) => (
              <div key={m.id} onClick={() => setActiveMsg(m)} className='flex cursor-pointer items-center gap-3 py-2.5 transition-colors hover:bg-muted/40 rounded-md px-2'>
                <QQAvatar id={m.is_bot ? '3471095459' : m.sender_id} name={msgSender(m)} />
                <div className='min-w-0 flex-1'>
                  <div className='flex items-center gap-2'>
                    <span className='truncate text-sm font-medium'>{msgSender(m)}</span>
                    <Badge variant='outline' className='text-[11px] font-normal'>{data.groupMap[String(m.chat_id)] || '私聊'}</Badge>
                  </div>
                  <p className='truncate text-xs text-muted-foreground'>{msgText(m)}</p>
                </div>
                <span className='shrink-0 font-mono text-[11px] text-muted-foreground'>{fmtTime(m.recorded_at).slice(6)}</span>
              </div>
            )) : <Empty>暂无消息</Empty>}
          </CardContent>
        </Card>

        <Card>
          <CardHeader className='flex flex-row items-center justify-between'>
            <CardTitle className='text-base'>近 7 天跟打排行</CardTitle>
            <Button variant='ghost' size='sm' onClick={() => go('typing')}>完整榜单 →</Button>
          </CardHeader>
          <CardContent className='divide-y'>
            {ranks.length ? ranks.slice(0, 6).map((r: any, i: number) => (
              <div key={r.user_id || i} className='flex items-center gap-3 py-2.5 px-2'>
                <span className={cn('flex size-6 shrink-0 items-center justify-center rounded-md text-xs font-bold',
                  i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{r.rank || i + 1}</span>
                <QQAvatar id={r.user_id} name={r.user_name} />
                <div className='min-w-0 flex-1'>
                  <div className='truncate text-sm font-medium'>{r.user_name || r.user_id}</div>
                  <div className='text-xs text-muted-foreground'>极速 {r.best_speed ? Number(r.best_speed).toFixed(1) : '—'} · 键准 {r.avg_accuracy ? Number(r.avg_accuracy).toFixed(1) + '%' : '—'}</div>
                </div>
                <div className='text-right font-mono text-sm font-semibold'>{r.avg_speed ? Number(r.avg_speed).toFixed(1) : '—'}<span className='ml-1 text-[11px] font-normal text-muted-foreground'>字/分</span></div>
              </div>
            )) : <Empty>暂无跟打记录</Empty>}
          </CardContent>
        </Card>
      </div>

      <MessageSheet msg={activeMsg} groupMap={data.groupMap} onClose={() => setActiveMsg(null)} />

      <Sheet open={!!doctor} onOpenChange={(o) => { if (!o) setDoctor(null) }}>
        <SheetContent>
          <SheetHeader>
            <SheetTitle>系统体检报告</SheetTitle>
            <SheetDescription>{doctor?.all_ok ? '全部检查项健康' : '存在需要关注的项目'}</SheetDescription>
          </SheetHeader>
          <div className='mt-4 divide-y overflow-y-auto px-4'>
            {(doctor?.checks || []).map((c: any, i: number) => (
              <div key={i} className='flex items-center justify-between gap-3 py-3'>
                <div className='min-w-0'>
                  <div className='text-sm font-medium'>{c.name || c.id}</div>
                  <div className='text-xs text-muted-foreground'>{c.detail || c.message || ''}</div>
                </div>
                <Badge variant={c.ok ? 'default' : 'destructive'}>{c.ok ? '正常' : '异常'}</Badge>
              </div>
            ))}
          </div>
        </SheetContent>
      </Sheet>
    </div>
  )
}

/* ── 2. 实时聊天（仿 QQ 双栏 + 群聊/私聊切换 + 删除对话） ── */
export function ChatPage() {
  const [chats, setChats] = useState<any[]>([])
  const [hiddenCount, setHiddenCount] = useState(0)
  const [kind, setKind] = useState<'group' | 'private'>('group')
  const [search, setSearch] = useState('')
  const [activeId, setActiveId] = useState('')
  const [rows, setRows] = useState<any[]>([])
  const [localSent, setLocalSent] = useState<Record<string, any[]>>({})
  const [draft, setDraft] = useState('')
  const [sending, setSending] = useState(false)
  const [inspectMsg, setInspectMsg] = useState<any>(null)
  const streamRef = useRef<HTMLDivElement | null>(null)

  const loadChats = useCallback(async () => {
    const res = await fmGet('/api/v2/chats').catch(() => ({ items: [], hidden_count: 0 }))
    const items = res.items || []
    setChats(items)
    setHiddenCount(res.hidden_count || 0)
    setActiveId((prev) => {
      if (prev && items.some((c: any) => String(c.chat_id) === prev)) return prev
      const first = items.find((c: any) => c.kind === kind) || items[0]
      return first ? String(first.chat_id) : ''
    })
  }, [kind])

  useEffect(() => { loadChats() }, [loadChats])

  const loadMessages = useCallback(async (forceScroll = false) => {
    if (!activeId) { setRows([]); return }
    const res = await fmGet(`/api/v2/messages?limit=50&offset=0&chat=${encodeURIComponent(activeId)}`).catch(() => ({ rows: [] }))
    const serverRows = (res.rows || []).slice().reverse()
    setRows(serverRows)
    if (forceScroll) {
      requestAnimationFrame(() => { if (streamRef.current) streamRef.current.scrollTop = streamRef.current.scrollHeight })
    }
  }, [activeId])

  useEffect(() => {
    loadMessages(true)
    const t = window.setInterval(() => loadMessages(false), 4000)
    return () => window.clearInterval(t)
  }, [loadMessages])

  const visibleChats = chats.filter((c) => c.kind === kind && (!search.trim() || `${c.name} ${c.chat_id}`.toLowerCase().includes(search.toLowerCase())))
  const activeChat = chats.find((c) => String(c.chat_id) === activeId)
  const groupCount = chats.filter((c) => c.kind === 'group').length
  const privateCount = chats.filter((c) => c.kind === 'private').length
  const groupMap = Object.fromEntries(chats.map((c) => [String(c.chat_id), c.name]))

  const mergedRows = [...rows, ...(localSent[activeId] || []).filter((lm) => !rows.some((r) => String(r.body_text || '').trim() === String(lm.body_text || '').trim()))]

  const onDelete = async (cid: string, name: string) => {
    if (!(await confirmAsk('删除该对话？', `将把「${name || cid}」从对话列表移除（可在底部随时恢复）。`, true))) return
    try {
      await fmPost('/api/v2/chats/delete', { chat_id: cid, action: 'hide' })
      toast.success('已删除对话')
      if (activeId === cid) setActiveId('')
      await loadChats()
    } catch (e: any) { toast.error('删除失败：' + e.message) }
  }

  const onSend = async () => {
    if (!activeId || !draft.trim() || sending) return
    const text = draft.trim()
    setSending(true)
    try {
      const res: any = await fmPost('/api/v2/actions/run', { name: 'send_message', chat_id: activeId, text, kind: activeChat?.kind || 'group' })
      if (res?.ok === false) throw new Error(res.error || '发送失败')
      if (res?.result?.ok === false) throw new Error(res.result.error || '发送失败')
      setDraft('')
      const now = Date.now()
      setLocalSent((prev) => ({
        ...prev,
        [activeId]: [...(prev[activeId] || []), { id: 'local-' + now, recorded_at: new Date(now).toISOString(), chat_id: activeId, sender_id: '3471095459', sender_username: 'FM', is_bot: 1, body_text: text, images: [] }],
      }))
      requestAnimationFrame(() => { if (streamRef.current) streamRef.current.scrollTop = streamRef.current.scrollHeight })
    } catch (e: any) { toast.error('发送失败：' + e.message) }
    finally { setSending(false) }
  }

  return (
    <div className='grid h-[calc(100svh-8.5rem)] min-h-[540px] grid-cols-1 overflow-hidden rounded-xl border bg-card md:grid-cols-[270px_1fr]'>
      {/* 左侧会话栏 */}
      <div className='flex min-h-0 flex-col border-b bg-muted/20 md:border-r md:border-b-0'>
        <div className='space-y-2 border-b p-3'>
          <div className='grid grid-cols-2 gap-1 rounded-lg bg-muted p-1'>
            <button type='button' onClick={() => { setKind('group'); const f = chats.find((c) => c.kind === 'group'); setActiveId(f ? String(f.chat_id) : '') }}
              className={cn('rounded-md py-1 text-xs font-medium transition-colors', kind === 'group' ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground')}>
              群聊 ({groupCount})
            </button>
            <button type='button' onClick={() => { setKind('private'); const f = chats.find((c) => c.kind === 'private'); setActiveId(f ? String(f.chat_id) : '') }}
              className={cn('rounded-md py-1 text-xs font-medium transition-colors', kind === 'private' ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground')}>
              私聊 ({privateCount})
            </button>
          </div>
          <div className='relative'>
            <Search className='pointer-events-none absolute top-2.5 left-2.5 size-3.5 text-muted-foreground' />
            <Input value={search} onChange={(e) => setSearch(e.target.value)} placeholder='搜索会话…' className='h-8 pl-8 text-xs' />
          </div>
        </div>
        <div className='min-h-0 flex-1 overflow-y-auto overflow-x-hidden'>
          <div className='space-y-0.5 p-2'>
            {visibleChats.map((c) => {
              const cid = String(c.chat_id)
              const active = cid === activeId
              return (
                <div key={cid} onClick={() => setActiveId(cid)}
                  className={cn('group flex min-w-0 cursor-pointer items-center gap-2.5 rounded-lg px-2.5 py-2 transition-colors',
                    active ? 'bg-background shadow-xs ring-1 ring-border' : 'hover:bg-muted/60')}>
                  <QQAvatar id={cid} name={c.name} group={c.kind === 'group'} />
                  <div className='min-w-0 flex-1'>
                    <div className='truncate text-sm font-medium'>{c.name}</div>
                    <div className='truncate font-mono text-[11px] text-muted-foreground'>{cid}</div>
                  </div>
                  <Button variant='ghost' size='icon' className='size-6 shrink-0 opacity-0 group-hover:opacity-100 hover:text-destructive'
                    onClick={(e) => { e.stopPropagation(); onDelete(cid, c.name) }} title='删除对话'>
                    <Trash2 className='size-3.5' />
                  </Button>
                </div>
              )
            })}
            {!visibleChats.length && <Empty>暂无{kind === 'group' ? '群聊' : '私聊'}</Empty>}
          </div>
        </div>
        {hiddenCount > 0 && (
          <div className='border-t p-2'>
            <Button variant='ghost' size='sm' className='w-full text-xs text-muted-foreground'
              onClick={async () => { await fmPost('/api/v2/chats/delete', { action: 'restore_all' }); toast.success('已恢复全部对话'); loadChats() }}>
              恢复已删除的 {hiddenCount} 个对话
            </Button>
          </div>
        )}
      </div>

      {/* 右侧聊天窗 */}
      <div className='flex min-h-0 flex-col bg-muted/10'>
        <div className='flex h-14 shrink-0 items-center justify-between border-b bg-card/90 px-4 backdrop-blur-sm'>
          <div className='flex items-center gap-2.5 min-w-0'>
            {activeChat && <QQAvatar id={activeChat.chat_id} name={activeChat.name} group={activeChat.kind === 'group'} />}
            <div className='min-w-0'>
              <div className='truncate text-sm font-semibold'>{activeChat?.name || '请选择左侧会话'}</div>
              <div className='font-mono text-[11px] text-muted-foreground'>{activeId ? `${activeChat?.kind === 'private' ? 'QQ 私聊' : 'QQ 群'} ${activeId}` : '—'}</div>
            </div>
          </div>
          <div className='flex items-center gap-2'>
            <Button variant='outline' size='sm' onClick={() => loadMessages(true)}><RefreshCw className='size-3.5' /></Button>
            {activeId && <Button variant='destructive' size='sm' onClick={() => onDelete(activeId, activeChat?.name || activeId)}>删除对话</Button>}
          </div>
        </div>

        <div ref={streamRef} className='fm-chat-bg flex-1 space-y-3.5 overflow-y-auto p-4 md:p-5'>
          {mergedRows.map((m, idx) => {
            const mine = !!m.is_bot || String(m.sender_id || '') === '3471095459'
            const imgs = (m.images || []).map(imgSrc).filter(Boolean)
            const txt = String(m.body_text || m.content || m.text || '').trim()
            const imgOnly = !txt && imgs.length > 0
            return (
              <div key={m.id || idx} className={cn('flex items-start gap-2.5', mine && 'flex-row-reverse')}>
                <QQAvatar id={mine ? '3471095459' : m.sender_id} name={msgSender(m)} className='size-9 ring-1 ring-border/70' />
                <div className={cn('flex max-w-[75%] flex-col gap-1', mine && 'items-end')}>
                  <div className='flex items-center gap-1.5 text-[11px] text-muted-foreground'>
                    <span className='font-medium text-foreground/80'>{msgSender(m)}</span>
                    <span className='font-mono text-[10px] opacity-80'>{fmtTime(m.recorded_at).slice(6)}</span>
                  </div>
                  <div onClick={() => setInspectMsg(m)}
                    className={cn('w-fit cursor-pointer text-sm leading-relaxed whitespace-pre-wrap break-words transition-shadow hover:shadow-sm',
                      imgOnly ? '' : 'rounded-2xl border px-3.5 py-2 shadow-2xs',
                      !imgOnly && (mine ? 'rounded-tr-sm border-primary/80 bg-gradient-to-br from-primary to-indigo-600 text-primary-foreground' : 'rounded-tl-sm border-border/80 bg-card text-card-foreground'))}>
                    {txt || (imgs.length ? null : <span className='text-muted-foreground'>[多媒体消息]</span>)}
                    {imgs.length > 0 && (
                      <div className={cn('flex flex-wrap gap-1.5', txt && 'mt-2')}>
                        {imgs.map((u: string, i: number) => <img key={i} src={u} alt='图片' loading='lazy' className='max-h-56 max-w-60 rounded-lg border object-cover' />)}
                      </div>
                    )}
                  </div>
                </div>
              </div>
            )
          })}
          {!mergedRows.length && <Empty>该会话暂无消息</Empty>}
        </div>

        <div className='border-t bg-card p-3'>
          <div className='flex items-end gap-2 rounded-xl border bg-background p-1.5 shadow-2xs focus-within:ring-2 focus-within:ring-primary/25'>
            <Textarea value={draft} onChange={(e) => setDraft(e.target.value)} rows={2}
              onKeyDown={(e) => { if (e.key === 'Enter' && !e.shiftKey) { e.preventDefault(); onSend() } }}
              placeholder={activeId ? `以 FM 身份发送至「${activeChat?.name || activeId}」（Enter 发送）…` : '请先选择左侧会话'}
              disabled={!activeId} className='min-h-[48px] resize-none border-0 bg-transparent shadow-none focus-visible:ring-0' />
            <Button onClick={onSend} disabled={!activeId || !draft.trim() || sending} className='mb-0.5 shrink-0'><Send className='mr-1.5 size-3.5' />发送</Button>
          </div>
        </div>
      </div>

      <MessageSheet msg={inspectMsg} groupMap={groupMap} onClose={() => setInspectMsg(null)} />
    </div>
  )
}

/* ── 3. 历史消息 ── */
export function HistoryPage() {
  const [groups, setGroups] = useState<any[]>([])
  const [chat, setChat] = useState('')
  const [q, setQ] = useState('')
  const [offset, setOffset] = useState(0)
  const [res, setRes] = useState<any>({ rows: [], total: 0 })
  const [activeMsg, setActiveMsg] = useState<any>(null)
  const limit = 30

  useEffect(() => { fmGet('/api/v2/groups').then((r) => setGroups(r.items || r.groups || [])).catch(() => {}) }, [])

  const load = useCallback(async () => {
    const qs = new URLSearchParams({ limit: String(limit), offset: String(offset) })
    if (chat) qs.set('chat', chat)
    if (q.trim()) qs.set('q', q.trim())
    setRes(await fmGet('/api/v2/messages?' + qs.toString()).catch(() => ({ rows: [], total: 0 })))
  }, [chat, q, offset])
  useEffect(() => { load() }, [load])

  const groupMap = Object.fromEntries(groups.map((g) => [String(g.group_id), g.name || String(g.group_id)]))

  return (
    <div className='space-y-4'>
      <PageHeader title='历史消息' desc={`全量归档 ${fmtNum(res.total)} 条，支持按会话与关键词检索`} />
      <Card>
        <CardContent className='flex flex-wrap gap-2 pt-6'>
          <select value={chat} onChange={(e) => { setChat(e.target.value); setOffset(0) }}
            className='h-9 rounded-md border bg-background px-3 text-sm'>
            <option value=''>全部会话</option>
            {groups.map((g) => <option key={g.group_id} value={g.group_id}>{g.name || g.group_id}</option>)}
          </select>
          <Input value={q} onChange={(e) => setQ(e.target.value)} onKeyDown={(e) => { if (e.key === 'Enter') { setOffset(0); load() } }} placeholder='搜索正文或发送者…' className='flex-1 min-w-48' />
          <Button onClick={() => { setOffset(0); load() }}>查询</Button>
        </CardContent>
      </Card>
      <Card>
        <CardContent className='divide-y pt-2'>
          {(res.rows || []).map((m: any) => (
            <div key={m.id} onClick={() => setActiveMsg(m)} className='flex cursor-pointer items-center gap-3 py-3 hover:bg-muted/40 rounded-md px-2'>
              <QQAvatar id={m.is_bot ? '3471095459' : m.sender_id} name={msgSender(m)} />
              <div className='min-w-0 flex-1'>
                <div className='flex items-center gap-2'>
                  <span className='text-sm font-medium'>{msgSender(m)}</span>
                  <Badge variant='outline' className='text-[11px] font-normal'>{groupMap[String(m.chat_id)] || '私聊'}</Badge>
                </div>
                <p className='truncate text-xs text-muted-foreground'>{msgText(m)}</p>
              </div>
              <span className='shrink-0 font-mono text-xs text-muted-foreground'>{fmtTime(m.recorded_at)}</span>
            </div>
          ))}
          {!(res.rows || []).length && <Empty>无匹配消息</Empty>}
        </CardContent>
      </Card>
      <div className='flex items-center justify-between'>
        <Button variant='outline' size='sm' disabled={offset <= 0} onClick={() => setOffset((o) => Math.max(0, o - limit))}>上一页</Button>
        <span className='text-xs text-muted-foreground'>第 {Math.floor(offset / limit) + 1} 页</span>
        <Button variant='outline' size='sm' disabled={(res.rows || []).length < limit} onClick={() => setOffset((o) => o + limit)}>下一页</Button>
      </div>
      <MessageSheet msg={activeMsg} groupMap={groupMap} onClose={() => setActiveMsg(null)} />
    </div>
  )
}

/* ── 4. 群日报 ── */
function DeltaBadge({ pct }: { pct: number | null | undefined }) {
  if (pct === null || pct === undefined || Number.isNaN(Number(pct))) return null
  const val = Number(pct)
  const up = val >= 0
  return (
    <span className={cn(
      'inline-flex items-center rounded px-1.5 py-0.5 font-mono text-[10px] font-semibold',
      up ? 'bg-emerald-500/10 text-emerald-600 dark:text-emerald-400' : 'bg-rose-500/10 text-rose-600 dark:text-rose-400',
    )}>
      {up ? '+' : ''}{val.toFixed(1)}% {up ? '↑' : '↓'}
    </span>
  )
}

function buildDailyShareText(d: any, targetGroupName: string): string {
  const m = d?.messages || {}
  const t = d?.typing || {}
  const c = d?.contest || {}
  const r = d?.recalls || {}
  const fm = d?.fm_work || {}
  const dig = d?.digest || (d?.digests && d.digests[0]) || null
  const lines: string[] = []
  lines.push(`📊 【${targetGroupName || d?.group_name || '群聊'} · ${d?.date || ''} 日报】`)
  lines.push(`💬 今日真人发言 ${m.total || 0} 条（${m.active_users || 0} 人活跃），FM 答疑 ${fm.replies || 0} 次，手滑撤回 ${r.total || 0} 条`)
  if (dig?.summary) {
    lines.push('')
    lines.push(`✨ 今日看点：${dig.summary}`)
  }
  if (dig?.topics?.length) {
    lines.push(`🏷 热门议题：${dig.topics.slice(0, 4).join(' ｜ ')}`)
  }
  if (t.top?.length) {
    const top3 = t.top.slice(0, 3).map((x: any, idx: number) => `${idx + 1}.${x.user_name}(${Number(x.best_speed || 0).toFixed(1)}${x.is_pb ? ' PB!' : ''})`).join('  ')
    lines.push(`⌨️ 今日速打 Top3：${top3}`)
  }
  if (c.scores > 0 && c.items?.length) {
    lines.push(`🏆 赛文热战：${c.items.slice(0, 2).map((x: any) => `${x.name}(${x.users}人·最高${Number(x.best_speed || 0).toFixed(1)})`).join('，')}`)
  }
  if (m.top_senders?.length) {
    const talks = m.top_senders.slice(0, 3).map((x: any) => `${x.sender_name}(${x.messages}条)`).join('、')
    lines.push(`🔥 活跃水友：${talks}`)
  }
  if (r.top_senders?.[0]) {
    lines.push(`🙈 今日手滑王：${r.top_senders[0].sender_name}（撤回 ${r.top_senders[0].count} 次）`)
  }
  return lines.join('\n')
}

export function ReportPage() {
  const [groups, setGroups] = useState<any[]>([])
  const [gid, setGid] = useState('')
  const [date, setDate] = useState(() => new Date(Date.now() + 8 * 3600 * 1000).toISOString().slice(0, 10))
  const [excludeBots, setExcludeBots] = useState(true)
  const [d, setD] = useState<any>(null)
  const [err, setErr] = useState('')
  const [digestBusy, setDigestBusy] = useState(false)
  const [memberDetail, setMemberDetail] = useState<any>(null)
  const [memberLoading, setMemberLoading] = useState(false)
  const [memberTitle, setMemberTitle] = useState('')
  const [sendOpen, setSendOpen] = useState(false)
  const [sendGid, setSendGid] = useState('')
  const [sendText, setSendText] = useState('')
  const [sendBusy, setSendBusy] = useState(false)

  useEffect(() => { fmGet('/api/v2/groups').then((r) => setGroups(r.items || r.groups || [])).catch(() => {}) }, [])

  const load = useCallback(async () => {
    setErr(''); setD(null)
    try {
      const qs = new URLSearchParams({ path: '/reports/daily', date, exclude_bots: excludeBots ? '1' : '0' })
      if (gid) qs.set('group_id', gid)
      const raw: any = await fmGet('/api/v2/domain?' + qs.toString(), 20000)
      setD(raw?.data && typeof raw.data === 'object' ? raw.data : raw)
    } catch (e: any) { setErr(e.message) }
  }, [date, gid, excludeBots])
  useEffect(() => { load() }, [load])

  const onGenerateDigest = async (force = false) => {
    setDigestBusy(true)
    try {
      const res: any = await fmPost('/api/v2/reports/digest', { date, group_id: gid || undefined, force }, 35000)
      if (!res?.ok) throw new Error(res?.error || '生成失败')
      toast.success(`已提炼 ${res.count || 0} 个群的今日核心话题`)
      await load()
    } catch (e: any) { toast.error('话题提炼失败：' + e.message) }
    finally { setDigestBusy(false) }
  }

  const openMember = async (senderId: string, senderName: string) => {
    if (!senderId) return
    setMemberTitle(senderName || senderId)
    setMemberDetail(null)
    setMemberLoading(true)
    try {
      const qs = new URLSearchParams({ path: '/reports/daily/member', date, sender_id: senderId })
      if (gid) qs.set('group_id', gid)
      const raw: any = await fmGet('/api/v2/domain?' + qs.toString(), 15000)
      setMemberDetail(raw?.data && typeof raw.data === 'object' ? raw.data : raw)
    } catch (e: any) {
      toast.error('加载成员明细失败：' + e.message)
      setMemberTitle('')
    } finally { setMemberLoading(false) }
  }

  const openSendSheet = () => {
    const defGid = gid || (d?.messages?.by_group?.[0]?.group_id ? String(d.messages.by_group[0].group_id) : (groups[0]?.group_id ? String(groups[0].group_id) : ''))
    const gname = groups.find((x) => String(x.group_id) === defGid)?.name || d?.group_name || defGid
    setSendGid(defGid)
    setSendText(buildDailyShareText(d, gname))
    setSendOpen(true)
  }

  const onSendToGroup = async () => {
    if (!sendGid || !sendText.trim()) return toast.error('请选择目标群并填写简报内容')
    setSendBusy(true)
    try {
      await fmPost('/api/v2/actions/run', { name: 'send_message', chat_id: sendGid, kind: 'group', text: sendText.trim() })
      toast.success('已推送今日群日报到 QQ 群')
      setSendOpen(false)
    } catch (e: any) { toast.error('发送失败：' + e.message) }
    finally { setSendBusy(false) }
  }

  const m = d?.messages || {}
  const t = d?.typing || {}
  const comp = d?.comparison || {}
  const contest = d?.contest || {}
  const aiContest = d?.ai_contest || {}
  const recalls = d?.recalls || {}
  const fmWork = d?.fm_work || {}
  const digests: any[] = d?.digests || (d?.digest ? [d.digest] : [])
  const hours = (m.by_hour || []).map((v: number, h: number) => ({ hour: `${String(h).padStart(2, '0')}:00`, count: v }))
  const topTyping = t.top || []
  const botFiltered = Number(m.bot_filtered_messages || 0)

  return (
    <div className='space-y-6'>
      <PageHeader
        title='群日报'
        desc='AI 今日话题看点、真人互动排行、赛文与破纪录追踪、FM 出工与撤回现场'
        actions={
          <div className='flex flex-wrap items-center gap-2'>
            <select value={gid} onChange={(e) => setGid(e.target.value)} className='h-9 rounded-md border bg-background px-3 text-sm'>
              <option value=''>全部群</option>
              {groups.map((g) => <option key={g.group_id} value={g.group_id}>{g.name || g.group_id}</option>)}
            </select>
            <Input type='date' value={date} onChange={(e) => setDate(e.target.value)} className='h-9 w-40' />
            <Button
              size='sm'
              variant={excludeBots ? 'secondary' : 'outline'}
              className='h-9 text-xs'
              onClick={() => setExcludeBots((v) => !v)}
              title='默认过滤晴分身、人机QQ、FM等机器人播报消息'
            >
              <ShieldCheck className='mr-1.5 size-3.5 text-emerald-600' />
              {excludeBots ? `已滤机器人${botFiltered > 0 ? ` (${botFiltered})` : ''}` : '包含机器人'}
            </Button>
            <Button size='sm' variant='outline' className='h-9' onClick={load}>
              <RefreshCw className='mr-1.5 size-3.5' />刷新
            </Button>
            {d && (
              <Button size='sm' className='h-9' onClick={openSendSheet}>
                <Send className='mr-1.5 size-3.5' />生成简报发群
              </Button>
            )}
          </div>
        }
      />

      {err ? <Card><CardContent><Empty>暂无 {date} 日报（{err}）</Empty></CardContent></Card> : !d ? <PageSkeleton variant='overview' /> : (
        <>
          <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-4'>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <CardTitle className='text-sm font-medium text-muted-foreground'>{excludeBots ? '当日真人消息' : '当日消息总数'}</CardTitle>
                <DeltaBadge pct={comp.messages_delta_pct} />
              </CardHeader>
              <CardContent>
                <div className='text-2xl font-bold tabular-nums'>{fmtNum(m.total || 0)}</div>
                <p className='mt-1 text-xs text-muted-foreground'>
                  昨日 {fmtNum(comp.prev_messages || 0)} 条{excludeBots && botFiltered > 0 ? ` · 已剔除 bot ${fmtNum(botFiltered)} 条` : ''}
                </p>
              </CardContent>
            </Card>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <CardTitle className='text-sm font-medium text-muted-foreground'>活跃发言人数</CardTitle>
                <DeltaBadge pct={comp.users_delta_pct} />
              </CardHeader>
              <CardContent>
                <div className='text-2xl font-bold tabular-nums'>{fmtNum(m.active_users || 0)}</div>
                <p className='mt-1 text-xs text-muted-foreground'>昨日 {fmtNum(comp.prev_users || 0)} 人 · {d.group_name || '全部群'}</p>
              </CardContent>
            </Card>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <CardTitle className='text-sm font-medium text-muted-foreground'>跟打与赛文参与</CardTitle>
                <DeltaBadge pct={comp.typing_delta_pct} />
              </CardHeader>
              <CardContent>
                <div className='text-2xl font-bold tabular-nums'>{fmtNum((t.records || 0) + (contest.scores || 0))}</div>
                <p className='mt-1 text-xs text-muted-foreground'>
                  跟打 {fmtNum(t.records || 0)} ({fmtNum(t.users || 0)}人) · 赛文 {fmtNum(contest.scores || 0)}{aiContest.scores ? ` · AI赛 ${aiContest.scores}` : ''}
                </p>
              </CardContent>
            </Card>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <CardTitle className='text-sm font-medium text-muted-foreground'>当日最快跟打</CardTitle>
                {Number(t.pb_count || 0) > 0 && <Badge className='h-5 bg-emerald-600 px-1.5 text-[10px]'>破PB {t.pb_count}人</Badge>}
              </CardHeader>
              <CardContent>
                <div className='text-2xl font-bold tabular-nums'>{topTyping[0] ? Number(topTyping[0].best_speed || 0).toFixed(1) : '—'}</div>
                <p className='mt-1 truncate text-xs text-muted-foreground'>
                  {topTyping[0] ? `${topTyping[0].user_name} · 均速 ${Number(topTyping[0].avg_speed || 0).toFixed(1)}` : '暂无跟打成绩'}
                </p>
              </CardContent>
            </Card>
          </div>

          <Card className='border-indigo-500/30 bg-gradient-to-br from-indigo-500/[0.04] via-background to-background'>
            <CardHeader className='flex flex-row flex-wrap items-center justify-between gap-2 pb-3'>
              <div className='flex items-center gap-2'>
                <Sparkles className='size-4 text-indigo-500' />
                <div>
                  <CardTitle className='text-base'>今日 AI 核心话题速览</CardTitle>
                  <CardDescription>基于真人有效对话提炼核心看点与待办，不再只看流水账数字</CardDescription>
                </div>
              </div>
              <Button size='sm' variant='outline' className='h-8 text-xs' disabled={digestBusy} onClick={() => onGenerateDigest(digests.length > 0)}>
                <Sparkles className={cn('mr-1.5 size-3.5', digestBusy && 'animate-spin')} />
                {digestBusy ? 'AI 提炼中…' : (digests.length > 0 ? '重新提炼' : (gid ? '提炼本群今日话题' : '提炼 Top3 活跃群'))}
              </Button>
            </CardHeader>
            <CardContent>
              {digests.length > 0 ? (
                <div className={cn('grid gap-4', digests.length > 1 && 'lg:grid-cols-2')}>
                  {digests.map((dig: any) => (
                    <div key={dig.group_id} className='rounded-xl border bg-card/80 p-4 space-y-2.5'>
                      <div className='flex items-center justify-between gap-2'>
                        <button
                          type='button'
                          onClick={() => setGid(String(dig.group_id))}
                          className='flex items-center gap-2 text-left hover:underline'
                        >
                          <QQAvatar id={dig.group_id} name={dig.group_name} group />
                          <span className='text-sm font-semibold'>{dig.group_name || dig.group_id}</span>
                        </button>
                        <div className='flex items-center gap-1.5'>
                          <Badge variant='outline' className='font-mono text-[10px]'>{dig.msg_count || 0} 条样板</Badge>
                          {dig.model && <Badge variant='secondary' className='font-mono text-[10px]'>{dig.model}</Badge>}
                        </div>
                      </div>
                      <p className='text-sm leading-relaxed text-foreground/90'>{dig.summary}</p>
                      {Array.isArray(dig.topics) && dig.topics.length > 0 && (
                        <div className='flex flex-wrap gap-1.5 pt-0.5'>
                          {dig.topics.map((tp: string, idx: number) => (
                            <Badge key={idx} variant='secondary' className='text-[11px] font-normal'>{tp}</Badge>
                          ))}
                        </div>
                      )}
                      {Array.isArray(dig.pending) && dig.pending.length > 0 && (
                        <div className='rounded-lg border border-amber-500/30 bg-amber-500/5 px-3 py-2 text-xs text-amber-700 dark:text-amber-300 space-y-1'>
                          <div className='font-medium'>悬而未决 / 待跟进：</div>
                          {dig.pending.map((pd: string, idx: number) => (
                            <div key={idx}>• {pd}</div>
                          ))}
                        </div>
                      )}
                    </div>
                  ))}
                </div>
              ) : (
                <div className='flex flex-col items-center justify-center gap-2 py-6 text-center text-sm text-muted-foreground'>
                  <div>{date} 尚未生成 AI 话题摘要</div>
                  <Button size='sm' disabled={digestBusy} onClick={() => onGenerateDigest(false)}>
                    <Sparkles className='mr-1.5 size-3.5' />立即调用 Low 通道秒出今日话题看点
                  </Button>
                </div>
              )}
            </CardContent>
          </Card>

          <Card>
            <CardHeader className='pb-2'>
              <CardTitle className='text-base'>24 小时消息分布</CardTitle>
              <CardDescription>{excludeBots ? '仅统计真人有效互动时段分布' : '包含机器人播报的全量消息时段分布'}</CardDescription>
            </CardHeader>
            <CardContent className='h-52'>
              <ResponsiveContainer width='100%' height='100%'>
                <BarChart data={hours} margin={{ top: 6, right: 8, left: -18, bottom: 0 }}>
                  <CartesianGrid strokeDasharray='3 3' vertical={false} className='stroke-border' />
                  <XAxis dataKey='hour' tickLine={false} axisLine={false} fontSize={11} className='fill-muted-foreground' />
                  <YAxis tickLine={false} axisLine={false} fontSize={11} className='fill-muted-foreground' />
                  <Tooltip contentStyle={{ borderRadius: 8, fontSize: 12 }} />
                  <Bar dataKey='count' name='消息数' fill='var(--chart-1, #4f46e5)' radius={[4, 4, 0, 0]} maxBarSize={20} />
                </BarChart>
              </ResponsiveContainer>
            </CardContent>
          </Card>

          <div className='grid gap-4 lg:grid-cols-2'>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <div>
                  <CardTitle className='text-base'>当日{excludeBots ? '真人' : ''}发言榜</CardTitle>
                  <CardDescription>点击成员可查看今日跨群发言明细与原文</CardDescription>
                </div>
                <Users className='size-4 text-muted-foreground' />
              </CardHeader>
              <CardContent className='divide-y'>
                {(m.top_senders || []).slice(0, 12).map((s: any, i: number) => (
                  <button
                    key={s.sender_id || i}
                    type='button'
                    onClick={() => openMember(String(s.sender_id), String(s.sender_name || s.sender_id))}
                    className='flex w-full items-center gap-3 py-2.5 text-left transition-colors hover:bg-muted/40 px-1.5 rounded-md'
                  >
                    <span className={cn('flex size-6 shrink-0 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{i + 1}</span>
                    <QQAvatar id={s.sender_id} name={s.sender_name} />
                    <div className='min-w-0 flex-1'>
                      <div className='truncate text-sm font-medium'>{s.sender_name || s.sender_id}</div>
                      <div className='truncate text-[11px] text-muted-foreground'>
                        占 {s.share_pct ?? 0}%{Array.isArray(s.groups) && s.groups.length > 0 ? ` · ${s.groups.slice(0, 2).join(' / ')}` : ''}
                      </div>
                    </div>
                    <span className='font-mono text-sm font-semibold shrink-0'>{fmtNum(s.messages)} 条</span>
                    <ArrowUpRight className='size-3.5 text-muted-foreground shrink-0' />
                  </button>
                ))}
                {(!m.top_senders || m.top_senders.length === 0) && <Empty>暂无发言数据</Empty>}
              </CardContent>
            </Card>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <div>
                  <CardTitle className='text-base'>各群活跃排行</CardTitle>
                  <CardDescription>点击群名可直接下钻切换查看单群日报</CardDescription>
                </div>
                <MessagesSquare className='size-4 text-muted-foreground' />
              </CardHeader>
              <CardContent className='divide-y'>
                {(m.by_group || []).slice(0, 12).map((g: any, i: number) => (
                  <button
                    key={g.group_id || i}
                    type='button'
                    onClick={() => setGid(String(g.group_id) === gid ? '' : String(g.group_id))}
                    className={cn(
                      'flex w-full items-center gap-3 py-2.5 text-left transition-colors hover:bg-muted/40 px-1.5 rounded-md',
                      String(g.group_id) === gid && 'bg-primary/5 ring-1 ring-primary/30',
                    )}
                  >
                    <span className={cn('flex size-6 shrink-0 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{i + 1}</span>
                    <QQAvatar id={g.group_id} name={g.group_name} group />
                    <div className='min-w-0 flex-1'>
                      <div className='truncate text-sm font-medium'>{g.group_name || g.group_id}</div>
                      <div className='text-xs text-muted-foreground'>{fmtNum(g.users || 0)} 人活跃</div>
                    </div>
                    <span className='font-mono text-sm font-semibold shrink-0'>{fmtNum(g.messages)} 条</span>
                  </button>
                ))}
              </CardContent>
            </Card>
          </div>

          <div className='grid gap-4 lg:grid-cols-2'>
            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <div>
                  <CardTitle className='text-base'>FM 今日打工战报</CardTitle>
                  <CardDescription>今日群内答疑出工统计与最常呼唤 FM 的群友</CardDescription>
                </div>
                <Cpu className='size-4 text-muted-foreground' />
              </CardHeader>
              <CardContent className='space-y-4'>
                <div className='grid grid-cols-3 gap-2'>
                  <div className='rounded-lg border bg-muted/30 p-3'>
                    <div className='text-[11px] text-muted-foreground'>今日群内回复</div>
                    <div className='mt-0.5 font-mono text-lg font-bold'>{fmtNum(fmWork.replies || 0)} 次</div>
                  </div>
                  <div className='rounded-lg border bg-muted/30 p-3'>
                    <div className='text-[11px] text-muted-foreground'>服务活跃群</div>
                    <div className='mt-0.5 font-mono text-lg font-bold'>{fmtNum(fmWork.active_groups || 0)} 个</div>
                  </div>
                  <div className='rounded-lg border bg-muted/30 p-3'>
                    <div className='text-[11px] text-muted-foreground'>RAG 记忆召回</div>
                    <div className='mt-0.5 font-mono text-lg font-bold'>{fmtNum(fmWork.plugin_stats?.rag_hits || 0)} 次</div>
                  </div>
                </div>
                <div>
                  <div className='mb-2 text-xs font-medium text-muted-foreground'>最爱找 FM 聊天的群友 Top 5</div>
                  {(fmWork.top_askers || []).length > 0 ? (
                    <div className='divide-y'>
                      {fmWork.top_askers.map((a: any, idx: number) => (
                        <button
                          key={a.sender_id || idx}
                          type='button'
                          onClick={() => openMember(String(a.sender_id), String(a.sender_name || a.sender_id))}
                          className='flex w-full items-center gap-2.5 py-2 text-left hover:bg-muted/40 px-1 rounded'
                        >
                          <QQAvatar id={a.sender_id} name={a.sender_name} />
                          <span className='min-w-0 flex-1 truncate text-sm'>{a.sender_name || a.sender_id}</span>
                          <Badge variant='outline' className='font-mono text-xs'>{a.count} 次呼唤</Badge>
                        </button>
                      ))}
                    </div>
                  ) : <div className='text-xs text-muted-foreground py-3'>当日暂无呼唤记录</div>}
                </div>
              </CardContent>
            </Card>

            <Card>
              <CardHeader className='flex flex-row items-center justify-between pb-2'>
                <div>
                  <CardTitle className='text-base'>今日赛文战报 & 手滑撤回榜</CardTitle>
                  <CardDescription>赛文参与度与 {fmtNum(recalls.total || 0)} 条撤回现场</CardDescription>
                </div>
                <Trophy className='size-4 text-muted-foreground' />
              </CardHeader>
              <CardContent className='space-y-4'>
                {Array.isArray(contest.items) && contest.items.length > 0 ? (
                  <div className='flex flex-wrap gap-2'>
                    {contest.items.slice(0, 6).map((ct: any) => (
                      <div key={ct.key} className='rounded-lg border bg-muted/30 px-3 py-1.5 text-xs'>
                        <span className='font-semibold'>{ct.name}</span>
                        <span className='ml-1.5 text-muted-foreground font-mono'>{ct.scores}条/{ct.users}人 · 最高 {Number(ct.best_speed || 0).toFixed(1)}</span>
                      </div>
                    ))}
                  </div>
                ) : (
                  <div className='text-xs text-muted-foreground'>今日暂无正式赛文成绩（AI赛 {aiContest.scores || 0} 条）</div>
                )}

                <div className='border-t pt-3 space-y-2.5'>
                  <div className='flex items-center justify-between text-xs'>
                    <span className='font-medium text-muted-foreground'>手滑撤回排行（共 {fmtNum(recalls.total || 0)} 次）</span>
                    {d?.library?.sent > 0 && <span className='text-muted-foreground font-mono'>文库派发 {d.library.sent} 次</span>}
                  </div>
                  {(recalls.top_senders || []).length > 0 && (
                    <div className='flex flex-wrap gap-1.5'>
                      {recalls.top_senders.slice(0, 5).map((rs: any) => (
                        <button
                          key={rs.sender_id}
                          type='button'
                          onClick={() => openMember(String(rs.sender_id), String(rs.sender_name || rs.sender_id))}
                          className='inline-flex items-center gap-1 rounded-full border bg-background px-2.5 py-1 text-xs hover:bg-muted'
                        >
                          <span>{rs.sender_name || rs.sender_id}</span>
                          <span className='font-mono font-semibold text-rose-500'>×{rs.count}</span>
                        </button>
                      ))}
                    </div>
                  )}
                  {(recalls.recent || []).length > 0 ? (
                    <div className='max-h-40 space-y-1.5 overflow-y-auto pr-1 text-xs'>
                      {recalls.recent.slice(0, 8).map((rc: any, idx: number) => (
                        <div key={idx} className='rounded-md border bg-muted/20 px-2.5 py-1.5'>
                          <div className='flex items-center justify-between gap-2 text-[11px] text-muted-foreground'>
                            <span className='font-medium text-foreground/80 truncate'>{rc.sender_name} · {rc.group_name}</span>
                            <span className='font-mono shrink-0'>{rc.time_bj}</span>
                          </div>
                          <div className='mt-0.5 truncate text-foreground/90'>{rc.text}</div>
                        </div>
                      ))}
                    </div>
                  ) : <div className='text-xs text-muted-foreground'>今日风平浪静，无人手滑撤回</div>}
                </div>
              </CardContent>
            </Card>
          </div>

          <Card>
            <CardHeader className='flex flex-row items-center justify-between pb-2'>
              <div>
                <CardTitle className='text-base'>当日跟打成绩榜</CardTitle>
                <CardDescription>超越该群友历史最高瞬时速度时自动亮起「破 PB」徽章，点击成员可看详细发言</CardDescription>
              </div>
              {Number(t.pb_count || 0) > 0 && <Badge className='bg-emerald-600'>今日 {t.pb_count} 人突破 PB</Badge>}
            </CardHeader>
            <CardContent className='divide-y'>
              {topTyping.length ? topTyping.slice(0, 15).map((r: any, i: number) => (
                <button
                  key={r.user_id || i}
                  type='button'
                  onClick={() => openMember(String(r.user_id), String(r.user_name || r.user_id))}
                  className='flex w-full items-center gap-3 py-2.5 text-left transition-colors hover:bg-muted/40 px-1.5 rounded-md'
                >
                  <span className={cn('flex size-6 shrink-0 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{r.rank || i + 1}</span>
                  <QQAvatar id={r.user_id} name={r.user_name} />
                  <div className='min-w-0 flex-1'>
                    <div className='flex items-center gap-2'>
                      <span className='truncate text-sm font-medium'>{r.user_name || r.user_id}</span>
                      {r.is_pb && <Badge className='h-4 bg-emerald-600 px-1.5 text-[10px]'>新纪录 PB</Badge>}
                    </div>
                    <div className='text-xs text-muted-foreground'>
                      最高 {Number(r.best_speed || 0).toFixed(1)}{r.prev_best != null ? ` (前极速 ${r.prev_best})` : ''} · 键准 {Number(r.avg_accuracy || 0).toFixed(1)}% · 击键 {Number(r.avg_key_rate || 0).toFixed(2)} · {r.records || 0} 次
                    </div>
                  </div>
                  <span className='font-mono text-sm font-semibold shrink-0'>{Number(r.avg_speed || 0).toFixed(1)} 均速</span>
                </button>
              )) : <Empty>当日暂无跟打成绩</Empty>}
            </CardContent>
          </Card>
        </>
      )}

      <Sheet open={!!memberTitle} onOpenChange={(o) => { if (!o) { setMemberTitle(''); setMemberDetail(null) } }}>
        <SheetContent className='w-full sm:max-w-lg overflow-y-auto'>
          <SheetHeader>
            <SheetTitle className='flex items-center gap-2'>
              <QQAvatar id={memberDetail?.sender_id || ''} name={memberTitle} />
              <span>{memberDetail?.sender_name || memberTitle}</span>
            </SheetTitle>
            <SheetDescription>{date} 当日详情 · 共发言 {memberDetail?.total_messages ?? '…'} 条</SheetDescription>
          </SheetHeader>
          {memberLoading || !memberDetail ? (
            <div className='p-6 text-sm text-muted-foreground'>正在加载当日发言、成绩与撤回明细…</div>
          ) : (
            <div className='space-y-4 px-4 pb-6 pt-2'>
              {memberDetail.typing?.records > 0 && (
                <div className='grid grid-cols-3 gap-2 rounded-lg border bg-muted/30 p-3 text-xs'>
                  <div><div className='text-muted-foreground'>跟打次数</div><div className='font-mono font-bold text-sm'>{memberDetail.typing.records} 次</div></div>
                  <div><div className='text-muted-foreground'>今日极速 / 均速</div><div className='font-mono font-bold text-sm'>{Number(memberDetail.typing.best_speed || 0).toFixed(1)} / {Number(memberDetail.typing.avg_speed || 0).toFixed(1)}</div></div>
                  <div><div className='text-muted-foreground'>键准 / 击键</div><div className='font-mono font-bold text-sm'>{Number(memberDetail.typing.avg_accuracy || 0).toFixed(1)}% / {Number(memberDetail.typing.avg_key_rate || 0).toFixed(2)}</div></div>
                </div>
              )}
              {Array.isArray(memberDetail.groups) && memberDetail.groups.length > 0 && (
                <div className='flex flex-wrap gap-1.5'>
                  {memberDetail.groups.map((g: any) => (
                    <Badge key={g.group_id} variant='secondary' className='text-xs'>{g.group_name}: {g.messages}条</Badge>
                  ))}
                </div>
              )}
              {Array.isArray(memberDetail.recalls) && memberDetail.recalls.length > 0 && (
                <div className='rounded-lg border border-rose-500/30 bg-rose-500/5 p-3 space-y-1 text-xs'>
                  <div className='font-medium text-rose-600 dark:text-rose-400'>当日撤回 ({memberDetail.recalls.length} 条)</div>
                  {memberDetail.recalls.map((rc: any, idx: number) => (
                    <div key={idx} className='text-foreground/90'>[{rc.time_bj} {rc.group_name}] {rc.text}</div>
                  ))}
                </div>
              )}
              <div className='space-y-2'>
                <div className='text-xs font-medium text-muted-foreground'>当日代表发言（最新 25 条）</div>
                {(memberDetail.recent_messages || []).length > 0 ? (
                  <div className='space-y-2 max-h-96 overflow-y-auto pr-1'>
                    {memberDetail.recent_messages.map((rm: any, idx: number) => (
                      <div key={idx} className='rounded-lg border bg-card p-2.5 text-xs'>
                        <div className='flex items-center justify-between text-[11px] text-muted-foreground mb-1'>
                          <span>{rm.group_name}</span>
                          <span className='font-mono'>{rm.time_bj}</span>
                        </div>
                        <div className='whitespace-pre-wrap break-words text-foreground/95'>{rm.text}</div>
                      </div>
                    ))}
                  </div>
                ) : <div className='text-xs text-muted-foreground'>无纯文本发言记录</div>}
              </div>
            </div>
          )}
        </SheetContent>
      </Sheet>

      <Sheet open={sendOpen} onOpenChange={setSendOpen}>
        <SheetContent className='w-full sm:max-w-lg'>
          <SheetHeader>
            <SheetTitle>生成并推送今日群日报到 QQ 群</SheetTitle>
            <SheetDescription>预览并可微调简报文案，确认后将直接通过 FM 发送到选定 QQ 群</SheetDescription>
          </SheetHeader>
          <div className='space-y-4 px-4 pt-4'>
            <div className='space-y-1.5'>
              <label className='text-xs font-medium text-muted-foreground'>发送目标群</label>
              <select
                value={sendGid}
                onChange={(e) => {
                  const v = e.target.value
                  setSendGid(v)
                  const gn = groups.find((x) => String(x.group_id) === v)?.name || v
                  setSendText(buildDailyShareText(d, gn))
                }}
                className='h-9 w-full rounded-md border bg-background px-3 text-sm'
              >
                {groups.map((g) => <option key={g.group_id} value={g.group_id}>{g.name || g.group_id} ({g.group_id})</option>)}
              </select>
            </div>
            <div className='space-y-1.5'>
              <label className='text-xs font-medium text-muted-foreground'>简报内容预览</label>
              <Textarea value={sendText} onChange={(e) => setSendText(e.target.value)} rows={12} className='font-sans text-sm leading-relaxed' />
            </div>
            <div className='flex justify-end gap-2'>
              <Button variant='outline' onClick={() => setSendOpen(false)}>取消</Button>
              <Button disabled={sendBusy} onClick={onSendToGroup}>
                <Send className='mr-1.5 size-3.5' />{sendBusy ? '发送中…' : '确认发送到 QQ 群'}
              </Button>
            </div>
          </div>
        </SheetContent>
      </Sheet>
    </div>
  )
}
