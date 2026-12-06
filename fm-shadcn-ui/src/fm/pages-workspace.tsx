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
  if (m && (m.is_bot || String(m.sender_id || '') === (import.meta.env.VITE_FM_BOT_QQ || '1000000000'))) return 'FM'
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
            <QQAvatar id={msg?.is_bot ? (import.meta.env.VITE_FM_BOT_QQ || '1000000000') : msg?.sender_id} name={msgSender(msg)} />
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
    const [mod, hl, grp, msgs, aMsg, aLat, lb, quota, world] = await Promise.all([
      fmGet('/api/v2/models').catch(() => ({})),
      fmGet('/api/v2/humanlike').catch(() => ({ scopes: [] })),
      fmGet('/api/v2/groups').catch(() => ({ items: [] })),
      fmGet('/api/v2/messages?limit=7').catch(() => ({ rows: [] })),
      fmGet('/api/v2/analytics/messages?days=7').catch(() => ({ daily: [] })),
      fmGet('/api/v2/analytics/latency?days=7').catch(() => ({ ms: {}, histogram: [] })),
      fmGet('/api/v2/members/leaderboard?days=7&limit=6').catch(() => ({})),
      fmGet('/api/v2/models/quota', 6000).catch(() => null),
      fmGet('/api/v2/world/status', 5000).catch(() => null),
    ])
    const groups = grp.items || grp.groups || []
    const groupMap: Record<string, string> = {}
    groups.forEach((g: any) => { if (g.group_id != null) groupMap[String(g.group_id)] = g.name || String(g.group_id) })
    setData({ mod, hl, groups, groupMap, msgs, aMsg, aLat, lb, quota, world })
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
              控制平面运行中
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
            <Button variant='outline' size='sm' className='h-8 text-xs' onClick={() => go('plugins')}>插件热开关</Button>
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
                <QQAvatar id={m.is_bot ? (import.meta.env.VITE_FM_BOT_QQ || '1000000000') : m.sender_id} name={msgSender(m)} />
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
        [activeId]: [...(prev[activeId] || []), { id: 'local-' + now, recorded_at: new Date(now).toISOString(), chat_id: activeId, sender_id: (import.meta.env.VITE_FM_BOT_QQ || '1000000000'), sender_username: 'FM', is_bot: 1, body_text: text, images: [] }],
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
            const mine = !!m.is_bot || String(m.sender_id || '') === (import.meta.env.VITE_FM_BOT_QQ || '1000000000')
            const imgs = (m.images || []).map(imgSrc).filter(Boolean)
            const txt = String(m.body_text || m.content || m.text || '').trim()
            const imgOnly = !txt && imgs.length > 0
            return (
              <div key={m.id || idx} className={cn('flex items-start gap-2.5', mine && 'flex-row-reverse')}>
                <QQAvatar id={mine ? (import.meta.env.VITE_FM_BOT_QQ || '1000000000') : m.sender_id} name={msgSender(m)} className='size-9 ring-1 ring-border/70' />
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
              <QQAvatar id={m.is_bot ? (import.meta.env.VITE_FM_BOT_QQ || '1000000000') : m.sender_id} name={msgSender(m)} />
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
export function ReportPage() {
  const [groups, setGroups] = useState<any[]>([])
  const [gid, setGid] = useState('')
  const [date, setDate] = useState(() => new Date().toISOString().slice(0, 10))
  const [d, setD] = useState<any>(null)
  const [err, setErr] = useState('')

  useEffect(() => { fmGet('/api/v2/groups').then((r) => setGroups(r.items || r.groups || [])).catch(() => {}) }, [])

  const load = useCallback(async () => {
    setErr(''); setD(null)
    try {
      const qs = new URLSearchParams({ path: '/reports/daily', date })
      if (gid) qs.set('group_id', gid)
      const raw: any = await fmGet('/api/v2/domain?' + qs.toString())
      setD(raw?.data && typeof raw.data === 'object' ? raw.data : raw)
    } catch (e: any) { setErr(e.message) }
  }, [date, gid])
  useEffect(() => { load() }, [load])

  const m = d?.messages || {}
  const t = d?.typing || {}
  const hours = (m.by_hour || []).map((v: number, h: number) => ({ hour: `${String(h).padStart(2, '0')}:00`, count: v }))
  const topTyping = t.top || []

  return (
    <div className='space-y-6'>
      <PageHeader
        title='群日报'
        desc='当日 24 小时活跃分布、水群榜、各群排行与跟打成绩汇总'
        actions={
          <>
            <select value={gid} onChange={(e) => setGid(e.target.value)} className='h-9 rounded-md border bg-background px-3 text-sm'>
              <option value=''>全部群</option>
              {groups.map((g) => <option key={g.group_id} value={g.group_id}>{g.name || g.group_id}</option>)}
            </select>
            <Input type='date' value={date} onChange={(e) => setDate(e.target.value)} className='h-9 w-40' />
            <Button size='sm' onClick={load}>查看</Button>
          </>
        }
      />

      {err ? <Card><CardContent><Empty>暂无 {date} 日报（{err}）</Empty></CardContent></Card> : !d ? <PageSkeleton variant='overview' /> : (
        <>
          <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-4'>
            {[
              { k: '当日消息总数', v: fmtNum(m.total || 0), s: `${d.group_name || '全部群'} · ${d.date || date}` },
              { k: '活跃发言人数', v: fmtNum(m.active_users || 0), s: '当日参与互动成员' },
              { k: '当日跟打记录', v: fmtNum(t.records || 0), s: `参与人数 ${fmtNum(t.users || 0)} 人` },
              { k: '当日最高均速', v: topTyping[0] ? Number(topTyping[0].avg_speed || 0).toFixed(1) : '—', s: topTyping[0]?.user_name || '暂无成绩' },
            ].map((it) => (
              <Card key={it.k}><CardHeader className='pb-2'><CardTitle className='text-sm font-medium text-muted-foreground'>{it.k}</CardTitle></CardHeader>
                <CardContent><div className='text-2xl font-bold tabular-nums'>{it.v}</div><p className='mt-1 text-xs text-muted-foreground'>{it.s}</p></CardContent></Card>
            ))}
          </div>

          <Card>
            <CardHeader><CardTitle className='text-base'>24 小时消息分布</CardTitle></CardHeader>
            <CardContent className='h-56'>
              <ResponsiveContainer width='100%' height='100%'>
                <BarChart data={hours} margin={{ top: 6, right: 8, left: -18, bottom: 0 }}>
                  <CartesianGrid strokeDasharray='3 3' vertical={false} className='stroke-border' />
                  <XAxis dataKey='hour' tickLine={false} axisLine={false} fontSize={11} className='fill-muted-foreground' />
                  <YAxis tickLine={false} axisLine={false} fontSize={11} className='fill-muted-foreground' />
                  <Tooltip contentStyle={{ borderRadius: 8, fontSize: 12 }} />
                  <Bar dataKey='count' name='消息数' fill='currentColor' radius={[4, 4, 0, 0]} maxBarSize={18} />
                </BarChart>
              </ResponsiveContainer>
            </CardContent>
          </Card>

          <div className='grid gap-4 lg:grid-cols-2'>
            <Card>
              <CardHeader><CardTitle className='text-base'>当日发言榜</CardTitle></CardHeader>
              <CardContent className='divide-y'>
                {(m.top_senders || []).slice(0, 10).map((s: any, i: number) => (
                  <div key={s.sender_id || i} className='flex items-center gap-3 py-2.5'>
                    <span className={cn('flex size-6 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{i + 1}</span>
                    <QQAvatar id={s.sender_id} name={s.sender_name} />
                    <div className='min-w-0 flex-1 truncate text-sm font-medium'>{s.sender_name || s.sender_id}</div>
                    <span className='font-mono text-sm font-semibold'>{fmtNum(s.messages)} 条</span>
                  </div>
                ))}
              </CardContent>
            </Card>
            <Card>
              <CardHeader><CardTitle className='text-base'>各群活跃排行</CardTitle></CardHeader>
              <CardContent className='divide-y'>
                {(m.by_group || []).slice(0, 10).map((g: any, i: number) => (
                  <div key={g.group_id || i} className='flex items-center gap-3 py-2.5'>
                    <span className={cn('flex size-6 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{i + 1}</span>
                    <QQAvatar id={g.group_id} name={g.group_name} group />
                    <div className='min-w-0 flex-1'>
                      <div className='truncate text-sm font-medium'>{g.group_name || g.group_id}</div>
                      <div className='text-xs text-muted-foreground'>{fmtNum(g.users || 0)} 人活跃</div>
                    </div>
                    <span className='font-mono text-sm font-semibold'>{fmtNum(g.messages)} 条</span>
                  </div>
                ))}
              </CardContent>
            </Card>
          </div>

          <Card>
            <CardHeader><CardTitle className='text-base'>当日跟打成绩榜</CardTitle></CardHeader>
            <CardContent className='divide-y'>
              {topTyping.length ? topTyping.slice(0, 15).map((r: any, i: number) => (
                <div key={r.user_id || i} className='flex items-center gap-3 py-2.5'>
                  <span className={cn('flex size-6 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{r.rank || i + 1}</span>
                  <QQAvatar id={r.user_id} name={r.user_name} />
                  <div className='min-w-0 flex-1'>
                    <div className='truncate text-sm font-medium'>{r.user_name || r.user_id}</div>
                    <div className='text-xs text-muted-foreground'>最高 {Number(r.best_speed || 0).toFixed(1)} · 键准 {Number(r.avg_accuracy || 0).toFixed(1)}% · 击键 {Number(r.avg_key_rate || 0).toFixed(2)} · {r.records || 0} 次</div>
                  </div>
                  <span className='font-mono text-sm font-semibold'>{Number(r.avg_speed || 0).toFixed(1)} 字/分</span>
                </div>
              )) : <Empty>当日暂无跟打成绩</Empty>}
            </CardContent>
          </Card>
        </>
      )}
    </div>
  )
}
