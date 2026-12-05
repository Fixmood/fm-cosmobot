import { useCallback, useEffect, useState } from 'react'
import { toast } from 'sonner'
import { Copy, EyeOff, LogOut, RotateCcw, Users } from 'lucide-react'
import { Badge } from '@/components/ui/badge'
import { Button } from '@/components/ui/button'
import { Card, CardContent, CardHeader, CardTitle } from '@/components/ui/card'
import { Input } from '@/components/ui/input'
import { Sheet, SheetContent, SheetDescription, SheetHeader, SheetTitle } from '@/components/ui/sheet'
import { Switch } from '@/components/ui/switch'
import { cn } from '@/lib/utils'
import { fmGet, fmPost, fmtNum } from '@/lib/fm-api'
import { confirmAsk, Empty, PageHeader, QQAvatar } from './app'

/* ── 9. 群与房间 ── */
type GrpFilter = 'all' | 'qq' | 'private' | 'other'

export function GroupsPage() {
  const [groups, setGroups] = useState<any[]>([])
  const [hiddenCount, setHiddenCount] = useState(0)
  const [qqOnlineCount, setQqOnlineCount] = useState(0)
  const [filter, setFilter] = useState<GrpFilter>('all')
  const [q, setQ] = useState('')
  const [detail, setDetail] = useState<any>(null)
  const [rename, setRename] = useState('')
  const [busyLeave, setBusyLeave] = useState(false)

  const load = useCallback(async () => {
    const r = await fmGet('/api/v2/groups').catch(() => ({ items: [] }))
    setGroups(r.items || r.groups || [])
    setHiddenCount(Number(r.hidden_count || 0))
    setQqOnlineCount(Number(r.qq_online_count || 0))
  }, [])
  useEffect(() => { load() }, [load])

  const openGroup = async (grp: any) => {
    const gid = String(grp.group_id)
    if (grp.platform === 'private') {
      setDetail({ ...grp, group_id: gid, name: grp.name || gid, capabilities: {}, catalog: [] })
      setRename(grp.name || '')
      return
    }
    try {
      const [g, cap] = await Promise.all([
        fmGet('/api/v2/group?group_id=' + encodeURIComponent(gid)).catch(() => ({})),
        fmGet('/api/v2/group/capability?id=' + encodeURIComponent(gid)).catch(() => ({ capabilities: {}, catalog: [] })),
      ])
      const name = grp.name || g.name || gid
      setDetail({
        ...grp,
        ...g,
        group_id: gid,
        name,
        capabilities: cap.capabilities || g.capabilities || {},
        catalog: cap.catalog || [],
      })
      setRename(grp.name || g.name || '')
    } catch (e: any) { toast.error('读取失败：' + e.message) }
  }

  const saveName = async () => {
    if (!detail || !rename.trim()) return
    try {
      await fmPost('/api/v2/group/rename', { group_id: detail.group_id, name: rename.trim() })
      setDetail((d: any) => d ? { ...d, name: rename.trim() } : d)
      toast.success('群名已更新')
      load()
    } catch (e: any) { toast.error('保存失败：' + e.message) }
  }

  const toggleCap = async (feat: string, enabled: boolean) => {
    if (!detail) return
    try {
      await fmPost('/api/v2/group/capability', { group_id: detail.group_id, feature: feat, enabled })
      setDetail((d: any) => ({ ...d, capabilities: { ...(d.capabilities || {}), [feat]: enabled } }))
      toast.success(`已${enabled ? '开启' : '关闭'} ${feat}`)
    } catch (e: any) { toast.error('切换失败：' + e.message) }
  }

  const handleLeave = async (mode: 'hide' | 'leave') => {
    if (!detail) return
    const gid = String(detail.group_id)
    const gname = detail.name || gid
    if (mode === 'hide') {
      if (!(await confirmAsk('仅从列表隐藏？', `将把「${gname}」(${gid}) 从列表隐藏（不会退群或删好友，可随时在右上角恢复）。`))) return
    } else {
      const warn = detail.in_group
        ? `即将让 FM 正式退出 QQ 群「${gname}」(${gid})，并清理拟人开关与隐藏记录！退群后无法自动加回。`
        : detail.platform === 'private' && detail.is_friend
          ? `即将删除 QQ 好友「${gname}」(${gid}) 并移出列表，操作不可撤销！`
          : detail.platform === 'matrix' && gid.startsWith('!')
            ? `即将让 FM 正式退出 Matrix 房间「${gname}」并移除记录。`
            : `即将将记录「${gname}」(${gid}) 移出列表。`
      const title = detail.in_group
        ? '确认退出该群并删除？'
        : (detail.platform === 'private' && detail.is_friend ? '确认删除该好友？' : '确认移出该房间？')
      if (!(await confirmAsk(title, warn, true))) return
    }
    setBusyLeave(true)
    try {
      const r: any = await fmPost('/api/v2/group/leave', { group_id: gid, mode })
      toast.success(r?.note || (mode === 'hide' ? '已隐藏' : '已退出并移除'))
      setDetail(null)
      await load()
    } catch (e: any) { toast.error('操作失败：' + e.message) }
    finally { setBusyLeave(false) }
  }

  const restoreAll = async () => {
    try {
      await fmPost('/api/v2/group/leave', { mode: 'restore_all' })
      toast.success('已恢复全部隐藏的群与房间')
      await load()
    } catch (e: any) { toast.error('恢复失败：' + e.message) }
  }

  const qqList = groups.filter((g) => g.platform === 'qq' && g.in_group)
  const privateList = groups.filter((g) => g.platform === 'private')
  const otherList = groups.filter((g) => !(g.platform === 'qq' && g.in_group) && g.platform !== 'private')
  const list = groups.filter((g) => {
    if (filter === 'qq' && !(g.platform === 'qq' && g.in_group)) return false
    if (filter === 'private' && g.platform !== 'private') return false
    if (filter === 'other' && ((g.platform === 'qq' && g.in_group) || g.platform === 'private')) return false
    return !q.trim() || `${g.name || ''} ${g.group_id}`.toLowerCase().includes(q.toLowerCase())
  })
  const capItems = (detail?.catalog && detail.catalog.length)
    ? detail.catalog
    : Object.keys(detail?.capabilities || {}).map((id) => ({ id, label: id }))

  return (
    <div className='space-y-6'>
      <PageHeader
        title='群与房间'
        desc={`QQ 在群 ${qqOnlineCount || qqList.length} 个 · QQ 私聊 ${privateList.length} 个 · 共 ${groups.length} 项`}
        actions={
          <>
            {hiddenCount > 0 && (
              <Button variant='outline' size='sm' onClick={restoreAll}>
                <RotateCcw className='mr-1.5 size-3.5' />恢复隐藏 ({hiddenCount})
              </Button>
            )}
            <Input value={q} onChange={(e) => setQ(e.target.value)} placeholder='搜索名称或 QQ 号…' className='h-9 w-56' />
          </>
        }
      />

      <div className='inline-flex flex-wrap rounded-lg bg-muted p-1'>
        {[
          { id: 'all' as GrpFilter, label: '全部', count: groups.length },
          { id: 'qq' as GrpFilter, label: 'QQ 群', count: qqList.length },
          { id: 'private' as GrpFilter, label: 'QQ 私聊', count: privateList.length },
          { id: 'other' as GrpFilter, label: 'Matrix 与历史', count: otherList.length },
        ].map((f) => (
          <button key={f.id} type='button' onClick={() => setFilter(f.id)}
            className={cn('rounded-md px-3 py-1.5 text-xs font-medium transition-colors',
              filter === f.id ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground hover:text-foreground')}>
            {f.label} <span className='ml-1 font-mono text-[11px] opacity-70'>{f.count}</span>
          </button>
        ))}
      </div>

      <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-3'>
        {list.map((g) => {
          const isQQ = g.platform === 'qq' && g.in_group
          const isPriv = g.platform === 'private'
          const badgeText = isQQ ? '在群' : (isPriv ? (g.is_friend ? '好友' : '私聊') : (g.platform === 'matrix' ? 'Matrix' : '历史'))
          return (
            <Card key={`${g.platform}:${g.group_id}`} onClick={() => openGroup(g)} className='cursor-pointer transition-colors hover:bg-muted/40'>
              <CardHeader className='flex flex-row items-start justify-between gap-3 pb-3'>
                <div className='flex items-center gap-3 min-w-0'>
                  <QQAvatar id={g.group_id} name={g.name} group={isQQ} className='size-10' />
                  <div className='min-w-0'>
                    <CardTitle className='truncate text-base'>{g.name || g.group_id}</CardTitle>
                    <div className='mt-0.5 truncate font-mono text-xs text-muted-foreground'>{g.group_id}</div>
                  </div>
                </div>
                <Badge variant={isQQ ? 'default' : (isPriv && g.is_friend ? 'secondary' : 'outline')} className='shrink-0'>{badgeText}</Badge>
              </CardHeader>
              <CardContent className='pt-0'>
                <div className='flex items-center justify-between gap-2 border-t pt-2.5 text-xs text-muted-foreground'>
                  {isPriv ? (
                    <span>QQ 私聊 · {fmtNum(g.messages || 0)} 条消息</span>
                  ) : (
                    <span className='inline-flex items-center gap-1'>
                      <Users className='size-3.5' />
                      {g.member_count ? `${g.member_count}/${g.max_member_count || '-'} 人` : '—'}
                      <span className='mx-1'>·</span>
                      {fmtNum(g.messages || 0)} 条消息
                    </span>
                  )}
                  {g.humanlike && <Badge variant='secondary' className='text-[10px]'>拟人中</Badge>}
                </div>
              </CardContent>
            </Card>
          )
        })}
      </div>
      {!list.length && <Card><CardContent><Empty>暂无匹配的群或房间</Empty></CardContent></Card>}

      <Sheet open={!!detail} onOpenChange={(o) => { if (!o) setDetail(null) }}>
        <SheetContent>
          <SheetHeader>
            <SheetTitle>{detail?.name || detail?.group_id}</SheetTitle>
            <SheetDescription className='font-mono'>{detail?.platform === 'private' ? 'QQ' : 'ID'} {detail?.group_id}</SheetDescription>
          </SheetHeader>
          <div className='mt-4 space-y-6 overflow-y-auto px-4 pb-6'>
            <div className={cn('grid gap-2 text-xs', detail?.platform === 'private' ? 'grid-cols-2' : 'grid-cols-3')}>
              {detail?.platform !== 'private' && (
                <div className='rounded-lg border p-3'><div className='text-muted-foreground'>群人数</div><div className='mt-1 text-sm font-bold'>{detail?.member_count ? `${detail.member_count}/${detail.max_member_count || '-'}` : '—'}</div></div>
              )}
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>累计消息</div><div className='mt-1 text-sm font-bold'>{fmtNum(detail?.messages)}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>拟人模式</div><div className='mt-1 text-sm font-bold'>{detail?.humanlike ? '已开启' : '未开启'}</div></div>
            </div>
            <div className='space-y-2'>
              <div className='text-xs font-medium text-muted-foreground'>备注名称</div>
              <div className='flex gap-2'>
                <Input value={rename} onChange={(e) => setRename(e.target.value)} />
                <Button onClick={saveName}>保存</Button>
              </div>
            </div>
            {detail?.platform !== 'private' && (
              <div className='space-y-2'>
                <div className='text-xs font-medium text-muted-foreground'>群能力开关</div>
                <div className='divide-y rounded-lg border px-3'>
                  {capItems.map((c: any) => (
                    <div key={c.id} className='flex items-center justify-between py-3 text-sm'>
                      <div>
                        <div>{c.label || c.id}</div>
                        {c.label && c.label !== c.id && <div className='font-mono text-[11px] text-muted-foreground'>{c.id}</div>}
                      </div>
                      <Switch checked={!!detail?.capabilities?.[c.id]} onCheckedChange={(v) => toggleCap(c.id, v)} />
                    </div>
                  ))}
                  {!capItems.length && <Empty>暂无独立能力项</Empty>}
                </div>
              </div>
            )}
            <div className='space-y-2 rounded-lg border border-destructive/40 bg-destructive/5 p-3'>
              <div className='text-xs font-medium text-destructive'>移出与退出管理</div>
              <p className='text-xs text-muted-foreground'>「仅隐藏」只从列表移除；右侧按钮会让 FM 真正退群 / 删好友 / 退房。</p>
              <div className='flex flex-wrap gap-2 pt-1'>
                <Button variant='outline' size='sm' disabled={busyLeave} onClick={() => handleLeave('hide')}>
                  <EyeOff className='mr-1.5 size-3.5' />仅隐藏
                </Button>
                <Button variant='destructive' size='sm' disabled={busyLeave} onClick={() => handleLeave('leave')}>
                  <LogOut className='mr-1.5 size-3.5' />
                  {detail?.in_group
                    ? '退出群聊并删除'
                    : (detail?.platform === 'private' && detail?.is_friend
                      ? '删除好友并移出'
                      : (detail?.platform === 'matrix' && String(detail?.group_id || '').startsWith('!') ? '退出房间并删除' : '移出记录'))}
                </Button>
              </div>
            </div>
          </div>
        </SheetContent>
      </Sheet>

    </div>
  )
}

/* ── 10. 文库与赛文 ── */
export function LibraryPage() {
  const [q, setQ] = useState('')
  const [offset, setOffset] = useState(0)
  const [libRes, setLibRes] = useState<any>({ items: [], total: 0, has_more: false })
  const [contestRes, setContestRes] = useState<any>({ list: [], today_items: [], today_count: 0 })
  const [reader, setReader] = useState<any>(null)
  const [contestDetail, setContestDetail] = useState<any>(null)
  const [todayDetail, setTodayDetail] = useState<any>(null)
  const [todayLoading, setTodayLoading] = useState(false)
  const limit = 20

  const loadLib = useCallback(async (kw: string, off: number) => {
    const qs = new URLSearchParams({ limit: String(limit), offset: String(off) })
    if (kw.trim()) qs.set('q', kw.trim())
    const r = await fmGet('/api/v2/library?' + qs.toString()).catch(() => ({ items: [], total: 0, has_more: false }))
    setLibRes(r)
  }, [])

  useEffect(() => {
    loadLib(q, offset)
  }, [offset]) // eslint-disable-line react-hooks/exhaustive-deps

  useEffect(() => {
    fmGet('/api/v2/contests').then(setContestRes).catch(() => {})
  }, [])

  const openArticle = async (id: string) => {
    try {
      const r: any = await fmGet('/api/v2/library/text?id=' + encodeURIComponent(id))
      setReader(r?.item || r)
    } catch (e: any) { toast.error('读取失败：' + e.message) }
  }

  const copyText = async (txt?: string) => {
    if (!txt) return
    try { await navigator.clipboard.writeText(txt); toast.success('已复制正文') }
    catch { toast.error('复制失败，请手动选中复制') }
  }

  const openTodayContest = async (t: any) => {
    setTodayLoading(true)
    setTodayDetail({ title: t.label || t.group_name || t.contest })
    try {
      const qs = new URLSearchParams({
        contest: String(t.contest || ''),
        label: String(t.label || ''),
        group_id: String(t.group_id || ''),
        group_name: String(t.group_name || ''),
      })
      const r: any = await fmGet('/api/v2/contest/today_detail?' + qs.toString())
      setTodayDetail(r)
    } catch (e: any) {
      setTodayDetail({ available: false, title: t.label || t.contest, reason: '读取失败：' + e.message, scores: [] })
    } finally {
      setTodayLoading(false)
    }
  }

  const libs: any[] = libRes.items || libRes.articles || []
  const libTotal = Number(libRes.total || libs.length || 0)
  const contests: any[] = contestRes.list || contestRes.contests?.items || contestRes.items || []
  const todayItems: any[] = contestRes.today_items || []

  return (
    <div className='space-y-6'>
      <PageHeader
        title='文库与赛文'
        desc={`全库收录 ${fmtNum(libTotal)} 篇跟打文章 · 今日 ${todayItems.length} 个活跃赛文频道`}
        actions={
          <div className='flex gap-2'>
            <Input value={q} onChange={(e) => setQ(e.target.value)}
              onKeyDown={(e) => { if (e.key === 'Enter') { setOffset(0); loadLib(q, 0) } }}
              placeholder='搜索文章标题或来源…' className='h-9 w-56' />
            <Button size='sm' onClick={() => { setOffset(0); loadLib(q, 0) }}>搜索</Button>
          </div>
        }
      />

      <div className='grid gap-4 lg:grid-cols-2'>
        <Card className='flex flex-col'>
          <CardHeader className='flex flex-row items-center justify-between pb-3'>
            <CardTitle className='text-base'>跟打文库</CardTitle>
            <Badge variant='secondary' className='font-mono'>共 {fmtNum(libTotal)} 篇</Badge>
          </CardHeader>
          <CardContent className='flex flex-1 flex-col justify-between gap-4'>
            <div className='divide-y'>
              {libs.map((a) => (
                <div key={a.id} onClick={() => openArticle(String(a.id))}
                  className='flex cursor-pointer items-center justify-between gap-3 rounded-md px-2 py-2.5 hover:bg-muted/40'>
                  <div className='min-w-0'>
                    <div className='truncate text-sm font-medium'>{a.title || a.name}</div>
                    <div className='mt-0.5 flex flex-wrap items-center gap-1.5 text-xs text-muted-foreground'>
                      <span>{fmtNum(a.char_count ?? a.length ?? a.chars)} 字</span>
                      <span>·</span>
                      <span>难度 {a.difficulty || '—'}{a.difficulty_score ? ` (${a.difficulty_score})` : ''}</span>
                      {a.primary_genre && <><span>·</span><span>{a.primary_genre}</span></>}
                      {a.form && <><span>·</span><span>{a.form}</span></>}
                    </div>
                  </div>
                  <Badge variant='outline' className='shrink-0'>阅读</Badge>
                </div>
              ))}
              {!libs.length && <Empty>暂无匹配文库</Empty>}
            </div>
            <div className='flex items-center justify-between border-t pt-3'>
              <Button variant='outline' size='sm' disabled={offset <= 0} onClick={() => setOffset((o) => Math.max(0, o - limit))}>上一页</Button>
              <span className='font-mono text-xs text-muted-foreground'>第 {Math.floor(offset / limit) + 1} 页</span>
              <Button variant='outline' size='sm' disabled={!libRes.has_more && libs.length < limit} onClick={() => setOffset((o) => o + limit)}>下一页</Button>
            </div>
          </CardContent>
        </Card>

        <div className='space-y-4'>
          <Card>
            <CardHeader className='flex flex-row items-center justify-between pb-3'>
              <CardTitle className='text-base'>今日实时赛文</CardTitle>
              <Badge variant='outline' className='font-mono'>{todayItems.length} 场</Badge>
            </CardHeader>
            <CardContent className='divide-y'>
              {todayItems.slice(0, 8).map((t, i) => (
                <div key={`${t.contest}-${t.group_id}-${i}`} onClick={() => openTodayContest(t)}
                  className='flex cursor-pointer items-center justify-between gap-3 rounded-md px-2 py-2 hover:bg-muted/40'>
                  <div className='min-w-0'>
                    <div className='truncate text-sm font-medium'>{t.label || t.group_name || t.contest}</div>
                    <div className='text-xs text-muted-foreground'>{t.group_name || t.scope || ''}{t.group_id ? ` · ${t.group_id}` : ''}</div>
                  </div>
                  <Badge className='shrink-0 font-mono'>今日 {fmtNum(t.count)} 条</Badge>
                </div>
              ))}
              {!todayItems.length && <Empty>今日暂无赛文成绩</Empty>}
            </CardContent>
          </Card>

          <Card>
            <CardHeader className='flex flex-row items-center justify-between pb-3'>
              <CardTitle className='text-base'>赛文频道总览</CardTitle>
              <span className='text-xs text-muted-foreground'>点击查看分群统计</span>
            </CardHeader>
            <CardContent className='divide-y'>
              {contests.map((c, i) => (
                <div key={c.key || c.id || i} onClick={() => setContestDetail(c)}
                  className='flex cursor-pointer items-center justify-between gap-3 rounded-md px-2 py-2.5 hover:bg-muted/40'>
                  <div className='min-w-0'>
                    <div className='truncate text-sm font-medium'>{c.name || c.title || '赛文'}</div>
                    <div className='text-xs text-muted-foreground'>
                      成绩 {fmtNum(c.scores)} · {fmtNum(c.users)} 人 · {c.group_count || 0} 群
                    </div>
                  </div>
                  <Badge variant='secondary' className='shrink-0 font-mono'>{c.last_score_date || c.date || ''}</Badge>
                </div>
              ))}
              {!contests.length && <Empty>暂无赛文</Empty>}
            </CardContent>
          </Card>
        </div>
      </div>

      <Sheet open={!!reader} onOpenChange={(o) => { if (!o) setReader(null) }}>
        <SheetContent className='w-full sm:max-w-xl'>
          <SheetHeader>
            <div className='flex items-start justify-between gap-2 pr-6'>
              <div className='min-w-0'>
                <SheetTitle>{reader?.title || '正文'}</SheetTitle>
                <SheetDescription>
                  {reader?.char_count ? `${reader.char_count} 字` : ''}
                  {reader?.difficulty ? ` · 难度 ${reader.difficulty}` : ''}
                  {reader?.primary_genre ? ` · ${reader.primary_genre}` : ''}
                </SheetDescription>
              </div>
              <Button variant='outline' size='sm' onClick={() => copyText(reader?.content || reader?.text)}><Copy className='mr-1.5 size-3.5' />复制全文</Button>
            </div>
          </SheetHeader>
          <div className='mt-4 overflow-y-auto whitespace-pre-wrap px-4 pb-6 text-sm leading-7'>{reader?.content || reader?.text || ''}</div>
        </SheetContent>
      </Sheet>

      <Sheet open={!!contestDetail} onOpenChange={(o) => { if (!o) setContestDetail(null) }}>
        <SheetContent>
          <SheetHeader>
            <SheetTitle>{contestDetail?.name || '赛文详情'}</SheetTitle>
            <SheetDescription>
              {contestDetail?.first_score_date || ''} 至 {contestDetail?.last_score_date || ''}
            </SheetDescription>
          </SheetHeader>
          <div className='mt-4 space-y-4 overflow-y-auto px-4 pb-6'>
            <div className='grid grid-cols-3 gap-2 text-xs'>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>总成绩</div><div className='mt-1 text-sm font-bold'>{fmtNum(contestDetail?.scores)}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>参与人数</div><div className='mt-1 text-sm font-bold'>{fmtNum(contestDetail?.users)}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>覆盖群数</div><div className='mt-1 text-sm font-bold'>{contestDetail?.group_count || 0}</div></div>
            </div>
            <div className='space-y-1.5'>
              <div className='text-xs font-medium text-muted-foreground'>各群参与分布</div>
              <div className='divide-y rounded-lg border px-3'>
                {(contestDetail?.groups || []).map((g: any) => (
                  <div key={g.group_id} className='flex items-center justify-between gap-2 py-2.5 text-xs'>
                    <div className='min-w-0'>
                      <div className='truncate font-medium'>{g.group_name || g.group_id}</div>
                      <div className='font-mono text-[11px] text-muted-foreground'>{g.group_id} · {g.last_score_date || ''}</div>
                    </div>
                    <span className='shrink-0 font-mono font-semibold'>{fmtNum(g.scores)} 条 / {fmtNum(g.users)} 人</span>
                  </div>
                ))}
                {!(contestDetail?.groups || []).length && <Empty>暂无分群数据</Empty>}
              </div>
            </div>
          </div>
        </SheetContent>
      </Sheet>

      <Sheet open={!!todayDetail} onOpenChange={(o) => { if (!o) setTodayDetail(null) }}>
        <SheetContent className='w-full sm:max-w-xl'>
          <SheetHeader>
            <div className='flex items-start justify-between gap-2 pr-6'>
              <div className='min-w-0'>
                <SheetTitle>{todayDetail?.title || '今日赛文'}</SheetTitle>
                <SheetDescription>
                  {todayDetail?.competition_date || ''}
                  {todayDetail?.source_group ? ` · ${todayDetail.source_group}` : ''}
                  {todayDetail?.char_count ? ` · ${todayDetail.char_count} 字` : ''}
                </SheetDescription>
              </div>
              {todayDetail?.available && todayDetail?.content && (
                <Button variant='outline' size='sm' onClick={() => copyText(todayDetail.content)}><Copy className='mr-1.5 size-3.5' />复制赛文</Button>
              )}
            </div>
          </SheetHeader>
          <div className='mt-4 space-y-5 overflow-y-auto px-4 pb-6'>
            {todayLoading ? <Empty>正在获取赛文与成绩…</Empty> : (
              <>
                {todayDetail?.available ? (
                  <div className='whitespace-pre-wrap rounded-lg border bg-muted/20 p-4 text-sm leading-7'>{todayDetail.content}</div>
                ) : (
                  <div className='rounded-lg border border-amber-500/40 bg-amber-500/10 p-3.5 text-sm leading-relaxed'>
                    {todayDetail?.reason || '未获取到该赛文的正文内容。'}
                  </div>
                )}
                <div className='space-y-2'>
                  <div className='text-xs font-medium text-muted-foreground'>今日成绩榜（前 {(todayDetail?.scores || []).length} 名）</div>
                  <div className='divide-y rounded-lg border px-3'>
                    {(todayDetail?.scores || []).map((s: any, idx: number) => (
                      <div key={`${s.user_id}-${idx}`} className='flex items-center justify-between gap-3 py-2 text-xs'>
                        <div className='flex items-center gap-2.5 min-w-0'>
                          <span className='w-5 text-center font-mono font-bold text-muted-foreground'>{idx + 1}</span>
                          <QQAvatar id={s.user_id} name={s.user_name} className='size-7' />
                          <div className='min-w-0'>
                            <div className='truncate font-medium'>{s.user_name || s.user_id}</div>
                            <div className='text-[11px] text-muted-foreground'>键准 {s.accuracy}% · 击键 {s.keystroke}{s.group_name ? ` · ${s.group_name}` : ''}</div>
                          </div>
                        </div>
                        <span className='shrink-0 font-mono text-sm font-semibold'>{s.speed} 字/分</span>
                      </div>
                    ))}
                    {!(todayDetail?.scores || []).length && <Empty>暂无今日成绩</Empty>}
                  </div>
                </div>
              </>
            )}
          </div>
        </SheetContent>
      </Sheet>
    </div>
  )
}

/* ── 11. 跟打与番茄 ── */
export function TypingPage() {
  const [days, setDays] = useState(7)
  const [metric, setMetric] = useState<'avg_speed' | 'best_speed' | 'records'>('avg_speed')
  const [gid, setGid] = useState('')
  const [groups, setGroups] = useState<any[]>([])
  const [lb, setLb] = useState<any>({})
  const [memberProfile, setMemberProfile] = useState<any>(null)

  const [novelQ, setNovelQ] = useState('')
  const [novelOffset, setNovelOffset] = useState(0)
  const [novelsRes, setNovelsRes] = useState<any>({ items: [], total: 0, books: 0, chapters: 0, has_more: false })
  const [book, setBook] = useState<any>(null)
  const [chapterQ, setChapterQ] = useState('')
  const [chapterText, setChapterText] = useState<any>(null)
  const novelLimit = 12

  useEffect(() => {
    fmGet('/api/v2/groups').then((r) => setGroups((r.items || r.groups || []).filter((g: any) => g.platform === 'qq' && g.in_group))).catch(() => {})
  }, [])

  useEffect(() => {
    const qs = new URLSearchParams({ days: String(days), limit: '25', metric })
    if (gid) qs.set('group_id', gid)
    fmGet('/api/v2/members/leaderboard?' + qs.toString()).then(setLb).catch(() => {})
  }, [days, metric, gid])

  const loadNovels = useCallback(async (kw: string, off: number) => {
    const qs = new URLSearchParams({ limit: String(novelLimit), offset: String(off) })
    if (kw.trim()) qs.set('q', kw.trim())
    const r = await fmGet('/api/v2/novels?' + qs.toString()).catch(() => ({ items: [] }))
    setNovelsRes(r)
  }, [])

  useEffect(() => {
    loadNovels(novelQ, novelOffset)
  }, [novelOffset]) // eslint-disable-line react-hooks/exhaustive-deps

  const openBook = async (id: string) => {
    setChapterQ('')
    setChapterText(null)
    try { setBook(await fmGet('/api/v2/novel?id=' + encodeURIComponent(id))) }
    catch (e: any) { toast.error('读取失败：' + e.message) }
  }

  const openChapter = async (ch: any) => {
    const title = String(ch?.title || '').trim()
    if (!title) return
    try {
      const r: any = await fmGet('/api/v2/library?limit=5&q=' + encodeURIComponent(title))
      const hit = (r.items || []).find((x: any) => String(x.title || '').includes(title)) || (r.items || [])[0]
      if (!hit || !String(hit.title || '').includes(title.split('·').pop() || title)) {
        toast.info('该章节暂未入库全文正文')
        return
      }
      const txt: any = await fmGet('/api/v2/library/text?id=' + encodeURIComponent(String(hit.id)))
      setChapterText(txt?.item || txt)
    } catch (e: any) {
      toast.error('读取章节失败：' + e.message)
    }
  }

  const openMember = async (uid: string) => {
    if (!uid) return
    try { setMemberProfile({ ...(await fmGet('/api/v2/members/profile?user_id=' + encodeURIComponent(uid))), _uid: uid }) }
    catch (e: any) { toast.error('读取档案失败：' + e.message) }
  }

  const copyChapter = async (txt?: string) => {
    if (!txt) return
    try { await navigator.clipboard.writeText(txt); toast.success('已复制正文') }
    catch { toast.error('复制失败') }
  }

  const novels: any[] = novelsRes.items || novelsRes.novels || []
  const novelTotal = Number(novelsRes.total || novelsRes.books || novels.length || 0)
  const bookChapters = (book?.chapters || []).filter((ch: any) => !chapterQ.trim() || String(ch.title || '').toLowerCase().includes(chapterQ.toLowerCase()))

  return (
    <div className='space-y-6'>
      <PageHeader
        title='跟打与番茄'
        desc={`近 ${days} 天打字排行 · 书架收录 ${fmtNum(novelsRes.books || novelTotal)} 本 / ${fmtNum(novelsRes.chapters || 0)} 章`}
        actions={
          <div className='flex flex-wrap items-center gap-2'>
            <div className='inline-flex rounded-lg bg-muted p-1'>
              {[{ d: 1, l: '今日' }, { d: 7, l: '7 天' }, { d: 30, l: '30 天' }].map((it) => (
                <button key={it.d} type='button' onClick={() => setDays(it.d)}
                  className={cn('rounded-md px-2.5 py-1 text-xs font-medium transition-colors',
                    days === it.d ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground hover:text-foreground')}>
                  {it.l}
                </button>
              ))}
            </div>
            <select value={gid} onChange={(e) => setGid(e.target.value)} className='h-8 rounded-md border bg-background px-2.5 text-xs'>
              <option value=''>全部群</option>
              {groups.map((g) => <option key={g.group_id} value={g.group_id}>{g.name || g.group_id}</option>)}
            </select>
          </div>
        }
      />

      <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-4'>
        {[
          { k: '参与人数', v: fmtNum(lb.users || 0), s: `近 ${days} 天活跃` },
          { k: '成绩条数', v: fmtNum(lb.records || 0), s: '累计有效记录' },
          { k: '全群均速', v: lb.avg_speed ? Number(lb.avg_speed).toFixed(1) : '—', s: '字 / 分钟' },
          { k: '最高极速', v: lb.best_speed ? Number(lb.best_speed).toFixed(1) : '—', s: `平均键准 ${lb.avg_accuracy ? Number(lb.avg_accuracy).toFixed(1) + '%' : '—'}` },
        ].map((it) => (
          <Card key={it.k}><CardHeader className='pb-2'><CardTitle className='text-sm font-medium text-muted-foreground'>{it.k}</CardTitle></CardHeader>
            <CardContent><div className='text-2xl font-bold tabular-nums'>{it.v}</div><p className='mt-1 text-xs text-muted-foreground'>{it.s}</p></CardContent></Card>
        ))}
      </div>

      <div className='grid gap-4 lg:grid-cols-2'>
        <Card>
          <CardHeader className='flex flex-row flex-wrap items-center justify-between gap-2 pb-3'>
            <CardTitle className='text-base'>近 {days} 天排行榜</CardTitle>
            <div className='inline-flex rounded-lg bg-muted p-1'>
              {[
                { m: 'avg_speed' as const, l: '均速' },
                { m: 'best_speed' as const, l: '极速' },
                { m: 'records' as const, l: '次数' },
              ].map((it) => (
                <button key={it.m} type='button' onClick={() => setMetric(it.m)}
                  className={cn('rounded-md px-2.5 py-1 text-xs font-medium transition-colors',
                    metric === it.m ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground hover:text-foreground')}>
                  {it.l}
                </button>
              ))}
            </div>
          </CardHeader>
          <CardContent className='divide-y'>
            {(lb.items || []).map((r: any, i: number) => (
              <div key={r.user_id || i} onClick={() => openMember(String(r.user_id || ''))}
                className='flex cursor-pointer items-center gap-3 rounded-md px-2 py-2.5 hover:bg-muted/40'>
                <span className={cn('flex size-6 shrink-0 items-center justify-center rounded-md text-xs font-bold', i < 3 ? 'bg-primary text-primary-foreground' : 'bg-muted text-muted-foreground')}>{r.rank || i + 1}</span>
                <QQAvatar id={r.user_id} name={r.user_name} />
                <div className='min-w-0 flex-1'>
                  <div className='truncate text-sm font-medium'>{r.user_name || r.user_id}</div>
                  <div className='text-xs text-muted-foreground'>均速 {Number(r.avg_speed || 0).toFixed(1)} · 极速 {Number(r.best_speed || 0).toFixed(1)} · 键准 {Number(r.avg_accuracy || 0).toFixed(1)}% · {r.count || r.records || 0} 次</div>
                </div>
                <span className='shrink-0 font-mono text-sm font-semibold'>
                  {metric === 'records'
                    ? `${fmtNum(r.records || r.count || 0)} 次`
                    : `${Number(metric === 'best_speed' ? (r.best_speed || 0) : (r.avg_speed || 0)).toFixed(1)} 字/分`}
                </span>
              </div>
            ))}
            {!(lb.items || []).length && <Empty>暂无排行数据</Empty>}
          </CardContent>
        </Card>

        <Card className='flex flex-col'>
          <CardHeader className='flex flex-row flex-wrap items-center justify-between gap-2 pb-3'>
            <div className='flex items-center gap-2'>
              <CardTitle className='text-base'>番茄阅读书架</CardTitle>
              <Badge variant='secondary' className='font-mono'>{fmtNum(novelTotal)} 本</Badge>
            </div>
            <div className='flex gap-1.5'>
              <Input value={novelQ} onChange={(e) => setNovelQ(e.target.value)}
                onKeyDown={(e) => { if (e.key === 'Enter') { setNovelOffset(0); loadNovels(novelQ, 0) } }}
                placeholder='搜书名或作者…' className='h-8 w-40 text-xs' />
              <Button size='sm' variant='outline' className='h-8 px-2.5 text-xs' onClick={() => { setNovelOffset(0); loadNovels(novelQ, 0) }}>搜索</Button>
            </div>
          </CardHeader>
          <CardContent className='flex flex-1 flex-col justify-between gap-4'>
            <div className='divide-y'>
              {novels.map((n, i) => (
                <div key={n.id || i} onClick={() => openBook(String(n.id || n.book_id || n.title))}
                  className='flex cursor-pointer items-center justify-between gap-3 rounded-md px-2 py-2.5 hover:bg-muted/40'>
                  <div className='min-w-0'>
                    <div className='truncate text-sm font-medium'>{n.title || n.name}</div>
                    <div className='text-xs text-muted-foreground'>
                      {n.author || '番茄小说'} · {n.total_chapters || n.chapters || 0} 章{n.word_count ? ` · ${(n.word_count / 10000).toFixed(1)} 万字` : ''}
                    </div>
                  </div>
                  <Badge variant='outline'>目录</Badge>
                </div>
              ))}
              {!novels.length && <Empty>暂无小说记录</Empty>}
            </div>
            <div className='flex items-center justify-between border-t pt-3'>
              <Button variant='outline' size='sm' disabled={novelOffset <= 0} onClick={() => setNovelOffset((o) => Math.max(0, o - novelLimit))}>上一页</Button>
              <span className='font-mono text-xs text-muted-foreground'>第 {Math.floor(novelOffset / novelLimit) + 1} 页</span>
              <Button variant='outline' size='sm' disabled={!novelsRes.has_more && novels.length < novelLimit} onClick={() => setNovelOffset((o) => o + novelLimit)}>下一页</Button>
            </div>
          </CardContent>
        </Card>
      </div>

      <Sheet open={!!book} onOpenChange={(o) => { if (!o) { setBook(null); setChapterText(null) } }}>
        <SheetContent className='w-full sm:max-w-xl'>
          <SheetHeader>
            <div className='flex items-start justify-between gap-2 pr-6'>
              <div className='min-w-0'>
                <SheetTitle>{chapterText ? (chapterText.title || '章节正文') : (book?.book?.title || book?.title || '小说')}</SheetTitle>
                <SheetDescription>
                  {chapterText
                    ? `${chapterText.char_count || ''} 字`
                    : (book?.book?.author ? `${book.book.author} · 共 ${book.book.total_chapters || book.total_chapters || 0} 章` : (book?.chapter_title || ''))}
                </SheetDescription>
              </div>
              {chapterText && (
                <div className='flex gap-1.5'>
                  <Button variant='outline' size='sm' onClick={() => setChapterText(null)}>返回目录</Button>
                  <Button variant='outline' size='sm' onClick={() => copyChapter(chapterText.content || chapterText.text)}><Copy className='mr-1 size-3.5' />复制</Button>
                </div>
              )}
            </div>
          </SheetHeader>
          <div className='mt-4 flex flex-1 flex-col gap-3 overflow-y-auto px-4 pb-6'>
            {chapterText ? (
              <div className='whitespace-pre-wrap text-sm leading-7'>{chapterText.content || chapterText.text || '暂无正文'}</div>
            ) : book?.content || book?.text ? (
              <div className='whitespace-pre-wrap text-sm leading-7'>{book.content || book.text}</div>
            ) : (book?.chapters || []).length ? (
              <>
                <Input value={chapterQ} onChange={(e) => setChapterQ(e.target.value)} placeholder='筛选章节标题…' className='h-8 text-xs' />
                <div className='divide-y'>
                  {bookChapters.map((ch: any, i: number) => (
                    <div key={ch.chapter_index || i} onClick={() => openChapter(ch)}
                      className='flex cursor-pointer items-center justify-between gap-3 rounded-md px-2 py-2 text-sm hover:bg-muted/40'>
                      <span className='truncate'>{ch.title}</span>
                      <span className='shrink-0 font-mono text-xs text-muted-foreground'>{fmtNum(ch.word_count)} 字</span>
                    </div>
                  ))}
                </div>
              </>
            ) : <Empty>暂无章节目录</Empty>}
          </div>
        </SheetContent>
      </Sheet>

      <Sheet open={!!memberProfile} onOpenChange={(o) => { if (!o) setMemberProfile(null) }}>
        <SheetContent className='w-full sm:max-w-lg'>
          <SheetHeader>
            <SheetTitle className='flex items-center gap-2'>
              <QQAvatar id={memberProfile?._uid} name={(memberProfile?.aliases && memberProfile.aliases[0]) || memberProfile?.name} />
              {(memberProfile?.aliases && memberProfile.aliases[0]) || memberProfile?.name || memberProfile?._uid}
            </SheetTitle>
            <SheetDescription className='font-mono'>QQ {memberProfile?._uid}</SheetDescription>
          </SheetHeader>
          <div className='mt-4 space-y-4 overflow-y-auto px-4 pb-6'>
            <div className='grid grid-cols-2 gap-3 text-xs'>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>发言次数</div><div className='mt-1 text-base font-bold'>{fmtNum(memberProfile?.messages ?? memberProfile?.message_count)}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>活跃群数</div><div className='mt-1 text-base font-bold'>{fmtNum(memberProfile?.per_group ? memberProfile.per_group.length : 0)}</div></div>
            </div>
            {(memberProfile?.per_group || []).length > 0 && (
              <div className='space-y-1.5'>
                <div className='text-xs font-medium text-muted-foreground'>各群发言分布</div>
                <div className='divide-y rounded-lg border px-3'>
                  {memberProfile.per_group.slice(0, 8).map((g: any) => (
                    <div key={g.chat_id} className='flex items-center justify-between py-2 text-xs'>
                      <span className='truncate pr-2'>{g.name || g.chat_id}</span>
                      <span className='shrink-0 font-mono font-semibold'>{fmtNum(g.messages)} 条</span>
                    </div>
                  ))}
                </div>
              </div>
            )}
          </div>
        </SheetContent>
      </Sheet>
    </div>
  )
}

/* ── 12. 群友档案 ── */
export function MembersPage() {
  const [members, setMembers] = useState<any[]>([])
  const [groupMap, setGroupMap] = useState<Record<string, string>>({})
  const [q, setQ] = useState('')
  const [sortBy, setSortBy] = useState<'messages' | 'recent'>('messages')
  const [page, setPage] = useState(0)
  const [profile, setProfile] = useState<any>(null)
  const pageSize = 24

  useEffect(() => {
    fmGet('/api/v2/members/all').then((r) => setMembers(r.members || r.items || [])).catch(() => {})
    fmGet('/api/v2/groups').then((r) => {
      const m: Record<string, string> = {}
      for (const g of r.groups || r.items || []) {
        const id = String(g.chat_id || g.id || '')
        if (id && g.name) m[id] = String(g.name)
      }
      setGroupMap(m)
    }).catch(() => {})
  }, [])

  const openProfile = async (uid: string) => {
    try { setProfile({ ...(await fmGet('/api/v2/members/profile?user_id=' + encodeURIComponent(uid))), _uid: uid }) }
    catch (e: any) { toast.error('读取失败：' + e.message) }
  }

  const memberName = (m: any) => (Array.isArray(m.aliases) && m.aliases[0]) || m.name || m.nickname || String(m.user_id || m.sender_id || '')
  const resolveGroupName = (chatId: any, fallback?: string) => {
    const id = String(chatId || '')
    return groupMap[id] || (fallback && !fallback.startsWith('群 ') ? fallback : '') || fallback || id
  }

  const filtered = members
    .filter((m) => !q.trim() || `${(m.aliases || []).join(' ')} ${m.name || ''} ${m.nickname || ''} ${m.user_id || m.sender_id || ''}`.toLowerCase().includes(q.toLowerCase()))
    .sort((a, b) => sortBy === 'recent'
      ? String(b.last_at || '').localeCompare(String(a.last_at || ''))
      : Number(b.messages || 0) - Number(a.messages || 0))

  const totalPages = Math.max(1, Math.ceil(filtered.length / pageSize))
  const safePage = Math.min(page, totalPages - 1)
  const paged = filtered.slice(safePage * pageSize, (safePage + 1) * pageSize)

  return (
    <div className='space-y-6'>
      <PageHeader title='群友档案' desc={`已收录 ${fmtNum(members.length)} 位活跃成员，点击卡片查看长期画像与各群互动统计`}
        actions={
          <div className='flex flex-wrap items-center gap-2'>
            <div className='inline-flex rounded-lg border bg-muted/40 p-0.5 text-xs'>
              <button type='button' onClick={() => { setSortBy('messages'); setPage(0) }}
                className={`rounded-md px-2.5 py-1 transition-colors ${sortBy === 'messages' ? 'bg-background font-medium shadow-xs' : 'text-muted-foreground hover:text-foreground'}`}>发言最多</button>
              <button type='button' onClick={() => { setSortBy('recent'); setPage(0) }}
                className={`rounded-md px-2.5 py-1 transition-colors ${sortBy === 'recent' ? 'bg-background font-medium shadow-xs' : 'text-muted-foreground hover:text-foreground'}`}>最近活跃</button>
            </div>
            <Input value={q} onChange={(e) => { setQ(e.target.value); setPage(0) }} placeholder='搜索昵称或 QQ 号…' className='h-9 w-56' />
          </div>
        } />

      {paged.length ? (
        <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-3'>
          {paged.map((m, i) => {
            const uid = String(m.user_id || m.sender_id || '')
            const name = memberName(m)
            const rank = safePage * pageSize + i + 1
            return (
              <Card key={uid || i} onClick={() => openProfile(uid)}
                className='cursor-pointer transition-all hover:border-foreground/30 hover:shadow-sm'>
                <CardContent className='flex flex-col gap-3 pt-5'>
                  <div className='flex items-start justify-between gap-3'>
                    <div className='flex min-w-0 items-center gap-3'>
                      <QQAvatar id={uid} name={name} />
                      <div className='min-w-0'>
                        <div className='truncate text-sm font-semibold'>{name}</div>
                        <div className='font-mono text-xs text-muted-foreground'>QQ {uid}</div>
                      </div>
                    </div>
                    {sortBy === 'messages' && rank <= 3
                      ? <Badge variant='default' className='shrink-0'>TOP {rank}</Badge>
                      : <Badge variant='outline' className='shrink-0'>档案</Badge>}
                  </div>
                  <div className='flex items-center justify-between border-t pt-2.5 text-xs text-muted-foreground'>
                    <span>发言 <strong className='font-mono text-foreground'>{fmtNum(m.messages)}</strong> 条</span>
                    <span className='font-mono'>{m.last_at ? `最近 ${m.last_at.slice(5, 16)}` : '—'}</span>
                  </div>
                </CardContent>
              </Card>
            )
          })}
        </div>
      ) : (
        <Card><CardContent className='py-10'><Empty>暂无匹配的群友数据</Empty></CardContent></Card>
      )}

      {filtered.length > pageSize && (
        <div className='flex items-center justify-between text-xs text-muted-foreground'>
          <span>共 {fmtNum(filtered.length)} 位 · 第 {safePage + 1} / {totalPages} 页</span>
          <div className='flex items-center gap-2'>
            <Button size='sm' variant='outline' disabled={safePage <= 0} onClick={() => setPage((p) => Math.max(0, p - 1))}>上一页</Button>
            <Button size='sm' variant='outline' disabled={safePage + 1 >= totalPages} onClick={() => setPage((p) => p + 1)}>下一页</Button>
          </div>
        </div>
      )}

      <Sheet open={!!profile} onOpenChange={(o) => { if (!o) setProfile(null) }}>
        <SheetContent className='w-full sm:max-w-lg'>
          <SheetHeader>
            <SheetTitle className='flex items-center justify-between gap-2 pr-6'>
              <span className='flex min-w-0 items-center gap-2'>
                <QQAvatar id={profile?._uid} name={(profile?.aliases && profile.aliases[0]) || profile?.name} />
                <span className='truncate'>{(profile?.aliases && profile.aliases[0]) || profile?.name || profile?.nickname || profile?._uid}</span>
              </span>
              {profile?._uid && (
                <Button size='sm' variant='outline' className='h-7 shrink-0 text-xs' onClick={() => {
                  navigator.clipboard?.writeText(String(profile._uid))
                  toast.success('已复制 QQ 号')
                }}>复制 QQ</Button>
              )}
            </SheetTitle>
            <SheetDescription className='font-mono'>QQ {profile?._uid}</SheetDescription>
          </SheetHeader>
          <div className='mt-4 space-y-4 overflow-y-auto px-4 pb-6'>
            {Array.isArray(profile?.aliases) && profile.aliases.length > 0 && (
              <div className='space-y-1.5'>
                <div className='text-xs font-medium text-muted-foreground'>曾用昵称</div>
                <div className='flex flex-wrap gap-1.5'>
                  {profile.aliases.map((al: string) => <Badge key={al} variant='secondary'>{al}</Badge>)}
                </div>
              </div>
            )}
            <div className='grid grid-cols-2 gap-3 text-xs'>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>发言次数</div><div className='mt-1 text-base font-bold'>{fmtNum(profile?.messages ?? profile?.message_count ?? profile?.count)}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>活跃群数</div><div className='mt-1 text-base font-bold'>{fmtNum(profile?.per_group ? profile.per_group.length : (profile?.group_count ?? 0))}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>首次活跃</div><div className='mt-1 font-mono text-xs'>{(profile?.first_seen || '—').slice(0, 16)}</div></div>
              <div className='rounded-lg border p-3'><div className='text-muted-foreground'>最近活跃</div><div className='mt-1 font-mono text-xs'>{(profile?.last_seen || '—').slice(0, 16)}</div></div>
            </div>
            {(profile?.per_group || []).length > 0 && (
              <div className='space-y-1.5'>
                <div className='text-xs font-medium text-muted-foreground'>各群发言分布</div>
                <div className='divide-y rounded-lg border px-3'>
                  {profile.per_group.slice(0, 8).map((g: any) => (
                    <div key={g.chat_id} className='flex items-center justify-between py-2 text-xs'>
                      <span className='truncate pr-2'>{resolveGroupName(g.chat_id, g.name)}</span>
                      <span className='shrink-0 font-mono font-semibold'>{fmtNum(g.messages)} 条</span>
                    </div>
                  ))}
                </div>
              </div>
            )}
            {(profile?.recent || []).length > 0 && (
              <div className='space-y-1.5'>
                <div className='text-xs font-medium text-muted-foreground'>近期发言记录</div>
                <div className='divide-y rounded-lg border px-3'>
                  {profile.recent.slice(0, 8).map((r: any, i: number) => (
                    <div key={i} className='py-2 text-xs'>
                      <div className='flex justify-between text-muted-foreground'><span>{resolveGroupName(r.chat_id, r.name)}</span><span className='font-mono'>{(r.at || '').slice(5, 16)}</span></div>
                      <div className='mt-0.5 break-words text-foreground'>{r.text || '[多媒体]'}</div>
                    </div>
                  ))}
                </div>
              </div>
            )}
          </div>
        </SheetContent>
      </Sheet>

    </div>
  )
}
