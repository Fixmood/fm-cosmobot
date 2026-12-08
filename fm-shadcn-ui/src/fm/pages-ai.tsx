import { useCallback, useEffect, useState } from 'react'
import { toast } from 'sonner'
import { Check, Cpu, FileText, MessageSquare, Plus, RefreshCw, RotateCcw, Save, Search, Shield, SlidersHorizontal, Sparkles, Trash2, Zap } from 'lucide-react'
import { Badge } from '@/components/ui/badge'
import { Button } from '@/components/ui/button'
import { Card, CardContent, CardDescription, CardHeader, CardTitle } from '@/components/ui/card'
import { Input } from '@/components/ui/input'
import { Sheet, SheetContent, SheetDescription, SheetHeader, SheetTitle } from '@/components/ui/sheet'
import { Switch } from '@/components/ui/switch'
import { Tabs, TabsContent, TabsList, TabsTrigger } from '@/components/ui/tabs'
import { Textarea } from '@/components/ui/textarea'
import { cn } from '@/lib/utils'
import { fmGet, fmPost } from '@/lib/fm-api'
import { confirmAsk, Empty, PageHeader, PageSkeleton, QQAvatar } from './app'

/* ── 5. 模型切换 ── */
export function ModelsPage() {
  const [data, setData] = useState<any>(null)
  const [quota, setQuota] = useState<any>(null)
  const [accs, setAccs] = useState<any>(null)
  const [imgData, setImgData] = useState<any>(null)
  const [imgForm, setImgForm] = useState<any>(null)
  const [authCode, setAuthCode] = useState('')
  const [authBusy, setAuthBusy] = useState(false)
  const [busy, setBusy] = useState('')
  const [refreshingQuota, setRefreshingQuota] = useState(false)
  const [needRestart, setNeedRestart] = useState(false)
  const loadQuota = useCallback(async (force = false) => {
    const qs = force ? '?force=1' : ''
    const [q, a, im] = await Promise.all([
      fmGet(`/api/v2/models/quota${qs}`, 18000).catch(() => null),
      fmGet(`/api/v2/models/accounts${qs}`, 18000).catch(() => null),
      fmGet('/api/v2/models/images').catch(() => null),
    ])
    if (q) setQuota(q)
    if (a) setAccs(a)
    if (im) setImgData(im)
  }, [])
  const loadModels = useCallback(async () => {
    const m = await fmGet('/api/v2/models').catch(() => ({}))
    setData(m)
    return m
  }, [])
  const load = useCallback(async () => {
    void loadQuota(false)
    await loadModels()
  }, [loadModels, loadQuota])
  useEffect(() => {
    load()
    const timer = setInterval(() => { loadQuota(false) }, 45000)
    return () => clearInterval(timer)
  }, [load, loadQuota])

  if (!data) return <PageSkeleton variant='cards' />
  const families: any[] = data.families || []
  const curProvider = String(data.current_provider || '')
  const activeLabel = data.active_model_label || curProvider || '—'
  const geminiModels: any[] = families.find((f) => f.id === 'gemini')?.models || []
  const codexModels: any[] = families.find((f) => f.id === 'codex')?.models || []
  const dsModels: any[] = families.find((f) => f.id === 'deepseek')?.models || []
  const recoverGemini = geminiModels.find((m) => m.active) || geminiModels.find((m) => m.id === 'gemini-4-hydrogen') || geminiModels[0] || { provider: 'agy-acp', id: 'gemini-4-hydrogen', name: 'Gemini 4 Hydrogen', current_effort: 'medium' }
  const recoverEffort = String(recoverGemini.current_effort || 'medium')
  const recoverCodex = codexModels.find((m) => m.active) || codexModels[0] || { provider: 'fm-codex', id: 'gpt-6.2-sol', name: 'GPT-6.2-Sol', current_effort: 'low', efforts: ['low'] }
  const recoverDs = dsModels.find((m) => m.active) || dsModels[0] || { provider: 'deepseek-flash', id: 'deepseek-flash', name: 'DeepSeek-V4.1-Flash', current_effort: 'low', efforts: ['low'] }

  const pickDefaultEffort = (m: any) => {
    const effs: string[] = m?.efforts || ['low', 'medium', 'high']
    if (m?.current_effort && effs.includes(String(m.current_effort))) return String(m.current_effort)
    if (effs.includes('medium')) return 'medium'
    return effs[0] || 'medium'
  }

  const onSelect = async (provider: string, modelId: string, modelName: string, effort: string, isAlreadyActive = false) => {
    const label = `${modelName}（${effort}）`
    if (isAlreadyActive) {
      toast.info(`当前已在使用 ${label}`)
      return
    }
    const key = `${provider}:${modelId}:${effort}`
    setBusy(key)
    const tid = toast.loading(`正在切换为 ${label}…`)
    try {
      const r: any = await fmPost('/api/v2/models/switch', { provider, model_id: modelId, effort }, 50000)
      toast.success(r.note || `已切换至 ${label}`, { id: tid })
      if (r.restart_required) setNeedRestart(true)
      else setNeedRestart(false)
      if (provider === 'agy-acp') {
        setQuota((q: any) => (q ? { ...q, fallback: { ...(q.fallback || {}), active: false } } : q))
      }
      await loadModels()
      void loadQuota(false)
    } catch (e: any) { toast.error('切换失败：' + (e?.message || String(e)), { id: tid }) }
    finally { setBusy('') }
  }

  const onSelectPoolCard = async (cardId: string) => {
    if (busy || authBusy) return
    if (cardId === 'agy_acc1' || cardId === 'agy_acc2') {
      const targetId = cardId === 'agy_acc1' ? 'acc1' : 'acc2'
      const acc = (accs?.accounts || []).find((a: any) => a.id === targetId)
      if (acc && !acc.logged_in) {
        toast.error(`${targetId === 'acc1' ? '1号' : '2号'}账号尚未登录，请先完成授权绑定`)
        return
      }
      if (accs && accs.primary !== targetId) {
        setAuthBusy(true)
        try {
          setAccs(await fmPost('/api/v2/models/accounts/select', { id: targetId }))
          toast.success(`已设 ${acc?.name || targetId} 为主用账号`)
        } catch (e: any) {
          toast.error('切换账号失败：' + (e?.message || String(e)))
          return
        } finally {
          setAuthBusy(false)
        }
      }
      if (curProvider !== 'agy-acp' || quota?.fallback?.active) {
        await onSelect(recoverGemini.provider || 'agy-acp', recoverGemini.id, recoverGemini.name || recoverGemini.id, recoverEffort)
      } else if (accs && accs.primary === targetId) {
        toast.info(`当前已使用 ${acc?.name || targetId}（${activeLabel}）`)
      }
      return
    }
    if (cardId === 'codex_plus') {
      await onSelect('fm-codex', recoverCodex.id, recoverCodex.name || recoverCodex.id, pickDefaultEffort(recoverCodex), curProvider === 'fm-codex' && !quota?.fallback?.active)
      return
    }
    if (cardId === 'api_and_search') {
      await onSelect(recoverDs.provider || 'deepseek-flash', recoverDs.id, recoverDs.name || recoverDs.id, pickDefaultEffort(recoverDs), curProvider.startsWith('deepseek') && !quota?.fallback?.active)
    }
  }

  const onRestartBot = async () => {
    if (!(await confirmAsk('重启 FM Bot 服务？', '重启后新的 DeepSeek 配置将生效，群消息会短暂离线几秒。', true))) return
    setBusy('restart')
    try {
      await fmPost('/api/v2/deploy/act', { target: 'fmbot', action: 'restart' })
      setNeedRestart(false)
      toast.success('已触发重启 FM Bot 服务')
    } catch (e: any) { toast.error('重启失败：' + e.message) }
    finally { setBusy('') }
  }

  return (
    <div className='space-y-8'>
      <PageHeader
        title='模型切换'
        desc='点击任意模型卡片、顶部通道卡片或强度按钮即可直接热切换（免弹窗确认）'
        actions={
          <div className='flex items-center gap-2'>
            <Button
              size='sm'
              variant='outline'
              className='h-7 text-xs'
              disabled={refreshingQuota}
              onClick={async () => {
                setRefreshingQuota(true)
                try {
                  await loadQuota(true)
                  toast.success('已同步最新实时额度')
                } finally {
                  setRefreshingQuota(false)
                }
              }}
            >
              <RefreshCw className={`mr-1.5 size-3.5 ${refreshingQuota ? 'animate-spin' : ''}`} />
              {refreshingQuota ? '刷新中…' : '刷新额度'}
            </Button>
            <Badge className='font-mono'>当前：{activeLabel}</Badge>
          </div>
        }
      />
      {(quota?.fallback?.active || (curProvider && curProvider !== 'agy-acp')) && (
        <Card className={quota?.fallback?.active ? 'border-amber-500/50 bg-amber-500/10' : 'border-primary/35 bg-primary/[0.04]'}>
          <CardContent className='flex flex-wrap items-center justify-between gap-3 py-3 text-sm'>
            <div>
              {quota?.fallback?.active ? (
                <>
                  <strong>当前已自动接力至 {quota.fallback.tier || quota.fallback.target}：</strong>
                  <span>主通道触发接力{quota.fallback.reset_hint ? `（预计恢复：${quota.fallback.reset_hint}）` : '（主通道仍有额度时可直接点右侧切回）'}</span>
                </>
              ) : (
                <>
                  <strong>当前主通道为 {curProvider}（{activeLabel}）：</strong>
                  <span>如需切回默认的 Gemini 通道，点击右侧按钮或下方任一 Gemini 卡片即可</span>
                </>
              )}
            </div>
            <Button
              type='button'
              size='sm'
              disabled={!!busy}
              onClick={() => onSelect(recoverGemini.provider || 'agy-acp', recoverGemini.id, recoverGemini.name || recoverGemini.id, recoverEffort)}
            >
              <RotateCcw className='mr-1.5 size-3.5' />
              {busy === `${recoverGemini.provider || 'agy-acp'}:${recoverGemini.id}:${recoverEffort}` ? '切回中…' : '立即切回 Gemini'}
            </Button>
          </CardContent>
        </Card>
      )}
      {accs && (
        <Card>
          <CardHeader className='flex flex-wrap flex-row items-center justify-between gap-3 pb-3'>
            <div>
              <CardTitle className='text-sm font-semibold'>Gemini Pro 双账号池与四级防宕机接力</CardTitle>
              <CardDescription className='text-xs'>接力顺序：主 Gemini Pro → 备用 Gemini Pro → Codex GPT → DeepSeek</CardDescription>
            </div>
            <div className='flex flex-wrap items-center gap-2'>
              {(accs.accounts || []).map((a: any) => {
                const isPri = accs.primary === a.id
                return (
                  <Button key={a.id} size='sm' variant={isPri ? 'default' : 'outline'} disabled={!a.logged_in || isPri || authBusy}
                    className='h-7 text-xs'
                    onClick={async () => {
                      setAuthBusy(true)
                      try { setAccs(await fmPost('/api/v2/models/accounts/select', { id: a.id })); toast.success(`已设 ${a.name} 为主用账号`) }
                      catch (e: any) { toast.error(e.message) }
                      finally { setAuthBusy(false) }
                    }}>
                    {a.id === 'acc1' ? '1号账号' : '2号账号'} · {a.logged_in ? (isPri ? '主用中' : '已登录(点击切为主用)') : '未登录'}
                  </Button>
                )
              })}
              <Button size='sm' variant='outline' className='h-7 text-xs' disabled={authBusy}
                onClick={async () => {
                  setAuthBusy(true)
                  try { setAccs(await fmPost('/api/v2/models/accounts/login/start', {})); toast.success('已生成 2 号账号登录链接') }
                  catch (e: any) { toast.error('生成失败：' + e.message) }
                  finally { setAuthBusy(false) }
                }}>
                {accs.accounts?.find((x: any) => x.id === 'acc2')?.logged_in ? '重新登录 2 号' : '登录 2 号账号'}
              </Button>
            </div>
          </CardHeader>
          {accs.login?.url && accs.login?.status === 'waiting_code' && (
            <CardContent className='space-y-3 border-t pt-3 text-xs'>
              <div>
                <span className='font-medium'>第 1 步：</span>
                <a href={accs.login.url} target='_blank' rel='noreferrer' className='text-primary underline break-all'>
                  点击此处打开 Google 授权页面（请用 2 号 Gemini Pro 账号登录）
                </a>
              </div>
              <div className='flex flex-wrap items-center gap-2'>
                <Input value={authCode} onChange={(e) => setAuthCode(e.target.value)}
                  placeholder='第 2 步：把授权后的跳转 URL 或 authorization code 粘贴到这里…' className='h-8 flex-1 min-w-[260px] text-xs font-mono' />
                <Button size='sm' className='h-8 text-xs' disabled={authBusy}
                  onClick={async () => {
                    if (!authCode.trim()) { toast.error('请先粘贴授权码或回调 URL'); return }
                    setAuthBusy(true)
                    try {
                      setAccs(await fmPost('/api/v2/models/accounts/login/submit', { code: authCode }))
                      setAuthCode('')
                      toast.success('2 号 Gemini Pro 账号登录成功！已加入自动接力池')
                    } catch (e: any) { toast.error('验证失败：' + e.message) }
                    finally { setAuthBusy(false) }
                  }}>提交授权码完成绑定</Button>
              </div>
            </CardContent>
          )}
        </Card>
      )}
      {quota && Array.isArray(quota.account_cards) && quota.account_cards.length > 0 && (
        <div className='grid gap-3 md:grid-cols-2 xl:grid-cols-4'>
          {quota.account_cards.map((card: any) => {
            const isFbCodex = Boolean(quota?.fallback?.active && String(quota?.fallback?.target || '').toLowerCase().includes('codex'))
            const isCardCurrent =
              card.id === 'codex_plus'
                ? (curProvider === 'fm-codex' || isFbCodex)
                : card.id === 'api_and_search'
                  ? curProvider.startsWith('deepseek')
                  : (curProvider === 'agy-acp' && !isFbCodex && Boolean(card.is_current))
            return (
            <Card
              key={card.id}
              onClick={() => onSelectPoolCard(card.id)}
              title='点击切换到此通道'
              className={cn(
                'fm-card-elevated cursor-pointer transition hover:border-primary/60',
                isCardCurrent && 'border-primary/70 bg-primary/[0.03] ring-1 ring-primary/25'
              )}
            >
              <CardHeader className='flex flex-row items-start justify-between gap-2 pb-2'>
                <div className='min-w-0 space-y-0.5'>
                  <CardTitle className='truncate text-sm font-semibold'>{card.title}</CardTitle>
                  <p className='truncate text-[11px] text-muted-foreground'>{card.subtitle}</p>
                </div>
                <div className='flex shrink-0 items-center gap-1'>
                  {isCardCurrent ? (
                    <Badge className='bg-emerald-500 text-white hover:bg-emerald-500 text-[10px] px-1.5 py-0'>当前</Badge>
                  ) : (
                    <Badge variant='outline' className='text-[10px] px-1.5 py-0 text-muted-foreground'>点击切换</Badge>
                  )}
                  <Badge variant='secondary' className='font-mono text-[10px] px-1.5 py-0'>{card.tier}</Badge>
                </div>
              </CardHeader>
              <CardContent className='pt-0'>
                <div className='grid grid-cols-2 gap-2.5 rounded-lg bg-muted/40 p-2.5'>
                  {(card.bars || []).map((b: any) => {
                    const isDanger = b.status === 'danger'
                    const isWarn = b.status === 'warn'
                    const barColor = isDanger
                      ? 'bg-rose-500'
                      : isWarn
                        ? 'bg-amber-500'
                        : 'bg-emerald-500'
                    const pctWidth = Math.max(0, Math.min(100, Number(b.pct ?? 0)))
                    return (
                      <div key={b.label} className={`rounded-md p-1.5 ${isDanger ? 'bg-rose-500/10 ring-1 ring-rose-500/30' : ''}`}>
                        <div className='flex items-baseline justify-between gap-1'>
                          <span className='truncate text-[11px] font-medium text-muted-foreground'>{b.label}</span>
                          <span className={`font-mono text-xs font-bold ${isDanger ? 'text-rose-500' : isWarn ? 'text-amber-600' : 'text-foreground'}`}>
                            {b.pct_text}
                          </span>
                        </div>
                        <div className='mt-1.5 h-1.5 w-full overflow-hidden rounded-full bg-muted'>
                          <div className={`h-full rounded-full transition-all ${barColor}`} style={{ width: `${pctWidth}%` }} />
                        </div>
                        <div className='mt-1 flex items-center justify-between gap-1 text-[10px] text-muted-foreground'>
                          <span className='truncate font-mono'>{b.countdown || '-'}</span>
                          {b.reset && <span className='shrink-0 font-mono opacity-80'>{b.reset}</span>}
                        </div>
                      </div>
                    )
                  })}
                </div>
              </CardContent>
            </Card>
            )
          })}
        </div>
      )}
      {needRestart && (
        <Card className='border-amber-500/50 bg-amber-500/10'>
          <CardContent className='flex flex-wrap items-center justify-between gap-3 py-3'>
            <span className='text-sm'>配置已写入 <code className='font-mono text-xs'>config.toml</code>，需重启 Bot 后生效。</span>
            <Button size='sm' variant='destructive' disabled={!!busy} onClick={onRestartBot}>
              <RotateCcw className='mr-1.5 size-3.5' />立即重启 Bot 生效
            </Button>
          </CardContent>
        </Card>
      )}
      {families.map((fam) => {
        const famDot = fam.id === 'gemini' ? 'bg-indigo-500' : fam.id === 'deepseek' ? 'bg-sky-500' : 'bg-emerald-500'
        return (
        <section key={fam.id} className='space-y-3'>
          <div className='flex items-center justify-between gap-2 border-b pb-2'>
            <div className='flex items-center gap-2'>
              <span className={cn('size-2 rounded-full', famDot)} />
              <h2 className='text-base font-semibold'>{fam.title}</h2>
              <Badge variant={fam.hot_switch ? 'default' : 'secondary'} className='text-[11px]'>{fam.badge}</Badge>
            </div>
            <span className='font-mono text-xs text-muted-foreground'>{fam.models?.length || 0} 个模型</span>
          </div>
          <div className='grid gap-4 md:grid-cols-2'>
            {(fam.models || []).map((m: any) => {
              const active = !!m.active
              const curEffort = String(m.current_effort || '')
              const effs: string[] = m.efforts || ['low', 'medium', 'high']
              const cardEffort = pickDefaultEffort(m)
              const cardBusy = busy.startsWith(`${m.provider}:${m.id}:`)
              return (
                <Card
                  key={m.id}
                  onClick={() => { if (!busy) onSelect(m.provider, m.id, m.name, cardEffort, active && curEffort === cardEffort) }}
                  className={cn(
                    'fm-card-elevated cursor-pointer transition hover:border-primary/60',
                    active && 'border-primary/75 bg-primary/[0.03] ring-1 ring-primary/40',
                    busy && !cardBusy && 'opacity-75'
                  )}
                >
                  <CardHeader className='flex flex-row items-start justify-between pb-3'>
                    <div className='flex items-center gap-3 min-w-0'>
                      <div className={cn('flex size-9 shrink-0 items-center justify-center rounded-lg border', active ? 'bg-primary text-primary-foreground' : 'bg-muted')}>
                        <Cpu className='size-4' />
                      </div>
                      <div className='min-w-0'>
                        <CardTitle className='truncate text-base'>{m.name}</CardTitle>
                        <CardDescription className='truncate font-mono text-xs'>{m.id} · {m.desc}</CardDescription>
                      </div>
                    </div>
                    {cardBusy ? (
                      <Badge className='shrink-0'>切换中…</Badge>
                    ) : active ? (
                      <Badge className='shrink-0'><Check className='mr-1 size-3' />使用中{curEffort ? ` · ${curEffort}` : ''}</Badge>
                    ) : (
                      <Badge variant='outline' className='shrink-0 text-muted-foreground hover:border-primary/60'>点击切换 ({cardEffort})</Badge>
                    )}
                  </CardHeader>
                  <CardContent className='pt-0'>
                    <div className='flex flex-wrap items-center justify-between gap-2 border-t pt-3'>
                      <span className='text-xs text-muted-foreground'>可用强度（点击直切）</span>
                      <div className='flex flex-wrap items-center gap-1.5'>
                        {effs.map((ef) => {
                          const picked = active && curEffort === ef
                          const isBusy = busy === `${m.provider}:${m.id}:${ef}`
                          return (
                            <Button key={ef} type='button' size='sm' variant={picked ? 'default' : 'outline'}
                              disabled={!!busy} className='h-7 px-2.5 font-mono text-xs'
                              onClick={(e) => { e.stopPropagation(); onSelect(m.provider, m.id, m.name, ef, picked) }}>
                              {isBusy ? '切换中…' : ef}
                            </Button>
                          )
                        })}
                      </div>
                    </div>
                  </CardContent>
                </Card>
              )
            })}
          </div>
        </section>
      )})}
      <section className='space-y-3'>
        <div className='flex flex-wrap items-center justify-between gap-2 border-b pb-2'>
          <div className='flex items-center gap-2'>
            <h2 className='text-base font-semibold'>生图模型管理</h2>
            <Badge variant='secondary' className='text-[11px]'>主生图：{imgData?.current || '—'}{imgData?.fallback ? ` · 备用：${imgData.fallback}` : ''}</Badge>
          </div>
          <Button size='sm' variant='outline' className='h-7 text-xs' onClick={() => setImgForm({ provider: '', model: '', base_url: '', api_key: '', can_generate: true, can_edit: true, timeout: 180, isNew: true })}>
            <Plus className='mr-1 size-3.5' />新增生图通道
          </Button>
        </div>
        <div className='grid gap-4 md:grid-cols-2 lg:grid-cols-3'>
          {(imgData?.items || []).map((im: any) => (
            <Card key={im.provider} className={cn('transition-all', im.current && 'border-primary ring-1 ring-primary')}>
              <CardHeader className='flex flex-row items-start justify-between gap-2 pb-2'>
                <div className='min-w-0'>
                  <CardTitle className='truncate text-base'>{im.provider}</CardTitle>
                  <CardDescription className='truncate font-mono text-xs'>{im.model}</CardDescription>
                </div>
                <div className='flex shrink-0 items-center gap-1'>
                  {im.current && <Badge>主生图</Badge>}
                  {im.fallback && <Badge variant='secondary'>备用</Badge>}
                </div>
              </CardHeader>
              <CardContent className='space-y-3 text-xs'>
                <div className='space-y-1 text-muted-foreground'>
                  <div className='truncate font-mono'>{im.base_url}</div>
                  <div className='flex flex-wrap items-center gap-2'>
                    <Badge variant='outline' className='text-[10px]'>{im.can_generate ? '支持文生图' : '无文生图'}</Badge>
                    <Badge variant='outline' className='text-[10px]'>{im.can_edit ? '支持改图' : '无改图'}</Badge>
                    <span className='font-mono'>Key: {im.api_key_masked || '未配置'}</span>
                  </div>
                  {im.quota_text && (
                    <div className='font-mono text-xs font-medium text-foreground/90 pt-0.5'>{im.quota_text}</div>
                  )}
                </div>
                <div className='flex flex-wrap items-center justify-between gap-1.5 border-t pt-2.5'>
                  <div className='flex gap-1.5'>
                    <Button size='sm' variant={im.current ? 'secondary' : 'default'} className='h-7 text-xs' disabled={im.current || !!busy}
                      onClick={async () => {
                        setBusy('img:' + im.provider)
                        try { await fmPost('/api/v2/models/images/select', { provider: im.provider, role: 'current' }); toast.success(`已设 ${im.provider} 为主生图模型`); load() }
                        catch (e: any) { toast.error(e.message) }
                        finally { setBusy('') }
                      }}>{im.current ? '当前使用' : '设为主生图'}</Button>
                    <Button size='sm' variant='outline' className='h-7 text-xs' disabled={im.fallback || !!busy}
                      onClick={async () => {
                        setBusy('imgfb:' + im.provider)
                        try { await fmPost('/api/v2/models/images/select', { provider: im.provider, role: 'fallback' }); toast.success(`已设 ${im.provider} 为备用生图`); load() }
                        catch (e: any) { toast.error(e.message) }
                        finally { setBusy('') }
                      }}>{im.fallback ? '当前备用' : '设为备用'}</Button>
                  </div>
                  <Button size='sm' variant='ghost' className='h-7 text-xs' onClick={() => setImgForm({ ...im, api_key: '', isNew: false })}>编辑</Button>
                </div>
              </CardContent>
            </Card>
          ))}
        </div>
      </section>

      <Sheet open={!!imgForm} onOpenChange={(o) => { if (!o) setImgForm(null) }}>
        <SheetContent className='w-full sm:max-w-md'>
          <SheetHeader>
            <SheetTitle>{imgForm?.isNew ? '新增生图通道' : `编辑生图通道 · ${imgForm?.provider}`}</SheetTitle>
            <SheetDescription>保存后自动备份 config.toml 并校验 TOML 语法</SheetDescription>
          </SheetHeader>
          {imgForm && (
            <div className='mt-4 space-y-4 px-4 pb-6 text-xs'>
              <div className='space-y-1.5'>
                <label className='font-medium'>通道标识（如 Codex / BCF）</label>
                <Input value={imgForm.provider} disabled={!imgForm.isNew} onChange={(e) => setImgForm({ ...imgForm, provider: e.target.value })} className='h-8 font-mono text-xs' />
              </div>
              <div className='space-y-1.5'>
                <label className='font-medium'>模型 ID（如 fm-codex-image / gpt-image-2）</label>
                <Input value={imgForm.model} onChange={(e) => setImgForm({ ...imgForm, model: e.target.value })} className='h-8 font-mono text-xs' />
              </div>
              <div className='space-y-1.5'>
                <label className='font-medium'>API Base URL</label>
                <Input value={imgForm.base_url} onChange={(e) => setImgForm({ ...imgForm, base_url: e.target.value })} className='h-8 font-mono text-xs' />
              </div>
              <div className='space-y-1.5'>
                <label className='font-medium'>API Key {imgForm.isNew ? '' : '（留空表示保留原 Key）'}</label>
                <Input value={imgForm.api_key} onChange={(e) => setImgForm({ ...imgForm, api_key: e.target.value })} placeholder={imgForm.isNew ? 'sk-...' : '留空不修改'} className='h-8 font-mono text-xs' />
              </div>
              <div className='flex items-center justify-between'>
                <span>支持文生图 (can_generate)</span>
                <Switch checked={!!imgForm.can_generate} onCheckedChange={(v) => setImgForm({ ...imgForm, can_generate: v })} />
              </div>
              <div className='flex items-center justify-between'>
                <span>支持改图 (can_edit)</span>
                <Switch checked={!!imgForm.can_edit} onCheckedChange={(v) => setImgForm({ ...imgForm, can_edit: v })} />
              </div>
              <Button className='w-full' disabled={busy === 'saveimg'} onClick={async () => {
                setBusy('saveimg')
                try {
                  await fmPost('/api/v2/models/images/save', imgForm)
                  toast.success('生图配置已保存')
                  setImgForm(null)
                  load()
                } catch (e: any) { toast.error('保存失败：' + e.message) }
                finally { setBusy('') }
              }}><Save className='mr-1.5 size-3.5' />保存生图配置</Button>
            </div>
          )}
        </SheetContent>
      </Sheet>
    </div>
  )
}

/* ── 6. 拟人模式 ── */
type HlFilter = 'all' | 'enabled' | 'group' | 'private'
type HlChatItem = { chat_id: string; name: string; kind: 'group' | 'private'; scope: string; memPath: string }

export function HumanlikePage() {
  const [chats, setChats] = useState<HlChatItem[]>([])
  const [scopes, setScopes] = useState<Set<string>>(new Set())
  const [proactiveMap, setProactiveMap] = useState<Record<string, any>>({})
  const [filter, setFilter] = useState<HlFilter>('all')
  const [q, setQ] = useState('')
  const [busyScope, setBusyScope] = useState('')
  const [loaded, setLoaded] = useState(false)
  const [editor, setEditor] = useState<{ title: string; path: string; content: string; loading: boolean; saving: boolean } | null>(null)

  const load = useCallback(async () => {
    const [hl, ch] = await Promise.all([
      fmGet('/api/v2/humanlike').catch(() => ({ scopes: [], proactive: [] })),
      fmGet('/api/v2/chats').catch(() => ({ items: [] })),
    ])
    const scSet = new Set<string>(hl.scopes || [])
    setScopes(scSet)
    const pMap: Record<string, any> = {}
    ;(hl.proactive || []).forEach((p: any) => { if (p?.scope) pMap[p.scope] = p })
    setProactiveMap(pMap)

    const items: HlChatItem[] = (ch.items || [])
      .filter((c: any) => /^\d{5,12}$/.test(String(c.chat_id || '')))
      .map((c: any) => {
        const cid = String(c.chat_id)
        const kind: 'group' | 'private' = c.kind === 'private' ? 'private' : 'group'
        return {
          chat_id: cid,
          name: c.name || cid,
          kind,
          scope: `qq:${kind}:${cid}`,
          memPath: `qq/humanlike/${kind}-${cid}.md`,
        }
      })
    setChats(items)
    setLoaded(true)
  }, [])
  useEffect(() => { load() }, [load])

  const onToggle = async (item: HlChatItem, on: boolean) => {
    const prev = new Set(scopes)
    const next = new Set(scopes)
    if (on) next.add(item.scope); else next.delete(item.scope)
    setScopes(next)
    setBusyScope(item.scope)
    try {
      const r: any = await fmPost('/api/v2/actions/run', { name: 'humanlike_set', scopes: Array.from(next) })
      if (r?.ok === false) throw new Error(r.error || '保存失败')
      toast.success(`${item.name}：已${on ? '开启' : '关闭'}拟人模式`)
      const hl = await fmGet('/api/v2/humanlike').catch(() => null)
      if (hl?.proactive) {
        const pMap: Record<string, any> = {}
        hl.proactive.forEach((p: any) => { if (p?.scope) pMap[p.scope] = p })
        setProactiveMap(pMap)
      }
    } catch (e: any) {
      setScopes(prev)
      toast.error('保存失败：' + e.message)
    } finally { setBusyScope('') }
  }

  const openEditor = async (title: string, path: string, fallback: string) => {
    setEditor({ title, path, content: '', loading: true, saving: false })
    try {
      const r: any = await fmGet('/api/v2/memory/file?path=' + encodeURIComponent(path))
      setEditor({ title, path, content: r.content || '', loading: false, saving: false })
    } catch {
      setEditor({ title, path, content: fallback, loading: false, saving: false })
    }
  }

  const saveEditor = async () => {
    if (!editor || editor.saving) return
    setEditor({ ...editor, saving: true })
    try {
      await fmPost('/api/v2/memory/file', { path: editor.path, content: editor.content })
      toast.success('已保存 ' + editor.title)
      setEditor(null)
    } catch (e: any) {
      toast.error('保存失败：' + e.message)
      setEditor((ed) => ed ? { ...ed, saving: false } : ed)
    }
  }

  if (!loaded) return <PageSkeleton variant='cards' />

  const enabledCount = chats.filter((c) => scopes.has(c.scope)).length
  const groupCount = chats.filter((c) => c.kind === 'group').length
  const privateCount = chats.filter((c) => c.kind === 'private').length

  const visible = chats
    .filter((c) => {
      if (filter === 'enabled' && !scopes.has(c.scope)) return false
      if (filter === 'group' && c.kind !== 'group') return false
      if (filter === 'private' && c.kind !== 'private') return false
      if (!q.trim()) return true
      const kw = q.toLowerCase()
      return c.name.toLowerCase().includes(kw) || c.chat_id.includes(kw) || c.scope.toLowerCase().includes(kw)
    })
    .sort((a, b) => Number(scopes.has(b.scope)) - Number(scopes.has(a.scope)))

  const filters: { id: HlFilter; label: string; count: number }[] = [
    { id: 'all', label: '全部', count: chats.length },
    { id: 'enabled', label: '已开启', count: enabledCount },
    { id: 'group', label: '群聊', count: groupCount },
    { id: 'private', label: '私聊', count: privateCount },
  ]

  return (
    <div className='space-y-6'>
      <PageHeader
        title='拟人模式'
        desc='开关实时生效（读取 runtime/humanlike/scopes.txt）：开启后启用短句（保留逗号、短句末尾不加句号）、口癖防重、成员风格轻量点缀与主动发言；关闭的群/私聊自动切回清爽分组分条标准助手排版'
        actions={
          <>
            <Badge variant='secondary' className='font-mono'>已开启 {enabledCount} / {chats.length}</Badge>
            <Button variant='outline' size='sm' onClick={() => openEditor('拟人模式默认人设', 'qq/humanlike_persona/_default.md', '')}>
              <SlidersHorizontal className='mr-1.5 size-3.5' />拟人默认人设
            </Button>
          </>
        }
      />

      <div className='flex flex-wrap items-center justify-between gap-3'>
        <div className='inline-flex rounded-lg bg-muted p-1'>
          {filters.map((f) => (
            <button key={f.id} type='button' onClick={() => setFilter(f.id)}
              className={cn('rounded-md px-3 py-1.5 text-xs font-medium transition-colors',
                filter === f.id ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground hover:text-foreground')}>
              {f.label} <span className='ml-1 font-mono text-[11px] opacity-70'>{f.count}</span>
            </button>
          ))}
        </div>
        <div className='relative w-full sm:w-64'>
          <Search className='pointer-events-none absolute top-2.5 left-2.5 size-3.5 text-muted-foreground' />
          <Input value={q} onChange={(e) => setQ(e.target.value)} placeholder='搜索群名、昵称或 QQ 号…' className='h-9 pl-8 text-xs' />
        </div>
      </div>

      <div className='grid gap-4 md:grid-cols-2'>
        {visible.map((c) => {
          const on = scopes.has(c.scope)
          const pro = proactiveMap[c.scope]
          return (
            <Card key={c.scope} className={cn('transition-all', on && 'border-primary ring-1 ring-primary')}>
              <CardHeader className='flex flex-row items-start justify-between gap-3 pb-3'>
                <div className='flex items-center gap-3 min-w-0'>
                  <QQAvatar id={c.chat_id} name={c.name} group={c.kind === 'group'} className='size-10' />
                  <div className='min-w-0'>
                    <div className='flex items-center gap-2'>
                      <CardTitle className='truncate text-base'>{c.name}</CardTitle>
                      <Badge variant='outline' className='shrink-0 text-[10px] font-normal'>{c.kind === 'private' ? '私聊' : 'QQ 群'}</Badge>
                    </div>
                    <CardDescription className='mt-0.5 truncate font-mono text-xs'>{c.scope}</CardDescription>
                  </div>
                </div>
                <Switch checked={on} disabled={busyScope === c.scope} onCheckedChange={(v) => onToggle(c, v)} />
              </CardHeader>
              <CardContent className='pt-0'>
                <div className='flex items-center justify-between gap-2 border-t pt-3 text-xs'>
                  <span className='text-muted-foreground'>
                    {on ? (pro ? `今日主动发言配额 ${pro.limit || 20} 条` : '已开启 · 真人短句与口癖防重') : '未开启（保持标准助手模式）'}
                  </span>
                  <Button variant='ghost' size='sm' className='h-7 px-2 text-xs'
                    onClick={() => openEditor(`${c.name} · 拟人档案`, c.memPath, `# 拟人档案\n\n## 我手写（模型不覆盖）\n\n`)}>
                    <FileText className='mr-1 size-3.5' />拟人档案
                  </Button>
                </div>
              </CardContent>
            </Card>
          )
        })}
      </div>
      {!visible.length && <Card><CardContent><Empty>没有匹配的会话</Empty></CardContent></Card>}

      <Sheet open={!!editor} onOpenChange={(o) => { if (!o) setEditor(null) }}>
        <SheetContent className='w-full sm:max-w-xl'>
          <SheetHeader>
            <SheetTitle>{editor?.title}</SheetTitle>
            <SheetDescription className='font-mono text-xs'>{editor?.path}</SheetDescription>
          </SheetHeader>
          <div className='mt-4 flex flex-1 flex-col gap-3 overflow-hidden px-4 pb-6'>
            {editor?.loading ? <Empty>读取文件中…</Empty> : (
              <Tabs defaultValue='edit' className='flex flex-1 flex-col overflow-hidden'>
                <div className='flex items-center justify-between gap-2 pb-2'>
                  <TabsList>
                    <TabsTrigger value='edit'>源码编辑</TabsTrigger>
                    <TabsTrigger value='preview'>排版预览</TabsTrigger>
                  </TabsList>
                  <Button size='sm' disabled={editor?.saving} onClick={saveEditor}>
                    <Save className='mr-1.5 size-3.5' />{editor?.saving ? '保存中…' : '保存'}
                  </Button>
                </div>
                <TabsContent value='edit' className='flex-1'>
                  <Textarea value={editor?.content || ''} onChange={(e) => setEditor((ed) => ed ? { ...ed, content: e.target.value } : ed)}
                    className='h-[calc(100svh-14rem)] min-h-[360px] font-mono text-xs leading-relaxed' />
                </TabsContent>
                <TabsContent value='preview' className='flex-1 overflow-y-auto rounded-md border bg-muted/20 p-4'>
                  <SimpleMarkdown text={editor?.content || ''} />
                </TabsContent>
              </Tabs>
            )}
          </div>
        </SheetContent>
      </Sheet>
    </div>
  )
}

/* ── 7. 插件开关 ── */
type PluginItemDef = {
  key: string
  group: 'expr' | 'guard'
  title: string
  desc: string
  defaultFalse?: boolean
  icon: any
}

const PLUGIN_ITEMS: PluginItemDef[] = [
  { key: 'motif_dedupe', group: 'expr', title: '口癖去重检测（最近 8 条）', desc: '自动提醒模型避开最近用过的高频口癖词，并限制成员风格仅做轻量点缀防刷屏', icon: Sparkles },
  { key: 'opener_suppress', group: 'expr', title: '开头语气词抑制（最近 4 条）', desc: '防止连续多轮都用“哈哈/嗯/哦”起手', icon: Zap },
  { key: 'short_reply_bias', group: 'expr', title: '拟人/标准双轨排版注入', desc: '已开拟人模式实时保持口语短句；未开拟人的群/私聊自动切回先破题后分组分条标准助手排版', icon: FileText },
  { key: 'judge_low_route', group: 'expr', title: '裁判/前置判定走 Low 通道', desc: '主动插话判定、路由分类等轻量裁判请求统一走 low 通道，避免占用主模型高配额', icon: Zap },
  { key: 'chat_singleflight', group: 'expr', title: '同群并发防抢话排队', desc: '同一群聊短时间内连续收到多条提问时顺序排队并合并上下文，避免同时抢答重复插话', icon: MessageSquare },
  { key: 'memory_rag_enabled', group: 'expr', title: '本地记忆轻量 RAG 检索', desc: '复杂问答自动按当前群聊/提问人隔离召回自省笔记与群记忆，减少瞎编', icon: FileText },
  { key: 'pre_ack_enabled', group: 'expr', title: 'Flash 快口活人干活预告（保留不撤回）', desc: '触发耗时重活前由 Flash 现编 1 句贴合上下文的活人短预告先发进聊天（正片直接接续不重复）', icon: MessageSquare },
  { key: 'strict_owner_auth', group: 'guard', title: '主人 QQ 号硬鉴权', desc: '严格校验真实发送者 QQ 号，主人白名单直接放行免确认，仅锁定核心系统/小号私信与外发写操作', icon: Shield },
  { key: 'guardrails_enabled', group: 'guard', title: '输入隔离、脱敏与全群人设护栏', desc: '外部内容防注入、敏感凭证自动脱敏，并保护全群人设不被乱改（群友个人风格完全开放给本人）', icon: Shield },
  { key: 'upstream_error_mask', group: 'guard', title: '上游报错防泄漏', desc: '遇到策略或超时异常时替换为自然口语，不吐英文原文', icon: Shield },
]

const DISABLED_LEGACY_PLUGINS = {
  casual_punct_tune: false,
  casual_low_route: false,
  casual_light_tools: false,
  allow_admin_tools: false,
}

export function PluginsPage() {
  const [cfg, setCfg] = useState<Record<string, any>>({})
  const [stats, setStats] = useState<Record<string, number>>({})
  const [traces, setTraces] = useState<any[]>([])
  const [activeModel, setActiveModel] = useState('')
  const [loaded, setLoaded] = useState(false)
  const [busyKey, setBusyKey] = useState('')

  const loadData = () => {
    fmGet('/api/v2/plugins').then((r) => {
      const p = r?.plugins || {}
      const init: Record<string, any> = {}
      PLUGIN_ITEMS.forEach((it) => { init[it.key] = it.defaultFalse ? !!p[it.key] : p[it.key] !== false })
      setCfg(init)
      setStats(r?.stats || {})
      setTraces(Array.isArray(r?.traces) ? r.traces : [])
      setActiveModel(r?.active_model || '')
      setLoaded(true)
    }).catch(() => setLoaded(true))
  }

  useEffect(() => {
    loadData()
  }, [])

  const applyConfig = async (next: Record<string, any>, label: string, key = 'preset') => {
    const prev = cfg
    setCfg(next)
    setBusyKey(key)
    try {
      await fmPost('/api/v2/plugins', { ...DISABLED_LEGACY_PLUGINS, ...next })
      toast.success(label)
    } catch (e: any) {
      setCfg(prev)
      toast.error('保存失败：' + e.message)
    } finally {
      setBusyKey('')
    }
  }

  const preset = (mode: 'eco' | 'all') => {
    const next: Record<string, any> = {}
    PLUGIN_ITEMS.forEach((it) => {
      next[it.key] = mode === 'all' ? !it.defaultFalse : (it.group === 'guard' || it.key === 'chat_singleflight' || it.key === 'judge_low_route')
    })
    applyConfig(next, mode === 'all' ? '已切换至全功能增强（热生效）' : '已切换至精简省流（热生效）')
  }

  if (!loaded) return <PageSkeleton variant='cards' />

  const enabledCount = PLUGIN_ITEMS.filter((it) => !!cfg[it.key]).length
  const statKeyMap: Record<string, string> = {
    judge_low_route: 'judge_low_routed',
    chat_singleflight: 'chat_serialized',
    memory_rag_enabled: 'rag_hits',
    pre_ack_enabled: 'pre_ack_sent',
    strict_owner_auth: 'admin_blocked',
    guardrails_enabled: 'guardrail_redacted',
  }
  const statLabelMap: Record<string, string> = {
    judge_low_route: '裁判 Low 已命中',
    chat_singleflight: '并发排队已拦截',
    memory_rag_enabled: '记忆 RAG 已召回',
    pre_ack_enabled: '活人预告已发送',
    strict_owner_auth: '越权请求已拦截',
    guardrails_enabled: '敏感词已脱敏',
  }
  const groups: { id: 'expr' | 'guard'; title: string; badge: string }[] = [
    { id: 'expr', title: '口语表达与智能调度', badge: `${PLUGIN_ITEMS.filter((x) => x.group === 'expr').length} 项` },
    { id: 'guard', title: '安全与护栏防线', badge: `${PLUGIN_ITEMS.filter((x) => x.group === 'guard').length} 项` },
  ]

  return (
    <div className='space-y-8'>
      <PageHeader
        title='插件开关'
        desc={`热加载即时生效（≤1 秒）· 生效通道：Antigravity 订阅桥接（${activeModel || '在线'}）`}
        actions={
          <>
            <Badge variant='secondary' className='font-mono'>已开启 {enabledCount} / {PLUGIN_ITEMS.length}</Badge>
            <Button variant='outline' size='sm' disabled={!!busyKey} onClick={() => preset('eco')}>极简省流</Button>
            <Button size='sm' disabled={!!busyKey} onClick={() => preset('all')}>全功能增强</Button>
          </>
        }
      />

      {groups.map((grp) => (
        <section key={grp.id} className='space-y-3'>
          <div className='flex items-center justify-between border-b pb-2'>
            <div className='flex items-center gap-2'>
              <h2 className='text-base font-semibold'>{grp.title}</h2>
              <Badge variant='outline' className='text-[11px]'>{grp.badge}</Badge>
            </div>
          </div>
          <div className={cn('grid gap-4', grp.id === 'guard' ? 'md:grid-cols-3' : 'md:grid-cols-2')}>
            {PLUGIN_ITEMS.filter((it) => it.group === grp.id).map((it) => {
              const on = !!cfg[it.key]
              const Icon = it.icon
              return (
                <Card key={it.key}
                  className={cn('fm-card-elevated relative overflow-hidden',
                    on ? 'border-primary/45 bg-primary/[0.02]' : 'opacity-85 hover:opacity-100')}>
                  {on && <span className='absolute inset-y-3 left-0 w-0.5 rounded-r bg-primary' />}
                  <CardHeader className='flex flex-row items-start justify-between gap-3 pb-3'>
                    <div className='flex items-start gap-3 min-w-0'>
                      <div className={cn('mt-0.5 flex size-9 shrink-0 items-center justify-center rounded-xl border transition-colors',
                        on ? 'bg-primary/12 text-primary border-primary/25' : 'bg-muted text-muted-foreground')}>
                        <Icon className='size-4' />
                      </div>
                      <div className='min-w-0'>
                        <CardTitle className='text-base'>{it.title}</CardTitle>
                        <CardDescription className='mt-1 text-xs leading-relaxed'>{it.desc}</CardDescription>
                      </div>
                    </div>
                    <Switch checked={on} disabled={busyKey === it.key}
                      onCheckedChange={(v) => applyConfig({ ...cfg, [it.key]: v }, `${it.title}已${v ? '开启' : '关闭'}`, it.key)} />
                  </CardHeader>
                  <CardContent className='pt-0'>
                    <div className='flex flex-wrap items-center justify-between gap-2 border-t pt-3 text-xs text-muted-foreground'>
                      <span>{statLabelMap[it.key] || '本次运行已触发'} <b className='font-mono text-foreground'>{stats[statKeyMap[it.key] || it.key] || 0}</b> 次</span>
                    </div>
                  </CardContent>
                </Card>
              )
            })}
          </div>
        </section>
      ))}

      <section className='space-y-3'>
        <div className='flex items-center justify-between border-b pb-2'>
          <div className='flex items-center gap-2'>
            <h2 className='text-base font-semibold'>近期路由与安全 Trace</h2>
            <Badge variant='outline' className='font-mono text-[11px]'>{traces.length} 条</Badge>
          </div>
          <Button variant='outline' size='sm' onClick={loadData}>刷新记录</Button>
        </div>
        {traces.length === 0 ? (
          <div className='rounded-lg border border-dashed p-4 text-center text-xs text-muted-foreground'>暂无调用记录</div>
        ) : (
          <div className='overflow-x-auto rounded-lg border'>
            <table className='w-full text-left text-xs'>
              <thead className='border-b bg-muted/40 text-muted-foreground'>
                <tr>
                  <th className='px-3 py-2 font-medium'>时间</th>
                  <th className='px-3 py-2 font-medium'>发送者</th>
                  <th className='px-3 py-2 font-medium'>路由模型</th>
                  <th className='px-3 py-2 font-medium'>耗时</th>
                  <th className='px-3 py-2 font-medium'>状态 / 工具</th>
                </tr>
              </thead>
              <tbody className='divide-y'>
                {traces.map((tr, idx) => (
                  <tr key={idx} className='hover:bg-muted/20'>
                    <td className='px-3 py-2 font-mono text-[11px] text-muted-foreground'>
                      {tr.ts ? new Date(Number(tr.ts) * 1000).toLocaleTimeString('zh-CN', { hour12: false }) : '-'}
                    </td>
                    <td className='px-3 py-2 font-mono text-[11px]'>
                      {tr.sender_id || '-'} {tr.is_owner ? <Badge variant='secondary' className='ml-1 text-[10px]'>主人</Badge> : null}
                    </td>
                    <td className='px-3 py-2 font-mono text-[11px]'>
                      {tr.route_model || '-'} {tr.flash ? <Badge variant='outline' className='ml-1 text-[10px]'>Flash</Badge> : null}
                    </td>
                    <td className='px-3 py-2 font-mono text-[11px]'>{tr.ms ? `${tr.ms}ms` : '-'}</td>
                    <td className='px-3 py-2 text-[11px]'>
                      {tr.error ? <span className='inline-flex items-center gap-1.5 text-destructive'><span className='size-1.5 rounded-full bg-destructive' />异常: {String(tr.error).slice(0, 40)}</span>
                        : tr.blocked_tool ? <span className='inline-flex items-center gap-1.5 text-amber-600 dark:text-amber-400'><span className='size-1.5 rounded-full bg-amber-500' />已拦截越权: {tr.blocked_tool}</span>
                        : tr.tool ? <span className='inline-flex items-center gap-1.5 font-medium text-primary'><span className='size-1.5 rounded-full bg-primary' />工具: {tr.tool}</span>
                        : <span className='inline-flex items-center gap-1.5 text-muted-foreground'><span className='size-1.5 rounded-full bg-emerald-500' />正常回复（{tr.reply_len || 0} 字）</span>}
                    </td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        )}
      </section>
    </div>
  )
}

/* ── 8. 人设与记忆 ── */
type MemCat = 'core' | 'group' | 'member' | 'system'
type MemFileItem = {
  path: string
  name: string
  cat: MemCat
  title: string
  tag: string
  avatarId?: string
  avatarGroup?: boolean
  size?: number
  mtime_text?: string
  order: number
}

function fmtBytes(n?: number) {
  if (!n) return ''
  return n < 1024 ? `${n} B` : `${(n / 1024).toFixed(1)} KB`
}

const CORE_META: Record<string, { title: string; tag: string; order: number }> = {
  'qq/humanlike_persona/_default.md': { title: '拟人模式默认人设', tag: '核心', order: 1 },
  'self/working.md': { title: '工作备忘录（硬规则）', tag: '必读', order: 2 },
  'self/cross_group_slang.md': { title: '跨群黑话与熟人梗词典', tag: '黑话', order: 3 },
  'qq/group_persona/_default.md': { title: '群聊默认人设', tag: '人设', order: 4 },
  'qq/private_persona/_default.md': { title: '私聊默认人设', tag: '人设', order: 5 },
}

const SYS_TITLES: Record<string, { title: string; tag: string; order: number }> = {
  'self/index.md': { title: '每日自省索引', tag: '自省', order: 1 },
  'self/metrics.md': { title: '行为记分卡（7日）', tag: '指标', order: 2 },
  'self/recurring.md': { title: '近期重复问题', tag: '告警', order: 3 },
  'self/sleep-log.md': { title: '记忆整理日志', tag: 'Sleep', order: 4 },
  'self/reminders.md': { title: '到期提醒清单', tag: '提醒', order: 5 },
  'self/metrics.json': { title: '记分卡原始数据', tag: 'JSON', order: 6 },
}

function classifyMemFile(
  raw: any,
  groupMap: Record<string, string>,
  memberMap: Record<string, string>,
): MemFileItem | null {
  const path = typeof raw === 'string' ? raw : String(raw?.path || '')
  const name = (typeof raw === 'string' ? path.split('/').pop() : raw?.name) || path
  if (!path || name.includes('.bak') || name.includes('.before-')) return null
  const size = typeof raw === 'object' ? raw?.size : undefined
  const mtime_text = typeof raw === 'object' ? raw?.mtime_text : undefined
  const base = name.replace(/\.[^.]+$/, '')

  if (CORE_META[path]) {
    const m = CORE_META[path]
    return { path, name, cat: 'core', title: m.title, tag: m.tag, size, mtime_text, order: m.order }
  }
  if (path.startsWith('qq/group_persona/')) {
    const gname = groupMap[base] || `群 ${base}`
    return { path, name, cat: 'core', title: `${gname} · 专属人设`, tag: '群人设', avatarId: base, avatarGroup: true, size, mtime_text, order: 10 }
  }
  if (path.startsWith('qq/private_persona/')) {
    const uname = memberMap[base] || `QQ ${base}`
    return { path, name, cat: 'core', title: `${uname} · 私聊人设`, tag: '私聊', avatarId: base, size, mtime_text, order: 11 }
  }
  if (path.startsWith('qq/humanlike_persona/')) {
    return { path, name, cat: 'core', title: `拟人设 · ${base}`, tag: '拟人', size, mtime_text, order: 12 }
  }

  if (path.startsWith('qq/humanlike/')) {
    const isPriv = base.startsWith('private-')
    const id = base.replace(/^(group-|private-)/, '')
    const title = isPriv ? (memberMap[id] || `私聊 ${id}`) : (groupMap[id] || `群 ${id}`)
    return { path, name, cat: 'group', title, tag: isPriv ? '私聊拟人' : '拟人档案', avatarId: id, avatarGroup: !isPriv, size, mtime_text, order: isPriv ? 2 : 1 }
  }
  if (path.startsWith('qq/chat/')) {
    const title = groupMap[base] || memberMap[base] || `会话 ${base}`
    const isGroup = !!groupMap[base]
    return { path, name, cat: 'group', title, tag: '群知识', avatarId: base, avatarGroup: isGroup, size, mtime_text, order: 3 }
  }
  if (path.startsWith('qq/humanlike_archive/')) {
    const id = base.replace(/^(group-|private-)/, '')
    return { path, name, cat: 'group', title: `${groupMap[id] || id}（归档）`, tag: '历史归档', avatarId: id, avatarGroup: true, size, mtime_text, order: 4 }
  }

  if (path === 'qq/sender_profiles.json') {
    return { path, name, cat: 'member', title: '全量跨群熟人档案（自动蒸馏）', tag: '跨群汇总', size, mtime_text, order: 0 }
  }
  if (path.startsWith('qq/sender/')) {
    return { path, name, cat: 'member', title: memberMap[base] || `QQ ${base}`, tag: '个人记忆', avatarId: base, size, mtime_text, order: 1 }
  }
  if (path.startsWith('qq/member_style/')) {
    return { path, name, cat: 'member', title: memberMap[base] || `QQ ${base}`, tag: '回复风格', avatarId: base, size, mtime_text, order: 2 }
  }

  if (SYS_TITLES[path]) {
    const m = SYS_TITLES[path]
    return { path, name, cat: 'system', title: m.title, tag: m.tag, size, mtime_text, order: m.order }
  }
  if (path.startsWith('self/notes/')) {
    const title = base.startsWith('_') ? base.slice(1) : `${base} 自省`
    return { path, name, cat: 'system', title, tag: '每日归档', size, mtime_text, order: 50 }
  }
  return { path, name, cat: 'system', title: path, tag: '其他', size, mtime_text, order: 99 }
}

function renderInlineMd(text: string) {
  const parts = text.split(/(\*\*[^*]+\*\*|`[^`]+`)/g)
  return parts.map((p, i) => {
    if (p.startsWith('**') && p.endsWith('**')) return <strong key={i} className='font-semibold text-foreground'>{p.slice(2, -2)}</strong>
    if (p.startsWith('`') && p.endsWith('`')) return <code key={i} className='rounded bg-muted px-1 py-0.5 font-mono text-xs'>{p.slice(1, -1)}</code>
    return <span key={i}>{p}</span>
  })
}

function SimpleMarkdown({ text }: { text: string }) {
  if (!text.trim()) return <Empty>空白文件</Empty>
  const lines = text.split(/\r?\n/)
  const nodes: any[] = []
  let inCode = false
  let codeBuf: string[] = []

  lines.forEach((line, idx) => {
    if (line.trim().startsWith('```')) {
      if (inCode) {
        nodes.push(<pre key={idx} className='my-2 overflow-x-auto rounded-md border bg-muted p-3 font-mono text-xs leading-relaxed'>{codeBuf.join('\n')}</pre>)
        codeBuf = []
        inCode = false
      } else {
        inCode = true
      }
      return
    }
    if (inCode) { codeBuf.push(line); return }
    const t = line.trim()
    if (!t) { nodes.push(<div key={idx} className='h-2' />); return }
    if (t === '---' || t === '***') { nodes.push(<hr key={idx} className='my-3 border-border' />); return }
    if (t.startsWith('### ')) { nodes.push(<h3 key={idx} className='mt-4 mb-1.5 text-sm font-semibold'>{renderInlineMd(t.slice(4))}</h3>); return }
    if (t.startsWith('## ')) { nodes.push(<h2 key={idx} className='mt-5 mb-2 border-b pb-1 text-base font-semibold'>{renderInlineMd(t.slice(3))}</h2>); return }
    if (t.startsWith('# ')) { nodes.push(<h1 key={idx} className='mb-3 text-lg font-bold'>{renderInlineMd(t.slice(2))}</h1>); return }
    if (t.startsWith('> ')) { nodes.push(<blockquote key={idx} className='my-1.5 border-l-2 border-primary/50 pl-3 text-xs text-muted-foreground'>{renderInlineMd(t.slice(2))}</blockquote>); return }
    if (/^[-*]\s+/.test(t)) { nodes.push(<div key={idx} className='flex gap-2 pl-2 text-sm leading-6'><span className='text-muted-foreground'>•</span><span>{renderInlineMd(t.replace(/^[-*]\s+/, ''))}</span></div>); return }
    if (/^\d+\.\s+/.test(t)) {
      const m = t.match(/^(\d+\.)\s+(.*)$/)
      if (m) { nodes.push(<div key={idx} className='flex gap-2 pl-2 text-sm leading-6'><span className='font-mono text-xs text-muted-foreground pt-0.5'>{m[1]}</span><span>{renderInlineMd(m[2])}</span></div>); return }
    }
    nodes.push(<p key={idx} className='text-sm leading-6'>{renderInlineMd(line)}</p>)
  })

  if (inCode && codeBuf.length) {
    nodes.push(<pre key='end' className='my-2 overflow-x-auto rounded-md border bg-muted p-3 font-mono text-xs leading-relaxed'>{codeBuf.join('\n')}</pre>)
  }
  return <div className='space-y-0.5'>{nodes}</div>
}

export function MemoryPage() {
  const [files, setFiles] = useState<MemFileItem[]>([])
  const [cat, setCat] = useState<MemCat>('core')
  const [q, setQ] = useState('')
  const [path, setPath] = useState('')
  const [content, setContent] = useState('')

  const loadTree = useCallback(async () => {
    const [treeRes, grpRes, memRes] = await Promise.all([
      fmGet('/api/v2/memory/tree').catch(() => ({ entries: [] })),
      fmGet('/api/v2/groups').catch(() => ({ items: [] })),
      fmGet('/api/v2/members/all').catch(() => ({ members: [] })),
    ])
    const groupMap: Record<string, string> = {}
    ;(grpRes.items || grpRes.groups || []).forEach((g: any) => {
      if (g.group_id != null) groupMap[String(g.group_id)] = g.name || String(g.group_id)
    })
    const memberMap: Record<string, string> = {}
    ;(memRes.members || memRes.items || []).forEach((m: any) => {
      const uid = String(m.user_id || m.sender_id || '')
      if (uid) memberMap[uid] = (Array.isArray(m.aliases) && m.aliases[0]) || m.name || m.nickname || uid
    })

    const raw = Array.isArray(treeRes.entries)
      ? treeRes.entries.filter((e: any) => e.type === 'file')
      : (treeRes.files || treeRes.items || [])
    const list = raw
      .map((f: any) => classifyMemFile(f, groupMap, memberMap))
      .filter((x: MemFileItem | null): x is MemFileItem => !!x)
      .sort((a: MemFileItem, b: MemFileItem) => {
        if (a.order !== b.order) return a.order - b.order
        if (a.path.startsWith('self/notes/') && b.path.startsWith('self/notes/')) return b.path.localeCompare(a.path)
        return a.title.localeCompare(b.title, 'zh-Hans-CN')
      })

    setFiles(list)
    setPath((p) => {
      if (p && list.some((f: any) => f.path === p)) return p
      const preferred = list.find((f: any) => f.path === 'qq/humanlike_persona/_default.md') || list.find((f: any) => f.cat === 'core') || list[0]
      return preferred ? preferred.path : ''
    })
  }, [])
  useEffect(() => { loadTree() }, [loadTree])

  useEffect(() => {
    if (!path) { setContent(''); return }
    fmGet('/api/v2/memory/file?path=' + encodeURIComponent(path)).then((r) => setContent(r.content || '')).catch(() => {})
  }, [path])

  const counts: Record<MemCat, number> = {
    core: files.filter((f) => f.cat === 'core').length,
    group: files.filter((f) => f.cat === 'group').length,
    member: files.filter((f) => f.cat === 'member').length,
    system: files.filter((f) => f.cat === 'system').length,
  }

  const visibleFiles = files.filter((f) => {
    if (f.cat !== cat) return false
    if (!q.trim()) return true
    const kw = q.toLowerCase()
    return f.title.toLowerCase().includes(kw) || f.path.toLowerCase().includes(kw) || (f.avatarId || '').includes(kw)
  })
  const curFile = files.find((f) => f.path === path)

  const save = async () => {
    if (!path) return
    try { await fmPost('/api/v2/memory/file', { path, content }); toast.success('已保存 ' + (curFile?.title || path)) }
    catch (e: any) { toast.error('保存失败：' + e.message) }
  }

  const createFile = async () => {
    const p = window.prompt('输入新文件路径（例如 qq/humanlike/note.md）：')
    if (!p?.trim()) return
    try { await fmPost('/api/v2/memory/file', { path: p.trim(), content: `# ${p.trim()}\n\n` }); toast.success('已创建'); await loadTree(); setPath(p.trim()) }
    catch (e: any) { toast.error('创建失败：' + e.message) }
  }

  const delFile = async () => {
    if (!path || !(await confirmAsk('确认删除记忆文件？', `${curFile?.title || path}（${path}）`, true))) return
    try { await fmPost('/api/v2/memory/delete', { path }); toast.success('已删除'); setPath(''); await loadTree() }
    catch (e: any) { toast.error('删除失败：' + e.message) }
  }

  const sleep = async () => {
    try { const r = await fmPost('/api/v2/memory/sleep', {}); toast.success(`整理完成：${r.cleaned_files || 0} 个文件，节省 ${r.lines_saved || 0} 行`) }
    catch (e: any) { toast.error('整理失败：' + e.message) }
  }

  const cats: { id: MemCat; label: string }[] = [
    { id: 'core', label: '核心人设' },
    { id: 'group', label: '群记忆' },
    { id: 'member', label: '群友记忆' },
    { id: 'system', label: '系统自省' },
  ]

  return (
    <div className='space-y-6'>
      <PageHeader title='人设与记忆' desc='按核心人设、群聊与群友分组管理，自动隐藏旧备份'
        actions={
          <>
            <Button variant='outline' size='sm' onClick={sleep}><Sparkles className='mr-1.5 size-3.5' />记忆整理</Button>
            <Button variant='outline' size='sm' onClick={createFile}><Plus className='mr-1.5 size-3.5' />新建文件</Button>
            <Button size='sm' onClick={save}><Save className='mr-1.5 size-3.5' />保存</Button>
          </>
        } />
      <div className='grid gap-4 lg:grid-cols-[320px_1fr]'>
        <Card className='flex min-w-0 flex-col overflow-hidden p-2'>
          <div className='space-y-2 border-b p-2'>
            <div className='grid grid-cols-2 gap-1 rounded-lg bg-muted p-1'>
              {cats.map((c) => (
                <button key={c.id} type='button' onClick={() => setCat(c.id)}
                  className={cn('flex items-center justify-between rounded-md px-2.5 py-1.5 text-xs font-medium transition-colors',
                    cat === c.id ? 'bg-background text-foreground shadow-xs' : 'text-muted-foreground hover:text-foreground')}>
                  <span>{c.label}</span>
                  <span className='font-mono text-[11px] opacity-70'>{counts[c.id]}</span>
                </button>
              ))}
            </div>
            <div className='relative'>
              <Search className='pointer-events-none absolute top-2 left-2.5 size-3.5 text-muted-foreground' />
              <Input value={q} onChange={(e) => setQ(e.target.value)} placeholder='搜索群名、昵称或路径…' className='h-8 pl-8 text-xs' />
            </div>
          </div>
          <div className='h-[460px] overflow-y-auto overflow-x-hidden pt-1 pr-1'>
            <div className='space-y-1 p-1'>
              {visibleFiles.map((f) => {
                const active = f.path === path
                return (
                  <button key={f.path} type='button' onClick={() => setPath(f.path)}
                    className={cn('flex w-full min-w-0 max-w-full items-center gap-2.5 overflow-hidden rounded-lg px-2.5 py-2 text-left transition-colors',
                      active ? 'bg-primary text-primary-foreground' : 'hover:bg-muted')}>
                    {f.avatarId && <QQAvatar id={f.avatarId} name={f.title} group={f.avatarGroup} className='size-7 shrink-0' />}
                    <div className='min-w-0 flex-1'>
                      <div className='flex min-w-0 items-center justify-between gap-1.5'>
                        <span className='min-w-0 flex-1 truncate text-xs font-medium'>{f.title}</span>
                        <span className={cn('shrink-0 rounded px-1.5 py-0.5 text-[10px]',
                          active ? 'bg-primary-foreground/20 text-primary-foreground' : 'bg-muted text-muted-foreground')}>{f.tag}</span>
                      </div>
                      <div className={cn('mt-0.5 flex min-w-0 items-center justify-between gap-2 font-mono text-[10px]',
                        active ? 'text-primary-foreground/75' : 'text-muted-foreground')}>
                        <span className='min-w-0 flex-1 truncate'>{f.path}</span>
                        <span className='shrink-0'>{fmtBytes(f.size)}</span>
                      </div>
                    </div>
                  </button>
                )
              })}
              {!visibleFiles.length && <Empty>该分组暂无匹配文件</Empty>}
            </div>
          </div>
        </Card>
        <Card>
          <CardHeader className='flex flex-row items-center justify-between pb-3'>
            <div className='min-w-0'>
              <CardTitle className='truncate text-base'>{curFile?.title || path || '未选择文件'}</CardTitle>
              {path && <CardDescription className='mt-0.5 truncate font-mono text-xs'>{path}</CardDescription>}
            </div>
            {path && <Button variant='destructive' size='sm' onClick={delFile}><Trash2 className='mr-1 size-3.5' />删除</Button>}
          </CardHeader>
          <CardContent>
            <Tabs defaultValue='edit'>
              <TabsList className='mb-3'>
                <TabsTrigger value='edit'>源码编辑</TabsTrigger>
                <TabsTrigger value='preview'>排版预览</TabsTrigger>
              </TabsList>
              <TabsContent value='edit'>
                <Textarea value={content} onChange={(e) => setContent(e.target.value)} className='min-h-[430px] font-mono text-xs leading-relaxed' />
              </TabsContent>
              <TabsContent value='preview'>
                <div className='max-h-[460px] min-h-[430px] overflow-y-auto rounded-md border bg-muted/20 p-4'>
                  <SimpleMarkdown text={content} />
                </div>
              </TabsContent>
            </Tabs>
          </CardContent>
        </Card>
      </div>
    </div>
  )
}
