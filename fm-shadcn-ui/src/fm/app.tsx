import { Component, useCallback, useEffect, useRef, useState, type ErrorInfo, type ReactNode } from 'react'
import { Toaster } from 'sonner'
import {
  Activity, BookOpen, Brain, Compass, Cpu, FileText, Globe, History, Inbox, LayoutDashboard, LogOut,
  MessagesSquare, Moon, PanelLeftClose, PanelLeftOpen, Puzzle, QrCode, Search, Settings, ShieldCheck, Sparkles,
  Sun, Trophy, Tv, UserRound, Users, Video,
} from 'lucide-react'
import { Avatar, AvatarFallback, AvatarImage } from '@/components/ui/avatar'
import { Button } from '@/components/ui/button'
import {
  AlertDialog, AlertDialogAction, AlertDialogCancel, AlertDialogContent,
  AlertDialogDescription, AlertDialogFooter, AlertDialogHeader, AlertDialogTitle,
} from '@/components/ui/alert-dialog'
import {
  CommandDialog, CommandEmpty, CommandGroup, CommandInput, CommandItem, CommandList,
} from '@/components/ui/command'
import { cn } from '@/lib/utils'
import { fmGet, qqAvatarUrl } from '@/lib/fm-api'
import { PAGES } from './pages'

class PageErrorBoundary extends Component<
  { resetKey: string; onBack: () => void; children: ReactNode },
  { error: Error | null }
> {
  state: { error: Error | null } = { error: null }
  static getDerivedStateFromError(error: Error) { return { error } }
  componentDidCatch(error: Error, info: ErrorInfo) {
    console.error('[FM Studio] render error:', error, info.componentStack)
  }
  componentDidUpdate(prevProps: { resetKey: string }) {
    if (prevProps.resetKey !== this.props.resetKey && this.state.error) {
      this.setState({ error: null })
    }
  }
  render() {
    if (!this.state.error) return this.props.children
    return (
      <div className='mx-auto max-w-lg rounded-xl border border-destructive/30 bg-card p-6 text-sm shadow-xs'>
        <div className='font-semibold text-destructive'>当前页面渲染异常</div>
        <div className='mt-2 break-all rounded-md bg-muted px-3 py-2 font-mono text-xs text-muted-foreground'>
          {this.state.error.message || '未知前端异常'}
        </div>
        <div className='mt-4 flex gap-2'>
          <Button size='sm' onClick={() => window.location.reload()}>刷新页面</Button>
          <Button size='sm' variant='outline' onClick={() => { this.setState({ error: null }); this.props.onBack() }}>
            回到概览
          </Button>
        </div>
      </div>
    )
  }
}

/* ── 导航定义（12 项围绕 FM Bot 精简结构） ── */
export type NavItem = { key: string; title: string; icon: any }
export const NAV: { label: string; items: NavItem[] }[] = [
  { label: '工作台', items: [
    { key: 'overview', title: '概览', icon: LayoutDashboard },
    { key: 'chat', title: '实时聊天', icon: MessagesSquare },
    { key: 'history', title: '历史消息', icon: History },
    { key: 'report', title: '群日报', icon: FileText },
  ] },
  { label: 'Agent 大脑', items: [
    { key: 'skills', title: '技能与盯梢', icon: Sparkles },
    { key: 'models', title: '模型与额度', icon: Cpu },
    { key: 'brain', title: '拟人与记忆', icon: Brain },
  ] },
  { label: '群组与拓展', items: [
    { key: 'groups_hub', title: '群与群友', icon: Users },
    { key: 'typing_hub', title: '文库与跟打', icon: Trophy },
    { key: 'explore', title: '冲浪与足迹', icon: Compass },
  ] },
  { label: '通道与运维', items: [
    { key: 'channels', title: '通道与开关', icon: QrCode },
    { key: 'sys_ops', title: '系统与运维', icon: Settings },
  ] },
]
const ALL_ITEMS = NAV.flatMap((g) => g.items)

const NAV_ALIAS: Record<string, string> = {
  fmbot: 'skills',
  humanlike: 'brain',
  memory: 'brain',
  groups: 'groups_hub',
  members: 'groups_hub',
  library: 'typing_hub',
  typing: 'typing_hub',
  bili: 'explore',
  douyin: 'explore',
  world: 'explore',
  qq: 'channels',
  plugins: 'channels',
  ops: 'sys_ops',
  proxy: 'sys_ops',
  config: 'sys_ops',
  security: 'sys_ops',
}

const SUB_TITLE: Record<string, string> = {
  humanlike: '拟人模式',
  memory: '人设与记忆',
  groups: '群与房间',
  members: '群友档案',
  library: '文库与赛文',
  typing: '跟打与番茄',
  bili: 'B站冲浪',
  douyin: '抖音连接',
  world: '世界足迹',
  qq: 'QQ 连接',
  plugins: '策略开关',
  ops: '日志与运维',
  proxy: '代理节点',
  config: '配置中心',
  security: '安全与定时',
}

const CMD_SUB_ITEMS: NavItem[] = [
  { key: 'humanlike', title: '拟人模式', icon: Sparkles },
  { key: 'memory', title: '人设与记忆', icon: Brain },
  { key: 'groups', title: '群与房间', icon: Users },
  { key: 'members', title: '群友档案', icon: UserRound },
  { key: 'library', title: '文库与赛文', icon: BookOpen },
  { key: 'typing', title: '跟打与番茄', icon: Trophy },
  { key: 'bili', title: 'B站冲浪', icon: Tv },
  { key: 'douyin', title: '抖音连接', icon: Video },
  { key: 'world', title: '世界足迹', icon: Compass },
  { key: 'qq', title: 'QQ 连接', icon: QrCode },
  { key: 'plugins', title: '策略开关', icon: Puzzle },
  { key: 'ops', title: '日志与运维', icon: Activity },
  { key: 'proxy', title: '代理节点', icon: Globe },
  { key: 'config', title: '配置中心', icon: Settings },
  { key: 'security', title: '安全与定时', icon: ShieldCheck },
]

/* ── 全局确认框 ── */
type ConfirmReq = { title: string; desc?: string; danger?: boolean; resolve: (v: boolean) => void }
let pushConfirm: ((r: ConfirmReq) => void) | null = null
export function confirmAsk(title: string, desc?: string, danger?: boolean): Promise<boolean> {
  return new Promise((resolve) => {
    if (!pushConfirm) return resolve(window.confirm(title))
    pushConfirm({ title, desc, danger, resolve })
  })
}

/* ── 共享小组件 ── */
export function QQAvatar({ id, name, group, className }: { id?: any; name?: string; group?: boolean; className?: string }) {
  const url = qqAvatarUrl(id, group)
  const ch = String(name || id || '?').trim().slice(0, 1).toUpperCase()
  return (
    <Avatar className={cn('size-8 shrink-0', group ? 'rounded-lg' : 'rounded-full', className)}>
      {url ? <AvatarImage src={url} referrerPolicy='no-referrer' alt={ch} className='object-cover' /> : null}
      <AvatarFallback className='bg-primary/10 text-xs font-semibold text-primary'>{ch}</AvatarFallback>
    </Avatar>
  )
}

export function PageHeader({ title, desc, actions }: { title: string; desc?: ReactNode; actions?: ReactNode }) {
  return (
    <div className='fm-page-header mb-6 flex flex-wrap items-end justify-between gap-4 border-b border-border/60 pb-4'>
      <div className='min-w-0'>
        <h1 className='text-2xl font-bold tracking-tight text-foreground'>{title}</h1>
        {desc ? <p className='mt-1.5 text-sm text-muted-foreground'>{desc}</p> : null}
      </div>
      {actions ? <div className='flex flex-wrap items-center gap-2'>{actions}</div> : null}
    </div>
  )
}

export function PageSkeleton({ variant = 'cards' }: { variant?: 'overview' | 'cards' | 'chat' | 'table' }) {
  if (variant === 'overview') {
    return (
      <div className='space-y-6 animate-pulse'>
        <div className='h-24 rounded-2xl border bg-card/70' />
        <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-4'>
          {Array.from({ length: 4 }).map((_, i) => <div key={i} className='h-28 rounded-xl border bg-card/70' />)}
        </div>
        <div className='grid gap-4 lg:grid-cols-7'>
          <div className='h-72 rounded-xl border bg-card/70 lg:col-span-4' />
          <div className='h-72 rounded-xl border bg-card/70 lg:col-span-3' />
        </div>
      </div>
    )
  }
  if (variant === 'chat') {
    return (
      <div className='grid h-[calc(100vh-11rem)] gap-4 lg:grid-cols-12 animate-pulse'>
        <div className='rounded-xl border bg-card/70 lg:col-span-4' />
        <div className='rounded-xl border bg-card/70 lg:col-span-8' />
      </div>
    )
  }
  if (variant === 'table') {
    return (
      <div className='space-y-4 animate-pulse'>
        <div className='h-14 rounded-xl border bg-card/70' />
        <div className='h-80 rounded-xl border bg-card/70' />
      </div>
    )
  }
  return (
    <div className='space-y-4 animate-pulse'>
      <div className='grid gap-4 md:grid-cols-2 lg:grid-cols-3'>
        {Array.from({ length: 6 }).map((_, i) => <div key={i} className='h-36 rounded-xl border bg-card/70' />)}
      </div>
    </div>
  )
}

export function Empty({ children }: { children: ReactNode }) {
  return (
    <div className='flex flex-col items-center justify-center gap-2 rounded-xl border border-dashed border-border/70 bg-muted/15 py-10 text-center text-sm text-muted-foreground'>
      <div className='flex size-9 items-center justify-center rounded-full bg-muted/60 text-muted-foreground/80'>
        <Inbox className='size-4' />
      </div>
      <div>{children}</div>
    </div>
  )
}

/* ── hash 路由 ── */
function useHashRoute() {
  const read = () => {
    const k = (window.location.hash || '#/overview').replace(/^#\/?/, '').split(/[/?]/)[0]
    return PAGES[k] ? k : 'overview'
  }
  const [route, setRoute] = useState(read)
  useEffect(() => {
    const on = () => setRoute(read())
    window.addEventListener('hashchange', on)
    return () => window.removeEventListener('hashchange', on)
  }, [])
  return route
}
export const go = (key: string) => { window.location.hash = '#/' + key }

/* ── 主应用 ── */
export function FmApp() {
  const route = useHashRoute()
  const navKey = NAV_ALIAS[route] || route
  const [dark, setDark] = useState(() => localStorage.getItem('fm-v6-theme') === 'dark')
  const [collapsed, setCollapsed] = useState(() => localStorage.getItem('fm-v6-sidebar') === '1')
  const [online, setOnline] = useState(true)
  const [activeModel, setActiveModel] = useState('')
  const [cmdOpen, setCmdOpen] = useState(false)
  const [confirmReq, setConfirmReq] = useState<ConfirmReq | null>(null)
  const assetVer = useRef('')

  useEffect(() => { pushConfirm = setConfirmReq; return () => { pushConfirm = null } }, [])
  useEffect(() => {
    document.documentElement.classList.toggle('dark', dark)
    localStorage.setItem('fm-v6-theme', dark ? 'dark' : 'light')
  }, [dark])
  useEffect(() => {
    localStorage.setItem('fm-v6-sidebar', collapsed ? '1' : '0')
  }, [collapsed])

  const ping = useCallback(async () => {
    try {
      const h: any = await fmGet('/api/health', 6000)
      setOnline(true)
      if (h?.active_model) setActiveModel(String(h.active_model))
      const v = h?.asset_ver ? String(h.asset_ver) : ''
      if (v) {
        if (!assetVer.current) assetVer.current = v
        else if (assetVer.current !== v) window.location.reload()
      }
    } catch { setOnline(false) }
  }, [])
  useEffect(() => { ping(); const t = window.setInterval(ping, 15000); return () => window.clearInterval(t) }, [ping])

  useEffect(() => {
    const on = (e: KeyboardEvent) => {
      if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === 'k') { e.preventDefault(); setCmdOpen((o) => !o) }
    }
    window.addEventListener('keydown', on)
    return () => window.removeEventListener('keydown', on)
  }, [])

  const logout = async () => {
    if (!(await confirmAsk('退出登录？', '将清除当前后台登录态并返回登录页。'))) return
    await fetch('/api/auth/logout', { method: 'POST' }).catch(() => {})
    window.location.href = '/login'
  }

  const Page = PAGES[route] || PAGES.overview
  const current = ALL_ITEMS.find((i) => i.key === navKey)
  const currentGroup = NAV.find((g) => g.items.some((i) => i.key === navKey))
  const subTitle = SUB_TITLE[route]

  return (
    <div className='flex min-h-svh w-full bg-sidebar'>
      {/* 侧边栏 */}
      <aside className={cn('sticky top-0 hidden h-svh shrink-0 flex-col border-r border-sidebar-border/60 transition-[width] duration-200 md:flex', collapsed ? 'w-[68px]' : 'w-58')}>
        <div className={cn('flex h-14 items-center gap-2.5 border-b border-sidebar-border/50 px-3.5', collapsed && 'justify-center px-2')}>
          <div className='flex size-8 shrink-0 items-center justify-center rounded-xl bg-gradient-to-br from-primary via-indigo-500 to-violet-600 text-[11px] font-extrabold tracking-tight text-white shadow-sm shadow-primary/25'>
            FM
          </div>
          {!collapsed && (
            <div className='min-w-0 flex-1 leading-tight'>
              <div className='truncate text-sm font-semibold tracking-tight'>FM Studio</div>
              <div className='truncate text-[10px] font-medium tracking-wider text-muted-foreground uppercase'>FMBot Agent</div>
            </div>
          )}
        </div>
        <nav className='flex-1 overflow-y-auto px-2.5 pb-4'>
          {NAV.map((g) => (
            <div key={g.label} className='mt-4'>
              {!collapsed && (
                <div className='px-2.5 pb-1.5 text-[10px] font-semibold tracking-wider text-muted-foreground/75 uppercase'>{g.label}</div>
              )}
              <div className='space-y-0.5'>
                {g.items.map((it) => {
                  const Icon = it.icon
                  const active = it.key === navKey
                  return (
                    <a key={it.key} href={'#/' + it.key} title={collapsed ? it.title : undefined}
                      className={cn(
                        'group relative flex h-9 items-center gap-2.5 rounded-lg px-2.5 text-[13px] transition-all',
                        collapsed && 'justify-center px-0',
                        active
                          ? 'bg-primary/10 font-semibold text-primary shadow-2xs ring-1 ring-primary/20'
                          : 'text-muted-foreground hover:bg-background/80 hover:text-foreground',
                      )}>
                      {active && !collapsed && (
                        <span className='absolute left-0 top-1.5 bottom-1.5 w-0.5 rounded-r bg-primary' />
                      )}
                      <Icon className={cn('size-4 shrink-0 transition-transform duration-150 group-hover:scale-105', active ? 'text-primary' : 'text-muted-foreground group-hover:text-foreground')} />
                      {!collapsed && <span className='truncate'>{it.title}</span>}
                    </a>
                  )
                })}
              </div>
            </div>
          ))}
        </nav>
        <div className='border-t border-sidebar-border/60 p-2.5'>
          <div className={cn('flex items-center gap-2.5 rounded-xl bg-background/60 p-2 ring-1 ring-border/60', collapsed && 'justify-center p-1.5')}>
            <div className='relative shrink-0'>
              <QQAvatar id='3471095459' name='FM' className='size-7 ring-1 ring-border' />
              <span className={cn('absolute -right-0.5 -bottom-0.5 size-2.5 rounded-full ring-2 ring-background', online ? 'bg-emerald-500' : 'bg-rose-500')} />
            </div>
            {!collapsed && (
              <>
                <div className='min-w-0 flex-1 leading-tight'>
                  <div className='flex items-center gap-1.5 text-xs font-semibold'>
                    <span className='truncate'>FM Bot</span>
                    <span className={cn('text-[10px] font-normal', online ? 'text-emerald-600 dark:text-emerald-400' : 'text-rose-500')}>
                      {online ? '在线' : '离线'}
                    </span>
                  </div>
                  <div className='truncate font-mono text-[10px] text-muted-foreground'>{activeModel || 'Autonomous Core'}</div>
                </div>
                <Button variant='ghost' size='icon' className='size-7 shrink-0 text-muted-foreground hover:text-destructive' onClick={logout} title='退出登录'>
                  <LogOut className='size-3.5' />
                </Button>
              </>
            )}
          </div>
        </div>
      </aside>

      {/* 主内容 */}
      <div className='flex min-w-0 flex-1 flex-col md:py-2 md:pr-2'>
        <main className='flex min-h-full flex-1 flex-col bg-background md:rounded-2xl md:border md:border-border/80 md:shadow-sm'>
          <header className='sticky top-0 z-20 flex h-14 items-center gap-3 border-b border-border/70 bg-background/80 px-4 backdrop-blur-md md:rounded-t-2xl md:px-6'>
            <Button variant='ghost' size='icon' className='hidden size-8 text-muted-foreground hover:text-foreground md:inline-flex'
              onClick={() => setCollapsed((c) => !c)} title={collapsed ? '展开侧栏' : '收起侧栏'}>
              {collapsed ? <PanelLeftOpen className='size-4' /> : <PanelLeftClose className='size-4' />}
            </Button>
            <div className='flex items-center gap-1.5 text-sm'>
              <span className='hidden text-muted-foreground sm:inline'>{currentGroup?.label || 'FM Studio'}</span>
              <span className='hidden text-muted-foreground/40 sm:inline'>/</span>
              <span className='font-semibold text-foreground'>{current?.title}</span>
              {subTitle && (
                <>
                  <span className='text-muted-foreground/40'>/</span>
                  <span className='text-xs text-muted-foreground'>{subTitle}</span>
                </>
              )}
            </div>
            <div className='ml-auto flex items-center gap-2'>
              <Button variant='outline' size='sm' className='h-8 w-40 justify-start gap-2 rounded-lg border-border/80 bg-muted/35 text-muted-foreground hover:bg-muted/60 sm:w-56' onClick={() => setCmdOpen(true)}>
                <Search className='size-3.5' /><span className='text-xs'>快速跳转页面…</span>
                <kbd className='ml-auto rounded border bg-background px-1.5 font-mono text-[10px] shadow-2xs'>⌘K</kbd>
              </Button>
              <Button variant='outline' size='icon' className='size-8 rounded-lg border-border/80 bg-muted/35 hover:bg-muted/60' onClick={() => setDark((d) => !d)} title='切换主题'>
                {dark ? <Sun className='size-4 text-amber-400' /> : <Moon className='size-4' />}
              </Button>
            </div>
          </header>
          {/* 移动端导航 */}
          <div className='flex gap-1.5 overflow-x-auto border-b px-3 py-2 no-scrollbar md:hidden'>
            {ALL_ITEMS.map((it) => (
              <a key={it.key} href={'#/' + it.key} className={cn('shrink-0 rounded-lg px-2.5 py-1 text-xs font-medium transition-colors', it.key === navKey ? 'bg-primary text-primary-foreground shadow-2xs' : 'text-muted-foreground hover:bg-muted')}>{it.title}</a>
            ))}
          </div>
          <div key={navKey} className='fm-page-enter flex-1 px-4 py-6 md:px-8'>
            <PageErrorBoundary resetKey={route} onBack={() => go('overview')}><Page /></PageErrorBoundary>
          </div>
        </main>
      </div>

      {/* ⌘K 命令面板 */}
      <CommandDialog open={cmdOpen} onOpenChange={setCmdOpen}>
        <CommandInput placeholder='搜索页面或功能子页…' />
        <CommandList>
          <CommandEmpty>没有匹配结果</CommandEmpty>
          {NAV.map((g) => (
            <CommandGroup key={g.label} heading={g.label}>
              {g.items.map((it) => {
                const Icon = it.icon
                return (
                  <CommandItem key={it.key} value={it.title + ' ' + it.key} onSelect={() => { setCmdOpen(false); go(it.key) }}>
                    <Icon className='size-4' /><span>{it.title}</span>
                  </CommandItem>
                )
              })}
            </CommandGroup>
          ))}
          <CommandGroup heading='快捷直达'>
            {CMD_SUB_ITEMS.map((it) => {
              const Icon = it.icon
              return (
                <CommandItem key={it.key} value={it.title + ' ' + it.key} onSelect={() => { setCmdOpen(false); go(it.key) }}>
                  <Icon className='size-4' /><span>{it.title}</span>
                </CommandItem>
              )
            })}
          </CommandGroup>
        </CommandList>
      </CommandDialog>

      {/* 确认框 */}
      <AlertDialog open={!!confirmReq} onOpenChange={(o) => { if (!o && confirmReq) { confirmReq.resolve(false); setConfirmReq(null) } }}>
        <AlertDialogContent>
          <AlertDialogHeader>
            <AlertDialogTitle>{confirmReq?.title}</AlertDialogTitle>
            {confirmReq?.desc ? <AlertDialogDescription className='whitespace-pre-line'>{confirmReq.desc}</AlertDialogDescription> : null}
          </AlertDialogHeader>
          <AlertDialogFooter>
            <AlertDialogCancel onClick={() => { confirmReq?.resolve(false); setConfirmReq(null) }}>取消</AlertDialogCancel>
            <AlertDialogAction className={confirmReq?.danger ? 'bg-destructive text-white hover:bg-destructive/90' : ''}
              onClick={() => { confirmReq?.resolve(true); setConfirmReq(null) }}>确认</AlertDialogAction>
          </AlertDialogFooter>
        </AlertDialogContent>
      </AlertDialog>

      <Toaster position='bottom-right' theme={dark ? 'dark' : 'light'} richColors closeButton />
    </div>
  )
}
