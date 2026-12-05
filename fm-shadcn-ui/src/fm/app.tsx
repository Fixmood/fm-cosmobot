import { useCallback, useEffect, useRef, useState, type ReactNode } from 'react'
import { Toaster } from 'sonner'
import {
  Activity, BookOpen, Brain, Compass, Cpu, FileText, Globe, History, LayoutDashboard, LogOut,
  MessagesSquare, Moon, Puzzle, QrCode, Search, Settings, ShieldCheck, Sparkles,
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

/* ── 导航定义 ── */
export type NavItem = { key: string; title: string; icon: any }
export const NAV: { label: string; items: NavItem[] }[] = [
  { label: '工作台', items: [
    { key: 'overview', title: '概览', icon: LayoutDashboard },
    { key: 'chat', title: '实时聊天', icon: MessagesSquare },
    { key: 'history', title: '历史消息', icon: History },
    { key: 'report', title: '群日报', icon: FileText },
  ] },
  { label: 'AI 与拟人', items: [
    { key: 'models', title: '模型切换', icon: Cpu },
    { key: 'humanlike', title: '拟人模式', icon: Sparkles },
    { key: 'plugins', title: '插件开关', icon: Puzzle },
    { key: 'memory', title: '人设与记忆', icon: Brain },
  ] },
  { label: '群与内容', items: [
    { key: 'groups', title: '群与房间', icon: Users },
    { key: 'library', title: '文库与赛文', icon: BookOpen },
    { key: 'typing', title: '跟打与番茄', icon: Trophy },
    { key: 'members', title: '群友档案', icon: UserRound },
  ] },
  { label: '系统', items: [
    { key: 'qq', title: 'QQ 连接', icon: QrCode },
    { key: 'douyin', title: '抖音连接', icon: Video },
    { key: 'bili', title: 'B站冲浪', icon: Tv },
    { key: 'world', title: '世界足迹', icon: Compass },
    { key: 'config', title: '配置中心', icon: Settings },
    { key: 'ops', title: '日志与运维', icon: Activity },
    { key: 'proxy', title: '代理节点', icon: Globe },
    { key: 'security', title: '安全与定时', icon: ShieldCheck },
  ] },
]
const ALL_ITEMS = NAV.flatMap((g) => g.items)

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
      <AvatarFallback className={cn('text-xs font-semibold', group ? 'rounded-lg' : 'rounded-full')}>{ch}</AvatarFallback>
    </Avatar>
  )
}

export function PageHeader({ title, desc, actions }: { title: string; desc?: ReactNode; actions?: ReactNode }) {
  return (
    <div className='mb-6 flex flex-wrap items-end justify-between gap-4'>
      <div>
        <h1 className='text-2xl font-bold tracking-tight'>{title}</h1>
        {desc ? <p className='mt-1 text-sm text-muted-foreground'>{desc}</p> : null}
      </div>
      {actions ? <div className='flex flex-wrap items-center gap-2'>{actions}</div> : null}
    </div>
  )
}

export function Empty({ children }: { children: ReactNode }) {
  return <div className='py-10 text-center text-sm text-muted-foreground'>{children}</div>
}

/* ── hash 路由 ── */
function useHashRoute() {
  const read = () => {
    const k = (window.location.hash || '#/overview').replace(/^#\/?/, '').split(/[/?]/)[0]
    return ALL_ITEMS.some((i) => i.key === k) ? k : 'overview'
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
  const [dark, setDark] = useState(() => localStorage.getItem('fm-v6-theme') === 'dark')
  const [online, setOnline] = useState(true)
  const [cmdOpen, setCmdOpen] = useState(false)
  const [confirmReq, setConfirmReq] = useState<ConfirmReq | null>(null)
  const assetVer = useRef('')

  useEffect(() => { pushConfirm = setConfirmReq; return () => { pushConfirm = null } }, [])
  useEffect(() => {
    document.documentElement.classList.toggle('dark', dark)
    localStorage.setItem('fm-v6-theme', dark ? 'dark' : 'light')
  }, [dark])

  const ping = useCallback(async () => {
    try {
      const h: any = await fmGet('/api/health', 6000)
      setOnline(true)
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
  const current = ALL_ITEMS.find((i) => i.key === route)

  return (
    <div className='flex min-h-svh w-full bg-sidebar'>
      {/* 侧边栏 */}
      <aside className='sticky top-0 hidden h-svh w-60 shrink-0 flex-col md:flex'>
        <div className='flex h-14 items-center gap-2.5 px-4'>
          <div className='flex size-8 items-center justify-center rounded-lg bg-primary text-[11px] font-extrabold text-primary-foreground'>FM</div>
          <div className='leading-tight'>
            <div className='text-sm font-semibold'>FM Studio</div>
            <div className='text-[11px] text-muted-foreground'>Control Plane</div>
          </div>
        </div>
        <nav className='flex-1 overflow-y-auto px-3 pb-4'>
          {NAV.map((g) => (
            <div key={g.label} className='mt-4'>
              <div className='px-2 pb-1.5 text-[11px] font-medium text-muted-foreground'>{g.label}</div>
              {g.items.map((it) => {
                const Icon = it.icon
                const active = it.key === route
                return (
                  <a key={it.key} href={'#/' + it.key}
                    className={cn('flex h-8 items-center gap-2.5 rounded-md px-2 text-sm transition-colors',
                      active ? 'bg-background font-medium text-foreground shadow-xs ring-1 ring-border' : 'text-muted-foreground hover:bg-background/60 hover:text-foreground')}>
                    <Icon className='size-4' />
                    <span>{it.title}</span>
                  </a>
                )
              })}
            </div>
          ))}
        </nav>
        <div className='border-t p-3'>
          <div className='flex items-center gap-2.5 rounded-md px-2 py-1.5'>
            <QQAvatar id={import.meta.env.VITE_FM_BOT_QQ || '1000000000'} name='FM' className='size-7' />
            <div className='min-w-0 flex-1 leading-tight'>
              <div className='truncate text-sm font-medium'>FM</div>
              <div className='flex items-center gap-1.5 text-[11px] text-muted-foreground'>
                <span className={cn('size-1.5 rounded-full', online ? 'bg-emerald-500' : 'bg-red-500')} />
                {online ? '服务在线' : '连接断开'}
              </div>
            </div>
            <Button variant='ghost' size='icon' className='size-7' onClick={logout} title='退出登录'><LogOut className='size-3.5' /></Button>
          </div>
        </div>
      </aside>

      {/* 主内容 */}
      <div className='flex min-w-0 flex-1 flex-col md:py-2 md:pr-2'>
        <main className='flex min-h-full flex-1 flex-col bg-background md:rounded-xl md:border md:shadow-xs'>
          <header className='sticky top-0 z-20 flex h-14 items-center gap-3 border-b bg-background/85 px-4 backdrop-blur md:rounded-t-xl md:px-6'>
            <div className='flex items-center gap-2 text-sm'>
              <span className='text-muted-foreground'>FM Studio</span>
              <span className='text-muted-foreground/50'>/</span>
              <span className='font-medium'>{current?.title}</span>
            </div>
            <div className='ml-auto flex items-center gap-2'>
              <Button variant='outline' size='sm' className='h-8 w-44 justify-start gap-2 text-muted-foreground sm:w-56' onClick={() => setCmdOpen(true)}>
                <Search className='size-3.5' /><span className='text-xs'>快速跳转…</span>
                <kbd className='ml-auto rounded border bg-muted px-1.5 font-mono text-[10px]'>⌘K</kbd>
              </Button>
              <Button variant='outline' size='icon' className='size-8' onClick={() => setDark((d) => !d)} title='切换主题'>
                {dark ? <Sun className='size-4' /> : <Moon className='size-4' />}
              </Button>
            </div>
          </header>
          {/* 移动端导航 */}
          <div className='flex gap-1 overflow-x-auto border-b px-3 py-2 md:hidden'>
            {ALL_ITEMS.map((it) => (
              <a key={it.key} href={'#/' + it.key} className={cn('shrink-0 rounded-md px-2.5 py-1 text-xs', it.key === route ? 'bg-primary text-primary-foreground' : 'text-muted-foreground')}>{it.title}</a>
            ))}
          </div>
          <div className='flex-1 px-4 py-6 md:px-8'>
            <Page key={route} />
          </div>
        </main>
      </div>

      {/* ⌘K 命令面板 */}
      <CommandDialog open={cmdOpen} onOpenChange={setCmdOpen}>
        <CommandInput placeholder='搜索页面…' />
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
