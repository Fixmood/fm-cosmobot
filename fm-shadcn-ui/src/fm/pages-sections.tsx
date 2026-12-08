import { useEffect, useState, type ComponentType, type ReactNode } from 'react'
import {
  Activity, BookOpen, Brain, Compass, Globe, Puzzle, QrCode, Settings, ShieldCheck, Sparkles, Trophy, Tv, UserRound, Users, Video,
} from 'lucide-react'
import { Tabs, TabsContent, TabsList, TabsTrigger } from '@/components/ui/tabs'
import { PageHeader } from './app'
import { HumanlikePage, MemoryPage, PluginsPage } from './pages-ai'
import { GroupsPage, LibraryPage, MembersPage, TypingPage } from './pages-hub'
import { BiliPage, ConfigPage, DouyinPage, OpsPage, ProxyPage, QQPage, SecurityPage, WorldPage } from './pages-sys'

type SubTab = {
  key: string
  label: string
  icon: ComponentType<{ className?: string }>
  component: ComponentType
}

function readHashKey() {
  return (window.location.hash || '#/overview').replace(/^#\/?/, '').split(/[/?]/)[0]
}

function TabbedHub({
  title,
  desc,
  tabs,
  actions,
}: {
  title: string
  desc: string
  tabs: SubTab[]
  actions?: ReactNode
}) {
  const resolveTab = (hk: string) => (tabs.some((t) => t.key === hk) ? hk : tabs[0].key)
  const [active, setActive] = useState(() => resolveTab(readHashKey()))

  useEffect(() => {
    const sync = () => setActive(resolveTab(readHashKey()))
    window.addEventListener('hashchange', sync)
    return () => window.removeEventListener('hashchange', sync)
  }, [tabs])

  const onChange = (next: string) => {
    setActive(next)
    if (readHashKey() !== next) window.location.hash = '#/' + next
  }

  return (
    <div className='space-y-5'>
      <PageHeader title={title} desc={desc} actions={actions} />
      <Tabs value={active} onValueChange={onChange}>
        <TabsList className='flex-wrap h-auto gap-1 p-1'>
          {tabs.map((t) => {
            const Icon = t.icon
            return (
              <TabsTrigger key={t.key} value={t.key} className='gap-1.5 px-3 py-1.5 text-xs sm:text-sm'>
                <Icon className='size-3.5' />
                <span>{t.label}</span>
              </TabsTrigger>
            )
          })}
        </TabsList>
        {tabs.map((t) => {
          const Comp = t.component
          return (
            <TabsContent key={t.key} value={t.key} className='mt-4'>
              <div data-fm-embedded='true'>
                <Comp />
              </div>
            </TabsContent>
          )
        })}
      </Tabs>
    </div>
  )
}

export function BrainPage() {
  return (
    <TabbedHub
      title='拟人与记忆'
      desc='控制 QQ / Matrix 聊天拟人化策略、人设提示词与全员个人知识库 / 长期记忆检索'
      tabs={[
        { key: 'humanlike', label: '拟人模式', icon: Sparkles, component: HumanlikePage },
        { key: 'memory', label: '人设与记忆', icon: Brain, component: MemoryPage },
      ]}
    />
  )
}

export function GroupsHubPage() {
  return (
    <TabbedHub
      title='群与群友'
      desc='管理 FM Bot 接管的 QQ 群、Matrix 房间及全量群成员画像与档案'
      tabs={[
        { key: 'groups', label: '群与房间', icon: Users, component: GroupsPage },
        { key: 'members', label: '群友档案', icon: UserRound, component: MembersPage },
      ]}
    />
  )
}

export function TypingHubPage() {
  return (
    <TabbedHub
      title='文库与跟打'
      desc='中文跟打赛文发布、发段词库管理及群成员跟打成绩榜与番茄专注统计'
      tabs={[
        { key: 'library', label: '文库与赛文', icon: BookOpen, component: LibraryPage },
        { key: 'typing', label: '跟打与番茄', icon: Trophy, component: TypingPage },
      ]}
    />
  )
}

export function ExplorePage() {
  return (
    <TabbedHub
      title='冲浪与足迹'
      desc='B站实时冲浪、抖音热点与连接状态、真实世界坐标与作息漫步控制'
      tabs={[
        { key: 'bili', label: 'B站冲浪', icon: Tv, component: BiliPage },
        { key: 'douyin', label: '抖音连接', icon: Video, component: DouyinPage },
        { key: 'world', label: '世界足迹', icon: Compass, component: WorldPage },
      ]}
    />
  )
}

export function ChannelsPage() {
  return (
    <TabbedHub
      title='通道与开关'
      desc='QQ / OneBot 客户端在线状态、二维码登录以及消息触发与防重策略开关'
      tabs={[
        { key: 'qq', label: 'QQ 连接', icon: QrCode, component: QQPage },
        { key: 'plugins', label: '策略开关', icon: Puzzle, component: PluginsPage },
      ]}
    />
  )
}

export function SysOpsPage() {
  return (
    <TabbedHub
      title='系统与运维'
      desc='实时运行日志、服务健康体检、代理节点测速优选、核心配置与安全定时任务'
      tabs={[
        { key: 'ops', label: '日志与运维', icon: Activity, component: OpsPage },
        { key: 'proxy', label: '代理节点', icon: Globe, component: ProxyPage },
        { key: 'config', label: '配置中心', icon: Settings, component: ConfigPage },
        { key: 'security', label: '安全与定时', icon: ShieldCheck, component: SecurityPage },
      ]}
    />
  )
}
