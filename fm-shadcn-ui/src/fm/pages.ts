import type { ComponentType } from 'react'
import { ChatPage, HistoryPage, OverviewPage, ReportPage } from './pages-workspace'
import { HumanlikePage, MemoryPage, ModelsPage, PluginsPage } from './pages-ai'
import { GroupsPage, LibraryPage, MembersPage, TypingPage } from './pages-hub'
import { FmbotPage } from './pages-fmbot'
import { BiliPage, ConfigPage, DouyinPage, OpsPage, ProxyPage, QQPage, SecurityPage, WorldPage } from './pages-sys'

export const PAGES: Record<string, ComponentType> = {
  overview: OverviewPage,
  chat: ChatPage,
  history: HistoryPage,
  report: ReportPage,
  skills: FmbotPage,
  fmbot: FmbotPage,
  models: ModelsPage,
  humanlike: HumanlikePage,
  plugins: PluginsPage,
  memory: MemoryPage,
  groups: GroupsPage,
  library: LibraryPage,
  typing: TypingPage,
  members: MembersPage,
  qq: QQPage,
  douyin: DouyinPage,
  bili: BiliPage,
  world: WorldPage,
  config: ConfigPage,
  ops: OpsPage,
  proxy: ProxyPage,
  security: SecurityPage,
}
