import type { ComponentType } from 'react'
import { ChatPage, HistoryPage, OverviewPage, ReportPage } from './pages-workspace'
import { ModelsPage } from './pages-ai'
import { FmbotPage } from './pages-fmbot'
import { BrainPage, ChannelsPage, ExplorePage, GroupsHubPage, SysOpsPage, TypingHubPage } from './pages-sections'

export const PAGES: Record<string, ComponentType> = {
  overview: OverviewPage,
  chat: ChatPage,
  history: HistoryPage,
  report: ReportPage,
  skills: FmbotPage,
  fmbot: FmbotPage,
  models: ModelsPage,
  brain: BrainPage,
  humanlike: BrainPage,
  memory: BrainPage,
  groups_hub: GroupsHubPage,
  groups: GroupsHubPage,
  members: GroupsHubPage,
  typing_hub: TypingHubPage,
  library: TypingHubPage,
  typing: TypingHubPage,
  explore: ExplorePage,
  bili: ExplorePage,
  douyin: ExplorePage,
  world: ExplorePage,
  channels: ChannelsPage,
  qq: ChannelsPage,
  plugins: ChannelsPage,
  sys_ops: SysOpsPage,
  ops: SysOpsPage,
  proxy: SysOpsPage,
  config: SysOpsPage,
  security: SysOpsPage,
}
