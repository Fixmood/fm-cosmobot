import { useCallback, useEffect, useState } from 'react'
import { toast } from 'sonner'
import {
  Activity, Bot, CheckCircle2, Cpu, Play, Plus, RefreshCw,
  ShieldAlert, Sparkles, Terminal, Wrench, XCircle, Zap,
} from 'lucide-react'
import { Badge } from '@/components/ui/badge'
import { Button } from '@/components/ui/button'
import { Card, CardContent, CardDescription, CardHeader, CardTitle } from '@/components/ui/card'
import { Input } from '@/components/ui/input'
import { Select, SelectContent, SelectItem, SelectTrigger, SelectValue } from '@/components/ui/select'
import { Table, TableBody, TableCell, TableHead, TableHeader, TableRow } from '@/components/ui/table'
import { Tabs, TabsContent, TabsList, TabsTrigger } from '@/components/ui/tabs'
import { fmGet, fmPost, fmtTime } from '@/lib/fm-api'
import { PageHeader, PageSkeleton } from './app'

type OverviewData = {
  health?: { ok?: boolean; primary_provider?: string; onebot_enabled?: boolean; matrix_enabled?: boolean; matrix_active_rooms?: string[]; custom_skills?: number; active_goals?: number; pending_approvals?: number; humanlike_scopes?: string[] }
  config?: { primary_provider?: string; onebot_enabled?: boolean; active_users?: string[]; active_groups?: string[]; matrix_enabled?: boolean; matrix_active_rooms?: string[]; autonomy_interval_sec?: number }
  skills?: { name: string; version?: number; description?: string; author?: string; created_at?: number }[]
  goals?: { id: string; title: string; instruction: string; status: string; interval_min: number; last_result?: string }[]
  approvals?: { id: string; kind: string; title: string; status: string; created_at?: number }[]
  traces?: { id: string; source: string; prompt: string; steps_json?: string; duration_ms?: number; created_at?: number }[]
  humanlike_scopes?: string[]
  reflections?: { id?: string; category?: string; skill_name?: string; lesson: string; created_at?: number }[]
}

export function FmbotPage() {
  const [data, setData] = useState<OverviewData | null>(null)
  const [loading, setLoading] = useState(true)
  const [busy, setBusy] = useState(false)

  const [hlScope, setHlScope] = useState('qq:private:2822751355')
  const [goalTitle, setGoalTitle] = useState('')
  const [goalInst, setGoalInst] = useState('')
  const [goalMin, setGoalMin] = useState('60')

  const [askPlat, setAskPlat] = useState<'qq' | 'matrix'>('qq')
  const [askHl, setAskHl] = useState<'auto' | 'true' | 'false'>('auto')
  const [askText, setAskText] = useState('')
  const [askRes, setAskRes] = useState<any>(null)
  const [asking, setAsking] = useState(false)

  const load = useCallback(async (manual = false) => {
    try {
      const res = await fmGet<OverviewData>('/api/v2/fmbot/overview', 15000)
      setData(res || {})
      if (manual) toast.success('已刷新 FMBot 运行快照')
    } catch (e: any) {
      if (manual || !data) toast.error(e?.message || '读取 FMBot 状态失败')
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

  const toggleHumanlike = async (scope: string, enabled: boolean) => {
    const clean = scope.trim()
    if (!clean) return toast.warning('请先填写作用域（如 qq:private:... 或 matrix:room:...）')
    setBusy(true)
    try {
      await fmPost('/api/v2/fmbot/humanlike', { scope: clean, enabled }, 10000)
      toast.success(`${enabled ? '已开启' : '已关闭'}拟人模式：${clean}`)
      await load(false)
    } catch (e: any) {
      toast.error(e?.message || '切换拟人失败')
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

  const runAsk = async () => {
    if (!askText.trim()) return toast.warning('请输入测试指令或问题')
    setAsking(true)
    try {
      const payload: Record<string, unknown> = {
        text: askText.trim(),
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

  if (loading && !data) return <PageSkeleton variant='overview' />

  const h = data?.health || {}
  const c = data?.config || {}
  const skills = data?.skills || []
  const goals = data?.goals || []
  const approvals = data?.approvals || []
  const traces = data?.traces || []
  const refs = data?.reflections || []
  const hlScopes = data?.humanlike_scopes || []
  const pendingApprovals = approvals.filter((a) => a.status === 'pending')
  const activeGoals = goals.filter((g) => g.status === 'active')

  return (
    <div className='space-y-6'>
      <PageHeader
        title='FMBot 自主内核'
        desc='独立 Muse 式 Agent 内核（ReAct 循环 · SkillForge 自主造工具 · Self-Improve 自我改进 · 心跳盯梢 · OneBot/Matrix 双端通道）'
        actions={
          <>
            <Button variant='outline' size='sm' onClick={runHeartbeat} disabled={busy}>
              <Zap className='mr-1.5 size-4' /> 立即心跳巡检
            </Button>
            <Button size='sm' onClick={() => load(true)} disabled={busy}>
              <RefreshCw className='mr-1.5 size-4' /> 刷新快照
            </Button>
          </>
        }
      />

      {/* KPI 总览 */}
      <div className='grid gap-4 sm:grid-cols-2 lg:grid-cols-4'>
        <Card>
          <CardHeader className='flex flex-row items-center justify-between pb-2'>
            <CardDescription>内核运行态</CardDescription>
            <Activity className='size-4 text-muted-foreground' />
          </CardHeader>
          <CardContent>
            <div className='flex items-center gap-2 text-2xl font-bold'>
              {h.ok ? <span className='text-emerald-500'>在线</span> : <span className='text-rose-500'>离线</span>}
              <Badge variant='secondary'>{h.primary_provider || c.primary_provider || 'agy'}</Badge>
            </div>
            <p className='mt-1 text-xs text-muted-foreground'>OneBot={c.onebot_enabled ? 'ON' : 'OFF'} · Matrix={c.matrix_enabled ? 'ON' : 'OFF'}</p>
          </CardContent>
        </Card>

        <Card>
          <CardHeader className='flex flex-row items-center justify-between pb-2'>
            <CardDescription>接管通道</CardDescription>
            <Bot className='size-4 text-muted-foreground' />
          </CardHeader>
          <CardContent>
            <div className='text-2xl font-bold'>
              {(c.active_users || []).length} 私 · {(c.active_groups || []).length} 群 · {(c.matrix_active_rooms || []).length} MX
            </div>
            <p className='mt-1 truncate text-xs text-muted-foreground'>大群由 :18801 透明分流保护</p>
          </CardContent>
        </Card>

        <Card>
          <CardHeader className='flex flex-row items-center justify-between pb-2'>
            <CardDescription>自造技能 · 进化经验</CardDescription>
            <Wrench className='size-4 text-muted-foreground' />
          </CardHeader>
          <CardContent>
            <div className='text-2xl font-bold'>{skills.length} / {refs.length}</div>
            <p className='mt-1 text-xs text-muted-foreground'>SkillForge 沉淀 + Self-Improve 规则</p>
          </CardContent>
        </Card>

        <Card>
          <CardHeader className='flex flex-row items-center justify-between pb-2'>
            <CardDescription>盯梢目标 · 待审批</CardDescription>
            <Cpu className='size-4 text-muted-foreground' />
          </CardHeader>
          <CardContent>
            <div className='text-2xl font-bold'>{activeGoals.length} / {pendingApprovals.length}</div>
            <p className='mt-1 text-xs text-muted-foreground'>后台心跳周期：{c.autonomy_interval_sec || 900}s</p>
          </CardContent>
        </Card>
      </div>

      {/* 通道与拟人开关 */}
      <Card>
        <CardHeader>
          <CardTitle className='flex items-center gap-2 text-base'>
            <Sparkles className='size-4 text-primary' /> 接管范围与拟人开关双向控制
          </CardTitle>
          <CardDescription>支持 QQ 私聊/群、Matrix 房间拟人开关即时切换，并与 fm-domain 实时双向同步</CardDescription>
        </CardHeader>
        <CardContent className='space-y-4'>
          <div className='grid gap-3 text-xs sm:grid-cols-3'>
            <div className='rounded-lg border bg-muted/30 p-3'>
              <div className='text-muted-foreground'>QQ 接管私聊</div>
              <div className='mt-1 font-mono font-medium'>{(c.active_users || []).join(', ') || '无'}</div>
            </div>
            <div className='rounded-lg border bg-muted/30 p-3'>
              <div className='text-muted-foreground'>QQ 接管群</div>
              <div className='mt-1 font-mono font-medium'>{(c.active_groups || []).join(', ') || '无（由旧中枢代理）'}</div>
            </div>
            <div className='rounded-lg border bg-muted/30 p-3'>
              <div className='text-muted-foreground'>Matrix 接管房间</div>
              <div className='mt-1 truncate font-mono font-medium'>{(c.matrix_active_rooms || []).join(', ') || '无'}</div>
            </div>
          </div>

          <div className='flex flex-wrap items-center gap-2'>
            <span className='text-xs font-medium text-muted-foreground'>当前已开启拟人：</span>
            {hlScopes.length ? hlScopes.map((sc) => (
              <Badge key={sc} variant='secondary' className='gap-1.5 font-mono'>
                {sc}
                <button type='button' onClick={() => toggleHumanlike(sc, false)} className='ml-1 hover:text-destructive' title='关闭拟人'>×</button>
              </Badge>
            )) : <span className='text-xs text-muted-foreground'>暂无（全部默认标准助手模式）</span>}
          </div>

          <div className='flex flex-wrap items-center gap-2'>
            <Input
              className='max-w-md font-mono text-xs'
              value={hlScope}
              onChange={(e) => setHlScope(e.target.value)}
              placeholder='如 qq:private:2822751355 或 matrix:room:!id:matrix.org'
            />
            <Button size='sm' onClick={() => toggleHumanlike(hlScope, true)} disabled={busy}>开启拟人</Button>
            <Button size='sm' variant='outline' onClick={() => toggleHumanlike(hlScope, false)} disabled={busy}>关闭拟人</Button>
          </div>
        </CardContent>
      </Card>

      {/* 核心选项卡：技能/自我改进/目标/审批/轨迹 */}
      <Tabs defaultValue='skills'>
        <TabsList>
          <TabsTrigger value='skills'>自造技能 & 自我改进</TabsTrigger>
          <TabsTrigger value='goals'>长期盯梢 ({activeGoals.length})</TabsTrigger>
          <TabsTrigger value='approvals'>审批队列 ({pendingApprovals.length})</TabsTrigger>
          <TabsTrigger value='traces'>推理轨迹 ({traces.length})</TabsTrigger>
          <TabsTrigger value='playground'>多端测试台</TabsTrigger>
        </TabsList>

        <TabsContent value='skills' className='mt-4 grid gap-4 lg:grid-cols-2'>
          <Card>
            <CardHeader>
              <CardTitle className='text-base'>Muse 自造工具库（SkillForge）</CardTitle>
              <CardDescription>Agent 沙箱编写、测试通过并自动热挂载的工具</CardDescription>
            </CardHeader>
            <CardContent>
              <Table>
                <TableHeader>
                  <TableRow><TableHead>技能名</TableHead><TableHead>说明</TableHead><TableHead>来源</TableHead></TableRow>
                </TableHeader>
                <TableBody>
                  {skills.length ? skills.map((s) => (
                    <TableRow key={s.name}>
                      <TableCell className='font-mono font-medium'>{s.name} <Badge variant='outline'>v{s.version || 1}</Badge></TableCell>
                      <TableCell className='text-xs text-muted-foreground'>{s.description}</TableCell>
                      <TableCell className='font-mono text-xs'>{s.author || 'agent'}</TableCell>
                    </TableRow>
                  )) : (
                    <TableRow><TableCell colSpan={3} className='text-center text-xs text-muted-foreground'>暂无自定义技能，可在聊天中让 FM 现场 forge_skill 创建</TableCell></TableRow>
                  )}
                </TableBody>
              </Table>
            </CardContent>
          </Card>

          <Card>
            <CardHeader>
              <CardTitle className='text-base'>自我改进经验池（Self-Improve）</CardTitle>
              <CardDescription>工具修复、纠偏记忆与已验证经验（每次推理自动注入）</CardDescription>
            </CardHeader>
            <CardContent className='space-y-2.5'>
              {refs.length ? [...refs].reverse().map((r, idx) => (
                <div key={r.id || idx} className='rounded-lg border p-3 text-xs'>
                  <div className='mb-1 flex items-center gap-2'>
                    <Badge variant='secondary'>{r.category || 'workflow'}</Badge>
                    {r.skill_name ? <span className='font-mono text-muted-foreground'>{r.skill_name}</span> : null}
                  </div>
                  <p className='leading-relaxed text-foreground'>{r.lesson}</p>
                </div>
              )) : <p className='text-xs text-muted-foreground'>暂无自我改进沉淀记录</p>}
            </CardContent>
          </Card>
        </TabsContent>

        <TabsContent value='goals' className='mt-4'>
          <Card>
            <CardHeader>
              <CardTitle className='text-base'>后台长期盯梢目标（Goals）</CardTitle>
            </CardHeader>
            <CardContent className='space-y-4'>
              <div className='flex flex-wrap gap-2'>
                <Input className='w-44' value={goalTitle} onChange={(e) => setGoalTitle(e.target.value)} placeholder='目标标题' />
                <Input className='min-w-60 flex-1' value={goalInst} onChange={(e) => setGoalInst(e.target.value)} placeholder='执行指令（例如：定时检查某页面变动并通知我）' />
                <Input className='w-20' type='number' value={goalMin} onChange={(e) => setGoalMin(e.target.value)} placeholder='分钟' />
                <Button size='sm' onClick={addGoal} disabled={busy}><Plus className='mr-1 size-4' /> 添加目标</Button>
              </div>
              <Table>
                <TableHeader>
                  <TableRow><TableHead>ID</TableHead><TableHead>标题与指令</TableHead><TableHead>状态</TableHead><TableHead>周期</TableHead><TableHead>操作</TableHead></TableRow>
                </TableHeader>
                <TableBody>
                  {goals.length ? goals.map((g) => (
                    <TableRow key={g.id}>
                      <TableCell className='font-mono text-xs'>{g.id}</TableCell>
                      <TableCell>
                        <div className='text-sm font-medium'>{g.title}</div>
                        <div className='text-xs text-muted-foreground'>{g.instruction}</div>
                      </TableCell>
                      <TableCell><Badge variant={g.status === 'active' ? 'default' : 'secondary'}>{g.status === 'active' ? '进行中' : g.status}</Badge></TableCell>
                      <TableCell className='text-xs'>{g.interval_min}m</TableCell>
                      <TableCell>
                        {g.status === 'active' ? (
                          <Button variant='ghost' size='sm' onClick={() => completeGoal(g.id)} disabled={busy}>标完</Button>
                        ) : <span className='text-xs text-muted-foreground'>已结束</span>}
                      </TableCell>
                    </TableRow>
                  )) : <TableRow><TableCell colSpan={5} className='text-center text-xs text-muted-foreground'>暂无长期盯梢目标</TableCell></TableRow>}
                </TableBody>
              </Table>
            </CardContent>
          </Card>
        </TabsContent>

        <TabsContent value='approvals' className='mt-4'>
          <Card>
            <CardHeader>
              <CardTitle className='flex items-center gap-2 text-base'><ShieldAlert className='size-4' /> 高危操作审批队列</CardTitle>
            </CardHeader>
            <CardContent className='space-y-3'>
              {approvals.length ? approvals.map((a) => (
                <div key={a.id} className='flex flex-wrap items-center justify-between gap-3 rounded-lg border p-3'>
                  <div>
                    <div className='font-medium'>{a.title}</div>
                    <div className='font-mono text-xs text-muted-foreground'>{a.kind} · {a.id} · {a.status}</div>
                  </div>
                  {a.status === 'pending' ? (
                    <div className='flex gap-2'>
                      <Button size='sm' onClick={() => decideApproval(a.id, true)} disabled={busy}><CheckCircle2 className='mr-1 size-4' /> 批准</Button>
                      <Button size='sm' variant='outline' onClick={() => decideApproval(a.id, false)} disabled={busy}><XCircle className='mr-1 size-4' /> 拒绝</Button>
                    </div>
                  ) : <Badge variant='secondary'>{a.status}</Badge>}
                </div>
              )) : <p className='text-xs text-muted-foreground'>当前无审批记录</p>}
            </CardContent>
          </Card>
        </TabsContent>

        <TabsContent value='traces' className='mt-4'>
          <Card>
            <CardHeader>
              <CardTitle className='flex items-center gap-2 text-base'><Terminal className='size-4' /> 最近自主推理轨迹（Traces）</CardTitle>
            </CardHeader>
            <CardContent>
              <Table>
                <TableHeader>
                  <TableRow><TableHead>时间</TableHead><TableHead>渠道</TableHead><TableHead>用户输入</TableHead><TableHead>调用工具链</TableHead><TableHead>耗时</TableHead></TableRow>
                </TableHeader>
                <TableBody>
                  {traces.length ? traces.slice(0, 15).map((t) => {
                    let tools: string[] = []
                    try { tools = JSON.parse(t.steps_json || '[]').map((s: any) => s.tool || 'err').filter(Boolean) } catch {}
                    return (
                      <TableRow key={t.id}>
                        <TableCell className='whitespace-nowrap text-xs text-muted-foreground'>{t.created_at ? fmtTime(t.created_at) : '-'}</TableCell>
                        <TableCell><Badge variant='outline'>{t.source || '-'}</Badge></TableCell>
                        <TableCell className='max-w-xs truncate text-xs'>{t.prompt}</TableCell>
                        <TableCell className='font-mono text-xs'>{tools.length ? tools.join(' → ') : '直答'}</TableCell>
                        <TableCell className='font-mono text-xs'>{t.duration_ms || 0}ms</TableCell>
                      </TableRow>
                    )
                  }) : <TableRow><TableCell colSpan={5} className='text-center text-xs text-muted-foreground'>暂无轨迹</TableCell></TableRow>}
                </TableBody>
              </Table>
            </CardContent>
          </Card>
        </TabsContent>

        <TabsContent value='playground' className='mt-4'>
          <Card>
            <CardHeader>
              <CardTitle className='text-base'>多端沙盒测试台</CardTitle>
              <CardDescription>实测 QQ 干净输出 vs Matrix Markdown 富文本，以及拟人开关对比</CardDescription>
            </CardHeader>
            <CardContent className='space-y-4'>
              <div className='flex flex-wrap items-center gap-2'>
                <Select value={askPlat} onValueChange={(v) => setAskPlat(v as 'qq' | 'matrix')}>
                  <SelectTrigger className='w-32'><SelectValue /></SelectTrigger>
                  <SelectContent>
                    <SelectItem value='qq'>QQ 渠道</SelectItem>
                    <SelectItem value='matrix'>Matrix 房间</SelectItem>
                  </SelectContent>
                </Select>
                <Select value={askHl} onValueChange={(v) => setAskHl(v as 'auto' | 'true' | 'false')}>
                  <SelectTrigger className='w-36'><SelectValue /></SelectTrigger>
                  <SelectContent>
                    <SelectItem value='auto'>拟人：按配置</SelectItem>
                    <SelectItem value='true'>拟人：开启</SelectItem>
                    <SelectItem value='false'>拟人：关闭</SelectItem>
                  </SelectContent>
                </Select>
                <Input className='min-w-64 flex-1' value={askText} onChange={(e) => setAskText(e.target.value)} placeholder='输入问题或要求 FMBot 造工具...' />
                <Button onClick={runAsk} disabled={asking}><Play className='mr-1.5 size-4' /> {asking ? '推理中…' : '发送测试'}</Button>
              </div>
              {askRes ? (
                <pre className='max-h-96 overflow-auto whitespace-pre-wrap rounded-lg border bg-muted/40 p-4 font-mono text-xs'>
                  {askRes.answer || JSON.stringify(askRes, null, 2)}
                </pre>
              ) : null}
            </CardContent>
          </Card>
        </TabsContent>
      </Tabs>
    </div>
  )
}
