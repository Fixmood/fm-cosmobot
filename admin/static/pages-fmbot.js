/* ══════════════════════════════════════════════════════════════════════════
 * pages-fmbot.js · 「FMBot 自主内核」控制台 (#/fmbot)
 * 对接 /api/v2/fmbot/*：通道总览 / SkillForge 自造工具 / Self-Improve /
 * 长期盯梢 Goals & 心跳 / 审批队列 / 推理轨迹 / 多端测试台
 * ══════════════════════════════════════════════════════════════════════════ */
(function () {
  'use strict';

  function toneBadge(ok, yesText, noText) {
    return '<span class="tag ' + (ok ? 'tag-ok' : 'tag-muted') + '">' + esc(ok ? yesText : noText) + '</span>';
  }

  VIEWS.fmbot = {
    id: 'fmbot',
    name: 'FMBot 内核',
    icon: 'sparkles',
    skeleton: 'default',
    render: async (ctx) => {
      const root = ctx.root;
      const st = {
        data: null,
        error: null,
        loading: false,
        asking: false,
        askResult: null,
        askText: '',
        askPlat: 'qq',
        askHl: 'auto',
      };

      root.innerHTML =
        pageHead({
          title: 'FMBot 自主内核',
          sub: '独立 Muse 式 Agent 内核（ReAct 循环 · SkillForge 自主造工具 · 自我改进 · 心跳盯梢 · OneBot/Matrix 双端通道）',
          actions: [
            '<button class="btn btn-sm btn-ghost" id="fmbot-tick-btn" type="button">' + icon('zap') + '立即心跳巡检</button>',
            '<button class="btn btn-sm btn-primary" id="fmbot-refresh-btn" type="button">' + icon('refresh') + '刷新快照</button>',
          ],
        }) +
        '<div id="fmbot-kpis"></div>' +
        '<div id="fmbot-main" style="display:grid;gap:16px;margin-top:16px"></div>';

      const kpisEl = $('#fmbot-kpis', root);
      const mainEl = $('#fmbot-main', root);

      async function load(manual) {
        if (st.loading) return;
        st.loading = true;
        try {
          const res = await probeApi(['/api/v2/fmbot/overview'], { timeout: 15000 });
          if (!ctx.alive()) return;
          if (res.ok) {
            st.data = unwrap(res.data) || res.data || {};
            st.error = null;
          } else {
            st.error = res.error || new Error('fmbot 接口不可用');
            if (manual) toast('加载失败：' + st.error.message, 'bad');
          }
          paint();
        } catch (err) {
          if (!ctx.alive()) return;
          st.error = err;
          paint();
          if (manual) toast('刷新异常：' + (err.message || err), 'bad');
        } finally {
          st.loading = false;
        }
      }

      function paint() {
        if (!ctx.alive()) return;
        if (st.error && !st.data) {
          kpisEl.innerHTML = '';
          mainEl.innerHTML = '<div class="card"><div class="card-body">无法连接 FMBot：' + esc(st.error.message || st.error) + '</div></div>';
          return;
        }
        const d = st.data || {};
        const h = d.health || {};
        const c = d.config || {};
        const skills = Array.isArray(d.skills) ? d.skills : [];
        const goals = Array.isArray(d.goals) ? d.goals : [];
        const approvals = Array.isArray(d.approvals) ? d.approvals : [];
        const traces = Array.isArray(d.traces) ? d.traces : [];
        const refs = Array.isArray(d.reflections) ? d.reflections : [];
        const hlScopes = Array.isArray(d.humanlike_scopes) ? d.humanlike_scopes : [];

        const pendingApprovals = approvals.filter((a) => a.status === 'pending');
        const activeGoals = goals.filter((g) => g.status === 'active');

        kpisEl.innerHTML = statCards([
          { label: '内核状态', icon: 'activity', valueHtml: h.ok ? '<span style="color:var(--ok)">在线</span>' : '<span style="color:var(--bad)">离线</span>', hint: '主模型源：' + esc(h.primary_provider || c.primary_provider || '-') },
          { label: 'QQ / Matrix 接管', icon: 'message', valueHtml: esc((c.active_users || []).length + ' 私 / ' + (c.active_groups || []).length + ' 群 · ' + (c.matrix_active_rooms || []).length + ' MX'), hint: 'OneBot=' + (c.onebot_enabled ? 'ON' : 'OFF') + ' · Matrix=' + (c.matrix_enabled ? 'ON' : 'OFF') },
          { label: '自造技能 · 进化', icon: 'wrench', valueHtml: esc(skills.length + ' 技能 / ' + refs.length + ' 经验'), hint: 'SkillForge + Self-Improve' },
          { label: '目标 · 待审批', icon: 'zap', valueHtml: esc(activeGoals.length + ' 盯梢 / ' + pendingApprovals.length + ' 审批'), hint: '心跳间隔：' + esc(c.autonomy_interval_sec || 900) + 's' },
        ]);

        const scopeChips = hlScopes.length
          ? hlScopes.map((s) => '<span class="tag tag-acc" style="margin:2px 6px 2px 0">' + esc(s) + ' <button type="button" class="btn btn-xs btn-ghost fmbot-hl-off" data-scope="' + escAttr(s) + '" title="关闭拟人">✕</button></span>').join('')
          : '<span class="muted text-sm">当前无启用拟人的会话（默认标准助手模式）</span>';

        const skillsHtml = skills.length
          ? skills.map((s) => (
              '<tr><td class="mono">' + esc(s.name) + ' <span class="tag tag-muted">v' + esc(s.version || 1) + '</span></td>' +
              '<td>' + esc(s.description || '') + '</td>' +
              '<td class="mono text-xs muted">' + esc(s.author || 'agent') + '</td></tr>'
            )).join('')
          : '<tr><td colspan="3" class="muted">暂无自造技能（可在聊天中让 FM 现场用 forge_skill 生成）</td></tr>';

        const refsHtml = refs.length
          ? refs.slice().reverse().map((r) => (
              '<div style="padding:8px 0;border-bottom:1px solid var(--border-1)">' +
              '<span class="tag tag-muted">' + esc(r.category || 'workflow') + '</span> ' +
              (r.skill_name ? '<span class="mono text-xs">' + esc(r.skill_name) + '</span> ' : '') +
              '<span>' + esc(r.lesson || '') + '</span></div>'
            )).join('')
          : '<div class="muted text-sm">暂无已沉淀进化经验（用 self_improve / improve_skill 后会自动展示在此）</div>';

        const goalsHtml = goals.length
          ? goals.map((g) => (
              '<tr><td class="mono text-xs">' + esc(g.id) + '</td>' +
              '<td><b>' + esc(g.title) + '</b><div class="text-xs muted">' + esc((g.instruction || '').slice(0, 90)) + '</div></td>' +
              '<td>' + toneBadge(g.status === 'active', '进行中', g.status || 'done') + '</td>' +
              '<td class="text-xs">' + esc(g.interval_min) + 'm</td>' +
              '<td>' + (g.status === 'active' ? '<button class="btn btn-xs btn-ghost fmbot-goal-done" data-gid="' + escAttr(g.id) + '" type="button">标完</button>' : '<span class="muted text-xs">已结束</span>') + '</td></tr>'
            )).join('')
          : '<tr><td colspan="5" class="muted">暂无长期盯梢目标</td></tr>';

        const appHtml = pendingApprovals.length
          ? pendingApprovals.map((a) => (
              '<div style="display:flex;justify-content:space-between;align-items:center;padding:8px 0;border-bottom:1px solid var(--border-1)">' +
              '<div><b>' + esc(a.title) + '</b> <span class="mono text-xs muted">' + esc(a.kind) + ' · ' + esc(a.id) + '</span></div>' +
              '<div style="display:flex;gap:6px">' +
              '<button class="btn btn-xs btn-primary fmbot-app-act" data-aid="' + escAttr(a.id) + '" data-ok="1" type="button">批准</button>' +
              '<button class="btn btn-xs btn-ghost fmbot-app-act" data-aid="' + escAttr(a.id) + '" data-ok="0" type="button">拒绝</button>' +
              '</div></div>'
            )).join('')
          : '<div class="muted text-sm">当前无待审批高危操作</div>';

        const tracesHtml = traces.slice(0, 10).map((t) => {
          let stepTools = [];
          try { stepTools = JSON.parse(t.steps_json || '[]').map((s) => s.tool || 'err').filter(Boolean); } catch (_e) {}
          return (
            '<tr><td class="text-xs muted">' + esc(t.created_at ? fmtTime(t.created_at) : '-') + '</td>' +
            '<td><span class="tag tag-muted">' + esc(t.source || '-') + '</span></td>' +
            '<td>' + esc((t.prompt || '').slice(0, 50)) + '</td>' +
            '<td class="mono text-xs">' + esc(stepTools.length ? stepTools.join(' → ') : '直答') + '</td>' +
            '<td class="mono text-xs">' + esc(t.duration_ms || 0) + 'ms</td></tr>'
          );
        }).join('') || '<tr><td colspan="5" class="muted">暂无轨迹</td></tr>';

        mainEl.innerHTML =
          '<div class="card"><div class="card-head"><h3>实时通道与拟人开关双向控制</h3></div><div class="card-body">' +
          '<div style="display:flex;flex-wrap:wrap;gap:12px;margin-bottom:10px;font-size:13px">' +
          '<div><b>QQ 接管私聊：</b><span class="mono">' + esc((c.active_users || []).join(', ') || '无') + '</span></div>' +
          '<div><b>QQ 接管群：</b><span class="mono">' + esc((c.active_groups || []).join(', ') || '无（大群走 18801 代理保护）') + '</span></div>' +
          '<div><b>Matrix 房间：</b><span class="mono">' + esc((c.matrix_active_rooms || []).join(', ') || '无') + '</span></div>' +
          '</div>' +
          '<div style="margin-bottom:10px"><b>已开启拟人模式的作用域：</b>' + scopeChips + '</div>' +
          '<div style="display:flex;gap:8px;flex-wrap:wrap;align-items:center">' +
          '<input class="input input-sm" id="fmbot-hl-scope" placeholder="输入作用域如 qq:private:2822751355 或 matrix:room:!id:matrix.org" style="min-width:340px;flex:1" />' +
          '<button class="btn btn-sm btn-primary" id="fmbot-hl-on" type="button">开启拟人</button>' +
          '<button class="btn btn-sm btn-ghost" id="fmbot-hl-off-btn" type="button">关闭拟人</button>' +
          '</div></div></div>' +

          '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(360px,1fr));gap:16px">' +
          '<div class="card"><div class="card-head"><h3>Muse 自造工具库（SkillForge）</h3></div><div class="card-body">' +
          '<table class="table"><thead><tr><th>技能</th><th>说明</th><th>来源</th></tr></thead><tbody>' + skillsHtml + '</tbody></table>' +
          '</div></div>' +
          '<div class="card"><div class="card-head"><h3>自我改进经验池（Self-Improve）</h3></div><div class="card-body">' + refsHtml + '</div></div>' +
          '</div>' +

          '<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(360px,1fr));gap:16px">' +
          '<div class="card"><div class="card-head"><h3>后台长期盯梢目标（Goals）</h3></div><div class="card-body">' +
          '<table class="table"><thead><tr><th>ID</th><th>目标</th><th>状态</th><th>间隔</th><th>操作</th></tr></thead><tbody>' + goalsHtml + '</tbody></table>' +
          '<div style="display:flex;gap:8px;flex-wrap:wrap;margin-top:12px">' +
          '<input class="input input-sm" id="fmbot-goal-title" placeholder="目标标题" style="width:150px" />' +
          '<input class="input input-sm" id="fmbot-goal-inst" placeholder="执行指令（如定时抓某页并总结通知）" style="flex:1;min-width:180px" />' +
          '<input class="input input-sm" id="fmbot-goal-int" type="number" value="60" style="width:74px" title="间隔分钟" />' +
          '<button class="btn btn-sm btn-primary" id="fmbot-goal-add" type="button">添加目标</button>' +
          '</div></div></div>' +
          '<div class="card"><div class="card-head"><h3>高危操作审批队列（Approvals）</h3></div><div class="card-body">' + appHtml + '</div></div>' +
          '</div>' +

          '<div class="card"><div class="card-head"><h3>在线多端测试台（验证 QQ / Matrix Markdown 与拟人对比）</h3></div><div class="card-body">' +
          '<div style="display:flex;gap:8px;flex-wrap:wrap;align-items:center">' +
          '<select class="select select-sm" id="fmbot-ask-plat" style="width:120px"><option value="qq"' + (st.askPlat === 'qq' ? ' selected' : '') + '>QQ 渠道</option><option value="matrix"' + (st.askPlat === 'matrix' ? ' selected' : '') + '>Matrix 房间</option></select>' +
          '<select class="select select-sm" id="fmbot-ask-hl" style="width:120px"><option value="auto"' + (st.askHl === 'auto' ? ' selected' : '') + '>拟人：按配置</option><option value="true"' + (st.askHl === 'true' ? ' selected' : '') + '>拟人：开启</option><option value="false"' + (st.askHl === 'false' ? ' selected' : '') + '>拟人：关闭</option></select>' +
          '<input class="input input-sm" id="fmbot-ask-text" value="' + escAttr(st.askText) + '" placeholder="直接给 FMBot 下任务测试..." style="flex:1;min-width:240px" />' +
          '<button class="btn btn-sm btn-primary" id="fmbot-ask-btn" type="button"' + (st.asking ? ' disabled' : '') + '>' + (st.asking ? '运行中…' : '发送测试') + '</button>' +
          '</div>' +
          (st.askResult ? '<pre style="margin-top:12px;padding:10px;background:var(--bg-2);border-radius:8px;white-space:pre-wrap;font-size:12px">' + esc(st.askResult.answer || JSON.stringify(st.askResult, null, 2)) + '</pre>' : '') +
          '</div></div>' +

          '<div class="card"><div class="card-head"><h3>最近自主推理轨迹（Traces）</h3></div><div class="card-body">' +
          '<table class="table"><thead><tr><th>时间</th><th>渠道</th><th>输入</th><th>工具链</th><th>耗时</th></tr></thead><tbody>' + tracesHtml + '</tbody></table>' +
          '</div></div>';

        bindEvents();
      }

      function bindEvents() {
        const refBtn = $('#fmbot-refresh-btn', root);
        if (refBtn) refBtn.onclick = () => load(true);
        const tickBtn = $('#fmbot-tick-btn', root);
        if (tickBtn) tickBtn.onclick = async () => {
          if (!canWrite()) { toast('需要管理员权限', 'warn'); return; }
          toast('正在执行自主心跳巡检…', 'info');
          const r = unwrap(await apiPost('/api/v2/fmbot/heartbeat', {}, { timeout: 60000 }));
          toast(r && r.ok ? '心跳完成：处理目标 ' + (r.checked || 0) + ' 项' : '心跳失败', r && r.ok ? 'ok' : 'bad');
          load(false);
        };

        const setHl = async (scope, enabled) => {
          if (!canWrite()) { toast('需要管理员权限', 'warn'); return; }
          if (!scope) { toast('请填写作用域', 'warn'); return; }
          const r = unwrap(await apiPost('/api/v2/fmbot/humanlike', { scope: scope, enabled: enabled }, { timeout: 10000 }));
          toast(r && r.ok ? (enabled ? '已开启拟人：' : '已关闭拟人：') + scope : '操作失败：' + (r && r.error), r && r.ok ? 'ok' : 'bad');
          load(false);
        };
        const hlOn = $('#fmbot-hl-on', root);
        const hlOff = $('#fmbot-hl-off-btn', root);
        const hlInp = $('#fmbot-hl-scope', root);
        if (hlOn) hlOn.onclick = () => setHl((hlInp.value || '').trim(), true);
        if (hlOff) hlOff.onclick = () => setHl((hlInp.value || '').trim(), false);
        root.querySelectorAll('.fmbot-hl-off').forEach((btn) => {
          btn.onclick = () => setHl(btn.getAttribute('data-scope'), false);
        });

        const addG = $('#fmbot-goal-add', root);
        if (addG) addG.onclick = async () => {
          if (!canWrite()) { toast('需要管理员权限', 'warn'); return; }
          const title = ($('#fmbot-goal-title', root).value || '').trim();
          const instruction = ($('#fmbot-goal-inst', root).value || '').trim();
          const interval_min = parseInt($('#fmbot-goal-int', root).value || '60', 10) || 60;
          if (!title || !instruction) { toast('请填写目标标题和执行指令', 'warn'); return; }
          const r = unwrap(await apiPost('/api/v2/fmbot/goals', { title, instruction, interval_min }, { timeout: 10000 }));
          toast(r && r.ok ? '已添加长期盯梢目标' : '添加失败', r && r.ok ? 'ok' : 'bad');
          load(false);
        };

        root.querySelectorAll('.fmbot-goal-done').forEach((btn) => {
          btn.onclick = async () => {
            if (!canWrite()) { toast('需要管理员权限', 'warn'); return; }
            const r = unwrap(await apiPost('/api/v2/fmbot/goals/complete', { id: btn.getAttribute('data-gid') }, { timeout: 10000 }));
            toast(r && r.ok ? '已标记完成' : '操作失败', r && r.ok ? 'ok' : 'bad');
            load(false);
          };
        });

        root.querySelectorAll('.fmbot-app-act').forEach((btn) => {
          btn.onclick = async () => {
            if (!canWrite()) { toast('需要管理员权限', 'warn'); return; }
            const approve = btn.getAttribute('data-ok') === '1';
            const r = unwrap(await apiPost('/api/v2/fmbot/approvals', { id: btn.getAttribute('data-aid'), approve: approve }, { timeout: 20000 }));
            toast(r && r.ok ? (approve ? '已批准执行' : '已拒绝') : '操作失败', r && r.ok ? 'ok' : 'bad');
            load(false);
          };
        });

        const askBtn = $('#fmbot-ask-btn', root);
        if (askBtn) askBtn.onclick = async () => {
          if (!canWrite()) { toast('需要管理员权限', 'warn'); return; }
          st.askPlat = $('#fmbot-ask-plat', root).value;
          st.askHl = $('#fmbot-ask-hl', root).value;
          st.askText = ($('#fmbot-ask-text', root).value || '').trim();
          if (!st.askText) { toast('请输入测试内容', 'warn'); return; }
          st.asking = true;
          paint();
          try {
            const payload = { text: st.askText, conv_key: 'admin_console_test', platform: st.askPlat, is_owner: true };
            if (st.askHl === 'true') payload.humanlike = true;
            if (st.askHl === 'false') payload.humanlike = false;
            st.askResult = unwrap(await apiPost('/api/v2/fmbot/ask', payload, { timeout: 90000 }));
          } catch (err) {
            st.askResult = { ok: false, answer: '请求异常：' + (err.message || err) };
          } finally {
            st.asking = false;
            paint();
            load(false);
          }
        };
      }

      await load(false);
    },
  };
})();
