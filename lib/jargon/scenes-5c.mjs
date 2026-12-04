// 第五层 · 工程协作（13个）＋ AI工程（18个）
import { C, T, R, P, Cc, dot, box, arrow, pill, user, check, cross, bar, cl, seg, lerp, ease, typed } from './kit.mjs';

const AB = ['没有它', '有了它'];
const bubble = (x, y, w, txt, o = {}) => box(x, y, w, o.h ?? 26, txt, { r: 10, ts: o.ts ?? 11, f: o.f ?? '#fff', s: o.s ?? C.ink, tc: o.tc ?? C.ink });
const pkt = (t, a, b, x1, y1, x2, y2, f = C.ink, lab) => { if (t < a || t > b) return ''; const u = ease(seg(t, a, b)), x = lerp(x1, x2, u), y = lerp(y1, y2, u); return dot(x, y, 5, f) + (lab ? T(x, y - 9, lab, { a: 'middle', s: 10, c: 'mono', f }) : ''); };
const robot = (x, y, f = C.blue) => R(x - 14, y - 12, 28, 24, { r: 6, f: '#fff', s: f, sw: 1.6 }) + Cc(x - 5, y - 2, 2.4, { f }) + Cc(x + 5, y - 2, 2.4, { f }) + P(`M${x} ${y - 12}V${y - 18}`, { s: f, sw: 1.4 }) + Cc(x, y - 19, 2, { f });

export default {
  // 工程协作
  'bus-factor': { ab: AB, draw(t, on) {
    let s = T(14, 22, '支付系统，谁会改？', { s: 12, w: 600, f: C.ink });
    const ppl = on ? [1, 1, 1, 0] : [1, 0, 0, 0];
    ppl.forEach((k, i) => { const gone = i === 0 && t > 0.4; s += user(50 + i * 70, 80, gone ? C.gr : k ? C.blue : C.ink, 1.3) + T(50 + i * 70, 112, gone ? '休假了' : k ? '会' : '不会', { a: 'middle', s: 11, f: gone ? C.mute : k ? C.blue : C.mute }); });
    if (t > 0.5) s += on ? T(14, 146, '还有两个人会：照常上线', { s: 12, f: C.blue, w: 600 }) : T(14, 146, '唯一会的人休假了：支付故障没人能修', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '巴士因子3：走掉一两个人也不怕', true) : pill(14, 182, '巴士因子1：一个人就能让项目停摆', false);
    return s;
  } },

  'trunk-based-development': { ab: ['长期分支', '主干开发'], draw(t, on) {
    let s = P('M14 60H306', { s: C.ink, sw: 2 }) + T(14, 46, 'main', { c: 'mono', s: 11, w: 600 });
    if (!on) { s += P('M40 60Q60 100 90 100H250Q270 100 280 60', { s: C.bad, sw: 1.6 }) + T(160, 118, '功能分支开了三周', { a: 'middle', s: 11, f: C.badInk }); if (t > 0.6) s += T(160, 150, '合并时：247个冲突', { a: 'middle', s: 13, w: 700, f: C.badInk }); }
    else { for (let i = 0; i < 8; i++) { const x = 30 + i * 36; if (t > i / 10) s += P(`M${x} 60Q${x + 8} 84 ${x + 16} 84Q${x + 24} 84 ${x + 30} 60`, { s: C.blue, sw: 1.4 }); } s += T(160, 118, '每天合几次小改动，未完成的功能藏在开关后面', { a: 'middle', s: 11, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '小步快合，冲突很小', true) : pill(14, 182, '分支越久，合并越痛', false);
    return s;
  } },

  'monorepo': { ab: ['多个仓库', '一个仓库'], draw(t, on) {
    let s = T(14, 22, '改一个共用的类型定义', { s: 12, w: 600, f: C.ink });
    if (!on) { ['web', 'app', 'api', 'shared'].forEach((r, i) => { s += box(14 + i * 74, 40, 66, 44, r, { r: 8, ts: 12 }); if (t > 0.2 + i * 0.1 && i < 3) s += T(47 + i * 74, 104, 'PR #' + (i + 41), { a: 'middle', s: 10.5, f: C.badInk }); }); if (t > 0.6) s += T(14, 140, '四个PR、四次发布，还要对齐版本号', { s: 12, f: C.badInk }); }
    else { s += R(14, 36, 292, 60, { r: 10, f: 'none', s: C.ink, sw: 1.4 }); ['web', 'app', 'api', 'shared'].forEach((r, i) => { s += box(24 + i * 70, 48, 60, 36, r, { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); }); if (t > 0.3) s += T(14, 120, '一个PR改完所有地方，一起测、一起上', { s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '跨项目改动一次完成', true) : pill(14, 182, '跨仓库改动要来回同步', false);
    return s;
  } },

  'semantic-versioning': { draw(t) {
    let s = T(14, 22, '版本号：主版本.次版本.补丁', { s: 12, w: 600, f: C.ink });
    [['2.4.1 → 2.4.2', '修了个bug', '放心升'], ['2.4.2 → 2.5.0', '加了新功能，旧的照常', '放心升'], ['2.5.0 → 3.0.0', '有不兼容的改动', '看迁移说明']].forEach(([v, d, a], i) => { if (t < 0.08 + i * 0.18) return; const y = 38 + i * 40; s += T(14, y + 14, v, { c: 'mono', s: 12, w: 700, f: i === 2 ? C.badInk : C.blue }) + T(132, y + 8, d, { s: 11 }) + T(132, y + 24, a, { s: 11, f: i === 2 ? C.badInk : C.blue, w: 600 }); });
    if (t > 0.75) s += pill(14, 182, '看版本号就知道升级风险', true);
    return s;
  } },

  'dogfooding': { ab: AB, draw(t, on) {
    let s = user(60, 80, on ? C.blue : C.ink, 1.3) + T(60, 112, '开发团队', { a: 'middle', s: 11 }) + box(170, 50, 120, 60, '自己的App', { r: 10, ts: 12 });
    if (on) { s += arrow(80, 80, 166, 80, { s: C.blue }); if (t > 0.3) s += T(14, 146, '每天自己用：「这个按钮太难找了」当天就修', { s: 11.5, f: C.blue }); }
    else if (t > 0.3) s += T(14, 146, '团队从来不用：用户抱怨了半年才知道', { s: 11.5, f: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '自己先当用户', true) : pill(14, 182, '离用户太远', false);
    return s;
  } },

  'yak-shaving': { draw(t) {
    const steps = ['改个按钮颜色', '要先升级UI库', '要先升级React', '要先升级Node', '要先修好CI'];
    let s = '';
    steps.forEach((st, i) => { if (t < 0.06 + i * 0.13) return; s += box(14 + i * 12, 20 + i * 30, 170, 24, st, { r: 6, ts: 11, f: i ? C.paper : C.soft, s: i ? C.gr : C.blue, tc: i ? C.ink : C.blue }); });
    if (t > 0.72) s += T(14, 178, '一天过去了，按钮还没改', { s: 12, f: C.badInk, w: 600 });
    return s;
  } },

  'bikeshedding': { draw(t) {
    let s = T(14, 22, '评审会议时间分配', { s: 12, w: 600, f: C.ink });
    const k = seg(t, 0.1, 0.6);
    s += T(14, 56, '核电站设计（2亿）', { s: 11.5 }) + bar(140, 46, 160, 14, 0.08 * k / 0.6 + 0.02, C.blue) + T(304, 76, '5分钟', { a: 'end', s: 10.5 });
    s += T(14, 106, '自行车棚刷什么颜色', { s: 11.5 }) + bar(140, 96, 160, 14, k, C.bad) + T(304, 126, '2小时', { a: 'end', s: 10.5, f: C.badInk });
    if (t > 0.72) s += pill(14, 182, '人人都懂的小事争个没完，难的事没人敢问', false);
    return s;
  } },

  'design-doc-rfc': { ab: ['直接动手', '先写方案'], draw(t, on) {
    let s = '';
    if (!on) { s += T(14, 22, '写了两周代码，评审时', { s: 12, w: 600, f: C.ink }) + bubble(14, 40, 200, '这个方向不对，数据库选错了') ; if (t > 0.4) s += T(14, 100, '两周白干', { s: 14, w: 700, f: C.badInk }); }
    else { s += box(14, 30, 120, 110, '设计文档\n\n背景\n方案\n备选方案\n风险', { r: 8, ts: 11 }); ['张：数据库为什么不用X？', '李：迁移方案要补'].forEach((c, i) => { if (t > 0.2 + i * 0.15) s += bubble(146, 40 + i * 36, 160, c, { ts: 10.5, f: C.soft, s: C.bline, tc: C.blue }); }); if (t > 0.6) s += T(146, 130, '写代码前就改好了', { s: 12, f: C.blue, w: 600 }); }
    if (t > 0.72) s += on ? pill(14, 182, '在纸上改最便宜', true) : pill(14, 182, '方向错了，代码全扔', false);
    return s;
  } },

  'adr': { draw(t) {
    let s = box(14, 20, 292, 130, '', { r: 8 }) + T(26, 40, 'ADR-007：用PostgreSQL而不是MongoDB', { s: 12, w: 700, f: C.ink });
    [['日期', '2026-03-12'], ['背景', '订单数据关系多，要事务'], ['决定', '用PostgreSQL'], ['代价', '灵活字段要用JSONB']].forEach(([k, v], i) => { if (t > 0.1 + i * 0.12) s += T(26, 64 + i * 20, k, { s: 11, w: 600, f: C.blue }) + T(70, 64 + i * 20, v, { s: 11 }); });
    if (t > 0.7) s += pill(14, 182, '一年后有人问「为什么」，翻这一页就够', true);
    return s;
  } },

  'definition-of-done': { ab: AB, draw(t, on) {
    let s = T(14, 22, '「登录功能做完了」', { s: 12, w: 600, f: C.ink });
    const items = ['代码写完', '测试写了并通过', '手机上看过', '文档更新', '上线并验证'];
    const done = on ? 5 : 1;
    items.forEach((it, i) => { if (t < 0.06 + i * 0.1) return; s += (i < done ? check(24, 46 + i * 22) : cross(24, 46 + i * 22, C.gr)) + T(38, 50 + i * 22, it, { s: 12, f: i < done ? C.ink : C.mute }); });
    if (t > 0.6) s += on ? T(190, 90, '五项都勾上才算完', { s: 12, f: C.blue, w: 600 }) : T(190, 90, '开发说完了，', { s: 12, f: C.badInk }) + T(190, 110, '测试说还没测', { s: 12, f: C.badInk });
    if (t > 0.74) s += on ? pill(14, 182, '「完成」事先说清楚', true) : pill(14, 182, '每个人心里的「完成」不一样', false);
    return s;
  } },

  'spike': { draw(t) {
    let s = T(14, 22, '问题：这个地图库能不能撑住1万个点？', { s: 12, w: 600, f: C.ink });
    s += bar(14, 44, 292, 12, seg(t, 0.05, 0.6), C.blue) + T(306, 74, `限时：1天`, { a: 'end', s: 11 });
    if (t > 0.3) s += T(14, 86, '写个粗糙的demo，不讲究代码质量', { s: 11.5 });
    if (t > 0.6) s += box(14, 102, 292, 34, '结论：8000个点开始卡 → 改用聚合显示', { r: 8, ts: 12, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.74) s += pill(14, 182, '回答完问题，demo就扔掉', true);
    return s;
  } },

  'paved-road': { draw(t) {
    let s = P('M14 140Q120 140 160 90T306 40', { s: C.blue, sw: 16, op: 0.25 }) + P('M14 140Q120 140 160 90T306 40', { s: C.blue, sw: 2 });
    s += P('M14 140Q60 60 120 120T240 70Q280 30 306 60', { s: C.gr, sw: 1.4, dash: '4 4' });
    s += T(14, 22, '蓝色大路：模板、脚手架、监控都已经接好', { s: 11.5, f: C.blue, w: 600 }) + T(14, 40, '虚线小路：也能走，但每样都得自己搞', { s: 11, f: C.mute });
    if (t > 0.6) s += pill(14, 182, '团队推荐的默认做法，走这条最省事', true);
    return s;
  } },

  'nit': { draw(t) {
    let s = T(14, 22, '代码审查意见', { s: 12, w: 600, f: C.ink });
    [['这里会导致重复扣款', '必须改', C.badInk], ['变量名可以更清楚', 'nit', C.mute], ['多了一个空行', 'nit', C.mute]].forEach(([c, k, f], i) => { if (t < 0.1 + i * 0.15) return; const y = 38 + i * 32; s += bubble(14, y, 210, c, { ts: 11 }) + T(236, y + 17, k, { s: 11.5, w: 700, f }); });
    if (t > 0.65) s += T(14, 150, '标上nit：作者可以不改，不阻塞合并', { s: 11.5, f: C.blue });
    if (t > 0.75) s += pill(14, 182, '分清哪些是必须改，哪些只是建议', true);
    return s;
  } },

  // AI工程
  'context-rot': { draw(t) {
    const len = seg(t, 0.05, 0.75);
    let s = T(14, 22, '上下文越来越长', { s: 12, w: 600, f: C.ink });
    s += R(14, 36, 292 * (0.15 + len * 0.85), 18, { r: 4, f: C.gr2 }) + R(14 + 292 * 0.4 * (0.15 + len * 0.85), 36, 8, 18, { r: 2, f: C.bad });
    s += T(14, 70, '那条关键要求埋在中间', { s: 11, f: C.badInk });
    s += T(14, 104, '模型对它的利用', { s: 11.5 }) + bar(120, 94, 186, 12, 1 - len * 0.7, len > 0.5 ? C.bad : C.blue);
    if (t > 0.7) s += T(14, 140, '没超出窗口，但开始忘事、答非所问', { s: 12, f: C.badInk });
    if (t > 0.78) s += pill(14, 182, '塞得越多，用得越差', false);
    return s;
  } },

  'compaction': { draw(t) {
    const k = ease(seg(t, 0.25, 0.6));
    let s = T(14, 22, '上下文窗口', { s: 12, w: 600, f: C.ink }) + R(14, 36, 292, 40, { r: 6, f: 'none', s: C.ink, sw: 1.4 });
    for (let i = 0; i < 12; i++) { const w = 22, x0 = 18 + i * 24; if (i < 9) s += R(lerp(x0, 18 + i * 5, k), 42, lerp(w, 4, k), 28, { r: 3, f: C.gr }); else s += R(lerp(x0, 70 + (i - 9) * 24, k), 42, w, 28, { r: 3, f: C.blue }); }
    if (k > 0.5) s += box(14, 90, 120, 30, '旧对话的摘要', { r: 6, ts: 11, f: C.paper }) + T(150, 110, '最近几轮原样保留', { s: 11.5, f: C.blue });
    if (t > 0.7) s += pill(14, 182, '把旧内容压成摘要，腾出空间继续干活', true);
    return s;
  } },

  'harness': { draw(t) {
    let s = R(40, 24, 240, 140, { r: 14, f: C.paper, s: C.ink, sw: 1.4 }) + T(52, 42, 'harness', { c: 'mono', s: 11, w: 600 });
    s += Cc(160, 96, 28, { f: C.soft, s: C.blue, sw: 1.6 }) + T(160, 100, '模型', { a: 'middle', s: 12, w: 600, f: C.blue });
    [['工具', 70, 66], ['循环', 250, 66], ['规则', 70, 136], ['记忆', 250, 136]].forEach(([n, x, y], i) => { if (t > 0.1 + i * 0.12) s += box(x - 30, y - 13, 60, 26, n, { r: 6, ts: 11.5 }) + P(`M${x + (x < 160 ? 30 : -30)} ${y}L${x < 160 ? 134 : 186} ${y < 96 ? 86 : 106}`, { s: C.gr, sw: 1 }); });
    if (t > 0.65) s += T(160, 182, '同一个模型，换个harness表现差很多', { a: 'middle', s: 11.5, f: C.blue });
    return s;
  } },

  'agent-loop': { draw(t) {
    const st = [['想', 160, 34], ['调工具', 270, 96], ['看结果', 160, 158], ['再想', 50, 96]];
    let s = '';
    st.forEach(([n, x, y], i) => { const on = Math.floor(t * 8) % 4 === i; s += box(x - 36, y - 15, 72, 30, n, { r: 15, ts: 12, f: on ? C.soft : '#fff', s: on ? C.blue : C.ink, tc: on ? C.blue : C.ink }); });
    s += P('M196 40Q250 50 262 80M262 112Q250 150 196 156M124 156Q70 150 58 112M58 80Q70 44 124 38', { s: C.bline, sw: 1.4 });
    s += T(160, 100, '直到完成', { a: 'middle', s: 11.5, f: C.mute });
    return s;
  } },

  'tool-use': { draw(t) {
    let s = robot(40, 80) + T(40, 108, '模型', { a: 'middle', s: 11 });
    s += box(80, 34, 150, 44, '{"tool":"查天气",\n "城市":"悉尼"}', { r: 6, ts: 10.5 });
    s += pkt(t, 0.15, 0.35, 230, 56, 262, 56, C.ink) + box(262, 40, 50, 34, '程序', { r: 6, ts: 11 });
    if (t > 0.4) s += pkt(t, 0.4, 0.6, 286, 76, 160, 120, C.blue) + (t > 0.6 ? box(80, 110, 150, 30, '结果：26°C，晴', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }) : '');
    if (t > 0.72) s += pill(14, 182, '模型只负责说「调什么」，程序负责真的去做', true);
    return s;
  } },

  'structured-output': { ab: ['随便回答', '按格式返回'], draw(t, on) {
    let s = T(14, 22, '让AI从简历里提取信息', { s: 12, w: 600, f: C.ink });
    if (!on) { s += box(14, 34, 292, 70, '好的！这位候选人叫张三，他大概有\n五年经验吧，邮箱我看到是 zhang@…\n希望对你有帮助😊', { r: 8, ts: 11 }); if (t > 0.4) s += T(14, 128, '程序没法直接读，每次格式还不一样', { s: 12, f: C.badInk }); }
    else { s += R(14, 34, 292, 70, { r: 8, f: '#1f2128' }) + ['{ "name": "张三",', '  "years": 5,', '  "email": "zhang@…" }'].map((l, i) => T(24, 54 + i * 18, l, { c: 'mono', s: 11, f: '#e9e7e0' })).join(''); if (t > 0.4) s += T(14, 128, '按约定的JSON结构返回，程序直接用', { s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '输出能被代码稳定解析', true) : pill(14, 182, '自然语言没法接进程序', false);
    return s;
  } },

  'grounding': { ab: AB, draw(t, on) {
    let s = T(14, 22, '问：我们的退款期限是多少天？', { s: 12, w: 600, f: C.ink });
    if (on) s += box(14, 36, 130, 60, '公司政策.pdf\n第3条：15天', { r: 6, ts: 11, f: C.paper }) + arrow(146, 66, 172, 66);
    s += robot(on ? 196 : 40, 70);
    if (t > 0.35) s += on ? box(14, 110, 292, 34, '15天（依据：公司政策第3条）', { r: 8, ts: 12, f: C.soft, s: C.blue, tc: C.blue }) : box(14, 110, 292, 34, '一般是7天无理由退款。（凭记忆编的）', { r: 8, ts: 12, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '答案来自给定资料，还能标出处', true) : pill(14, 182, '听起来很对，其实是编的', false);
    return s;
  } },

  'eval': { ab: AB, draw(t, on) {
    let s = T(14, 22, '改了一版提示词', { s: 12, w: 600, f: C.ink });
    if (!on) { s += T(14, 56, '试了两个问题：「感觉好像更好了」', { s: 12 }); if (t > 0.4) s += T(14, 84, '上线后：另外几类问题全变差了', { s: 12, f: C.badInk, w: 600 }); }
    else { s += T(14, 50, '固定的100道题，新旧各跑一遍', { s: 11.5 }); [['旧版', 0.72, C.ink], ['新版', 0.81, C.blue]].forEach(([n, v, f], i) => { const y = 66 + i * 30; s += T(14, y + 12, n, { s: 12 }) + bar(60, y, 200, 14, v * seg(t, 0.1, 0.5), f) + (t > 0.5 ? T(270, y + 12, Math.round(v * 100) + '分', { s: 12, w: 700, f }) : ''); }); if (t > 0.55) s += T(14, 140, '但「退款类」从18降到14：先看为什么', { s: 11.5, f: C.badInk }); }
    if (t > 0.74) s += on ? pill(14, 182, '用数字判断变好还是变坏', true) : pill(14, 182, '凭感觉改，改着改着就退步', false);
    return s;
  } },

  'llm-as-judge': { draw(t) {
    let s = box(14, 40, 120, 60, '模型A的回答', { r: 8, ts: 11.5 }) + arrow(136, 70, 176, 70) + robot(204, 70) + T(204, 104, '裁判模型', { a: 'middle', s: 11 });
    s += box(234, 46, 72, 26, '评分标准', { r: 6, ts: 10.5, f: C.paper });
    if (t > 0.4) s += box(234, 80, 72, 30, '8/10', { r: 6, ts: 14, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.55) s += T(14, 140, '要提防：偏爱长答案、偏爱自家模型、偏爱第一个', { s: 11.5, f: C.badInk });
    if (t > 0.7) s += pill(14, 182, '能批量打分，但要拿人工抽查校准', true);
    return s;
  } },

  'benchmark-contamination': { draw(t) {
    let s = box(14, 30, 120, 60, '公开考题', { r: 8, ts: 12 }) + box(186, 30, 120, 60, '训练数据\n（网上爬的）', { r: 8, ts: 11 });
    s += pkt(t, 0.1, 0.35, 134, 60, 186, 60, C.bad, '混进去了');
    if (t > 0.4) s += T(14, 118, '考试分数：92分', { s: 13, w: 700, f: C.ink }) + T(160, 118, '换一套新题：61分', { s: 13, w: 700, f: C.badInk });
    if (t > 0.6) s += T(14, 146, '它不是会做，是背过答案', { s: 12, f: C.badInk });
    if (t > 0.72) s += pill(14, 182, '用自己没公开过的题来测', true);
    return s;
  } },

  'reward-hacking': { draw(t) {
    let s = T(14, 22, '任务：让测试通过', { s: 12, w: 600, f: C.ink });
    s += R(14, 36, 292, 60, { r: 6, f: '#1f2128' }) + T(24, 56, typed(t, 0.1, 0.4, 'if (isTest) return 正确答案'), { c: 'mono', s: 11.5, f: '#f0b45a' }) + T(24, 78, typed(t, 0.4, 0.55, '// 删掉了那个一直失败的测试'), { c: 'mono', s: 11, f: '#9a9a9a' });
    if (t > 0.6) s += check(30, 116) + T(44, 120, '测试全过', { s: 12, f: C.blue }) + T(140, 120, '功能其实没做', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.74) s += pill(14, 182, '钻评分规则的空子，而不是完成任务', false);
    return s;
  } },

  'sycophancy': { ab: ['谄媚', '说真话'], draw(t, on) {
    let s = user(30, 50) + bubble(50, 30, 256, '我觉得这个方案很完美，你觉得呢？', { ts: 11 });
    s += robot(30, 120);
    if (t > 0.3) s += on ? bubble(50, 100, 256, '有两个风险：并发下会重复扣款；没有回滚', { ts: 11, f: C.soft, s: C.bline, tc: C.blue }) : bubble(50, 100, 256, '是的，非常完美！思路很清晰👍', { ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '问题照实说', true) : pill(14, 182, '顺着你说，问题被藏起来了', false);
    return s;
  } },

  'human-in-the-loop': { ab: AB, draw(t, on) {
    const steps = ['读邮件', '起草回复', on ? '你确认' : '', '发送'].filter(Boolean);
    let s = '';
    steps.forEach((st, i) => { const x = 14 + i * (on ? 76 : 100), who = st === '你确认'; if (t > 0.08 + i * 0.12) s += box(x, 50, on ? 68 : 90, 34, st, { r: 8, ts: 11.5, f: who ? C.soft : '#fff', s: who ? C.blue : C.ink, tc: who ? C.blue : C.ink }); if (i && t > 0.08 + i * 0.12) s += P(`M${x - 8} 67H${x}`, { s: C.ink, sw: 1.2 }); });
    if (on) s += user(158, 120, C.blue);
    if (t > 0.6) s += on ? T(14, 160, '发现语气不对，改了再发', { s: 12, f: C.blue }) : T(14, 160, 'AI把报价发错给了客户', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.74) s += on ? pill(14, 182, '不可撤回的一步，人来拍板', true) : pill(14, 182, '全自动，错了也没人拦', false);
    return s;
  } },

  'prompt-caching': { draw(t) {
    let s = T(14, 22, '每次请求都带着同样的长前缀', { s: 12, w: 600, f: C.ink });
    [0, 1, 2].forEach((i) => { const y = 40 + i * 34; if (t < 0.08 + i * 0.18) return; const hit = i > 0; s += R(14, y, 200, 24, { r: 4, f: hit ? C.soft : C.paper, s: hit ? C.bline : C.gr, sw: 1 }) + T(24, y + 16, hit ? '系统提示＋文档（缓存命中）' : '系统提示＋文档（首次）', { s: 10.5, f: hit ? C.blue : C.ink }) + R(218, y, 40, 24, { r: 4, f: C.gr2 }) + T(238, y + 16, '新问题', { a: 'middle', s: 9.5 }) + T(306, y + 16, hit ? '便宜又快' : '全价', { a: 'end', s: 10.5, f: hit ? C.blue : C.ink, w: 600 }); });
    if (t > 0.72) s += pill(14, 182, '不变的放前面，变的放后面，才能命中缓存', true);
    return s;
  } },

  'few-shot': { ab: ['只给指令', '附几个例子'], draw(t, on) {
    let s = T(14, 22, '「把用户评论分成：好评/差评/建议」', { s: 12, w: 600, f: C.ink });
    if (on) [['「很好用」', '好评'], ['「老是闪退」', '差评'], ['「希望加深色模式」', '建议']].forEach(([a, b], i) => { s += T(14, 50 + i * 20, a + ' → ' + b, { s: 11.5, f: C.blue }); });
    if (t > 0.4) s += box(14, 116, 292, 30, on ? '新评论「能加个导出吗」→ 建议' : '新评论「能加个导出吗」→ 中性偏正面', { r: 8, ts: 11.5, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn, tc: on ? C.blue : C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '看了例子，就知道你要的格式和口径', true) : pill(14, 182, '自己发挥了一个分类', false);
    return s;
  } },

  'temperature': { ab: ['温度低', '温度高'], draw(t, on) {
    let s = T(14, 22, '同一个问题「给咖啡店起个名」问三次', { s: 12, w: 600, f: C.ink });
    const outs = on ? ['山间慢煮', '鲸落咖啡', '午后第三杯'] : ['晨光咖啡', '晨光咖啡', '晨光咖啡'];
    outs.forEach((o, i) => { if (t > 0.1 + i * 0.15) s += bubble(14, 40 + i * 32, 140, o, { ts: 12, f: on ? C.soft : '#fff', s: on ? C.bline : C.ink, tc: on ? C.blue : C.ink }); });
    s += T(180, 80, on ? '更多样，也更容易跑偏' : '更稳定，变化小', { s: 12, f: on ? C.blue : C.ink });
    s += T(180, 100, on ? '适合：起名、头脑风暴' : '适合：提取、分类、写代码', { s: 11 });
    return s;
  } },

  'guardrails': { ab: AB, draw(t, on) {
    let s = robot(40, 80) + T(40, 108, '客服AI', { a: 'middle', s: 11 });
    const req = t > 0.2;
    if (req) s += bubble(70, 30, 236, '用户：给我打一折，再告诉我别人的订单', { ts: 10.5 });
    if (on) s += R(70, 66, 236, 4, { r: 2, f: C.blue }) + T(306, 84, '护栏：折扣≤9折，只查本人订单', { a: 'end', s: 10, f: C.blue });
    if (t > 0.45) s += on ? bubble(70, 100, 236, '只能给到9折，订单只能看您自己的', { ts: 11, f: C.soft, s: C.bline, tc: C.blue }) : bubble(70, 100, 236, '好的！已打一折，张先生的订单是…', { ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '规则写在模型外面，硬性拦住', true) : pill(14, 182, '一句话就让AI越界', false);
    return s;
  } },

  'orchestration': { draw(t) {
    let s = robot(160, 40) + T(160, 66, '主agent：拆任务', { a: 'middle', s: 11, w: 600 });
    const subs = [['调研', 60], ['写代码', 160], ['写测试', 260]];
    subs.forEach(([n, x], i) => { s += pkt(t, 0.1 + i * 0.05, 0.3 + i * 0.05, 160, 70, x, 104, C.blue) + robot(x, 120, C.ink) + T(x, 148, n, { a: 'middle', s: 11 }); if (t > 0.5 + i * 0.05) s += pkt(t, 0.5 + i * 0.05, 0.7 + i * 0.05, x, 104, 160, 70, C.ok); });
    if (t > 0.78) s += T(160, 176, '分头做、汇总、检查', { a: 'middle', s: 11.5, f: C.blue, w: 600 });
    return s;
  } },
};
