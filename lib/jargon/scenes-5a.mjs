// 第五层 · 架构与代码质量（25个）
import { C, T, R, P, Cc, dot, box, arrow, pill, server, db, user, check, cross, bar, cl, seg, lerp, ease } from './kit.mjs';

const AB = ['没有它', '有了它'];
const file = (x, y, name, o = {}) => box(x, y, o.w ?? 60, o.h ?? 26, name, { r: 4, ts: o.ts ?? 10, f: o.f, s: o.s, tc: o.tc });

export default {
  'separation-of-concerns': { ab: AB, draw(t, on) {
    let s = '';
    if (!on) { s += box(14, 30, 160, 120, '', { r: 8 }) + T(24, 48, 'page.js（1800行）', { c: 'mono', s: 11, w: 600, f: C.ink }); ['界面', '校验', '调接口', '存数据库', '发邮件'].forEach((l, i) => { s += R(24 + (i % 2) * 70, 60 + Math.floor(i / 2) * 26, 64, 20, { r: 4, f: [C.soft, C.badBg, C.paper, C.gr2, C.soft][i] }) + T(56 + (i % 2) * 70, 74 + Math.floor(i / 2) * 26, l, { a: 'middle', s: 10.5, f: C.ink }); }); if (t > 0.4) s += T(190, 80, '改个按钮颜色', { s: 11.5 }) + T(190, 98, '要翻1800行', { s: 11.5, f: C.badInk, w: 600 }); }
    else ['界面', '校验', '接口', '数据', '通知'].forEach((l, i) => { const k = ease(seg(t, 0.05 + i * 0.06, 0.3 + i * 0.06)); s += box(lerp(110, 14 + i * 60, k), lerp(70, 50, k), 54, 50, l, { r: 8, ts: 12, f: C.soft, s: C.blue, tc: C.blue }); });
    if (on && t > 0.5) s += T(14, 130, '要改界面，只打开界面那一个', { s: 12, f: C.blue });
    if (t > 0.72) s += on ? pill(14, 182, '每件事一个地方', true) : pill(14, 182, '什么都搅在一起', false);
    return s;
  } },

  'coupling-cohesion': { ab: ['高耦合低内聚', '低耦合高内聚'], draw(t, on) {
    const G = [[60, 70], [160, 70], [260, 70]];
    let s = '';
    G.forEach(([x, y], g) => { s += Cc(x, y, 40, { f: 'none', s: C.gr, sw: 1.2 }); for (let i = 0; i < 4; i++) { const a = i * Math.PI / 2 + g, px = x + Math.cos(a) * 18, py = y + Math.sin(a) * 18; s += Cc(px, py, 5, { f: on ? [C.blue, C.ok, C.bad][g] : [C.blue, C.ok, C.bad][(i + g) % 3] }); } });
    if (!on) { for (let k = 0; k < 7; k++) s += P(`M${G[k % 3][0] + 18} ${70 + (k % 2 ? 18 : -18)}L${G[(k + 1) % 3][0] - 18} ${70 + (k % 2 ? -18 : 18)}`, { s: C.bad, sw: 1, op: 0.7 }); }
    else s += P('M100 70H120M200 70H220', { s: C.blue, sw: 1.6 });
    s += T(14, 140, on ? '同类的放一起，模块之间只连一根线' : '每个模块里什么都有，互相扯着', { s: 12, f: on ? C.blue : C.badInk });
    if (t > 0.6) s += on ? pill(14, 182, '改一个模块，不牵动别的', true) : pill(14, 182, '牵一发而动全身', false);
    return s;
  } },

  'leaky-abstraction': { draw(t) {
    let s = box(60, 30, 200, 50, 'ORM：「像操作对象一样操作数据库」', { r: 8, ts: 11.5, f: C.soft, s: C.blue, tc: C.blue });
    s += R(60, 96, 200, 50, { r: 8, f: C.paper }) + T(160, 126, '底下其实是SQL', { a: 'middle', s: 11.5 });
    if (t > 0.3) s += P('M150 80Q146 90 152 96', { s: C.bad, sw: 2 }) + T(178, 92, '漏了', { s: 11, f: C.badInk, w: 700 });
    if (t > 0.45) s += T(14, 168, 'for循环里访问 user.posts：悄悄发了1000条SQL', { s: 11.5, f: C.badInk });
    return s;
  } },

  'yagni': { ab: AB, draw(t, on) {
    let s = T(14, 22, '需求：做一个导出CSV按钮', { s: 12, w: 600, f: C.ink });
    if (!on) { ['导出CSV', '以后可能要Excel', '也许要PDF', '插件系统', '导出模板配置'].forEach((l, i) => { if (t > 0.08 + i * 0.1) s += box(14 + (i % 3) * 100, 40 + Math.floor(i / 3) * 40, 92, 30, l, { r: 6, ts: 10.5, f: i ? C.paper : '#fff', s: i ? C.gr : C.ink, tc: i ? C.mute : C.ink, dash: i ? '4 3' : undefined }); }); if (t > 0.6) s += T(14, 140, '花了一周，后面四个从没用上', { s: 12, f: C.badInk }); }
    else { s += box(14, 40, 92, 30, '导出CSV', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); if (t > 0.3) s += T(14, 100, '半天做完上线；真要Excel时再加', { s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '只做现在需要的', true) : pill(14, 182, '为想象中的未来付了真实的成本', false);
    return s;
  } },

  'rule-of-three': { draw(t) {
    let s = T(14, 22, '同样的代码出现……', { s: 12, w: 600, f: C.ink });
    [['第1次', '直接写'], ['第2次', '忍一下，复制'], ['第3次', '现在抽成函数']].forEach(([n, d], i) => { if (t < 0.08 + i * 0.2) return; const y = 40 + i * 36; s += box(14, y, 60, 28, n, { r: 6, ts: 11.5 }) + T(86, y + 18, d, { s: 12, f: i === 2 ? C.blue : C.ink, w: i === 2 ? 600 : 400 }); });
    if (t > 0.7) s += pill(14, 182, '看到三个例子，才知道真正的共同点是什么', true);
    return s;
  } },

  'technical-debt': { ab: ['只借不还', '边借边还'], draw(t, on) {
    let s = T(14, 22, '每加一个功能要几天', { s: 12, w: 600, f: C.ink });
    for (let i = 0; i < 10; i++) { if (t < i / 12) continue; const h = on ? 30 + (i % 3) * 4 : 20 + i * 11; s += R(20 + i * 28, 150 - h, 20, h, { r: 3, f: on ? C.blue : i > 5 ? C.bad : C.ink }); }
    s += P('M14 150H306', { s: C.ink, sw: 1 });
    s += T(14, 168, on ? '每次留一点时间重构，速度一直稳' : '捷径越积越多，越来越慢', { s: 11.5, f: on ? C.blue : C.badInk });
    return s;
  } },

  'code-smell': { draw(t) {
    const smells = [['一个函数300行', 30, 40], ['参数有9个', 180, 40], ['到处复制粘贴', 30, 90], ['注释说「别动这里」', 180, 90]];
    let s = '';
    smells.forEach(([l, x, y], i) => { if (t < 0.08 + i * 0.14) return; s += box(x, y, 130, 34, l, { r: 8, ts: 11.5, f: C.badBg, s: C.badLn, tc: C.badInk }); });
    if (t > 0.65) s += T(14, 156, '还没出bug，但闻着不对：迟早出事', { s: 12, f: C.ink });
    if (t > 0.75) s += pill(14, 182, '异味是提示你该重构的信号', true);
    return s;
  } },

  'refactoring': { draw(t) {
    const k = ease(seg(t, 0.2, 0.6));
    let s = T(14, 22, '内部结构变了', { s: 12, w: 600, f: C.ink });
    for (let i = 0; i < 6; i++) { const x0 = 30 + ((i * 47) % 120), y0 = 40 + ((i * 29) % 70), x1 = 30 + (i % 3) * 44, y1 = 44 + Math.floor(i / 3) * 40; s += R(lerp(x0, x1, k), lerp(y0, y1, k), 36, 30, { r: 4, f: C.soft, s: C.blue, sw: 1 }); }
    s += box(200, 40, 106, 30, '测试：全部通过', { r: 6, ts: 11, f: C.soft, s: C.bline, tc: C.blue });
    s += box(200, 84, 106, 30, '用户看到的：没变', { r: 6, ts: 11 });
    if (t > 0.7) s += pill(14, 182, '只动结构不动行为，每一步都有测试兜底', true);
    return s;
  } },

  'shotgun-surgery': { ab: AB, draw(t, on) {
    let s = T(14, 22, '需求：会员价从9折改成85折', { s: 12, w: 600, f: C.ink });
    const files = ['cart.js', 'order.js', 'email.js', 'invoice.js', 'admin.js', 'app.swift', 'report.sql', 'api.js'];
    if (!on) files.forEach((f, i) => { const hit = t > 0.1 + i * 0.07; s += file(14 + (i % 4) * 74, 40 + Math.floor(i / 4) * 36, f, { f: hit ? C.badBg : '#fff', s: hit ? C.badLn : C.ink, tc: hit ? C.badInk : C.ink }); });
    else { files.slice(0, 4).forEach((f, i) => { s += file(14 + i * 74, 40, f); }); s += file(14, 90, 'pricing.js', { w: 80, f: t > 0.2 ? C.soft : '#fff', s: C.blue, tc: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '规则只写在一处，改一个文件', true) : pill(14, 182, '改一个规则动了8个文件，还漏了一个', false);
    return s;
  } },

  'dependency-injection': { ab: ['内部自己创建', '从外面传进来'], draw(t, on) {
    let s = box(110, 40, 100, 70, '', { r: 8 }) + T(160, 62, '下单服务', { a: 'middle', s: 12, w: 600, f: C.ink });
    if (!on) s += box(126, 76, 68, 26, 'new 真支付()', { r: 5, ts: 9.5, f: C.badBg, s: C.badLn, tc: C.badInk }) + T(160, 140, '测试时也会真扣钱，换不掉', { a: 'middle', s: 12, f: C.badInk });
    else { const real = t < 0.5; s += box(14, 60, 76, 30, real ? '真支付' : '假支付', { r: 6, ts: 11, f: real ? '#fff' : C.soft, s: real ? C.ink : C.blue, tc: real ? C.ink : C.blue }) + arrow(92, 75, 108, 75); s += T(160, 140, real ? '线上：传真支付进去' : '测试：传假支付进去', { a: 'middle', s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '用什么由外面决定，好测也好换', true) : pill(14, 182, '依赖焊死在里面', false);
    return s;
  } },

  'composition-over-inheritance': { ab: ['层层继承', '组合拼装'], draw(t, on) {
    let s = '';
    if (!on) { ['动物', '会飞的动物', '会飞会游的动物', '会飞会游会叫的…'].forEach((l, i) => { s += box(14 + i * 20, 24 + i * 34, 150, 26, l, { r: 6, ts: 11 }); if (i) s += P(`M${24 + i * 20} ${24 + i * 34}V${50 + (i - 1) * 34}`, { s: C.ink, sw: 1 }); }); if (t > 0.5) s += T(306, 34, '企鹅：会游不会飞', { a: 'end', s: 11.5, f: C.badInk }) + T(306, 52, '放哪一层？', { a: 'end', s: 11.5, f: C.badInk, w: 600 }); }
    else { s += box(110, 30, 100, 40, '企鹅', { r: 8, ts: 13 }); [['游泳', true], ['走路', true], ['飞行', false]].forEach(([l, has], i) => { s += box(20 + i * 100, 100, 80, 30, l, { r: 6, ts: 11.5, f: has ? C.soft : C.paper, s: has ? C.blue : C.gr, tc: has ? C.blue : C.mute, dash: has ? undefined : '4 3' }); if (has && t > 0.2 + i * 0.1) s += P(`M${60 + i * 100} 100L160 70`, { s: C.blue, sw: 1.2 }); }); }
    if (t > 0.72) s += on ? pill(14, 182, '需要什么能力就装上什么', true) : pill(14, 182, '继承树越长越歪', false);
    return s;
  } },

  'hexagonal-architecture': { draw(t) {
    const hex = (cx, cy, r) => 'M' + Array.from({ length: 6 }, (_, i) => { const a = Math.PI / 3 * i; return `${(cx + r * Math.cos(a)).toFixed(1)} ${(cy + r * Math.sin(a)).toFixed(1)}`; }).join('L') + 'Z';
    let s = P(hex(160, 92, 70), { f: C.paper, s: C.ink, sw: 1.4 }) + P(hex(160, 92, 36), { f: C.soft, s: C.blue, sw: 1.4 }) + T(160, 96, '核心业务', { a: 'middle', s: 11.5, w: 600, f: C.blue });
    const plugs = [['网页', 50, 40], ['App', 270, 40], ['MySQL', 50, 150], ['短信', 270, 150]];
    plugs.forEach(([l, x, y], i) => { if (t < 0.1 + i * 0.1) return; const swap = l === 'MySQL' && t > 0.6; s += box(x - 32, y - 12, 64, 24, swap ? 'Postgres' : l, { r: 6, ts: 10.5, f: swap ? C.soft : '#fff', s: swap ? C.blue : C.ink, tc: swap ? C.blue : C.ink }); });
    if (t > 0.6) s += T(160, 182, '换数据库，核心一行不改', { a: 'middle', s: 11.5, f: C.blue, w: 600 });
    return s;
  } },

  'modular-monolith': { draw(t) {
    let s = R(14, 30, 292, 110, { r: 12, f: 'none', s: C.ink, sw: 1.6 }) + T(24, 48, '一个应用、一次部署', { s: 11.5, w: 600, f: C.ink });
    ['用户', '订单', '支付', '库存'].forEach((m, i) => { s += box(24 + i * 70, 60, 62, 64, m, { r: 8, ts: 12, f: C.soft, s: C.blue, tc: C.blue }); });
    if (t > 0.3) s += arrow(86, 92, 94, 92, { s: C.ink }) + T(160, 160, '模块之间只走公开接口，不偷看彼此的表', { a: 'middle', s: 11.5 });
    if (t > 0.6) s += pill(14, 182, '先这样分好，真有需要再拆成微服务', true);
    return s;
  } },

  'bounded-context': { draw(t) {
    let s = R(14, 30, 140, 110, { r: 10, f: C.paper }) + T(24, 48, '销售部门', { s: 11.5, w: 600 }) + R(166, 30, 140, 110, { r: 10, f: C.paper }) + T(176, 48, '仓储部门', { s: 11.5, w: 600 });
    s += box(30, 62, 108, 30, '「商品」', { r: 6, ts: 12 }) + box(182, 62, 108, 30, '「商品」', { r: 6, ts: 12 });
    if (t > 0.3) s += T(30, 112, '价格、图片、卖点', { s: 11, f: C.blue }) + T(182, 112, '重量、库位、批次', { s: 11, f: C.blue });
    if (t > 0.6) s += pill(14, 182, '同一个词在不同部门是两回事，各建各的模型', true);
    return s;
  } },

  'side-effect': { ab: ['有副作用', '没有副作用'], draw(t, on) {
    let s = box(110, 50, 100, 60, '算总价()', { r: 8, ts: 12 });
    s += arrow(40, 80, 108, 80) + T(40, 72, '购物车', { s: 11 }) + arrow(212, 80, 280, 80) + T(244, 72, '¥158', { s: 11.5, f: C.blue, w: 600 });
    if (!on && t > 0.3) [['顺手清空了购物车', 30, 140], ['顺手发了封邮件', 170, 140]].forEach(([l, x, y]) => { s += P(`M160 112L${x + 40} ${y - 14}`, { s: C.bad, sw: 1.2, dash: '3 3' }) + T(x, y, l, { s: 11.5, f: C.badInk, w: 600 }); });
    if (on && t > 0.3) s += T(160, 140, '只算数，别的什么都没碰', { a: 'middle', s: 12, f: C.blue });
    if (t > 0.72) s += on ? pill(14, 182, '调用它不会有意外', true) : pill(14, 182, '只想算个数，购物车没了', false);
    return s;
  } },

  'pure-function': { draw(t) {
    let s = box(110, 40, 100, 50, '加价(100)', { r: 8, ts: 12, f: C.soft, s: C.blue, tc: C.blue });
    [0.1, 0.35, 0.6].forEach((a, i) => { if (t > a) s += T(160, 116 + i * 20, `第${i + 1}次调用 → 120`, { a: 'middle', c: 'mono', s: 11.5, f: C.ink }); });
    if (t > 0.7) s += pill(14, 182, '同样输入永远同样输出，不碰外面任何东西', true);
    return s;
  } },

  'immutability': { ab: ['原地修改', '生成新的'], draw(t, on) {
    let s = T(14, 22, '两个页面共用一份「用户资料」', { s: 12, w: 600, f: C.ink });
    if (!on) { s += box(110, 40, 100, 40, '昵称：小王', { r: 8, ts: 12, tc: t > 0.35 ? C.badInk : C.ink }); if (t > 0.35) s += T(160, 100, 'A页面直接改成「花叔」', { a: 'middle', s: 11.5 }) + T(160, 120, 'B页面没打算改，也跟着变了', { a: 'middle', s: 11.5, f: C.badInk, w: 600 }); }
    else { s += box(40, 40, 100, 40, '昵称：小王', { r: 8, ts: 12 }); if (t > 0.35) s += arrow(142, 60, 176, 60) + box(180, 40, 100, 40, '昵称：花叔', { r: 8, ts: 12, f: C.soft, s: C.blue, tc: C.blue }) + T(160, 110, '旧的原样保留，谁要新的拿新的', { a: 'middle', s: 11.5, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '改了谁、什么时候改的，都清清楚楚', true) : pill(14, 182, '一处修改，别处莫名其妙变了', false);
    return s;
  } },

  'magic-number': { ab: AB, draw(t, on) {
    let s = T(14, 22, '代码里写着：', { s: 12, f: C.ink });
    s += R(14, 34, 292, 50, { r: 6, f: '#1f2128' });
    if (!on) s += T(24, 56, 'if (days > 86400 * 7) ...', { c: 'mono', s: 12, f: '#e9e7e0' }) + T(24, 74, 'price * 0.87', { c: 'mono', s: 12, f: '#f0b45a' });
    else s += T(24, 56, 'if (秒数 > 一周的秒数) ...', { c: 'mono', s: 12, f: '#e9e7e0' }) + T(24, 74, 'price * 会员折扣  // 2026运营定', { c: 'mono', s: 12, f: '#9fb4ff' });
    if (t > 0.4) s += on ? T(14, 110, '一看就懂，改折扣也只改一处', { s: 12, f: C.blue }) : T(14, 110, '0.87是什么？谁定的？还有几处写了0.87？', { s: 12, f: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '给数字起个名字', true) : pill(14, 182, '来历不明的数字', false);
    return s;
  } },

  'feature-creep': { draw(t) {
    const feats = ['记笔记', '标签', '协作', '日历', '聊天', 'AI助手', '记账', '社区'];
    const n = Math.min(8, Math.floor(seg(t, 0.05, 0.7) * 9));
    let s = T(14, 22, '初衷：一个简单的笔记App', { s: 12, w: 600, f: C.ink });
    feats.slice(0, n).forEach((f, i) => { s += box(14 + (i % 4) * 74, 40 + Math.floor(i / 4) * 36, 66, 28, f, { r: 6, ts: 11, f: i ? C.badBg : C.soft, s: i ? C.badLn : C.blue, tc: i ? C.badInk : C.blue }); });
    if (t > 0.75) s += T(14, 136, '最初那个「简单」没了', { s: 12, f: C.badInk, w: 600 });
    return s;
  } },

  'conways-law': { draw(t) {
    let s = T(14, 22, '三个团队做一个产品', { s: 12, w: 600, f: C.ink });
    [['前端组', 40], ['后端组', 140], ['数据组', 240]].forEach(([n, x], i) => { s += user(x + 10, 60) + user(x + 30, 60) + T(x + 20, 86, n, { a: 'middle', s: 11 }); if (t > 0.35) s += box(x - 4, 110, 48, 36, ['前端', '后端', '数据'][i], { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); if (t > 0.35 && i < 2) s += P(`M${x + 44} 128H${x + 96}`, { s: C.blue, sw: 1.2 }); });
    if (t > 0.6) s += T(14, 172, '系统切成三块，接口正好画在团队之间', { s: 11.5, f: C.blue });
    return s;
  } },

  'hyrums-law': { draw(t) {
    let s = box(14, 30, 140, 70, '接口文档：\n返回用户列表\n（没说顺序）', { r: 8, ts: 11 });
    s += box(176, 30, 130, 70, '实际上：\n恰好按注册\n时间排序', { r: 8, ts: 11, f: C.paper });
    if (t > 0.35) s += T(14, 126, '有人的代码默认取「第一个」当最早注册的', { s: 11.5, f: C.ink });
    if (t > 0.55) s += T(14, 148, '你改了排序：他们全挂了', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += pill(14, 182, '用的人够多，任何行为都会被依赖', false);
    return s;
  } },

  'galls-law': { ab: ['一开始就做复杂', '从简单长起来'], draw(t, on) {
    let s = '';
    if (!on) { s += box(60, 30, 200, 100, '', { r: 10, f: C.badBg, s: C.badLn }); for (let i = 0; i < 12; i++) s += Cc(80 + (i % 6) * 32, 60 + Math.floor(i / 6) * 40, 9, { f: '#fff', s: C.badLn, sw: 1 }); if (t > 0.5) s += T(160, 150, '设计了两年，上线第一天就跑不起来', { a: 'middle', s: 12, f: C.badInk }); }
    else { const n = Math.min(4, 1 + Math.floor(seg(t, 0.05, 0.7) * 4)); for (let i = 0; i < n; i++) s += Cc(160, 80, 14 + i * 14, { f: 'none', s: C.blue, sw: 1.4 }); s += T(160, 84, '能用', { a: 'middle', s: 11, f: C.blue, w: 600 }); s += T(160, 150, '每一圈都是在「能用」的基础上加的', { a: 'middle', s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '能用的复杂系统都是这样长出来的', true) : pill(14, 182, '从零开始设计的复杂系统很少能用', false);
    return s;
  } },

  'chestertons-fence': { ab: ['直接拆', '先问为什么'], draw(t, on) {
    let s = T(14, 22, '代码里有一段奇怪的 sleep(200)', { s: 12, w: 600, f: C.ink });
    s += R(80, 50, 160, 12, { r: 3, f: '#a57b4b' }) + R(96, 40, 8, 40, { f: '#a57b4b' }) + R(216, 40, 8, 40, { f: '#a57b4b' });
    if (!on && t > 0.3) s += cross(160, 56, C.bad, 1.4) + T(160, 110, '删掉了：第三方接口开始限流封号', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (on && t > 0.3) s += T(160, 110, '查提交记录：为了避开对方每秒5次的限流', { a: 'middle', s: 11.5, f: C.blue }) + T(160, 130, '留着，并补上注释', { a: 'middle', s: 12, f: C.blue, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '弄清楚为什么在那，再决定拆不拆', true) : pill(14, 182, '看不懂就拆，拆了才知道它挡着什么', false);
    return s;
  } },

  'postels-law': { draw(t) {
    let s = box(110, 50, 100, 60, '你的服务', { r: 8, ts: 12 });
    s += T(14, 40, '收到的', { s: 11, w: 600 }) + ['"2026-12-04"', '"2026/12/4"', '" 2026-12-04 "'].map((v, i) => T(14, 62 + i * 18, v, { c: 'mono', s: 10.5, f: C.ink })).join('');
    if (t > 0.3) s += arrow(96, 80, 108, 80) + check(160, 130) + T(170, 134, '都能认', { s: 11, f: C.blue });
    if (t > 0.5) s += arrow(212, 80, 232, 80) + T(236, 40, '发出的', { s: 11, w: 600 }) + T(236, 84, '"2026-12-04"', { c: 'mono', s: 10.5, f: C.blue, w: 600 }) + T(236, 102, '只用标准格式', { s: 10.5, f: C.blue });
    if (t > 0.72) s += pill(14, 182, '接收宽容，发出严格', true);
    return s;
  } },

  'second-system-effect': { draw(t) {
    let s = box(14, 50, 90, 60, '第一版\n简单，成功了', { r: 8, ts: 11, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.25) { s += arrow(108, 80, 136, 80); const k = seg(t, 0.25, 0.6); s += box(140, lerp(60, 30, k), lerp(80, 166, k), lerp(40, 100, k), '第二版\n把想过的全塞进来', { r: 8, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk }); }
    if (t > 0.65) s += T(14, 160, '延期一年，最后还不如第一版', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.75) s += pill(14, 182, '第二版最容易过度设计', false);
    return s;
  } },
};
