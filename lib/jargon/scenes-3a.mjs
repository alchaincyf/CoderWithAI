// 第三层 · 后端与接口（21个）
import { C, T, R, P, Cc, dot, box, arrow, arrowQ, pill, fly, server, db, browser, phone, user, check, cross, bar, lock, clock, cl, seg, lerp, ease, easeOut, pulse } from './kit.mjs';

const AB = ['没有它', '有了它'];
const pkt = (t, a, b, x1, y1, x2, y2, f = C.ink, lab) => { if (t < a || t > b) return ''; const u = ease(seg(t, a, b)), x = lerp(x1, x2, u), y = lerp(y1, y2, u); return dot(x, y, 5, f) + (lab ? T(x, y - 9, lab, { a: 'middle', s: 10, c: 'mono', f }) : ''); };

export default {
  'idempotency': { ab: AB, draw(t, on) {
    const Pr = [0.06, 0.2, 0.34];
    const press = Pr.some((p) => t >= p && t < p + 0.05);
    let s = R(12, 66, 80, 34, { r: 17, f: press ? 'var(--blue-hi)' : C.blue }) + T(52, 88, '支付 ¥99', { a: 'middle', f: '#fff', w: 600 }) + T(12, 122, '网卡了，连点3下', { s: 12 });
    s += box(122, 44, 84, 80, '', { r: 10 }) + T(164, 64, '服务端', { a: 'middle', s: 12.5, w: 600, f: C.ink });
    let rec = 0;
    Pr.forEach((p, i) => { s += pkt(t, p + 0.02, p + 0.14, 94, 84, 120, 84, on ? C.blue : C.ink); if (t >= p + 0.14) { if (!on || i === 0) rec++; else if (t < p + 0.34) s += T(164, 104, '已处理过', { a: 'middle', s: 11, f: C.blue }); } });
    for (let i = 0; i < rec; i++) s += box(232 + i * 6, 46 + i * 8, 64, 62, '', { r: 6 }) + T(264 + i * 6, 72 + i * 8, '扣款', { a: 'middle', s: 12 }) + T(264 + i * 6, 92 + i * 8, '¥99', { a: 'middle', s: 13, w: 700, f: C.ink });
    if (t > 0.72) s += on ? pill(12, 172, '点了3下，只扣1次', true) : pill(12, 172, '点了3下，扣了3次 ¥297', false);
    return s;
  } },

  'idempotency-key': { ab: AB, draw(t, on) {
    let s = phone(12, 30, 70, 110) + T(47, 70, '下单', { a: 'middle', s: 12, w: 600, f: C.ink });
    if (on) s += T(47, 92, 'key:', { a: 'middle', c: 'mono', s: 10.5 }) + T(47, 106, 'a7f3', { a: 'middle', c: 'mono', s: 11, w: 700, f: C.blue });
    s += box(118, 40, 80, 64, '服务端', { r: 8, ts: 12 });
    s += box(214, 24, 96, 130, '', { r: 8 }) + T(262, 42, on ? '见过的key' : '订单表', { a: 'middle', s: 11.5, w: 600, f: C.ink });
    const tries = [0.08, 0.42];
    tries.forEach((a, i) => { s += pkt(t, a, a + 0.14, 84, 80, 116, 72, on ? C.blue : C.ink, i ? '重试' : ''); });
    const rows = [];
    if (t > 0.24) rows.push(on ? 'a7f3 → 订单#88' : '订单#88');
    if (t > 0.58 && !on) rows.push('订单#89');
    rows.forEach((r, i) => { s += T(224, 66 + i * 20, r, { c: 'mono', s: 11, f: i ? C.badInk : C.ink, w: 600 }); });
    if (on && t > 0.58) s += T(262, 120, '查到了，不再建单', { a: 'middle', s: 11, f: C.blue, w: 600 });
    if (t > 0.72) s += on ? pill(12, 180, '同一个编号，只算一次', true) : pill(12, 180, '超时重试，多了一张订单', false);
    return s;
  } },

  'exponential-backoff': { ab: ['立刻重试', '指数退避'], draw(t, on) {
    const recover = 0.6;
    let s = server(236, 50, '第三方接口', { w: 76, s: t < recover ? C.bad : C.ink, led: t < recover ? C.bad : C.ok });
    s += T(14, 24, '调用失败后重试的时刻', { s: 12, w: 600, f: C.ink }) + P('M20 150H220', { s: C.gr, sw: 1.2 });
    const times = on ? [0.05, 0.1, 0.2, 0.4, 0.8] : Array.from({ length: 18 }, (_, i) => 0.05 + i * 0.05);
    let okAt = null;
    times.forEach((a) => { if (t > a) { const good = a > recover && (!on || true); s += Cc(20 + a * 200, 150, 4.5, { f: good ? C.blue : on ? C.mute : C.bad }); if (good && okAt === null) okAt = a; } });
    if (on) [[0.05, 0.1], [0.1, 0.2], [0.2, 0.4], [0.4, 0.8]].forEach(([a, b], i) => { if (t > b) s += T(20 + (a + b) * 100, 140, ['1s', '2s', '4s', '8s'][i], { a: 'middle', s: 10, f: C.blue }); });
    if (!on && t > 0.3) s += T(120, 120, '每秒狂敲十几次', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (t > recover) s += T(274, 128, '恢复了', { a: 'middle', s: 11, f: C.ok });
    if (t > 0.86) s += on ? pill(12, 180, '越等越久，不添乱，恢复后一次成功', true) : pill(12, 180, '对方刚恢复，又被重试打趴下', false);
    return s;
  } },

  'jitter': { ab: AB, draw(t, on) {
    let s = T(14, 24, '6个客户端，同样的退避间隔', { s: 12, w: 600, f: C.ink });
    const base = [0.15, 0.4, 0.8], cnt = new Map();
    for (let c = 0; c < 6; c++) { const y = 42 + c * 16; s += T(14, y + 4, `客户端${c + 1}`, { s: 10 }); base.forEach((b) => { const x = b + (on ? ((c * 37 + b * 100) % 17) / 100 - 0.08 : 0); if (t > x) { s += Cc(70 + x * 230, y, 4, { f: on ? C.blue : C.ink }); const k = Math.round(x * 40); cnt.set(k, (cnt.get(k) || 0) + 1); } }); }
    s += P('M70 150H300', { s: C.ink, sw: 1 }) + T(14, 152, '服务器', { s: 10 });
    cnt.forEach((n, k) => { s += R(70 + (k / 40) * 230 - 3, 150 - n * 6, 6, n * 6, { r: 1, f: n >= 4 ? C.bad : C.blue }); });
    if (t > 0.86) s += on ? pill(14, 182, '加点随机数，请求错开了', true) : pill(14, 182, '大家同一刻一起重试，又是一波尖峰', false);
    return s;
  } },

  'rate-limiting': { ab: AB, draw(t, on) {
    let s = user(24, 90) + T(24, 120, '脚本狂刷', { a: 'middle', s: 11 }) + server(236, 56, '服务器', { s: !on && t > 0.5 ? C.bad : C.ink, led: !on && t > 0.5 ? C.bad : C.ok });
    if (on) s += R(150, 44, 8, 90, { r: 3, f: C.blue }) + T(154, 150, '每秒最多5次', { a: 'middle', s: 10.5, f: C.blue });
    let passed = 0, blocked = 0;
    for (let i = 0; i < 20; i++) { const a = i * 0.04, ok = !on || i % 4 === 0; if (t > a + 0.12) ok ? passed++ : blocked++; if (ok) s += pkt(t, a, a + 0.12, 40, 84, 234, 84, C.ink); else { if (t > a && t < a + 0.08) { const u = seg(t, a, a + 0.08); s += dot(lerp(40, 146, u), 84, 4, C.ink); } else if (t >= a + 0.08 && t < a + 0.14) s += T(132, 70, '429', { a: 'middle', c: 'mono', s: 11, w: 700, f: C.badInk }); } }
    s += T(236, 136, `放行 ${passed}`, { c: 'mono', s: 11.5, f: C.ink }) + (on ? T(236, 152, `拒绝 ${blocked}`, { c: 'mono', s: 11.5, f: C.badInk }) : '');
    if (t > 0.8) s += on ? pill(12, 182, '超出的直接拒绝，服务器稳住了', true) : pill(12, 182, '一个人就把服务器刷爆了', false);
    return s;
  } },

  'token-bucket': { draw(t) {
    const cap = 6, rate = 6, burst = [0.3, 0.32, 0.34, 0.36, 0.38, 0.4, 0.42, 0.44];
    let tokens = cap, last = 0, out = [];
    const evs = [...burst, 0.7, 0.85].sort();
    for (const e of evs) { if (e > t) break; tokens = Math.min(cap, tokens + (e - last) * rate); last = e; if (tokens >= 1) { tokens -= 1; out.push([e, true]); } else out.push([e, false]); }
    tokens = Math.min(cap, tokens + (t - last) * rate);
    let s = P('M40 40V140H120V40', { s: C.ink, sw: 1.8 }) + T(80, 160, '令牌桶（最多6个）', { a: 'middle', s: 11 });
    for (let i = 0; i < Math.floor(tokens); i++) s += Cc(58 + (i % 3) * 22, 128 - Math.floor(i / 3) * 22, 8, { f: C.blue });
    s += Cc(80, 30 + ((t * 6) % 1) * 20, 3, { f: C.bline }) + T(130, 30, '匀速往里补', { s: 11 });
    s += T(170, 70, '请求', { s: 11.5, w: 600, f: C.ink });
    out.slice(-8).forEach(([e, ok], i) => { s += T(170 + (i % 4) * 34, 96 + Math.floor(i / 4) * 22, ok ? '放行' : '拒绝', { s: 11, w: 600, f: ok ? C.blue : C.badInk }); });
    if (t > 0.5) s += pill(14, 184, '有存货就能一下放行一批，用完就得等', true);
    return s;
  } },

  'cursor-pagination': { ab: ['页码分页', '游标分页'], draw(t, on) {
    const ins = 0.3;
    let s = T(14, 22, on ? '下一页：从「看到的最后一条」往后取' : '下一页：跳过前10条再取', { s: 12, w: 600, f: C.ink });
    s += box(14, 34, 130, 130, '', { r: 8 }) + T(24, 52, '第1页', { s: 11, w: 600, f: C.ink });
    for (let i = 0; i < 4; i++) s += T(24, 72 + i * 18, `帖子 ${40 - i}`, { c: 'mono', s: 11.5, f: C.ink });
    s += T(24, 150, '…看到 帖子31', { c: 'mono', s: 11, f: C.mute });
    if (t > ins && t < ins + 0.18) s += T(160, 60, '有人新发了1条', { s: 11.5, f: C.blue, w: 600 });
    if (t > 0.55) { s += box(170, 70, 136, 94, '', { r: 8, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn }) + T(180, 88, '第2页', { s: 11, w: 600, f: C.ink }); const first = on ? 30 : 31; for (let i = 0; i < 3; i++) s += T(180, 108 + i * 18, `帖子 ${first - i}`, { c: 'mono', s: 11.5, w: i === 0 && !on ? 700 : 400, f: i === 0 && !on ? C.badInk : C.ink }); if (!on) s += T(270, 108, '重复了', { s: 11, f: C.badInk, w: 600 }); }
    if (t > 0.75) s += on ? pill(14, 184, '数据一直在变，也不重复不漏', true) : pill(14, 184, '新帖把旧帖挤下去，下一页又看到它', false);
    return s;
  } },

  'webhook': { ab: ['不停去问', '对方来通知'], draw(t, on) {
    let s = server(14, 60, '你的服务', { w: 76 }) + server(230, 60, '支付平台', { w: 76 });
    const paid = 0.62;
    if (!on) { for (let i = 0; i < 8; i++) { const a = 0.04 + i * 0.11; s += pkt(t, a, a + 0.05, 92, 80, 228, 80, C.ink) + pkt(t, a + 0.05, a + 0.1, 228, 100, 92, 100, a + 0.05 > paid ? C.blue : C.mute); if (t > a && t < a + 0.1) s += T(160, 56, a + 0.05 > paid ? '付了！' : '付了吗？没有', { a: 'middle', s: 11.5, f: a + 0.05 > paid ? C.blue : C.ink }); } }
    else { s += pkt(t, paid, paid + 0.1, 228, 90, 92, 90, C.blue); if (t > paid) s += T(160, 70, 'POST /webhook：付好了', { a: 'middle', s: 11.5, f: C.blue, w: 600 }); if (t < paid) s += T(160, 70, '等着，不打扰', { a: 'middle', s: 11.5 }); }
    if (t > paid) s += T(268, 140, '用户付款', { a: 'middle', s: 11, f: C.ok });
    if (t > 0.78) s += on ? pill(14, 182, '有事对方主动打过来', true) : pill(14, 182, '每隔几秒问一次，大多白问', false);
    return s;
  } },

  'sse-websocket': { ab: ['SSE', 'WebSocket'], draw(t, on) {
    let s = browser(14, 40, 100, 100, '') + server(220, 64, '服务器', { w: 80 });
    if (!on) { for (let i = 0; i < 6; i++) { const a = 0.06 + i * 0.12; s += pkt(t, a, a + 0.1, 218, 92, 116, 92, C.blue); } s += T(64, 88, '逐字出现…', { a: 'middle', s: 11, f: C.blue }); s += T(167, 50, '服务器 → 浏览器', { a: 'middle', s: 11.5, w: 600, f: C.ink }) + T(167, 172, '单向推，AI流式回答常用', { a: 'middle', s: 11 }); }
    else { for (let i = 0; i < 6; i++) { const a = 0.06 + i * 0.12, out = i % 2; s += out ? pkt(t, a, a + 0.1, 116, 80, 218, 80, C.ink) : pkt(t, a, a + 0.1, 218, 104, 116, 104, C.blue); } s += T(167, 50, '浏览器 ⇄ 服务器', { a: 'middle', s: 11.5, w: 600, f: C.ink }) + T(167, 172, '双向随时说，聊天、协作常用', { a: 'middle', s: 11 }); }
    return s;
  } },

  'backward-compatibility': { ab: AB, draw(t, on) {
    let s = phone(14, 40, 70, 110) + T(49, 62, '旧版App', { a: 'middle', s: 11, w: 600, f: C.ink }) + T(49, 80, 'v1.2', { a: 'middle', c: 'mono', s: 11 });
    s += box(206, 50, 104, 84, '', { r: 8 }) + T(258, 70, '接口 v2', { a: 'middle', s: 12, w: 600, f: C.ink }) + T(258, 92, on ? '新旧格式都认' : '只认新格式', { a: 'middle', s: 11, f: on ? C.blue : C.badInk });
    s += pkt(t, 0.1, 0.35, 86, 96, 204, 92, C.ink, '旧格式');
    if (t > 0.4) s += on ? pkt(t, 0.4, 0.6, 204, 112, 86, 112, C.blue) + (t > 0.6 ? T(49, 112, '正常', { a: 'middle', s: 12, f: C.blue, w: 700 }) : '') : T(150, 128, '400 参数错误', { a: 'middle', c: 'mono', s: 11.5, f: C.badInk, w: 700 });
    if (!on && t > 0.5) s += T(49, 112, '打不开', { a: 'middle', s: 12, f: C.badInk, w: 700 });
    if (t > 0.72) s += on ? pill(14, 182, '没更新的老用户照样能用', true) : pill(14, 182, '没更新App的人全挂了', false);
    return s;
  } },

  'breaking-change': { ab: ['悄悄改了', '标出来'], draw(t, on) {
    let s = box(14, 20, 150, 50, '', { r: 8 }) + T(24, 40, '接口字段', { s: 11 }) + T(24, 60, t > 0.2 ? 'full_name' : 'name', { c: 'mono', s: 13, w: 700, f: t > 0.2 ? C.blue : C.ink });
    if (on && t > 0.2) s += box(180, 20, 126, 50, 'v2.0.0 破坏性变更\n旧字段保留到3月', { r: 8, ts: 10.5, f: C.soft, s: C.bline, tc: C.blue });
    ['网页', 'iOS', '合作方'].forEach((n, i) => { const y = 92 + i * 26, bad = !on && t > 0.35 + i * 0.08; s += box(14, y, 80, 20, n, { r: 5, ts: 11, f: bad ? C.badBg : '#fff', s: bad ? C.badLn : C.ink }); if (bad) s += T(104, y + 14, '读不到name，报错', { s: 11, f: C.badInk }); if (on && t > 0.4 + i * 0.1) s += T(104, y + 14, '收到通知，按期迁移', { s: 11, f: C.blue }); });
    if (t > 0.76) s += on ? pill(14, 184, '提前标出、留过渡期，没人被坑', true) : pill(14, 184, '改个字段名，三个调用方一起崩', false);
    return s;
  } },

  'api-contract': { ab: AB, draw(t, on) {
    let s = box(8, 50, 88, 60, '前端\n要 price: 数字', { r: 8, ts: 11 }) + box(206, 50, 108, 60, '后端\n给 price: "99.00"', { r: 8, ts: 10.5 });
    if (on) s += box(108, 36, 88, 88, '接口契约\nprice: number\n（写成文档）', { r: 8, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue });
    if (!on) { s += pkt(t, 0.1, 0.4, 204, 80, 98, 80, C.ink, '"99.00"'); if (t > 0.42) s += T(54, 136, '¥NaN', { a: 'middle', c: 'mono', s: 14, w: 700, f: C.badInk }) + T(160, 150, '上线后才发现', { a: 'middle', s: 11.5, f: C.badInk }); }
    else if (t > 0.25) s += T(260, 136, '契约测试：不通过', { a: 'middle', s: 11, f: C.badInk, w: 600 }) + T(160, 150, '提交前就被拦下', { a: 'middle', s: 11.5, f: C.blue, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '两边按同一份约定写，对不上当场报错', true) : pill(14, 182, '两边理解不一样，用户看到¥NaN', false);
    return s;
  } },

  'deadline-propagation': { ab: AB, draw(t, on) {
    const nodes = [['用户', 20], ['网关', 100], ['订单', 180], ['库存', 260]];
    let s = nodes.map(([n, x]) => box(x, 60, 56, 32, n, { r: 8, ts: 11.5 })).join('');
    for (let i = 0; i < 3; i++) s += arrow(nodes[i][1] + 56, 76, nodes[i + 1][1], 76);
    const gone = 0.4;
    if (t > gone) s += T(48, 116, '等不及，走了', { a: 'middle', s: 11, f: C.badInk, w: 600 });
    if (on) { s += T(128, 52, '剩2秒', { a: 'middle', s: 10.5, f: C.blue }) + T(208, 52, '剩1.4秒', { a: 'middle', s: 10.5, f: C.blue }) + T(288, 52, '剩0.8秒', { a: 'middle', s: 10.5, f: C.blue }); if (t > gone + 0.05) s += T(288, 116, '超时了，停手', { a: 'middle', s: 11, f: C.blue, w: 600 }); }
    else { const busy = t > 0.2; if (busy) [180, 260].forEach((x) => { s += R(x, 96, 56 * seg(t, 0.2, 0.9), 5, { r: 2, f: C.bad }); }); if (t > gone + 0.05) s += T(240, 124, '还在干，没人要结果了', { a: 'middle', s: 11, f: C.badInk }); }
    if (t > 0.72) s += on ? pill(14, 182, '截止时间跟着请求往下传，一起收手', true) : pill(14, 182, '用户走了，后面还在白干', false);
    return s;
  } },

  'circuit-breaker': { ab: AB, draw(t, on) {
    const fails = Math.min(5, Math.floor(seg(t, 0.05, 0.4) * 6)), open = on && fails >= 5 && t < 0.8, half = on && t >= 0.8;
    let s = box(14, 60, 76, 50, '订单服务', { r: 8, ts: 11.5, f: !on && t > 0.6 ? C.badBg : '#fff', s: !on && t > 0.6 ? C.badLn : C.ink }) + server(232, 58, '推荐服务', { w: 76, s: C.bad, led: C.bad });
    s += P('M92 85H150', { s: C.ink, sw: 1.4 }) + P(open ? 'M150 85L176 70' : 'M150 85H176', { s: open ? C.pen : C.ink, sw: 2.4 }) + P('M176 85H230', { s: C.ink, sw: 1.4 }) + Cc(150, 85, 3, { f: C.ink }) + Cc(176, 85, 3, { f: C.ink });
    if (on) s += T(163, 56, open ? '断开' : half ? '试一个' : '闭合', { a: 'middle', s: 11.5, w: 700, f: open ? C.pen : C.blue });
    s += T(163, 120, `连续失败 ${fails}`, { a: 'middle', c: 'mono', s: 11.5, f: C.ink });
    if (open) s += T(52, 136, '直接用兜底', { a: 'middle', s: 11, f: C.blue }) + T(52, 150, '不再干等', { a: 'middle', s: 11, f: C.blue });
    if (!on && t > 0.6) s += T(52, 136, '线程都卡在', { a: 'middle', s: 11, f: C.badInk }) + T(52, 150, '等它超时', { a: 'middle', s: 11, f: C.badInk });
    if (t > 0.6) s += on ? pill(14, 182, '下游一直挂，先断开，过会再试', true) : pill(14, 182, '下游挂了，上游一起被拖死', false);
    return s;
  } },

  'bulkhead': { ab: AB, draw(t, on) {
    const fill = seg(t, 0.1, 0.5);
    let s = T(14, 24, '处理请求的工人（线程）', { s: 12, w: 600, f: C.ink });
    if (!on) { s += box(14, 40, 200, 60, '', { r: 8 }); for (let i = 0; i < 10; i++) s += Cc(34 + i * 18, 70, 6, { f: i < Math.round(fill * 10) ? C.bad : C.gr }); s += T(230, 66, '慢接口：推荐', { s: 11, f: C.badInk }); if (t > 0.55) s += T(14, 126, '支付来了：没人接', { s: 12, f: C.badInk, w: 700 }); }
    else { s += box(14, 40, 120, 60, '', { r: 8 }) + T(20, 116, '推荐专用（满了）', { s: 11 }); for (let i = 0; i < 6; i++) s += Cc(30 + i * 17, 70, 6, { f: i < Math.round(fill * 6) ? C.bad : C.gr }); s += box(150, 40, 90, 60, '', { r: 8, f: C.soft, s: C.bline }) + T(156, 116, '支付专用', { s: 11, f: C.blue }); for (let i = 0; i < 4; i++) s += Cc(166 + i * 19, 70, 6, { f: t > 0.55 && i === 0 ? C.blue : C.gr }); if (t > 0.55) s += T(14, 140, '支付来了：照常处理', { s: 12, f: C.blue, w: 700 }); }
    if (t > 0.7) s += on ? pill(14, 182, '隔成几舱，一舱进水不淹整船', true) : pill(14, 182, '一个慢接口占满所有工人', false);
    return s;
  } },

  'graceful-shutdown': { ab: AB, draw(t, on) {
    const sig = 0.25;
    let s = server(120, 50, '旧版本', { w: 80, s: t > sig ? C.mute : C.ink });
    if (t > sig && t < sig + 0.12) s += T(160, 40, '收到停机信号', { a: 'middle', s: 11.5, f: C.ink, w: 600 });
    for (let i = 0; i < 3; i++) { const y = 120 + i * 18, done = on ? t > sig + 0.12 + i * 0.1 : false, killed = !on && t > sig + 0.02; s += R(120, y - 8, 80, 12, { r: 3, f: C.gr2 }) + R(120, y - 8, 80 * (done ? 1 : killed ? 0.4 : Math.min(0.9, t / sig * 0.4 + 0.1)), 12, { r: 3, f: killed ? C.bad : done ? C.blue : C.bline }) + T(210, y + 2, killed ? '中断 500' : done ? '完成' : '处理中', { s: 10.5, f: killed ? C.badInk : done ? C.blue : C.mute }); }
    if (on && t > sig) s += T(40, 80, '新请求', { a: 'middle', s: 11 }) + T(40, 96, '→ 新版本', { a: 'middle', s: 11, f: C.blue });
    if (t > 0.72) s += on ? pill(14, 186, '不接新活，手上的做完再停', true) : pill(14, 186, '一发布，正在付款的人报错', false);
    return s;
  } },

  'readiness-vs-liveness-probe': { ab: ['存活探针', '就绪探针'], draw(t, on) {
    let s = box(14, 60, 70, 50, '调度器', { r: 8, ts: 11.5 }) + server(220, 54, '服务实例', { w: 86, s: C.ink });
    if (!on) {
      s += pkt(t, 0.05, 0.15, 86, 78, 218, 78, C.ink) + T(150, 70, '还活着吗？', { a: 'middle', s: 11 });
      if (t > 0.2 && t < 0.5) s += T(262, 130, '卡死，没回应', { a: 'middle', s: 11, f: C.badInk, w: 600 });
      if (t > 0.5) s += T(262, 130, '重启它', { a: 'middle', s: 12, f: C.blue, w: 700 });
      if (t > 0.6) s += pill(14, 182, '问不通就重启', true);
    } else {
      s += pkt(t, 0.05, 0.15, 86, 78, 218, 78, C.ink) + T(150, 70, '能接流量吗？', { a: 'middle', s: 11 });
      if (t > 0.18 && t < 0.5) s += T(262, 130, '还在预热缓存', { a: 'middle', s: 11, f: C.badInk, w: 600 }) + T(150, 100, '先不派活', { a: 'middle', s: 11, f: C.mute });
      if (t > 0.5) s += T(262, 130, '准备好了', { a: 'middle', s: 12, f: C.blue, w: 700 }) + pkt(t, 0.55, 0.65, 20, 140, 218, 100, C.blue);
      if (t > 0.6) s += pill(14, 182, '没准备好就不派流量，不重启', true);
    }
    return s;
  } },

  'stateless': { ab: ['有状态', '无状态'], draw(t, on) {
    let s = user(24, 90) + box(70, 66, 56, 40, '分发', { r: 8, ts: 11 });
    [0, 1, 2].forEach((i) => { s += server(178, 20 + i * 54, `服务器${i + 1}`, { w: 74, h: 44 }); });
    if (!on) s += T(270, 46, '登录信息', { s: 10.5, f: C.badInk }) + T(270, 60, '只在这台', { s: 10.5, f: C.badInk });
    else s += T(30, 140, '每个请求自带', { s: 11, f: C.blue }) + T(30, 156, '登录令牌', { s: 11, f: C.blue });
    s += pkt(t, 0.05, 0.2, 126, 80, 176, 42, C.ink, '登录') + pkt(t, 0.45, 0.6, 126, 86, 176, 96, on ? C.blue : C.ink, '下一步');
    if (t > 0.62) s += on ? T(290, 104, '照常', { s: 12, f: C.blue, w: 700 }) : T(14, 140, '请重新登录', { s: 12, f: C.badInk, w: 700 });
    if (t > 0.72) s += on ? pill(14, 184, '哪台都能接，加机器很容易', true) : pill(14, 184, '换了一台服务器，就不认识你了', false);
    return s;
  } },

  'dead-letter-queue': { ab: AB, draw(t, on) {
    let s = T(14, 24, '消息队列', { s: 12, w: 600, f: C.ink }) + R(14, 36, 200, 30, { r: 6, f: '#fff', s: C.ink, sw: 1.2 }) + box(240, 34, 70, 34, '处理', { r: 8, ts: 11.5 });
    const tries = Math.min(on ? 3 : 9, Math.floor(seg(t, 0.05, 0.7) * 10));
    const poison = !on || tries < 3;
    for (let i = 0; i < 6; i++) { const isP = i === 5; if (isP && !poison) continue; s += R(20 + i * 32, 42, 26, 18, { r: 3, f: isP ? C.bad : on && t > 0.5 ? C.blue : C.gr }); }
    s += T(220, 90, `坏消息重试 ${tries} 次`, { a: 'middle', c: 'mono', s: 11.5, f: C.badInk });
    if (on && tries >= 3) s += box(100, 110, 140, 44, '死信队列\n留着慢慢查', { r: 8, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk }) + R(208, 124, 22, 14, { r: 3, f: C.bad });
    if (!on && t > 0.5) s += T(110, 120, '后面的消息全卡住', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (t > 0.76) s += on ? pill(14, 182, '失败3次挪走，队列继续跑', true) : pill(14, 182, '一条坏消息反复重试，堵死整条队列', false);
    return s;
  } },

  'delivery-semantics': { draw(t) {
    const rows = [['最多一次', '发一次，丢了就丢了', ['✓', '✓', '丢']], ['至少一次', '没确认就重发，可能重复', ['✓', '✓✓', '✓']], ['恰好一次', '重发＋去重，结果只算一次', ['✓', '✓', '✓']]];
    let s = T(14, 22, '同样发3条消息，三种保证', { s: 12, w: 600, f: C.ink });
    rows.forEach(([n, d, res], i) => { const y = 44 + i * 44; s += T(14, y + 4, n, { s: 12.5, w: 700, f: C.ink }) + T(14, y + 22, d, { s: 10.5 }); res.forEach((r, k) => { if (t > 0.1 + k * 0.15 + i * 0.05) s += box(196 + k * 38, y - 10, 32, 26, r, { r: 6, ts: 11, f: r === '丢' || r === '✓✓' ? C.badBg : C.soft, s: r === '丢' || r === '✓✓' ? C.badLn : C.bline, tc: r === '丢' || r === '✓✓' ? C.badInk : C.blue }); }); });
    if (t > 0.7) s += pill(14, 182, '扣款要恰好一次；统计浏览量至少一次就行', true);
    return s;
  } },

  'outbox-pattern': { ab: AB, draw(t, on) {
    let s = box(14, 40, 100, 90, '', { r: 8 }) + T(64, 58, '同一个事务', { a: 'middle', s: 11, f: on ? C.blue : C.mute });
    s += box(24, 66, 80, 24, '订单表 +1', { r: 5, ts: 11 });
    if (on) s += box(24, 96, 80, 24, '发件箱 +1', { r: 5, ts: 11, f: C.soft, s: C.blue, tc: C.blue });
    s += box(224, 66, 86, 40, '消息队列', { r: 8, ts: 11.5 });
    if (!on) { const fail = t > 0.3; s += P('M114 86H222', { s: fail ? C.bad : C.ink, sw: 1.4, dash: fail ? '4 4' : undefined }); if (fail) s += cross(168, 86) + T(168, 120, '网络断了，没发出去', { a: 'middle', s: 11, f: C.badInk }); }
    else { s += box(130, 130, 80, 28, '后台搬运', { r: 6, ts: 11 }); s += pkt(t, 0.3, 0.45, 104, 108, 140, 134, C.blue) + pkt(t, 0.5, 0.7, 210, 140, 260, 108, C.blue); if (t > 0.7) s += check(296, 120); }
    if (t > 0.75) s += on ? pill(14, 182, '订单和「要发的消息」一起存，再慢慢发', true) : pill(14, 182, '订单建好了，发货通知没发出去', false);
    return s;
  } },
};
