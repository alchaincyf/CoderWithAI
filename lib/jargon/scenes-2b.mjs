// 第二层 · 性能（18个）
import { C, T, R, P, Cc, dot, box, arrow, pill, fly, server, db, browser, user, check, cross, bar, clock, cl, seg, lerp, ease, easeOut, pulse } from './kit.mjs';

const AB = ['没有它', '有了它'];

export default {
  'latency-vs-throughput': { ab: ['低延迟', '高吞吐'], draw(t, on) {
    let s = T(14, 22, on ? '4条车道，每辆车跑3秒' : '1条车道，每辆车跑1秒', { s: 12, w: 600, f: C.ink });
    const lanes = on ? 4 : 1, trip = on ? 0.42 : 0.14, gap = on ? 0.14 : 0.14;
    for (let l = 0; l < lanes; l++) { const y = 46 + l * 24; s += R(20, y, 280, 18, { r: 4, f: C.gr2 }); }
    let arrived = 0;
    for (let l = 0; l < lanes; l++) for (let k = 0; k < 8; k++) {
      const st = k * gap + l * 0.02, u = (t - st) / trip;
      if (u >= 1) arrived++;
      else if (u > 0) s += R(20 + u * 260, 49 + l * 24, 22, 12, { r: 3, f: on ? C.blue : C.ink });
    }
    s += T(20, 168, '单辆车要多久（延迟）', { s: 11.5 }) + T(160, 168, on ? '3秒' : '1秒', { c: 'mono', s: 13, w: 700, f: C.ink });
    s += T(20, 186, '到了多少辆（吞吐）', { s: 11.5 }) + T(160, 186, String(arrived), { c: 'mono', s: 13, w: 700, f: on ? C.blue : C.ink });
    return s;
  } },

  'tail-latency-p99': { ab: ['只看平均', '看p99'], draw(t, on) {
    const vals = Array.from({ length: 100 }, (_, i) => (i < 97 ? 80 + ((i * 37) % 60) : [1600, 1900, 2100][i - 97]));
    let s = T(14, 22, '100个请求的耗时', { s: 12, w: 600, f: C.ink });
    const n = Math.floor(seg(t, 0.02, 0.6) * 100), bins = new Array(12).fill(0);
    vals.slice(0, n).forEach((v) => { bins[Math.min(11, Math.floor(v / 200))]++; });
    bins.forEach((c, i) => { s += R(20 + i * 24, 140 - Math.min(c, 60) * 1.6, 18, Math.min(c, 60) * 1.6, { r: 2, f: i >= 8 ? (on ? C.bad : C.gr) : on ? C.gr : C.blue }); });
    s += P('M16 140H310', { s: C.ink, sw: 1.2 }) + T(20, 156, '0', { s: 10.5 }) + T(300, 156, '2.4秒', { a: 'end', s: 10.5 });
    if (t > 0.6) s += on ? T(310, 60, 'p99 = 1.9秒', { a: 'end', s: 15, w: 800, f: C.badInk }) + T(310, 78, '最慢那1%，等了快2秒', { a: 'end', s: 11 }) : T(310, 60, '平均 = 150ms', { a: 'end', s: 15, w: 800, f: C.blue }) + T(310, 78, '看起来很快', { a: 'end', s: 11 });
    if (t > 0.72) s += on ? pill(14, 182, '每100个人里，总有人卡2秒', false) : pill(14, 182, '平均值把慢的人藏起来了', false);
    return s;
  } },

  'cold-start': { ab: ['冷启动', '热启动'], draw(t, on) {
    const req = 0.1, boot = on ? 0 : 0.36, done = req + boot + 0.08;
    let s = user(30, 90) + server(150, 56, '云函数', { s: on || t > req + boot ? C.ink : C.gr, led: on || t > req + boot ? C.ok : C.gr });
    s += fly(t, req - 0.06, req, 44, 84, 148, 84, 5, C.ink);
    if (!on && t > req && t < req + boot) { s += T(185, 136, '启动中…', { a: 'middle', s: 12, f: C.badInk, w: 600 }) + bar(150, 142, 70, 5, seg(t, req, req + boot), C.bad); }
    s += fly(t, done, done + 0.08, 148, 96, 44, 96, 5, C.blue);
    s += T(240, 70, '等了', { s: 11.5 }) + T(240, 92, `${(cl((Math.min(t, done + 0.08) - req) / 0.52) * (on ? 0.4 : 2.0)).toFixed(1)}秒`, { c: 'mono', s: 16, w: 700, f: on ? C.blue : C.badInk });
    if (t > 0.7) s += on ? pill(14, 180, '已经醒着，马上回应', true) : pill(14, 180, '闲了一阵，第一个请求要等它开机', false);
    return s;
  } },

  'hot-path': { ab: ['优化冷门代码', '优化热路径'], draw(t, on) {
    const paths = [['登录', 3], ['列表渲染', 82], ['导出', 2], ['搜索', 13]];
    let s = T(14, 22, '用户时间都花在哪', { s: 12, w: 600, f: C.ink });
    const imp = seg(t, 0.3, 0.6);
    paths.forEach(([n, pct], i) => {
      const y = 38 + i * 28, target = on ? i === 1 : i === 2, w = pct * 2.2 * (target ? 1 - 0.5 * imp : 1);
      s += T(14, y + 13, n, { s: 12, f: C.ink }) + R(76, y, Math.max(3, w), 16, { r: 4, f: i === 1 ? C.bad : C.gr }) + T(82 + Math.max(3, w), y + 13, pct + '%', { s: 11 });
      if (target && t > 0.3) s += T(300, y + 13, '优化了一半', { a: 'end', s: 11, f: C.blue, w: 600 });
    });
    const total = 100 - (on ? 41 : 1) * imp;
    s += T(14, 166, `总耗时：${total.toFixed(0)}%`, { c: 'mono', s: 13, w: 700, f: on ? C.blue : C.ink });
    if (t > 0.7) s += on ? pill(14, 184, '先改最常跑的那段，效果最大', true) : pill(14, 184, '把2%的代码改快一半，没人感觉得到', false);
    return s;
  } },

  'n-plus-1-query': { ab: AB, draw(t, on) {
    let s = box(12, 20, 86, 140, '', { r: 8 }) + T(55, 40, '文章列表', { a: 'middle', s: 12, w: 600, f: C.ink });
    const rows = [58, 76, 94, 112, 130, 148];
    s += db(236, 50, '数据库', { w: 66, h: 76 });
    let q = 0;
    if (t > 0.04) { q++; s += fly(t, 0.04, 0.14, 100, 40, 232, 70, 5, on ? C.blue : C.ink); }
    rows.forEach((y, i) => { s += P(`M24 ${y}H${t > (on ? 0.34 : 0.26 + i * 0.1) ? 60 : 86}`, { s: C.gr, sw: 1.3 }); });
    if (on) { if (t >= 0.2) { q++; const u = seg(t, 0.2, 0.32); if (u < 1) s += R(lerp(100, 220, u), 90, 22, 14, { r: 4, f: C.blue }); } rows.forEach((y) => { if (t > 0.34) s += P(`M64 ${y}H86`, { s: C.blue, sw: 2.4 }); }); }
    else rows.forEach((y, i) => { const a = 0.18 + i * 0.1; if (t > a) q++; s += fly(t, a, a + 0.08, 100, y, 232, 96, 4, C.ink); if (t > a + 0.08) s += P(`M64 ${y}H86`, { s: C.ink, sw: 2.4 }); });
    s += T(120, 22, '查询次数 ' + q, { c: 'mono', s: 12, f: on ? C.blue : C.ink, w: 600 });
    if (t > 0.84) s += on ? pill(110, 180, '列表1次＋作者1次＝2次', true) : pill(110, 180, '6条查7次，100条查101次', false);
    return s;
  } },

  'premature-optimization': { ab: ['先优化', '先测量'], draw(t, on) {
    const days = ['周一', '周二', '周三'];
    let s = T(14, 22, on ? '先量一下哪里慢，再动手' : '凭感觉挑了一段代码优化', { s: 12, w: 600, f: C.ink });
    days.forEach((d, i) => { const y = 40 + i * 32, show = t > 0.1 + i * 0.2; s += T(14, y + 15, d, { s: 12 }); if (show) s += box(56, y, 170, 24, on ? ['跑性能剖析', '改最慢的查询', '验证：快了2秒'][i] : ['重写启动函数', '加三层缓存', '验证：快了0.01秒'][i], { r: 6, ts: 11.5, f: on ? C.soft : '#fff', s: on ? C.bline : C.ink, tc: on ? C.blue : C.ink }); });
    if (t > 0.6) s += on ? pill(14, 176, '改的正好是瓶颈', true) : pill(14, 176, '代码更复杂了，用户感觉不到', false);
    return s;
  } },

  'profiling': { draw(t) {
    const rows = [['取数据', 900], ['渲染列表', 140], ['计算价格', 60], ['格式化日期', 25]];
    let s = T(14, 22, '性能剖析：实测每段花了多久', { s: 12, w: 600, f: C.ink });
    rows.forEach(([n, ms], i) => { const y = 40 + i * 30, show = t > 0.1 + i * 0.12; s += T(14, y + 14, n, { s: 12, f: C.ink }); if (show) s += R(90, y + 2, ms / 900 * 170 * seg(t, 0.1 + i * 0.12, 0.2 + i * 0.12), 16, { r: 4, f: i === 0 ? C.bad : C.blue }) + T(300, y + 14, ms + 'ms', { a: 'end', c: 'mono', s: 11.5, f: C.ink }); });
    if (t > 0.65) s += pill(14, 180, '86%的时间在「取数据」，先改它', true);
    return s;
  } },

  'flame-graph': { draw(t) {
    const L = [[[0, 1, 'main']], [[0, 0.72, '渲染页面'], [0.74, 1, '处理点击']], [[0, 0.16, '布局'], [0.18, 0.7, '画列表'], [0.74, 0.86, '校验']], [[0.2, 0.66, '格式化每一行']], [[0.22, 0.6, '正则匹配']]];
    let s = T(14, 22, '火焰图：越宽越耗时，越上越深', { s: 12, w: 600, f: C.ink });
    L.forEach((row, d) => { if (t < 0.06 + d * 0.1) return; row.forEach(([a, b, n]) => { const y = 150 - d * 24, hot = n === '正则匹配' || n === '格式化每一行'; s += R(14 + a * 292, y, (b - a) * 292 - 2, 20, { r: 3, f: hot ? '#e7a93a' : d % 2 ? '#f3d9a4' : '#f6e6c2' }) + T(18 + a * 292, y + 14, n, { s: 10.5, f: C.ink }); }); });
    if (t > 0.6) s += T(172, 46, '这条又宽又深：大部分时间耗在正则上', { a: 'middle', s: 11.5, f: C.pen, w: 600 });
    return s;
  } },

  'backpressure': { ab: AB, draw(t, on) {
    const prodRate = on ? (t > 0.35 ? 4 : 12) : 12, consRate = 4;
    const q = on ? Math.min(4 + Math.max(0, Math.min(t, 0.35) - 0.05) * 16, 9) - Math.max(0, t - 0.35) * 8 : 2 + t * 22;
    const qq = Math.max(2, Math.min(on ? 9 : 22, q));
    let s = box(10, 60, 60, 50, '上游\n生产', { r: 8, ts: 11.5 }) + box(250, 60, 60, 50, '下游\n处理', { r: 8, ts: 11.5 });
    s += R(84, 70, 150, 30, { r: 6, f: '#fff', s: C.ink, sw: 1.2 });
    for (let i = 0; i < Math.min(14, Math.floor(qq)); i++) s += R(88 + i * 10.4, 75, 8, 20, { r: 2, f: qq > 12 ? C.bad : C.blue });
    if (!on && qq > 14) s += T(160, 124, '队列爆了：内存不够', { a: 'middle', s: 12, f: C.badInk, w: 700 });
    s += T(40, 130, `每秒${prodRate}个`, { a: 'middle', s: 11 }) + T(280, 130, `每秒${consRate}个`, { a: 'middle', s: 11 });
    if (on && t > 0.3) s += arrowBack();
    if (t > 0.72) s += on ? pill(14, 182, '下游说「慢点」，上游就慢下来', true) : pill(14, 182, '上游猛塞，下游处理不过来', false);
    return s;
    function arrowBack() { return P('M250 52Q160 22 70 52', { s: C.blue, sw: 1.6, dash: '4 3' }) + P('M78 46l-8 6 9 3', { s: C.blue, sw: 1.6 }) + T(160, 30, '慢点', { a: 'middle', s: 12, f: C.blue, w: 700 }); }
  } },

  'cache-invalidation': { ab: AB, draw(t, on) {
    const upd = 0.3, v = t > upd ? 'v2' : 'v1';
    const cache = on && t > upd + 0.06 ? (t > 0.55 ? 'v2' : '（已作废）') : 'v1';
    let s = db(230, 30, '数据库', { w: 70, h: 64 }) + T(265, 112, '标题 ' + v, { a: 'middle', c: 'mono', s: 12, w: 600, f: C.ink });
    s += box(120, 40, 80, 44, '缓存', { r: 8, ts: 11.5 }) + T(160, 104, '标题 ' + cache, { a: 'middle', c: 'mono', s: 11.5, w: 600, f: cache === 'v1' && t > upd ? C.badInk : C.ink });
    s += browser(10, 36, 90, 70, '') + T(55, 80, cache === 'v2' ? '标题 v2' : '标题 v1', { a: 'middle', s: 12, w: 600, f: cache === 'v2' ? C.blue : t > upd ? C.badInk : C.ink });
    if (t > upd && t < upd + 0.1) s += T(265, 140, '改了标题', { a: 'middle', s: 12, f: C.blue, w: 600 });
    if (on && t > upd && t < 0.55) s += arrow(228, 62, 202, 62, { s: C.blue }) + T(214, 150, '顺手作废旧缓存', { a: 'middle', s: 11, f: C.blue });
    if (t > 0.7) s += on ? pill(14, 182, '数据一改，旧缓存就作废', true) : pill(14, 182, '数据库改了，页面还是旧的', false);
    return s;
  } },

  'cache-stampede': { ab: AB, draw(t, on) {
    const exp = 0.25;
    let s = box(120, 70, 70, 40, t > exp ? '缓存过期' : '热门缓存', { r: 8, ts: 11, f: t > exp ? C.badBg : C.soft, s: t > exp ? C.badLn : C.bline });
    s += db(240, 60, '数据库', { w: 64, h: 66, s: !on && t > exp + 0.05 && t < 0.75 ? C.bad : C.ink });
    for (let i = 0; i < 12; i++) { const y = 30 + i * 11; s += Cc(24, y, 4, { f: C.ink }); }
    if (t > exp) {
      const n = on ? 1 : 12;
      for (let i = 0; i < n; i++) s += fly(t, exp + 0.02 * i, exp + 0.2 + 0.02 * i, 30, 30 + i * 11, 238, 92, 3.5, on ? C.blue : C.ink);
      if (on && t > exp + 0.02 && t < 0.52) s += T(155, 130, '只派1个去重建', { a: 'middle', s: 11, f: C.blue, w: 600 }) + T(155, 146, '其他人先用旧值', { a: 'middle', s: 11, f: C.blue });
    }
    if (!on && t > exp + 0.15 && t < 0.75) s += T(272, 146, '被打挂', { a: 'middle', s: 12, f: C.badInk, w: 700 });
    if (t > 0.76) s += on ? pill(14, 182, '过期瞬间只有1个请求去查库', true) : pill(14, 182, '热门缓存一过期，所有请求冲向数据库', false);
    return s;
  } },

  'thundering-herd': { ab: AB, draw(t, on) {
    const ev = 0.25;
    let s = box(230, 66, 76, 40, '空出一个位子', { r: 8, ts: 10.5 });
    for (let i = 0; i < 10; i++) {
      const y = 24 + i * 14, woken = on ? i === 0 : t > ev;
      let x = 30;
      if (woken) x = lerp(30, 214, ease(seg(t, ev, ev + 0.25)));
      if (!on && woken && t > ev + 0.3 && i > 0) x = lerp(214, 30, ease(seg(t, ev + 0.3, ev + 0.5)));
      s += Cc(x, y, 5, { f: woken ? (on ? C.blue : C.bad) : C.gr });
    }
    s += T(14, 170, on ? '只叫醒排第一的' : '一声铃响，全醒了', { s: 12 });
    if (t > 0.6) s += on ? pill(140, 170, '一个一个来，没人白跑', true) : pill(140, 170, '十个一起抢，九个白跑', false);
    return s;
  } },

  'memory-leak': { ab: AB, draw(t, on) {
    let s = T(14, 22, '反复打开、关闭同一个页面，内存占用', { s: 12, w: 600, f: C.ink }) + P('M30 150H306M30 40V150', { s: C.gr, sw: 1.2 }) + P('M30 52H306', { s: C.pen, sw: 1, dash: '4 3' }) + T(306, 46, '上限', { a: 'end', s: 10.5, f: C.pen });
    let d = '';
    const N = Math.floor(seg(t, 0.02, 0.85) * 60);
    for (let k = 0; k <= N; k++) { const u = k / 60, saw = (k % 10) < 5 ? (k % 10) * 6 : (10 - (k % 10)) * 6, base = on ? 0 : u * 90; d += (k ? 'L' : 'M') + (30 + u * 276).toFixed(1) + ' ' + (140 - Math.min(98, saw + base)).toFixed(1); }
    s += P(d, { s: on ? C.blue : C.bad, sw: 2 });
    if (!on && t > 0.85) s += T(250, 70, '崩溃', { s: 13, w: 700, f: C.badInk });
    if (t > 0.8) s += on ? pill(14, 182, '关掉就还回去，一直很平', true) : pill(14, 182, '关了没释放，越跑越高直到崩', false);
    return s;
  } },

  'big-o': { ab: ['O(n²)', 'O(n)'], draw(t, on) {
    const ns = [100, 200, 400, 800, 1600], k = Math.min(4, Math.floor(t / 0.16));
    let s = T(14, 22, '数据量翻倍时，耗时怎么涨', { s: 12, w: 600, f: C.ink });
    ns.forEach((n, i) => { if (i > k) return; const v = on ? n / 1600 : (n * n) / (1600 * 1600); const h = Math.max(3, v * 120); s += R(30 + i * 56, 150 - h, 40, h, { r: 4, f: on ? C.blue : C.bad }) + T(50 + i * 56, 166, `${n}条`, { a: 'middle', s: 10.5 }) + T(50 + i * 56, 144 - h, on ? `${n / 100}秒` : `${(n * n) / 10000}秒`, { a: 'middle', s: 10.5, c: 'mono', f: C.ink }); });
    if (t > 0.8) s += on ? pill(14, 186, '数据翻倍，时间也只翻倍', true) : pill(14, 186, '数据翻倍，时间翻四倍', false);
    return s;
  } },

  'amortized': { draw(t) {
    const costs = Array.from({ length: 24 }, (_, i) => ([1, 2, 4, 8, 16].includes(i) ? 3 + i * 1.5 : 1));
    let s = T(14, 22, '往数组里一个个加东西，每次的耗时', { s: 12, w: 600, f: C.ink });
    const n = Math.floor(seg(t, 0.02, 0.8) * 24);
    let sum = 0;
    for (let i = 0; i < n; i++) { sum += costs[i]; s += R(20 + i * 12, 150 - costs[i] * 4, 8, costs[i] * 4, { r: 2, f: costs[i] > 1 ? C.bad : C.blue }); }
    s += P('M14 150H310', { s: C.ink, sw: 1.2 });
    if (n > 0) { const avg = sum / n; s += P(`M14 ${150 - avg * 4}H310`, { s: C.blue, sw: 1.4, dash: '4 3' }) + T(310, 140 - avg * 4, `平均 ${avg.toFixed(1)}`, { a: 'end', s: 11, f: C.blue, w: 600 }); }
    s += T(310, 40, '偶尔扩容要搬家（高的那几根）', { a: 'end', s: 11, f: C.badInk });
    if (t > 0.8) s += pill(14, 182, '偶尔慢一次，平摊下来每次都快', true);
    return s;
  } },

  'batching': { ab: AB, draw(t, on) {
    let s = browser(10, 50, 80, 70, '') + server(236, 56, '服务器');
    let done = 0;
    if (!on) { for (let i = 0; i < 12; i++) { const a = 0.04 + i * 0.06; if (t > a + 0.05) done++; s += fly(t, a, a + 0.05, 92, 84, 234, 84, 4, C.ink); } }
    else { if (t > 0.12) done = 12; const u = seg(t, 0.04, 0.12); if (u > 0 && u < 1) s += R(lerp(92, 220, u), 74, 26, 20, { r: 4, f: C.blue }) + T(lerp(92, 220, u) + 13, 88, '12', { a: 'middle', s: 10, f: '#fff', w: 700 }); }
    s += T(160, 140, `已送达 ${done}/12`, { a: 'middle', c: 'mono', s: 12, w: 600, f: on ? C.blue : C.ink });
    s += T(160, 40, on ? '攒成1个请求' : '12个小请求，每个都要握手', { a: 'middle', s: 11.5 });
    if (t > 0.78) s += on ? pill(14, 182, '一趟送完', true) : pill(14, 182, '大部分时间花在来回路上', false);
    return s;
  } },

  'connection-pooling': { ab: AB, draw(t, on) {
    let s = db(246, 46, '数据库', { w: 64, h: 80 });
    if (on) { s += box(120, 40, 90, 92, '', { r: 8, f: C.soft, s: C.bline }) + T(165, 56, '连接池', { a: 'middle', s: 11.5, f: C.blue, w: 600 }); for (let i = 0; i < 5; i++) s += P(`M130 ${70 + i * 12}H200`, { s: C.blue, sw: 2.4 }) + P(`M210 ${70 + i * 12}H246`, { s: C.bline, sw: 1 }); }
    for (let i = 0; i < 6; i++) { const y = 40 + i * 18, a = 0.05 + i * 0.1; s += Cc(30, y, 5, { f: C.ink }); if (on) s += fly(t, a, a + 0.06, 36, y, 128, 70 + (i % 5) * 12, 3.5, C.blue); else { s += fly(t, a, a + 0.16, 36, y, 244, 86, 3.5, C.ink); if (t > a && t < a + 0.16) s += T(140, y + 4, '握手…', { s: 10, f: C.mute }); } }
    s += T(14, 168, on ? '建好5条，大家轮流用' : '每个请求新建一条连接', { s: 12, f: C.ink });
    if (t > 0.72) s += on ? pill(14, 186, '不用每次重新握手', true) : pill(14, 186, '人一多，连接数爆了', false);
    return s;
  } },

  'load-shedding': { ab: AB, draw(t, on) {
    const surge = seg(t, 0.1, 0.4);
    let s = server(130, 50, '服务器', { w: 80, s: !on && t > 0.45 ? C.bad : C.ink, led: !on && t > 0.45 ? C.bad : C.ok });
    s += T(170, 130, '能扛：每秒100个', { a: 'middle', s: 11 }) + T(20, 30, `涌进来：每秒${Math.round(100 + surge * 200)}个`, { s: 11.5, w: 600, f: C.ink });
    for (let i = 0; i < 10; i++) { const y = 42 + i * 12, pay = i % 4 === 0, a = (i * 0.07 + t * 2) % 1; const x = lerp(20, 128, a); s += Cc(x, y, 4, { f: pay ? C.blue : C.ink }); if (on && !pay && x > 100) s += cross(110, y, C.bad, 0.6); }
    if (on) s += T(240, 70, '支付：保', { s: 12, f: C.blue, w: 600 }) + T(240, 92, '推荐：先丢', { s: 12, f: C.badInk, w: 600 });
    else if (t > 0.45) s += T(240, 80, '全部超时', { s: 13, f: C.badInk, w: 700 });
    if (t > 0.7) s += on ? pill(14, 182, '扛不住就丢次要请求，保住付款', true) : pill(14, 182, '想全接住，结果谁都没服务好', false);
    return s;
  } },
};
