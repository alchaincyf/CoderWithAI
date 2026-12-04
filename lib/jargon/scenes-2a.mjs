// 第二层 · 前端工程（19个）
import { C, T, R, P, Cc, dot, box, arrow, pill, fly, server, db, phone, browser, user, check, cross, bar, lock, cl, seg, lerp, ease, easeOut, pulse, typed } from './kit.mjs';
import { cursor, finger } from './scenes-1b.mjs';

const AB = ['没有它', '有了它'];
const lines = (x, y, w, n, gap = 12, f = C.gr2) => Array.from({ length: n }, (_, i) => R(x, y + i * gap, i === n - 1 ? w * 0.6 : w, 6, { r: 3, f })).join('');
const tl = (x, y, w, label) => P(`M${x} ${y}H${x + w}`, { s: C.gr, sw: 1.2 }) + (label ? T(x + w, y + 14, label, { a: 'end', s: 11 }) : '');

export default {
  'hydration': { ab: ['JS很大', 'JS拆小'], draw(t, on) {
    const html = 0.08, hyd = on ? 0.24 : 0.74, tap = 0.32;
    let s = browser(14, 12, 150, 132, '');
    if (t > html) s += R(26, 38, 100, 9, { r: 3, f: C.ink }) + lines(26, 56, 126, 3, 12) + R(26, 100, 90, 26, { r: 8, f: t > hyd ? C.blue : '#9aa7da' }) + T(71, 117, '加入购物车', { a: 'middle', s: 11, f: '#fff', w: 600 });
    if (t > html && t < hyd) s += T(89, 164, '看得见，但还点不动', { a: 'middle', s: 11.5, f: C.mute });
    if (t >= hyd) s += R(22, 96, 98, 34, { r: 10, f: 'none', s: C.blue, sw: 1.5, dash: '3 3' }) + T(89, 164, '水合完成：活了', { a: 'middle', s: 11.5, f: C.blue, w: 600 });
    s += T(184, 34, '下载并执行JS', { s: 11.5 }) + bar(184, 42, 120, 8, seg(t, html, hyd), on ? C.blue : C.bad);
    s += T(184, 70, on ? '120KB' : '2.4MB', { c: 'mono', s: 12, w: 600, f: C.ink });
    const u = ease(seg(t, 0.14, tap)); s += finger(lerp(150, 70, u), lerp(170, 113, u), t > tap && t < tap + 0.05 ? 0.45 : 0.22);
    if (t > tap + 0.03) s += tap > hyd || on ? T(184, 104, '点了：已加入', { s: 12, f: C.blue, w: 600 }) : T(184, 104, '点了：没反应', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.8) s += on ? pill(14, 184, 'JS小，很快就能点', true) : pill(14, 184, '页面早出来了，按钮好几秒点不动', false);
    return s;
  } },

  'ssr-csr-ssg': { draw(t) {
    const rows = [['CSR', '浏览器拿到空壳，下载JS再拼', 0.62, C.ink], ['SSR', '每次请求，服务器现拼好页面', 0.36, C.blue], ['SSG', '上线前就拼好，直接发', 0.16, C.ok]];
    let s = T(14, 22, '页面在哪儿、什么时候拼出来', { s: 12, w: 600, f: C.ink });
    rows.forEach(([name, d, ready, col], i) => {
      const y = 44 + i * 44;
      s += T(14, y + 14, name, { s: 13, w: 700, f: col, c: 'mono' }) + T(56, y + 4, d, { s: 11 });
      s += R(56, y + 10, 180, 10, { r: 5, f: C.gr2 }) + R(56, y + 10, 180 * Math.min(seg(t, 0.04, 0.8), ready / 0.8), 10, { r: 5, f: col });
      s += P(`M${56 + 180 * ready / 0.8} ${y + 6}V${y + 24}`, { s: C.ink, sw: 1, dash: '2 2' });
      if (t > ready) s += box(250, y + 2, 60, 26, '首屏出来', { r: 6, ts: 10.5, f: C.soft, s: C.bline, tc: C.blue });
    });
    if (t > 0.8) s += pill(14, 182, 'SEO要紧选SSG/SSR，后台系统CSR也行', true);
    return s;
  } },

  'code-splitting': { ab: AB, draw(t, on) {
    let s = browser(14, 12, 150, 130, '');
    const ready = on ? 0.22 : 0.68;
    s += T(184, 30, '首次要下载', { s: 11.5 });
    if (!on) s += box(184, 38, 120, 26, 'app.js  2.1MB', { r: 6, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk }) + bar(184, 70, 120, 6, seg(t, 0.04, ready), C.bad);
    else { s += box(184, 38, 66, 26, 'main 180KB', { r: 6, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue }) + bar(184, 70, 66, 6, seg(t, 0.04, ready), C.blue); s += box(256, 38, 50, 26, '设置页', { r: 6, ts: 10.5, dash: '3 3', s: t > 0.62 ? C.blue : C.gr, tc: t > 0.62 ? C.blue : C.mute }) + T(281, 92, t > 0.55 ? '点了才下' : '先不下', { a: 'middle', s: 10.5, f: C.mute }); }
    if (t > ready) s += R(26, 36, 100, 9, { r: 3, f: C.ink }) + lines(26, 54, 126, 4, 12);
    else s += T(89, 82, '加载中…', { a: 'middle', s: 12 });
    s += T(14, 164, `打开 ${(seg(t, 0, ready) * (on ? 0.8 : 3.4)).toFixed(1)}秒`, { c: 'mono', s: 12, w: 600, f: C.ink });
    if (t > 0.75) s += on ? pill(120, 166, '先下首页要的那块', true) : pill(120, 166, '整个App一口气下完才能用', false);
    return s;
  } },

  'tree-shaking': { ab: AB, draw(t, on) {
    let s = T(14, 22, '引入了一个工具库，只用到3个函数', { s: 12, f: C.ink });
    s += box(14, 34, 130, 110, '', { r: 8 }) + T(24, 52, 'utils库', { s: 11.5, w: 600, f: C.ink });
    const used = [2, 7, 13];
    for (let i = 0; i < 20; i++) {
      const x0 = 24 + (i % 5) * 23, y0 = 60 + Math.floor(i / 5) * 20, u = used.includes(i);
      let x = x0, y = y0, op = 1;
      if (on && !u) { const k = seg(t, 0.2 + (i % 7) * 0.03, 0.5 + (i % 7) * 0.03); y = y0 + k * 120; op = 1 - k; }
      s += R(x, y, 16, 14, { r: 3, f: u ? C.blue : C.gr, op });
    }
    s += arrow(150, 90, 186, 90);
    const size = on ? lerp(20, 3, seg(t, 0.2, 0.6)) : 20;
    s += box(192, 50, 112, 80, '', { r: 8, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn }) + T(248, 80, '打包结果', { a: 'middle', s: 11.5 }) + T(248, 106, `${Math.round(size * 12)}KB`, { a: 'middle', c: 'mono', s: 16, w: 700, f: on ? C.blue : C.badInk });
    if (t > 0.72) s += on ? pill(14, 180, '没用到的17个摇掉了', true) : pill(14, 180, '20个全打进去了', false);
    return s;
  } },

  'lazy-loading': { ab: AB, draw(t, on) {
    const scroll = seg(t, 0.15, 0.8) * 200;
    let s = `<svg x="60" y="14" width="110" height="150">`;
    for (let i = 0; i < 8; i++) { const y = 6 + i * 50 - scroll, loaded = on ? y < 160 + 30 : t > 0.04 + i * 0.012; s += R(6, y, 98, 40, { r: 5, f: loaded ? C.soft : C.gr2, s: loaded ? C.bline : 'none', sw: 1 }); }
    s += `</svg>` + R(60, 14, 110, 150, { r: 10, f: 'none', s: C.ink, sw: 1.6 });
    const n = on ? Math.min(8, Math.ceil((scroll + 190) / 50)) : Math.min(8, Math.floor(t / 0.012));
    s += T(196, 40, '已下载图片', { s: 11.5 }) + T(196, 62, `${n} / 8`, { c: 'mono', s: 16, w: 700, f: on ? C.blue : C.ink });
    s += T(196, 92, '首屏可用', { s: 11.5 }) + T(196, 112, on ? '0.6秒' : '2.8秒', { c: 'mono', s: 14, w: 700, f: on ? C.blue : C.badInk });
    if (t > 0.8) s += on ? pill(14, 182, '快滑到了才下那张图', true) : pill(14, 182, '一打开就把30张图全下了', false);
    return s;
  } },

  'virtualization': { ab: AB, draw(t, on) {
    const sc = (t * 900) % 600;
    let s = R(40, 30, 120, 130, { r: 8, f: '#fff', s: C.ink, sw: 1.6 }) + T(100, 22, '屏幕', { a: 'middle', s: 11.5 });
    s += `<svg x="40" y="30" width="120" height="130">`;
    const first = Math.floor(sc / 16);
    for (let i = first; i < first + 10; i++) { const y = i * 16 - sc + 4; s += R(8, y, 104, 11, { r: 3, f: on ? C.soft : C.gr2 }) + T(14, y + 9, `第${i + 1}行`, { s: 9, f: C.ink }); }
    s += `</svg>`;
    if (!on) for (let i = 0; i < 14; i++) s += R(48, 166 + i * 1.2, 104, 0.8, { f: C.gr });
    s += T(186, 46, '列表一共', { s: 11.5 }) + T(186, 66, '10,000行', { c: 'mono', s: 14, w: 700, f: C.ink });
    s += T(186, 98, '实际画出来', { s: 11.5 }) + T(186, 118, on ? '12行' : '10,000行', { c: 'mono', s: 14, w: 700, f: on ? C.blue : C.badInk });
    if (t > 0.6) s += on ? pill(14, 184, '只画屏幕上那几十行，滑动时换内容', true) : pill(14, 184, '一万行全塞进页面，滑起来卡', false);
    return s;
  } },

  'reconciliation': { ab: ['整页重画', '只改变化的'], draw(t, on) {
    const nodes = [[160, 30, 'App'], [90, 76, '导航'], [230, 76, '列表'], [190, 122, '第1条'], [270, 122, '第2条：未读→已读']];
    let s = P('M160 42L90 66M160 42L230 66M230 88L190 112M230 88L270 112', { s: C.gr, sw: 1.4 });
    const hit = t > 0.3 && t < 0.55;
    nodes.forEach(([x, y, l], i) => { const flash = hit && (on ? i === 4 : true); const w = i === 4 ? 96 : 56; s += box(x - w / 2, y - 12, w, 24, l, { r: 6, ts: 10.5, f: flash ? (on ? C.soft : C.badBg) : '#fff', s: flash ? (on ? C.blue : C.badLn) : C.ink, tc: C.ink }); });
    s += T(14, 160, '一条消息变成已读', { s: 12, f: C.ink });
    if (t > 0.6) s += on ? pill(14, 184, '比对新旧两版，只动了那一条', true) : pill(14, 184, '一处变了，整页都重画', false);
    return s;
  } },

  'single-source-of-truth': { ab: AB, draw(t, on) {
    const add = 0.3, n1 = t > add ? 3 : 2, n2 = on ? n1 : 2;
    let s = box(14, 16, 140, 34, '', { r: 8 }) + T(26, 38, '顶栏购物车', { s: 11.5, f: C.ink }) + Cc(136, 33, 10, { f: C.blue }) + T(136, 37, String(n1), { a: 'middle', s: 11, f: '#fff', w: 700 });
    s += box(14, 100, 140, 60, '', { r: 8 }) + T(26, 120, '购物车页', { s: 11.5, f: C.ink }) + T(26, 146, `共 ${n2} 件`, { s: 14, w: 700, f: n1 !== n2 ? C.badInk : C.ink });
    if (on) { s += db(214, 48, '购物车数据', { w: 80, h: 70 }) + T(254, 136, `件数 = ${n1}`, { a: 'middle', c: 'mono', s: 12, w: 600, f: C.blue }); s += arrow(212, 70, 158, 40, { s: C.bline }) + arrow(212, 100, 158, 126, { s: C.bline }); }
    else s += T(186, 40, '各存一份', { s: 12, f: C.badInk, w: 600 }) + T(170, 136, n1 !== n2 ? '←  对不上' : '', { s: 12, f: C.badInk, w: 600 });
    if (t > add && t < add + 0.1) s += T(80, 80, '加了一件', { a: 'middle', s: 12, f: C.blue, w: 600 });
    if (t > 0.6) s += on ? pill(14, 184, '只存一处，哪里显示都从这读', true) : pill(14, 184, '两处各存一份，数字对不上', false);
    return s;
  } },

  'derived-state': { ab: AB, draw(t, on) {
    const del = 0.35, items = t > del ? [['T恤', 99], ['帽子', 59]] : [['T恤', 99], ['帽子', 59], ['袜子', 29]];
    let s = box(14, 14, 160, 110, '', { r: 8 });
    items.forEach(([n, p], i) => { s += T(28, 40 + i * 24, n, { s: 12.5, f: C.ink }) + T(160, 40 + i * 24, '¥' + p, { a: 'end', s: 12.5, f: C.ink, c: 'mono' }); });
    const real = items.reduce((a, [, p]) => a + p, 0), shown = on ? real : 187;
    s += P('M26 104H162', { s: C.gr, sw: 1 }) + T(28, 118, '总价', { s: 12.5, w: 600, f: C.ink }) + T(160, 118, '¥' + shown, { a: 'end', s: 13, w: 700, c: 'mono', f: shown !== real ? C.badInk : C.ink });
    if (t > del && t < del + 0.1) s += T(94, 100, '删掉袜子', { a: 'middle', s: 11.5, f: C.blue, w: 600 });
    s += on ? T(190, 60, '总价 = 每件加起来', { s: 12, f: C.blue, w: 600 }) + T(190, 80, '每次现算，不存', { s: 11.5 }) : T(190, 60, '总价另外存了一份', { s: 12, f: C.badInk, w: 600 }) + T(190, 80, '删东西时忘了改它', { s: 11.5 });
    if (t > 0.6) s += on ? pill(14, 182, '能算出来的就别另存', true) : pill(14, 182, '删了一件，总价没变', false);
    return s;
  } },

  'stale-closure': { ab: ['读到旧值', '读到新值'], draw(t, on) {
    const clicks = [0.12, 0.3, 0.48], n = clicks.filter((c) => t > c).length;
    let s = box(14, 20, 120, 60, '', { r: 8 }) + T(74, 46, `count = ${n}`, { a: 'middle', c: 'mono', s: 13, w: 700, f: C.ink }) + R(44, 54, 60, 20, { r: 10, f: C.blue }) + T(74, 68, '+1', { a: 'middle', s: 12, f: '#fff', w: 700 });
    clicks.forEach((c) => { if (t > c && t < c + 0.05) s += Cc(74, 64, 14, { f: C.ink, op: 0.25 }); });
    s += T(14, 108, '定时器每秒打印一次：', { s: 11.5 });
    const ticks = [0.2, 0.4, 0.6, 0.8];
    ticks.forEach((k, i) => { if (t > k) { const v = on ? clicks.filter((c) => k > c).length : 0; s += T(14 + i * 74, 132, `count=${v}`, { c: 'mono', s: 11.5, w: 600, f: on ? C.blue : v === 0 && i > 0 ? C.badInk : C.ink }); } });
    if (!on) s += box(170, 20, 136, 60, '定时器拍下的「照片」\ncount = 0', { r: 8, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk });
    else s += box(170, 20, 136, 60, '每次去读最新的\ncount', { r: 8, ts: 11, f: C.soft, s: C.bline, tc: C.blue });
    if (t > 0.84) s += on ? pill(14, 176, '每次都读到最新值', true) : pill(14, 176, '点了3次，定时器还以为是0', false);
    return s;
  } },

  'memoization': { ab: AB, draw(t, on) {
    const calls = [0.06, 0.3, 0.54], dur = 0.18;
    let s = T(14, 22, '三次用同样的参数「本周」算排行榜', { s: 12, f: C.ink });
    calls.forEach((c, i) => {
      const y = 44 + i * 34, cost = on && i > 0 ? 0.02 : dur;
      s += T(14, y + 13, `第${i + 1}次`, { s: 11.5 }) + R(60, y, 200 * (cost / dur) * seg(t, c, c + cost), 18, { r: 4, f: on && i > 0 ? C.blue : C.ink });
      if (t > c + cost) s += T(270, y + 13, on && i > 0 ? '0ms 查表' : '800ms', { s: 11.5, c: 'mono', f: on && i > 0 ? C.blue : C.ink, w: 600 });
    });
    if (on) s += box(60, 146, 150, 24, '记下：本周 → 结果', { r: 6, ts: 11, f: C.soft, s: C.bline, tc: C.blue });
    if (t > 0.78) s += on ? pill(220, 162, '算过的直接拿', true, { a: 'middle' }) : pill(190, 162, '同样的题算了三遍', false, { a: 'middle' });
    return s;
  } },

  'offline-first': { ab: AB, draw(t, on) {
    const net = t > 0.6;
    let s = phone(20, 14, 96, 150) + T(68, 44, '新笔记', { a: 'middle', s: 11.5, w: 600, f: C.ink }) + T(32, 66, typed(t, 0.05, 0.25, '明天买牛奶'), { s: 12, f: C.ink });
    s += T(150, 30, net ? '网络：恢复' : '网络：断开', { s: 12, w: 600, f: net ? C.ok : C.badInk });
    s += server(236, 40, '服务器');
    if (on) { s += db(144, 90, '本机', { w: 54, h: 50 }); if (t > 0.3) s += T(68, 100, '已保存', { a: 'middle', s: 12, f: C.blue, w: 600 }); s += fly(t, 0.62, 0.78, 198, 100, 236, 70, 5, C.blue); if (t > 0.78) s += check(290, 120) + T(176, 160, '自动同步了', { s: 11.5, f: C.blue }); }
    else if (t > 0.3) s += T(68, 100, '保存失败', { a: 'middle', s: 12, f: C.badInk, w: 600 }) + T(68, 118, '请检查网络', { a: 'middle', s: 10.5 });
    if (t > 0.82) s += on ? pill(14, 182, '先存本机，有网了自己同步', true) : pill(14, 182, '地铁里写的笔记，没了', false);
    return s;
  } },

  'service-worker': { ab: AB, draw(t, on) {
    const off = t > 0.3;
    let s = browser(14, 40, 100, 90, '') + server(244, 56, '网站');
    if (on) s += box(132, 56, 80, 56, 'service\nworker', { r: 8, ts: 11, f: C.soft, s: C.blue, tc: C.blue }) + T(172, 132, '缓存', { a: 'middle', s: 11, f: C.blue });
    s += P(`M${on ? 212 : 114} 84H244`, { s: off ? C.bad : C.gr, sw: 1.4, dash: off ? '4 4' : undefined });
    if (off) s += cross(228, 84) + T(228, 40, '断网', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    const req = 0.45;
    if (t > req) s += on ? fly(t, req, 0.56, 114, 84, 132, 84, 4, C.blue) + (t > 0.58 ? R(24, 66, 60, 8, { r: 3, f: C.ink }) + lines(24, 82, 80, 3, 10) : '') : (t > 0.55 ? T(64, 90, '无法访问', { a: 'middle', s: 12, f: C.badInk, w: 600 }) : '');
    if (t > 0.7) s += on ? pill(14, 182, '断网了，页面从本地缓存打开', true) : pill(14, 182, '一断网就打不开', false);
    return s;
  } },

  'cors': { ab: ['对方没点头', '对方点头'], draw(t, on) {
    let s = browser(10, 30, 110, 100, 'a.com') + server(230, 50, 'api.b.com', { w: 80 });
    s += R(146, 20, 8, 140, { r: 3, f: C.gr2 }) + T(150, 176, '浏览器的门卫', { a: 'middle', s: 11 });
    s += fly(t, 0.08, 0.3, 120, 70, 230, 70, 5, C.ink);
    if (t > 0.3) { const u = seg(t, 0.32, 0.55); const x = on ? lerp(230, 120, u) : lerp(230, 156, u); s += box(x - 26, 88, 52, 22, on ? '数据✓' : '数据', { r: 6, ts: 10.5, f: '#fff' }); if (on && t > 0.32) s += T(258, 132, 'Allow-Origin:', { a: 'middle', c: 'mono', s: 9.5, f: C.blue }) + T(258, 146, 'a.com', { a: 'middle', c: 'mono', s: 9.5, f: C.blue }); }
    if (!on && t > 0.55) s += cross(150, 98) + T(64, 150, 'CORS错误', { a: 'middle', s: 12, f: C.badInk, w: 700 });
    if (t > 0.7) s += on ? pill(14, 184, '对方响应里写了允许a.com，放行', true) : pill(14, 184, '数据回来了，浏览器不让网页读', false);
    return s;
  } },

  'polyfill': { ab: AB, draw(t, on) {
    let s = box(14, 20, 140, 120, '', { r: 10 }) + T(24, 40, '老浏览器', { s: 12, w: 600, f: C.ink });
    s += T(24, 66, 'list.at(-1)', { c: 'mono', s: 12.5, f: C.ink, w: 600 });
    const fill = on ? ease(seg(t, 0.15, 0.4)) : 0;
    s += R(24, 80, 120, 26, { r: 6, f: C.gr2, dash: '4 3', s: C.gr });
    if (on) s += box(lerp(200, 24, fill), 80, 120, 26, '补上的 at()', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.5) s += on ? T(24, 128, '→ 正常运行', { s: 12, f: C.blue, w: 600 }) : T(24, 128, 'at is not a function', { c: 'mono', s: 11, f: C.badInk, w: 600 });
    s += T(180, 60, on ? '垫片：旧环境缺什么' : '新函数，旧浏览器', { s: 12 }) + T(180, 78, on ? '就用老写法补一个' : '还不认识', { s: 12 });
    if (t > 0.7) s += on ? pill(14, 180, '缺的功能补上了，老设备也能跑', true) : pill(14, 180, '老手机打开直接报错', false);
    return s;
  } },

  'critical-rendering-path': { ab: ['阻塞的', '优化后'], draw(t, on) {
    const steps = on ? [['HTML', 0.04, 0.12], ['关键CSS（内联）', 0.12, 0.18], ['画出首屏', 0.18, 0.24], ['其余JS（延后）', 0.24, 0.6]] : [['HTML', 0.04, 0.12], ['大CSS文件', 0.12, 0.34], ['同步JS（卡住）', 0.34, 0.6], ['画出首屏', 0.6, 0.68]];
    let s = T(14, 22, '从拿到HTML到画出第一屏', { s: 12, w: 600, f: C.ink });
    steps.forEach(([n, a, b], i) => { const y = 38 + i * 30; s += T(14, y + 14, n, { s: 11.5, f: C.ink }) + R(120 + a * 240, y + 2, (b - a) * 240 * seg(t, a, b), 16, { r: 4, f: n === '画出首屏' ? C.blue : n.includes('卡住') || n === '大CSS文件' ? C.bad : C.gr }); });
    const fp = on ? 0.24 : 0.68;
    s += P(`M${120 + fp * 240} 34V160`, { s: C.blue, sw: 1.4, dash: '4 3' }) + T(120 + fp * 240, 172, '首屏', { a: 'middle', s: 11, f: C.blue, w: 600 });
    if (t > 0.75) s += on ? pill(14, 184, '先画首屏，不急的往后放', true) : pill(14, 184, 'CSS和JS挡在前面，首屏晚了', false);
    return s;
  } },

  'core-web-vitals': { ab: ['不及格', '及格'], draw(t, on) {
    const m = [['LCP', '主内容出来', on ? '1.8秒' : '4.6秒', '≤2.5秒'], ['INP', '点了多快有反应', on ? '120ms' : '480ms', '≤200ms'], ['CLS', '页面跳不跳', on ? '0.04' : '0.31', '≤0.1']];
    let s = T(14, 22, '谷歌的三项体验指标', { s: 12, w: 600, f: C.ink });
    m.forEach(([k, d, v, g], i) => {
      const x = 14 + i * 102, show = t > 0.1 + i * 0.18;
      s += box(x, 36, 94, 110, '', { r: 10, f: show ? (on ? C.soft : C.badBg) : '#fff', s: show ? (on ? C.bline : C.badLn) : C.gr });
      s += T(x + 12, 58, k, { c: 'mono', s: 15, w: 700, f: C.ink }) + T(x + 12, 76, d, { s: 10.5 });
      if (show) s += T(x + 12, 106, v, { s: 18, w: 800, f: on ? C.blue : C.badInk }) + T(x + 12, 132, '及格线 ' + g, { s: 10 });
    });
    if (t > 0.7) s += on ? pill(14, 180, '三项都在线内，体验这一项不拖后腿', true) : pill(14, 180, '慢、卡、还乱跳', false);
    return s;
  } },

  'jank': { ab: AB, draw(t, on) {
    const fr = Array.from({ length: 24 }, (_, i) => (on ? 10 + (i % 3) * 2 : [10, 12, 48, 11, 10, 60, 12, 11, 10, 52, 12, 10][i % 12]));
    let s = T(14, 22, '滚动时每一帧花的时间', { s: 12, w: 600, f: C.ink });
    const line = 150 - 16.7 * 1.6;
    fr.forEach((ms, i) => { if (t > i / 26) s += R(20 + i * 12, 150 - ms * 1.6, 8, ms * 1.6, { r: 2, f: ms > 16.7 ? C.bad : C.blue }); });
    s += P(`M14 ${line}H310`, { s: C.pen, sw: 1.2, dash: '4 3' }) + T(310, line - 6, '16.7ms（60帧的红线）', { a: 'end', s: 10.5, f: C.pen });
    s += P('M14 150H310', { s: C.ink, sw: 1.2 });
    if (t > 0.8) s += on ? pill(14, 180, '每帧都在红线下，滑得顺', true) : pill(14, 180, '几帧超时，滑起来一顿一顿', false);
    return s;
  } },

  'main-thread-blocking': { ab: ['全在主线程', '挪到后台'], draw(t, on) {
    let s = T(14, 36, '主线程', { s: 12, w: 600, f: C.ink }) + R(70, 26, 236, 18, { r: 4, f: C.gr2 });
    if (!on) s += R(80, 26, 150 * seg(t, 0.1, 0.65) + 0.1, 18, { r: 4, f: C.bad }) + T(84, 39, '算报表 1.4秒', { s: 10.5, f: C.badInk, w: 600 });
    else s += T(14, 76, '后台线程', { s: 12, w: 600, f: C.ink }) + R(70, 66, 236, 18, { r: 4, f: C.gr2 }) + R(80, 66, 150 * seg(t, 0.1, 0.65), 18, { r: 4, f: C.bline }) + T(84, 79, '算报表 1.4秒', { s: 10.5, f: C.blue, w: 600 });
    const clk = 0.3, resp = on ? 0.33 : 0.66;
    s += box(20, 104, 80, 28, '展开菜单', { r: 8, ts: 11.5 }) + finger(lerp(160, 60, ease(seg(t, 0.15, clk))), lerp(170, 118, ease(seg(t, 0.15, clk))), 0.22);
    if (t > resp) s += box(110, 104, 90, 52, '菜单', { r: 8, f: on ? C.soft : '#fff', s: on ? C.blue : C.ink, tc: on ? C.blue : C.ink });
    if (t > clk) s += T(220, 124, `等了${((Math.min(t, resp) - clk) * 4).toFixed(1)}秒`, { s: 12, c: 'mono', w: 600, f: on ? C.blue : C.badInk });
    if (t > 0.72) s += on ? pill(14, 184, '重活放后台，点了马上有反应', true) : pill(14, 184, '主线程在算，点什么都没反应', false);
    return s;
  } },
};
