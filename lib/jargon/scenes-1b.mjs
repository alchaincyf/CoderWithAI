// 第一层 · 动效与交互（24个）
import { C, T, R, P, Cc, E, dot, box, arrow, pill, fly, server, phone, browser, user, check, cross, bar, cl, seg, lerp, ease, easeOut, pulse, typed, penO } from './kit.mjs';

const AB = ['没有它', '有了它'];
export const cursor = (x, y, press = false) => (press ? Cc(x + 2, y + 2, 9, { f: C.soft, op: 0.9 }) : '') + P(`M${x} ${y}l0 15 4-4 3.5 7 2.5-1.2-3.4-6.8 5.6 0z`, { f: '#fff', s: C.ink, sw: 1.3 });
export const finger = (x, y, op = 0.35) => Cc(x, y, 15, { f: C.ink, op });
export const heart = (x, y, s = 1, f = C.ink, stroke) => P(`M${x} ${y + 7 * s}C${x - 15 * s} ${y - 3 * s} ${x - 8 * s} ${y - 15 * s} ${x} ${y - 6 * s}C${x + 8 * s} ${y - 15 * s} ${x + 15 * s} ${y - 3 * s} ${x} ${y + 7 * s}Z`, { f, s: stroke ?? (f === 'none' ? C.ink : 'none'), sw: 1.6 });
const lines = (x, y, w, n, gap = 12, f = C.gr2) => Array.from({ length: n }, (_, i) => R(x, y + i * gap, i === n - 1 ? w * 0.6 : w, 6, { r: 3, f })).join('');
const plot = (x, y, w, h, fn, u, col) => {
  let d = '';
  for (let k = 0; k <= 40; k++) { const v = k / 40; d += (k ? 'L' : 'M') + (x + v * w).toFixed(1) + ' ' + (y + h - fn(v) * h).toFixed(1); }
  return P(`M${x} ${y}V${y + h}H${x + w}`, { s: C.gr, sw: 1.2 }) + P(d, { s: C.bline, sw: 2 }) + Cc(x + u * w, y + h - fn(u) * h, 4.5, { f: col }) + T(x + w, y + h + 14, '时间→', { a: 'end', s: 11 }) + T(x - 4, y - 6, '位置', { s: 11 });
};

export default {
  'easing-ease-out': { ab: ['匀速', '先快后慢'], draw(t, on) {
    const fn = on ? (v) => 1 - Math.pow(1 - v, 3) : (v) => v, u = seg(t, 0.1, 0.6), p = fn(u);
    let s = R(14, 30, 160, 110, { r: 8, f: '#fff', s: C.gr, sw: 1 }) + box(lerp(-40, 64, p), 64, 70, 44, '卡片', { f: on ? C.soft : '#fff', s: on ? C.blue : C.ink, tc: on ? C.blue : C.ink });
    s = `<svg x="0" y="0" width="320" height="190">${s}</svg>`;
    s += plot(210, 40, 96, 96, fn, u, on ? C.blue : C.ink);
    if (t > 0.68) s += on ? pill(14, 176, '先快后慢，像真东西停下来', true) : pill(14, 176, '匀速滑进来，像PPT切换', false);
    return s;
  } },

  'spring-animation': { ab: ['固定时长', '弹簧'], draw(t, on) {
    let x;
    if (t < 0.3) x = lerp(40, 160, ease(seg(t, 0.05, 0.28)));
    else { const tau = (t - 0.3) / 0.7; x = on ? 40 + 120 * Math.exp(-5.5 * tau) * Math.cos(tau * 15) : lerp(160, 40, cl(tau / 0.25)); }
    let s = R(14, 34, 200, 86, { r: 8, f: '#fff', s: C.gr, sw: 1 }) + box(x, 52, 50, 50, '', { f: on ? C.soft : '#fff', s: on ? C.blue : C.ink, r: 10 });
    if (t < 0.3) s += Cc(x + 25, 77, 11, { f: C.ink, op: 0.3 }) + T(x + 25, 132, '拖出去', { a: 'middle', s: 11.5 });
    else if (t < 0.36) s += T(185, 132, '松手', { a: 'middle', s: 11.5 });
    s += P('M65 128V138', { s: C.gr, sw: 1.2 }) + T(65, 150, '原位', { a: 'middle', s: 11 });
    s += T(230, 60, on ? '刚度 300' : '时长 250ms', { s: 12, c: 'mono', f: C.ink }) + T(230, 78, on ? '阻尼 20' : '', { s: 12, c: 'mono', f: C.ink });
    if (t > 0.72) s += on ? pill(14, 176, '回弹一下再停，跟手', true) : pill(14, 176, '直直滑回去，像被绳子拽', false);
    return s;
  } },

  'affordance': { ab: ['不像按钮', '像按钮'], draw(t, on) {
    let s = R(20, 24, 280, 120, { r: 8, f: '#fff', s: C.gr, sw: 1 }) + lines(36, 40, 200, 3);
    const press = on && t > 0.45 && t < 0.55;
    if (on) s += R(194, 100, 86, 32, { r: 8, f: C.ink }) + R(192, press ? 100 : 97, 86, 32, { r: 8, f: C.blue }) + T(235, press ? 121 : 118, '提交', { a: 'middle', f: '#fff', w: 600 });
    else s += T(236, 120, '提交', { a: 'middle', f: C.ink2 });
    let cx, cy;
    if (on) { const u = ease(seg(t, 0.1, 0.42)); cx = lerp(80, 232, u); cy = lerp(160, 116, u); }
    else { const pts = [[80, 160], [130, 70], [60, 100], [250, 60], [180, 140], [120, 120]]; const k = cl(t / 0.8) * (pts.length - 1), i = Math.min(pts.length - 2, Math.floor(k)), f = ease(k - i); cx = lerp(pts[i][0], pts[i + 1][0], f); cy = lerp(pts[i][1], pts[i + 1][1], f); if (t > 0.3) s += T(cx + 16, cy - 4, '哪能点？', { s: 12, f: C.badInk, w: 600 }); }
    s += cursor(cx, cy, press);
    if (t > 0.7) s += on ? pill(14, 176, '长得像按钮，一眼就去点', true) : pill(14, 176, '「提交」两个字，没人当它能点', false);
    return s;
  } },

  'signifier': { ab: AB, draw(t, on) {
    const items = ['周一：写方案', '周二：做原型', '周三：给客户看'];
    let order = [0, 1, 2], dragY = null;
    if (on && t > 0.25) { const u = ease(seg(t, 0.25, 0.55)); dragY = lerp(118, 38, u); if (t > 0.55) order = [2, 0, 1]; }
    let s = '';
    order.forEach((it, i) => {
      if (on && it === 2 && dragY !== null && t <= 0.55) return;
      let y = 38 + i * 40;
      if (on && t > 0.25 && t <= 0.55 && it !== 2) y = 38 + i * 40 + 40 * ease(seg(t, 0.35, 0.55)) * (i < 2 ? 1 : 0);
      s += box(30, y, 230, 32, '', { r: 8 }) + T(on ? 62 : 46, y + 21, items[it], { s: 13, f: C.ink });
      if (on) for (let a = 0; a < 2; a++) for (let b = 0; b < 3; b++) s += Cc(42 + a * 6, y + 10 + b * 6, 1.6, { f: C.mute });
    });
    if (on && dragY !== null && t <= 0.55) {
      s += box(34, dragY, 230, 32, '', { r: 8, f: C.soft, s: C.blue }) + T(66, dragY + 21, items[2], { s: 13, f: C.blue, w: 600 });
      for (let a = 0; a < 2; a++) for (let b = 0; b < 3; b++) s += Cc(46 + a * 6, dragY + 10 + b * 6, 1.6, { f: C.blue });
      s += cursor(50, dragY + 14, true);
    } else if (!on) s += cursor(lerp(120, 200, Math.sin(t * 6) * 0.5 + 0.5), 140);
    else if (t < 0.25) s += cursor(lerp(200, 50, ease(seg(t, 0, 0.22))), 132);
    if (t > 0.7) s += on ? pill(14, 176, '左边六个点：一看就知道能拖', true) : pill(14, 176, '其实能拖动排序，但没人发现', false);
    return s;
  } },

  'microinteraction': { ab: AB, draw(t, on) {
    const clk = 0.25, liked = t >= clk;
    let sc = 1;
    if (on && liked) { const u = seg(t, clk, clk + 0.18); sc = 1 + 0.45 * Math.sin(u * Math.PI) * (1 - u * 0.3); }
    let s = R(80, 40, 160, 100, { r: 14, f: '#fff', s: C.gr, sw: 1 });
    if (on && liked) { const u = seg(t, clk, clk + 0.2); if (u < 1) { s += Cc(130, 90, 12 + 26 * u, { f: 'none', s: C.bad, sw: 2 * (1 - u), op: 1 - u }); for (let i = 0; i < 8; i++) { const a = i * Math.PI / 4; s += Cc(130 + Math.cos(a) * (18 + 22 * u), 90 + Math.sin(a) * (18 + 22 * u), 2.6 * (1 - u), { f: i % 2 ? C.blue : C.bad }); } } }
    s += `<g transform="translate(130 90) scale(${sc.toFixed(3)}) translate(-130 -90)">${heart(130, 92, 1.3, liked ? '#e0453a' : 'none')}</g>`;
    if (on && liked) { const u = ease(seg(t, clk + 0.02, clk + 0.14)); s += `<svg x="160" y="70" width="70" height="32">${T(0, 22 - 22 * u, '128', { s: 18, w: 700, f: C.ink, op: 1 - u })}${T(0, 44 - 22 * u, '129', { s: 18, w: 700, f: C.ink, op: u })}</svg>`; }
    else s += T(160, 98, liked ? '129' : '128', { s: 18, w: 700, f: C.ink });
    if (t < clk + 0.03 && t > clk - 0.15) s += Cc(130, 92, 15, { f: C.ink, op: 0.25 });
    if (t > 0.6) s += on ? pill(14, 176, '弹一下、溅一圈、数字滚上去', true) : pill(14, 176, '能用，但点了没感觉', false);
    return s;
  } },

  'perceived-latency': { ab: ['白屏干等', '先给反馈'], draw(t, on) {
    const clk = 0.1, done = 0.68;
    let s = browser(14, 20, 190, 130, '');
    const press = t > clk && t < clk + 0.05;
    s += R(28, 44, 60, 22, { r: 6, f: on && t > clk && t < done ? C.ink2 : C.blue }) + T(58, 59, '搜索', { a: 'middle', s: 12, f: '#fff', w: 600 });
    if (t > done) s += lines(28, 80, 160, 4, 14, C.gr);
    else if (on && t > clk) { s += lines(28, 80, 160, 4, 14, C.gr2) + bar(100, 52, 90, 5, seg(t, clk, done), C.blue); }
    if (t < clk + 0.06) s += Cc(58, 56, 12, { f: C.ink, op: press ? 0.3 : 0.15 });
    s += T(220, 40, '实际等待', { s: 11.5 }) + T(220, 58, (cl((t - clk) / (done - clk)) * 2).toFixed(1) + '秒', { c: 'mono', s: 14, w: 700, f: C.ink });
    s += T(220, 92, '感觉', { s: 11.5 }) + bar(220, 100, 84, 8, t > clk ? (on ? 0.35 : 1) * seg(t, clk, done) : 0, on ? C.blue : C.bad);
    if (t > 0.76) s += on ? pill(14, 178, '一样等2秒，按下就有反应，觉得快', true) : pill(14, 178, '一样等2秒，按了没动静，觉得卡', false);
    return s;
  } },

  'skeleton-screen': { ab: ['转圈', '骨架屏'], draw(t, on) {
    const done = 0.6;
    let s = browser(50, 16, 220, 140, '');
    if (t > done) s += R(66, 44, 60, 60, { r: 6, f: C.soft }) + R(136, 46, 110, 10, { r: 3, f: C.ink }) + lines(136, 66, 110, 3, 13, C.gr) + lines(66, 118, 180, 2, 13, C.gr);
    else if (on) { const sh = (t * 3) % 1; s += R(66, 44, 60, 60, { r: 6, f: C.gr2 }) + R(136, 46, 110, 10, { r: 3, f: C.gr2 }) + lines(136, 66, 110, 3, 13) + lines(66, 118, 180, 2, 13) + R(50 + sh * 220, 34, 30, 118, { f: '#fff', op: 0.6 }); }
    else { const a = t * 30; s += Cc(160, 90, 14, { f: 'none', s: C.gr2, sw: 4 }) + P(`M${160 + 14 * Math.cos(a)} ${90 + 14 * Math.sin(a)}A14 14 0 0 1 ${160 + 14 * Math.cos(a + 1.6)} ${90 + 14 * Math.sin(a + 1.6)}`, { s: C.ink, sw: 4 }); }
    if (t > 0.66) s += on ? pill(14, 178, '先看到轮廓，知道马上就好', true) : pill(14, 178, '对着一个圈干等', false);
    return s;
  } },

  'optimistic-ui': { ab: AB, draw(t, on) {
    const clk = 0.15, back = 0.6;
    let s = phone(30, 24, 90, 130) + R(44, 50, 62, 40, { r: 6, f: C.gr2 }) + server(220, 60, '服务器');
    const filled = on ? t > clk : t > back;
    s += heart(75, 118, 1, filled ? '#e0453a' : 'none');
    if (!on && t > clk && t < back) { const a = t * 30; s += P(`M${92 + 6 * Math.cos(a)} ${116 + 6 * Math.sin(a)}A6 6 0 0 1 ${92 + 6 * Math.cos(a + 2)} ${116 + 6 * Math.sin(a + 2)}`, { s: C.mute, sw: 2 }); }
    s += fly(t, clk, 0.38, 122, 100, 218, 88, 5, on ? C.blue : C.ink) + fly(t, 0.38, back, 218, 98, 122, 108, 5, C.ok);
    s += T(170, 82, '请求', { a: 'middle', s: 11 });
    if (t > 0.68) s += on ? pill(14, 180, '点了立刻变红，后台再确认', true) : pill(14, 180, '点了要等服务器回话才变红', false);
    return s;
  } },

  'graceful-degradation': { ab: AB, draw(t, on) {
    const fail = 0.25, broke = !on && t > 0.42;
    let s = browser(14, 16, 200, 150, '');
    if (broke) s += T(114, 92, '500 页面出错了', { a: 'middle', s: 14, w: 700, f: C.badInk }) + T(114, 112, '整页都打不开', { a: 'middle', s: 12 });
    else {
      s += R(26, 40, 110, 10, { r: 3, f: C.ink }) + lines(26, 60, 110, 6, 13, C.gr);
      if (t < fail + 0.1) s += box(146, 40, 58, 110, 'AI推荐', { f: C.soft, s: C.bline, tc: C.blue, ts: 11.5 });
      else s += box(146, 40, 58, 110, on ? '先看\n热门' : '', { f: C.gr2, s: C.gr, tc: C.ink2, ts: 11.5 });
    }
    s += server(236, 60, 'AI接口', { s: t > fail ? C.bad : C.ink, led: t > fail ? C.bad : C.ok });
    if (t > fail) s += T(271, 138, '超时', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (t > 0.66) s += on ? pill(14, 182, '一块坏了，其余照常，那块换成热门', true) : pill(14, 182, '一个接口超时，整页白屏', false);
    return s;
  } },

  'progressive-enhancement': { ab: ['先做花哨版', '先做基础版'], draw(t, on) {
    let s = T(70, 22, '老手机', { a: 'middle', s: 12, w: 600, f: C.ink }) + T(230, 22, '新手机', { a: 'middle', s: 12, w: 600, f: C.ink });
    const layers = on ? [['HTML表单：能提交', 0.1, true, true], ['CSS：好看', 0.3, true, true], ['JS：实时校验', 0.5, false, true]] : [['整页JS渲染', 0.15, false, true], ['动画特效', 0.35, false, true]];
    layers.forEach(([name, at, old, nw], i) => {
      if (t < at) return;
      const y = 130 - i * 32;
      s += box(16, y, 108, 26, name, { f: old ? C.soft : '#fff', s: old ? C.blue : C.gr, tc: old ? C.blue : C.mute, ts: 11.5, dash: old ? undefined : '4 3' });
      s += box(176, y, 108, 26, name, { f: nw ? C.soft : '#fff', s: C.blue, tc: C.blue, ts: 11.5 });
    });
    if (t > 0.62) { s += on ? check(112, 18) : cross(112, 18); s += check(272, 18); }
    if (t > 0.7) s += on ? pill(100, 182, '老设备也能用，新设备更顺手', true, { a: 'middle' }) : pill(100, 182, '老设备上一片空白', false, { a: 'middle' });
    return s;
  } },

  'doherty-threshold': { ab: ['等1.2秒', '等0.3秒'], draw(t, on) {
    const wait = on ? 0.06 : 0.22, act = 0.06;
    let s = T(14, 24, '一边操作一边等', { s: 11.5 });
    let x = 0.04, steps = 0, att = 1;
    const X = (u) => 20 + u * 280;
    while (x + act + wait < 0.99) {
      const a0 = x, a1 = x + act, w1 = a1 + wait;
      s += R(X(a0), 60, (act) * 280, 18, { r: 4, f: C.ink }) + R(X(a1), 60, wait * 280, 18, { r: 4, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn, sw: 1 });
      if (t > w1) steps++;
      x = w1 + 0.01;
    }
    s += T(20, 52, '黑：你在操作    色块：等它响应', { s: 11.5 });
    s += P(`M${X(t)} 50V84`, { s: C.pen, sw: 1.5 });
    att = on ? 1 : 0.35 + 0.65 * Math.abs(Math.cos(t * 9));
    s += T(20, 112, '注意力', { s: 11.5 }) + bar(70, 104, 120, 9, att, on ? C.blue : C.bad);
    s += T(210, 112, `做完 ${steps} 步`, { c: 'mono', s: 13, w: 600, f: C.ink });
    if (t > 0.92) s += on ? pill(14, 160, '每次0.4秒内回应，人一直在状态里', true) : pill(14, 160, '等得一久就走神，去看手机', false);
    return s;
  } },

  'fitts-law': { ab: ['小而远', '大而近'], draw(t, on) {
    const tg = on ? { x: 140, y: 70, w: 90, h: 40 } : { x: 282, y: 26, w: 18, h: 18 };
    let s = R(10, 14, 300, 150, { r: 8, f: '#fff', s: C.gr, sw: 1 }) + R(tg.x, tg.y, tg.w, tg.h, { r: 6, f: C.soft, s: C.blue }) + T(tg.x + tg.w / 2, tg.y + tg.h / 2 + 4, on ? '购买' : '', { a: 'middle', s: 12, f: C.blue, w: 600 });
    const dur = on ? 0.25 : 0.62, u = seg(t, 0.06, 0.06 + dur);
    const ex = tg.x + tg.w / 2, ey = tg.y + tg.h / 2;
    let cx = lerp(50, ex, ease(u)), cy = lerp(140, ey, ease(u));
    if (!on && u > 0.7 && u < 1) { cx += Math.sin(u * 40) * 10 * (1 - u); cy += Math.cos(u * 36) * 7 * (1 - u); }
    s += cursor(cx, cy, u >= 1 && t < 0.06 + dur + 0.05);
    s += T(24, 34, '用时 ' + (u * (on ? 0.4 : 1.1)).toFixed(1) + '秒', { c: 'mono', s: 12, w: 600, f: C.ink });
    if (t > 0.75) s += on ? pill(14, 182, '又大又近：一下就点中', true) : pill(14, 182, '又小又远：慢，还容易点偏', false);
    return s;
  } },

  'hicks-law': { ab: ['12个选项', '3个选项'], draw(t, on) {
    const items = on ? ['导出PDF', '导出图片', '分享链接'] : ['导出PDF', '导出PNG', '导出JPG', '导出SVG', '导出Word', '导出MD', '分享链接', '分享二维码', '复制', '打印', '另存为', '发邮件'];
    const target = on ? 0 : 1, h = on ? 30 : 11.6;
    let s = R(30, 18, 130, items.length * h + 10, { r: 8, f: '#fff', s: C.ink, sw: 1.2 });
    const scan = on ? 0.12 : 0.05, k = Math.min(items.length - 1, Math.floor(t / scan));
    const chosen = on ? t > 0.2 : t > 0.65;
    items.forEach((it, i) => { const y = 23 + i * h; const hl = chosen ? i === target : i === k; if (hl) s += R(34, y, 122, h - 1, { r: 4, f: chosen ? C.soft : C.gr2 }); s += T(42, y + h * 0.72, it, { s: on ? 13 : 10.5, f: C.ink }); });
    s += T(190, 40, '用户要导出成PNG', { s: 12 }) + T(190, 64, '犹豫 ' + (chosen ? (on ? 0.6 : 2.4) : (t / (on ? 0.2 : 0.65) * (on ? 0.6 : 2.4))).toFixed(1) + '秒', { c: 'mono', s: 13, w: 600, f: C.ink });
    if (t > 0.72) s += on ? pill(180, 120, '选项少，一眼就挑好', true) : pill(180, 120, '选项一多，挑半天', false);
    return s;
  } },

  'debounce': { ab: AB, draw(t, on) {
    const K = [0.04, 0.09, 0.14, 0.19, 0.24, 0.29, 0.58, 0.63], X = (k) => 40 + k * 262, txt = 'coyote ti';
    const n = K.filter((k) => t >= k).length;
    let s = box(12, 8, 210, 30, '', { r: 15 }) + T(28, 28, '搜索：' + txt.slice(0, n) + (Math.floor(t * 12) % 2 ? '|' : ''), { f: C.ink });
    s += T(12, 76, '按键', { c: 'k' }) + T(12, 138, '请求', { c: 'k' }) + P('M40 72H306M40 134H306', { s: C.gr, sw: 1.3 });
    s += P(`M${X(t).toFixed(1)} 56V146`, { s: '#d9d7cf', sw: 1 });
    K.forEach((k) => { if (t >= k) s += R(X(k) - 4, 62, 8, 12, { r: 2, f: C.ink }); });
    let fires;
    if (on) { fires = [0.41, 0.75]; const last = K.filter((k) => t >= k).pop(); if (last !== undefined && t - last < 0.12) s += R(X(last), 92, X(t) - X(last), 8, { r: 4, f: C.bline }) + T(X(last), 114, '再等等…', { s: 11, f: C.blue }); }
    else fires = K;
    let sent = 0;
    fires.forEach((f) => { if (t >= f) { sent++; const u = seg(t, f, f + 0.05); s += dot(X(f), lerp(78, 134, u), 5, on ? C.blue : C.ink); } });
    s += T(236, 28, '已发请求 ' + sent + ' 次', { c: 'mono', f: on ? C.blue : C.ink, w: 600 });
    if (t > 0.8) s += on ? pill(40, 172, '停下来300毫秒才发：2次', true) : pill(40, 172, '每敲一个字发一次：8次', false);
    return s;
  } },

  'throttle': { ab: AB, draw(t, on) {
    const ev = Array.from({ length: 26 }, (_, i) => 0.04 + i * 0.028), X = (k) => 40 + k * 262;
    let s = T(12, 56, '滚动', { c: 'k' }) + T(12, 126, '执行', { c: 'k' }) + P('M40 52H306M40 122H306', { s: C.gr, sw: 1.3 });
    ev.forEach((k) => { if (t >= k) s += R(X(k) - 2, 40, 4, 12, { r: 2, f: C.ink }); });
    const runs = on ? [0.04, 0.2, 0.36, 0.52, 0.68] : ev;
    let n = 0;
    runs.forEach((k) => { if (t >= k) { n++; s += dot(X(k), 122, on ? 6 : 4, on ? C.blue : C.ink); } });
    if (on) for (let i = 0; i < 4; i++) { const a = X(runs[i]), b = X(runs[i + 1]); if (t > runs[i]) s += P(`M${a} 96H${b}`, { s: C.bline, sw: 1.2 }) + T((a + b) / 2, 92, '100ms', { a: 'middle', s: 10.5, f: C.blue }); }
    s += T(220, 24, '执行了 ' + n + ' 次', { c: 'mono', w: 600, f: on ? C.blue : C.ink });
    if (t > 0.8) s += on ? pill(14, 170, '不管滚多快，100ms最多执行一次', true) : pill(14, 170, '滚一下触发几十次，页面卡', false);
    return s;
  } },

  'empty-state': { ab: AB, draw(t, on) {
    let s = phone(110, 10, 100, 158) + T(160, 38, '我的项目', { a: 'middle', s: 12, w: 600, f: C.ink });
    const made = on && t > 0.62;
    if (!on) s += T(160, 96, '暂无数据', { a: 'middle', s: 11, f: C.gr }) + (t > 0.3 ? T(230, 90, '然后呢？', { s: 13, f: C.badInk, w: 600 }) : '');
    else if (!made) { s += R(144, 56, 32, 24, { r: 3, f: C.soft, s: C.blue }) + T(160, 98, '还没有项目', { a: 'middle', s: 11.5, f: C.ink }) + R(124, 108, 72, 24, { r: 12, f: C.blue }) + T(160, 124, '新建一个', { a: 'middle', s: 11.5, f: '#fff', w: 600 }) + T(160, 148, '或从模板开始', { a: 'middle', s: 10.5, f: C.blue }); const u = ease(seg(t, 0.3, 0.55)); s += cursor(lerp(250, 162, u), lerp(160, 118, u), t > 0.55); }
    else s += box(120, 52, 80, 30, '我的第一个', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.72) s += on ? pill(14, 182, '空的时候告诉你下一步做什么', true) : pill(14, 182, '新用户打开，一片空白', false);
    return s;
  } },

  'undo-over-confirm': { ab: ['确认弹窗', '可撤销'], draw(t, on) {
    const items = ['周报', '合同', '发票'];
    let gone = -1;
    if (!on && t > 0.38) gone = 1;
    if (on && t > 0.15 && t < 0.52) gone = 1;
    let s = '', y = 26;
    items.forEach((it, i) => { if (i === gone) return; s += box(30, y, 150, 30, '', { r: 6 }) + T(44, y + 20, it, { f: C.ink }) + T(166, y + 20, '删除', { a: 'end', s: 11, f: C.mute }); y += 36; });
    if (!on && t > 0.12 && t < 0.38) { s += R(0, 0, 320, 190, { f: C.ink, op: 0.25 }) + box(70, 50, 180, 80, '', { r: 10 }) + T(160, 78, '确定要删除吗？', { a: 'middle', f: C.ink, w: 600 }) + box(90, 94, 60, 24, '取消', { ts: 11.5 }) + box(170, 94, 60, 24, '确定', { ts: 11.5, f: C.blue, s: C.blue, tc: '#fff' }); s += cursor(lerp(160, 200, ease(seg(t, 0.2, 0.33))), 106, t > 0.33); if (t > 0.26) s += T(160, 150, '想都没想就点了', { a: 'middle', s: 12, f: '#fff', w: 600 }); }
    if (on && t > 0.15 && t < 0.52) { s += R(40, 128, 240, 30, { r: 8, f: C.ink }) + T(54, 147, '已删除「合同」', { s: 12, f: '#fff' }) + T(246, 147, '撤销', { a: 'middle', s: 12, f: 'var(--syn-cmd)', w: 700 }) + R(40, 155, 240 * (1 - seg(t, 0.15, 0.6)), 3, { f: C.bline }); s += cursor(lerp(280, 246, ease(seg(t, 0.3, 0.46))), lerp(180, 144, ease(seg(t, 0.3, 0.46))), t > 0.46); }
    if (t > 0.7) s += on ? pill(14, 182, '删错了，点一下撤销就回来', true) : pill(14, 182, '弹窗点惯了，删错也回不来', false);
    return s;
  } },

  'touch-target': { ab: ['热区太小', '热区44pt'], draw(t, on) {
    let s = phone(100, 10, 120, 160) + R(110, 30, 100, 26, { r: 4, f: C.gr2 }) + T(196, 48, '×', { a: 'middle', s: 14, f: C.ink, w: 700 });
    if (on) s += R(176, 24, 40, 40, { r: 6, f: 'none', s: C.blue, sw: 1.2, dash: '3 3' }) + T(240, 48, '44pt', { s: 12, f: C.blue, w: 600 });
    const u = ease(seg(t, 0.1, 0.35)), fx = lerp(150, 204, u), fy = lerp(150, 56, u);
    s += finger(fx, fy, t > 0.35 && t < 0.45 ? 0.45 : 0.25);
    if (t > 0.38) s += on ? T(160, 110, '关上了', { a: 'middle', s: 13, f: C.blue, w: 600 }) : T(160, 110, '没点中', { a: 'middle', s: 13, f: C.badInk, w: 600 });
    if (t > 0.6) s += on ? pill(14, 184, '按钮小，能点的范围大', true) : pill(14, 184, '手指比按钮粗，总点不中', false);
    return s;
  } },

  'layout-shift': { ab: AB, draw(t, on) {
    const load = 0.3, push = !on && t > load ? 56 : 0;
    let s = phone(96, 6, 128, 172);
    let y = 26;
    if (on) { s += R(106, y, 108, 50, { r: 4, f: t > load ? C.soft : C.gr2 }); y += 56; }
    else if (t > load) { s += R(106, y, 108, 50, { r: 4, f: C.soft }); y += 56; }
    s += lines(106, y, 108, 2, 11) + R(112, y + 26, 96, 22, { r: 11, f: C.blue }) + T(160, y + 41, '阅读全文', { a: 'middle', s: 11.5, f: '#fff', w: 600 });
    if (!on && t > load) s += box(112, 82, 96, 22, '广告', { r: 11, f: C.badBg, s: C.badLn, tc: C.badInk, ts: 11.5 });
    const u = ease(seg(t, 0.08, 0.36)), tx = 160, ty = on ? 26 + 56 + 26 + 11 : 26 + 26 + 11;
    s += finger(lerp(260, tx, u), lerp(170, ty, u), t > 0.36 && t < 0.46 ? 0.45 : 0.25);
    if (t > 0.6) s += on ? pill(12, 186, '图片的位置先占好，按钮不动', true) : pill(12, 186, '图片突然加载，点到了广告', false);
    return s;
  } },

  'fouc': { ab: AB, draw(t, on) {
    const css = 0.38;
    let s = browser(30, 14, 260, 140, '');
    const styled = on ? t > 0.08 : t > css;
    if (t > 0.04 && !styled) s += `<g style="font-family:'Times New Roman',serif">${T(42, 46, 'My Product', { s: 16, f: C.ink })}${T(42, 66, '• Home • About • Pricing', { s: 12, f: '#1a0dab' })}${T(42, 86, 'Welcome to my site. This is the', { s: 12, f: C.ink })}${T(42, 102, 'unstyled raw HTML version.', { s: 12, f: C.ink })}</g>` + T(220, 140, '丑样子', { s: 12, f: C.badInk, w: 600 });
    if (styled) s += R(30, 30, 260, 26, { f: C.ink }) + T(44, 48, '我的产品', { s: 12, f: '#fff', w: 600 }) + R(46, 70, 120, 12, { r: 3, f: C.ink }) + lines(46, 92, 220, 3, 12, C.gr) + R(46, 128, 70, 18, { r: 9, f: C.blue });
    s += T(30, 172, `打开后 ${(t * 1.2).toFixed(1)}秒`, { c: 'mono', s: 11.5, f: C.ink });
    if (t > 0.6) s += on ? pill(150, 178, '一出来就是好看的', true) : pill(150, 178, '先闪一下没样式的丑版', false);
    return s;
  } },

  'focus-trap': { ab: AB, draw(t, on) {
    let s = lines(20, 20, 280, 3, 14) + T(30, 160, '后面页面的链接', { s: 12, f: C.blue }) + R(0, 0, 320, 190, { f: C.ink, op: 0.18 });
    s += box(80, 40, 160, 100, '', { r: 10 }) + T(94, 60, '订阅邮件', { s: 12, w: 600, f: C.ink });
    const els = [[94, 70, 132, 20, '邮箱'], [94, 106, 60, 22, '取消'], [166, 106, 60, 22, '确定']];
    els.forEach(([x, y, w, h, l]) => { s += box(x, y, w, h, l, { r: 5, ts: 11 }); });
    const k = Math.floor(t / 0.16);
    let fx;
    if (k < 3) fx = els[k]; else if (k === 3) fx = on ? els[0] : [26, 146, 100, 20]; else fx = on ? els[1] : [26, 146, 100, 20];
    s += R(fx[0] - 3, fx[1] - 3, fx[2] + 6, fx[3] + 6, { r: 7, f: 'none', s: C.pen, sw: 2 });
    s += R(250, 8, 56, 22, { r: 5, f: C.ink }) + T(278, 23, 'Tab ×' + Math.min(5, k + 1), { a: 'middle', s: 11, f: '#fff' });
    if (t > 0.66) s += on ? pill(14, 184, 'Tab只在弹窗里转圈', true) : pill(14, 184, '按Tab，焦点跑到弹窗后面去了', false);
    return s;
  } },

  'reduced-motion': { ab: ['不管设置', '尊重设置'], draw(t, on) {
    let s = box(14, 14, 132, 30, '', { r: 8 }) + T(24, 34, '减少动态效果', { s: 11.5, f: C.ink }) + R(112, 22, 26, 14, { r: 7, f: C.ok }) + Cc(131, 29, 5, { f: '#fff' });
    const u = seg(t, 0.15, 0.55);
    if (on) s += box(110, 70, 140, 84, '新页面', { r: 10, op: u.toFixed(2) });
    else { const sc = 0.3 + 0.7 * easeOut(u), rot = (1 - u) * 160; s += `<g transform="translate(180 112) rotate(${rot.toFixed(1)}) scale(${sc.toFixed(2)}) translate(-70 -42)">${box(0, 0, 140, 84, '新页面', { r: 10, f: C.soft, s: C.blue, tc: C.blue })}</g>`; }
    if (t > 0.66) s += on ? pill(14, 182, '用户开了这个设置，就只淡入', true) : pill(14, 182, '开了设置，还是转着飞进来', false);
    return s;
  } },

  'haptic-feedback': { ab: AB, draw(t, on) {
    const tap = 0.3, buzz = on && t > tap && t < tap + 0.1;
    const dx = buzz ? Math.sin(t * 400) * 2 : 0;
    let s = `<g transform="translate(${dx.toFixed(1)} 0)">${phone(120, 14, 80, 150)}${T(134, 50, '静音模式', { s: 11, f: C.ink })}${R(152, 64, 34, 18, { r: 9, f: t > tap ? C.ok : C.gr })}${Cc(t > tap ? 177 : 161, 73, 6.5, { f: '#fff' })}</g>`;
    if (buzz) for (let i = 0; i < 3; i++) s += P(`M${110 - i * 7} ${60 + i * 2}Q${104 - i * 7} 90 ${110 - i * 7} ${120 - i * 2}M${210 + i * 7} ${60 + i * 2}Q${216 + i * 7} 90 ${210 + i * 7} ${120 - i * 2}`, { s: C.blue, sw: 1.6 });
    if (on && t > tap && t < tap + 0.2) s += T(240, 60, '咔哒', { s: 14, w: 700, f: C.blue });
    s += finger(lerp(240, 172, ease(seg(t, 0.1, tap))), lerp(150, 73, ease(seg(t, 0.1, tap))), 0.22);
    if (t > 0.6) s += on ? pill(14, 182, '拨动时手里轻轻「咔哒」一下', true) : pill(14, 182, '拨了，手上什么也没感觉到', false);
    return s;
  } },

  'dark-pattern': { ab: ['欺骗性设计', '正常设计'], draw(t, on) {
    let s = phone(100, 6, 120, 168) + T(160, 30, '会员管理', { a: 'middle', s: 12, w: 600, f: C.ink });
    if (!on) {
      s += R(112, 100, 96, 30, { r: 15, f: C.blue }) + T(160, 119, '继续享受特权', { a: 'middle', s: 11.5, f: '#fff', w: 600 }) + T(160, 160, '残忍放弃优惠', { a: 'middle', s: 8.5, f: C.gr });
      const pts = [[260, 60], [150, 60], [200, 140], [130, 120], [160, 158]]; const k = cl(t / 0.75) * (pts.length - 1), i = Math.min(pts.length - 2, Math.floor(k)), f = ease(k - i);
      s += cursor(lerp(pts[i][0], pts[i + 1][0], f), lerp(pts[i][1], pts[i + 1][1], f));
      if (t > 0.3) s += T(232, 100, '取消在哪？', { s: 12, f: C.badInk, w: 600 });
    } else {
      s += box(112, 100, 96, 28, '保留会员', { r: 14, ts: 11.5 }) + box(112, 134, 96, 28, '取消订阅', { r: 14, ts: 11.5 });
      const u = ease(seg(t, 0.1, 0.35)); s += cursor(lerp(260, 165, u), lerp(60, 146, u), t > 0.35 && t < 0.42);
      if (t > 0.42) s += T(160, 70, '已取消', { a: 'middle', s: 13, f: C.blue, w: 700 }) + T(160, 86, '到期前照常可用', { a: 'middle', s: 10.5 });
    }
    if (t > 0.7) s += on ? pill(14, 186, '想取消就能取消，一样大的按钮', true) : pill(14, 186, '取消按钮藏起来，还要被羞辱', false);
    return s;
  } },
};
