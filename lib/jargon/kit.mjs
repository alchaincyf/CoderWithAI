// 行话图鉴的画图小工具：全是返回 SVG 字符串的纯函数，服务端（首屏静态帧）和浏览器（动画）共用。
// 画布统一 320×190。颜色走站点的 CSS 变量，样式类在 globals.css 的 .jsc 下。

export const W = 320, H = 190;
export const cl = (x, a = 0, b = 1) => Math.min(b, Math.max(a, x));
export const seg = (t, a, b) => cl((t - a) / (b - a));
export const lerp = (a, b, u) => a + (b - a) * u;
export const ease = (u) => (u < 0.5 ? 2 * u * u : 1 - Math.pow(-2 * u + 2, 2) / 2);
export const easeOut = (u) => 1 - (1 - u) * (1 - u);
export const pulse = (t, a, b) => { const u = seg(t, a, b); return u <= 0 || u >= 1 ? 0 : Math.sin(u * Math.PI); };
export const on2 = (t, a) => t >= a; // 某一刻之后出现
const n1 = (v) => (Math.round(v * 10) / 10).toString();

export const C = {
  ink: 'var(--ink)', ink2: 'var(--ink-2)', mute: 'var(--ink-3)', gr: '#cfcdc5', gr2: '#e4e2da', paper: '#e9e7e0',
  blue: 'var(--blue)', soft: 'var(--blue-soft)', bline: 'var(--blue-line)',
  bad: '#e7a93a', badBg: 'var(--warn-bg)', badLn: 'var(--warn-line)', badInk: 'var(--warn-ink)',
  pen: 'var(--pen)', mark: 'var(--mark)', ok: 'var(--ok)', white: '#fff',
};

export const esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');

// 文字：a 对齐、c 类、s 字号、w 字重、f 颜色、op 透明度
export function T(x, y, s, o = {}) {
  const a = [`x="${n1(x)}"`, `y="${n1(y)}"`], st = [];
  if (o.a) a.push(`text-anchor="${o.a}"`);
  if (o.c) a.push(`class="${o.c}"`);
  if (o.s) st.push(`font-size:${o.s}px`);
  if (o.w) st.push(`font-weight:${o.w}`);
  if (o.f) st.push(`fill:${o.f}`);
  if (o.op != null) st.push(`opacity:${o.op}`);
  if (st.length) a.push(`style="${st.join(';')}"`);
  return `<text ${a.join(' ')}>${esc(s)}</text>`;
}
const sty = (o, defFill = 'none') => {
  const st = [`fill:${o.f ?? defFill}`];
  if (o.s) st.push(`stroke:${o.s}`);
  if (o.s || o.sw) st.push(`stroke-width:${o.sw ?? 1.5}`);
  if (o.dash) st.push(`stroke-dasharray:${o.dash}`);
  if (o.op != null) st.push(`opacity:${o.op}`);
  if (o.s) st.push('stroke-linecap:round;stroke-linejoin:round');
  return `style="${st.join(';')}"`;
};
export const R = (x, y, w, h, o = {}) => `<rect x="${n1(x)}" y="${n1(y)}" width="${n1(Math.max(0, w))}" height="${n1(Math.max(0, h))}" rx="${o.r ?? 0}" ${sty(o, o.f ?? 'none')}/>`;
export const P = (d, o = {}) => `<path d="${d}" ${sty({ s: C.ink, ...o })}/>`;
export const Cc = (x, y, r, o = {}) => `<circle cx="${n1(x)}" cy="${n1(y)}" r="${r}" ${sty(o, o.f ?? C.ink)}/>`;
export const E = (x, y, rx, ry, o = {}) => `<ellipse cx="${n1(x)}" cy="${n1(y)}" rx="${rx}" ry="${ry}" ${sty(o, o.f ?? 'none')}/>`;
export const dot = (x, y, r = 5, f = C.ink, op) => Cc(x, y, r, { f, op });

// 带字的框
export function box(x, y, w, h, label = '', o = {}) {
  const f = o.f ?? '#fff', s = o.s ?? C.ink;
  let out = R(x, y, w, h, { r: o.r ?? 6, f, s, sw: o.sw ?? 1.4, dash: o.dash, op: o.op });
  if (label !== '') {
    const lines = String(label).split('\n'), ts = o.ts ?? 12, lh = ts * 1.3;
    lines.forEach((ln, i) => { out += T(x + w / 2, y + h / 2 + ts * 0.36 + (i - (lines.length - 1) / 2) * lh, ln, { a: 'middle', s: ts, f: o.tc ?? C.ink, w: o.w ?? 500, op: o.op }); });
  }
  return out;
}
// 直线箭头
export function arrow(x1, y1, x2, y2, o = {}) {
  const c = o.s ?? C.ink, sw = o.sw ?? 1.6, L = o.head ?? 7, ang = Math.atan2(y2 - y1, x2 - x1);
  const h1 = [x2 - L * Math.cos(ang - 0.5), y2 - L * Math.sin(ang - 0.5)], h2 = [x2 - L * Math.cos(ang + 0.5), y2 - L * Math.sin(ang + 0.5)];
  return P(`M${n1(x1)} ${n1(y1)}L${n1(x2)} ${n1(y2)}`, { s: c, sw, dash: o.dash, op: o.op }) + P(`M${n1(h1[0])} ${n1(h1[1])}L${n1(x2)} ${n1(y2)}L${n1(h2[0])} ${n1(h2[1])}`, { s: c, sw, op: o.op });
}
// 二次曲线箭头
export function arrowQ(x1, y1, cx, cy, x2, y2, o = {}) {
  const c = o.s ?? C.ink, sw = o.sw ?? 1.6, L = 7, ang = Math.atan2(y2 - cy, x2 - cx);
  const h1 = [x2 - L * Math.cos(ang - 0.5), y2 - L * Math.sin(ang - 0.5)], h2 = [x2 - L * Math.cos(ang + 0.5), y2 - L * Math.sin(ang + 0.5)];
  return P(`M${n1(x1)} ${n1(y1)}Q${n1(cx)} ${n1(cy)} ${n1(x2)} ${n1(y2)}`, { s: c, sw, dash: o.dash, op: o.op }) + P(`M${n1(h1[0])} ${n1(h1[1])}L${n1(x2)} ${n1(y2)}L${n1(h2[0])} ${n1(h2[1])}`, { s: c, sw, op: o.op });
}
// 状态提示条：ok=true 蓝，false 黄
export function pill(x, y, txt, ok, o = {}) {
  const w = [...txt].reduce((a, ch) => a + (/[\x00-\xff]/.test(ch) ? 7.2 : 13), 0) + 22;
  const X = o.a === 'middle' ? x - w / 2 : o.a === 'end' ? x - w : x;
  return R(X, y - 15, w, 22, { r: 11, f: ok ? C.soft : C.badBg, s: ok ? C.bline : C.badLn, sw: 1 }) + T(X + 11, y, txt, { s: 12.5, w: 600, f: ok ? C.blue : C.badInk });
}
// 在 [a,b] 时间段里从 (x1,y1) 飞到 (x2,y2) 的小球；之外不画
export function fly(t, a, b, x1, y1, x2, y2, r = 5, f = C.ink) {
  if (t < a || t > b) return '';
  const u = ease(seg(t, a, b));
  return dot(lerp(x1, x2, u), lerp(y1, y2, u), r, f);
}
export const flyPos = (t, a, b, x1, y1, x2, y2) => { const u = ease(seg(t, a, b)); return [lerp(x1, x2, u), lerp(y1, y2, u)]; };

// 常用小物件
export function server(x, y, label = '服务器', o = {}) {
  const w = o.w ?? 70, h = o.h ?? 56, s = o.s ?? C.ink, f = o.f ?? '#fff';
  let out = R(x, y, w, h, { r: 7, f, s, sw: 1.4, op: o.op });
  for (let i = 0; i < 2; i++) out += P(`M${x + 10} ${y + 14 + i * 11}H${x + w - 22}`, { s: C.gr, sw: 2.4, op: o.op }) + Cc(x + w - 13, y + 14 + i * 11, 2.2, { f: o.led ?? C.ok, op: o.op });
  if (label) out += T(x + w / 2, y + h - 9, label, { a: 'middle', s: 11.5, f: o.tc ?? C.ink, w: 600, op: o.op });
  return out;
}
export function db(x, y, label = '数据库', o = {}) {
  const w = o.w ?? 60, h = o.h ?? 62, s = o.s ?? C.ink, f = o.f ?? '#fff', ry = 8;
  return P(`M${x} ${y + ry}V${y + h - ry}A${w / 2} ${ry} 0 0 0 ${x + w} ${y + h - ry}V${y + ry}`, { s, f, sw: 1.4, op: o.op }) + E(x + w / 2, y + ry, w / 2, ry, { f, s, sw: 1.4, op: o.op }) + (label ? T(x + w / 2, y + h / 2 + 10, label, { a: 'middle', s: 11.5, w: 600, f: o.tc ?? C.ink, op: o.op }) : '');
}
export function user(x, y, f = C.ink, sc = 1, op) {
  return Cc(x, y - 7 * sc, 5 * sc, { f, op }) + P(`M${n1(x - 8 * sc)} ${n1(y + 9 * sc)}Q${n1(x - 8 * sc)} ${n1(y)} ${n1(x)} ${n1(y)}Q${n1(x + 8 * sc)} ${n1(y)} ${n1(x + 8 * sc)} ${n1(y + 9 * sc)}Z`, { s: 'none', f, op });
}
export function phone(x, y, w = 70, h = 120, o = {}) {
  return R(x, y, w, h, { r: 12, f: o.f ?? '#fff', s: C.ink, sw: 1.6 }) + R(x + w / 2 - 10, y + 5, 20, 4, { r: 2, f: C.gr });
}
export function browser(x, y, w, h, title = '', o = {}) {
  let out = R(x, y, w, h, { r: 8, f: o.f ?? '#fff', s: C.ink, sw: 1.4 }) + P(`M${x} ${y + 16}H${x + w}`, { s: C.gr2, sw: 1.2 });
  for (let i = 0; i < 3; i++) out += Cc(x + 9 + i * 8, y + 8, 2.3, { f: C.gr });
  if (title) out += T(x + 36, y + 12, title, { s: 9.5, f: C.mute });
  return out;
}
export const lock = (x, y, f = C.ink) => R(x - 6, y - 2, 12, 9, { r: 2, f }) + P(`M${x - 3.5} ${y - 2}V${y - 5}A3.5 3.5 0 0 1 ${x + 3.5} ${y - 5}V${y - 2}`, { s: f, sw: 1.6 });
export const check = (x, y, f = C.blue, sc = 1) => P(`M${n1(x - 5 * sc)} ${n1(y)}l${n1(3.5 * sc)} ${n1(3.5 * sc)} ${n1(7 * sc)} ${n1(-8 * sc)}`, { s: f, sw: 2.2 });
export const cross = (x, y, f = C.bad, sc = 1) => P(`M${n1(x - 4.5 * sc)} ${n1(y - 4.5 * sc)}l${n1(9 * sc)} ${n1(9 * sc)}M${n1(x + 4.5 * sc)} ${n1(y - 4.5 * sc)}l${n1(-9 * sc)} ${n1(9 * sc)}`, { s: f, sw: 2.2 });
export function clock(x, y, r, frac = 0, f = C.ink) {
  const a = -Math.PI / 2 + frac * Math.PI * 2;
  return Cc(x, y, r, { f: '#fff', s: f, sw: 1.4 }) + P(`M${x} ${y}L${n1(x + Math.cos(a) * r * 0.75)} ${n1(y + Math.sin(a) * r * 0.75)}`, { s: f, sw: 1.6 });
}
// 进度条
export const bar = (x, y, w, h, frac, f = C.blue, bg = C.gr2) => R(x, y, w, h, { r: h / 2, f: bg }) + R(x, y, w * cl(frac), h, { r: h / 2, f });
// 计数器：标签 + 数字
export const counter = (x, y, label, n, ok, o = {}) => T(x, y, `${label} ${n}`, { c: 'mono', w: 600, f: ok ? C.blue : C.ink, a: o.a });
// 小方块人物（游戏场景）
export const hero = (x, y, f = C.ink, w = 14, h = 18) => R(x - w / 2, y - h, w, h, { r: 4, f });

// —— 朱笔：和站点 lib/pen.ts 同一套手抖算法 ——
function seeded(t) { let h = 7; for (const c of t) h = (h * 31 + c.charCodeAt(0)) % 233280; return () => (h = (h * 9301 + 49297) % 233280) / 233280; }
function smooth(p) {
  let d = `M${p[0][0].toFixed(1)} ${p[0][1].toFixed(1)}`;
  for (let i = 1; i < p.length - 1; i++) { const m = [(p[i][0] + p[i + 1][0]) / 2, (p[i][1] + p[i + 1][1]) / 2]; d += ` Q${p[i][0].toFixed(1)} ${p[i][1].toFixed(1)} ${m[0].toFixed(1)} ${m[1].toFixed(1)}`; }
  const l = p[p.length - 1]; return d + ` L${l[0].toFixed(1)} ${l[1].toFixed(1)}`;
}
export function penO(cx, cy, rx, ry, seed = 'o') {
  const r = seeded(seed + 'o'), p = [], n = 26, a0 = -2.75 + (r() - 0.5) * 0.3, turn = Math.PI * 2 * (1.08 + r() * 0.06);
  for (let i = 0; i <= n; i++) { const t = i / n, a = a0 + t * turn, j = 1 + (r() - 0.5) * 0.07; p.push([cx + Math.cos(a) * rx * j, cy + Math.sin(a) * ry * j - t * ry * 0.18]); }
  return `<path class="pen" d="${smooth(p)}"/>`;
}
export function penArrow(x1, y1, x2, y2, bend = 0.25, seed = 'a') {
  const r = seeded(seed + 'a'), mx = (x1 + x2) / 2, my = (y1 + y2) / 2, dx = x2 - x1, dy = y2 - y1;
  const cx = mx - dy * bend + (r() - 0.5) * 4, cy = my + dx * bend + (r() - 0.5) * 4;
  const ang = Math.atan2(y2 - cy, x2 - cx), L = 8;
  const h1 = [x2 - L * Math.cos(ang - 0.45), y2 - L * Math.sin(ang - 0.45)], h2 = [x2 - L * Math.cos(ang + 0.45), y2 - L * Math.sin(ang + 0.45)];
  return `<path class="pen" d="M${x1} ${y1} Q${cx.toFixed(1)} ${cy.toFixed(1)} ${x2} ${y2}"/><path class="pen" d="M${h1[0].toFixed(1)} ${h1[1].toFixed(1)} L${x2} ${y2} L${h2[0].toFixed(1)} ${h2[1].toFixed(1)}"/>`;
}
export function penU(x1, x2, y, seed = 'u') {
  const r = seeded(seed + 'u'), p = [];
  for (let i = 0; i <= 6; i++) { const t = i / 6; p.push([x1 + (x2 - x1) * t, y + (r() - 0.5) * 2.4]); }
  return `<path class="pen" d="${smooth(p)}"/>`;
}
export const penX = (x, y, s = 7) => `<path class="pen" d="M${x - s} ${y - s}L${x + s} ${y + s}M${x + s} ${y - s}L${x - s} ${y + s}"/>`;
export const hand = (x, y, s, o = {}) => T(x, y, s, { c: 'hand', a: o.a, s: o.s });

// 打字效果：t 在 [a,b] 内逐字出现
export const typed = (t, a, b, s) => s.slice(0, Math.round(seg(t, a, b) * [...s].length));
