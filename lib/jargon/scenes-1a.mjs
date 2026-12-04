// 第一层 · 游戏手感（17个）
import { C, T, R, P, Cc, E, dot, box, arrow, pill, hero, cl, seg, lerp, ease, easeOut, penO } from './kit.mjs';

const AB = ['没有它', '有了它'];
const ground = (y = 150, x1 = 10, x2 = 310) => R(x1, y, x2 - x1, 186 - y, { f: C.paper }) + P(`M${x1} ${y}H${x2}`, { sw: 1.4 });
const badge = (x, y, s, f = C.ink) => R(x - 20, y - 15, 40, 21, { r: 6, f }) + T(x, y, s, { a: 'middle', s: 12, f: '#fff', w: 600 });

export default {
  'coyote-time': { ab: AB, draw(t, on) {
    let s = R(12, 118, 158, 68, { f: C.paper }) + P('M12 118H170V186', { sw: 1.5 }) + R(252, 118, 58, 68, { f: C.paper }) + P('M252 186V118H310', { sw: 1.5 });
    if (on) s += R(170, 62, 30, 56, { f: C.soft }) + T(185, 136, '宽限0.1秒', { a: 'middle', s: 12, f: C.blue, w: 600 });
    let x, y;
    if (t < 0.4) { x = 30 + (t / 0.4) * 152; y = 118; }
    else if (!on) { const u = seg(t, 0.4, 0.68); x = 182 + u * 14; y = 118 + u * u * 96; }
    else { const u = seg(t, 0.43, 0.76); x = lerp(182, 280, u); y = 118 - 4 * 62 * u * (1 - u); }
    s += hero(x, y, on ? C.blue : C.ink);
    if (t > 0.42 && t < 0.62) s += badge(x, y - 30, '按跳');
    if (t > 0.66) s += on ? pill(20, 34, '晚按了一点，照样跳过去', true) : pill(20, 34, '按了跳，还是掉下去了', false);
    return s;
  } },

  'jump-buffering': { ab: AB, draw(t, on) {
    let s = ground(150);
    let x = 110, y;
    if (t < 0.45) { const u = t / 0.45; y = 40 + u * u * 110; }
    else if (!on) y = 150;
    else { const u = seg(t, 0.45, 0.8); y = 150 - 4 * 70 * u * (1 - u); x = lerp(110, 210, u); }
    s += hero(x, y, on ? C.blue : C.ink);
    if (t > 0.34 && t < 0.5) s += badge(160, 64, '按跳') + T(160, 84, '离地还有一截', { a: 'middle', s: 11.5 });
    if (on && t > 0.36 && t < 0.47) s += T(110, 30, '已记下', { a: 'middle', s: 12, f: C.blue, w: 600 });
    if (t > 0.62) s += on ? pill(20, 30, '早按也算，一落地就跳', true) : pill(20, 30, '按早了，落地没跳', false);
    return s;
  } },

  'corner-correction': { ab: AB, draw(t, on) {
    let s = ground(170) + R(150, 72, 130, 14, { f: C.paper, s: C.ink, sw: 1.4 });
    let x = 146, y;
    const rise = (u) => lerp(170, 104, easeOut(u));
    if (t < 0.35) y = rise(seg(t, 0.08, 0.35));
    else if (!on) { y = lerp(104, 170, Math.pow(seg(t, 0.4, 0.62), 2)); if (t < 0.5) s += T(158, 98, '咚', { s: 15, w: 700, f: C.badInk }); }
    else if (t < 0.4) { y = 104; x = lerp(146, 136, seg(t, 0.35, 0.4)); }
    else if (t < 0.55) { x = 136; y = lerp(104, 62, easeOut(seg(t, 0.4, 0.55))); }
    else { const u = seg(t, 0.55, 0.72); x = lerp(136, 172, u); y = lerp(62, 72, u); }
    s += hero(x, y, on ? C.blue : C.ink);
    if (t > 0.3 && t < 0.42) s += penO(150, 90, 10, 9, 'cc') + T(118, 64, '只蹭到3像素', { s: 12, f: C.pen });
    if (on && t > 0.34 && t < 0.46) s += arrow(150, 112, 132, 112, { s: C.blue, sw: 2 });
    if (t > 0.66) s += on ? pill(14, 30, '自动推开几像素，顺利上去', true) : pill(14, 30, '擦到边角就被弹回来', false);
    return s;
  } },

  'hitstop': { ab: AB, draw(t, on) {
    let s = ground(140);
    const hit = 0.34, stop = on ? 0.16 : 0;
    let ax = lerp(50, 172, ease(seg(t, 0.08, hit))), ex = 196;
    const after = seg(t, hit + stop, hit + stop + 0.14);
    ex = lerp(196, 262, easeOut(after));
    const frozen = on && t >= hit && t < hit + stop;
    s += hero(ax, 140, C.ink, 20, 26) + R(ax + 10, 118, lerp(0, 14, seg(t, hit - 0.06, hit)), 6, { r: 3, f: C.ink });
    s += R(ex - 12, 112, 24, 28, { r: 5, f: frozen ? '#fff' : C.mute, s: frozen ? C.blue : 'none', sw: 2.5 });
    if (frozen) s += T(184, 96, '定格', { a: 'middle', s: 13, f: C.blue, w: 700 });
    // 底部帧条
    for (let i = 0; i < 16; i++) {
      const ft = i / 16, isStop = on && ft >= hit && ft < hit + stop;
      s += R(28 + i * 17, 160, 14, 14, { r: 2, f: isStop ? C.soft : '#fff', s: isStop ? C.blue : C.gr, sw: 1.2 });
    }
    s += P(`M${28 + t * 272} 156V178`, { s: C.pen, sw: 1.6 });
    if (t > 0.7) s += on ? pill(14, 30, '命中停4帧，打击有分量', true) : pill(14, 30, '打中了，像打在空气上', false);
    return s;
  } },

  'screen-shake': { ab: AB, draw(t, on) {
    const k = on ? 1 - seg(t, 0.3, 0.58) : 0;
    const dx = t > 0.3 && k > 0 ? Math.sin(t * 190) * 7 * k : 0, dy = t > 0.3 && k > 0 ? Math.cos(t * 160) * 5 * k : 0;
    let g = ground(140, -10, 330) + hero(70, 140) + R(220, 112, 26, 28, { r: 3, f: t < 0.3 ? C.mute : 'none' });
    if (t >= 0.3 && t < 0.55) { const r = lerp(8, 46, easeOut(seg(t, 0.3, 0.48))); g += Cc(233, 120, r, { f: C.bad, op: 1 - seg(t, 0.4, 0.55) }); for (let i = 0; i < 8; i++) { const a = i * Math.PI / 4; g += P(`M${233 + Math.cos(a) * r} ${120 + Math.sin(a) * r}l${Math.cos(a) * 12} ${Math.sin(a) * 12}`, { s: C.ink, sw: 2, op: 1 - seg(t, 0.4, 0.55) }); } }
    let s = R(6, 6, 308, 156, { r: 8, f: '#fff', s: C.gr, sw: 1 }) + `<g transform="translate(${dx.toFixed(1)} ${dy.toFixed(1)})">${g}</g>`;
    s += T(16, 24, '屏幕', { s: 11.5 });
    if (t > 0.62) s += on ? pill(14, 180, '镜头抖一下；设置里能关掉', true) : pill(14, 180, '炸了，但手上没感觉', false);
    return s;
  } },

  'impact-frame': { ab: AB, draw(t, on) {
    const hit = 0.4, flash = on && t >= hit && t < hit + 0.07;
    let s = '';
    if (flash) s += R(6, 6, 308, 150, { r: 8, f: C.ink });
    const ax = lerp(60, 168, ease(seg(t, 0.12, hit))), ex = lerp(196, 250, easeOut(seg(t, hit + (on ? 0.07 : 0), hit + 0.2)));
    const fg = flash ? '#fff' : C.ink;
    if (!flash) s += ground(140);
    s += hero(ax, 140, fg, 20, 26) + R(ex - 12, 112, 24, 28, { r: 5, f: flash ? '#fff' : C.mute });
    if (flash) for (let i = 0; i < 12; i++) { const a = i * Math.PI / 6; s += P(`M${188 + Math.cos(a) * 20} ${124 + Math.sin(a) * 20}L${188 + Math.cos(a) * 80} ${124 + Math.sin(a) * 60}`, { s: '#fff', sw: 2.5 }); }
    for (let i = 0; i < 12; i++) { const blk = on && i === 5; s += R(56 + i * 18, 164, 14, 16, { r: 2, f: blk ? C.ink : '#fff', s: C.gr, sw: 1 }); }
    s += T(14, 177, '帧', { s: 11.5 });
    if (t > 0.7) s += on ? pill(14, 30, '最重那一下，插一帧黑白', true) : pill(14, 30, '重击和轻击看着差不多', false);
    return s;
  } },

  'i-frames': { ab: AB, draw(t, on) {
    let s = ground(150);
    const px = 300 - Math.max(0, t - 0.15) / 0.45 * 260, cx = 80 + cl((t - 0.2) / 0.3) * 120;
    const rolling = t > 0.2 && t < 0.5, hitT = 0.395, hurt = !on && t > hitT;
    const blink = on && rolling ? (Math.floor(t * 60) % 2 ? 0.35 : 0.8) : 1;
    s += `<g opacity="${blink}">${rolling ? R(cx - 10, 136, 20, 14, { r: 7, f: on ? C.blue : C.ink }) : hero(cx, 150, on ? C.blue : C.ink)}</g>`;
    if (t > 0.15 && t < 0.6 && !(hurt && t > hitT + 0.01)) s += Cc(px, 140, 6, { f: C.bad });
    if (hurt && t < hitT + 0.12) s += T(cx, 112, '-30', { a: 'middle', s: 14, w: 700, f: C.badInk });
    const hp = hurt ? 0.7 : 1;
    s += T(14, 28, '血量', { s: 11.5 }) + R(46, 19, 90, 10, { r: 5, f: C.gr2 }) + R(46, 19, 90 * hp, 10, { r: 5, f: hp < 1 ? C.bad : C.blue });
    if (on && rolling) s += T(cx, 120, '翻滚中：无敌', { a: 'middle', s: 12, f: C.blue, w: 600 });
    if (t > 0.66) s += on ? pill(14, 182, '翻滚那几帧，子弹穿身而过', true) : pill(14, 182, '明明在翻滚，还是挨打', false);
    return s;
  } },

  'squash-and-stretch': { ab: AB, draw(t, on) {
    let s = ground(160);
    const p = (t * 2) % 1, h = 4 * p * (1 - p), yb = 160 - 110 * h, x = lerp(50, 270, t);
    let sx = 1, sy = 1;
    if (on) { const v = Math.abs(1 - 2 * p); sy = 1 + 0.38 * v * v; sx = 1 / sy; if (p < 0.05 || p > 0.95) { sy = 0.62; sx = 1.45; } }
    for (let k = 1; k <= 4; k++) { const tp = t - k * 0.02, pp = ((tp * 2) % 1 + 1) % 1; s += Cc(lerp(50, 270, tp), 160 - 110 * 4 * pp * (1 - pp) - 14, 14, { f: C.gr2, op: 0.5 - k * 0.1 }); }
    s += E(x, yb - 14 * sy, 14 * sx, 14 * sy, { f: on ? C.blue : C.ink });
    s += on ? pill(14, 182, '落地压扁、下落拉长，像有弹性', true) : pill(14, 182, '像一颗硬邦邦的钢珠', false);
    return s;
  } },

  'anticipation': { ab: AB, draw(t, on) {
    let s = ground(150);
    let y = 150, w = 16, h = 22;
    if (on) {
      if (t > 0.12 && t < 0.34) { const u = Math.sin(seg(t, 0.12, 0.34) * Math.PI / 2); h = 22 - 8 * u; w = 16 + 6 * u; }
      if (t >= 0.34) { const u = seg(t, 0.34, 0.66); y = 150 - 4 * 75 * u * (1 - u); }
      if (t > 0.14 && t < 0.34) s += T(160, 108, '先蹲一下', { a: 'middle', s: 12, f: C.blue, w: 600 });
    } else { const u = seg(t, 0.2, 0.52); y = 150 - 4 * 75 * u * (1 - u); }
    s += hero(160, y, on ? C.blue : C.ink, w, h);
    if (t > 0.7) s += on ? pill(14, 30, '蓄力再起跳，看得出要跳了', true) : pill(14, 30, '没预兆，突然就飞起来', false);
    return s;
  } },

  'follow-through': { ab: AB, draw(t, on) {
    let s = ground(150);
    const x = lerp(50, 200, ease(seg(t, 0.08, 0.42))), y = 150, moving = t < 0.42;
    let ex, ey;
    if (moving) { ex = x - 34; ey = y - 16 + Math.sin(t * 40) * 2; }
    else if (on) { const tau = (t - 0.42) / 0.58; const a = Math.exp(-4.5 * tau) * Math.sin(tau * 16); ex = x - 30 + 44 * a; ey = y - 6 - 10 * Math.abs(a); }
    else { ex = x - 9; ey = y - 2; }
    s += P(`M${x - 6} ${y - 20}Q${(x + ex) / 2 - 4} ${y - 22} ${ex.toFixed(1)} ${ey.toFixed(1)}`, { s: on ? C.blue : C.ink, sw: 4 });
    s += hero(x, y, on ? C.blue : C.ink, 16, 24);
    if (t > 0.6) s += on ? pill(14, 30, '人停了，披风还甩一下才停', true) : pill(14, 30, '人和披风一起急刹，很僵', false);
    return s;
  } },

  'juice': { ab: AB, draw(t, on) {
    const hits = [0.18, 0.52];
    let hp = 100, s = '';
    hits.forEach((h) => { if (t >= h) hp -= 10; });
    let shake = 0;
    hits.forEach((h) => { if (on && t >= h && t < h + 0.08) shake = Math.sin(t * 300) * 4; });
    s += R(18, 120, 76, 34, { r: 17, f: hits.some((h) => t >= h && t < h + 0.04) ? 'var(--blue-hi)' : C.blue }) + T(56, 142, '攻击', { a: 'middle', f: '#fff', w: 600 });
    let g = R(200, 70, 56, 64, { r: 8, f: hits.some((h) => on && t >= h && t < h + 0.03) ? '#fff' : C.mute, s: C.ink, sw: 1.4 });
    if (on) hits.forEach((h) => {
      const u = seg(t, h, h + 0.18);
      if (u > 0 && u < 1) {
        for (let i = 0; i < 9; i++) { const a = i * 0.7 + h * 10; g += Cc(228 + Math.cos(a) * 50 * u, 102 + Math.sin(a) * 40 * u, 3.5 * (1 - u) + 0.5, { f: i % 2 ? C.bad : C.blue }); }
        g += T(228, 62 - 24 * u, '-10', { a: 'middle', s: 16, w: 800, f: C.badInk, op: 1 - u });
      }
    });
    s += `<g transform="translate(${shake.toFixed(1)} 0)">${g}</g>`;
    s += T(228, 156, 'HP ' + hp, { a: 'middle', c: 'mono', w: 600, f: C.ink });
    if (t > 0.74) s += on ? pill(14, 30, '粒子＋闪白＋震一下＋飘字', true) : pill(14, 30, '只有数字在变，没感觉', false);
    return s;
  } },

  'input-lag': { ab: ['延迟120ms', '延迟16ms'], draw(t, on) {
    const press = 0.14, lag = on ? 0.045 : 0.34;
    let s = ground(130) + T(14, 24, '慢放10倍', { s: 11.5 });
    const pressed = t > press && t < 0.75;
    s += R(24, 40, 36, 30, { r: 6, f: pressed ? C.ink : '#fff', s: C.ink, sw: 1.4 }) + T(42, 60, '→', { a: 'middle', s: 15, f: pressed ? '#fff' : C.ink, w: 700 });
    const x = lerp(110, 260, cl((t - press - lag) / 0.4));
    s += hero(x, 130, on ? C.blue : C.ink);
    // 时间线
    const X = (u) => 24 + u * 280;
    s += P(`M24 158H304`, { s: C.gr, sw: 1.4 }) + Cc(X(press), 158, 4, { f: C.ink }) + T(X(press), 176, '按下', { a: 'middle', s: 11.5 });
    if (t > press + lag) s += Cc(X(press + lag), 158, 4, { f: on ? C.blue : C.bad }) + T(X(press + lag) + (on ? 30 : 0), 176, '动了', { a: 'middle', s: 11.5 });
    s += P(`M${X(t)} 150V166`, { s: C.pen, sw: 1.4 });
    if (t > 0.56) s += on ? pill(110, 30, '按下就动，跟手', true) : pill(110, 30, '按了一拍才动', false);
    return s;
  } },

  'fixed-timestep': { ab: ['跟着帧率算', '固定步长'], draw(t, on) {
    let s = '';
    const panel = (x, hz, hmul) => {
      let o = R(x, 30, 140, 120, { r: 8, f: '#fff', s: C.gr, sw: 1 }) + T(x + 10, 48, hz, { s: 12, w: 600, f: C.ink }) + P(`M${x + 10} 136H${x + 130}`, { sw: 1.4 });
      const u = seg(t, 0.1, 0.7), H = 70 * hmul;
      let d = '';
      for (let k = 0; k <= 30; k++) { const v = k / 30 * u; d += (k ? 'L' : 'M') + (x + 24 + v * 92).toFixed(1) + ' ' + (136 - 4 * H * v * (1 - v)).toFixed(1); }
      o += P(d, { s: C.bline, sw: 2, dash: '3 4' }) + hero(x + 24 + u * 92, 136 - 4 * H * u * (1 - u), on ? C.blue : C.ink, 12, 15);
      o += P(`M${x + 12} ${136 - H}H${x + 128}`, { s: C.gr, sw: 1, dash: '2 3' });
      return o;
    };
    s += panel(16, '60Hz屏', 1) + panel(164, '144Hz屏', on ? 1 : 1.32);
    s += T(14, 22, '同一个跳跃', { s: 11.5 });
    if (t > 0.72) s += on ? pill(14, 176, '什么屏都跳一样高', true) : pill(14, 176, '高刷屏上跳得更高', false);
    return s;
  } },

  'interpolation': { ab: AB, draw(t, on) {
    let s = ground(130) + T(14, 26, '物理每秒算8次（慢放）', { s: 11.5 });
    const n = 8, xs = (u) => 40 + u * 240;
    for (let i = 0; i <= n; i++) s += R(xs(i / n) - 3, 136, 6, 6, { r: 1, f: C.gr });
    const u = cl((t - 0.05) / 0.8), shown = on ? u : Math.floor(u * n) / n;
    s += hero(xs(shown), 130, on ? C.blue : C.ink);
    s += T(14, 160, '灰点：物理算出的位置', { s: 11.5 });
    if (t > 0.86) s += on ? pill(14, 182, '中间帧补上了，走得顺', true) : pill(14, 182, '只在灰点上，一格一格跳', false);
    return s;
  } },

  'camera-dead-zone': { ab: AB, draw(t, on) {
    const cxw = 160 + (t < 0.5 ? 16 * Math.sin(t * 40) : 0) + (t > 0.5 ? (t - 0.5) / 0.4 * 140 : 0);
    let cam = on ? Math.max(0, cxw - 200) : cxw - 160;
    let s = R(6, 6, 308, 160, { r: 8, f: '#fff', s: C.gr, sw: 1 });
    let g = '';
    for (let wx = -100; wx < 600; wx += 46) { const sx = wx - cam; if (sx > 8 && sx < 312) g += P(`M${sx.toFixed(1)} 150V${110 + (wx % 3) * 8}`, { s: C.gr, sw: 6 }); }
    s += g + P('M8 150H312', { sw: 1.4 });
    if (on) s += R(120, 60, 80, 96, { r: 4, f: 'none', s: C.blue, sw: 1.2, dash: '4 4' }) + T(160, 54, '死区', { a: 'middle', s: 12, f: C.blue, w: 600 });
    s += hero(cxw - cam, 150, on ? C.blue : C.ink);
    s += T(14, 24, '镜头画面', { s: 11.5 });
    if (t > 0.7) s += on ? pill(14, 182, '小晃动镜头不跟，走远了才跟', true) : pill(14, 182, '角色一动，整个世界跟着晃', false);
    return s;
  } },

  'rubber-banding': { ab: AB, draw(t, on) {
    let s = P('M290 20V150', { s: C.ink, sw: 2, dash: '4 3' }) + T(290, 166, '终点', { a: 'middle', s: 11.5 });
    const v = [1, 0.8, 0.64], names = ['第1', '第2', '你'];
    v.forEach((vi, i) => {
      const y = 40 + i * 40;
      s += P(`M20 ${y + 8}H300`, { s: C.gr2, sw: 1 });
      const x = on ? 30 + t * 220 * 0.9 + [14, 4, -6][i] + Math.sin(t * 9 + i) * 4 : 30 + t * 250 * vi;
      s += R(x - 14, y - 4, 26, 12, { r: 4, f: i === 2 ? (on ? C.blue : C.ink) : C.mute }) + T(14, y + 6, names[i], { s: 11.5, a: 'start' });
    });
    if (t > 0.72) s += on ? pill(14, 184, '落后的加速，一直咬得很紧', true) : pill(14, 184, '差距越拉越大，没悬念', false);
    return s;
  } },

  'frame-pacing': { ab: ['间隔不均', '间隔均匀'], draw(t, on) {
    const even = Array.from({ length: 12 }, (_, i) => i / 12);
    const uneven = [0, 0.03, 0.17, 0.2, 0.34, 0.36, 0.5, 0.53, 0.67, 0.7, 0.84, 0.86];
    const fr = on ? even : uneven;
    let s = T(14, 24, '两边都是每秒60帧（慢放）', { s: 11.5 });
    const X = (u) => 30 + u * 260;
    s += P('M30 150H290', { s: C.gr, sw: 1.4 });
    fr.forEach((f) => { s += P(`M${X(f)} 142V158`, { s: f <= t ? (on ? C.blue : C.ink) : C.gr, sw: 2 }); });
    const last = fr.filter((f) => f <= t).pop() ?? 0;
    s += Cc(X(last), 90, 12, { f: on ? C.blue : C.ink });
    s += T(14, 172, '竖线：每一帧画出来的时刻', { s: 11.5 });
    if (t > 0.88) s += on ? pill(140, 40, '步子一样大，顺', true) : pill(140, 40, '一快一慢，看着一顿一顿', false);
    return s;
  } },
};
