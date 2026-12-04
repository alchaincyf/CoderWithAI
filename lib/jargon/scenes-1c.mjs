// 第一层 · 信息与界面组织（14个）
import { C, T, R, P, Cc, dot, box, arrow, pill, phone, browser, user, check, cross, cl, seg, lerp, ease, typed, penO, hand } from './kit.mjs';
import { cursor } from './scenes-1b.mjs';

const AB = ['没有它', '有了它'];
const along = (pts, u) => { const k = cl(u) * (pts.length - 1), i = Math.min(pts.length - 2, Math.floor(k)), f = ease(k - i); return [lerp(pts[i][0], pts[i + 1][0], f), lerp(pts[i][1], pts[i + 1][1], f)]; };
const toggle = (x, y, onv) => R(x, y, 22, 12, { r: 6, f: onv ? C.ok : C.gr }) + Cc(onv ? x + 16 : x + 6, y + 6, 4, { f: '#fff' });

export default {
  'progressive-disclosure': { ab: ['全摆出来', '按需展开'], draw(t, on) {
    const all = ['自动保存', '夜间模式', '通知', '代理端口', '缓存上限', '日志级别', '实验功能', 'GPU加速', '同步间隔', '字体渲染', '调试面板', '重置'];
    let s = box(60, 8, 200, 172, '', { r: 10 }) + T(74, 28, '设置', { s: 13, w: 700, f: C.ink });
    if (!on) { all.forEach((n, i) => { s += T(74, 46 + i * 11.4, n, { s: 9.5, f: C.ink2 }) + toggle(226, 38 + i * 11.4, i % 3 === 0); }); const [x, y] = along([[280, 60], [150, 120], [200, 80], [130, 160]], t / 0.8); s += cursor(x, y); if (t > 0.3) s += T(268, 30, '晕', { s: 14, f: C.badInk, w: 700 }); }
    else {
      all.slice(0, 3).forEach((n, i) => { s += T(74, 54 + i * 24, n, { s: 12.5, f: C.ink }) + toggle(222, 44 + i * 24, i === 0); });
      const open = t > 0.45;
      s += T(74, 128, (open ? '▾' : '▸') + ' 高级设置', { s: 12, f: C.blue, w: 600 });
      if (open) all.slice(3, 7).forEach((n, i) => { s += T(84, 146 + i * 9, n, { s: 8.5, f: C.mute }); });
      const u = ease(seg(t, 0.2, 0.42)); s += cursor(lerp(280, 110, u), lerp(170, 126, u), t > 0.42 && t < 0.5);
    }
    if (t > 0.7) s += on ? pill(14, 186, '常用3个摆出来，其余点开才有', true) : pill(14, 186, '12个开关全摊开，找不到要的', false);
    return s;
  } },

  'information-scent': { ab: ['线索弱', '线索强'], draw(t, on) {
    const items = on ? ['价格', 'API文档', '下载', '博客'] : ['产品', '资源', '服务', '更多'];
    let s = T(14, 24, '目标：找到API文档', { s: 12.5, w: 600, f: C.ink }) + R(14, 38, 292, 30, { r: 8, f: '#fff', s: C.gr, sw: 1 });
    items.forEach((n, i) => { s += T(36 + i * 72, 58, n, { s: 12.5, f: C.ink }); });
    if (on) { const u = ease(seg(t, 0.1, 0.32)); s += cursor(lerp(160, 122, u), lerp(160, 60, u), t > 0.32 && t < 0.4); if (t > 0.36) s += box(96, 78, 120, 60, 'API文档', { f: C.soft, s: C.blue, tc: C.blue, w: 600 }) + check(200, 92); }
    else {
      const visits = [[1, 0.12, ['博客', '案例']], [3, 0.38, ['关于', '招聘']], [2, 0.6, ['咨询', '培训']]];
      let cur = [160, 160];
      visits.forEach(([i, at, sub]) => { if (t > at) { cur = [44 + i * 72, 60]; if (t < at + 0.22) s += box(26 + i * 72, 74, 70, 46, sub.join('\n'), { ts: 11 }) + cross(84 + i * 72, 84); } });
      s += cursor(cur[0], cur[1]);
    }
    if (t > 0.82) s += on ? pill(14, 180, '字面上就写着，一次点对', true) : pill(14, 180, '每个都像，又每个都不是，挨个试', false);
    return s;
  } },

  'visual-hierarchy': { ab: ['都一样重', '有主次'], draw(t, on) {
    let s = box(40, 14, 170, 160, '', { r: 10 });
    const order = on ? [[60, 50], [60, 96], [60, 146]] : [[60, 150], [60, 40], [60, 100], [140, 70]];
    if (on) s += T(56, 48, '降噪耳机 Pro', { s: 18, w: 800, f: C.ink }) + T(56, 66, '通勤路上安静一点', { s: 11, f: C.mute }) + T(56, 100, '¥899', { s: 22, w: 800, f: C.ink }) + R(56, 130, 138, 32, { r: 8, f: C.blue }) + T(125, 151, '立即购买', { a: 'middle', s: 13, f: '#fff', w: 700 });
    else s += [['降噪耳机 Pro', 44], ['通勤路上安静一点', 70], ['限时优惠 包邮', 96], ['¥899', 122], ['立即购买', 150]].map(([x, y]) => T(56, y, x, { s: 12.5, f: C.ink2 })).join('');
    const k = Math.min(order.length - 1, Math.floor(t / 0.2));
    for (let i = 0; i <= k; i++) { const [x, y] = order[i]; s += Cc(x - 18 + 0, y - 4, 8, { f: on ? C.blue : C.bad }) + T(x - 18, y, String(i + 1), { a: 'middle', s: 10, f: '#fff', w: 700 }); if (i) { const [px, py] = order[i - 1]; s += P(`M${px - 18} ${py - 4}L${x - 18} ${y - 4}`, { s: on ? C.bline : C.badLn, sw: 1.4, dash: '3 3' }); } }
    s += T(228, 40, '眼睛先看哪', { s: 12, w: 600, f: C.ink });
    if (t > 0.72) s += on ? pill(220, 180, '名字→价格→按钮', true, { a: 'middle' }) : pill(220, 180, '眼睛到处乱跳', false, { a: 'middle' });
    return s;
  } },

  'mental-model': { ab: ['用户以为', '程序实际'], draw(t, on) {
    let s = user(40, 120, C.ink, 1.4) + browser(110, 60, 120, 90, '笔记.txt') + T(122, 98, '写了一下午……', { s: 11.5, f: C.ink });
    s += P('M52 92Q60 60 100 52', { s: C.gr, sw: 1.2 }) + box(70, 10, 150, 36, '关掉窗口，自动就存好了', { r: 18, f: '#fff', s: C.gr, ts: 11.5 });
    const close = t > 0.35;
    s += Cc(222, 69, 5, { f: close ? C.pen : C.gr });
    if (close) s += on ? box(236, 80, 74, 50, '没点保存\n全丢了', { f: C.badBg, s: C.badLn, tc: C.badInk, ts: 11.5 }) : box(236, 80, 74, 50, '存好了', { f: C.soft, s: C.blue, tc: C.blue, ts: 12 });
    if (t > 0.6) s += on ? pill(14, 182, '程序：没点保存就丢——和用户想的不一样', false) : pill(14, 182, '用户以为：像备忘录一样自动保存', true);
    return s;
  } },

  'above-the-fold': { ab: ['重要的在下面', '重要的在首屏'], draw(t, on) {
    let s = phone(110, 8, 100, 176);
    if (!on) s += R(118, 24, 84, 84, { r: 6, f: C.gr2 }) + T(160, 70, '大图', { a: 'middle', s: 12 }) + R(118, 114, 84, 8, { r: 3, f: C.ink }) + R(124, 140, 72, 20, { r: 10, f: C.blue }) + T(160, 154, '注册', { a: 'middle', s: 11, f: '#fff', w: 600 });
    else s += R(118, 24, 84, 12, { r: 3, f: C.ink }) + R(118, 42, 70, 7, { r: 3, f: C.gr }) + R(124, 58, 72, 20, { r: 10, f: C.blue }) + T(160, 72, '注册', { a: 'middle', s: 11, f: '#fff', w: 600 }) + R(118, 86, 84, 40, { r: 6, f: C.gr2 });
    s += R(111, 130, 98, 53, { f: '#f3f3ef', op: 0.78 }) + P('M96 130H224', { s: C.pen, sw: 1.6, dash: '5 4' }) + T(232, 134, '首屏线', { s: 12, f: C.pen });
    s += T(232, 156, '不滑就看不到', { s: 11, f: C.mute });
    s += on ? pill(14, 30, '注册按钮在第一屏', true) : pill(14, 30, '大图占满首屏，按钮要往下翻', false);
    return s;
  } },

  'happy-path': { ab: ['只写快乐路径', '补上其他路径'], draw(t, on) {
    const st = [['填表', 20], ['提交', 92], ['支付', 164], ['成功', 236]];
    let s = st.map(([n, x]) => box(x, 40, 60, 30, n, { r: 8, f: n === '成功' ? C.soft : '#fff', s: n === '成功' ? C.blue : C.ink, tc: n === '成功' ? C.blue : C.ink })).join('');
    for (let i = 0; i < 3; i++) s += arrow(st[i][1] + 60, 55, st[i + 1][1], 55);
    if (on) s += P('M194 70V110', { s: C.ink, sw: 1.4 }) + box(150, 112, 88, 28, '余额不足→去充值', { ts: 10.5, r: 6 }) + P('M122 70V146', { s: C.ink, sw: 1.4 }) + box(78, 148, 88, 26, '断网→自动重试', { ts: 10.5, r: 6 });
    const a = [[50, 55], [122, 55], [194, 55], [266, 55]];
    const u1 = seg(t, 0.05, 0.35); const [x1, y1] = along(a, u1); s += dot(x1, y1 - 18, 5, C.blue);
    if (t > 0.4) {
      const pts = on ? [[50, 55], [122, 55], [194, 55], [194, 102]] : [[50, 55], [122, 55], [194, 55], [194, 100]];
      const [x2, y2] = along(pts, seg(t, 0.4, 0.7)); s += dot(x2, y2 - (y2 < 60 ? 18 : 0), 5, C.ink);
      if (t > 0.7) s += on ? check(246, 126) : cross(194, 108) + T(208, 112, '白屏', { s: 12, f: C.badInk, w: 600 });
    }
    s += T(14, 24, '两个用户走一遍', { s: 11.5 });
    if (t > 0.76) s += on ? pill(14, 186, '出错的路也想好了怎么走', true) : pill(14, 186, '顺的时候没问题，余额一不够就崩', false);
    return s;
  } },

  'edge-case': { ab: AB, draw(t, on) {
    const vals = [['25', '✓ 25岁', '✓ 25岁'], ['（空）', '崩溃', '请填写年龄'], ['0', '✓ 0岁', '年龄不能为0'], ['-3', '✓ -3岁', '不能是负数'], ['二十', '崩溃', '请填数字']];
    let s = T(20, 26, '年龄输入框，挨个试', { s: 12, w: 600, f: C.ink }) + T(40, 50, '输入', { s: 11.5 }) + T(140, 50, '结果', { s: 11.5 }) + P('M20 56H300', { s: C.gr, sw: 1 });
    vals.forEach(([v, bad, good], i) => {
      if (t < 0.08 + i * 0.15) return;
      const y = 76 + i * 22, isBad = !on && (bad === '崩溃' || bad.includes('-3') || bad.includes('0岁')) && i > 0;
      s += T(40, y, v, { s: 12.5, f: C.ink, c: 'mono' }) + T(140, y, on ? good : bad, { s: 12.5, w: 600, f: on ? (i ? C.blue : C.ink) : isBad ? C.badInk : C.ink });
    });
    if (t > 0.85) s += on ? pill(200, 30, '奇怪的输入都接住了', true) : pill(190, 30, '只试了25，别的全没想', false);
    return s;
  } },

  'information-architecture': { ab: ['平铺', '分好层'], draw(t, on) {
    const f = ['改密码', '头像', '发票', '退款', '导出', '通知', '主题', '语言', '订单', '草稿', '回收站', '绑定手机'];
    const grp = [0, 0, 1, 1, 2, 3, 3, 3, 1, 2, 2, 0], heads = ['账户', '订单与钱', '内容', '偏好'];
    const scat = f.map((_, i) => [20 + ((i * 97) % 230), 30 + ((i * 53) % 120)]);
    const cnt = [0, 0, 0, 0];
    const tgt = f.map((_, i) => { const g = grp[i], k = cnt[g]++; return [10 + g * 77, 46 + k * 30]; });
    const u = on ? ease(seg(t, 0.1, 0.5)) : 0;
    let s = '';
    if (on && t > 0.4) heads.forEach((h, g) => { s += T(44 + g * 77, 32, h, { a: 'middle', s: 12.5, w: 700, f: C.blue }); });
    f.forEach((n, i) => { const x = lerp(scat[i][0], tgt[i][0], u), y = lerp(scat[i][1], tgt[i][1], u); s += box(x, y, 68, 24, n, { r: 6, ts: 11, f: on && t > 0.5 ? C.soft : '#fff', s: on && t > 0.5 ? C.bline : C.ink }); });
    if (t > 0.65) s += on ? pill(14, 182, '分组、起名、放到该放的层级', true) : pill(14, 182, '12个功能平铺，用户找不到', false);
    return s;
  } },

  'card-sorting': { draw(t) {
    const cards = ['改密码', '发票', '头像', '退款', '导出', '订单'], pile = [0, 1, 0, 1, 2, 1];
    const labels = ['账户的事', '钱的事', '其他'];
    let s = T(14, 22, '请用户自己分组', { s: 12, w: 600, f: C.ink });
    const cnt = [0, 0, 0];
    cards.forEach((c, i) => {
      const at = 0.08 + i * 0.1, u = ease(seg(t, at, at + 0.09)), p = pile[i], k = cnt[p]++;
      const x = lerp(20 + i * 48, 22 + p * 100, u), y = lerp(36, 92 + k * 26, u);
      s += box(x, y, 64, 22, c, { r: 5, ts: 11 });
      if (u > 0 && u < 1) s += Cc(x + 32, y + 11, 12, { f: C.ink, op: 0.2 });
    });
    if (t > 0.72) labels.forEach((l, i) => { s += hand(26 + i * 100, 84, l, { s: 15 }); });
    if (t > 0.8) s += pill(14, 184, '看用户怎么分，菜单就照着分', true);
    return s;
  } },

  'microcopy': { ab: ['看不懂的报错', '说人话'], draw(t, on) {
    const fixed = on && t > 0.62;
    let s = box(40, 20, 240, 120, '', { r: 10 }) + T(56, 44, '邮箱', { s: 12, f: C.ink }) + box(56, 52, 208, 28, '', { r: 6, s: t > 0.25 && !fixed ? (on ? C.pen : C.ink) : C.ink });
    s += T(66, 71, fixed ? 'abc@qq.com' : 'abc.qq.com', { s: 12.5, c: 'mono', f: C.ink });
    if (t > 0.25 && !fixed) s += on ? T(56, 100, '邮箱里少了 @，比如 abc@qq.com', { s: 12, f: C.pen, w: 600 }) : T(56, 100, 'Error: Invalid input (422)', { s: 12, c: 'mono', f: C.badInk });
    if (!on && t > 0.4) s += T(232, 126, '？？', { s: 18, w: 800, f: C.badInk });
    if (fixed) s += check(250, 66);
    if (t > 0.72) s += on ? pill(14, 176, '告诉用户错在哪、怎么改', true) : pill(14, 176, '错误码丢给用户，看不懂', false);
    return s;
  } },

  'design-token': { ab: ['写死颜色', '用令牌'], draw(t, on) {
    const ch = 0.3, newc = '#1b8556';
    const col = (i) => (t < ch ? C.blue : on ? newc : (t > ch + 0.1 + i * 0.12 && i !== 1 ? newc : C.blue));
    let s = '';
    if (on) s += box(110, 12, 100, 30, 'color.brand', { r: 8, f: t > ch ? '#eaf6ef' : C.soft, s: t > ch ? newc : C.blue, tc: t > ch ? newc : C.blue, ts: 12 }) + [60, 160, 260].map((x) => P(`M160 42L${x} 70`, { s: C.gr, sw: 1.2, dash: '3 3' })).join('');
    s += R(20, 72, 80, 30, { r: 8, f: col(0) }) + T(60, 92, '按钮', { a: 'middle', s: 12, f: '#fff', w: 600 });
    s += T(160, 92, '链接文字', { a: 'middle', s: 13, f: col(1), w: 600 }) + P('M128 96H192', { s: col(1), sw: 1.2 });
    s += R(222, 76, 76, 22, { r: 11, f: 'none', s: col(2), sw: 1.6 }) + T(260, 91, '标签', { a: 'middle', s: 12, f: col(2), w: 600 });
    if (!on) [0, 1, 2].forEach((i) => { s += T(60 + i * 100, 124, '#2547c9', { a: 'middle', s: 10.5, c: 'mono', f: C.mute }); });
    if (t > ch && t < ch + 0.16) s += T(160, 150, '品牌色：蓝 → 绿', { a: 'middle', s: 12.5, w: 700, f: C.ink });
    if (t > 0.72) s += on ? pill(14, 182, '改一个令牌，全站一起变', true) : pill(14, 182, '挨个改，漏了一个还是蓝的', false);
    return s;
  } },

  'a11y': { ab: AB, draw(t, on) {
    let s = browser(14, 14, 170, 140, '');
    const els = [[24, 38, 70, 56, on ? '图片：一只橘猫趴在键盘上' : '图片，IMG_2381.png'], [110, 40, 60, 24, on ? '按钮：搜索' : '按钮'], [110, 74, 60, 24, on ? '按钮：购物车，3件' : '按钮']];
    s += R(24, 38, 70, 56, { r: 4, f: C.gr2 }) + Cc(59, 66, 12, { f: '#e7a93a', op: 0.7 }) + box(110, 40, 60, 24, '', { r: 6 }) + Cc(138, 51, 5, { f: 'none', s: C.ink, sw: 1.6 }) + P('M142 55l4 4', { sw: 1.6 }) + box(110, 74, 60, 24, '', { r: 6 }) + P('M128 80h4l3 10h9l2-7h-13', { sw: 1.5 }) + Cc(136, 93, 1.6) + Cc(143, 93, 1.6) + R(24, 108, 146, 7, { r: 3, f: C.gr2 }) + R(24, 122, 110, 7, { r: 3, f: C.gr2 });
    const k = Math.min(2, Math.floor(t / 0.22));
    const [x, y, w, h, say] = els[k];
    s += R(x - 3, y - 3, w + 6, h + 6, { r: 6, f: 'none', s: C.pen, sw: 2 });
    s += T(200, 40, '读屏软件念：', { s: 11.5 }) + box(196, 48, 118, 64, '', { r: 10, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn });
    const words = say.length > 9 ? [say.slice(0, 8), say.slice(8)] : [say];
    words.forEach((wd, i) => { s += T(206, 72 + i * 18, wd, { s: 12, f: on ? C.blue : C.badInk, w: 600 }); });
    if (t > 0.7) s += on ? pill(14, 182, '看不见的人也知道每样东西是什么', true) : pill(14, 182, '看不见的人只听到「按钮、按钮」', false);
    return s;
  } },

  'i18n-l10n': { ab: ['写死中文', '国际化'], draw(t, on) {
    const k = t < 0.3 ? 0 : t < 0.6 ? 1 : 2, langs = ['中文', 'English', '日本語'];
    const btn = on ? ['提交', 'Submit', '送信'][k] : '提交', date = on ? ['2026年12月4日', 'Dec 4, 2026', '2026年12月4日'][k] : '2026年12月4日';
    let s = box(14, 14, 120, 26, '语言：' + langs[k], { r: 13, ts: 12 });
    s += box(60, 56, 200, 90, '', { r: 10 }) + T(76, 82, date, { s: 12.5, f: C.ink }) + R(76, 100, 90, 30, { r: 8, f: C.blue }) + T(121, 120, btn, { a: 'middle', s: 12.5, f: '#fff', w: 600 });
    s += T(180, 120, on ? "t('submit')" : '"提交"', { s: 11.5, c: 'mono', f: on ? C.blue : C.badInk });
    if (!on && k > 0) s += T(196, 30, '切了也没变', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.7) s += on ? pill(14, 180, '文字从词表取，换语言就换', true) : pill(14, 180, '中文写死在代码里，没法换', false);
    return s;
  } },

  'aha-moment': { ab: ['没走到', '走到了'], draw(t, on) {
    const st = [['注册', 20], ['选模板', 84], ['填内容', 148], ['导出成品', 212]];
    let s = st.map(([n, x], i) => box(x, 60, 58, 28, n, { r: 8, ts: 11.5, f: i === 3 ? C.soft : '#fff', s: i === 3 ? C.blue : C.ink, tc: i === 3 ? C.blue : C.ink })).join('');
    for (let i = 0; i < 3; i++) s += arrow(st[i][1] + 58, 74, st[i + 1][1], 74);
    const stop = on ? 3 : 2, u = seg(t, 0.05, on ? 0.55 : 0.4) * stop;
    const x = lerp(49, 49 + 64 * stop, u / stop);
    s += user(x, 44, on ? C.blue : C.ink, 0.9, !on && t > 0.55 ? 0.25 : 1);
    if (!on && t > 0.5) s += T(177, 110, '卡住了，再也没回来', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (on && t > 0.55) { for (let i = 0; i < 6; i++) { const a = i * 1.05; s += P(`M${241 + Math.cos(a) * 18} ${48 + Math.sin(a) * 12}l${Math.cos(a) * 6} ${Math.sin(a) * 4}`, { s: C.bad, sw: 2 }); } s += hand(170, 124, '「原来这么好用」', { s: 15 }); }
    if (t > 0.75) s += on ? pill(14, 182, '第一次做出成品，第二周又来了', true) : pill(14, 182, '没体会到好处就走了', false);
    return s;
  } },
};
