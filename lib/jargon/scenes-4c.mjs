// 第四层 · 测试与排错（17个）
import { C, T, R, P, Cc, dot, box, arrow, pill, server, user, check, cross, bar, cl, seg, lerp, ease } from './kit.mjs';

const AB = ['没有它', '有了它'];
const runs = (x, y, res, t, a = 0.05, step = 0.07) => res.map((ok, i) => (t > a + i * step ? (ok ? check(x + i * 24, y, C.blue) : cross(x + i * 24, y, C.bad)) : '')).join('');

export default {
  'flaky-test': { draw(t) {
    let s = T(14, 22, '代码一行没改，同一个测试跑10次', { s: 12, w: 600, f: C.ink });
    s += runs(24, 56, [1, 1, 0, 1, 1, 1, 0, 1, 1, 0], t);
    if (t > 0.75) s += T(14, 96, '时过时不过：可能依赖了时间、顺序、网络或随机数', { s: 11.5, f: C.badInk });
    if (t > 0.75) s += T(14, 120, '大家开始习惯「再跑一次」，真bug也被忽略', { s: 11.5, f: C.badInk });
    if (t > 0.8) s += pill(14, 182, '先修好它，或者隔离出来', true);
    return s;
  } },

  'regression': { ab: AB, draw(t, on) {
    const v = ['v1.0', 'v1.1', 'v1.2', 'v1.3'];
    let s = T(14, 22, '「导出Excel乱码」这个bug', { s: 12, w: 600, f: C.ink });
    v.forEach((x, i) => { const st = i === 0 ? '有bug' : i === 1 ? '修好了' : i === 2 ? '正常' : on ? '正常' : '又坏了'; const bad = st.includes('bug') || st === '又坏了'; if (t > 0.08 + i * 0.15) s += box(14 + i * 74, 40, 66, 50, `${x}\n${st}`, { r: 8, ts: 11, f: bad ? C.badBg : C.soft, s: bad ? C.badLn : C.bline, tc: bad ? C.badInk : C.blue }); });
    if (on && t > 0.3) s += T(14, 120, 'v1.1修复时加了一个测试，以后每次都跑', { s: 11.5, f: C.blue });
    if (!on && t > 0.6) s += T(14, 120, 'v1.3改别的功能时，悄悄把它改坏了', { s: 11.5, f: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '修一个bug，就留一个测试守着它', true) : pill(14, 182, '修好的问题又回来了', false);
    return s;
  } },

  'snapshot-test': { draw(t) {
    let s = box(14, 30, 130, 90, '', { r: 8 }) + T(24, 48, '上次存的快照', { s: 11, w: 600, f: C.ink }) + R(24, 58, 80, 8, { r: 3, f: C.ink }) + R(24, 74, 110, 6, { r: 3, f: C.gr }) + R(24, 88, 60, 18, { r: 4, f: C.blue });
    s += box(176, 30, 130, 90, '', { r: 8 }) + T(186, 48, '这次的输出', { s: 11, w: 600, f: C.ink }) + R(186, 58, 80, 8, { r: 3, f: C.ink }) + R(186, 74, 110, 6, { r: 3, f: C.gr }) + R(186, 88, 60, 18, { r: 4, f: t > 0.3 ? C.bad : C.blue });
    if (t > 0.4) s += R(182, 84, 68, 26, { r: 6, f: 'none', s: C.pen, sw: 1.6 }) + T(14, 144, '按钮颜色变了：是故意的吗？', { s: 12, f: C.pen, w: 600 });
    if (t > 0.6) s += T(14, 164, '是 → 更新快照；不是 → 修代码', { s: 11.5 });
    return s;
  } },

  'golden-file': { draw(t) {
    let s = box(14, 30, 130, 100, '', { r: 8, f: C.soft, s: C.blue }) + T(24, 48, 'expected.json', { c: 'mono', s: 11, w: 600, f: C.blue }) + T(24, 66, '人工核对过 ✓', { s: 10.5, f: C.blue });
    ['{ "总价": 158,', '  "运费": 0,', '  "折扣": 20 }'].forEach((l, i) => { s += T(24, 86 + i * 14, l, { c: 'mono', s: 10, f: C.ink }); });
    s += box(176, 30, 130, 100, '', { r: 8 }) + T(186, 48, '本次输出', { s: 11, w: 600, f: C.ink });
    ['{ "总价": 158,', '  "运费": 0,', '  "折扣": 20 }'].forEach((l, i) => { if (t > 0.2 + i * 0.1) s += T(186, 86 + i * 14, l, { c: 'mono', s: 10, f: C.ink }); });
    if (t > 0.6) s += check(160, 80) + T(14, 152, '逐字一致：通过', { s: 12, f: C.blue, w: 600 });
    if (t > 0.72) s += pill(14, 182, '复杂输出和「标准答案文件」整体比对', true);
    return s;
  } },

  'property-based-testing': { ab: ['写几个例子', '写一条规律'], draw(t, on) {
    let s = T(14, 22, '测试「排序函数」', { s: 12, w: 600, f: C.ink });
    if (!on) { ['[3,1,2] → [1,2,3]', '[5,4] → [4,5]', '[] → []'].forEach((e, i) => { if (t > 0.1 + i * 0.12) s += T(14, 50 + i * 22, e, { c: 'mono', s: 12, f: C.ink }) + check(200, 46 + i * 22); }); if (t > 0.55) s += T(14, 134, '没想到的输入（重复值、负数）没测到', { s: 11.5, f: C.badInk }); }
    else { s += box(14, 34, 292, 30, '规律：排完后每个数 ≤ 下一个，且元素一个不少', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); const n = Math.floor(seg(t, 0.15, 0.6) * 1000); s += T(14, 92, `机器随机生成了 ${n} 组输入`, { c: 'mono', s: 12, f: C.ink }); if (t > 0.6) s += T(14, 116, '找到反例：[2, -1, 2] → [-1, 2]（丢了一个2）', { c: 'mono', s: 10.5, f: C.badInk, w: 600 }); }
    if (t > 0.74) s += on ? pill(14, 182, '让机器帮你找你没想到的情况', true) : pill(14, 182, '只测了你想得到的情况', false);
    return s;
  } },

  'fuzzing': { draw(t) {
    let s = box(110, 60, 100, 60, '图片解析器', { r: 8, ts: 12 });
    const junk = ['\\x00\\xff…', '%%%%%%', 'ÿØÿ￿', '9'.repeat(12), '\\n\\n\\n'];
    junk.forEach((j, i) => { const a = 0.05 + i * 0.12, u = seg(t, a, a + 0.12); if (u > 0 && u < 1) s += T(lerp(10, 108, u), 40 + i * 22, j, { c: 'mono', s: 10, f: C.ink }); });
    if (t > 0.55) s += box(226, 66, 84, 48, '第3,812次\n崩溃！', { r: 8, ts: 11.5, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.68) s += T(14, 156, '把这个输入存下来，修好后变成一个测试', { s: 11.5, f: C.blue });
    if (t > 0.76) s += pill(14, 182, '喂大量乱七八糟的输入，看它会不会崩', true);
    return s;
  } },

  'test-double': { draw(t) {
    let s = box(14, 70, 90, 40, '下单逻辑', { r: 8, ts: 12 });
    const real = [['真支付接口', '会真扣钱'], ['真短信服务', '会真发短信']];
    real.forEach(([n, d], i) => { const y = 34 + i * 70; s += box(210, y, 96, 40, t > 0.35 ? n.replace('真', '假') : n, { r: 8, ts: 11, f: t > 0.35 ? C.soft : '#fff', s: t > 0.35 ? C.blue : C.ink, tc: t > 0.35 ? C.blue : C.ink, dash: t > 0.35 ? '4 3' : undefined }) + T(258, y + 54, t > 0.35 ? '按你设定的返回' : d, { a: 'middle', s: 10, f: t > 0.35 ? C.blue : C.badInk }) + arrow(106, 90, 206, y + 20); });
    if (t > 0.72) s += pill(14, 182, '测试时用假的依赖替换真的，又快又安全', true);
    return s;
  } },

  'test-pyramid': { draw(t) {
    const L = [['端到端', 3, 60, '慢、贵、少量'], ['集成测试', 12, 130, ''], ['单元测试', 60, 220, '快、便宜、大量']];
    let s = '';
    L.forEach(([n, k, w, d], i) => { if (t < 0.08 + i * 0.15) return; const y = 30 + i * 46; s += R(160 - w / 2, y, w, 40, { r: 4, f: [C.bad, C.bline, C.blue][i], op: 0.9 }) + T(160, y + 25, n, { a: 'middle', s: 12, w: 600, f: i === 1 ? C.ink : '#fff' }); if (d) s += T(i ? 280 : 200, y + 25, d, { s: 10.5 }); });
    if (t > 0.7) s += pill(14, 182, '底下宽、上面尖：大部分问题在底层就被抓住', true);
    return s;
  } },

  'mutation-testing': { draw(t) {
    let s = T(14, 22, '故意把代码改坏，看测试能不能发现', { s: 12, w: 600, f: C.ink });
    const muts = [['>= 改成 >', true], ['+ 改成 -', true], ['删掉 return', true], ['true 改成 false', false]];
    muts.forEach(([m, caught], i) => { if (t < 0.1 + i * 0.13) return; const y = 38 + i * 26; s += T(14, y + 14, m, { c: 'mono', s: 11.5, f: C.ink }) + (caught ? check(180, y + 10) + T(194, y + 14, '测试报错了，好', { s: 11, f: C.blue }) : cross(180, y + 10) + T(194, y + 14, '测试全过：漏网了', { s: 11, f: C.badInk, w: 600 })); });
    if (t > 0.7) s += pill(14, 182, '改坏了测试还过，说明测试没在检查这里', true);
    return s;
  } },

  'code-coverage': { draw(t) {
    let s = T(14, 22, '覆盖率100%，但……', { s: 12, w: 600, f: C.ink });
    const code = ['function 折扣(价) {', '  return 价 * 0.8', '}'];
    code.forEach((l, i) => { s += R(14, 34 + i * 20, 180, 18, { f: t > 0.2 ? C.soft : C.paper }) + T(20, 47 + i * 20, l, { c: 'mono', s: 11, f: C.ink }); });
    if (t > 0.3) s += T(206, 66, '每行都执行到了 ✓', { s: 11.5, f: C.blue });
    if (t > 0.5) s += box(14, 108, 292, 44, '测试只写了：折扣(100) 不报错\n没检查结果是不是80', { r: 8, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.72) s += pill(14, 182, '跑到了 ≠ 测对了', false);
    return s;
  } },

  'invariant': { draw(t) {
    let s = box(14, 24, 292, 30, '不变式：所有账户余额加起来 = 系统总额', { r: 6, ts: 11.5, f: C.soft, s: C.blue, tc: C.blue });
    const ops = ['转账', '退款', '充值', '并发转账'];
    ops.forEach((o, i) => { if (t < 0.1 + i * 0.14) return; const y = 70 + i * 22, bad = i === 3; s += T(14, y + 4, o, { s: 12, f: C.ink }) + (bad ? cross(120, y) + T(134, y + 4, '总额少了¥50：bug!', { s: 11.5, f: C.badInk, w: 600 }) : check(120, y)); });
    if (t > 0.74) s += pill(14, 182, '每次操作后都检查它，一旦不成立立刻报警', true);
    return s;
  } },

  'fail-fast': { ab: ['带病往下跑', '快速失败'], draw(t, on) {
    const steps = ['读配置', '连数据库', '处理订单', '写报表'];
    let s = T(14, 22, '配置里数据库地址写错了', { s: 12, w: 600, f: C.ink });
    steps.forEach((st, i) => { const a = 0.08 + i * 0.13; if (t < a) return; const stop = on && i >= 1; if (on && i > 1) return; s += box(14 + i * 74, 44, 66, 30, st, { r: 6, ts: 11, f: stop ? C.badBg : i >= 1 && !on ? '#fff' : C.soft, s: stop ? C.badLn : C.ink, tc: stop ? C.badInk : C.ink }); });
    if (on && t > 0.3) s += T(14, 104, '启动时就报错：「数据库地址无法连接」', { s: 12, f: C.blue, w: 600 });
    if (!on && t > 0.6) s += T(14, 104, '默默用了空数据，三天后报表全是0才发现', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.74) s += on ? pill(14, 182, '错在哪，就停在哪', true) : pill(14, 182, '离出错的地方越远，越难查', false);
    return s;
  } },

  'git-bisect': { draw(t) {
    const N = 16, badFrom = 11;
    let lo = 0, hi = N - 1;
    const steps = Math.min(4, Math.floor(seg(t, 0.05, 0.7) * 5));
    const tested = [];
    for (let k = 0; k < steps; k++) { const mid = Math.floor((lo + hi) / 2); tested.push(mid); if (mid >= badFrom) hi = mid; else lo = mid + 1; }
    let s = T(14, 22, '16次提交，最新的有bug，最早的没有', { s: 12, w: 600, f: C.ink });
    for (let i = 0; i < N; i++) { const x = 20 + i * 18, inRange = i >= lo && i <= hi, tst = tested.includes(i); s += Cc(x, 70, 6, { f: tst ? (i >= badFrom ? C.bad : C.blue) : inRange ? C.ink : C.gr }); }
    s += T(14, 104, `已测 ${steps} 次，剩下 ${hi - lo + 1} 个候选`, { c: 'mono', s: 12, f: C.ink });
    if (steps >= 4) s += T(20 + badFrom * 18, 54, '就是它', { a: 'middle', s: 11, f: C.pen, w: 700 });
    if (t > 0.76) s += pill(14, 182, '每次排除一半，4次就找到元凶', true);
    return s;
  } },

  'minimal-reproducible-example': { draw(t) {
    const n = Math.round(lerp(2400, 12, ease(seg(t, 0.1, 0.6))));
    let s = T(14, 22, '一点点删代码，每删一次确认bug还在', { s: 12, w: 600, f: C.ink });
    s += R(14, 40, 292 * (n / 2400) + 6, 24, { r: 4, f: n > 100 ? C.gr : C.blue });
    s += T(14, 88, `${n} 行`, { c: 'mono', s: 16, w: 700, f: n > 100 ? C.ink : C.blue });
    if (t > 0.62) s += T(14, 116, '剩下12行还能复现：问题就在这里面', { s: 12, f: C.blue, w: 600 });
    if (t > 0.74) s += pill(14, 182, '别人一看就懂，你自己也常常顺手找到了', true);
    return s;
  } },

  'heisenbug': { ab: ['正常运行', '加了日志调试'], draw(t, on) {
    let s = T(14, 22, '偶发：两个线程同时改一个变量', { s: 12, w: 600, f: C.ink });
    if (!on) s += runs(24, 56, [1, 1, 0, 1, 0, 1, 1, 0], t) + (t > 0.6 ? T(14, 96, '时不时出错', { s: 12, f: C.badInk }) : '');
    else s += runs(24, 56, [1, 1, 1, 1, 1, 1, 1, 1], t) + (t > 0.6 ? T(14, 96, '一加打印，时序变了，bug消失了', { s: 12, f: C.blue }) : '');
    if (t > 0.74) s += pill(14, 182, '一观察就躲起来，多半是并发或时序问题', false);
    return s;
  } },

  'rubber-duck-debugging': { draw(t) {
    let s = user(60, 110) + P('M220 120Q220 96 244 96Q268 96 268 112L280 112Q284 120 270 124Q270 140 244 140Q220 140 220 120Z', { f: '#f2c94c', s: C.ink, sw: 1.2 }) + Cc(254, 108, 2, { f: C.ink });
    const lines = ['先读用户ID…', '再查订单…', '然后算折扣…', '哦，折扣是在查订单之前算的！'];
    lines.forEach((l, i) => { if (t > 0.08 + i * 0.16) s += T(80, 30 + i * 18, l, { s: 11.5, f: i === 3 ? C.blue : C.ink, w: i === 3 ? 600 : 400 }); });
    if (t > 0.76) s += pill(14, 182, '把问题一步步讲出来，讲着讲着就发现了', true);
    return s;
  } },

  'reproducible-build': { ab: AB, draw(t, on) {
    let s = T(14, 22, '同一份源码，在三个地方构建', { s: 12, w: 600, f: C.ink });
    ['你的电脑', 'CI', '同事电脑'].forEach((n, i) => { const y = 44 + i * 36; if (t < 0.1 + i * 0.12) return; const h = on ? 'a3f9c1' : ['a3f9c1', '7b20de', 'c81f44'][i]; s += T(14, y + 14, n, { s: 12, f: C.ink }) + arrow(90, y + 10, 120, y + 10) + box(126, y, 90, 24, h, { r: 5, ts: 11, f: on ? C.soft : i ? C.badBg : '#fff', s: on ? C.bline : i ? C.badLn : C.ink, tc: on ? C.blue : i ? C.badInk : C.ink }); });
    if (t > 0.6) s += on ? T(226, 98, '一模一样', { s: 12, f: C.blue, w: 600 }) : T(226, 98, '各不相同', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.74) s += on ? pill(14, 182, '锁依赖版本、固定时间戳，产物可验证', true) : pill(14, 182, '说不清线上跑的到底是哪份代码', false);
    return s;
  } },
};
