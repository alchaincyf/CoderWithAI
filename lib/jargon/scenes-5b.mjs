// 第五层 · 语言与类型（17个）＋ 逻辑与计算机科学基础（11个）
import { C, T, R, P, Cc, dot, box, arrow, pill, user, check, cross, bar, cl, seg, lerp, ease, typed } from './kit.mjs';

const AB = ['没有它', '有了它'];
const term = (x, y, w, lines, hl = []) => R(x, y, w, 14 + lines.length * 17, { r: 6, f: '#1f2128' }) + lines.map((l, i) => T(x + 10, y + 20 + i * 17, l, { c: 'mono', s: 11, f: hl[i] ?? '#e9e7e0' })).join('');
const Y = '#f0b45a', B = '#9fb4ff', G = '#7fd19b';

export default {
  'type-inference': { draw(t) {
    let s = term(14, 24, 292, [typed(t, 0.05, 0.3, 'const price = 99'), typed(t, 0.3, 0.5, 'const name = "花叔"')]);
    if (t > 0.35) s += T(30, 98, '编译器：price 是 number', { s: 12, f: C.blue });
    if (t > 0.55) s += T(30, 118, '编译器：name 是 string', { s: 12, f: C.blue });
    if (t > 0.7) s += pill(14, 182, '不用你写类型，它也知道，照样帮你查错', true);
    return s;
  } },

  'null-safety': { ab: AB, draw(t, on) {
    let s = term(14, 24, 292, ['user = 找用户(id)  // 可能找不到', 'user.name'], [undefined, on ? Y : undefined]);
    if (t > 0.3) s += on ? T(14, 100, '写代码时就报错：user可能为空，先处理', { s: 12, f: C.blue, w: 600 }) : T(14, 100, '上线后报错：', { s: 12, f: C.badInk, w: 600 }) + T(14, 120, 'Cannot read properties of null', { c: 'mono', s: 11, f: C.badInk, w: 600 }) + T(14, 138, "(reading 'name')", { c: 'mono', s: 11, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '「可能为空」写进类型，编译器逼你处理', true) : pill(14, 182, '空值一直潜伏到线上才炸', false);
    return s;
  } },

  'billion-dollar-mistake': { still: true, draw() {
    let s = T(14, 26, '「我称它为我的十亿美元错误。」', { s: 14, w: 700, f: C.ink }) + T(14, 46, '—— Tony Hoare，1965年发明了空引用', { s: 11 });
    s += box(14, 62, 292, 44, 'null：任何对象都可以「什么都不是」', { r: 8, ts: 12, f: C.badBg, s: C.badLn, tc: C.badInk });
    s += T(14, 132, '之后几十年，无数崩溃、漏洞、宕机都来自空值', { s: 12, f: C.ink });
    s += pill(14, 182, '现代语言用「空安全」把它关进笼子', true);
    return s;
  } },

  'make-illegal-states-unrepresentable': { ab: ['几个布尔值', '状态类型'], draw(t, on) {
    let s = T(14, 22, '表示一个请求的状态', { s: 12, w: 600, f: C.ink });
    if (!on) { s += term(14, 34, 292, ['loading: true', 'error: "超时"', 'data: [...]']); if (t > 0.3) s += T(14, 112, '又在加载、又报错、又有数据？这种组合也写得出来', { s: 11.5, f: C.badInk }); }
    else { ['加载中', '失败（带错误）', '成功（带数据）'].forEach((l, i) => { s += box(14 + i * 100, 40, 92, 40, l, { r: 8, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); }); if (t > 0.3) s += T(14, 112, '只能是三种之一，错误组合根本写不出来', { s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '用类型挡住不可能的情况', true) : pill(14, 182, '8种组合，只有3种是合法的', false);
    return s;
  } },

  'parse-dont-validate': { ab: ['到处校验', '进门就解析'], draw(t, on) {
    let s = box(14, 60, 60, 40, '外部\n数据', { r: 8, ts: 11 });
    if (!on) ['函数A', '函数B', '函数C'].forEach((f, i) => { const x = 110 + i * 70; s += box(x, 60, 60, 40, f, { r: 8, ts: 11 }) + (t > 0.2 + i * 0.12 ? T(x + 30, 124, '再查一遍', { a: 'middle', s: 10.5, f: C.badInk }) : ''); });
    else { s += box(96, 54, 70, 52, '解析成\n「邮箱」类型', { r: 8, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue }); ['A', 'B', 'C'].forEach((f, i) => { s += box(190 + i * 40, 64, 32, 32, f, { r: 6, ts: 11 }); }); if (t > 0.3) s += T(230, 124, '拿到的一定是合法邮箱', { a: 'middle', s: 10.5, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '检查一次，结果写进类型', true) : pill(14, 182, '每个函数都不放心，总有一处漏查', false);
    return s;
  } },

  'sum-type-discriminated-union': { draw(t) {
    let s = T(14, 22, '支付方式 =', { s: 12, w: 600, f: C.ink });
    [['银行卡', '卡号、有效期'], ['支付宝', '账号'], ['现金', '（没有额外数据）']].forEach(([k, d], i) => { if (t < 0.08 + i * 0.15) return; const y = 36 + i * 40; s += box(14, y, 80, 30, k, { r: 6, ts: 12, f: C.soft, s: C.blue, tc: C.blue }) + T(104, y + 20, d, { s: 11.5 }) + (i < 2 ? T(300, y + 46, '或', { a: 'end', s: 11, f: C.mute }) : ''); });
    if (t > 0.7) s += pill(14, 182, '只能是其中一种，每种带自己的数据', true);
    return s;
  } },

  'exhaustiveness-check': { ab: AB, draw(t, on) {
    let s = T(14, 22, '后来新增了一种支付方式：「数字人民币」', { s: 12, w: 600, f: C.ink });
    s += term(14, 34, 292, ['switch (支付方式) {', '  case 银行卡: …', '  case 支付宝: …', '  case 现金:   …', '}']);
    if (t > 0.35) s += on ? T(14, 146, '编译报错：没处理「数字人民币」', { s: 12, f: C.blue, w: 600 }) : T(14, 146, '编译通过，用户选了它：什么都没发生', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '漏掉的情况在写代码时就被发现', true) : pill(14, 182, '新情况悄悄掉进了缝里', false);
    return s;
  } },

  'generics': { ab: AB, draw(t, on) {
    let s = '';
    if (!on) { ['取第一个数字()', '取第一个字符串()', '取第一个用户()'].forEach((f, i) => { s += box(14, 30 + i * 36, 160, 28, f, { r: 6, ts: 11 }); }); if (t > 0.4) s += T(190, 80, '一样的逻辑', { s: 12, f: C.badInk }) + T(190, 98, '写了三遍', { s: 12, f: C.badInk }); }
    else { s += box(14, 50, 160, 40, '取第一个<T>(列表: T[]): T', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); ['数字', '字符串', '用户'].forEach((k, i) => { if (t > 0.2 + i * 0.12) s += T(196, 52 + i * 20, `→ 用于${k}`, { s: 11.5, f: C.blue }); }); }
    if (t > 0.72) s += on ? pill(14, 182, '写一份，适用于各种类型，还保留类型检查', true) : pill(14, 182, '每种类型复制一份', false);
    return s;
  } },

  'duck-typing': { draw(t) {
    let s = T(14, 22, '函数只要求：有 .quack() 方法', { s: 12, w: 600, f: C.ink });
    [['真鸭子', true], ['玩具鸭（会叫）', true], ['机器人（实现了quack）', true], ['石头', false]].forEach(([n, ok], i) => { if (t < 0.08 + i * 0.14) return; const y = 40 + i * 24; s += (ok ? check(24, y + 8) : cross(24, y + 8)) + T(40, y + 12, n, { s: 12, f: ok ? C.ink : C.badInk }); });
    if (t > 0.7) s += pill(14, 182, '不问你是什么，只看你会不会', true);
    return s;
  } },

  'undefined-behavior': { draw(t) {
    let s = term(14, 24, 292, ['int a[3];', 'a[5] = 1;   // 越界写'], [undefined, Y]);
    const out = ['程序正常运行', '某个变量被悄悄改了', '直接崩溃', '只在发布版本出问题'];
    out.forEach((o, i) => { if (t > 0.2 + i * 0.12) s += T(14 + (i % 2) * 150, 100 + Math.floor(i / 2) * 22, '可能：' + o, { s: 11.5, f: C.badInk }); });
    if (t > 0.72) s += pill(14, 182, '标准没规定结果，什么都可能发生', false);
    return s;
  } },

  'garbage-collection': { draw(t) {
    let s = T(14, 22, '内存里的对象', { s: 12, w: 600, f: C.ink }) + box(14, 40, 50, 30, '根', { r: 6, ts: 11 });
    const objs = [[100, 40, true], [180, 40, true], [100, 100, false], [180, 100, false], [260, 70, true]];
    s += arrow(66, 55, 98, 55) + arrow(140, 55, 178, 55) + arrow(220, 55, 258, 80) + arrow(140, 115, 178, 115, { s: C.gr });
    objs.forEach(([x, y, live]) => { const gone = !live && t > 0.5; s += R(x, y, 40, 30, { r: 6, f: live ? C.soft : gone ? 'none' : C.paper, s: live ? C.blue : gone ? C.gr : C.ink, sw: 1.2, dash: gone ? '3 3' : undefined }); });
    if (t > 0.3 && t <= 0.5) s += T(140, 160, '从根找不到的：没人用了', { a: 'middle', s: 11.5 });
    if (t > 0.5) s += T(140, 160, '自动回收掉', { a: 'middle', s: 12, f: C.blue, w: 600 });
    return s;
  } },

  'ownership-borrow-checker': { draw(t) {
    let s = term(14, 24, 292, ['let a = String::from("hi");', 'let b = a;       // 所有权给了b', 'println!("{}", a);'], [undefined, undefined, Y]);
    if (t > 0.35) s += T(14, 112, '编译不过：a已经不再拥有这块内存', { s: 12, f: C.blue, w: 600 });
    if (t > 0.55) s += T(14, 134, '同一时刻只有一个主人，借用也有规矩', { s: 11.5 });
    if (t > 0.7) s += pill(14, 182, '不用垃圾回收，编译期就保证内存安全', true);
    return s;
  } },

  'event-loop': { draw(t) {
    const tasks = ['点击', '定时器', '网络返回', '渲染'];
    let s = Cc(160, 90, 46, { f: 'none', s: C.ink, sw: 1.4 }) + T(160, 94, '单线程', { a: 'middle', s: 11.5, w: 600 });
    const a = t * Math.PI * 4;
    s += Cc(160 + Math.cos(a) * 46, 90 + Math.sin(a) * 46, 6, { f: C.blue });
    s += T(14, 24, '任务队列', { s: 11.5, w: 600, f: C.ink });
    const k = Math.floor(t * 8) % 4;
    tasks.forEach((tk, i) => { s += box(240, 30 + i * 30, 70, 24, tk, { r: 5, ts: 10.5, f: i === k ? C.soft : '#fff', s: i === k ? C.blue : C.ink, tc: i === k ? C.blue : C.ink }); });
    s += T(14, 172, '一次只做一件，做完再从队列取下一件', { s: 11.5 });
    return s;
  } },

  'off-by-one-error': { ab: ['i <= 长度', 'i < 长度'], draw(t, on) {
    let s = T(14, 22, '数组有5格，下标0到4', { s: 12, w: 600, f: C.ink });
    for (let i = 0; i < 6; i++) { const real = i < 5; s += R(20 + i * 46, 40, 40, 36, { r: 4, f: real ? '#fff' : C.paper, s: real ? C.ink : C.gr, sw: 1.2, dash: real ? undefined : '3 3' }) + T(40 + i * 46, 92, String(i), { a: 'middle', c: 'mono', s: 11 }); }
    const n = Math.min(on ? 5 : 6, Math.floor(seg(t, 0.05, 0.6) * 7));
    for (let i = 0; i < n; i++) s += i < 5 ? check(40 + i * 46, 58) : cross(40 + i * 46, 58);
    if (t > 0.65) s += on ? T(14, 130, '正好5次', { s: 12, f: C.blue, w: 600 }) : T(14, 130, '多走了一格：越界读到垃圾，或者崩溃', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.75) s += on ? pill(14, 182, '边界算对了', true) : pill(14, 182, '边界多算了一个', false);
    return s;
  } },

  'integer-overflow': { draw(t) {
    const v = Math.round(lerp(2147483600, 2147483647 + 30, seg(t, 0.1, 0.6)));
    const shown = v > 2147483647 ? v - 4294967296 : v;
    let s = T(14, 22, '32位整数，最大 2,147,483,647', { s: 12, w: 600, f: C.ink });
    s += box(14, 40, 292, 50, '', { r: 8, f: shown < 0 ? C.badBg : '#fff', s: shown < 0 ? C.badLn : C.ink }) + T(160, 72, shown.toLocaleString('en-US'), { a: 'middle', c: 'mono', s: 18, w: 700, f: shown < 0 ? C.badInk : C.ink });
    if (shown < 0) s += T(14, 118, '再加1，翻到了负数', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += pill(14, 182, '播放量、余额、ID：超过上限就出事', false);
    return s;
  } },

  'short-circuit-evaluation': { draw(t) {
    let s = term(14, 24, 292, ['user && user.name'], [B]);
    if (t > 0.2) s += T(14, 80, 'user 为空 →', { s: 12, f: C.ink }) + T(110, 80, '直接停，不会去读 user.name', { s: 12, f: C.blue });
    if (t > 0.45) s += T(14, 104, 'user 存在 →', { s: 12, f: C.ink }) + T(110, 104, '才继续算右边', { s: 12, f: C.ink });
    if (t > 0.65) s += T(14, 136, '坑：右边放了「必须执行」的函数，可能被跳过', { s: 11.5, f: C.badInk });
    if (t > 0.75) s += pill(14, 182, '左边能决定结果，右边就不算了', true);
    return s;
  } },

  // 逻辑与计算机科学基础
  'vacuously-true': { draw(t) {
    let s = T(14, 22, '「购物车里的商品全部有货吗？」', { s: 12, w: 600, f: C.ink });
    s += R(14, 40, 140, 80, { r: 10, f: 'none', s: C.ink, sw: 1.4, dash: '5 4' }) + T(84, 86, '（空）', { a: 'middle', s: 12, f: C.mute });
    if (t > 0.3) s += T(170, 70, 'every(有货) =', { c: 'mono', s: 12 }) + T(170, 92, 'true', { c: 'mono', s: 15, w: 700, f: C.blue });
    if (t > 0.5) s += T(14, 146, '没有商品，所以「全部有货」自动成立 → 允许下单？', { s: 11.5, f: C.badInk });
    if (t > 0.72) s += pill(14, 182, '空集合上的「全部」永远为真，要单独判断空', false);
    return s;
  } },

  'loop-invariant': { draw(t) {
    const arr = [3, 7, 1, 9, 4];
    const i = Math.min(5, Math.floor(seg(t, 0.05, 0.75) * 6));
    let s = T(14, 22, '找最大值：每轮之后，max 都是「已看过的数里最大的」', { s: 11.5, w: 600, f: C.ink });
    arr.forEach((v, k) => { s += box(20 + k * 52, 44, 44, 40, String(v), { r: 6, ts: 15, f: k < i ? C.soft : '#fff', s: k < i ? C.blue : C.ink, tc: k < i ? C.blue : C.ink }); });
    const mx = i ? Math.max(...arr.slice(0, i)) : '—';
    s += T(14, 120, `已看 ${i} 个，max = ${mx}`, { c: 'mono', s: 13, w: 700, f: C.blue });
    if (t > 0.78) s += pill(14, 182, '每一轮都成立，看完全部时就一定对', true);
    return s;
  } },

  'determinism': { ab: ['不确定', '确定'], draw(t, on) {
    let s = T(14, 22, '同一个输入「生成报告」跑三次', { s: 12, w: 600, f: C.ink });
    const outs = on ? ['a3f9', 'a3f9', 'a3f9'] : ['a3f9', '7b21', 'c044'];
    outs.forEach((o, i) => { if (t > 0.1 + i * 0.15) s += T(14, 56 + i * 24, `第${i + 1}次 → ${o}`, { c: 'mono', s: 12.5, f: on ? C.blue : i ? C.badInk : C.ink }); });
    if (t > 0.6) s += T(14, 140, on ? '固定随机种子、排序、时间戳' : '里面用了当前时间、随机数、无序的字典', { s: 11.5, f: on ? C.blue : C.badInk });
    if (t > 0.74) s += on ? pill(14, 182, '结果可复现，出错也好查', true) : pill(14, 182, '每次都不一样，没法比对', false);
    return s;
  } },

  'referential-transparency': { draw(t) {
    let s = term(14, 24, 292, ['total = 价格(3) + 价格(3)']);
    if (t > 0.3) s += arrow(160, 60, 160, 80) + box(60, 84, 200, 30, 'total = 30 + 30', { r: 6, ts: 12, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.5) s += T(14, 140, '把调用直接换成它的结果，程序意思不变', { s: 12, f: C.blue });
    if (t > 0.72) s += pill(14, 182, '可以放心缓存、重排、并行', true);
    return s;
  } },

  'halting-problem': { still: true, draw() {
    let s = box(100, 30, 120, 50, '万能检查器？', { r: 8, ts: 13, f: C.paper, s: C.ink, dash: '5 4' });
    s += T(160, 104, '「输入任何程序，告诉你它会不会停」', { a: 'middle', s: 12 });
    s += T(160, 130, '图灵证明了：不存在', { a: 'middle', s: 14, w: 700, f: C.badInk });
    s += pill(14, 182, '工具只能尽量发现死循环，没法保证全找到', false);
    return s;
  } },

  'np-hard': { draw(t) {
    const pts = [[40, 60], [120, 40], [200, 70], [270, 50], [240, 130], [150, 150], [60, 130]];
    let s = T(14, 22, '快递员要走遍所有点，最短路线？', { s: 12, w: 600, f: C.ink });
    pts.forEach(([x, y]) => { s += Cc(x, y, 5, { f: C.ink }); });
    const ord = [0, 1, 2, 3, 4, 5, 6, 0]; let d = '';
    ord.forEach((k, i) => { d += (i ? 'L' : 'M') + pts[k][0] + ' ' + pts[k][1]; });
    if (t > 0.2) s += P(d, { s: C.blue, sw: 1.4, dash: '4 3' });
    s += T(14, 176, `7个点任意顺序：5040种；20个点：${t > 0.5 ? '2.4×10¹⁸种' : '…'}`, { s: 11.5, f: t > 0.5 ? C.badInk : C.ink });
    return s;
  } },

  'hash-collision': { draw(t) {
    let s = box(14, 40, 90, 30, '"Aa"', { r: 6, ts: 12, c: 'mono' }) + box(14, 100, 90, 30, '"BB"', { r: 6, ts: 12 });
    s += arrow(106, 55, 176, 80) + arrow(106, 115, 176, 90);
    if (t > 0.3) s += box(180, 66, 110, 36, 'hashCode = 2112', { r: 6, ts: 11.5, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.5) s += T(14, 160, '不同的输入，撞到同一个哈希值（Java实例）', { s: 11.5, f: C.ink });
    if (t > 0.72) s += pill(14, 182, '碰撞一定存在，程序要能处理它', false);
    return s;
  } },

  'tail-recursion': { ab: ['普通递归', '尾递归'], draw(t, on) {
    const n = Math.min(6, Math.floor(seg(t, 0.05, 0.6) * 7));
    let s = T(14, 22, on ? '递归是最后一步：可以复用同一个栈帧' : '每层都要等下一层返回：栈一直往上堆', { s: 11.5, w: 600, f: C.ink });
    if (!on) for (let i = 0; i < n; i++) s += R(100, 150 - i * 20, 120, 18, { r: 3, f: i > 4 ? C.bad : C.soft, s: C.bline, sw: 1 }) + T(160, 163 - i * 20, `第${i + 1}层`, { a: 'middle', s: 10 });
    else s += R(100, 130, 120, 18, { r: 3, f: C.soft, s: C.blue, sw: 1 }) + T(160, 143, `第${Math.max(1, n)}层（同一个位置）`, { a: 'middle', s: 10, f: C.blue });
    if (!on && n > 5) s += T(230, 50, '栈溢出', { s: 13, w: 700, f: C.badInk });
    return s;
  } },

  'bit-rot': { draw(t) {
    const yrs = ['2022', '2023', '2024', '2025', '2026'];
    let s = T(14, 22, '一行代码都没改的老项目', { s: 12, w: 600, f: C.ink });
    yrs.forEach((y, i) => { if (t < 0.06 + i * 0.13) return; const ok = i < 2; s += box(14 + i * 60, 44, 52, 50, y, { r: 6, ts: 11.5, f: ok ? C.soft : C.badBg, s: ok ? C.bline : C.badLn, tc: ok ? C.blue : C.badInk }); });
    const why = ['Node版本升级', '依赖下架', '证书过期'];
    why.forEach((w, i) => { if (t > 0.45 + i * 0.1) s += T(14, 120 + i * 18, '· ' + w, { s: 11.5, f: C.badInk }); });
    if (t > 0.76) s += pill(14, 182, '代码没坏，世界变了', false);
    return s;
  } },

  'goodharts-law': { draw(t) {
    let s = T(14, 22, '目标：代码行数越多越好', { s: 12, w: 600, f: C.ink });
    const k = seg(t, 0.1, 0.7);
    s += T(14, 50, '行数', { s: 11 }) + bar(60, 42, 240, 10, 0.2 + k * 0.8, C.blue) + T(14, 76, '质量', { s: 11 }) + bar(60, 68, 240, 10, 0.7 - k * 0.5, C.bad);
    if (t > 0.5) s += T(14, 110, '大家开始写啰嗦的代码、复制粘贴', { s: 12, f: C.badInk });
    if (t > 0.72) s += pill(14, 182, '指标一变成目标，人就开始钻空子', false);
    return s;
  } },

  'brooks-law': { draw(t) {
    let s = T(14, 22, '项目延期了，再加4个人', { s: 12, w: 600, f: C.ink });
    const n = t > 0.3 ? 8 : 4;
    const pts = Array.from({ length: n }, (_, i) => { const a = i / n * Math.PI * 2; return [100 + Math.cos(a) * 50, 96 + Math.sin(a) * 50]; });
    pts.forEach(([x, y], i) => { pts.forEach(([x2, y2], j) => { if (j > i) s += P(`M${x} ${y}L${x2} ${y2}`, { s: C.gr, sw: 0.8 }); }); });
    pts.forEach(([x, y], i) => { s += Cc(x, y, 6, { f: i >= 4 ? C.bad : C.blue }); });
    s += T(180, 80, `沟通线：${n * (n - 1) / 2} 条`, { c: 'mono', s: 13, w: 700, f: n > 4 ? C.badInk : C.ink });
    if (t > 0.45) s += T(180, 104, '新人还要老人带', { s: 11.5, f: C.badInk });
    if (t > 0.72) s += pill(14, 182, '往延期的项目加人，只会更延期', false);
    return s;
  } },
};
