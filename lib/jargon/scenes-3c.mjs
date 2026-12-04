// 第三层 · 并发与分布式（27个）
import { C, T, R, P, Cc, dot, box, arrow, pill, fly, server, db, user, check, cross, bar, lock, clock, cl, seg, lerp, ease } from './kit.mjs';

const AB = ['没有它', '有了它'];
const pkt = (t, a, b, x1, y1, x2, y2, f = C.ink, lab) => { if (t < a || t > b) return ''; const u = ease(seg(t, a, b)), x = lerp(x1, x2, u), y = lerp(y1, y2, u); return dot(x, y, 5, f) + (lab ? T(x, y - 9, lab, { a: 'middle', s: 10, c: 'mono', f }) : ''); };
const node = (x, y, label, o = {}) => Cc(x, y, o.r ?? 18, { f: o.f ?? '#fff', s: o.s ?? C.ink, sw: 1.4 }) + T(x, y + 4, label, { a: 'middle', s: o.ts ?? 11, w: 600, f: o.tc ?? C.ink });
const lane = (y, label) => T(14, y + 4, label, { s: 11, w: 600, f: C.ink }) + P(`M70 ${y}H306`, { s: C.gr, sw: 1.2 });

export default {
  'race-condition': { ab: AB, draw(t, on) {
    let s = box(120, 20, 80, 44, '', { r: 8 }) + T(160, 38, '库存', { a: 'middle', s: 11 });
    const stock = on ? (t > 0.55 ? 0 : 1) : (t > 0.5 ? 0 : 1);
    s += T(160, 58, String(stock), { a: 'middle', c: 'mono', s: 15, w: 700, f: C.ink });
    s += lane(96, '小王') + lane(136, '小李');
    const A = [[0.1, '读到1', 74], [0.3, '下单', 130], [0.45, '写0', 186]], B = on ? [[0.5, '读到0', 196], [0.62, '卖完了', 252]] : [[0.15, '读到1', 90], [0.35, '下单', 146], [0.5, '写0', 202]];
    A.forEach(([a, l, x]) => { if (t > a) s += box(x, 86, 50, 20, l, { r: 5, ts: 10, f: C.soft, s: C.bline, tc: C.blue }); });
    B.forEach(([a, l, x]) => { if (t > a) s += box(x, 126, 50, 20, l, { r: 5, ts: 10, f: on && l === '卖完了' ? C.paper : '#fff' }); });
    if (on && t > 0.1 && t < 0.5) s += lock(220, 42);
    if (t > 0.72) s += on ? pill(14, 182, '一个改完另一个才能读', true) : pill(14, 182, '只剩1件，卖出去2单', false);
    return s;
  } },

  'atomicity': { ab: AB, draw(t, on) {
    let s = T(14, 22, 'count = count + 1，其实是三步', { s: 12, w: 600, f: C.ink });
    const steps = ['读', '加1', '写回'];
    if (!on) { [0, 1].forEach((k) => { steps.forEach((st, i) => { const a = 0.08 + i * 0.16 + k * 0.06; if (t > a) s += box(14 + i * 76 + k * 24, 40 + k * 40, 60, 26, `${String.fromCharCode(65 + k)}:${st}`, { r: 6, ts: 11, f: k ? '#fff' : C.paper }); }); }); if (t > 0.6) s += T(14, 140, '两个线程各加1，结果只多了1', { s: 12, f: C.badInk, w: 600 }); }
    else { [0, 1].forEach((k) => { const a = 0.1 + k * 0.3; if (t > a) s += box(14 + k * 150, 50 + k * 30, 140, 26, `${String.fromCharCode(65 + k)}：读＋加1＋写回`, { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); }); if (t > 0.6) s += T(14, 140, '三步打包成一步，中间插不进来：+2', { s: 12, f: C.blue, w: 600 }); }
    if (t > 0.72) s += on ? pill(14, 182, '不可分割，要么做完要么没做', true) : pill(14, 182, '中间被插队，加丢了一次', false);
    return s;
  } },

  'mutex': { ab: AB, draw(t, on) {
    let s = box(120, 50, 80, 70, '共享的\n打印机', { r: 10, ts: 12 });
    const users = [[30, 60], [30, 110], [290, 60], [290, 110]];
    users.forEach(([x, y], i) => { const turn = on ? Math.min(3, Math.floor(seg(t, 0.05, 0.85) * 4)) === i : t > 0.1 + i * 0.03; s += Cc(x, y, 8, { f: turn ? C.blue : C.gr }); if (turn) s += P(`M${x + (x < 160 ? 10 : -10)} ${y}L${x < 160 ? 118 : 202} 85`, { s: on ? C.blue : C.bad, sw: 1.4 }); });
    if (on) s += lock(160, 42, C.blue) + T(160, 30, '一次只给一个人', { a: 'middle', s: 11, f: C.blue });
    else if (t > 0.2) s += T(160, 144, '四份文件的页码混在一起', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '拿到锁的才能用，用完交出去', true) : pill(14, 182, '大家同时用，输出乱成一团', false);
    return s;
  } },

  'deadlock-freedom': { ab: AB, draw(t, on) {
    let s = box(40, 40, 70, 40, '锁A', { r: 8, ts: 12 }) + box(210, 40, 70, 40, '锁B', { r: 8, ts: 12 });
    s += node(75, 130, '线程1') + node(245, 130, '线程2');
    if (!on) { if (t > 0.1) s += arrow(75, 112, 75, 82, { s: C.blue }); if (t > 0.15) s += arrow(245, 112, 245, 82, { s: C.blue }); if (t > 0.3) s += arrow(90, 114, 210, 76, { s: C.bad, dash: '4 3' }) + arrow(230, 114, 110, 76, { s: C.bad, dash: '4 3' }); if (t > 0.45) s += T(160, 108, '互相等，永远等', { a: 'middle', s: 12, f: C.badInk, w: 700 }); }
    else { s += T(160, 26, '规定：一律先拿A再拿B', { a: 'middle', s: 11.5, f: C.blue, w: 600 }); if (t > 0.1) s += arrow(75, 112, 75, 82, { s: C.blue }); if (t > 0.25) s += arrow(90, 114, 210, 76, { s: C.blue }); if (t > 0.3) s += T(245, 164, '等A，不先拿B', { a: 'middle', s: 11 }); if (t > 0.6) s += T(75, 164, '用完都放了', { a: 'middle', s: 11, f: C.blue }); }
    if (t > 0.74) s += on ? pill(14, 182, '按固定顺序拿锁，不会卡死', true) : pill(14, 182, '各拿一把等对方那把，卡死', false);
    return s;
  } },

  'livelock': { ab: AB, draw(t, on) {
    let s = T(14, 22, '走廊里两个人迎面相遇', { s: 12, w: 600, f: C.ink }) + R(14, 60, 292, 70, { r: 6, f: C.paper });
    const k = Math.floor(t * 10) % 2;
    if (!on) { const y1 = 80 + k * 30, y2 = 80 + k * 30; s += user(130, y1 + 8, C.ink) + user(190, y2 + 8, C.blue); s += T(160, 152, '同时让左、同时让右……一直在动，谁都过不去', { a: 'middle', s: 11, f: C.badInk }); }
    else { const u = seg(t, 0.3, 0.9); s += user(lerp(130, 290, t > 0.3 ? u : 0), 88, C.ink) + user(lerp(190, 30, t > 0.3 ? u : 0), t > 0.2 ? 118 : 88, C.blue); s += T(160, 152, '让之前随机等一下，错开了', { a: 'middle', s: 11, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '加随机等待，打破同步', true) : pill(14, 182, '都很忙，但没进展', false);
    return s;
  } },

  'starvation': { ab: AB, draw(t, on) {
    let s = box(230, 60, 76, 50, 'CPU', { r: 8, ts: 12 });
    const hi = [0.05, 0.15, 0.25, 0.35, 0.45, 0.55, 0.65, 0.75];
    hi.forEach((a, i) => { if (on && i === 4) return; s += pkt(t, a, a + 0.1, 20, 50, 228, 80, C.blue); });
    s += T(20, 40, '高优先级任务不断来', { s: 11, f: C.blue });
    s += Cc(30, 140, 7, { f: C.mute }) + T(44, 144, '低优先级任务', { s: 11 });
    if (on) { s += pkt(t, 0.45, 0.55, 30, 140, 228, 90, C.ink, '等久了提级'); if (t > 0.56) s += T(160, 170, '也轮到了', { s: 11.5, f: C.blue, w: 600 }); }
    else if (t > 0.4) s += T(140, 144, `已经等了${Math.round(t * 30)}秒`, { s: 11.5, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '等得越久优先级越高', true) : pill(14, 182, '永远轮不到它', false);
    return s;
  } },

  'liveness': { draw(t) {
    let s = T(14, 22, '活性：好事「最终会发生」', { s: 12, w: 600, f: C.ink }) + R(14, 40, 292, 60, { r: 8, f: C.paper });
    const steps = ['提交', '排队', '处理', '完成'];
    steps.forEach((st, i) => { const on = t > 0.1 + i * 0.18; s += box(24 + i * 72, 54, 60, 32, st, { r: 6, ts: 11.5, f: on ? C.soft : '#fff', s: on ? C.blue : C.gr, tc: on ? C.blue : C.mute }); });
    s += T(14, 128, '不保证多快，保证不会卡住永远不来', { s: 11.5 });
    if (t > 0.7) s += pill(14, 182, '死锁、饿死都违反活性', true);
    return s;
  } },

  'safety': { draw(t) {
    let s = T(14, 22, '安全性：坏事「永远不会发生」', { s: 12, w: 600, f: C.ink });
    const rules = ['余额永远不为负', '同一座位不卖两次', '两个主节点不会同时写'];
    rules.forEach((r, i) => { if (t > 0.1 + i * 0.15) s += check(24, 54 + i * 30) + T(38, 58 + i * 30, r, { s: 12, f: C.ink }); });
    s += T(14, 150, '只要有一次违反，就是bug', { s: 11.5, f: C.badInk });
    if (t > 0.7) s += pill(14, 182, '安全＝别出错，活性＝别卡住', true);
    return s;
  } },

  'linearizability': { ab: ['不保证', '线性一致'], draw(t, on) {
    let s = lane(50, '小王写') + lane(100, '小李读') + lane(150, '小张读');
    const w = 0.2;
    if (t > w) s += box(70 + w * 236, 40, 70, 20, 'x = 新', { r: 5, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.45) s += box(70 + 0.45 * 236, 90, 70, 20, '读到 新', { r: 5, ts: 10.5 });
    if (t > 0.6) s += box(70 + 0.6 * 236, 140, 74, 20, on ? '读到 新' : '读到 旧', { r: 5, ts: 10.5, f: on ? '#fff' : C.badBg, s: on ? C.ink : C.badLn, tc: on ? C.ink : C.badInk });
    if (!on && t > 0.65) s += T(160, 172, '小李都看到新的了，后来的小张反而看到旧的', { a: 'middle', s: 10.5, f: C.badInk });
    if (on && t > 0.65) s += pill(14, 182, '像只有一份数据，写完后谁读都是新的', true);
    return s;
  } },

  'serializability': { draw(t) {
    let s = T(14, 22, '并发跑的事务，结果要等同于「某个顺序一个个跑」', { s: 11.5, w: 600, f: C.ink });
    s += lane(60, '事务1') + lane(96, '事务2');
    [[0.1, 60], [0.25, 96], [0.35, 60], [0.5, 96]].forEach(([a, y], i) => { if (t > a) s += R(70 + a * 236, y - 8, 40, 16, { r: 4, f: i % 2 ? C.bline : C.blue }); });
    if (t > 0.6) s += arrow(160, 112, 160, 132) + box(70, 136, 180, 24, '等同于：先1后2', { r: 6, ts: 11.5, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.72) s += pill(14, 182, '最强的隔离级别', true);
    return s;
  } },

  'eventual-consistency': { draw(t) {
    let s = T(14, 22, '点赞数，三个机房', { s: 12, w: 600, f: C.ink });
    const at = [0.1, 0.4, 0.65];
    ['北京', '上海', '深圳'].forEach((n, i) => { const v = t > at[i] ? 101 : 100; s += box(14 + i * 100, 40, 90, 60, '', { r: 8, f: v === 101 ? C.soft : '#fff', s: v === 101 ? C.bline : C.ink }) + T(59 + i * 100, 60, n, { a: 'middle', s: 11 }) + T(59 + i * 100, 86, String(v), { a: 'middle', c: 'mono', s: 15, w: 700, f: v === 101 ? C.blue : C.ink }); });
    if (t > 0.1 && t < 0.65) s += T(14, 130, '有一会儿各地看到的数字不一样', { s: 12, f: C.badInk });
    if (t > 0.65) s += T(14, 130, '过一会儿，全都一样了', { s: 12, f: C.blue, w: 600 });
    if (t > 0.72) s += pill(14, 182, '不保证马上一致，保证最终一致', true);
    return s;
  } },

  'cap-theorem': { ab: ['选一致', '选可用'], draw(t, on) {
    const cut = 0.25;
    let s = server(30, 50, '节点A', { w: 80 }) + server(210, 50, '节点B', { w: 80 });
    s += P('M110 78H210', { s: t > cut ? C.bad : C.ink, sw: 1.4, dash: t > cut ? '4 4' : undefined });
    if (t > cut) s += cross(160, 78) + T(160, 66, '网络断了', { a: 'middle', s: 11, f: C.badInk, w: 600 });
    s += user(250, 150) + T(250, 172, '用户找B', { a: 'middle', s: 10.5 });
    if (t > 0.45) s += on ? box(130, 120, 100, 34, '先返回旧数据', { r: 6, ts: 11, f: C.soft, s: C.bline, tc: C.blue }) : box(130, 120, 100, 34, '拒绝：同步不了', { r: 6, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.65) s += T(14, 26, on ? '保住可用，暂时不一致' : '保住一致，暂时不可用', { s: 12, w: 600, f: on ? C.blue : C.ink });
    return s;
  } },

  'consensus': { draw(t) {
    const N = [[160, 40], [250, 80], [220, 150], [100, 150], [70, 80]];
    let s = '';
    const yes = Math.min(5, Math.floor(seg(t, 0.15, 0.6) * 6));
    N.forEach(([x, y], i) => { if (i) s += P(`M160 40L${x} ${y}`, { s: C.gr, sw: 1 }); });
    N.forEach(([x, y], i) => { s += node(x, y, i === 0 ? '提议' : i <= yes - 1 || (i && i < yes) ? '同意' : '?', { f: i < yes ? C.soft : '#fff', s: i < yes ? C.blue : C.ink, tc: i < yes ? C.blue : C.ink, ts: 10 }); });
    s += T(300, 26, `同意 ${yes}/5`, { a: 'end', c: 'mono', s: 12, w: 700, f: yes >= 3 ? C.blue : C.ink });
    if (yes >= 3) s += T(300, 44, '过半，定了', { a: 'end', s: 11.5, f: C.blue, w: 600 });
    if (t > 0.7) s += pill(14, 182, '多台机器对一个值达成一致，挂一两台也行', true);
    return s;
  } },

  'split-brain': { ab: AB, draw(t, on) {
    const cut = 0.2;
    let s = server(20, 50, '机房1', { w: 80 }) + server(220, 50, '机房2', { w: 80 });
    s += P('M100 78H220', { s: t > cut ? C.bad : C.ink, sw: 1.4, dash: t > cut ? '4 4' : undefined });
    s += T(60, 40, '主', { a: 'middle', s: 12, w: 700, f: C.blue });
    if (t > cut) s += cross(160, 78);
    if (t > 0.4) s += on ? T(260, 40, '少数派，不当主', { a: 'middle', s: 11, f: C.blue }) : T(260, 40, '我也是主！', { a: 'middle', s: 12, w: 700, f: C.badInk });
    if (!on && t > 0.55) s += T(160, 140, '两边各自接受写入，数据分叉', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (on && t > 0.55) s += T(160, 140, '只有拿到过半票数的一边能当主', { a: 'middle', s: 12, f: C.blue });
    if (t > 0.74) s += on ? pill(14, 182, '同一时刻只有一个主', true) : pill(14, 182, '网络一断，出现两个主', false);
    return s;
  } },

  'quorum': { draw(t) {
    let s = T(14, 22, '5个副本：写3个算成功，读3个取最新', { s: 12, w: 600, f: C.ink });
    for (let i = 0; i < 5; i++) { const x = 30 + i * 58, w = i < 3 && t > 0.15 + i * 0.05, r = i >= 2 && t > 0.5 + (i - 2) * 0.05; s += db(x, 44, '', { w: 44, h: 46, s: w ? C.blue : C.ink, f: w ? C.soft : '#fff' }); if (w) s += T(x + 22, 106, 'v2', { a: 'middle', c: 'mono', s: 11, f: C.blue, w: 700 }); else s += T(x + 22, 106, 'v1', { a: 'middle', c: 'mono', s: 11 }); if (r) s += R(x - 4, 40, 52, 76, { r: 8, f: 'none', s: C.pen, sw: 1.4, dash: '3 3' }); }
    if (t > 0.6) s += T(14, 140, '写的3个和读的3个至少重叠1个，按版本号挑出v2', { s: 11.5, f: C.blue });
    if (t > 0.72) s += pill(14, 182, 'W＋R > N：读的里面必有一个是新的', true);
    return s;
  } },

  'leader-election': { draw(t) {
    const N = [[160, 50], [250, 100], [70, 100], [120, 160], [200, 160]];
    const dead = t > 0.15, elected = t > 0.6;
    let s = '';
    N.forEach(([x, y], i) => { const isOld = i === 0, isNew = i === 1; s += node(x, y, isOld ? (dead ? '挂了' : '主') : isNew && elected ? '新主' : '从', { f: isOld && dead ? C.badBg : isNew && elected ? C.soft : '#fff', s: isOld && dead ? C.badLn : isNew && elected ? C.blue : C.ink, tc: isOld && dead ? C.badInk : isNew && elected ? C.blue : C.ink, ts: 10 }); });
    if (dead && !elected) { [2, 3, 4].forEach((i) => { s += pkt(t, 0.3 + i * 0.03, 0.5 + i * 0.03, N[i][0], N[i][1], 250, 100, C.blue); }); s += T(14, 26, '主挂了，剩下的投票选新主…', { s: 12, f: C.ink }); }
    if (elected) s += T(14, 26, '拿到过半票数（5台里的3票），当选', { s: 12, f: C.blue, w: 600 });
    return s;
  } },

  'heartbeat': { ab: AB, draw(t, on) {
    let s = server(30, 60, '工作节点', { w: 80, s: t > 0.5 ? C.bad : C.ink, led: t > 0.5 ? C.bad : C.ok }) + box(220, 60, 86, 56, '监控', { r: 8, ts: 12 });
    if (t > 0.5) s += T(70, 140, '挂了', { a: 'middle', s: 12, f: C.badInk, w: 700 });
    if (on) { [0.05, 0.2, 0.35].forEach((a) => { s += pkt(t, a, a + 0.1, 112, 88, 218, 88, C.blue, '♥'); }); if (t > 0.65) s += T(263, 140, '3秒没心跳', { a: 'middle', s: 11.5, f: C.blue }) + T(263, 156, '→ 转移任务', { a: 'middle', s: 11.5, f: C.blue, w: 600 }); }
    else if (t > 0.6) s += T(263, 140, '还以为它活着', { a: 'middle', s: 11.5, f: C.badInk });
    if (t > 0.76) s += on ? pill(14, 182, '定时报平安，没声音就当它挂了', true) : pill(14, 182, '挂了半天没人知道', false);
    return s;
  } },

  'clock-skew': { ab: AB, draw(t, on) {
    let s = clock(70, 70, 30, 0.3) + T(70, 120, '服务器A 10:00:05', { a: 'middle', c: 'mono', s: 10.5 }) + clock(250, 70, 30, 0.26) + T(250, 120, '服务器B 10:00:02', { a: 'middle', c: 'mono', s: 10.5 });
    s += T(160, 26, 'B比A慢3秒', { a: 'middle', s: 12, f: C.badInk, w: 600 });
    if (t > 0.3) s += T(14, 148, on ? '按版本号/逻辑时钟判断先后' : 'A先改（10:00:05），B后改（10:00:02）', { s: 11.5, f: on ? C.blue : C.ink });
    if (!on && t > 0.5) s += T(14, 166, '按时间戳：B的修改被当成旧的，丢了', { s: 11.5, f: C.badInk, w: 600 });
    if (on && t > 0.5) s += T(14, 166, '不靠机器的钟，后改的不会丢', { s: 11.5, f: C.blue, w: 600 });
    return s;
  } },

  'logical-clock': { draw(t) {
    let s = lane(50, '节点A') + lane(120, '节点B');
    const ev = [[0.1, 50, 1], [0.25, 50, 2], [0.45, 120, 3], [0.6, 120, 4], [0.75, 50, 5]];
    ev.forEach(([a, y, n]) => { if (t > a) s += Cc(70 + a * 236, y, 10, { f: C.soft, s: C.blue, sw: 1.4 }) + T(70 + a * 236, y + 4, String(n), { a: 'middle', c: 'mono', s: 11, w: 700, f: C.blue }); });
    if (t > 0.35) s += arrow(70 + 0.25 * 236, 60, 70 + 0.45 * 236, 110, { s: C.bline });
    if (t > 0.7) s += arrow(70 + 0.6 * 236, 110, 70 + 0.75 * 236, 60, { s: C.bline });
    s += T(14, 160, '不看钟表，只数「事件序号」，收到消息就取较大值+1', { s: 11 });
    if (t > 0.8) s += pill(14, 182, '因果先后排得清清楚楚', true);
    return s;
  } },

  'happens-before': { draw(t) {
    let s = lane(50, '线程A') + lane(120, '线程B');
    if (t > 0.1) s += box(80, 40, 80, 20, '写 data=42', { r: 5, ts: 10.5 });
    if (t > 0.25) s += box(170, 40, 70, 20, '解锁', { r: 5, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.4) s += arrow(205, 60, 205, 108, { s: C.blue }) + T(212, 88, '先于', { s: 11, f: C.blue, w: 600 });
    if (t > 0.45) s += box(170, 110, 70, 20, '加锁', { r: 5, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue });
    if (t > 0.6) s += box(246, 110, 60, 20, '读到42', { r: 5, ts: 10.5 });
    if (t > 0.72) s += pill(14, 168, 'A的写一定被B看到，有保证', true);
    return s;
  } },

  'crdt': { ab: AB, draw(t, on) {
    let s = T(14, 22, '两台手机离线编辑同一份购物清单', { s: 12, w: 600, f: C.ink });
    s += box(14, 36, 130, 70, '', { r: 8 }) + T(24, 54, '手机1：加「牛奶」', { s: 11, f: C.ink }) + box(176, 36, 130, 70, '', { r: 8 }) + T(186, 54, '手机2：加「鸡蛋」', { s: 11, f: C.ink });
    if (t > 0.45) s += arrow(80, 108, 150, 124) + arrow(240, 108, 170, 124) + box(90, 126, 140, 34, '', { r: 8, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn }) + T(160, 148, on ? '牛奶＋鸡蛋' : '只剩鸡蛋', { a: 'middle', s: 12.5, w: 700, f: on ? C.blue : C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '怎么合并都得到同一个结果', true) : pill(14, 182, '后同步的覆盖了先同步的', false);
    return s;
  } },

  'two-phase-commit': { draw(t) {
    let s = box(214, 20, 80, 34, '协调者', { r: 8, ts: 12 });
    ['订单库', '库存库', '积分库'].forEach((n, i) => { const x = 20 + i * 104; s += db(x + 12, 100, n, { w: 70, h: 54 }); s += pkt(t, 0.08, 0.22, 254, 56, x + 47, 98, C.ink, i === 1 ? '准备好了吗' : '') + pkt(t, 0.28, 0.4, x + 47, 98, 254, 56, C.blue, i === 1 ? '好了' : '') + pkt(t, 0.5, 0.64, 254, 56, x + 47, 98, C.blue, i === 1 ? '提交' : ''); if (t > 0.66) s += check(x + 47, 168); });
    s += T(14, 30, t < 0.45 ? '阶段1：问' : '阶段2：都同意才提交', { s: 11.5, w: 600, f: C.blue });
    return s;
  } },

  'saga': { ab: ['全部成功', '中途失败'], draw(t, on) {
    const steps = ['扣库存', '扣款', '订酒店'];
    let s = T(14, 22, '一串步骤，每步都有对应的「撤销」', { s: 12, w: 600, f: C.ink });
    steps.forEach((st, i) => { const a = 0.08 + i * 0.14, fail = on && i === 2; if (t > a) s += box(14 + i * 100, 44, 88, 30, fail ? st + ' ✗' : st + ' ✓', { r: 6, ts: 11.5, f: fail ? C.badBg : C.soft, s: fail ? C.badLn : C.bline, tc: fail ? C.badInk : C.blue }); });
    if (on) { [[1, '退款', 0.55], [0, '加回库存', 0.68]].forEach(([i, l, a]) => { if (t > a) s += box(14 + i * 100, 100, 88, 30, l, { r: 6, ts: 11.5, f: C.paper }) + arrow(58 + i * 100, 76, 58 + i * 100, 98, { s: C.mute }); }); if (t > 0.78) s += pill(14, 182, '失败了就倒着一步步撤销', true); }
    else if (t > 0.6) s += pill(14, 182, '每步各自提交，不用锁住所有库', true);
    return s;
  } },

  'fencing-token': { ab: AB, draw(t, on) {
    let s = db(230, 60, '存储', { w: 76, h: 70 });
    s += box(14, 30, 120, 34, '旧主（卡顿了）', { r: 6, ts: 11 }) + box(14, 110, 120, 34, '新主', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue });
    if (on) s += T(74, 80, '令牌 33', { a: 'middle', c: 'mono', s: 11 }) + T(74, 160, '令牌 34', { a: 'middle', c: 'mono', s: 11, f: C.blue });
    s += pkt(t, 0.15, 0.3, 134, 127, 228, 100, C.blue, on ? '34' : '');
    s += pkt(t, 0.45, 0.6, 134, 47, 228, 80, C.ink, on ? '33' : '');
    if (t > 0.6) s += on ? T(268, 152, '33<34，拒绝', { a: 'middle', s: 11.5, f: C.blue, w: 700 }) : T(268, 152, '被旧主覆盖了', { a: 'middle', s: 11.5, f: C.badInk, w: 700 });
    if (t > 0.74) s += on ? pill(14, 182, '每次换主令牌+1，旧令牌写不进来', true) : pill(14, 182, '旧主醒过来，把新数据覆盖了', false);
    return s;
  } },

  'byzantine-fault': { draw(t) {
    const N = [[160, 54], [70, 106], [250, 106], [160, 150]];
    let s = N.map(([x, y]) => P(`M${x} ${y}L160 104`, { s: C.gr, sw: 1 })).join('');
    N.forEach(([x, y], i) => { const liar = i === 2; s += node(x, y, liar ? '叛徒' : '节点', { f: liar ? C.badBg : '#fff', s: liar ? C.badLn : C.ink, tc: liar ? C.badInk : C.ink, ts: 10 }); });
    if (t > 0.2) s += T(306, 80, '对A说「进攻」', { a: 'end', s: 10.5, f: C.badInk }) + T(306, 142, '对B说「撤退」', { a: 'end', s: 10.5, f: C.badInk });
    s += T(14, 22, '不只是宕机，还会说谎、两头说不一样', { s: 11.5, f: C.ink, w: 600 });
    if (t > 0.6) s += pill(14, 184, '容忍f个叛徒，至少要3f+1个节点', true);
    return s;
  } },

  'head-of-line-blocking': { ab: AB, draw(t, on) {
    let s = T(14, 22, on ? '多条通道，各走各的' : '一条通道，按顺序走', { s: 12, w: 600, f: C.ink });
    const items = [['大图', 0.6, C.bad], ['CSS', 0.1, C.blue], ['JS', 0.1, C.blue], ['字体', 0.1, C.blue]];
    if (!on) { s += R(20, 60, 280, 30, { r: 6, f: C.gr2 }); let acc = 0.05; items.forEach(([n, d, f]) => { const u = seg(t, acc, acc + d); if (u > 0 && u < 1) s += box(lerp(20, 250, u), 64, 50, 22, n, { r: 4, ts: 10.5, f: '#fff', s: f, tc: f }); acc += d; }); if (t > 0.2 && t < 0.65) s += T(160, 120, 'CSS、JS都堵在大图后面', { a: 'middle', s: 12, f: C.badInk }); }
    else items.forEach(([n, d, f], i) => { const y = 40 + i * 30; s += R(20, y, 280, 22, { r: 5, f: C.gr2 }); const u = seg(t, 0.05, 0.05 + d); if (u < 1) s += box(lerp(20, 250, u), y + 2, 50, 18, n, { r: 4, ts: 10, f: '#fff', s: f, tc: f }); else s += check(290, y + 11); });
    if (t > 0.74) s += on ? pill(14, 182, '小的不用等大的', true) : pill(14, 182, '队头一个慢，后面全等', false);
    return s;
  } },

  'toctou': { ab: AB, draw(t, on) {
    let s = lane(60, '你的程序') + lane(120, '别人');
    if (t > 0.1) s += box(80, 50, 92, 20, '检查：余额够', { r: 5, ts: 10.5 });
    if (t > 0.3) s += box(160, 110, 92, 20, '取走了钱', { r: 5, ts: 10.5, f: on ? C.paper : C.badBg, s: on ? C.gr : C.badLn, tc: on ? C.mute : C.badInk });
    if (t > 0.5) s += box(200, 50, 100, 20, on ? '检查+扣款一起' : '使用：扣款', { r: 5, ts: 10.5, f: on ? C.soft : '#fff', s: on ? C.blue : C.ink, tc: on ? C.blue : C.ink });
    if (on) s += T(14, 160, '把检查和使用放进同一个原子操作，比如带条件的UPDATE', { s: 10.5, f: C.blue });
    else if (t > 0.55) s += T(14, 160, '检查时够，用的时候已经不够了', { s: 11.5, f: C.badInk, w: 600 });
    if (t > 0.74) s += on ? pill(14, 182, '检查到使用之间没有空子', true) : pill(14, 182, '余额被扣成负数', false);
    return s;
  } },
};
