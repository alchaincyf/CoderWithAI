// 第三层 · 数据与存储（25个）
import { C, T, R, P, Cc, dot, box, arrow, pill, fly, server, db, browser, phone, user, check, cross, bar, lock, clock, cl, seg, lerp, ease } from './kit.mjs';

const AB = ['没有它', '有了它'];
const pkt = (t, a, b, x1, y1, x2, y2, f = C.ink, lab) => { if (t < a || t > b) return ''; const u = ease(seg(t, a, b)), x = lerp(x1, x2, u), y = lerp(y1, y2, u); return dot(x, y, 5, f) + (lab ? T(x, y - 9, lab, { a: 'middle', s: 10, c: 'mono', f }) : ''); };
const acct = (x, y, name, v, o = {}) => box(x, y, 92, 44, '', { r: 8, f: o.f, s: o.s }) + T(x + 10, y + 18, name, { s: 11 }) + T(x + 10, y + 36, v, { c: 'mono', s: 13, w: 700, f: o.c ?? C.ink });
const table = (x, y, cols, rows, o = {}) => {
  const cw = o.cw ?? 56, rh = o.rh ?? 18;
  let s = R(x, y, cw * cols.length, rh, { f: C.paper });
  cols.forEach((c, i) => { s += T(x + 6 + i * cw, y + 13, c, { s: 10.5, w: 600, f: C.ink }); });
  rows.forEach((r, j) => { const hl = o.hl?.[j]; if (hl) s += R(x, y + rh * (j + 1), cw * cols.length, rh, { f: hl }); r.forEach((v, i) => { s += T(x + 6 + i * cw, y + 13 + rh * (j + 1), String(v), { s: 10.5, c: o.mono ? 'mono' : undefined, f: o.tc?.[j] ?? C.ink, op: o.op?.[j] }); }); });
  return s + R(x, y, cw * cols.length, rh * (rows.length + 1), { f: 'none', s: C.ink, sw: 1 });
};

export default {
  'acid': { ab: AB, draw(t, on) {
    const crash = 0.42;
    let s = T(14, 22, '转账100：A扣钱，B加钱', { s: 12, w: 600, f: C.ink });
    const aDone = t > 0.2, bDone = t > 0.62 && !(t > crash && true);
    const A = aDone && !(on && t > crash) ? 400 : 500, B = 300;
    s += acct(14, 40, '账户A', '¥' + A) + acct(14, 100, '账户B', '¥' + B);
    if (t > crash) s += T(160, 70, '扣完A，服务器断电', { s: 12, w: 700, f: C.badInk });
    if (on && t > crash + 0.08) s += T(160, 92, '事务没提交：全部撤回', { s: 12, f: C.blue, w: 600 }) + T(160, 112, '钱一分没丢', { s: 12, f: C.blue });
    if (!on && t > crash + 0.08) s += T(160, 92, 'A少了100，B没收到', { s: 12, f: C.badInk }) + T(160, 112, '100块凭空消失', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.74) s += on ? pill(14, 180, '要么都成，要么都不算', true) : pill(14, 180, '做到一半崩了，账对不上', false);
    void bDone;
    return s;
  } },

  'isolation-level': { draw(t) {
    const L = [['读未提交', '能看到别人没提交的', 1], ['读已提交', '只看提交过的', 2], ['可重复读', '同一事务里读两次一样', 3], ['可串行化', '像排队一个个来', 4]];
    let s = T(14, 22, '隔离级别：越往下越安全，也越慢', { s: 12, w: 600, f: C.ink });
    L.forEach(([n, d, k], i) => { const y = 36 + i * 32, show = t > 0.06 + i * 0.14; if (!show) return; s += T(14, y + 14, n, { s: 12, w: 700, f: C.ink }) + T(92, y + 14, d, { s: 11 }) + R(232, y + 4, 18 * k, 12, { r: 3, f: C.blue }) + R(232, y + 18, 18 * k, 4, { r: 2, f: C.bad }); });
    s += T(232, 172, '安全', { s: 10.5, f: C.blue }) + T(268, 172, '代价', { s: 10.5, f: C.badInk });
    if (t > 0.7) s += pill(14, 184, '大多数数据库默认第2或第3档', true);
    return s;
  } },

  'dirty-read': { ab: AB, draw(t, on) {
    let s = box(14, 20, 130, 64, '', { r: 8 }) + T(24, 38, '事务1：改价格', { s: 11.5, w: 600, f: C.ink });
    s += T(24, 58, t > 0.15 ? '价格 → ¥1' : '价格 ¥199', { c: 'mono', s: 12, f: C.ink }) + (t > 0.5 ? T(24, 76, '撤销！改错了', { s: 11, f: C.badInk, w: 600 }) : T(24, 76, '（还没提交）', { s: 11 }));
    s += box(176, 20, 130, 64, '', { r: 8 }) + T(186, 38, '事务2：读价格', { s: 11.5, w: 600, f: C.ink });
    if (t > 0.3) s += T(186, 64, on ? '读到 ¥199' : '读到 ¥1', { c: 'mono', s: 13, w: 700, f: on ? C.blue : C.badInk });
    if (!on && t > 0.55) s += T(14, 120, '订单按¥1下了，但¥1从来没真正生效过', { s: 12, f: C.badInk });
    if (on && t > 0.55) s += T(14, 120, '没提交的改动别人看不见', { s: 12, f: C.blue });
    if (t > 0.72) s += on ? pill(14, 180, '只读已提交的数据', true) : pill(14, 180, '读到了别人没提交、后来撤销的数据', false);
    return s;
  } },

  'phantom-read': { ab: AB, draw(t, on) {
    let s = T(14, 22, '事务1：数两次「今天的订单」', { s: 12, w: 600, f: C.ink });
    const ins = 0.35;
    s += box(14, 36, 130, 50, '', { r: 8 }) + T(24, 54, '第一次数', { s: 11 }) + T(24, 76, '3 单', { s: 14, w: 700, f: C.ink });
    if (t > ins) s += box(176, 36, 130, 50, '', { r: 8, f: C.paper }) + T(186, 54, '事务2：插入1单', { s: 11 }) + T(186, 76, '已提交', { s: 12, f: C.ink });
    if (t > 0.55) s += box(14, 100, 130, 50, '', { r: 8, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn }) + T(24, 118, '第二次数', { s: 11 }) + T(24, 140, on ? '3 单' : '4 单', { s: 14, w: 700, f: on ? C.blue : C.badInk });
    if (!on && t > 0.6) s += T(160, 132, '多出一行「幻影」', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 180, '同一事务里，范围查询结果不变', true) : pill(14, 180, '同一次统计，前后数字对不上', false);
    return s;
  } },

  'write-skew': { ab: AB, draw(t, on) {
    let s = T(14, 22, '规则：至少1个医生值班。现在2人值班', { s: 12, w: 600, f: C.ink });
    const a = t > 0.25, b = t > 0.3;
    s += box(14, 40, 140, 56, '', { r: 8 }) + T(24, 58, '张医生请假', { s: 11.5, w: 600, f: C.ink }) + T(24, 80, a ? '查到2人 → 可以' : '', { s: 11 });
    s += box(166, 40, 140, 56, '', { r: 8 }) + T(176, 58, '李医生请假', { s: 11.5, w: 600, f: C.ink }) + T(176, 80, b ? (on && t > 0.45 ? '冲突，重试' : '查到2人 → 可以') : '', { s: 11, f: on && t > 0.45 ? C.blue : C.ink });
    if (t > 0.55) s += box(14, 110, 292, 40, on ? '值班：李医生（1人）' : '值班：0人', { r: 8, ts: 13, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn, tc: on ? C.blue : C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '检测到两人改的是同一个前提', true) : pill(14, 182, '各自检查都没问题，合起来违规了', false);
    return s;
  } },

  'optimistic-pessimistic-locking': { ab: ['悲观锁', '乐观锁'], draw(t, on) {
    let s = box(110, 30, 100, 56, '', { r: 8 }) + T(160, 50, '库存', { a: 'middle', s: 11.5 }) + T(160, 74, on ? (t > 0.3 ? 'v2：9件' : 'v1：10件') : '10件', { a: 'middle', c: 'mono', s: 13, w: 700, f: C.ink });
    s += user(40, 70) + T(40, 100, '小王', { a: 'middle', s: 11 }) + user(280, 70) + T(280, 100, '小李', { a: 'middle', s: 11 });
    if (!on) { if (t > 0.1) s += lock(160, 22, C.ink) + T(60, 130, '先锁上再改', { s: 11.5, f: C.blue }); if (t > 0.2 && t < 0.6) s += T(220, 130, '等锁…', { s: 11.5, f: C.badInk }); if (t > 0.6) s += T(220, 130, '轮到我了', { s: 11.5, f: C.blue }); }
    else { if (t > 0.3) s += T(30, 130, '按v1改：成功', { s: 11.5, f: C.blue }); if (t > 0.4) s += T(196, 130, '按v1改：版本变了', { s: 11.5, f: C.badInk }); if (t > 0.55) s += T(196, 148, '重读v2再改：成功', { s: 11.5, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '先改，提交时检查版本，冲突少时快', true) : pill(14, 182, '先锁住，别人排队，冲突多时稳', true);
    return s;
  } },

  'covering-index': { ab: AB, draw(t, on) {
    let s = box(14, 30, 110, 110, '', { r: 8, f: on ? C.soft : '#fff', s: on ? C.blue : C.ink }) + T(69, 48, on ? '索引(邮箱,姓名)' : '索引(邮箱)', { a: 'middle', s: 11, w: 600, f: C.ink });
    for (let i = 0; i < 4; i++) s += T(24, 70 + i * 18, on ? `a${i}@… 张${i}` : `a${i}@… →`, { c: 'mono', s: 10.5, f: C.ink });
    s += box(206, 30, 100, 110, '', { r: 8 }) + T(256, 48, '整张表', { a: 'middle', s: 11, w: 600, f: C.ink });
    for (let i = 0; i < 5; i++) s += R(216, 60 + i * 15, 80, 9, { r: 2, f: C.gr2 });
    s += T(14, 160, '查：邮箱是a1的人叫什么', { s: 11.5 });
    if (!on) { s += pkt(t, 0.2, 0.4, 124, 88, 204, 88, C.ink, '回表'); if (t > 0.4) s += T(256, 160, '多跑一趟', { a: 'middle', s: 11.5, f: C.badInk }); }
    else if (t > 0.25) s += T(160, 160, '索引里就有，不用回表', { s: 11, f: C.blue, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '要的字段索引里都有', true) : pill(14, 182, '查到位置还得回整张表取', false);
    return s;
  } },

  'normalization': { ab: AB, draw(t, on) {
    const ch = t > 0.4;
    if (!on) {
      let s = table(14, 20, ['订单', '客户', '客户电话'], [['#1', '小王', ch ? '139…' : '138…'], ['#2', '小王', '138…'], ['#3', '小王', '138…']], { cw: 74, hl: ch ? [C.soft, C.badBg, C.badBg] : undefined });
      if (ch) s += T(14, 120, '电话只改了一处，另两处还是旧的', { s: 12, f: C.badInk });
      if (t > 0.7) s += pill(14, 182, '同一份信息抄了很多遍', false);
      return s;
    }
    let s = table(14, 20, ['订单', '客户ID'], [['#1', 'c7'], ['#2', 'c7'], ['#3', 'c7']], { cw: 60 }) + table(176, 20, ['客户ID', '姓名', '电话'], [['c7', '小王', ch ? '139…' : '138…']], { cw: 44, hl: ch ? [C.soft] : undefined });
    s += arrow(136, 50, 174, 40, { s: C.bline });
    if (ch) s += T(176, 90, '改一处，处处生效', { s: 12, f: C.blue, w: 600 });
    if (t > 0.7) s += pill(14, 182, '每条信息只存一次，其他地方引用它', true);
    return s;
  } },

  'denormalization': { ab: AB, draw(t, on) {
    let s = T(14, 22, '首页要显示：文章＋作者名＋评论数', { s: 12, w: 600, f: C.ink });
    if (!on) { ['文章表', '用户表', '评论表'].forEach((n, i) => { s += db(30 + i * 90, 40, n, { w: 66, h: 54 }); if (t > 0.1 + i * 0.15) s += check(63 + i * 90, 108); }); s += T(14, 140, '每次打开都要联3张表、数一遍评论', { s: 11.5, f: C.badInk }); }
    else { s += db(30, 40, '文章表', { w: 120, h: 54 }) + T(90, 112, '多存了：作者名、评论数', { a: 'middle', s: 11, f: C.blue }); if (t > 0.15) s += check(90, 130); s += T(180, 70, '读：一次查完', { s: 12, f: C.blue, w: 600 }) + T(180, 92, '写：多改一处', { s: 12, f: C.badInk }); }
    if (t > 0.7) s += on ? pill(14, 182, '为了读得快，故意多存一份', true) : pill(14, 182, '读多写少的页面也慢', false);
    return s;
  } },

  'schema-migration': { ab: AB, draw(t, on) {
    let s = T(14, 22, '要给用户表加一个「手机号」列', { s: 12, w: 600, f: C.ink });
    const files = ['001_建表', '002_加邮箱', '003_加手机号'];
    if (on) { files.forEach((f, i) => { if (t > 0.08 + i * 0.12) s += box(14, 36 + i * 30, 120, 24, f + '.sql', { r: 5, ts: 10.5, f: C.soft, s: C.bline, tc: C.blue }); }); ['开发', '测试', '线上'].forEach((e, i) => { s += db(170 + i * 48, 50, '', { w: 40, h: 40 }) + T(190 + i * 48, 108, e, { a: 'middle', s: 10.5 }); if (t > 0.5) s += check(190 + i * 48, 74, C.blue, 0.8); }); }
    else { s += box(14, 40, 140, 40, '在线上库里\n手敲 ALTER TABLE', { r: 6, ts: 11 }); ['开发', '测试', '线上'].forEach((e, i) => { s += db(170 + i * 48, 50, '', { w: 40, h: 40 }) + T(190 + i * 48, 108, e, { a: 'middle', s: 10.5 }); if (t > 0.4) s += i === 2 ? check(190 + i * 48, 74, C.ink, 0.8) : T(190 + i * 48, 78, '?', { a: 'middle', s: 14, w: 700, f: C.badInk }); }); }
    if (t > 0.72) s += on ? pill(14, 182, '改表写成文件，按顺序在各环境跑', true) : pill(14, 182, '三个环境表结构不一样，没人说得清', false);
    return s;
  } },

  'expand-contract': { draw(t) {
    const st = [['扩', '加新列 full_name，旧列 name 保留'], ['双写', '代码同时写两列，补齐老数据'], ['切读', '代码改读新列'], ['缩', '确认没人用了，删掉旧列']];
    let s = T(14, 22, '改列名，但服务一秒都不停', { s: 12, w: 600, f: C.ink });
    st.forEach(([k, d], i) => { const y = 36 + i * 32, on = t > 0.06 + i * 0.16; s += box(14, y, 46, 24, k, { r: 6, ts: 12, f: on ? C.soft : '#fff', s: on ? C.blue : C.gr, tc: on ? C.blue : C.mute }); if (on) s += T(70, y + 16, d, { s: 11.5, f: C.ink }); });
    if (t > 0.72) s += pill(14, 182, '每一步都能单独回滚', true);
    return s;
  } },

  'soft-delete': { ab: ['真删除', '软删除'], draw(t, on) {
    const del = 0.25, undo = 0.6;
    const rows = [['#1', '方案A'], ['#2', '合同终稿'], ['#3', '草图']];
    const flags = on ? [[''], [t > del && t < undo ? '已删' : ''], ['']] : null;
    let s = T(14, 22, '误删了「合同终稿」，又想找回', { s: 12, w: 600, f: C.ink });
    if (on) s += table(14, 34, ['ID', '名称', 'deleted_at'], rows.map((r, i) => [...r, flags[i][0] ? '12-04' : '—']), { cw: 80, hl: [null, t > del && t < undo ? C.paper : null, null], op: [1, t > del && t < undo ? 0.45 : 1, 1] });
    else s += table(14, 34, ['ID', '名称'], t > del ? [rows[0], rows[2]] : rows, { cw: 80 });
    if (t > undo) s += on ? T(14, 130, '把deleted_at清空：回来了', { s: 12, f: C.blue, w: 600 }) : T(14, 130, '那一行已经没了', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '只打标记不真删，能恢复能审计', true) : pill(14, 182, '删了就找不回来', false);
    return s;
  } },

  'tombstone': { ab: AB, draw(t, on) {
    let s = T(14, 22, '两台副本同步，A上删掉了「x」', { s: 12, w: 600, f: C.ink });
    const sync = 0.45;
    s += box(14, 40, 120, 70, '', { r: 8 }) + T(24, 58, '副本A', { s: 11.5, w: 600, f: C.ink });
    s += box(186, 40, 120, 70, '', { r: 8 }) + T(196, 58, '副本B', { s: 11.5, w: 600, f: C.ink });
    s += T(24, 82, 'y', { c: 'mono', s: 12, f: C.ink }) + (on && t > 0.15 ? T(44, 82, 'x：已删✝', { c: 'mono', s: 11.5, f: C.badInk }) : t < 0.15 ? T(44, 82, 'x', { c: 'mono', s: 12, f: C.ink }) : '');
    const bHasX = on ? t < sync + 0.1 : true;
    s += T(196, 82, 'y', { c: 'mono', s: 12, f: C.ink }) + (bHasX ? T(216, 82, 'x', { c: 'mono', s: 12, f: C.ink }) : '');
    s += P('M134 75H186', { s: C.gr, sw: 1.2, dash: '4 3' });
    if (t > sync && t < sync + 0.15) s += T(160, 70, '同步', { a: 'middle', s: 10.5 });
    if (!on && t > sync + 0.1) s += T(24, 100, 'x又被同步回来了', { s: 11, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '留一块「已删除」墓碑，同步时一起删', true) : pill(14, 182, '删掉的东西又复活了', false);
    return s;
  } },

  'upsert': { ab: AB, draw(t, on) {
    let s = T(14, 22, '同步用户资料：有就更新，没有就新建', { s: 12, w: 600, f: C.ink });
    if (!on) { s += box(14, 40, 150, 72, '1. 查有没有\n2. 没有 → 插入\n3. 有 → 更新', { r: 8, ts: 11 }); if (t > 0.3) s += T(180, 60, '两个请求同时查到「没有」', { s: 11, f: C.badInk }); if (t > 0.5) s += T(180, 82, '插了两条，或者报重复键', { s: 11, f: C.badInk, w: 600 }); }
    else { s += box(14, 40, 150, 72, 'INSERT …\nON CONFLICT (email)\nDO UPDATE', { r: 8, ts: 10.5, f: C.soft, s: C.blue, tc: C.blue }); if (t > 0.3) s += T(180, 70, '一条语句，数据库保证', { s: 11, f: C.blue }) + T(180, 90, '同时来也只有一条', { s: 11, f: C.blue, w: 600 }); }
    if (t > 0.72) s += on ? pill(14, 182, '插入或更新，一步原子完成', true) : pill(14, 182, '先查再写，中间有空子', false);
    return s;
  } },

  'referential-integrity': { ab: AB, draw(t, on) {
    const del = 0.3;
    let s = box(14, 34, 110, 64, '', { r: 8 }) + T(24, 52, '用户表', { s: 11.5, w: 600, f: C.ink }) + T(24, 74, t > del && !on ? '（用户7已删）' : '用户7 小王', { s: 11, f: t > del && !on ? C.mute : C.ink });
    s += box(186, 34, 120, 64, '', { r: 8 }) + T(196, 52, '订单表', { s: 11.5, w: 600, f: C.ink }) + T(196, 74, '订单#88 → 用户7', { s: 11, f: t > del && !on ? C.badInk : C.ink });
    s += arrow(184, 70, 126, 70, { s: t > del && !on ? C.bad : C.ink });
    if (t > del) s += on ? T(14, 124, '删用户7：被拒绝，他还有订单', { s: 12, f: C.blue, w: 600 }) : T(14, 124, '订单指向一个不存在的用户', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '外键约束：引用的东西必须存在', true) : pill(14, 182, '孤儿订单，页面一打开就报错', false);
    return s;
  } },

  'sharding': { ab: AB, draw(t, on) {
    const grow = seg(t, 0.05, 0.6);
    let s = T(14, 22, `用户数：${grow < 1 ? Math.round(100 + grow * 9900) + '万' : '1亿'}`, { s: 12, w: 600, f: C.ink });
    if (!on) { s += db(120, 40, '', { w: 80, h: 90, s: grow > 0.7 ? C.bad : C.ink }) + R(124, 126 - 74 * grow, 72, 74 * grow, { f: grow > 0.7 ? C.badBg : C.soft }) + T(160, 96, '一个库', { a: 'middle', s: 11.5, w: 600, f: C.ink }); if (grow > 0.7) s += T(160, 150, '撑不住了', { a: 'middle', s: 12, f: C.badInk, w: 700 }); }
    else ['A–H', 'I–P', 'Q–Z'].forEach((k, i) => { s += db(30 + i * 96, 50, '', { w: 70, h: 70 }) + R(34 + i * 96, 112 - 30 * grow, 62, 30 * grow, { f: C.soft }) + T(65 + i * 96, 92, '分片' + (i + 1), { a: 'middle', s: 11.5, w: 600, f: C.ink }) + T(65 + i * 96, 140, '用户 ' + k, { a: 'middle', s: 10.5, f: C.blue }); });
    if (t > 0.7) s += on ? pill(14, 182, '按规则拆到几台库，各管一部分', true) : pill(14, 182, '所有数据挤在一台机器上', false);
    return s;
  } },

  'replication-lag': { draw(t) {
    let s = db(30, 40, '主库', { w: 70, h: 70 }) + db(220, 40, '从库', { w: 70, h: 70 });
    const w = 0.1, rep = 0.6;
    s += T(65, 130, t > w ? '昵称：新' : '昵称：旧', { a: 'middle', s: 11.5, f: t > w ? C.blue : C.ink });
    s += pkt(t, w, rep, 102, 76, 218, 76, C.blue, '同步中');
    s += T(255, 130, t > rep ? '昵称：新' : '昵称：旧', { a: 'middle', s: 11.5, f: t > rep ? C.blue : C.badInk });
    if (t > w && t < rep) s += T(160, 34, `落后 ${((t - w) * 4).toFixed(1)}秒`, { a: 'middle', c: 'mono', s: 12, w: 600, f: C.badInk });
    if (t > 0.3) s += pill(14, 180, '主库写了，从库要过一会才有', false);
    return s;
  } },

  'read-your-writes': { ab: AB, draw(t, on) {
    let s = phone(14, 24, 80, 130) + T(54, 54, '改昵称', { a: 'middle', s: 11.5, w: 600, f: C.ink });
    s += db(140, 24, '主库', { w: 60, h: 50 }) + db(140, 100, '从库', { w: 60, h: 50 });
    s += pkt(t, 0.08, 0.22, 94, 50, 138, 48, C.ink, '写');
    const rd = 0.3; s += on ? pkt(t, rd, 0.42, 94, 80, 138, 52, C.blue, '读主库') : pkt(t, rd, 0.42, 94, 110, 138, 124, C.ink, '读从库');
    if (t > 0.45) s += T(54, 96, '昵称：', { a: 'middle', s: 11 }) + T(54, 116, on ? '花叔' : '旧名字', { a: 'middle', s: 13, w: 700, f: on ? C.blue : C.badInk });
    if (!on && t > 0.5) s += T(214, 130, '「我刚改的呢？」', { s: 11.5, f: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '自己刚写的，自己马上能读到', true) : pill(14, 182, '改完一刷新，又变回去了', false);
    return s;
  } },

  'event-sourcing': { ab: ['只存当前值', '存每一笔事件'], draw(t, on) {
    const ev = [['存入', '+500'], ['取出', '-200'], ['存入', '+100'], ['退款', '+30']];
    const n = Math.min(4, Math.floor(seg(t, 0.05, 0.6) * 5));
    const bal = [0, 500, 300, 400, 430][n];
    let s = T(14, 22, '账户余额', { s: 12, w: 600, f: C.ink });
    if (!on) s += box(14, 36, 120, 56, '', { r: 8 }) + T(24, 70, '¥' + bal, { c: 'mono', s: 18, w: 700, f: C.ink }) + (t > 0.65 ? T(14, 118, '为什么是430？查不到', { s: 12, f: C.badInk }) : '');
    else { ev.slice(0, n).forEach(([k, v], i) => { s += box(14, 34 + i * 26, 120, 22, `${k} ${v}`, { r: 5, ts: 11, f: C.soft, s: C.bline, tc: C.blue }); }); s += arrow(140, 80, 176, 80) + box(182, 56, 110, 48, '', { r: 8 }) + T(192, 76, '回放得出', { s: 10.5 }) + T(192, 96, '¥' + bal, { c: 'mono', s: 15, w: 700, f: C.ink }); }
    if (t > 0.72) s += on ? pill(14, 182, '每笔变化都留着，随时回放、追溯', true) : pill(14, 182, '只知道结果，不知道怎么来的', false);
    return s;
  } },

  'cqrs': { ab: AB, draw(t, on) {
    let s = '';
    if (!on) { s += db(126, 50, '一个模型', { w: 70, h: 70 }); s += pkt(t, 0.1, 0.3, 30, 60, 124, 72, C.ink, '写') + pkt(t, 0.2, 0.4, 30, 110, 124, 100, C.ink, '复杂报表'); s += T(14, 30, '下单和报表抢同一张表', { s: 12, f: C.ink, w: 600 }); if (t > 0.4) s += T(160, 150, '互相拖慢', { a: 'middle', s: 12, f: C.badInk, w: 600 }); }
    else { s += db(80, 40, '写模型', { w: 64, h: 60 }) + db(220, 40, '读模型', { w: 64, h: 60 }) + arrow(146, 70, 218, 70, { s: C.bline }) + T(182, 60, '同步', { a: 'middle', s: 10.5 }); s += pkt(t, 0.1, 0.3, 20, 70, 78, 70, C.ink, '下单') + pkt(t, 0.2, 0.4, 310, 130, 254, 104, C.blue, '查报表'); s += T(112, 120, '按写的需要设计', { a: 'middle', s: 10.5 }) + T(252, 120, '按查的需要设计', { a: 'middle', s: 10.5 }); }
    if (t > 0.72) s += on ? pill(14, 182, '读和写分成两套，各自优化', true) : pill(14, 182, '一套模型既要写快又要查得花', false);
    return s;
  } },

  'cdc': { ab: AB, draw(t, on) {
    let s = db(20, 50, '业务库', { w: 70, h: 70 });
    const targets = ['搜索', '缓存', '数仓'];
    targets.forEach((n, i) => { s += box(230, 26 + i * 44, 76, 32, n, { r: 6, ts: 11.5 }); });
    if (!on) { s += T(160, 170, '每晚全量导一次，白天都是旧的', { a: 'middle', s: 11.5, f: C.badInk }); if (t > 0.8) targets.forEach((_, i) => { s += pkt(t, 0.8, 0.95, 92, 84, 228, 42 + i * 44, C.ink); }); }
    else { s += box(120, 62, 80, 44, '变更日志', { r: 6, ts: 11, f: C.soft, s: C.blue, tc: C.blue }); [0.15, 0.4, 0.65].forEach((a) => { s += pkt(t, a, a + 0.08, 92, 84, 118, 84, C.blue); targets.forEach((_, i) => { s += pkt(t, a + 0.08, a + 0.18, 202, 84, 228, 42 + i * 44, C.blue); }); }); s += T(160, 170, '每改一行，几秒内同步出去', { a: 'middle', s: 11.5, f: C.blue }); }
    return s;
  } },

  'oltp-vs-olap': { ab: ['OLTP', 'OLAP'], draw(t, on) {
    let s = '';
    if (!on) { s += T(14, 22, '交易库：大量小而快的读写', { s: 12, w: 600, f: C.ink }); for (let i = 0; i < 10; i++) { const a = i * 0.08; s += pkt(t, a, a + 0.06, 20, 50 + (i % 5) * 18, 200, 90, C.blue); } s += db(204, 56, 'OLTP', { w: 70, h: 70 }) + T(160, 160, '下单、改地址：一次动一两行，几毫秒', { a: 'middle', s: 11 }); }
    else { s += T(14, 22, '分析库：少量但很重的统计', { s: 12, w: 600, f: C.ink }); s += db(30, 56, 'OLAP', { w: 70, h: 70 }); s += pkt(t, 0.1, 0.5, 102, 90, 200, 90, C.ink, '全年各省销量'); if (t > 0.5) for (let i = 0; i < 5; i++) s += R(210 + i * 18, 130 - (20 + ((i * 13) % 40)), 12, 20 + ((i * 13) % 40), { r: 2, f: C.blue }); s += T(160, 160, '一次扫几亿行，按列存更快', { a: 'middle', s: 11 }); }
    return s;
  } },

  'store-utc': { ab: AB, draw(t, on) {
    let s = T(14, 22, '北京用户晚上10点下单', { s: 12, w: 600, f: C.ink });
    s += db(126, 40, '数据库', { w: 70, h: 60 }) + T(161, 116, on ? '14:00 UTC' : '22:00（没写时区）', { a: 'middle', c: 'mono', s: 11, w: 600, f: on ? C.blue : C.badInk });
    if (t > 0.35) { s += T(14, 150, '北京看：', { s: 11.5 }) + T(70, 150, '22:00', { c: 'mono', s: 12, w: 700, f: C.ink }); s += T(170, 150, '纽约看：', { s: 11.5 }) + T(226, 150, on ? '09:00' : '22:00 ✗', { c: 'mono', s: 12, w: 700, f: on ? C.blue : C.badInk }); }
    if (t > 0.72) s += on ? pill(14, 182, '存UTC，显示时再换成当地时间', true) : pill(14, 182, '换个时区就差了13个小时', false);
    return s;
  } },

  'floating-point-error': { ab: ['用浮点数', '用整数分'], draw(t, on) {
    let s = T(14, 22, '0.1元 + 0.2元 = ?', { s: 13, w: 600, f: C.ink });
    if (t > 0.2) s += box(14, 40, 292, 48, '', { r: 8, f: on ? C.soft : C.badBg, s: on ? C.bline : C.badLn }) + T(26, 70, on ? '10分 + 20分 = 30分' : '0.30000000000000004', { c: 'mono', s: 15, w: 700, f: on ? C.blue : C.badInk });
    if (!on && t > 0.45) s += T(14, 118, '对账时：0.3 ≠ 0.30000000000000004', { c: 'mono', s: 11, f: C.badInk });
    if (on && t > 0.45) s += T(14, 118, '钱用整数「分」或者Decimal存', { s: 12, f: C.blue });
    if (t > 0.72) s += on ? pill(14, 182, '分毫不差', true) : pill(14, 182, '二进制存不准0.1，钱算不平', false);
    return s;
  } },

  'grapheme-cluster': { ab: ['按字节/码点数', '按字素簇数'], draw(t, on) {
    const chars = ['A', '中', '👍🏽', '👨‍👩‍👧'], cp = [1, 1, 2, 5];
    let s = T(14, 22, '用户名限4个字，输入：A中👍🏽👨‍👩‍👧', { s: 12, w: 600, f: C.ink });
    chars.forEach((c, i) => { if (t < 0.1 + i * 0.1) return; const x = 14 + i * 74; s += box(x, 40, 66, 44, c, { r: 8, ts: 20 }); s += T(x + 33, 102, on ? '1个' : `${cp[i]}个`, { a: 'middle', s: 11.5, w: 600, f: on ? C.blue : cp[i] > 1 ? C.badInk : C.ink }); });
    if (t > 0.55) s += T(14, 138, on ? '一共 4 个字：通过' : '一共 9 个「字符」：超长，或者被截成半个表情', { s: 12, f: on ? C.blue : C.badInk, w: 600 });
    if (t > 0.72) s += on ? pill(14, 182, '按人眼看到的字来数', true) : pill(14, 182, '一个表情被算成好几个字', false);
    return s;
  } },
};
