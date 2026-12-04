// 第四层 · 可靠性与运维（19个）
import { C, T, R, P, Cc, dot, box, arrow, pill, server, db, user, check, cross, bar, clock, cl, seg, lerp, ease } from './kit.mjs';

const AB = ['没有它', '有了它'];
const pkt = (t, a, b, x1, y1, x2, y2, f = C.ink, lab) => { if (t < a || t > b) return ''; const u = ease(seg(t, a, b)), x = lerp(x1, x2, u), y = lerp(y1, y2, u); return dot(x, y, 5, f) + (lab ? T(x, y - 9, lab, { a: 'middle', s: 10, c: 'mono', f }) : ''); };
const crowd = (x, y, n, cols, f) => { let s = ''; for (let i = 0; i < n; i++) s += Cc(x + (i % cols) * 11, y + Math.floor(i / cols) * 11, 4, { f: typeof f === 'function' ? f(i) : f }); return s; };

export default {
  'sli-slo-sla': { draw(t) {
    const rows = [['SLI', '量什么', '成功请求占比，实测 99.95%', C.ink], ['SLO', '内部目标', '每月 ≥ 99.9%', C.blue], ['SLA', '对外承诺', '低于 99.5% 赔钱', C.badInk]];
    let s = T(14, 22, '同一件事的三层', { s: 12, w: 600, f: C.ink });
    rows.forEach(([k, d, v, f], i) => { const y = 38 + i * 40; if (t < 0.08 + i * 0.16) return; s += box(14, y, 56, 30, k, { r: 6, ts: 13, tc: f }) + T(82, y + 13, d, { s: 11 }) + T(82, y + 28, v, { s: 12, w: 600, f }); });
    if (t > 0.72) s += pill(14, 182, '留出余量，才不会一抖就违约', true);
    return s;
  } },

  'error-budget': { draw(t) {
    const used = seg(t, 0.05, 0.7) * 1.1;
    let s = T(14, 22, 'SLO 99.9%：每月允许约43分钟出错', { s: 12, w: 600, f: C.ink });
    s += bar(14, 40, 292, 18, 1 - Math.min(1, used), used > 0.8 ? C.bad : C.blue);
    s += T(14, 76, `剩余预算 ${Math.max(0, Math.round(43 * (1 - used)))} 分钟`, { c: 'mono', s: 13, w: 700, f: used >= 1 ? C.badInk : C.ink });
    [[0.2, '发版事故 -12'], [0.4, '数据库抖动 -9'], [0.6, '又一次发版 -25']].forEach(([a, l], i) => { if (t > a) s += T(14 + i * 100, 100, l, { s: 10.5, f: C.badInk }); });
    if (used >= 1) s += box(14, 116, 292, 34, '预算用完：暂停新功能，先修稳定性', { r: 8, ts: 12, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (t > 0.78) s += pill(14, 182, '有余额就放心发，没余额就先修', true);
    return s;
  } },

  'blast-radius': { ab: AB, draw(t, on) {
    const bad = t > 0.3;
    let s = T(14, 22, on ? '按地区/租户分成几个单元' : '所有用户共用一套', { s: 12, w: 600, f: C.ink });
    if (!on) s += crowd(30, 44, 60, 15, () => (bad ? C.bad : C.blue)) + (bad ? T(14, 140, '一处配置错误，100%用户受影响', { s: 12, f: C.badInk, w: 600 }) : '');
    else { [0, 1, 2, 3].forEach((k) => { s += R(24 + k * 72, 40, 64, 64, { r: 8, f: 'none', s: C.gr, sw: 1 }) + crowd(30 + k * 72, 46, 25, 5, () => (bad && k === 0 ? C.bad : C.blue)); }); if (bad) s += T(14, 140, '只坏了一个单元，影响25%', { s: 12, f: C.blue, w: 600 }); }
    if (t > 0.72) s += on ? pill(14, 182, '出了事，波及范围被框住', true) : pill(14, 182, '一炸就炸到所有人', false);
    return s;
  } },

  'canary-release': { ab: ['直接全量', '金丝雀'], draw(t, on) {
    const pct = on ? (t < 0.3 ? 0.05 : t < 0.5 ? 0.05 : 0) : t > 0.2 ? 1 : 0;
    const err = t > 0.35;
    let s = T(14, 22, on ? '先给5%的用户上新版' : '新版一次推给所有人', { s: 12, w: 600, f: C.ink });
    s += crowd(24, 40, 80, 20, (i) => (on ? (i < 4 && t > 0.2 ? (err ? C.bad : C.blue) : C.gr) : i < 80 * pct ? (err ? C.bad : C.blue) : C.gr));
    if (err) s += T(14, 104, '新版有bug：报错率上升', { s: 12, f: C.badInk, w: 600 });
    if (on && t > 0.55) s += T(14, 124, '自动回退，只有4个人碰到过', { s: 12, f: C.blue, w: 600 });
    if (!on && t > 0.45) s += T(14, 124, '所有人都碰到了', { s: 12, f: C.badInk });
    if (t > 0.72) s += on ? pill(14, 182, '小范围先试，没问题再放大', true) : pill(14, 182, '一个bug，所有用户一起中招', false);
    return s;
  } },

  'blue-green-deployment': { draw(t) {
    const sw = t > 0.35, back = t > 0.7;
    const live = back ? 'blue' : sw ? 'green' : 'blue';
    let s = user(30, 90) + box(70, 72, 60, 36, '路由', { r: 8, ts: 11.5 });
    s += server(200, 24, '蓝（v1）', { w: 90, s: live === 'blue' ? C.blue : C.gr }) + server(200, 104, '绿（v2）', { w: 90, s: live === 'green' ? C.ok : C.gr });
    s += arrow(130, 90, 198, live === 'blue' ? 52 : 132, { s: live === 'blue' ? C.blue : C.ok });
    s += T(14, 160, back ? 'v2有问题，一秒切回蓝' : sw ? '流量切到绿，蓝原样留着' : '绿上先部署好、测好', { s: 12, f: back ? C.badInk : C.ink, w: 600 });
    if (t > 0.8) s += pill(14, 182, '上线和回退都只是切一下流量', true);
    return s;
  } },

  'feature-flag': { ab: ['开关：关', '开关：开'], draw(t, on) {
    let s = T(14, 22, '新版结账页的代码已经上线了', { s: 12, w: 600, f: C.ink });
    s += R(14, 40, 54, 26, { r: 13, f: on ? C.blue : C.gr }) + Cc(on ? 55 : 27, 53, 10, { f: '#fff' }) + T(78, 58, on ? '内测用户可见' : '所有人看旧版', { s: 12, f: on ? C.blue : C.ink });
    s += crowd(24, 86, 40, 20, (i) => (on && i % 10 === 0 ? C.blue : C.gr));
    if (on) s += T(14, 130, '出问题？关掉开关，不用重新发版', { s: 11.5, f: C.blue });
    if (t > 0.72) s += pill(14, 182, '上线和对外发布分成两件事', true);
    return s;
  } },

  'roll-forward': { ab: ['回滚', '前滚'], draw(t, on) {
    const v = ['v1', 'v2'];
    let s = T(14, 22, 'v2上线后发现一个小bug，数据库已经迁移过了', { s: 11.5, w: 600, f: C.ink });
    v.forEach((x, i) => { s += box(14 + i * 80, 50, 60, 30, x, { r: 6, ts: 12, f: i === 1 ? C.badBg : '#fff', s: i === 1 ? C.badLn : C.ink, tc: i === 1 ? C.badInk : C.ink }); });
    if (t > 0.3) { if (on) s += arrow(156, 65, 184, 65) + box(186, 50, 60, 30, 'v2.1', { r: 6, ts: 12, f: C.soft, s: C.blue, tc: C.blue }) + T(14, 120, '直接修好发一版，不回头', { s: 12, f: C.blue, w: 600 }); else s += P('M124 82Q84 110 44 82', { s: C.bad, sw: 1.6, dash: '4 3' }) + T(14, 120, '退回v1：新表结构对不上旧代码', { s: 12, f: C.badInk }); }
    if (t > 0.72) s += on ? pill(14, 182, '小问题、修得快时，往前修更稳', true) : pill(14, 182, '回退本身也可能出事', false);
    return s;
  } },

  'observability': { ab: AB, draw(t, on) {
    let s = box(110, 50, 100, 70, '线上服务', { r: 10, ts: 12 });
    s += T(14, 22, '用户说「下单好慢」', { s: 12, w: 600, f: C.ink });
    if (!on) { s += T(160, 140, '？？？', { a: 'middle', s: 16, w: 700, f: C.badInk }); if (t > 0.4) s += T(14, 160, '只能猜，或者上去加日志重新发版', { s: 11.5, f: C.badInk }); }
    else { [['日志', 30, 60], ['指标', 30, 110], ['链路', 260, 85]].forEach(([n, x, y], i) => { if (t > 0.15 + i * 0.12) s += box(x - 26, y - 14, 52, 28, n, { r: 6, ts: 11.5, f: C.soft, s: C.bline, tc: C.blue }); }); if (t > 0.55) s += T(14, 160, '库存服务一个查询慢了3秒', { s: 12, f: C.blue, w: 600 }); }
    if (t > 0.74) s += on ? pill(14, 182, '不用改代码，看输出就知道里面怎么了', true) : pill(14, 182, '系统是个黑盒', false);
    return s;
  } },

  'distributed-tracing': { draw(t) {
    const spans = [['网关', 0, 1, C.ink], ['订单服务', 0.05, 0.95, C.blue], ['用户服务', 0.1, 0.2, C.blue], ['库存服务', 0.22, 0.86, C.bad], ['数据库查询', 0.25, 0.84, C.bad]];
    let s = T(14, 22, '一个下单请求，总共3.2秒', { s: 12, w: 600, f: C.ink });
    spans.forEach(([n, a, b, f], i) => { const y = 36 + i * 24; s += T(14, y + 12, n, { s: 11 }) + R(90 + a * 210, y, (b - a) * 210 * seg(t, 0.05 + i * 0.08, 0.25 + i * 0.08), 16, { r: 3, f }); });
    if (t > 0.65) s += T(306, 166, '一眼看出：慢在库存的数据库查询', { a: 'end', s: 11.5, f: C.pen, w: 600 });
    return s;
  } },

  'blameless-postmortem': { ab: ['追责', '无责复盘'], draw(t, on) {
    let s = T(14, 22, '小王执行了一条命令，删掉了线上数据', { s: 12, w: 600, f: C.ink });
    if (!on) { if (t > 0.2) s += box(14, 40, 292, 34, '结论：小王操作失误，扣绩效', { r: 8, ts: 12, f: C.badBg, s: C.badLn, tc: C.badInk }); if (t > 0.45) s += T(14, 100, '下次大家出了错先藏着', { s: 12, f: C.badInk }); }
    else ['为什么一条命令就能删线上库？', '为什么没有二次确认？', '为什么备份恢复要6小时？'].forEach((q, i) => { if (t > 0.15 + i * 0.14) s += T(14, 52 + i * 24, q, { s: 12, f: C.ink }) + T(240, 52 + i * 24, '→ 改流程', { s: 11, f: C.blue }); });
    if (t > 0.72) s += on ? pill(14, 182, '找系统哪里让人容易犯错', true) : pill(14, 182, '换个人还会犯同样的错', false);
    return s;
  } },

  'runbook': { ab: AB, draw(t, on) {
    let s = box(14, 20, 120, 34, '凌晨3点：磁盘满了', { r: 8, ts: 11, f: C.badBg, s: C.badLn, tc: C.badInk });
    if (!on) { s += user(60, 100) + T(90, 96, '值班的新人：这该怎么办…', { s: 12, f: C.badInk }); if (t > 0.5) s += T(90, 118, `已经过去 ${Math.round(t * 60)} 分钟`, { s: 11.5, f: C.badInk }); }
    else ['1. 看哪个目录涨得快', '2. 清理7天前的日志', '3. 还不够就扩容磁盘', '4. 在群里报告结果'].forEach((st, i) => { if (t > 0.1 + i * 0.12) s += check(160, 34 + i * 26) + T(174, 38 + i * 26, st, { s: 11.5, f: C.ink }); });
    if (t > 0.72) s += on ? pill(14, 182, '照着做，谁值班都能处理', true) : pill(14, 182, '只有某个老员工知道怎么弄', false);
    return s;
  } },

  'single-point-of-failure': { ab: AB, draw(t, on) {
    const dead = t > 0.3;
    let s = server(14, 70, '网站', { w: 70 });
    if (!on) { s += db(150, 60, '唯一的库', { w: 70, h: 64, s: dead ? C.bad : C.ink }); s += arrow(86, 98, 148, 92); if (dead) s += cross(185, 76, C.bad, 1.2) + T(14, 160, '数据库一挂，整个网站跟着挂', { s: 12, f: C.badInk, w: 600 }); }
    else { s += db(150, 30, '主库', { w: 64, h: 54, s: dead ? C.bad : C.ink }) + db(150, 110, '备库', { w: 64, h: 54, s: dead ? C.blue : C.ink }); s += arrow(86, 98, 148, dead ? 136 : 58, { s: dead ? C.blue : C.ink }); if (dead) s += cross(182, 44) + T(230, 140, '自动接替', { s: 12, f: C.blue, w: 600 }); }
    if (t > 0.74) s += on ? pill(14, 182, '每个关键环节都有替补', true) : pill(14, 182, '一个零件坏了，全部停摆', false);
    return s;
  } },

  'cascading-failure': { ab: AB, draw(t, on) {
    const svc = ['A', 'B', 'C', 'D'];
    let s = T(14, 22, '4台服务器分担流量，A先挂了', { s: 12, w: 600, f: C.ink });
    svc.forEach((n, i) => { const dead = on ? i === 0 && t > 0.15 : t > 0.15 + i * 0.15; const load = on ? (i === 0 ? 0 : t > 0.15 ? 0.8 : 0.6) : dead ? 0 : Math.min(1, 0.6 + 0.2 * svc.filter((_, k) => k < i && t > 0.15 + k * 0.15).length); s += box(20 + i * 74, 40, 62, 50, n, { r: 8, ts: 14, f: dead ? C.badBg : '#fff', s: dead ? C.badLn : C.ink, tc: dead ? C.badInk : C.ink }); if (!dead) s += bar(20 + i * 74, 100, 62, 8, load, load > 0.9 ? C.bad : C.blue); });
    if (on && t > 0.3) s += T(14, 140, '扛不住的请求先拒掉（限流＋熔断），其他三台稳住', { s: 11.5, f: C.blue });
    if (!on && t > 0.5) s += T(14, 140, '压力转给B，B挂了又转给C……', { s: 12, f: C.badInk, w: 600 });
    if (t > 0.76) s += on ? pill(14, 182, '一台挂了，止于一台', true) : pill(14, 182, '像多米诺骨牌一样全倒', false);
    return s;
  } },

  'mttr': { ab: ['恢复慢', '恢复快'], draw(t, on) {
    const fix = on ? 0.35 : 0.85;
    let s = T(14, 22, '从出事到恢复', { s: 12, w: 600, f: C.ink }) + P('M14 90H306', { s: C.gr, sw: 1.2 });
    s += Cc(30, 90, 6, { f: C.bad }) + T(30, 112, '出事', { a: 'middle', s: 11 });
    const x = 30 + Math.min(t, fix) / fix * (on ? 80 : 260);
    s += R(30, 84, x - 30, 12, { r: 3, f: C.badBg });
    if (t > fix) s += Cc(x, 90, 6, { f: C.ok }) + T(x, 112, '恢复', { a: 'middle', s: 11, f: C.ok });
    s += T(14, 150, on ? '告警准、有手册、一键回滚：8分钟' : '没人发现、没手册、手动排查：2小时', { s: 12, f: on ? C.blue : C.badInk });
    if (t > 0.76) s += on ? pill(14, 182, '出事难免，关键是恢复多快', true) : pill(14, 182, '每次出事都要折腾很久', false);
    return s;
  } },

  'toil': { ab: ['手动做', '自动化'], draw(t, on) {
    let s = T(14, 22, '每周一：导数据、改格式、发周报', { s: 12, w: 600, f: C.ink });
    const weeks = Math.min(8, Math.floor(t * 10));
    for (let i = 0; i < weeks; i++) s += R(20 + i * 36, 140 - (on ? (i === 0 ? 60 : 4) : 50), 26, on ? (i === 0 ? 60 : 4) : 50, { r: 3, f: on && i === 0 ? C.blue : C.bad });
    s += P('M14 140H306', { s: C.ink, sw: 1 }) + T(14, 160, on ? '第一周花2小时写脚本，之后每周0分钟' : '每周都花1.5小时，一直花下去', { s: 11.5, f: on ? C.blue : C.badInk });
    if (t > 0.76) s += on ? pill(14, 182, '重复的活交给机器', true) : pill(14, 182, '时间被一点点吃掉', false);
    return s;
  } },

  'chaos-engineering': { ab: AB, draw(t, on) {
    let s = '';
    if (on) { s += T(14, 22, '周二下午，故意关掉一台服务器', { s: 12, w: 600, f: C.ink }); [0, 1, 2].forEach((i) => { const dead = i === 1 && t > 0.2; s += server(20 + i * 100, 40, `节点${i + 1}`, { w: 80, s: dead ? C.bad : C.ink, led: dead ? C.bad : C.ok }); }); if (t > 0.4) s += T(14, 130, '发现：缓存没自动切换（白天修好了）', { s: 12, f: C.blue }); }
    else { s += T(14, 22, '凌晨3点，一台服务器真的挂了', { s: 12, w: 600, f: C.ink }); [0, 1, 2].forEach((i) => { const dead = i === 1 && t > 0.2; s += server(20 + i * 100, 40, `节点${i + 1}`, { w: 80, s: dead ? C.bad : C.ink, led: dead ? C.bad : C.ok }); }); if (t > 0.4) s += T(14, 130, '这时才发现缓存不会自动切换', { s: 12, f: C.badInk }); }
    if (t > 0.72) s += on ? pill(14, 182, '在可控的时候主动找弱点', true) : pill(14, 182, '弱点总在最坏的时候暴露', false);
    return s;
  } },

  'configuration-drift': { ab: AB, draw(t, on) {
    const drift = on ? 0 : seg(t, 0.1, 0.7);
    let s = T(14, 22, on ? '配置只从代码库下发' : '大家时不时上去手动改一下', { s: 12, w: 600, f: C.ink });
    [0, 1, 2].forEach((i) => { const x = 20 + i * 100, d = drift * (i + 1) / 3; s += server(x, 40, `机器${i + 1}`, { w: 80 }) + T(x + 40, 116, `内存 ${Math.round(4 + d * 12 * (i % 2 ? -0.3 : 1))}G`, { a: 'middle', c: 'mono', s: 11, f: d > 0.2 ? C.badInk : C.ink }) + T(x + 40, 132, `超时 ${Math.round(30 + d * 50 * (i - 1))}s`, { a: 'middle', c: 'mono', s: 11, f: d > 0.2 ? C.badInk : C.ink }); });
    if (t > 0.72) s += on ? pill(14, 182, '每台都和记录的一模一样', true) : pill(14, 182, '同一个服务三台机器三个样', false);
    return s;
  } },

  'infrastructure-as-code': { ab: ['手动点', '写成代码'], draw(t, on) {
    let s = '';
    if (!on) { s += box(14, 30, 140, 100, '', { r: 8 }) + T(24, 50, '云控制台', { s: 11.5, w: 600, f: C.ink }); ['点：新建服务器', '点：开放端口', '点：配数据库', '…还点了什么？'].forEach((l, i) => { if (t > 0.1 + i * 0.12) s += T(24, 72 + i * 16, l, { s: 10.5, f: i === 3 ? C.badInk : C.ink }); }); if (t > 0.6) s += T(170, 80, '再建一套？', { s: 12, f: C.badInk }) + T(170, 100, '没人记得全', { s: 12, f: C.badInk }); }
    else { s += box(14, 30, 140, 100, '', { r: 8, f: '#1f2128', s: '#1f2128' }); ['server "web" {', '  size = "2c4g"', '  port = 443', '}'].forEach((l, i) => { s += T(24, 54 + i * 18, l, { c: 'mono', s: 10.5, f: '#e9e7e0' }); }); if (t > 0.3) s += arrow(158, 80, 186, 80) + server(190, 30, '测试环境', { w: 100, h: 44 }) + server(190, 86, '线上环境', { w: 100, h: 44 }); }
    if (t > 0.72) s += on ? pill(14, 182, '一条命令建出一模一样的环境', true) : pill(14, 182, '环境靠回忆重建', false);
    return s;
  } },

  'immutable-infrastructure': { ab: ['原地修改', '整台替换'], draw(t, on) {
    let s = T(14, 22, '要给服务器升级一个依赖', { s: 12, w: 600, f: C.ink });
    if (!on) { s += server(110, 46, '服务器', { w: 100 }); ['打补丁', '改配置', '再打补丁'].forEach((l, i) => { if (t > 0.15 + i * 0.15) s += T(230, 60 + i * 18, l, { s: 11, f: C.badInk }); }); if (t > 0.6) s += T(14, 140, '用了一年，没人知道它现在是什么样', { s: 12, f: C.badInk }); }
    else { const k = seg(t, 0.3, 0.6); s += server(40, 46, 'v1', { w: 90, op: 1 - k }) + server(190, 46, 'v2（新镜像）', { w: 100, op: Math.max(0.2, k) }); if (t > 0.6) s += T(14, 140, '新镜像建好，切过去，旧的直接销毁', { s: 12, f: C.blue }); }
    if (t > 0.72) s += on ? pill(14, 182, '每台都是从镜像新建的，干干净净', true) : pill(14, 182, '机器越改越说不清', false);
    return s;
  } },
};
