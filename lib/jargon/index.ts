// 行话图鉴的数据入口：词条（data-N）＋提示词（ask-N）＋分类（cats.json）合成一份，只在服务端用。
import d1 from "./data-1.mjs";
import d2 from "./data-2.mjs";
import d3 from "./data-3.mjs";
import d4 from "./data-4.mjs";
import d5 from "./data-5.mjs";
import a1 from "./ask-1.mjs";
import a2 from "./ask-2.mjs";
import a3 from "./ask-3.mjs";
import a4 from "./ask-4.mjs";
import a5 from "./ask-5.mjs";
import cats from "./cats.json";

export interface JLayer { n: number; name: string; sub: string; blurb: string }
export interface JConfuse { name: string; text: string; slug?: string }
export interface JTerm {
  slug: string; en: string; zh: string; layer: number; cat: string; what: string; when: string; star?: boolean;
  ask?: string; confuse: JConfuse[];
}

export const LAYERS: JLayer[] = [
  { n: 1, name: "摸得到的", sub: "手感、动效、交互", blurb: "用户用手指和眼睛直接感觉到的东西。说不清「哪里不爽」的时候，词多半在这一层。" },
  { n: 2, name: "屏幕背后", sub: "前端、性能", blurb: "页面怎么拼出来、为什么慢。用户只觉得「卡」，原因在这一层。" },
  { n: 3, name: "看不见的后台", sub: "后端、数据、并发", blurb: "钱扣了几次、数据对不对、两个人同时操作会怎样。出事最贵的一层。" },
  { n: 4, name: "让它不坏", sub: "可靠性、安全、测试", blurb: "上线以后怎么不出事、出了事怎么快点好。AI写完代码，用这一层的词去检查。" },
  { n: 5, name: "地基", sub: "架构、语言、逻辑、协作、AI工程", blurb: "代码怎么组织、团队怎么协作、跟AI一起干活要注意什么。" },
];

type Raw = { slug: string; en: string; zh: string; cat: string; what: string; when: string; star?: boolean };
type Ask = Record<string, { ask?: string; confuse?: [string, string][] }>;
const RAW: Raw[][] = [d1, d2, d3, d4, d5] as Raw[][];
const ASK: Ask[] = [a1, a2, a3, a4, a5] as unknown as Ask[];

const norm = (s: string) => s.toLowerCase().replace(/[’']/g, "").replace(/\s+/g, " ").trim();
const all: JTerm[] = RAW.flatMap((list, i) => list.map((r) => ({ ...r, layer: i + 1, ask: ASK[i][r.slug]?.ask, confuse: [] as JConfuse[] })));
const byName = new Map<string, JTerm>();
for (const t of all) { byName.set(norm(t.en), t); for (const part of t.en.split(/\s*\/\s*|\s+vs\s+/)) if (!byName.has(norm(part))) byName.set(norm(part), t); }
for (const t of all) {
  const raw = ASK[t.layer - 1][t.slug]?.confuse ?? [];
  t.confuse = raw.map(([name, text]) => ({ name, text, slug: byName.get(norm(name))?.slug })).filter((c) => c.slug !== t.slug);
}

export const TERMS = all;
export const CATS = (cats as [number, string, string][]).map(([layer, code, name]) => ({ layer, code, name }));
export const getTerm = (slug: string) => all.find((t) => t.slug === slug);
export const jHref = (slug: string) => `/jargon/${slug}`;
export const siblings = (t: JTerm) => all.filter((x) => x.cat === t.cat && x.slug !== t.slug);
export function neighbors(t: JTerm) {
  const i = all.indexOf(t);
  return { prev: all[i - 1], next: all[i + 1] };
}
