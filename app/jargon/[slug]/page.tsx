import { notFound } from "next/navigation";
import Link from "next/link";
import { Crumbs } from "@/components/Heads";
import { Byline } from "@/components/AuthorCard";
import JargonScene from "@/components/JargonScene";
import SideRescue from "@/components/SideRescue";
import { TERMS, LAYERS, getTerm, siblings, neighbors, jHref } from "@/lib/jargon";
import { getScene, staticFrame } from "@/lib/jargon/scenes";
import { termHtml } from "@/lib/term";
import { SITE } from "@/lib/site";

export const dynamicParams = false;
export function generateStaticParams() { return TERMS.map((t) => ({ slug: t.slug })); }
export async function generateMetadata({ params }: { params: Promise<{ slug: string }> }) {
  const t = getTerm((await params).slug);
  if (!t) return {};
  const title = `${t.en}（${t.zh}）是什么？看图就懂`;
  const description = `${t.zh}（${t.en}）：${t.what}。什么时候用得上：${t.when}。附图解和一句能直接复制给AI的提示词。`;
  return { title, description, alternates: { canonical: jHref(t.slug) }, openGraph: { title, description, url: SITE.url + jHref(t.slug) } };
}

const UPDATED = "2026-12-04";

export default async function Page({ params }: { params: Promise<{ slug: string }> }) {
  const t = getTerm((await params).slug);
  if (!t) notFound();
  const L = LAYERS[t.layer - 1];
  const sc = getScene(t.slug);
  const sib = siblings(t);
  const { prev, next } = neighbors(t);
  const ld = { "@context": "https://schema.org", "@type": "DefinedTerm", name: `${t.en}（${t.zh}）`, description: t.what, inDefinedTermSet: { "@type": "DefinedTermSet", name: "CoderWithAI 行话图鉴", url: `${SITE.url}/jargon` } };
  return (
    <article>
      <script type="application/ld+json" dangerouslySetInnerHTML={{ __html: JSON.stringify(ld) }} />
      <header className="p-head jhead">
        <div className="wrap wide">
          <Crumbs items={[{ href: "/", label: "首页" }, { href: "/jargon", label: "行话图鉴" }, { href: `/jargon#layer-${L.n}`, label: L.name }, { label: t.en }]} />
          <span className="pill">行话图鉴：{L.name} · {t.cat}</span>
          <h1>{t.en}<small>{t.zh}</small></h1>
          <p className="sum">{t.what}</p>
          <Byline updated={UPDATED} />
        </div>
      </header>
      <div className="wrap wide l-grid jdetail">
        <div className="main-col">
          {sc && (
            <figure className="card jfig">
              <JargonScene slug={t.slug} layer={t.layer} ab={sc.ab} still={sc.still} initial={staticFrame(t.slug)} label={`${t.en}示意动画`} big />
              <figcaption>{sc.ab ? `点上面的「${sc.ab[0]}」「${sc.ab[1]}」对比着看，不点会自动来回切换。` : "看图：这个词说的就是图里这件事。"}</figcaption>
            </figure>
          )}
          <section className="sheet jsheet">
            <h2>什么时候用得上</h2>
            <p>{t.when}</p>
            {t.ask && (<>
              <h2>怎么用：复制给你的agent</h2>
              <p>把下面这段贴给Claude Code、Codex或者你用的任何agent，尖括号里的换成你自己的情况。</p>
              <div dangerouslySetInnerHTML={{ __html: termHtml({ kind: "prompt", text: t.ask, title: "对AI这样说", tag: "复制给agent", analytics: "prompt" }) }} />
            </>)}
            {t.confuse.length > 0 && (<>
              <h2>别搞混</h2>
              <div className="jconf">
                {t.confuse.map((c) => (
                  <div key={c.name} className="card">
                    {c.slug ? <Link href={jHref(c.slug)}><b>{c.name}</b></Link> : <b>{c.name}</b>}
                    <p>{c.text}</p>
                  </div>
                ))}
              </div>
            </>)}
          </section>
          {sib.length > 0 && (
            <div className="related">
              <h2>同一组的词：{t.cat}</h2>
              <div className="chiplinks">{sib.map((s) => <Link key={s.slug} className="chip" href={jHref(s.slug)}>{s.en}<span className="chip-n">&nbsp;{s.zh}</span></Link>)}</div>
            </div>
          )}
          <nav className="jpn" aria-label="上一个和下一个">
            {prev ? <Link className="card" href={jHref(prev.slug)}><small>上一个</small><b>{prev.en}</b><span>{prev.zh}</span></Link> : <span />}
            {next ? <Link className="card" href={jHref(next.slug)}><small>下一个</small><b>{next.en}</b><span>{next.zh}</span></Link> : <span />}
          </nav>
        </div>
        <aside className="l-side" aria-label="辅助信息">
          <div className="card sc">
            <h4>在图谱里</h4>
            <p className="sub">第{L.n}层「{L.name}」：{L.blurb}</p>
            <Link className="go" href={`/jargon#layer-${L.n}`}>看这一层的全部词</Link>
          </div>
          <div className="card sc">
            <h4>还没入门？</h4>
            <p className="sub">AI说的「终端」「API」「部署」还听不懂的话，先去<Link href="/words">人话词典</Link>。</p>
          </div>
          <SideRescue />
        </aside>
      </div>
    </article>
  );
}
