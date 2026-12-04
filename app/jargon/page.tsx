import type { Metadata } from "next";
import Link from "next/link";
import Mk from "@/components/Mk";
import DictTabs from "@/components/DictTabs";
import JargonScene from "@/components/JargonScene";
import { getDocs } from "@/lib/content";
import { TERMS, LAYERS, CATS, getTerm, jHref } from "@/lib/jargon";
import { getScene, staticFrame } from "@/lib/jargon/scenes";
import { COPY_SVG } from "@/lib/term";

export const metadata: Metadata = {
  title: "行话图鉴：301个工程师行话，看图就懂，复制就能用",
  description: "coyote time、防抖、幂等、竞态条件、金丝雀发布……301个软件工程师天天用、圈外人没听过的词。每个词一张会动的图，一句复制给AI的话。",
  alternates: { canonical: "/jargon" },
};

const FEATURED = ["coyote-time", "optimistic-ui", "n-plus-1-query", "idempotency", "prompt-injection", "sycophancy"];

export default function Page() {
  const words = getDocs("words").length;
  const feat = FEATURED.map(getTerm).filter((t) => t && getScene(t.slug));
  return (<>
    <header className="p-head">
      <div className="wrap wide">
        <span className="pill plain">行话图鉴 · {TERMS.length}个词</span>
        <h1>知道<Mk k="u">这个词</Mk>，<br />才要得到这个东西。</h1>
        <p className="sum">AI什么都能做，前提是你说得出来。这里收了{TERMS.length}个软件工程师天天用、圈外人没听过的词：每个词一张会动的图，拨一下看「没有它」和「有了它」差在哪；再复制一句现成的话，粘给你的agent。</p>
        <p className="jq">起因是lauren（@poteto）的一句话：<i>learn new words. you can only ask for what you can imagine.</i></p>
        <DictTabs here="jargon" words={words} jargon={TERMS.length} />
      </div>
    </header>
    <div className="wrap wide jwrap">
      <section className="jfeat" aria-label="先拨一拨">
        <h2>先拨一拨<small>看懂一个词，只要几秒</small></h2>
        <div className="jgrid">
          {feat.map((t) => { const sc = getScene(t!.slug)!; return (
            <article key={t!.slug} className="card jcard">
              <JargonScene slug={t!.slug} layer={t!.layer} ab={sc.ab} still={sc.still} initial={staticFrame(t!.slug)} label={`${t!.en}示意动画`} />
              <div className="jtx">
                <Link href={jHref(t!.slug)} className="jname"><b>{t!.en}</b><span>{t!.zh}</span></Link>
                <p>{t!.what}</p>
                <div className="juse"><p><b>用在：</b>{t!.when}</p>
                  {t!.ask && <span data-copy data-kind="prompt" data-text={t!.ask}><button type="button" className="copy-btn jcp" dangerouslySetInnerHTML={{ __html: `${COPY_SVG}<span>复制提示词</span>` }} /></span>}
                </div>
              </div>
            </article>); })}
        </div>
      </section>
      <section className="jmap" aria-label="全部词">
        <h2>全部{TERMS.length}个词<small>越往下离屏幕越远，也越难靠「感觉」描述</small></h2>
        <div className="jstrata">
          {LAYERS.map((L) => (
            <section key={L.n} className={`jband l${L.n}`} id={`layer-${L.n}`}>
              <div className="jgut"><b>{L.name}</b><span>{L.sub}</span><em>{TERMS.filter((t) => t.layer === L.n).length}个词</em><p>{L.blurb}</p></div>
              <div className="jbody">
                {CATS.filter((c) => c.layer === L.n).map((c) => (
                  <div key={c.name} className="jcat" id={`cat-${c.code}`}>
                    <h3>{c.name}</h3>
                    <div className="jtiles">
                      {TERMS.filter((t) => t.cat === c.name && t.layer === L.n).map((t) => (
                        <Link key={t.slug} href={jHref(t.slug)} className="jtile" title={t.what}>{t.en}<small>{t.zh}</small></Link>
                      ))}
                    </div>
                  </div>
                ))}
              </div>
            </section>
          ))}
        </div>
      </section>
      <section className="jhow">
        <h2>怎么用这份图鉴</h2>
        <ol>
          <li><b>不用背。</b>说不清想要什么的时候，按层找：问题出在手感、体验、后台、可靠性还是结构上。</li>
          <li><b>找到词，直接写进提示词。</b>「加hitstop」比「打击感强一点」能要到确定的东西。每个词页里都有一句可以直接复制的话。</li>
          <li><b>第三、四层的词，多用来检查。</b>AI写完代码后问一句：「这段幂等吗？」「有没有竞态？」「空列表会不会空真？」</li>
        </ol>
      </section>
    </div>
  </>);
}
