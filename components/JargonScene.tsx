"use client";
import { useEffect, useRef, useState } from "react";

// 行话图鉴的场景图：服务端先给一帧静态图，浏览器里再按层懒加载场景函数让它动起来。
// 有对照的场景在「没有它 / 有了它」之间每轮自动切换；用户点了就停在他选的那一边。
type Scene = { ab?: [string, string]; still?: boolean; draw: (t: number, on: boolean) => string };
type Mod = { default: Record<string, Scene> };
const LOAD: Record<number, () => Promise<Mod>> = {
  1: () => import("@/lib/jargon/scenes-1.mjs") as unknown as Promise<Mod>,
  2: () => import("@/lib/jargon/scenes-2.mjs") as unknown as Promise<Mod>,
  3: () => import("@/lib/jargon/scenes-3.mjs") as unknown as Promise<Mod>,
  4: () => import("@/lib/jargon/scenes-4.mjs") as unknown as Promise<Mod>,
  5: () => import("@/lib/jargon/scenes-5.mjs") as unknown as Promise<Mod>,
};
const LOOP = 3800, STILL_T = 0.92;

export default function JargonScene({ slug, layer, ab, still, initial, label, big = false }: {
  slug: string; layer: number; ab?: [string, string]; still?: boolean; initial: string; label: string; big?: boolean;
}) {
  const box = useRef<HTMLDivElement>(null);
  const svg = useRef<SVGSVGElement>(null);
  const bar = useRef<HTMLElement>(null);
  const [on, setOn] = useState(true);
  const st = useRef({ on: true, pinned: false, t0: 0, scene: null as Scene | null, run: false, raf: 0, reduce: false });

  useEffect(() => {
    const s = st.current;
    let alive = true;
    s.reduce = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    const paint = (t: number) => { if (s.scene && svg.current) svg.current.innerHTML = s.scene.draw(t, s.on); if (bar.current) bar.current.style.width = `${t * 100}%`; };
    const frame = (now: number) => {
      if (!s.run || !alive) return;
      let e = (now - s.t0) / LOOP;
      if (e >= 1) { if (ab && !s.pinned) { s.on = !s.on; setOn(s.on); } s.t0 = now; e = 0; }
      paint(e);
      s.raf = requestAnimationFrame(frame);
    };
    const start = () => { if (s.run || s.reduce || still || !s.scene) return; s.run = true; s.t0 = performance.now(); s.raf = requestAnimationFrame(frame); };
    const stop = () => { s.run = false; cancelAnimationFrame(s.raf); };
    let visible = false;
    LOAD[layer]?.().then((m) => {
      if (!alive) return;
      s.scene = m.default[slug] ?? null;
      if (!s.scene || still || s.reduce) return;
      if (ab) { s.on = false; setOn(false); }
      if (visible) start();
    });
    const io = new IntersectionObserver(([en]) => { visible = en.isIntersecting; if (visible) start(); else stop(); }, { rootMargin: "80px" });
    if (box.current) io.observe(box.current);
    return () => { alive = false; stop(); io.disconnect(); };
  }, [slug, layer, ab, still]);

  const pick = (v: boolean) => {
    const s = st.current;
    s.on = v; s.pinned = true; setOn(v);
    if (s.reduce || still || !s.run) { if (s.scene && svg.current) svg.current.innerHTML = s.scene.draw(STILL_T, v); }
    else s.t0 = performance.now();
  };

  return (
    <div className={`jstage${big ? " big" : ""}`} ref={box}>
      {ab && (
        <div className="jab" role="group" aria-label="对比">
          <button type="button" aria-pressed={!on} onClick={() => pick(false)}>{ab[0]}</button>
          <button type="button" className="on" aria-pressed={on} onClick={() => pick(true)}>{ab[1]}</button>
        </div>
      )}
      <svg ref={svg} className="jsc" viewBox="0 0 320 190" role="img" aria-label={label} dangerouslySetInnerHTML={{ __html: initial }} />
      {big && !still && <div className="jscrub" aria-hidden="true"><i ref={bar} /></div>}
    </div>
  );
}
