// 服务端用：按 slug 取场景，画首屏静态帧（没有 JS、减少动效、搜索引擎看到的都是这一帧）
import s1 from "./scenes-1.mjs";
import s2 from "./scenes-2.mjs";
import s3 from "./scenes-3.mjs";
import s4 from "./scenes-4.mjs";
import s5 from "./scenes-5.mjs";

export interface Scene { ab?: [string, string]; still?: boolean; draw: (t: number, on: boolean) => string }
const ALL: Record<string, Scene> = { ...s1, ...s2, ...s3, ...s4, ...s5 } as unknown as Record<string, Scene>;
export const STILL_T = 0.92;
export const getScene = (slug: string) => ALL[slug];
export function staticFrame(slug: string) {
  const s = ALL[slug];
  if (!s) return "";
  try { return s.draw(STILL_T, true); } catch { return ""; }
}
