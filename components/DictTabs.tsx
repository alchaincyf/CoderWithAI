import Link from "next/link";

// 人话词典 ↔ 行话图鉴 的分页切换（两页页头里都放）
export default function DictTabs({ here, words, jargon }: { here: "words" | "jargon"; words: number; jargon: number }) {
  return (
    <nav className="dtabs" aria-label="词典分页">
      <Link href="/words" aria-current={here === "words" ? "page" : undefined}><b>人话词典</b><span>{words}个入门词：AI说的话听不懂时查</span></Link>
      <Link href="/jargon" aria-current={here === "jargon" ? "page" : undefined}><b>行话图鉴</b><span>{jargon}个进阶词：想要得更准时查</span></Link>
    </nav>
  );
}
