import type { MetadataRoute } from "next";
import { getDocs, hrefOf, type Section } from "@/lib/content";
import { SITE } from "@/lib/site";
import { TERMS } from "@/lib/jargon";

export const dynamic = "force-static";

export default function sitemap(): MetadataRoute.Sitemap {
  const now = "2026-11-18";
  const fixed = ["", "/start", "/projects", "/fix", "/words", "/jargon", "/tools", "/brief", "/prompts", "/skills", "/about"].map((p) => ({
    url: SITE.url + p, lastModified: now, changeFrequency: "weekly" as const, priority: p === "" ? 1 : 0.8,
  }));
  const docs = (["path", "recipes", "fix", "words"] as Section[]).flatMap((s) =>
    getDocs(s).map((d) => ({ url: SITE.url + hrefOf(d), lastModified: d.updated, changeFrequency: "monthly" as const, priority: s === "path" ? 0.9 : 0.6 })),
  );
  const jargon = TERMS.map((t) => ({ url: `${SITE.url}/jargon/${t.slug}`, lastModified: "2026-12-04", changeFrequency: "monthly" as const, priority: 0.6 }));
  return [...fixed, ...docs, ...jargon];
}
