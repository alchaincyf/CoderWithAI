// Cloudflare Pages 构建：导出纯静态站到 out/，再从 lib/redirects.mjs 生成 _redirects，并给带哈希的静态资源加长缓存。
import { execSync } from "node:child_process";
import fs from "node:fs";
import { REDIRECTS } from "../lib/redirects.mjs";

execSync("next build", { stdio: "inherit", env: { ...process.env, STATIC_EXPORT: "1" } });

// Cloudflare 建议无通配的规则排在前面（匹配更快）；两类规则之间互不重叠，排序不改变结果
const isStatic = ([from]) => !/[:*]/.test(from);
const ordered = [...REDIRECTS.filter(isStatic), ...REDIRECTS.filter((r) => !isStatic(r))];
fs.writeFileSync("out/_redirects", ordered.map(([from, to]) => `${from} ${to} 308`).join("\n") + "\n");
fs.writeFileSync("out/_headers", "/_next/static/*\n  Cache-Control: public, max-age=31536000, immutable\n");
console.log(`_redirects: ${REDIRECTS.length} 条`);
