// 跳转规则唯一来源：next.config.ts 用它生成 Next 的 redirects；
// Cloudflare 静态版（npm run build:static）用它生成 out/_redirects。
// 裸域 → www 的 308 不在这里：Next 版写在 next.config.ts，Cloudflare 版由域名的重定向规则负责。

// 旧站（2024 版）的 31 门语言教程已下线：/Python/... 这类老链接统一跳到新的入口，避免死链
export const OLD_LANGS = [
  "Angular", "Bootstrap", "Cpp", "CSharp", "CSS", "Django", "Express.js", "Go", "Haskell", "HTML", "Java",
  "JavaScript", "Kotlin", "MATLAB", "MongoDB", "Next.js", "Node.js", "Perl", "PHP", "PostgreSQL", "Python",
  "R", "React", "Ruby", "Rust", "Scala", "SQL", "Swift", "TypeScript", "Vue.js", "C++", "C%23",
];

// source 用 Cloudflare _redirects 写法（:slug 占位、末尾 * 通配），全部为永久跳转
export const REDIRECTS = [
  ["/recipes", "/projects"],
  ["/recipes/:slug", "/projects/:slug"],
  ...OLD_LANGS.flatMap((l) => [
    [`/${l}`, "/legacy"],
    [`/${l}/*`, "/legacy"],
  ]),
  ["/tutorials/*", "/legacy"],
  ["/contact", "/about"],
];
