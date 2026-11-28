import type { NextConfig } from "next";
import { REDIRECTS } from "./lib/redirects.mjs";

// STATIC_EXPORT=1（npm run build:static）时导出纯静态站到 out/，部署在 Cloudflare；跳转改由 out/_redirects 承担
const staticExport = process.env.STATIC_EXPORT === "1";

// _redirects 写法 → Next 写法：末尾 * 换成 :path*，正则特殊字符（C++ 的 +）转义
const toNext = (p: string) => p.replace(/\*$/, ":path*").replace(/\+/g, "\\+");

const nextConfig: NextConfig = {
  poweredByHeader: false,
  images: { unoptimized: true },
  ...(staticExport
    ? { output: "export" as const }
    : {
        async redirects() {
          return [
            // 主网址唯一：裸域一律 308 到 www
            { source: "/:path*", has: [{ type: "host" as const, value: "coderwithai.top" }], destination: "https://www.coderwithai.top/:path*", permanent: true },
            ...REDIRECTS.map(([source, destination]) => ({ source: toNext(source), destination, permanent: true })),
          ];
        },
      }),
};

export default nextConfig;
