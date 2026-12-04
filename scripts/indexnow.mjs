// 把线上 sitemap 里的网址推给 IndexNow（Bing、Yandex、Seznam 等共用）。
// 用法：node scripts/indexnow.mjs            推送全部
//       node scripts/indexnow.mjs /insights/  只推路径包含该片段的网址
// 密钥文件在 public/<KEY>.txt，内容就是密钥本身。
const HOST = 'www.coderwithai.top';
const KEY = 'c1739475682f52a21f09a95145e6fb28';
const filter = process.argv[2] || '';

const xml = await (await fetch(`https://${HOST}/sitemap.xml`)).text();
const urls = [...xml.matchAll(/<loc>([^<]+)<\/loc>/g)].map(m => m[1]).filter(url => url.includes(filter));
if (!urls.length) throw new Error('sitemap 里没有匹配的网址');

for (let i = 0; i < urls.length; i += 10000) {
  const res = await fetch('https://api.indexnow.org/indexnow', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json; charset=utf-8' },
    body: JSON.stringify({ host: HOST, key: KEY, keyLocation: `https://${HOST}/${KEY}.txt`, urlList: urls.slice(i, i + 10000) }),
  });
  console.log(`IndexNow ${res.status} ${res.statusText}：${Math.min(urls.length - i, 10000)} 个网址`);
}
