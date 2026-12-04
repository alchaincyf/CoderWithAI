// 第二层「怎么用」：复制给agent的提示词＋别搞混
export default {
  'hydration': { ask: `页面出来了但几秒内点不动，查一下hydration：首屏要下载、执行多少JavaScript才能水合完成？
把首屏用不到的组件改成延后加载，能做成纯静态的部分就不要水合。改完用Lighthouse对比TBT；INP用Chrome DevTools的Performance面板录一次真实点击，或接web-vitals库看用户数据。`, confuse: [['SSR / CSR / SSG', '决定页面在哪儿拼；水合是服务端拼好之后，浏览器再把交互接上的那一步。']] },
  'ssr-csr-ssg': { ask: `帮我选渲染方式：这是一个<内容站 / 后台管理系统 / 电商详情页>，在意<SEO / 首屏速度 / 实时数据>。
分别说说用SSG、SSR、CSR的利弊，给出推荐，并说明哪些页面适合用哪种。` },
  'code-splitting': { ask: `首次打开太慢，做code splitting：按路由拆包，首页只加载首页需要的代码，设置页、后台、编辑器这类重页面点进去再下载。
打包后列出每个包的大小，首页的JavaScript目标控制在200KB以内（压缩后）。`, confuse: [['tree shaking', '是在打包时删掉没用到的代码；代码分割是把要用的代码拆开按需下载。']] },
  'tree-shaking': { ask: `包体积太大，检查tree shaking有没有生效：哪些库是整包引入的？
改成按需引入（比如import { debounce } from 'lodash-es'），确认用的是ES Module版本。给我看改之前和改之后的体积分析图。`, confuse: [['code splitting', '把代码拆成多个包按需下载；摇树是把根本没用到的代码删掉。']] },
  'lazy-loading': { ask: `长页面加上lazy loading：首屏以外的图片用loading="lazy"，并写好宽高防止跳动；
评论区、地图这类重组件，滚动到附近再加载。首屏那张大图不要懒加载。` },
  'virtualization': { ask: `这个列表有上万行，滚动卡。做virtualization：只渲染可视区域加上下各几行，滚动时复用DOM。
行高不固定的话也要支持。改完告诉我页面里实际有多少个列表行的DOM节点。` },
  'reconciliation': { ask: `这个页面一处小改动就整体重渲染，按React的reconciliation规则查一下：列表的key是不是用了index、是不是每次渲染都新建对象和函数、状态是不是放得太高。
用React DevTools的Profiler录一次，告诉我哪些组件白白重渲染了。` },
  'single-source-of-truth': { ask: `购物车数量在顶栏和购物车页对不上。改成single source of truth：购物车数据只存在一个地方（一个store或服务端），
所有显示它的地方都从这里读，不许各自缓存一份。列出现在有哪些地方存了副本。`, confuse: [['derived state', '能算出来的值不要另外存，是单一数据源在组件内部的同一个道理。']] },
  'derived-state': { ask: `检查有没有不该存的derived state：总价、数量、筛选后的列表这类能从别的数据算出来的，删掉单独存的变量，改成每次渲染时计算。
算起来很贵的，用memo缓存，而不是另存一份手动同步。` },
  'stale-closure': { ask: `定时器和事件回调里读到的是旧值，排查stale closure：useEffect、setInterval、事件监听里引用的state是不是被当时的闭包锁住了。
改法：用函数式更新setCount(c => c + 1)，或者用ref保存最新值，并把依赖数组写对。修完写一个能复现旧问题的测试。` },
  'memoization': { ask: `这个计算很慢，而且经常用同样的参数重复调用，加memoization：相同输入直接返回上次的结果。
说明缓存的键是什么、什么时候失效、最多存多少条，别让缓存无限长大。`, confuse: [['cache invalidation', '记忆化最难的部分：输入没变但底层数据变了时，缓存要作废。']] },
  'offline-first': { ask: `把笔记功能改成offline-first：所有读写先落到本机数据库（IndexedDB），界面只读本地；
有网时在后台和服务器同步，同步失败自动重试。两台设备同时改同一条时怎么合并，先给我方案再写。`, confuse: [['CRDT', '多端离线改了之后自动合并的一类数据结构，离线优先常用到它。']] },
  'service-worker': { ask: `加一个service worker让网站断网也能打开：首页和静态资源用「先缓存、后台更新」策略，接口请求用「先网络、失败再用缓存」。
发新版本时旧缓存要清掉，并提示用户刷新。在开发者工具里切成离线测一遍。` },
  'cors': { ask: `浏览器控制台报CORS错误。先判断：这个接口是我们自己的，还是第三方的？
如果是自己的，在服务端返回Access-Control-Allow-Origin，只允许我们的域名，不要用*配合Cookie；
如果是第三方不允许跨域的，就由我们的服务端去请求，前端不直接调。` },
  'polyfill': { ask: `需要支持旧版浏览器<列出版本>。检查代码里用到的新API，哪些在这些浏览器上不存在，
只给缺的功能加polyfill，并按浏览器按需加载，别让新浏览器也下载一堆垫片。` },
  'critical-rendering-path': { ask: `优化critical rendering path：首屏需要的CSS内联进head，其余CSS异步加载；
所有script加defer，第三方脚本延后到页面可交互之后；字体用preload。改完对比First Contentful Paint。` },
  'core-web-vitals': { ask: `用Core Web Vitals给这个网站做体检：分别测手机端的LCP、INP、CLS，标出哪项不及格（LCP>2.5秒、INP>200毫秒、CLS>0.1）。
每项给出最可能的原因和改法，按收益排序，一项一项改，每改一项重测一次。`, confuse: [['layout shift', 'CLS这一项专门量的就是布局偏移。']] },
  'jank': { ask: `滚动时有jank。用浏览器Performance面板录一段滚动，找出超过16毫秒的帧，看是哪段脚本、样式计算还是重绘造成的。
动画只改transform和opacity，滚动监听改成被动监听或节流。` },
  'main-thread-blocking': { ask: `点按钮后要等一会才有反应，查main thread blocking：找出超过50毫秒的长任务。
重计算挪进Web Worker，或者拆成小块分批做；能延后的初始化放到空闲时间。改完用DevTools的Performance面板录一次点击，对比INP。` },
  'latency-vs-throughput': { ask: `我们说的「快」到底指哪种？分别量一下：单个请求从发出到返回要多久（latency），以及每秒最多能处理多少请求（throughput）。
告诉我现在的瓶颈在哪一个，优化方向不一样。` },
  'tail-latency-p99': { ask: `接口平均很快，但总有人说卡。把监控从平均值改成看分位数：p50、p95、p99分别是多少。
找出p99那些慢请求有什么共同点（某个用户、某种参数、某个时间段），先解决它们。` },
  'cold-start': { ask: `云函数第一次调用特别慢，测一下cold start：冷启动和热启动分别多少毫秒。
减小部署包、把初始化挪到真正需要时再做；如果对延迟敏感，配置最少保留1个常驻实例，告诉我每月大概多花多少钱。` },
  'hot-path': { ask: `先找hot path：统计哪些函数、接口被调用得最多、总耗时最长，列出前5名。
只优化这几段，其他代码保持原样。每改一处都给出优化前后的耗时。`, confuse: [['premature optimization', '没测就去优化，往往改的不是热路径。']] },
  'n-plus-1-query': { ask: `检查文章列表接口有没有N+1查询：列出这个页面一次请求一共查了几次数据库。
如果是1+N次，改成JOIN或者用IN一次批量查出作者，改完再数一遍查询次数给我看。`, confuse: [['batching', '批处理是解法之一：把N次查询攒成一次。']] },
  'premature-optimization': { ask: `先别优化。这段代码现在有没有性能问题？请先实际测量，给我数据，再决定要不要改。
没有测出瓶颈的地方，保持最简单的写法，不要加缓存和复杂结构。`, confuse: [['profiling', '测量的办法：先剖析，再优化。']] },
  'profiling': { ask: `做一次profiling：用真实数据跑这个慢的流程，列出每个函数的耗时和调用次数，按总耗时排序。
只告诉我前3个瓶颈和你建议怎么改，先别动代码。` },
  'flame-graph': { ask: `生成这个接口的flame graph（火焰图），告诉我最宽的那几段是什么函数、为什么这么耗时。
截图里标出你说的位置，并解释怎么从火焰图读出瓶颈。` },
  'backpressure': { ask: `消息队列越积越多，加backpressure：消费者处理不过来时，让生产者降速或暂停，而不是无限往队列里塞。
设定队列长度上限，到上限时怎么处理（等待、丢弃最旧的、拒绝新的），先给我选项再写。` },
  'cache-invalidation': { ask: `改了数据但页面不更新，梳理cache invalidation：列出所有缓存层（浏览器、CDN、服务端、数据库查询缓存），
每层写清缓存什么、多久过期、数据变化时怎么作废。改数据的地方统一触发对应缓存的删除。` },
  'cache-stampede': { ask: `热门数据缓存一过期，数据库就被打挂，防cache stampede：
同一个键过期时只允许一个请求去重建（加锁或single flight），其他请求先返回旧值；过期时间加随机偏移，避免大量键同时过期。`, confuse: [['thundering herd', '更通用的说法：一个事件同时唤醒一大群等待者。缓存击穿是它在缓存上的一种表现。']] },
  'thundering-herd': { ask: `服务一恢复就又被打挂，是thundering herd：所有客户端在同一时刻重连、重试。
客户端重试加指数退避和随机抖动；服务端恢复时逐步放量。说明现在的重试逻辑在哪，怎么改。`, confuse: [['jitter', '给重试时间加随机数，是避免惊群的常用办法。']] },
  'memory-leak': { ask: `App开久了越来越卡，排查memory leak：反复打开关闭同一个页面10次，对比前后的内存快照，找出没被释放的对象。
重点查没移除的事件监听、没清理的定时器、全局缓存和闭包引用。` },
  'big-o': { ask: `数据一多就慢，分析这段代码的Big-O：现在是什么复杂度？数据量从1000到10万时耗时怎么增长？
如果有嵌套循环，能不能用哈希表把O(n²)降到O(n)。用两组数据量实测验证。` },
  'amortized': { ask: `这个操作偶尔很慢，帮我判断是不是amortized的情况：大多数时候很快，偶尔一次扩容或整理很慢。
算一下平均每次的成本；如果偶尔的那次慢到影响用户，考虑预分配容量或把整理挪到后台。` },
  'batching': { ask: `前端一次发了几十个小请求，改成batching：在50毫秒内的请求攒成一个批量请求，服务端批量处理后一起返回。
批量大小设上限，单个失败不能拖累整批。` },
  'connection-pooling': { ask: `并发一上来就报数据库连接数用尽。检查有没有用connection pooling：连接池大小设多少、空闲连接多久回收、拿不到连接时等多久。
Serverless环境下每个实例都会建连接，考虑用数据库代理。` },
  'load-shedding': { ask: `大促时流量会翻几倍，设计load shedding：系统负载超过阈值时，优先保住支付和下单，
推荐、评论这类次要请求直接返回「稍后再试」或降级内容。列出每个接口的优先级。`, confuse: [['rate limiting', '限流是按人或按接口限制次数；主动降载是整体扛不住时挑着丢。']] },
};
