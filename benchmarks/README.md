# ufo-regexp 宏后端性能报告

## 当前实测 · 2026-11-25

环境：Intel Core i7-8550U @ 1.80GHz、x86_64、Chez Scheme 10.4.1、
`--optimize-level 3`。原始逐轮输出见
[results-2026-11-25.txt](results-2026-11-25.txt)。

**当前项目只有宏展开期编译后端。**运行时 CPS、动态模式回退和可选 NFA
已删除，因此本报告不再包含“Scheme 运行时”或 NFA 数据。
[HISTORY.md](HISTORY.md) 仅是旧架构档案，不代表现有代码。

下表取三轮中位数，单位毫秒，越小越好。Scheme 报告 CPU 时间；其他驱动
沿用各自的多轮墙钟测量。短用例受计时粒度影响，跨语言数字只用于判断量级。
所有正常匹配用例都校验结果数量，避免把无匹配误当成匹配成功。

旧报告的 Scheme 邮箱和 lookahead 输入因字符反转而没有匹配，已废弃。
当前驱动同时保留正常输入和独立的对抗性无匹配输入；反引用文本也统一为
`word word `。分组位置读取在各实现中都读取第一个捕获组的起止位置，不把
“只计数”或“构造子串”混为一谈。

## 跨语言对照

| 用例 | Scheme 宏 | PCRE2 | PCRE2 JIT | Python `re` | Java `regex` |
|---|---:|---:|---:|---:|---:|
| 字面量搜索 | 0.033 | **0.003** | 0.006 | 0.018 | 0.072 |
| `\d+` 计数 | **0.233** | 0.864 | 0.306 | 2.611 | 0.675 |
| `[a-z]+` 计数 | **0.567** | 2.524 | 0.857 | 6.030 | 2.332 |
| 邮箱分组位置读取，3000 次匹配 | 0.433 | 0.503 | **0.148** | 1.741 | 0.626 |
| 邮箱对抗输入，0 次匹配 | **0.100** | 3.851 | 0.114 | 3.754 | 6.910 |
| 反向引用计数，2000 次匹配 | 0.133 | 0.301 | **0.106** | 0.791 | 0.339 |
| Lookahead 计数，3000 次匹配 | 0.200 | 0.411 | **0.130** | 0.896 | 0.277 |

当前结论：Scheme 宏在 `\d+` 和 `[a-z]+` 上领先；PCRE2 JIT 在邮箱分组、
反引用和 lookahead 上领先。对抗性无匹配的 0.100 / 0.114 ms 属于同一量级。
普通 PCRE2 的短字面量搜索仍略快于 JIT，JIT 并非在所有场景都占优。

PCRE2 和 PCRE2 JIT 共用相同模式、输入、结果校验和预编译流程，分别调用
`pcre2_match` 与 `pcre2_jit_match`；JIT 编译在计时前完成且所有模式编译成功。
Python 使用正则缓存，Java 驱动包含编译成本。计时方式和校验成本并非完全一致，
不据此声称严格倍数关系。

## 宏 API 与代码生成专项

| 场景 | 当前 |
|---|---:|
| `rx-fold` 邮箱计数 | 0.210 ms |
| 轻量 `rx-count` 邮箱计数 | 0.210 ms |
| 静态对象 + 普通 `regexp-fold` | 0.380 ms |
| 忽略 match 的分组 `rx-fold` | 0.180 ms |
| full / 专用 boolean，100KB 无匹配 | 0.410 / 0.407 ms |
| full / 捕获擦除，分组无匹配 | 0.403 / 0.400 ms |
| `rx-fold` / `rx-count` 纯字面量 | 0.390 / 0.370 ms |
| 字面量 alternation，4000 次匹配 | 0.133 ms |
| `rx-replace-all`，无捕获模板 | 0.340 ms |
| 静态对象 `regexp-replace-all` | 0.500 ms |
| `rx-split` | 0.110 ms |
| lexer 普通文本 | 2.050 ms |
| lexer 关键字密集文本 | 2.550 ms |
| DFA `(a|aa)+b|c`，20000 个 `a` 无匹配 | 0.133 ms |
| `\p{Script=Greek}+`，5000 次匹配 | 0.700 ms |
| 固定 lookbehind，3000 次匹配 | 0.167 ms |
| `(?i)needle`，100KB 命中搜索 | 0.200 ms |
| 条件分组，3000 次匹配 | 0.167 ms |
| 递归平衡括号，1000 次匹配 | 0.200 ms |
| PRUNE，1000 次匹配 | 0.067 ms |

DFA 在展开期确定化并生成 Scheme 分支，不运行 Pike NFA。当前只接管符合
条件的复杂正则布尔查询；完整捕获仍使用普通生成匹配器。Unicode 大字符类
使用排序区间二分查找，属性表来自 Unicode 15.1.0。

忽略 match 对象的直接 lambda 回调会在展开期选择 span 搜索器，不构造完整
match 对象。span 搜索器将起点写入整个操作复用的单元素向量，只返回终点，
不再为每次匹配构造 `(start . end)`。专项测量中，`rx-count` 的 100 轮分配
从约 4.8 MB 降至 1.6 KB。

流式 replace-all 直接写文本区间，避免逐段 `substring`、反向片段列表和最终
拼接。引入 span/start-box 协议后，流式版本将 100 轮分配从约 47.2 MB 降至
17.0 MB；普通静态对象路径采用相同策略。

## 邮箱与捕获分解

| 场景 | 当前 |
|---|---:|
| 无分组 `rx-fold`，3000 次匹配 | 0.200 ms |
| 忽略 match 的分组 `rx-fold` | 0.167 ms |
| 读取分组位置 | 0.400 ms |
| 构造分组子串 | 0.500 ms |
| 无分组，对抗性无匹配 | 0.100 ms |
| 有分组，对抗性无匹配 | 0.067 ms |
| 反引用 | 0.133 ms |
| Lookahead | 0.167 ms |

跨捕获组的字符/字符类贪婪重复，在组外字面量首字符与重复集合互斥时，
生成无逐端点回溯的扫描路径。正常和对抗输入分别测量，避免用无匹配数据
评估正常捕获成本。

## 字面量搜索

| 场景 | 宏路径 | 朴素 Scheme 参考搜索 |
|---|---:|---:|---:|
| `needle`，命中 | 0.037 ms | 0.140 ms |
| 16 字符字面量，命中 | 0.020 ms | 0.140 ms |
| `needle`，100KB 无匹配 | 0.077 ms | 0.273 ms |
| `aaaaab`，高度重复文本 | 0.227 ms | 0.737 ms |
| 周期病态模式，100KB 无匹配 | 0.917 ms | — |

普通路径使用 BMH，候选前缀检查超过工作量预算后切换 KMP。运行时不再
编译正则；BMH/KMP 表和模式专用结果代码都在宏展开期准备。线性回退针对
字面量及其前缀查找，不限制后续正则部分的回溯成本。字面量无匹配路径零分配，
本轮没有保留缺乏收益证据的热循环改写。

## 正确性验收与复现

当前测试共 **6104 项**：335 项公共宏 API、685 项宏专项、5084 项生成式
断言；另有 **715 组完整匹配 + 715 组布尔查询独立 PCRE2 差分**，全部通过。

```sh
sh run-tests.sh

. .akku/bin/activate
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench-static.sps
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench-literal.sps
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench-api.sps

./benchmarks/bench-pcre2
./benchmarks/bench-pcre2-jit
./benchmarks/bench-c
python3 benchmarks/bench.py
javac -d benchmarks benchmarks/Bench.java
java -cp benchmarks Bench
```
