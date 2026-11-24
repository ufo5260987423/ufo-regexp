# ufo-regexp 宏后端性能报告

## 当前实测 · 2026-11-24

环境：Intel Core i7-8550U @ 1.80GHz、x86_64、Chez Scheme 10.4.1、
`--optimize-level 3`。原始逐轮输出见
[results-2026-11-24.txt](results-2026-11-24.txt)。

**当前项目只有宏展开期编译后端。**运行时 CPS、动态模式回退和可选 NFA
已删除，因此本报告不再包含“Scheme 运行时”或 NFA 数据。
[HISTORY.md](HISTORY.md) 仅是旧架构档案，不代表现有代码。

下表取三轮中位数，单位毫秒，越小越好。Scheme 报告 CPU 时间；其他驱动
沿用各自的多轮墙钟测量。短用例受计时粒度影响，跨语言数字只用于判断量级。

## 跨语言对照

| 用例 | Scheme 宏 | PCRE2 | Python `re` | Java `regex` |
|---|---:|---:|---:|---:|
| 字面量搜索 | 0.067 | **0.003** | 0.020 | 0.075 |
| `\d+` 计数 | **0.433** | 0.916 | 2.901 | 0.671 |
| `[a-z]+` 计数 | **1.333** | 2.067 | 7.336 | 2.264 |
| 邮箱分组读取 | 2.300 | **0.551** | 1.293 | 0.683 |
| 反向引用计数 | **0.200** | 0.302 | 0.788 | 0.274 |
| Lookahead 计数 | **0.100** | 0.401 | 0.918 | 0.262 |

当前结论：Scheme 宏在 `\d+`、`[a-z]+`、反引用和 lookahead 上领先；
PCRE2 在字面量搜索和邮箱分组上领先。邮箱仍是主要短板，本轮约为 PCRE2
的 4.2 倍耗时。

PCRE2 使用预编译模式并启用 `PCRE2_MULTILINE`，Python 使用正则缓存，Java
驱动包含编译成本。邮箱的捕获读取操作未在所有驱动中严格统一，不据此
声称严格倍数关系。

## 宏 API 与代码生成专项

| 场景 | 当前 |
|---|---:|
| full `rx-fold` 邮箱计数 | 1.890 ms |
| 轻量 `rx-count` 邮箱计数 | 1.290 ms |
| 静态对象 + 普通 `regexp-fold` | 2.220 ms |
| 完全内联 `rx-fold` 分组 | 2.160 ms |
| full / 专用 boolean，100KB 无匹配 | 0.520 / 0.460 ms |
| full / 捕获擦除，分组无匹配 | 0.450 / 0.450 ms |
| full fold / `rx-count` 纯字面量 | 0.680 / 0.430 ms |
| `rx-replace-all`，无捕获模板 | 1.460 ms |
| `rx-split` | 0.130 ms |
| lexer 普通文本 | 2.440 ms |
| lexer 关键字密集文本 | 2.980 ms |

boolean/count 只保留反引用实际读取的捕获；replace/split 按模板需求选择
full 或 span；纯字面量经 BMH/KMP 验证后不重复扫描。捕获擦除在独立分组
无匹配用例中没有稳定提速，因此不据此宣称收益。

普通 API 在字面量形式下同样走宏后端。静态 `regexp-obj` 保留普通对象
调用开销，完全内联的 `rx-fold` 则把循环也展开到调用点。

## 字面量搜索

| 场景 | 宏路径 | 朴素 Scheme 参考搜索 |
|---|---:|---:|
| `needle`，命中 | 0.060 ms | 0.170 ms |
| 16 字符字面量，命中 | 0.023 ms | 0.180 ms |
| `needle`，100KB 无匹配 | 0.100 ms | 0.350 ms |
| `aaaaab`，高度重复文本 | 0.287 ms | 0.910 ms |
| 周期病态模式，100KB 无匹配 | 1.223 ms | — |

普通路径使用 BMH，候选前缀检查超过工作量预算后切换 KMP。运行时不再
编译正则；BMH/KMP 表和模式专用结果代码都在宏展开期准备。线性回退针对
字面量及其前缀查找，不限制后续正则部分的回溯成本。

## 正确性验收与复现

当前测试共 **5738 项**：239 项公共宏 API、644 项宏专项、4855 项生成式
断言；另有 **640 组独立 PCRE2 差分**，全部通过。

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
python3 benchmarks/bench.py
java -cp benchmarks Bench
```
