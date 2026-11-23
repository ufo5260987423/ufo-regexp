# ufo-regexp 性能报告

## 当前实测 · 2026-11-23

环境：Intel Core i7-8550U @ 1.80GHz、x86_64、Chez Scheme 10.4.1、
`--optimize-level 3`。原始命令和逐轮输出见
[results-2026-11-23.txt](results-2026-11-23.txt)；早期实验与历史数据见
[HISTORY.md](HISTORY.md)。

Scheme 基准每项预热后执行 30 次并报告单次 CPU 时间。下表取三次独立
运行的中位数，单位毫秒，越小越好。

### 运行时引擎与编译期宏

| 用例 | 运行时引擎 | 编译期宏 | 宏提速 |
|---|---:|---:|---:|
| 字面量搜索 | 0.100 | 0.100 | 1.0× |
| 字面量锚定搜索 | 0.233 | 0.167 | 1.4× |
| `\d+` 全文计数 | 1.500 | 0.300 | 5.0× |
| `[a-z]+` 全文计数 | 3.133 | 0.767 | 4.1× |
| 邮箱分组计数 | 9.733 | 2.200 | 4.4× |
| 邮箱分组并读取子匹配 | 10.433 | 2.200 | 4.7× |
| 反向引用计数 | 0.467 | 0.133 | 3.5× |
| Lookahead 计数 | 0.100 | 0.100 | 1.0× |

灾难性回溯用例 `(x+x+)+y` 在运行时引擎上约 213 ms 触发默认的
1000 万步保护。保护有效，但不等于算法上消除了指数回溯。

### 同机跨实现近似对照

| 用例 | 宏 codegen | PCRE2 | Python `re` | Java `regex` |
|---|---:|---:|---:|---:|
| 字面量搜索 | 0.100 | 0.003 | 0.018 | 0.059 |
| `\d+` 计数 | 0.300 | 0.779 | 2.566 | 0.528 |
| `[a-z]+` 计数 | 0.767 | 2.067 | 6.431 | 1.802 |
| 邮箱分组用例 | 2.200 | 0.533 | 1.158 | 0.547 |
| 反向引用计数 | 0.133 | 0.289 | 0.707 | 0.241 |
| Lookahead 计数 | 0.100 | 0.391 | 0.827 | 0.232 |

这些数字只用于判断量级，不是严格统一的性能竞赛：

- Scheme 取平均 CPU 时间，其他驱动取多轮最佳墙钟时间。
- PCRE2 预编译模式，Java 每次编译，Python 使用其内部正则缓存。
- 邮箱用例中 Scheme 的 email-read 路径读取子匹配；对照脚本保留各自
  原有操作，因此不能直接据此声明严格倍数。
- 宏路径只对宏展开期已知的字面量模式生效；变量模式使用运行时引擎。

当前结论是：字符类、反引用和 lookahead 的宏路径很有竞争力；复杂分组
仍是与 PCRE2 差距较大的场景；纯字面量搜索仍明显落后于原生优化实现。

## 本轮正确性与性能改动

- 修复全 Unicode 首字符集合合并时构造 `U+110000` 的错误。
- 修复宏路径懒惰有界量词忽略最小/最大次数的问题。
- 修复可选捕获、反引用与回溯恢复之间的语义差异。
- 反引用在首字符/nullable 分析中按可能为空处理，避免跳过合法匹配。
- 成功匹配复用现有组向量，减少一次结果向量分配。
- 仅重复或 lookaround 中的捕获保存完整旧状态；普通分组不再进行不必要的
  旧槽位保存/恢复。邮箱宏用例由本轮优化前约 2.9 ms 降至约 2.2 ms。
- 新增 256 组固定种子生成用例，同时验证运行时/宏等价性和 PCRE2
  共同语义子集。

## 复现

```sh
. .akku/bin/activate
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench-static.sps
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench.sps

# 对照实现
./benchmarks/bench-pcre2
python3 benchmarks/bench.py
javac benchmarks/Bench.java -d benchmarks
java -cp benchmarks Bench
```

重新构建 PCRE2 驱动（需要 PCRE2 开发文件）：

```sh
gcc -O3 $(pcre2-config --cflags) \
  -o benchmarks/bench-pcre2 benchmarks/bench-pcre2.c \
  $(pcre2-config --libs)
```
