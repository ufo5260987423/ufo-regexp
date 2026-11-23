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
| 字面量搜索 | 0.067 | 0.033 | 2.0× |
| 字面量锚定搜索 | 0.033 | 0.033 | 1.0× |
| `\d+` 全文计数 | 1.500 | 0.333 | 4.5× |
| `[a-z]+` 全文计数 | 3.167 | 0.800 | 4.0× |
| 邮箱分组计数 | 9.933 | 2.200 | 4.5× |
| 邮箱分组并读取子匹配 | 10.167 | 2.100 | 4.8× |
| 反向引用计数 | 0.433 | 0.133 | 3.3× |
| Lookahead 计数 | 0.100 | 0.067 | 1.5× |

灾难性回溯用例 `(x+x+)+y` 现在通过必需字符 `y` 的预检直接失败，
低于当前约 0.033 ms 的计时粒度，不再进入指数回溯。这针对可证明
缺少必需字符的失败路径，不代表一般回溯已变成线性算法。

### 同机跨实现近似对照

| 用例 | 宏 codegen | PCRE2 | Python `re` | Java `regex` |
|---|---:|---:|---:|---:|
| 字面量搜索 | 0.033 | 0.002 | 0.015 | 0.055 |
| `\d+` 计数 | 0.333 | 0.688 | 2.090 | 0.496 |
| `[a-z]+` 计数 | 0.800 | 1.482 | 5.315 | 1.905 |
| 邮箱分组用例 | 2.100 | 0.378 | 0.986 | 0.528 |
| 反向引用计数 | 0.133 | 0.220 | 0.588 | 0.224 |
| Lookahead 计数 | 0.067 | 0.292 | 0.683 | 0.216 |

这些数字只用于判断量级，不是严格统一的性能竞赛：

- PCRE2 驱动已启用 `PCRE2_MULTILINE`，与本项目的 `^`/`$` 语义对齐。
- Scheme 取平均 CPU 时间，其他驱动取多轮最佳墙钟时间。
- PCRE2 预编译模式，Java 每次编译，Python 使用其内部正则缓存。
- 邮箱用例中 Scheme 的 email-read 路径读取子匹配；对照脚本保留各自
  原有操作，因此不能直接据此声明严格倍数。
- 宏路径只对宏展开期已知的字面量模式生效；变量模式使用运行时引擎。

当前结论是：字符类、反引用和 lookahead 的宏路径很有竞争力；复杂分组
仍是与 PCRE2 差距较大的场景；纯字面量搜索经 BMH 优化后差距缩小，但
仍落后于原生优化实现。

## 字面量与回溯专项改进

- `regexp-match?` 直接调用 searcher，不再构造无用 match 对象。
- `\A` 只尝试位置 0；`^` 与字面量前缀共同筛选行首候选。
- 长度至少 4 的字面量前缀使用预计算 BMH 跳跃表，短前缀保留朴素循环。
  BMH 是平均性能启发式，不提供最坏情况线性保证。
- 仅对存在嵌套无界重复风险的模式启用必需字符预检；只有所有路径都
  必须出现的字面字符才会被使用，无法证明时不优化。
- 参考了 [PCRE2 匹配驱动](https://github.com/PCRE2Project/pcre2/blob/main/src/pcre2_match.c)
  的 required-code-unit 优化、[RE2 Pike NFA](https://github.com/google/re2/blob/main/re2/nfa.cc)
  的前缀加速，以及 [Rust memchr](https://github.com/BurntSushi/memchr/blob/master/src/memmem/searcher.rs)
  按输入分派搜索器和动态评估预过滤收益的思路。

### 专项字面量搜索（每项 300 次，三轮中位数）

| 场景 | 运行时引擎 | 宏路径 | 朴素 Scheme 参考搜索 |
|---|---:|---:|---:|
| `needle`，命中 | 0.050 | 0.040 | 0.140 |
| 16 字符字面量，命中 | 0.020 | 0.017 | 0.137 |
| `needle`，100KB 无匹配 | 0.120 | 0.073 | 0.280 |

朴素参考是 `bench-literal.sps` 中的简单逐位置搜索，不代表其他库的实现。
该专项使用更高重复次数，以减少短用例的计时量化噪声。

## 本轮正确性与性能改动

- 修复全 Unicode 首字符集合合并时构造 `U+110000` 的错误。
- 修复宏路径懒惰有界量词忽略最小/最大次数的问题。
- 修复可选捕获、反引用与回溯恢复之间的语义差异。
- 反引用在首字符/nullable 分析中按可能为空处理，避免跳过合法匹配。
- 成功匹配复用现有组向量，减少一次结果向量分配。
- 仅重复或 lookaround 中的捕获保存完整旧状态；普通分组不再进行不必要的
  旧槽位保存/恢复。邮箱宏用例由本轮优化前约 2.9 ms 降至约 2.2 ms。
- 首轮新增 256 组固定种子生成用例，同时验证运行时/宏等价性和 PCRE2
  共同语义子集。

## 后续差分扩展与分组优化实验

- 随机语料扩展为 4 个固定种子、640 组 PCRE2 对照，并增加 Unicode、
  非 BMP 字符、`U+10FFFF`、起始偏移和非法反引用覆盖。
- 修复纯 lookahead 的零宽匹配位置、嵌套重复生成循环的变量捕获、
  跨 ASCII 边界的字符类高位范围丢失，以及 SRE 数字反引用验证。
- PCRE2 差分驱动加入失败自动缩小，先缩短文本再缩短模式。
- 实验了 fold 内共享搜索状态：结果正确，但邮箱用例约 2.3 ms，慢于
  原路径，已回退。
- 实验了 `([a-z]+)@` 分组扫描与终结符融合：结果正确，但约 2.4 ms，
  仍慢于通用扫描路径，已回退。
- 最终保留此前稳定的分组实现；本轮最终邮箱读取子匹配中位数约 2.10 ms。
  这些负结果说明在当前 Chez 优化器下，减少理论上的工作量不保证实际提速。

## 复现

```sh
. .akku/bin/activate
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench-static.sps
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench.sps
scheme --optimize-level 3 --libdirs "$CHEZSCHEMELIBDIRS:." \
  --script benchmarks/bench-literal.sps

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
