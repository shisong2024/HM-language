# interp 基准基线

## 2026-12-14（DN-040 工作列表终态后，RUNS=3）

- 约束求解统一为 given/wanted 工作列表（solve → zonk → 泛化，DN-040）；行为与金标不变。

| bench | best | alloc |
| --- | ---: | ---: |
| fib | 4894 ms | 16246 MB |
| float-sum | 819 ms | 1491 MB |
| list-ops | 1011 ms | 2247 MB |
| pipeline | 3473 ms | 9671 MB |

空脚本启动 0.59 s；`test/pipeline.txt` 整跑 1.84 s；hspec 2.5–2.9 s（407 examples）。

## 2026-12-14（P1 完成，RUNS=3）

- 改动见 DN-039：worklist 化 settle、SCC 级缓存、运行模式模块缓存（runFile 打开 moduleMemo）、
  约束求解规范排序（顺序无关）。
- 方法：`RUNS=3 bench/run.sh`，`-O2`，取三次最好。

| bench | best | alloc | P1 第一批后 | P1 前 |
| --- | ---: | ---: | ---: | ---: |
| fib | 4836 ms | 16243 MB | 5101 ms / 16794 MB | 6651 ms / 19717 MB |
| float-sum | 819 ms | 1488 MB | 993 ms / 2039 MB | 2083 ms / 4954 MB |
| list-ops | 1009 ms | 2245 MB | 1208 ms / 2796 MB | 2254 ms / 5709 MB |
| pipeline | 3661 ms | 9663 MB | 5604 ms / 13884 MB | 13142 ms / 26681 MB |

空脚本启动 0.59 s（P1 前 2.2 s）；`test/pipeline.txt` 整跑 1.94 s（P1 前 4.0 s）；hspec 全套 2.9 s。

## 2026-12-14（P1 第一批后，RUNS=3）

- 改动见 DN-038：`finish` 漂移判定改 α 归一（不再每组合空跑 3 轮）、外层不动点
  增量短路、外层不收敛显式报错、`INTERP_DEBUG_WANTS` 诊断。
- 方法：`RUNS=3 bench/run.sh`，`-O2`，取三次最好。

| bench | best | alloc | P1 前（同机 RUNS=3） |
| --- | ---: | ---: | --- |
| fib | 5101 ms | 16794 MB | 6651 ms / 19717 MB |
| float-sum | 993 ms | 2039 MB | 2083 ms / 4954 MB |
| list-ops | 1208 ms | 2796 MB | 2254 ms / 5709 MB |
| pipeline | 5604 ms | 13884 MB | 13142 ms / 26681 MB |

空脚本启动（含 prelude 检查+求值）：2.2 s → 0.83 s。hspec 全套 5.2 s → 3.2 s。

## 2026-12-14：P0 基线（-O2 + 尾调用蹦床）

- 机器：Windows 10.0.26200 (x64)，GHC 9.6.7
- 构建：`cabal.project` 设 `optimization: 2`；产物在 `.../x/interp/opt/build/...`，
  脚本用 `cabal list-bin exe:interp` 自动定位（不再硬编码路径）。
- 方法：`RUNS=1 bench/run.sh`（当日快速对照；正式对比请 `RUNS=3`）。
  计时含启动 + 类型检查 + 求值 + 回显；分配量取自 `+RTS -s`。

| bench | best | alloc |
| --- | ---: | ---: |
| fib | 5766 ms | 19717 MB |
| float-sum | 1958 ms | 4954 MB |
| list-ops | 2171 ms | 5709 MB |
| pipeline | 10076 ms | 26681 MB |

- 同机同日对照（改动前 HEAD，-O1，RUNS=1）：fib 7019 / float-sum 2476 / list-ops 3354 ms；
  pipeline 当时因 `Data → Container` 迁移断链无法跑完整。两项机制叠加后净变快。
- pipeline 比 11-28 基线慢的主因是**类型检查**（模块图变大，DN-030 已记录 6.8→11 s），
  不是求值；`RUNS=1` 也偏高。
- 语义变化：尾调用走纯蹦床（`Call` + `drive`），深度守卫只统计**非尾**调用链；
  尾递归不再受 100000 上限约束（300000 层实测通过，见 `test/Spec.hs`）。

## 历史基线（2026-11-28，cabal 默认 -O1）

- 日期：2026-11-28（DN-023 泛化字面量后重录；旧基线 2026-11-26：fib 3842 / float 698 / list 1077 / pipeline 3684 ms）
- 机器：Windows 10.0.26200 (x64)，GHC 9.6.7
- 构建：`cabal build exe:interp` 默认参数（cabal 默认 -O1；**未开 -O2**）
- 方法：`RUNS=3 bench/run.sh`，每项取三次墙钟最好成绩；
  计时含启动 + 类型检查 + 求值 + 回显。分配量取自 `+RTS -s`。

| bench | 内容 | best | alloc |
| --- | --- | ---: | ---: |
| fib | `fib 27`（196418 次调用，深递归；现为 `Num a => a -> a`） | 4825 ms | 19719 MB |
| float-sum | 调和级数 `H_4000`（Float 除法/加法 + 尾递归） | 1077 ms | 2763 MB |
| list-ops | 1000 元素 map + 快排（近似随机排列） | 1415 ms | 5081 MB |
| pipeline | 2000 行 CSV → 过滤 → 分组 → Int/Number 聚合 → 小数降序 → 写 summary.csv | 4651 ms | 19559 MB |

复现：

```bash
cabal build exe:interp
RUNS=3 bench/run.sh          # 结果同时写入 bench/results-latest.txt
```

## 备注

- 2026-11-28（DN-023）：字面量随有参 def 泛化后，prelude helper 也带闭合隐藏字典
  （如 `length :: {num0 :: Num Int} => [a] -> Int`），调用点与递归多传字典，
  各项慢约 25–50%。后续可尝试「闭合且本环境可解的字典型直接内联」来消除。
- 2026-11-26 修掉 `mapFailure` 的二次复杂度（见 DN-019）：它原来把 span 递归映射进
  continuation，链长随求值步数增长，长循环/逐字符解析退化到 O(n²)。
  修复前 200 行 CSV 的 `loadCsv` 需 67 s、分配 188 GB；修复后 1.3 s / 2.9 GB。
- 深度守卫 `maxDepth = 100000`（2026-11 时统计「累计应用层数」，尾递归也累加，
  2000 行 CSV 的逐字符解析需要 >50000 步）。2026-12-14 起改为只统计非尾调用链，
  见上方 P0 段与 DN-037。