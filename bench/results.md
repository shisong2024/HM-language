# interp 基准基线

- 日期：2026-11-28（DN-023 泛化字面量后重录；旧基线 2026-11-26：fib 3842 / float 698 / list 1077 / pipeline 3684 ms）
- 机器：Windows 10.0.26200 (x64)，GHC 9.6.7
- 构建：`cabal build exe:interp` 默认参数（**未开 -O2**，-O0）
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
- 深度守卫 `maxDepth` 从 10000 提到 100000：计数器统计的是「累计应用层数」
  （尾递归也累加），2000 行 CSV 的逐字符解析需要 >50000 步。
  失控递归仍会在 ~3 s / 77 MiB 处被 `Recursion Limited` 拦住。