# 求值器性能优化 P1 · 2026-12-21

当前主工作区使用[合并补丁](p0-p1.diff)，已应用 P0 的工作区使用[P1 增量补丁](runtime.diff)，二选一。增量改动 Eval.hs、Main.hs、两份测试和四份测量脚本。通过临时副本依次应用 P0 与 P1，核对 12 个变更文件和隔离构建源码逐字节一致。主源码未采用。隔离目录为 E:/_love/interp-p1-20261221。主工作区通过两版补丁联合适用性检查。完整复现需要包含当前未提交文件的工作区，尤其是 test/check.sh。

## 正式对照

同一隔离目录内先构建 P0，再构建 P1，保留两份可执行文件。Windows GHC 9.6.7、Cabal 3.12.1.0、-O2。使用 [P0](../p0-20261221/README.md) 的四个原始工作负载、输入与逐轮校验。每个样本都启动新进程，包含 Prelude、解析、推断、执行与输出。第一和第三轮先 P0，第二轮先 P1。表中为三次中位数，分配单位 MiB，由 RTS 累计字节取整，不能当作峰值内存。短任务更易受启动与系统负载影响。原始记录见 [comparison.tsv](comparison.tsv)。

| 负载 | P0 ms | P1 ms | 用时变化 | P0 MiB | P1 MiB | 分配变化 |
|---|---:|---:|---:|---:|---:|---:|
| fib | 4297 | 2001 | -53.4% | 16244 | 7513 | -53.7% |
| float-sum | 662 | 656 | -0.9% | 1489 | 1377 | -7.5% |
| list-ops | 856 | 782 | -8.6% | 2242 | 1863 | -16.9% |
| pipeline | 3238 | 2827 | -12.7% | 9394 | 7617 | -18.9% |

[统一验收](check.log) 在隔离目录跑完，427 个 Hspec 全部通过，含新增 10 个针对性用例。金标、检查隔离、基准故障测试和四项冒烟通过。构建仍有原有的名字遮蔽和未使用参数警告。

## 启动成本与浮点基准

[只改求值器的三轮数据](ablations/runtime-only.tsv) 中 float-sum 中位数从 645 ms 升到 672 ms。[另跑 12 对](float.tsv) 中有 9 对变慢，配对差值中位数 +12.22 ms。这个负载的执行时间接近启动成本。withPrelude 先读文件，loadScript 再读一次，求值后又为 Prelude 前缀重新解析。最终版的 loadContent 接收已读取的文本，用同一次解析得到的声明生成前缀，沿用第一次安装的字段和运算符表。新增检查和运行对照覆盖 Prelude.id、乘加优先级、numInt.plus'。

[最终版另跑 12 对](float-final.tsv) 中有 8 对更快。P0、P1 中位数分别为 648.40、631.12 ms，配对差值中位数 −18.58 ms。P1 首次执行耗时 3091.46 ms，已保留，原因未确认。两组都与 P0 对比，机器负载随时间变化，不能从两组之差推导出缓存解析单项的精确收益。未证明浮点运算本身提速。

## 按机制拆开的实验

每个变体都从同一 P0 的 Eval.hs 出发，使用 GHC --make -O2 编译单独的 Eval 和 Main，链接相同的 P0 库。每组内部轮换顺序，各跑三次，校验 fib(27) = 196418。这里的独立构建和正式 Cabal 测量分别统计。探索时存在其他构建负载，D 首轮耗时达 5071 ms，原样保留。单项收益不能相加。

| 变体 | 改动 | fib 中位 ms | 分配 GB（十进制） |
|---|---|---:|---:|
| 原始 | 第一组对照 | 4613 | 17.03 |
| A | 顶层闭包按自由变量裁剪捕获范围 | 3247 | 14.58 |
| B | 连续 Lambda 和恒等函数直接返回，保留深度检查 | 4274 | 15.57 |
| C | 单构造子、单绑定、其余通配符的字段投影跳过环境构造 | 3798 | 13.90 |
| ABC | 上述组合 | 2766 | 11.16 |
| ABC | 第二组对照 | 2815 | 11.16 |
| D | ABC 加直接投影函数和相邻源码位置包装简化 | 2783 | 10.52 |
| E | D 加已确定整数原语的直接求值，最终版 | 2090 | 7.94 |

[第一组](ablations/abc.tsv) 和 [第二组](ablations/de.tsv) 保留各轮分配、墙钟和最大驻留量。ablations 下的每个 diff 均单独相对 P0 应用。E 对应 runtime.diff 的 Eval.hs 部分，所有变体都用 P0 的 Main.hs。使用 bench/ablate.py 依次传入各组可执行文件即可重新测量。

## 计数与阶段诊断

用 bench/profile-copy.py 生成独立计数源码，GHC --make -O0 编译。该探针依赖源码锚点和单线程求值，使用 IORef 记录事件。不能用于发布构建或比较速度。parse_ns 与 infer_ns 分别测解析返回值和推断结果到最外层构造子的时间，wantedRounds_ns 是推断内部工作列表求解的子区间，eval_ns 是执行到返回结果的时间。受惰性求值及插桩影响，数值只供定位，不能相加成完整阶段用时。原始计数见 [P0](probe/p1-probe-err.log) 和 [P1](probe/p1-probe-final.log)。

| fib 15 脚本批次，不含 Prelude | P0 | P1 |
|---|---:|---:|
| 闭包应用 | 24664 | 24664 |
| 生成的隐式形参应用 | 3946 | 3946 |
| 运行时 Lambda 产生闭包 | 9865 | 9865 |
| 实际求值的参数环境插入 | 24664 | 17760 |
| 变量查询 | 58234 | 42453 |
| 走通用匹配环境的次数 | 12823 | 3946 |
| 经 Primitive 节点分派 | 4950 | 10 |

P1 有 8877 次投影直接返回和 4940 次整数原语直接求值。计数包含输出语句。P1 计数与下面的签名试验在去掉 Prelude 重复解析之前完成。当前优化减少了应用和字典访问的成本，仍保留柯里化、隐式参数和部分应用。A 保留 uncons、stringToFloat 对 Just/None 的动态依赖。B 在超过非尾深度限制时走原路径。C 对不满足形状、名字、元数和构造子条件的情况回退。E 只认已经求值到的 VPrim，限 intAdd、intMinus、intTimes、intCompare。除零、负指数、Host、效果请求及恢复仍走通用路径。

[显式 Int 签名](probe/closed.itr) 仍有 [3946 次隐式形参应用](probe/p1closed.log)。[手写整数原语版本](probe/primitive.itr) 在该脚本上将闭包应用降至 [1977 次](probe/p1-prim.log)。后者改变了程序和字典使用方式，仅用于探索。没有把它当作基准成绩，也没有把用户选择的字典替换成内置实例。下一步建议测量递归调用传回相同字典时复用已绑定闭包的收益，并用实例遮蔽、不同字典交替递归验证边界。暂不引入槽位化或新 IR。

## 复现入口

在完成 P0 的副本保存基线程序，再应用 runtime.diff。下面的命令在项目根目录运行，两个路径参数指向对应构建产物。

```bash
CABAL=/mnt/c/ghcup/bin/cabal.exe bash test/check.sh
bash bench/compare.sh variants/p0-cabal.exe "$(find dist-newstyle -name interp.exe -print -quit)"
python3 bench/pair-float.py variants/p0-cabal.exe "$(find dist-newstyle -name interp.exe -print -quit)"
python3 bench/profile-copy.py profile-local
```

探针在 profile-local 下独立构建，运行时切回项目根以使用相同的 utils 和 bench。样例脚本位于 probe/。若使用 Cabal 构建探针，请确认 optimization: 0。
