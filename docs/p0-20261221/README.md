# 第一轮工程优化 · 2026-12-21

## 交付范围

[补丁](check-isolation.diff) 以当天 main 工作区为基准，包含 HEAD 1c169ab 之后的本地改动作为上下文。需要工作区中已有的 test/check.sh。主目录的 app、src、utils 和测试脚本均未改动。隔离目录为 E:/_love/interp-p0-20261221。补丁只涉及六个文件，不含构建产物。

在主项目根目录验证适用性可运行 `git apply --check docs/p0-20261221/check-isolation.diff`。采用时运行 `git apply docs/p0-20261221/check-isolation.diff`，然后重新构建验收。当前只在隔离目录实施和编译。

## 检查与执行

原有程序在 --check-types 检查直接导入时触发 writeFileRaw，创建了测试临时文件。此前仅靠 loud=False 控制回显，模块仍会求值。编辑器会因此执行依赖中的用户代码，stdout 也可能多出普通文本。

补丁将加载模式独立于回显。CheckOnly 在 Prelude、导入图和检查服务中走纯 checkBatch，保留静态环境、约束和导出信息，模块错误进入 JSON 诊断。Execute 保留原来的求值与 Host。两者共享推断和环境更新，缓存记录模式。代价是暂时继续使用 Session 表示静态视图，尚未提取独立模块接口。Prelude 初始化失败仍沿用原有降级策略，检查模式警告走 stderr。

新增 test/check-isolation.py 在临时目录验证 Prelude 与依赖的打印、文件写入、直接和间接导入、冷暖请求、错误后继续服务、普通执行正对照。旧产物在脚本的 marker 文件断言失败，新构建通过。未执行不受控的外部程序。

## 验收与基准

隔离副本使用 Windows GHC 9.6.7、Cabal 3.12.1.0、-O2，WSL 下运行。需要 Python 3、Node、Bash 与常用 GNU 工具。统一入口及正式三轮命令如下。

```bash
CABAL=/mnt/c/ghcup/bin/cabal.exe bash test/check.sh
RUNS=3 bash bench/run.sh
```

统一入口会在构建失败时停止，避免验证旧产物。每轮基准记录退出码、总墙钟、分配和结果，汇总取成功轮中最快一轮的耗时与同轮分配。任何一轮失败都会使整组失败。test/bench-guard.sh 用模拟程序验证非零退出、错误浮点值、错误排序前缀和旧 CSV 都不能被第二轮成功掩盖。

| 程序 | 最快 ms | 中位 ms | 最慢 ms | 累计分配 MiB |
|---|---:|---:|---:|---:|
| fib | 4305 | 4325 | 4374 | 16244 |
| float-sum | 661 | 677 | 688 | 1489 |
| list-ops | 858 | 868 | 897 | 2242 |
| pipeline | 3349 | 3430 | 3476 | 9394 |

[逐轮数据](runs.tsv) 来自独立 RUNS=3，12 次均退出 0 且输出通过。耗时含启动、检查、执行和输出。分配量取 RTS 统计，按 MiB 取整。三轮数据保留在此处，日常运行会覆盖 bench/out/runs.tsv。

浮点和 CSV 按当前平台的文本精确比较，CSV 参照原工作区已有 summary.csv，忽略 CR。列表只校验现有程序输出的前三项和长度。跨平台浮点格式改变时需复核。尚未拆分单阶段开销，也没有进行同口径前后性能对照，不能将数值变化归因于此补丁。

[统一验收日志](check.log) 的退出码为 0。Hspec 417 例、0 失败，金标脚本通过，新增隔离测试和基准故障测试通过，四项冒烟通过。主目录已通过 git apply --check。
