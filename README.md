# interp

用 Haskell 实现的 HM 风格函数式语言：ADT、Record、模式匹配、自定义运算符、隐式参数、递归字典求解和效果跟踪。目录名为 `interepter`，Cabal 包和可执行文件名为 `interp`。

本项目用于探索语言设计与改善实际编程体验，不以兼容 Haskell 或立即工业化为目标。

## 文档入口

- [语言参考](docs/LanguageReference.md)：当前语法、类型、隐式搜索、求值与效果规则。
- [设计记录](docs/DesignNotes.md)：功能初衷、目的、代价、决策及尚未确认的方案。
- [当前 TODO](TODO/archive/README-before-docs-20261012.md)：近期路线、实验与验收。
- [历史归档](TODO/archive/README.md)：过去的代码交付、验证证据和被替代计划。

更新基线：2026-12-14；`cabal test`（417 examples, 0 failures）与 `test/run-golden.sh` 全绿均已实测；`bash test/check.sh` 一次跑齐（构建 + hspec + 金标 + bench 冒烟）。构建默认 `optimization: 2`。包版本 `0.1.0.0`。主源码已含 R0–R5、effect/handler/do、字段多态、模式函数方程、guard 与模块系统（Stage 1/2），以及尾调用蹦床（深度守卫只计非尾调用链，DN-037）、类型检查可观测性 `INTERP_DEBUG_WANTS=1` 与不动点显式失败/增量短路（DN-038）。

## 构建和运行

需要 GHC 与 Cabal，依赖见 [interp.cabal](interp.cabal)。从项目根目录执行，以便加载 `utils/prelude.itr`：

```bash
cabal build
cabal run interp
cabal run interp -- example.txt
```

REPL 支持 `:help`、`:t expr`、`:load path`、`:implicits`、`:trace`、`:modules`、`:unimport M`、`:reload`、`import Data.Map [as M] [(…)] [unqualified]` / `import "path" as M` 和 `:q`。`:t` 只检查类型/效果，不执行输出。

```text
def square x = x * x;
square 9;
putStrLn (show 81);
```

当前 Prelude 用 `show` 展示值，`showInt` 是字典，不能继续照抄旧示例里的 `showInt n`。行尾 `--` 注释已经支持；ability/固定 effect、参数化 effect 与深层 handler、`do` 顺序块、`guard { … }` 多分支条件、模式函数方程（模式参数 + 同名多方程）、同名字段与字段多态、模块系统（名字导入 + 导出列表 + 选择性/hiding/unqualified）、Float、数值字面量重载（整数/小数落任意 Num/Fractional 类型；有参 def 随参数泛化，无参绑定/表达式保留 MR 默认化）、Num/Fractional 数值塔（算术由 prelude ability 承担）、Floating（sqrt/exp/log/**，含 Complex 实例）均已进入主源码，用法见 [Language Reference](docs/LanguageReference.md)，尚未落地的方案（pattern guard、完整 row polymorphism 等）见设计记录。

模块支持[显式重导出](docs/LanguageReference.md#93-导出与可见性)。用 `module Api (module A, B.foo)` 汇总 A 的公开接口和 B 的指定定义，调用者只需导入 Api。

[H3R1](docs/H3R1.md) 支持 `f a`、类型构造器部分应用和 ability 的多态方法。试用 `import Container.Functor as F;` 后输入 `:kind F.Functor`。用 `:explain show [Just 1]` 查看隐式字典依赖。悬停类型和诊断设置见 [VS Code 扩展](editor/vscode-interp/README.md)。

`utils/Data/` 里开始有数据处理库：`Table.itr`（表模型 + 行列变换 + 稳定排序/数值排序）、`Csv.itr`（CSV 解析/序列化，RFC 4180 子集）与 `Group.itr`（分组 + Int/Number 两套聚合）；报表渲染在 `utils/Report.itr`。端到端验收见 `test/csv-m1.txt`、`test/numcols.txt` 与 `test/pipeline.txt`（`test/sales.csv` 含 price 小数 → 过滤/分组/混合聚合/小数降序 → 真实写出 `test/out/summary.csv`、`report.md` 并读回校验，由 `test/run-golden.sh` 覆盖）。

性能基准在 `bench/`（2000 行 CSV 管线、fib 27、H_4000、1000 元素排序）：`bench/run.sh` 输出墙钟与 `+RTS -s` 分配，基线记录见 `bench/results.md`。

## 测试

```bash
cabal test
bash test/run-spec.sh
bash test/run-golden.sh
bash test/check.sh      # 基线守卫：构建 + hspec + 金标 + bench 冒烟
```

回归测试和基准使用[固定的标准库样本](test/fixtures/README.md)，可独立于正在开发的 `utils/` 运行。日常使用解释器和 VS Code 时仍默认加载 `utils/`。

## 结构

```text
src/Interp/   AST、解析、类型与效果推断、求值、模块限定、类型别名
app/Main.hs   REPL、文件执行、导入、输出事件重放
utils/        用户维护的 Prelude 和语言自身编写的库
test/         Hspec、性质测试与金标
docs/         当前语言参考与设计决策
TODO/         活跃计划与历史归档
```

保护目录与持续文档维护规则见 [AGENTS.md](AGENTS.md)。
