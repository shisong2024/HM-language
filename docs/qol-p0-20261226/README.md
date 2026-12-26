# Interp 日常使用体验 P0 · 2026-12-26

本地 worktree 位于 `E:/_love/interp-hkt-20261226`，分支 `research/hkt`。本轮从 H3R1 的 `66b006c` 开始，依次提交 `7610e70`、`8eb47bb`、`2ab0e8a`。以上为研究阶段的记录。随后本地 main 已快进至 `2ab0e8a`，可直接在主目录构建使用，无需重复应用补丁。未推送。

## 体验方式

在研究目录运行 `cabal run exe:interp`。可以逐行试用下面的查询。

```text
import Container.Functor as F;
:kind F.Functor
:type-full F.Functor
def renderPair x y = (show x, show y);
:info renderPair
:instances Show
:resolve Show [Maybe Int]
:explain show [Just 1]
data Ticket = Ticket Int;
:explain show [Just (Ticket 1)]
```

构造器的类型应为 `forall f. (forall a b. (a -> b) -> f a -> f b) -> Functor f`。方法变量只在字段内有效。单独查询名字保留泛化方案，带注解的表达式会检查注解。旧命令 `:t` 仍用原来的格式。

`:info` 展示槽名和类型，`:instances` 按构造器列出当前会话的候选。`:resolve` 接受闭合类型，`:explain` 对表达式做静态检查。成功时记录实际选中的字典和子依赖，失败时保留根因和父实例路径。例子中 `showList` 需要 `showMaybe`，后者需要 `Show Ticket`。没有记录所有淘汰的候选。仍待泛化的约束可以在定义的类型中查看。

## 编辑器

从研究目录打开 `editor/vscode-interp` 并按 F5。若手动设置过 `interp.executable`，请指向研究目录的构建产物。检查模式对 Prelude、直接和间接导入只做静态检查。普通执行仍可产生副作用。

检查协议 v2 保留 `t`，新增简洁类型 `display`、符号的 `full` 和 `slots`、表达式的 `symbol`、顶层 `resolutions` 以及诊断的 `code`、`severity`。有方法局部量词的构造器同步修正旧字段的显示。显式选择记录在对应参数位置，自动选择记录在需求产生处。悬停能区分局部遮蔽和全局定义。输入防抖和显示方式见插件 README。导入文件读取磁盘版本。

本轮维持已有的显式传参语法、实例优先级与作用域。没有引入词法覆盖、自动改写调用或新的隐式传播规则。

## 验证与补丁

- Windows GHC 9.6.7，Cabal 离线优化构建。Hspec 固定种子 42，435 例通过。端到端金标全绿。四项基准各运行一次并校验结果，只作冒烟测试。
- 静态隔离测试在旧版本复现了导入写文件，新版本通过。显式覆盖一槽、嵌套覆盖、随后恢复默认三种调用与基线的标准输出逐字一致。
- 协议与 REPL 使用真实可执行文件回归。插件在 Node 模拟 VS Code API 和进程，覆盖过期响应、关闭、去重、防抖、多项目、错误提示、悬停、临时文件和 UTF-8 分块。尚未手工验收 VS Code 窗口。
- 复测可运行 `bash test/check.sh`，需要 Cabal、Python 3 和 Node。本机跨 Windows 与 WSL，按脚本分项运行，记录见同目录日志。
- `qol-p0.diff` 只含本轮 19 个文件。以 `66b006c` 为基线直接应用；从 `4e2b87a` 出发需先应用 `../hkt-20261226/h3r1.diff`。两条路径均已通过临时 Git 索引校验，相关文件与 `2ab0e8a` 一致。

## 主工作区复验（2026-12-26）

在 `E:/_love/interepter` 的 main 上使用 `2ab0e8a` 源码独立构建与复测。Windows GHC 9.6.7 的优化构建通过，Hspec 固定种子 42，435 例、0 失败。完整金标、静态检查隔离、查询与编辑器协议、Node 模拟插件测试、四项基准输出校验均通过。未在 VS Code 图形宿主内手工测试。

[H3R1](../H3R1.md) 两段示例和 [Monad、Bifunctor 示例](../hkt-20261226/more.itr) 实测符合预期。常驻服务连续两次检查 `test/hkt.itr` 均返回 171 条类型、37 条实例选择、0 条诊断，两个 JSON 对象相等。同目录的原始日志和补丁保留研究阶段的版本。
