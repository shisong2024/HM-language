# H3R1 隔离实现与验证

2026-12-26。主工作区在 main，远端 main 已从 1c169ab 快进至 4e2b87a，research/dependent-types 仍指向 4e2b87a。H3R1 的本地独立分支为 research/hkt，工作树在 E:/_love/interp-hkt-20261226，最终提交 66b006c。以上为隔离验证时的状态。随后本地 main 快进到 2ab0e8a，已含 H3R1，无需重复应用补丁。

[增量补丁](h3r1.diff) 基于 4e2b87a，包含源代码、专项测试、标准库模块和 docs/H3R1.md。已在主项目执行 git apply --check，并在临时索引应用后核对 22 个文件与研究分支一致。两边的 DN-006 分别链接各自的说明，未纳入补丁。已使用研究分支时无需重复应用。

## 使用

在隔离工作树根目录运行，以下为 WSL 下使用 Windows 产物的命令。

```bash
exe=$(find dist-newstyle -path '*/opt/*' -name interp.exe -print -quit)
"$exe" test/hkt.itr
"$exe" --check-types test/hkt.itr
"$exe" ../interepter/docs/hkt-20261226/more.itr
```

[Functor 模块副本](Functor.itr) 定义 List、Maybe 和 Either 实例。[容器示例](containers.itr) 还展示 Map 与 Seq 实例，用同一字典在两个元素类型上投影。[附加示例](more.itr) 展示多方法 Monad Maybe 和二元构造器 Bifunctor Either，见[实际输出](more.log)。

## 范围

- H3 采用简单 kind 和结构合一。支持 f a、f a b、Compose f g a、Fix f、Map k 等部分应用和嵌套。裸 List 表示列表构造器，List a 与 [a] 等价。List 成为保留类型名。没有 kind 多态、类型级 lambda 或任意高阶合一。类型别名仍需写满。
- R1 仅为 ability 字段提供方法级 forall。省略时，未绑定的单字母小写类型变量在每个字段内独立量化。未加尾撇的 fmap 通过字典投影调用，fmap' 加 derived 可生成访问器。
- 具有多态字段的构造器必须一次给齐参数。初始化多态字段须无立即效果。投影各自实例化，模式拆包得到一次实例，通用 setter 不能替换多态字段。普通 data 多态字段、rank-2 形参和显式效果变量均未引入。

## 验收

在隔离工作树使用 Windows GHC 9.6.7、Cabal、-O2 构建。编译仍有名字遮蔽等警告。[Hspec 日志](hspec.log) 包含原有 417 例与新增 18 例，合计 435 例，0 失败。新增反例覆盖无限 kind、参数 kind 冲突、方法特化、刚性变量逃逸、部分构造、错误更新、立即效果和纯回调要求。金标测试使用主工作区已有的 test.txt 等本地输入。未进行性能调优。

[金标日志](golden.log) 全部通过，包含跨模块容器示例。对 test/hkt.itr 执行 --check-types 获得 171 条类型、0 条诊断。向 --check-server 连续发送两次同一路径，两次均无诊断，类型列表完全一致。
