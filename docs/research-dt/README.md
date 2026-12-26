# Dependent Type 可行性研究

2026-12-22，分支 `research/dependent-types`（基于 `1c169ab`，主工作区未提交改动原样保留）。
**状态：研究记录，不是语言决定；本分支未改任何主源码语义。** 探针与输出见 [probes/](probes/results.txt)。

## 0. 结论摘要

- **不建议直接上完整 dependent types（L3：Π + universe + 终止性检查）**。它要求把核心从 HM 推断换成双向检查 + 转换检查 + 全称/正性/覆盖检查，并与现有四条支柱正面冲突：可选签名的 HM 推断、隐式字典 elaboration、效果行、以及 `impossible` 的运行时语义。它的前置（kind、类型应用）在 DN-006 里已经明确推迟。
- **如果要做，值得做的边界是 L1「GADT-lite / indexed ADT」**：构造子可以细化索引，`match` 分支携带局部等式细化；索引擦除，求值器与运行时零改动。
- **索引算术不一定要先做类型级函数（L2）**：探针 3 证明现有 ability 求解器已经能兑现 `Add Z m m` / `Add (S n) m (S p) ← Add n m p` 这类索引等式。L1 + 现有 ability 关系（称 L1.5）可以先覆盖 `append`、`zip` 一类的需求。
- **下一步建议**：先确认动机与用例（§7）。有真实用例就做一次 timeboxed 的 L1 原型，按 §5 的验收程序与回归阈值决定 go/no-go；没有就只记档（符合 DN-010 门槛）。

## 1. 事实基线（探针实测）

当前类型层没有任何「依赖」机制：

- `T'`（`Types.hs:182`）只有基类型、`TVar`、`TList`、`TTuple`、`TFunc a eff b`、`TCon name args`；**没有 kind、没有类型级字面量、没有类型级函数/归约**。
- 构造子 scheme 统一为 `∀ params. args -> D params`（`Declarations.hs:100-110` `ctorInfo`/`ctorSchemes`），构造子参数类型里出现非参数类型变量会在解析期被拒（`Parser.hs:725-729` 的 stray tv 检查）。
- 全局合一 `unify`/`unifyCore`（`Solver.hs:97/109`）只带全局状态 `Counter` 的替换与效应关系，没有「局部给定等式」；`inferExpr`（`Infer.hs:86`）的上下文只有 `TEnv` 与 `IEnv`。
- 隐式约束求解 `solveWanteds` 在绑定边界一次性收束；`Pattern.exhaustive`（`Pattern.hs:91`）不看索引细化。

探针（源码与完整输出在 [probes/](probes/results.txt)）：

| 探针 | 内容 | 实测 |
|---|---|---|
| [phantom-unsound.itr](probes/phantom-unsound.itr) | `data Vec a n = VNil \| VCons a (Vec a n)`，`vhead (v :: Vec a (S n))`，`def bad = vhead VNil` | **编译通过**，求值期落到 `impossible`（Eval Error）。phantom index 只是注解，构造子/模式都不细化；类型标注 `Vec a (S n)` 本身今天就能解析。 |
| [eval-typed-tag-fails.itr](probes/eval-typed-tag-fails.itr) | 经典 GADT 用例：`data Expr t = LitI Int \| …`，`def eval (e :: Expr t) :: t` | Type mismatch：`LitB` arm 的 `Bool` 无法和 `LitI` arm 的 `Int` 合一——arm 不能细化 `t`。 |
| [index-eq-ability.itr](probes/index-eq-ability.itr) | `ability Add n m p`；`addZ :: Add Z m m`；`addS {a :: Add n m p} :: Add (S n) m (S p)` | **`t1`/`t2` 的 `Add` 约束被自动兑现、无残差**；错误的和 `t3` 留下 `{add0 :: Add (S Z) (S Z) Z} => Unit`。 |

两个对本项目特别有意思的事实：

1. **无 kind 反而省了 promotion**：`data Z = Z; data S n = S n` 今天就是类型，`Vec a (S n)` 已经在类型语法里。不需要 Haskell 那种 `DataKinds` 提升机制，索引语言 = 现有类型语言（`TCon "S" [TCon "Z" []]`），`checkTypeCons` 的元数检查已覆盖。
2. **索引关系复用隐式搜索**：`Add` 的实例带前提（`addS` 要求 `Add n m p`），`resolveWanted` 递归兑现。这说明 L1 之后很多「长度算术」可以先用关系字典表达，而不必先给类型层加归约。局限：没有函数依赖，`p` 若未由上下文定形会留残量约束（歧义）；搜索有深度上限；不保证唯一/相干（两个不同证明字典是不同运行时值）。

## 2. 「依赖类型」的阶梯

| 档 | 得到什么 | 需要的新机制 | 与本项目的冲突面 | 粗估代价 |
|---|---|---|---|---|
| **L1 GADT-lite** | 构造子细化索引；模式匹配获得局部等式与存在变量；按索引的穷尽性（不可达 arm）；`Vec`/`Fin`/按类型索引的 AST | 局部 given 等式 + skolem/untouchable 纪律；构造子签名语法；`patType`/`inferArm` 细化作用域；细化后的穷尽检查 | 与 HM 主体兼容；要小心签名 rigid、泛化边界、隐式求解 | 中（见 §4） |
| **L1.5 = L1 + ability 关系** | 上面的 + `append : Vec a n -> Vec a m -> Vec a p` 这类带等式前提的索引关系（探针 3 已验证求解端可行） | 只需 L1；可选给多参数 ability 加「函数依赖」或把关系字典标成编译期擦除 | 残量约束/歧义；字典是运行时值 | L1 + 小 |
| **L2 + 类型级函数 / const generics** | 索引里写 `n + m`、字面量 `Vec a 3`；`Matrix m k a -> Matrix k n a -> Matrix m n a` | 类型级求值器（总、终止/合流）、定义相等判定、卡住等式的约束求解、类型里的数值字面量 | 与字面量重载/MR 默认化纠缠；归约不终止会卡死检查器或破坏健全性 | 高 |
| **L3 完整 DT（Π + universe）** | `(n : Nat) -> Vec n a` 直接依赖值；证明项；依赖消除 | NbE/转换检查（开项、η、中性项）、高阶合一、终止/覆盖/正性检查、universe、效果与类型的隔离策略 | **放弃 HM 自动推断**（双向+标注）、可选签名文化被推翻、`impossible`/全递归/效果全部要重新定规则 | 极高（基本重写 typechecker 内核） |

补充：L2 的类型级归约要面对「卡住的等式」（`n + 0` 对未知 `n` 不等于 `n` 定义上，只能靠归纳证明或约束），L3 还要面对「程序本身不终止 ⇒ 类型层不终止 ⇒ 逻辑不一致」。本语言没有 totality 概念、且到处是效果与一般递归，L3 与运行时的接缝需要先定义「哪些 def 可以出现在类型里」。

## 3. 按 DN-010 门槛逐项

1. **问题是否真实且重复？** 目前库里没有依赖静态索引的代码：`Logic/Calculus.itr` 的 `Term tp`/`Type a` 只是 phantom 标签（类型检查是另写一个 `infer` 值函数，运行期 `eval` 并不依赖 `tp`）；`Container`/`Math`/`Data` 都不要求类型级长度。真实需求尚未记录——这是决定前最需要用户回答的一项。
2. **现有机制能否组合解决？** 部分近似可以：独立 nominal 类型（`NonEmpty`、`Digit`）、newtype 包装、`impossible` + 穷尽检查、ability + 隐式字典（含关系字典）。但「构造子细化 + 匹配细化」是全新的机制，现有手段无法合成（探针 1/2）。
3. **是否需要新类型结构/求解规则？** 是。L1 的新东西是**局部 given 等式**（不是全局 `TSub`），以及它与既有 wanted/given/rigid 纪律的交互；L2 再加类型级求值。
4. **推断是否可预测？** L1 保留 HM 主体（构造子 scheme 仍然是普通 scheme，实例化即用）；风险集中在「分支内的 given 等式不能绑定外层变量」——规则不清就会出 `eval : Expr t -> t` 与签名 rigid（DN-041）打架，或 refinement 泄漏出分支导致 `verifySignature` 误报。L2/L3 会实质改变推断体验（需要大量标注）。
5. **维护成本？** L1 是这几档里唯一可控的：静态层改动为主，运行时零改动；但要动 solver 的核心不变量（untouchables），并触碰缓存/不动点的完备性判据（见 §4）。
6. **用户收益？** 取决于动机：typed AST/DSL、长度/维度/协议安全是 L1 的直接收益；证明助手级别的目标 L1 给不了，不如做一个独立的逻辑子语言内核。

## 4. L1 的精确改动面（原型前评估）

| 位置 | 现在 | L1 需要 | 风险 |
|---|---|---|---|
| `Types.hs` `DataDecl`/`CtorInfo` | 构造子 `(Text, [T'])`，结果一律 `D params` | 构造子可带完整签名 `C :: ∀ vs. args -> D indices`（含存在变量、细化索引） | `dCtors` 的 fan-out：`Qualify`（3 处）、`Synonym`、`Pretty`（2 处）、`Declarations`（`ctorInfo`/`ctorSchemes`/`checkDataDecls`）、`Pattern`、`Eval.ctorValues`（只取元数，语义不变）、`Parser`（字段表）——类似加一个 `E'` 节点的遍历面 |
| `Parser.hs` `parseDataCore`/`parseCtorDecl` | 仅 Haskell-98 位置参数；stray tv 报错 | 构造子级 `C :: T` 签名（或 `data … where` 块，二选一）；放开 stray tv 作为存在变量 | 语法选择要一次定好；字段表/record 构造与 GADT 的叠加 |
| `Pattern.hs` `patType PCtor`（47-60） | 返回 `(TSub, T', TEnv)`，一律 `fresh` 全部 `ciTvs` 再返回 `ciRes` | 额外返回 refinement：与 scrutinee 类型匹配后的**局部等式**与**存在 skolem** | 签名/语义要清楚：分支内等式是 given，不是全局替换 |
| `Infer.hs` `inferArm`/`Match` | 各 arm 共享结果类型、`unify` 到累积类型 | 每个 arm 在「局部 givens + 不可逃逸 skolem」下检查；`given` 对 rigid 声明变量只做假设不改写（否则 `eval : Expr t -> t` 必撞 `verifySignature`） | 与 `closeBinding` 泛化、`declVars` rigid（`Infer.hs:771`）、`splitWanted` 边界的交互 |
| `Solver.hs` `unify`/`apply`/`compatible`/`checkEff`（97/30/420/401） | 只读全局 `Counter` 的 `TSub`/`effRels` | 合一与 `apply`/`zone` 需看见「当前局部 given 等式 + untouchable 变量集合」；分支内 wanted 求解也要能用 given；退出分支必须丢弃 | **最硬的一块**：`unify` 的约束是 `MonadState Counter m`，没有局部 Reader；简单「把 refinement 直接 unify 掉」会绑定外层/rigid 变量（不健全）；要做 skolem 化 + 局部给定，类似 OutsideIn 的最小实现 |
| `Pattern.hs` `exhaustive`（91） | 按 scrutinee 的 `TCon` 看构造子覆盖 | 在局部细化下判不可达 arm（如 `Vec a (S n)` 上的 `VNil`）；与 `impossible` 的语义衔接（编译期不可达 vs 运行期 trap） | 穷尽/冗余判定要与 `Match` 结果类型共享 refinement |
| `TypeCheck.hs` 缓存/不动点 | `hasWantSource`（433）、`alphaSchemeFull`、SCC 缓存、settle | 新的「会产生细化约束」的构造若引入新 want 源需进 `hasWantSource`；分支内 givens 局部、不影响跨 def 方案键 | 漏掉会错误复用（CodeGuide 踩坑 #6）；性能回归风险 |
| 字面量重载 / MR | `Num`/`Fractional` 字面量 wanted、默认化 | 原型阶段索引用 Peano 构造子（`Z/S`），**不碰**类型里的数值字面量 | `Vec a 3` 需要单独设计（与 term 字面量不同层） |
| 模块系统 | 构造子 scheme 由 `DataDecl` 现算，跨模块走导入视图 | 细化后的构造子签名随 scheme 跨模块传播（`Qualify` 要限定签名里的类型名） | 导出集合语义不变（ctor 仍导出） |
| 运行时 `Eval.hs` | `ctorValues` 只取元数 | **不动**（索引擦除；构造子值与匹配不变） | 无 |

一个关键的语义点，值得在原型前先写成规则并做「手工推导」验证：

- **局部等式是假设，不是替换。** `def eval (e :: Expr t) :: t` 里 `t` 是签名刚性变量：在 `LitI i` 分支里 given 是 `t ~ Int`，分支内 `i : Int` 可以直接当 `t` 用；但全局不能把 `t := Int` 提交（否则签名契约被破坏、`verifySignature` 报 SignatureNotMet）。这正是 GADT 需要「双向检查 + 局部 equalities」而非「再多一个 unification 分支」的原因。
- **分支内的 wanted 要看见 given**：例如 `def f (x :: Vec a n)` 在 `VCons` 分支里 `n ~ S n'`，若需要 `Ord n` 之类的字典（演示用）应能经 given 化简，而不是报无候选。

## 5. 若做 L1 原型：验收程序与 go/no-go

语法候选（二选一，先到先得，选定后写进 DesignNotes）：

```text
-- A：构造子级签名，复用现有 `data … =` 列表
data Vec a n = VNil :: Vec a Z | VCons :: a -> Vec a n -> Vec a (S n);
-- B：Haskell 风格 where 块
data Vec a n where VNil :: Vec a Z; VCons :: a -> Vec a n -> Vec a (S n); end
```

程序矩阵（全部放进 `test/` 或 `docs/research-dt/` 的探针集）：

1. `vhead : Vec a (S n) -> a` 能写；`vhead VNil` 在**编译期**报错（或 `VNil` arm 被判不可达）。
2. `eval : Expr t -> t`（`LitI/LitB/Add/If`）通过类型检查并求值正确 —— 签名 rigid 不被 refinement 破坏。
3. `append : {Add n m p} => Vec a n -> Vec a m -> Vec a p` 通过（L1 细化 + 现有 ability 关系；`Add` 用探针 3 那两个实例）。
4. 反例：`VCons 1 (VNil :: Vec Int Z)` 标注为 `Vec Int Z` 必须报错；`Fin` 或 `zip` 里至少一个。
5. **不回归**：`cabal test` 417 例 0 失败、`bash test/run-golden.sh` 逐字节不变、`test/check.sh` 通过；`pipeline` 类型检查耗时增量设上限（例如 ≤ +15%，绝对值 ≤ +150 ms），超了就停。

若 1–5 都过，再讨论是否入主线；否则保留研究分支，不进入主语言。

## 6. 替代与相邻路线

- **HKT 先于 DT**（DN-006 已推迟）：容器抽象需要的高阶类型应用是 DT 的真子集；若目标是 `Functor`-级别的统一，HKT 的代价与风险远小于 DT。但 HKT 本身只是「kind + 类型应用」的前置半层，`Functor f` 还需要 rank-2 的多态字段（`∀a b. (a→b) → f a → f b`），那才是另一半成本。替代实测：按操作实例化的多参数字典 `MapLike c d a b`（`map' :: (a→b) → c → d`）在结果类型由上下文定形时能自动兑现，结果类型未定时报 `AmbiguousImpType`；记录见 DN-006 的 2026-12-22 追加。**该探针只证明能力边界，不是建议的 API**：四参被用户否决（用关联类型省参数同样等价于类型层归约，也已决定不做）；类型变换的通用 map 走每容器专用函数或双 `Container` 字典组合，不新造 4 参 ability。
- **精化类型（refinement types）**：保留 HM，用 SMT 检查谓词（长度/非空/范围）；不需要类型级项与宇宙，但要引入外部求解器依赖，与本项目自包含取向冲突。
- **线性/QTT（`rtResumeUsed` 的静态化）**：一次性续体目前是运行时 token 检查；线性类型/QTT 能静态化这件事，且比 DT 小得多；若动机是「资源安全」而非「类型算值」，这是更直接的路线。
- **独立证明内核子语言**：若动机是证明助手/逻辑（`utils/Logic` 的方向），把 L3 做成独立小内核而不是主语言类型系统，代价可控且不破坏 HM 推断与效果。
- **现有近似**：新类型包装（`NonEmpty`、`Digit`）、`impossible`、phantom 文档（现状）、ability 关系字典（探针 3）。

## 7. 待决问题（需要用户回答）

1. **动机/用例**：想让 dependent type 解决什么？typed AST/DSL？长度/维度/协议？证明/逻辑？还是纯理论学习/实验兴趣？
2. **做到哪一档**：只讨论 L1 原型，还是 L2 的类型级算术 / L3 完整 Π 也想探？
3. **是否动手原型**：若做，语法选 A 还是 B、是否接受「先用 ability 关系代替类型级函数」？
4. **工作区**：原型是否继续在 `research/dependent-types` 分支（当前分支保留了你的未提交改动）上进行、按 AGENTS 的主目录保护规则只交付补丁？
