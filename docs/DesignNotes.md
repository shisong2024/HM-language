# Design Notes：设计目的与决策记录

更新：2026-12-14。当前语义以 [Language Reference](LanguageReference.md) 为准；实现排期见 [TODO](../TODO/32-当前路线与验收.md)。本文件把用户诉求、助手建议、已确认规则和开放问题分开。未经明确确认的建议不成为语言规范。

## 维护方式

每个主题保留稳定编号。新讨论更新对应记录并追加有日期的沿革；改变决定时写出原因，不静默删除旧理由。

记录至少包含：问题/初衷、预期目的、现状与证据、方案、代价、状态、待决事项、验收标准。功能采用后同步语言参考；隔离实验的测试结果不自动转为主版本结果。

## DN-001：语言方向与文档治理

**状态：用户已提出并确认维护需求；2026-10-12 建立文档。**

初衷：语言已经包含多个相互作用的机制，单凭设计者当时的喜好会使语义漂移，旧施工文档也容易与当前版本冲突。

目的：让使用者知道实际行为，让设计者能够解释每项功能解决了什么问题、为何付出这些代价。保留实验自由，但不把实验自动纳入主语言。

方向：以 HM 为核心，通过 ADT、字典 elaboration、效果传播和适量语法糖组合表达能力。评估需求频率、实验价值、推断可预测性、模块一致性与维护成本，不以复制某个成熟语言为目标。

维护决策：语言参考写事实；本文件写理由与决策；TODO 写下一步及验收；archive 保存当时的实现证据与被替代计划。今后每次实质设计讨论按此维护。

**2026-12-27 · 并行探索语言方向（候选，未定路线）**

用户认为 HKT 和 Higher-rank 带来的收益暂时不足以抵消新增交互问题，决定暂缓这条线，希望并行探索其他方向。保留已有实现。候选包括流式数据工具、效果与协作调度、逻辑或数值领域语言、自举与执行后端、交互式开发环境。建议先用小程序分别检验实际用途、表达能力和执行成本，区分库、宿主接口、工具和语言语义各自的缺口。并行试验会分散维护精力，建议首轮共享测试输入，各自独立验收，不预先承诺合入。具体选题与优先级尚未确认。

## DN-002：隐式参数、精确字典与类型变量共享

**状态：先前用户确认；R1/R5 标志已在主源码；本轮仅核对源码。**

初衷：默认实现提高调用便利，但调用者仍要能明确选择反序等不同语义；原来同名注解变量分别刷新，无法正确描述容器字典工厂。

目的：保留显式字典控制，让类型需求自动传播；用单向候选匹配实现 Ord [a] 等工厂，不让搜索反向决定普通函数的参数类型。

已确认规则：精确 `@{o=...}`；移除 LetImp 路线；同一 def 的隐式参数与 body 注解共享同名类型变量，不同 def 独立，let RHS 注解局部独立。重叠同层报歧义，不采用更具体优先；搜索有循环和深度保护。

代价：具名的具体约束也可能保留到调用者；两个实例化带出同名不同类型槽位时，默认搜索能分别填充，显式按名字覆盖可能不唯一。多个 Ord Int 可以表达不同策略，所以当前不保证“任何上下文都只有一个全局实现”。

2026-10-12 核对：主源码已包含 prepareDecl 与递归 resolveWanted；当前 Prelude 也有 Ord/Show 容器实例。R5 历史 351/0 仍是副本结果；当前主测试接口与 Prelude API 迁移需要另外验收。

验收：泛型函数不被默认 Int 实例特化；显式覆盖准确；递归实例可用；缺子字典指向真实类型；同层重叠、循环与增长目标有可定位诊断。

## DN-003：能力接口与普通 data 是否区分

**状态：用户授权基础版实施；已进入主源码（commit `594df6b basic ability and effect`，当前 HEAD `9e56a12`）。`utils/prelude.itr` 已用 `ability Ord`/`ability Show` 声明能力，主测试与金标均通过。旧记的“隔离验证；主源码尚未采用”是当时快照。**

初衷：Person 描述数据形状，Ord/Show 描述如何操作数据；全部写成 data 虽然实现统一，用户理解上缺少角色区分。

目的：使接口依赖可见，限定默认搜索空间，提供更准确的错误，减少无意把任意数据注册为隐式候选的情况。

推荐草案：新增 `ability` 一类名义声明，底层仍使用 Record/字典传递。字典保持一等值，普通 def 可以保存/构造，implicit def 才注册；隐式参数和候选限制到声明为能力的类型。

下面只是讨论语法，当前 Parser 不支持：

```text
ability Show a { show :: a -> String };
ability Ord a { cmp :: a -> a -> Ordering };
```

理由：声明角色与类型推断结构可以分开；需要的是候选资格和依赖含义，不必同时引入接口继承、HKT、关联类型或唯一实例规则。

代价：`{config :: Config}` 等普通上下文依赖将被禁止，需要显式参数或能力封装；现有程序有兼容性迁移成本。限制候选类型并不解决重叠、字典依赖循环或模块一致性。

能力可保存配置等普通字段，不仅限于函数。能力值依然可以显式传递、存储和返回；未注册的字典不参加默认搜索。能力字典与静态 effect 标签分开，声明能力不自动创建同名效果。

初次讨论的待决清单（下方追加记录基础版取舍，剩余扩展另行确认）：

- 是否硬性禁止所有普通数据隐式参数，还是只增加接口声明而保留通用上下文参数？
- 关键字采用 ability、trait、interface 还是其它名称？
- 字典构造语法是否沿用单构造器 Record？是否允许模式拆解？
- 方法是否自动生成全局包装函数？若生成，如何避免 Show.show 等同名方法碰撞？第一版建议继续显式包装。
- 类型别名展开后如何判定能力资格，普通 data 包装能力是否仍算能力？

验收：普通 data 与能力误用报清楚错误；已有 Show/Ord 实例能迁移；显式反序字典可用；能力工厂仍遵守 R5 终止与效果规则；方法保存带效果函数时 R4 传播正确。

初次讨论沿革：当时助手推荐能力专用声明，尚未获得实施确认；后续授权与验证记录如下。主源码未采用时不写入 Language Reference 的现有特性。

2026-10-12 追加：用户授权先给最基础 ability/effect 代码，明确排除 State Int 等参数化效果。基础版采用 ability keyword、单 Record/空标记构造器、普通字典值、仅能力可隐式使用与固定效果标签声明。简写 `ability A {...};` 和显式构造器形式均支持；方法不自动全局导出，普通配置转显式参数或能力包装。

交付见 [35](../TODO/35-Ability与固定Effect基础原理与完整代码.md)：隔离副本严格编译，332/0（新增 50），26 文件用例、模块/REPL/reload 和金标通过。主源码未改，当前语言参考不提升采用状态。兼容变化和既有库/事务边界在 35 单独说明。

## DN-004：同名字段与字段多态

**状态：已实现（2026-10-31）。** 第一阶段（跨 data 同名字段 + 类型驱动的字段访问/更新）与第二阶段（多态投影/更新）均已进入主源码，并额外补上显式参数类型标注 `(x :: T)`。实现细节与取舍见文末 2026-10-31 沿革补记；下面保留最初的备忘录方案作为设计背景。

初衷：Person.name、Cat.name 等自然字段名称因全局 FieldTab 限制而冲突；人为添加前缀损害可读性。

目的分两步：先允许多个具名 Record 使用同名字段；在真实使用证明需求后，再支持泛型 `def getName x = x.name`。

第一阶段建议保留 FieldGet/FieldUpdate 等节点，到类型检查阶段按接收者类型选字段，最后转为现有 getter/Match。修改涉及构造、更新、模式、Qualify、Pretty、字段可见性与重载，不只是改 Map 的值类型。

必须在普通约束传播后再判断不确定访问，不能因为遍历到 x.name 时暂时不知道 x 类型就立刻拒绝；后面的普通调用可能确定 x 为 Person。不得在多个字段候选间随意猜类型。

兼容性待决：现有唯一字段名会在去糖后帮助推断接收者类型。若新阶段一律要求事先知道接收者类型，旧 `def age x = x.personAge` 也可能失效。建议保留唯一可见字段的现有推断行为，多候选时等待普通类型信息；此规则尚需确认。

第二阶段可增加专用 HasField(label, record, result) 约束，保证 label+record 唯一决定 result。复用 wanted/elaboration 传递 getter，真实字段证据由编译器提供，不允许普通 implicit 任意覆盖。

手写 HasName 是当前机制可做的实验，getter 先用构造器模式匹配，避免与字段改造绑定。它用于验证表达需求，不自动决定 x.name 的语义。

不推荐现在批量生成 HasName/HasAge 类型：需要管理生成名字、重复声明、字段类型、实例重叠、导入与可见性。显式 deriving 是后续备选，`get (*)`/ignore 的未来定义与模块作用域规则暂时不设计。

标签待决：若希望一个 getName 跨模块访问同名真实字段，就不能给每个字段声明互不相等的标签。倾向同名公开字段共用内部标签，记录类型身份负责区分接收者；可见性和模块限定规则需明确，内部标签不必变成用户 data。

还要决定多构造器 ADT 的部分字段：结果类型唯一不保证读取成功。第一轮优先单构造器 Record；现有部分字段访问行为另行处理，不假装已经总化。

暂不加入虚拟字段、字段别名映射、完整 Lens、开放 Record row。验收重点是消歧与推断顺序无关、更新准确、模块间标签/类型身份一致，以及旧程序兼容边界清楚。

### 2026-10-31 沿革补记（实现落地）

用户要求优先实现「完整字段多态 + 同名字段」，经商量选定路线 B（复用隐式机制，只针对具名 data/ability 字段，不引入完整 row 类型），分三阶段实现，每阶段跑测试后确认。基线：`cabal test` 从 297 → 314 examples / 0 failures，golden 全绿，构建无警告。

**第一阶段（类型驱动解析 + 跨 data 同名字段）。** `FieldTab` 由 `Map Text FieldInfo` 改为 `Map Text [FieldInfo]`（一名可属多构造子）；`DEnv` 新增 `denvFields :: Map Text (Map Text (Text,Int))`（data→字段→(构造子,下标)）。字段访问 `r.f` 与更新 `r{f=v}` 不再在解析期脱糖，parser 保留 `$fld@`/`$upd@` marker，改由 `Infer.inferFieldAccess/inferFieldUpdate` 在拿到 scrutinee 的具体 `TCon d _` 后现场构造投影/更新 `Match` 再重新推断（重推断让 `patType` 自动算出实例化后的字段类型，`$fieldErr` 兜底臂也正常过检）。放开了原 `addField`/`agrees` 的跨 data 同名拒绝，并删除模块系统里不再成立的「跨模块字段冲突」检查（构造子名带别名前缀，天然无歧义）。这印证了备忘录第 86 行的判断：改动确实波及构造、更新、模式、Qualify、Pretty、可见性与重载，不只是改 Map 的值类型。

**第二阶段（多态投影/更新）。** 这里与备忘录的设想有一处**路径差异**，需明确记录：备忘录第 92 行建议加专用 `HasField(label, record, result)` 约束，第 96 行又告诫「不推荐现在批量生成 HasName/HasAge 类型」。实际实现走的是 M1 方案——为每个字段名 x **批量合成两个内部 ability** `$get_x r a`（getter）与 `$set_x r a`（setter），字段名编码进 ability 名，于是不同字段约束的类型头不同、天然不歧义，`checkAbilityType` 也自然通过，**完全复用现有 `resolveWanted`/`closeBinding`/泛化管线，未新增 `Pred` 构造子、未改 `unify` 核心**。第 96 行担心的名字管理/重复声明/可见性污染，通过三点收敛：合成名带 `$` 前缀（用户写不出、不会与真实 data 撞名）、只对程序里真实出现的字段名合成、字段名收集时跳过 `$`-前缀避免跨批无限增殖。

关键难点是**字段约束带一个「输出」类型**（字段类型 a），而现有隐式搜索只解闭合的输入约束、不解输出变量（`matchCandidateType` 只绑定候选自己的 forall 变量，无法反解 wanted 侧的结果变量）。解法是在 `inferExpr` 里加一个 `resolveFieldWanted` 即时解析步：一旦记录类型被统一成具体 `TCon d args`，立刻查 `denvFields` 得字段类型 FT、把输出变量统一成 FT、按 d 现场构造投影/setter 闭包替换字典洞、丢弃该约束；仍抽象的约束则留给 `closeBinding` 泛化成隐藏字典参数。这满足备忘录第 88 行「必须在普通约束传播后再判断不确定访问，不能一遇到 x.name 就拒绝」的要求。

**参数类型标注 `(x :: T)`（附带实现）。** 用户希望把「任何带 name 字段的类型都行」的多态投影收窄到具体类型（如只要 Person）。`ExplicitParam Text` 改为 `ExplicitParam Text (Maybe T')`，parser 支持参数位 `(x :: T)`；`inferDeclBodyPrepared` 在推断 body **之前**先 `checkTypeCons` + `unify(参数变量, 标注)`，于是 body 里的字段访问看到具体类型、走单态解析，整个 def 不再泛化。标注含类型变量（如 `(o :: Ord a)`）时照常泛化。

**与备忘录一致的保留项：** 多构造器 ADT 的部分字段（字段只在某构造子里）仍是「类型检查通过、运行期若命中不含该字段的构造子则走 `$fieldErr` 报错」，未总化（备忘录第 100 行）；未引入虚拟字段、字段别名、完整 Lens、开放 Record row（第 102 行）。

**已知瑕疵（非阻塞）：** 多态约束在 `:t`/def 类型里显示为 `{{v : a1 | a0}}`（外层是约束括号 `{…} =>`，内层是记录行记法 `{v : a1 | a0}`，Pretty 已把内部合成名 `$get_v`/`$set_v` 渲染成行记法），双花括号略冗余但可读；字段在任何 data 都不存在时报友好错「No record type in scope has a field `n`」而非泄漏内部名。

**Level 2（只允许某几个类型）结论：** 不需要在字段多态上加白名单——受控集合用现有 `ability HasName a` + `implicit def` 实例即可精确表达（`nameOf (Dog …)` 会因无实例被拒）。结构化字段访问（`r.name`＝任何带该字段的类型）与名义白名单（ability 实例）是两种取向，前者要开放、后者要受控，不混用。

## DN-005：Tuple 实例与 Show 的含义

**状态：当前机制已知；脚本生成是建议，未排入实现。**

初衷：手写每个元数的 Ord/Show 重复，但 TTuple [T'] 的元素类型序列不能由一个普通 HM 变量表示。

目的：减少样板，同时保留明确的字典实现与自定义语义。

建议近期按元数提供实例，可脚本生成常用元数。保留当前 Tuple 表示。编译器内自动合成可作为未来显式派生原型，不分别硬编码 Ord/Show 的全部容器规则。

代价：脚本生成仅覆盖有限元数；二元嵌套能组合，但不等于扁平三元组。若用户需求集中在大元数组合，需重新评估数据建模而非立即增加 variadic generics。

命名讨论：助手建议用 show 表达供人阅读的表示。当前用户 Prelude 实际采用 show 入口和 show' 字段，showStr=id；不能把“建议带引号/可解析”写成规范。展示是否要转义、是否要求与 read 往返、面向用户还是调试，应按实际库需求另行决定。

验收：二元/三元和嵌套组合，异构元素的子字典正确，缺实例与重叠诊断清楚；生成文件可以复现且不用修改类型系统。

## DN-006：HKT、higher-rank 与替代路线

**状态：学习与远期实验；建议推迟。**

初衷：想统一 mapList/mapMaybe 等容器操作，讨论过 Functor、Type Witness/Apply、GAT 与参数化模块。

目的：识别真正需要的新表达能力，避免以隐式参数掩盖类型级结构缺口。

当前不能写 f a；受限 HKT 仍需要 kind、类型应用、替换、合一、解析与泛化规则。字典中保存 `forall a b. ...` 的多态方法是另一个问题，增加 HKT 不自动提供 higher-rank 字段。

可以考虑按每次操作实例化的多参数字典，但它不等于一个含全称多态方法的 Functor f 值，而且可能增加结果类型决定关系和歧义。不能据此宣称已绕过全部 HKT/rank 问题。

Type Witness/Apply 仍需类型归约；GAT 仍需投影与归约；参数化模块仍需抽象类型构造器的模块类型规则。它们都不是普通 ADT 免费提供的功能。

推荐继续普通高阶函数与容器专用 map。只有多个真实程序反复需要抽象类型构造器，才比较独立原型成本。Type Witness/Apply 从“近期值得做”调整为学习候选，无当前用户需求就不排期。

**2026-12-22 追加（研究分支 `research/dependent-types`，配合 DN-046 调研）。** 问：HKT 在依赖类型阶梯里的位置，以及不做 HKT/DT 的替代。定位：HKT（类型构造子作参数）与 L1–L3 不同轴，开销上相当于 L1/L2 的**前置半层**——kind、类型应用（`TVar` 应用 `f a` / 部分应用 `Map k`）、HM 式 kind 推断、变量应用上的模式合一；不含局部等式/untouchable、转换检查、全性。但 `Functor f` 级抽象还需要字典方法多态（rank-2 字段 `∀a b. (a→b) → f a → f b`），是另一半硬成本；只加 kind + 类型应用得不到 `Functor f` 值，所以「HKT 就便宜」对这个用例不成立。Haskell 的顺序（Haskell 98 已有 HKT，GADTs 2006 之后，DataKinds/TypeFamilies 更晚）与成本序一致。

替代路线实测（当前 exe，未入库）：按操作实例化的多参数字典可行——`ability MapLike c d a b = MapLike { map' :: (a -> b) -> c -> d }`、`mapList :: MapLike [a] [b] a b`、`mapMaybe :: MapLike (Maybe a) (Maybe b) a b`、`def mapAny {ml :: MapLike c d a b} f x = ml.map' f x`。**结果类型由上下文定形时**（`def t1 :: [Int] = mapAny (lambda n -> n + 1) [1,2,3]`、`:: Maybe Int`）字典自动兑现、scheme 干净；**结果类型未定**时（`mapAny … [1,2,3]` 或 `length (mapAny …)`）留残量 `{MapLike [Int] a0 Int Int} => a0` / 报 `AmbiguousImpType`（单向候选匹配不能把 `[b]` 反解到自由变量）——就是上文「结果类型决定关系与歧义」的边界。其余替代：`toList`/`fromList`（现有 `Container`）做元素类型变换的中转；显式字典传递（ability 值是一等值，DN-003）；每容器专用高阶函数（现状推荐）；模板脚本生成样板（E-06 先例）。Defunctionalization/Type Witness/GAT/参数化模块仍需类型级归约或模块类型，不是免费替代。**用户反馈（2026-12-22，同日）：** MapLike 四参不可接受；曾考虑用 `ability Container a { type b; fromList :: b -> a; toList :: a -> b }` 这类声明内关联类型省掉参数 `b`，想了很久决定不做（那等价于给类型层加关联类型/函数依赖与可判定归约，仍是被推迟的那套机制）。因此 MapLike 只作为「现有 ability 能表达什么」的可行性探针，**不作为 API 建议**。替代取向：`Container c a` 只承担元素类型不变的操作；类型变换的 map 用每容器专用函数，或双字典组合 `{src :: Container c a} {dst :: Container d b} + toList→map→fromList`（两个既有 2 参表示，无新能力）。若真实代码反复需要统一的 `fmap`，那才是 DN-006 门槛所说的「重新评估 HKT-lite」信号，而不是继续加字典参数。状态：研究记录，未排期。

**同日追加 2（原型方向，待用户确认）：** 用户认为 `toList`→`fromList` 中转不可接受（额外 O(n) 分配），提出开分支试 HKT + higher-rank。助手建议：可以试，但把首批范围写成「HKT（kind + 类型应用 + 部分应用 + kind 推断）+ ability 方法级多态」——思路是 `ability Functor f = Functor { fmap' :: (a -> b) -> f a -> f b } derived;`，其中 `a, b` 是方法局部变量、在每个投影/使用点各自实例化，字典值仍是普通 record（类型擦除），`Functor f` 仍是普通单态 `TCon`，不需要在表面类型里引入 rank-2 的 forall 字段；完整 rank-N（任意位置 `forall`、forall 参数、双向检查/子类型）单列第二阶段，不进首批原型。验收设想：`Functor` 实例覆盖 `List/Maybe/Seq`、`twice` 泛型组合一趟分配、`fmap` 推断正确、417 例与金标零回归、`--check-types` 与检查耗时达标。若确认，开分支 `research/hkt` 先写设计规则（DN）与验收程序，再动 Types/Solver。

**同日追加 3（higher-ranked 替代方案清单，未选型）：** 用户对「HKT + 完整 rank-N」仍犹豫，要求列举替代。拆需求：HKT（`f :: *->*`、`f a`、部分应用）与方法多态（一个字典值里方法 ∀a b）是两件事；ST 式 rank-2 大头用例已被 interp 的 effect/handler 原生覆盖，剩余主需求就是 Functor。备选族：① **受限 rank-2，只给 data/ability 字段开 forall**——1a 显式 `fmap :: forall a b. …`（`TForall` 仅在字段声明；构造字典时 skolem 检查 RHS、投影每次实例化，`unify` 不见 TForall，无需双向/子类型/impredicative，与 HKT 配套）；1b 隐式方法多态（Haskell 类方法语义，语法更轻）；1c 完整 RankNTypes（双向+subsumption，大一个量级，非必需）。② 把 ∀ 推给实例 scheme：2a `MapOps f a b` 3 参（需 HKT，方法单态，实例 scheme ∀a b 每次重新实例化）；2b 4 参 MapLike、2c associated type/fundep 已否。③ 值层协议：显式操作参数/tagless-final、fold、惰性 Stream 迭代器（回应 toList 中转的 O(n) 分配）、显式一等字典、命名约定、样板生成脚本（E-06 先例）。④ 模块层：OCaml 式 functor/参数化模块 + 抽象类型构造子；Scala type lambda 编码（要类型级归约）。⑤ 编译器/宏层：C++ 模板式（kind 用 template-template 参数，方法实例化点 duck-typed；需 per-instantiation 重查）、语法宏/代码生成、单态化特化。⑥ 类型层编码：Defunctionalization/Type Witness/GAT、datatype-generic 宇宙描述符、闭世界枚举+type case（都要 L2 级归约）。⑦ 研究性/不推荐：动态反射+受控 cast、parametricity 契约、effect handler 迭代（受 resume-once 限）、CPS/Yoneda/van Laarhoven（仍需 rank-2）、singleton 类型证据（L1/L3）、静态重载+内联特化混合。助手倾向：若只为 `Functor` 字面语法，1a 或 1b + HKT 最省；不加 kind 只有 ③；完整 RankNTypes 不作起步。状态：待用户选型。

**2026-12-26 · 用同一份字典做两种映射（建议，尚未确认或实现）**

用户暂停性能优化，询问如何支持 `ability Functor f = Functor { fmap :: (a -> b) -> f a -> f b }`。目标是保留普通定义的 HM 推断、字典传参和容器自己的遍历方式。建议先做两项可独立验收的扩展。

1. 让类型变量可作构造器。内部用 Type 和箭头 kind，按应用结构统一，允许 `Maybe`、列表构造器和固定键的 `Map k`。用 `f a` 对 `Map String Int` 推得 `f = Map String`、`a = Int`。不搜索类型级函数，不引入 type lambda、类型族或 kind 多态。列表裸构造器拼写待定。
2. 让 ability 字段携带局部全称量化。先用显式 `forall a b.` 标明作用域，示例的省略写法可在规则稳定后作为简写。字典固定 f，构造时对任意 a、b 验证实现，投影时只新鲜实例化方法变量。初版仅支持有预期字段类型的记录构造与已知字典投影，限制初始化效果。位置构造、部分应用、模式拆包、字段更新及结构化字段约束等路径须同样保留量化或明确拒绝。避免把字段降成共享单型。额外成本包括刚性变量逃逸检查、kind 错误定位、模块接口和编辑器展示。暂不开放任意位置 forall。

验收重点是同一参数字典在同一函数体服务于 `Int -> Bool` 和 `Bool -> Int`，拒绝专用方法和混淆 kind 的签名。先用纯回调，保留普通 map 的效果传播。现有 `Container.Map.map` 的 Node 分支只映射根，直接复用无法实现改变值类型的全树映射。用有左右子树的样例核对键、形状和每个值。是否开放简写、普通 data 多态字段、显式 rank-2 形参和方法效果量化待用户选择。

**2026-12-26 · H3R1（用户确认范围，独立研究分支）**

用户确认以 4e2b87a 为基础单独开发到 H3R1，保留 research/dependent-types。针对容器接口无法固定 f 并复用多态映射方法的问题，research/hkt 引入有限箭头 kind 推断、变量头应用和命名构造器部分应用。类型实参代入后沿用已有 TCon、TList，变量头应用由 TApp 表示。List 成为内建类型名。类型别名仍需饱和，不做 kind 多态或类型级函数搜索。

Ability 字段可显式写 forall，也接受用户示例的简写。字段局部变量在构造时按刚性变量检查，在投影时独立实例化。带多态字段的构造器必须给齐参数，方法初始化不得带立即效果，通用记录更新不能替换多态字段。普通 data、任意位置 forall 和 rank-2 函数参数均不在本次范围。由跨模块用例核对 List、Maybe、Either、Map 和 Seq 的映射，其中 Map 采用用户已修正的左右递归实现。当时尚未决定是否合入主线。见[验证记录和补丁](hkt-20261226/README.md)。

**2026-12-26 · 主源码采用**

用户授权直接修改主项目源码并进行 Git 操作。main 快进至 `2ab0e8a`，保留研究分支。见[H3R1 用法](H3R1.md)和 [P0 记录](qol-p0-20261226/README.md)。

**2026-12-27 · Yield 流与保形遍历（讨论与样例验证，未决定标准库接口）**

用户想判断用 Yield 和 Traversable 能覆盖多少 map 场景，以及 ability 字段的局部全称量化是否仍有价值。当前工作树试验中，`Unit -> {Yield a} Unit` 可以逐项变换并重新发出元素，但只观察值序列无法复原 Map 的键。另一种写法以 `Visit a b` 的 `visit :: a -> b` 请求替换值，让容器自己重建结构。用 `Walk t` 的多态字段承载这一操作，普通函数处理请求，能统一映射 List、Maybe 和固定键 Map，并传播 Console 回调效果。Map 试验复用现有 M.map。单个容器不要求多态字典，跨元素类型复用同一字典时仍需要字段量化。当前单次恢复不能直接实现需要多次展开同一后续计算的 List Applicative 遍历。尚未决定是否新增 Walk 或修改 Functor。

**2026-12-27 · Yield 与 Visit 的模块划分（讨论）**

用户询问如何组织两种遍历。建议 Effect.Stream 同时拥有 Yield 和 Stream，Effect.Walk 同时拥有 Visit、Walk 和通用映射。二者独立，按需导入 Container.MapWalk 注册固定键 Map 的实例。临时路径导入样例已验证同名 map 的限定调用及跨模块字典选择。独立实例模块多一次导入，换来基础 Map 无需依赖 Walk。是否采用此分层尚未决定。

**2026-12-27 · 多态方法的隐式依赖（讨论，未确认语法扩展）**

用户在 Test.itr 中尝试将需要 Ord a 的 ia 放入无条件量化 a 的 Ab f 字段。当前构造检查会发现待解的 Ord a 引用了字段刚性变量并拒绝。实测 Ab f a 可把 Ord a 留给 List 实例，调用者只要求 Ab f a。若排序是所有实现共同的契约，可保留 Ab f，把 Ord a 作为字段普通参数，手写带隐式参数的访问器。单个 Ab List 字典已验证可同时用于 Int 和 String。未来可考虑为字段增加局部隐式参数语法并由 derived 转发，约束须由接口声明，不能仅根据某个实例改写接口。待定事项包括是否开放此语法及改进逃逸诊断。

**2026-12-27 · 同一接口下不同实例的元素约束（用户澄清）**

用户关心的是 List 可以要求 Ord a 而 FingerTree v 可以要求 Measured v a 等不同前提。固定写入方法的 Ord a 无法满足这个需求。主目录 REPL 验证 Ab f a 的两个实例可分别解析 Ord a 与 Monoid v、Measured v a，未定义 Ord 的 Item 也能用于后者。换成无条件全称量化元素类型的字段会被拒绝。若未来希望保留只按 f 选择的字典，可讨论由 f 决定的关联约束或显式证据类型参数。尚未决定扩展。

## DN-007：效果跟踪与能力依赖

**状态：自动传播由用户先前确认；主源码已有 R4；仍有求解边界。**

初衷：调用 Console 操作的函数应自动带标签，并沿调用链和高阶回调传播；无需人为为每个函数重复写效果。

目的：静态检查允许的效果上界，支持类型查询且不产生真实输出，区分闭包构造与调用。

标签表示可能效果；箭头是潜在效果，表达式有立即效果；分支保守合并。纯箭头不能接受 Console 操作。空标签不证明终止、无异常或计算便宜。

能力字典提供操作实现，effect 描述执行的行为。自动字典构造应纯，字典方法可带效果。只有标签集合而没有实际原语/操作规则，不会生成新的运行能力。

建议优先验证变量实例化、约束替换、逆变位置、失败回滚、递归终止与字典构造效果。FileIO/State/Exception 随实际操作进入语言；语言级可恢复 Exception 与解释器当前报错不是一回事。

自定义标签与 algebraic effects/handlers 分开。后者需要控制流捕获与恢复，作为独立研究线，当前推迟。

验收：纯、直接 Console、链式、高阶、分支、递归、拒绝纯上界、候选构造纯度，以及类型检查失败之后状态不污染。

### 2026-10-12 追加：用户优先推进 ability/effect

用户明确希望近期以完善 ability/effect 为主线，并要求先设想完整效果系统。这确认了工作重点，没有确认全部新语法或 handler 方案。

本轮初衷：把现有标签传播完善为可组织真实程序的规则，解释能力实现、静态行为上界与执行边界怎样协作。目的：类型可检查、实现可提供、执行时机明确，不能靠“增加标签”代替实际能力。

完整设想见 [34](../TODO/34-完整Effect与Ability协作设想.md)：值类型/立即与 latent 效果、集合变量与约束、标签身份及参数、方法上界和实现替换、入口提供、执行与泛化，以及 Throw/State 和通用 handler 的不同成本。

关键判断：提供字典不自动消除方法效果；FileIO 实现不能借 Console 接口隐藏行为；纯不保证终止或无运行期失败。随 mock 获得更精确效果需要方法效果参数或真正处理机制。引入 State 后须处理可变值泛化与资源逃逸。

设想讨论时推荐完整静态 effect + 能力提供；通用 handler 独立评估。当时仅更新设计和 TODO，没有改源码或测试；后续基础版实施追加如下，语言参考仍跟随主源码。

2026-10-12 基础版实施追加：固定 effect 声明、未知标签检查与模块限定已在副本接入，复用 R4/R5；Console 保持内建全局身份。保持方法上界和候选构造纯度；mock 不擦掉静态 Console。参数化效果、用户显式效果变量、handler/perform 和新的状态/异常操作未加入。原 34 是总体愿景，本轮真实范围、完整代码与证据以 35 为准。

## DN-008：顺序块、guard 与模式函数

**状态：`do` 顺序块、`guard { … }` 块与模式函数方程均已进入主源码；pattern guard 仍未支持。** 2026-10-30 实测 `do { x = 1 + 1; x * 2 }` 得 `4`。落地的 `do` 是严格绑定节点（非最后语句从左到右执行、未使用绑定也初始化、最后表达式返回结果），规则见 LanguageReference §10；下面草案里“空块、末尾只有绑定、遮蔽”等待决项已按 §10 定型（不支持空块、不支持以绑定结尾、不支持模式绑定、支持遮蔽与嵌套）。2026-10-31 落地 `guard`：采用花括号块形式 `guard { c1 -> e1; …; else -> en }`，在解析期脱糖为嵌套 `If`（复用现有 `If` 的推断与求值），按源码顺序取第一个成立分支、强制条件为 `Bool`、必须以唯一且末尾的 `else` 兜底，规则见 LanguageReference §2。同日落地模式函数方程（见下「模式函数」补记），规则见 LanguageReference §2。pattern guard 仍是建议。

初衷：嵌套 let/if/match 影响实际带效果程序和分类逻辑的可读性。

目的：提供清楚的绑定范围与执行顺序，尽量用现有表达式表达，不借用 Monad 或增加计算上下文。

顺序块草案：`do { x = f a; g x; h x }`。建议最后一项是返回值表达式，前项从左到右执行，绑定只对后续可见；空块、末尾只有绑定、尾随分号和遮蔽规则尚待决定。暂不使用暗示特殊 bind 的 `<-`。

**本轮校正先前建议：不能直接承诺脱糖成 let _ 总会执行前项。** 当前带隐式约束的 let 会 generalize 为字典函数，未使用绑定就不执行 body。`let u=putStrLn(show 1) in 2` 是需要覆盖的边界。

可比较专门 Seq 表达式，或让顺序语句的 wanted 在外层解析后再求值。绑定的多态泛化与“必须执行初始化”要单独定规则；用 lambda 应用强制求值又可能失去 let 多态。这些都需要实际类型/效果设计，不能只改 Parser。

Guard 第一版已落地为条件表达式（`guard { … }` 块，见上「状态」与 LanguageReference §2）：按源码顺序选择第一个成立分支，`else -> …` 作为必须的最终分支。备忘录中「def 后 guard」的写法未采用，也不支持重复同名定义。

**模式函数（2026-10-31 落地）**：`def` 参数可为模式，同名 `def` 在同一 parse 单元内合并成多方程函数。实现取「解析期脱糖、复用 `match`」而非新增 AST/Param 构造子：单方程由 `parseDef` 脱糖成对参数（元组）的单个 `Match`（新鲜 `$arg<j>` 作显式参数，用户写不出），与手写 `match` 逐字等价，穷尽性/推断/求值全部复用；多方程由 `runProgWithAt` 里 `recProgram` 之后的 `mergePatternDefs` pass 在 **SCC 分组之前**把各方程的单臂拼成一个 `Match`（顺序＝源码顺序，跨方程穷尽性交给 `match`）。之前标记的「分组合并、顺序、覆盖性、SCC、隐式接口一致性」难点据此收敛为：合并发生在 SCC 前故递归/互递归照常打结；元数不一致与隐式参数不一致各给定向错误；**全普通参数的重名不合并**，保留既有 `DuplicateDef` 报错，避免误写的重复定义被悄悄当方程。因同一 batch 内重名 `def` 本就是 `DuplicateDef` 错误，合并只是把该错误替换成方程，未改动任何遮蔽语义；跨 batch（REPL 分行、重复 `:load`）仍是后定义遮蔽。

Pattern guard（分支里再绑定变量并带失败路径）仍未实现，另行设计。

块边界不给不同特性各自添加 `end`：`do` 与 `guard` 都采用 `{ … ; … }` 花括号加分号的统一块形式；旧 `match` 仍用括号消歧；缩进敏感语法暂不推荐。

验收：未使用的顺序项仍执行一次；函数值不会误调用；输出、错误前事件与效果标签一致；多态绑定行为明示；字典依赖不被延迟隐藏；嵌套块边界与源码位置正确。

## DN-009：编辑器、诊断与工程质量

**2026-12-29 · 类型使用处的 kind**

用户在 Ord 的注解中悬停 List、Elem 没有提示，同名 F 却显示构造器类型。此前检查器仅记录类型声明名，插件回退到值符号表。现在解析器在编辑器检查时记录类型名的源码范围，沿用类型检查的别名解析，在 List 脱糖和类型别名展开前保留拼写。别名参数的 kind 由展开后的右侧推断。插件 0.2.4 直接复用已有 kinds 字段，值位置仍显示构造器类型。代价是编辑检查要记录引用并传回更多位置。test/qol.py 和 test/editor-qol.js 覆盖类型与值同名、内建名、高阶别名、模块限定名和表达式范围重叠。

**2026-12-26 · 日常使用体验 P0（研究分支已验证）**

用户确认先做 P0，推迟可能改变语义的词法覆盖。research/hkt 从 66b006c 到 2ab0e8a 分三步完成检查与执行隔离、类型和 kind 展示、隐式槽位与已选实例依赖解释。保留原有实例搜索顺序和显式传参规则。查询单独名字仍显示泛化方案，查询带注解的表达式会实际检查注解。Hspec 435 例、金标、隔离与查询回归通过，插件使用 Node 模拟宿主测试。详见 [P0 记录和增量补丁](qol-p0-20261226/README.md)。

**2026-12-26 · 日常编辑体验与 Ability 依赖解释（讨论，方案待确认）**

用户询问诊断、VS Code、隐式参数和类型显示、Ability 依赖覆盖的改进空间。希望从调用处直接看懂需要的字典、实际选择和可覆盖位置。对照 main 4e2b87a 源码，在 research/hkt 66b006c 上实测，检查导入模块仍会执行文件写入。建议先移植检查隔离并防止插件异步旧结果覆盖新版本，再扩展检查协议。符号和调用点应分别提供量词作用域、显式及自动槽名、实例类型和求解来源，保留原有文本供旧客户端使用。方法局部 forall 不应在符号表里变成构造器外层量词。

在研究分支中，renderPair 的 show0 可单独覆盖，嵌套传入 showList 的 show0 也能只改变本次调用。优先为现有语法提供补全与展开，失败时显示依赖路径，保留同类型显式槽和既有搜索规则。全量搜索记录有体积与维护成本，建议仅按需展开。是否引入词法作用域覆盖、如何处理同类型多槽和已捕获字典仍待讨论。此次未修改源码或插件。

**2026-12-21 · 检查隔离（用户已要求开展第一轮，隔离验证，未采用到主源码）**。导入模块在类型检查期间实际触发打印和临时文件写入。为保持检查无程序副作用并保证每次请求一行 JSON，补丁将检查与执行模式分开，贯穿 Prelude、传递依赖和模块缓存。检查复用静态类型环境更新，暂时保留 Session 结构。独立模块接口留待后续评估。见[实现、代价和验收记录](p0-20261221/README.md)。

**状态：已实现（2026-11-13，第一版）。** 编辑器支持已落地：`interp --check-types <file>` 输出一行 JSON（表达式类型 + 定义 scheme + 可见名字 scheme + 带 Span 的诊断），VS Code 扩展 `editor/vscode-interp/` 用它做语法高亮、关键字/类型补全、悬停（实例化 + 泛化 scheme）、保存时波浪线。**未做**：完整 LSP、逐字符增量、语法错误恢复（语法错只能标出位置，给不出该文件其余部分的类型）。安装走官方 `.vsix`（`code --install-extension`）；VS Code 1.146 不加载 extensions 目录里的 junction，手拷目录也不登记 `extensions.json`。

初衷：代码增长后，查类型和诊断不能一直靠 REPL 与人工阅读；当前施工日志也不适合普通语言使用者。

目的：降低真实程序编辑与排错成本，让语义结果可以被工具消费。

建议先语法高亮、括号/注释/snippets 和静态补全。同时设计结构化检查输出，保存时给诊断和定义类型，再扩展 hover。文件检查接口只是候选，不声称已有 `--json`。

不能用显示用 Pretty 文本解析错误类型；需要稳定错误类别、Span、定义/表达式结果。主检查接口还要区分分析恢复、实际执行与会话提交。

完整 LSP 与“逐字符实时分析”推迟到需要增量同步和未完成代码恢复时。TextMate 只负责词法高亮，不能自行计算推断类型。

近期性质测试聚焦替换/合一关系、独立实例化、候选搜索不修改普通类型、效果传播与失败回滚。用语言编写中等程序检验组合表达，而不是仅以孤立小例子决定新功能。

### 2026-11-13 实施记录（第一版）

- **检查模式**：`interp --check-types <file>` —— 解析 + 导入（best-effort）+ 类型检查，**不求值**；输出一行 JSON：`types`（每个带 Span 的表达式类型）、`defs`（本文件定义名字 + scheme + 行号）、`symbols`（所有可见名字的泛化 scheme，供 hover 显示“定义处类型”）、`diagnostics`（带 Span 的错误）。
- **不再静默失败**：语法错（从 Megaparsec 错误取位置）、程序级类型错、导入失败都变成带位置的诊断；坏 import 只报诊断、其余代码照常检查（`types` 仍有）。语法错本身仍无法给出该文件其余部分的类型（无错误恢复解析）。
- **Span 类型收集**：`Counter.spanTypes` + `CProgram.cSpanTypes`，`Infer.inferExpr` 在每个 `At` 节点记录；`programCheckerCore` 用该批最终替换归一化；顶层表达式语句的替换不在 `ordSub`，在 `exprRes` 循环就地应用。
- **运算符 span**：`parseOpr` 给用户运算符包 `At span`，hover 能显示运算符自身的实例化类型；内建 `BOpr` 算术/比较运算符无独立 span。
- **扩展**：`editor/vscode-interp/`（TextMate 高亮 + 关键字补全 + snippets + hover + 波浪线），exe 经 `--check-types` 提供类型；路径自动探测 `dist-newstyle`，或用设置 `interp.executable`。
- **测试桩**：`Spec.progRun` 现在展开类型同义词并跨批保留（`prSyns`），与 `execBatch` 一致。
- 证据：`cabal test` 340/0、`run-golden.sh` 全绿；`--check-types` 在真实样例（含 import、多方程、do、运算符、类型错误）上实测。

## DN-010：学习范围与采用门槛

**状态：学习方向，不构成语言排期。**

动态类型、gradual typing、子类型、显式泛型、System F、kind、higher-rank、row、GAT、handlers 可用于理解替代设计。语言间类比帮助提出问题，但不能代替当前项目的成本和语义验证。

采用前至少回答：问题是否真实且重复；现有机制能否组合解决；是否需要新类型结构/求解规则；普通推断、候选一致性和模块可见性是否可预测；用户收益是否值得长期维护。

从“理论可表达”到“实验可用”再到“进入主语言”各自有独立门槛。近期优先路线见 [32](../TODO/32-当前路线与验收.md)，开放问题与实验范围见 [33](../TODO/33-设计实验与待决问题.md)。

## DN-011：用户自定义操作与深层 handler

**状态：2026-10-13 用户明确授权实施；已进入主源码（commit `2df939b effects and handlers`，当前 HEAD `9e56a12`）。2026-10-30 在主 exe 实测：Error/State 深层 handler 示例、`do` 块、`readFile`/`writeFile` 宿主接口均通过（见 LanguageReference 第 10 节）。隔离交付的完整代码与验证证据见 [36](../TODO/36-参数化Effect与深层Handler完整代码.md)。2026-11-13：FileIO 原语操作 `readFile`/`writeFile` 改名 `readFileRaw`/`writeFileRaw`（`Builtin` 的值绑定 / `builtinTEnv` / `fileIOEffDecl`、`Main` host、`TypeCheck` 保留名、Spec 回归测试同步），把 `readFile`/`writeFile` 名字让给用户在 Prelude 里写 raising 包装；Prelude 路径改为 `utils/prelude.itr`（`app/Main.hs` 的 `preludePath`、Spec 的 `preludeText` 同步）。**

初衷：用户编写 JSON 解析器时发现，仅追踪 Console 等静态标签，无法自然表达读取输入、更新位置、报告错误与中止计算。用户不希望把 State、Error 一一做成内建机制；希望用语言自身定义它们。

目的：让 effect 声明操作，handler 提供操作语义，类型检查器消除已处理的效果并保留其它需求。Ability 继续表示隐式字典依赖，不承担计算暂停与恢复。Console/FileIO 的真实外部行为由宿主提供默认处理器，用户也可以拦截并模拟。

用户确认的范围：参数化 effect、普通一等操作值、深层 handler、最多恢复一次且允许中止、完整操作覆盖、处理分支在目标 handler 之外运行、顺序块；同步修复 Map 暴露的局部字典约束传播与递归效果膨胀。这个确认取代 DN-007/E-08 先前推迟 handler 的排期，不代表同时采用整个 34 的所有愿景。

具体规则：`effect State s {get::Unit->s, set::s->Unit};`，操作所属效果自动加到第一条执行箭头。每个操作接收一个显式参数，多参数用 Tuple；操作自身的额外类型变量在 handler 分支中是刚性的全称变量。例如 `raise::e->a` 可以中止，却不能通过 `resume 1` 假装能返回任意 a。

Handler 写作 `handle State Int in computation with {return x->...; get arg resume->...; set arg resume->...;}`。恢复后的计算继续受同一 handler 处理；分支本身可向外层发出同类操作。相同 effect 名在一个未处理效果行中只携带一组统一后的类型参数；没有具名实例，运行时按最近的同名 handler 分派，不按参数类型动态选实例。

`do` 独立为严格绑定节点，不直接复用可能字典延迟的普通 let。非最后语句从左到右执行，最后表达式返回结果；纯 lambda 保持局部字典多态，执行效果的初始化采用保守泛化限制。Handler 的类型参数注解遵守同一个 def 的源变量共享规则。

错误与状态：Error 不自动回滚 State。`runError (runState ...)` 与 `runState (runError ...)` 的结果结构不同；解析器的 `attempt` 显式保存状态并在失败时恢复。交付包含可运行解析示例和这两种嵌套的回归。

代价：运行时新增可暂停计算及 continuation；一次性由运行时令牌检查，未加入线性类型。会话保留令牌使用记录，尚无独立的令牌回收机制。静态效果推断新增参数替换、残余效果屏蔽与最小递归解；并未给出一般高阶效果推断的完备性证明。

未采用：多次恢复、非确定性搜索、具名 effect 实例、资源区域类型、线程或异步、HKT/higher-rank 字段、自动能力继承。FileIO 当前只提供 UTF-8 文本整文件读写，失败返回 Either；需要可恢复 Error 时由用户包装，未将宿主 IOException 自动变成某个用户定义的 effect。

沿革补记：基础版 ability/fixed effect 已由用户采用；参数化 effect/handler/do 亦已进入主源码（commit `2df939b`）。当前 HEAD 为 `9e56a12`（旧记的 `594df6b` 是当时快照）。2026-10-30：主测试接口已迁移到当前源码，`cabal test` 283/0、`test/run-golden.sh` 全绿；旧 35 的“尚未采用”属于当时快照，已归档保留。

沿革补记（2026-10-30，补测与修 bug）：`test/Spec.hs` 新增“参数化 effect、handler 与 do”一组共 14 条断言，把此前的覆盖缺口补上（状态传递式深 handler、resume 只能用一次、abort 丢弃续体、嵌套 handler 转发、漏 arm 静态拒绝、effect row 与残余效果、拦截内置 Console、do 的左到右/强制初始化/遮蔽/嵌套/空块与末尾绑定拒绝），`cabal test` 297/0。补测中查出一处真实 bug 并修复：`inferHandler` 里为 Console/FileIO 各写了一份兜底 `EffDecl`，与 `Interp.Builtin` 的权威签名重复；FileIO 的 `readFile` 在 handler 侧被误标成 `String -> Either String Unit`，而宿主实际返回文件内容 `Either String String`（`app/Main.hs` 的 host 与 `Builtin.readFileTy` 都是 String），于是 `handle FileIO` 中 `readFile` 的续体拒绝字符串内容。修法：把 Console/FileIO 的操作签名收敛到 `Interp.Builtin`（`consoleEffDecl`/`fileIOEffDecl`，`builtinTEnv` 与 handler 兜底共用同一份），消除会再次漂移的重复来源；并加回归断言（去掉修复该断言即红）。

**2026-12-22 追加（研究分支 `research/dependent-types`，DN-006 追加 3 的 7c 方向）。** 用户问 resume-once 可否修改，并对「effect handler 当迭代器/流」感兴趣（effect 目前用得比预期少）。核查：一次性只是运行时令牌检查——`Eval.hs:65-68` 查 `rtResumeUsed`；`Runtime` 的 `rtResumeUsed/rtResumeNext`（`Types.hs:170`）由 `Main.hs:490/501` 跨批保存；单测 `Spec.hs:1950`；LanguageRef §10 同句。续体本身是纯闭包 `VResume i (Continuation (loop . k))`，删掉检查即可多次恢复；`FreshResume` 每次进请求会重新分配内层令牌。语义代价：重复恢复重放后续计算（Console 输出重复、工作重复）；State 是值传递的函数式 handler，每分支拿同一份 state 值。探针（当前 exe 实测，未入库）：`effect Yield a { yield :: a -> Unit }` + `eachList` / `collect` / `foldYield` / `mapYield` / `takeYield`（runState 式 lambda 线程计数）全部类型检查并运行通过；`ToYield c a` / `FromYield c a` 两个 2 参 ability 让同容器 `mapC : (a->b) -> c -> c` 无注解推断（list/Maybe 实测 `[2,4,6]`、`Just 42`），无中间 list、单遍；换容器的 type-changing 仍需结果类型注解。多恢复 `Choose`/`allSolutions`（`choose u res -> append (res true) (res false)`）**类型检查通过**，运行期被 `A continuation may be resumed at most once.` 拦住——只有这一处阻塞。结论：7c 单发部分今天可用（纯库）；多发只差删令牌检查 + 测试/文档/本 DN 旧确认的更新。待用户决定是否原型。

**2026-12-22 追加 2（Iterator / Traversal 方向讨论）。** 用户提出 `data Iterator a = Done | More a (Unit -> Iterator a)`，或「更大胆做 Traversal」。定位：Iterator 是 Yield/续体的去函数化（defunctionalized）版本——`res` 变成数据构造子、handler 变成 fold；纯值、持久（同一 iterator 值可反复遍历，多分支免费）、thunk 惰性、无需运行时改动。探针实测（当前 exe）：`Iterator`（含 `Unit -> Iterator a` 函数字段递归）与 `fromList/mapIter/filterIter/takeIter/toList/foldlIter/nats` 全过（无限流 filter/map/take 得 `[0,4,16,36,64]`；`let it = fromList [1,2,3] in (toList it, toList it)` 得 `([1,2,3],[1,2,3])`）；无注解 `eachIter` 推断出效果多态 `(a0 -> {e0} a1) -> Iterator a0 -> {e0} Unit`（可带 Console 回调）；惰性变换器 `mapIter2` 只能纯（thunk 无效果行）；`data CI a = CMore a (Unit -> {Console} CI a)` 声明可过，但纯递归构造被 signature 开行 vs `{Console}` 的 checkEff 拦（无效果行参数化，效果流仍归 Yield/handler）。T1 一等 `Traversal c a = { walk, build, refill }` 跑通（`listT` + tmap/tfilter/ttake/tfold/tcollect 实测 `[10,20,30]`、`[2,4]`、`[10,20]`、`10`）；但元素类型一变 c 就变，表达不了 type-changing map（缺 HKT 的 `f a`）；`refill` 可做保形替换（Map 键/树形）。T3 Church `type Fold r a = (a -> r -> r) -> r -> r` 跑通 mapFold/filterFold/collectFold，且 `foldToIter` + `natsFold` 得到无限 Iterator `[0..5]`；零逐元素数据分配、rank-1。T4 optics `Traversal = ∀f. Applicative f => (a -> f b) -> s -> f t` 需 HKT + rank-2。待用户选型。

**2026-12-22 追加 3（handler 剥标签的精确性与 effExclusions 失效，待决策）。** 用户问 `silenceCompose` 实例化结果是否是正确的语义。实测（当前 exe）：`silenceCompose pureF pureF / consoleF pureF / pureF consoleF / consoleF consoleF` → `String -> String`、`String -> String`、`String -> {Console} String`、`String -> {Console} String`；`h2 f g x = handle Console in f (g x)` 方案相反（内侧 g 被拆成 `{Console,e1}`，f 留 `{e0}`）；`h1 f x = handle Console in do { putStrLn "fix"; f x } with …` 得 `(a->{e0}b) -> a -> {e0}b`，`h1 consoleF : String -> {Console} String`（body 行已有 Console label 时 inferHandler 不拆变量）。判断：按「行=上界」是 sound（只会多报，不会漏报），但不精确且非对称——运行时 handler 捕获整个 body 的 Console（f、g 的都捕），类型只剥被拆开的那一个行变量；拆谁由 `inferHandler`（`Infer.hs:707` 起）只 `S.findMin effVars` 且 App 推断先推断参数（内侧 `f x` 先拿小 id）决定；理想残余是 `(ε1∪ε2)\{Console}`，四个调用应全纯（或至少两侧对称）。另有实现缺陷：`effExclusions` 掩码实际失效——`unionEff`（`Common.hs:79`）对只在单侧出现的变量取 `S.intersection`（缺省 `S.empty`）把掩码清零，`unionsEff = foldr unionEff emptyEff`（`Solver.hs:85`）使 `resolveEff` 每次都清掩码；`removeEffs` 的无参效果分支又总是走 `removeEff` 掩码路径，结果 `{e0 \\ Console}` 永远打不出来（docs §10 / CodeGuide 的描述当前不成立，golden 无依赖）。修复取向：A 在 handler 边界拆掉 body 行里所有未解行变量（参数 `{Console,e0}`/`{Console,e1}` → 结果 `{e0,e1}`）；B 修 `unionEff` 的掩码合并、让 `removeEff` 掩码生效（参数 `{e0}`/`{e1}` → 结果 `{e0 \\ Console, e1 \\ Console}`，更贴近原设计意图）；两者都要补四条调用 + h1/h2/h3 的回归并复核 `effRels`/`validateEffects` 与性能。待用户决定是否修或原型。


**2026-12-28 · 递归构造与延迟执行的效果边界**

用户在 repeat 和 Container.Stream.List 再次遇到构造 Stream 时错误要求 Yield。旧检查在递归调用仍有开放效果变量时，直接把 run 回调允许的非空闭行写入该变量，随后与构造函数的纯调用冲突。现对递归组暂存此类上界，在组内箭头统一后、泛化前重新检查。已知越界的效果仍立即拒绝。构造 eachList r 后须调用其 run Unit 才能继续发出元素。回归覆盖首项中止、Iterable 的跨类型调用、互递归、Console 越界与错误返回 Stream。主目录 Hspec 440 例通过，完整金标通过。

**2026-12-29 · Stream.map 回调的效果上界**

用户询问为何 map 的参数是 `a -> {Yield b} b`。输出流的 run 允许 Yield b，回调在这个范围内执行。当前推断允许纯回调和额外发出 b 的回调。实测本地 Effect.Stream 对单个输入分别得到 [2] 与 [1, 2]，Console 回调被拒绝。保留该行为，增加独立回归。若要保证每个输入恰好对应一个输出，需要另行决定是否限制回调，不在此次问题修复中改变现有程序的含义。

## DN-012：TypeCheck 的 HM 设计笔记

2026-10-23。用户要求整理当前 TypeCheck 的设计细节，重点是 HM 类型系统的设计经验与实现技术，本应记录于 `dairy/TypeCheck.md`（**2026-10-30 核对：该笔记文件当前不在仓库中，原相对链接已失效，内容待补**）。目的：建立替换、统一、实例化、泛化、作用域和状态提交的不变量，便于用户自行排错及后续维护。

本次仅整理文档：以主工作区 HEAD `d10efca` 和阅读时的未提交源码为观察基线，区分基础 HM、implicit/elaboration 和 effect/handler 扩展，不把当前实现当成已经证明正确的规则。笔记记录阅读顺序、教学伪代码、当前函数位置、测试建议及待审计点；未重新编译运行，不引用历史隔离测试数字证明当前版本正确。

用户已确认编写笔记；文内审计点及未来改进仍是建议，未据此修改主源码或新增语言规则。主 `src/`、`app/`、`utils/` 保持不变。

## DN-013：模块导入的作用域、身份与可见性

**状态：用户 2026-10-17 提出“把 import 相关的内容好好更新一下”；2026-10-23 用户授权直接改代码后，已按 V1（作用域隔离）在主源码实施。** 主 `src/`、`app/`、`utils/` 本次已由助手按用户授权修改；实现记录见本节末尾，剩余阶段见 [37：模块导入重构](../TODO/37-模块导入重构.md)。

问题/初衷：当前导入把依赖加载进同一会话，模块又在调用者会话上编译。结果是依赖的名字、别名、字段、算子、隐式候选全部泄漏；用户无法为已作为依赖出现的模块另取别名；同一文件的不同路径写法会变成两个互不兼容的类型宇宙；模块行为还会随 REPL 历史和 import 顺序变化。用户希望把 import 的语义、诊断和可用性一次理清。

现状与证据（2026-10-17 在隔离副本复核）：

- 依赖泄漏：`import P` 后可直接访问 `L.leafVal`；再 `import leaf as Lf` 被 “already imported as L” 拒绝。
- 模块不是隔离编译：REPL 先 `def map f l = []` 再导入使用 `map` 的模块，`doubleAll` 返回 `[]`；先导入则仍用 Prelude 的 `map`。模块还能看见调用者导入的 `A.f`（自己并没有 import A）。
- 路径身份：`utils/data/Map.txt` 与 `./utils/data/Map.txt` 被当作两个模块，产生 `M.Map` 与 `M2.Map`。
- 算子不限定：模块内 `def (***)` 导入后全局可用；`infixl` 也无模块归属。
- 隐式候选泄漏：模块的 `implicit def ordFoo` 进入调用者搜索空间。
- 导入环无诊断；缺文件后文件后续语句仍执行；`:load` 与 import 混用留下重复定义。
- 关键可行性：模块闭包在创建时捕获环境。隔离实验在加载后删除依赖的运行时名字，`B.useA 5` 仍返回 `6`；因此“加载后裁剪依赖值”可行，但类型层/运行层必须同步裁剪，且导出签名可达的类型、构造器、能力、效果不能裁。

目的：模块编译环境只由 Prelude 与该文件自己声明的导入决定；用户导入只引入“该模块的导出”；同一文件只有一种身份；别名只属于用户显式导入；错误可定位。

方案（详见 37）：A 最小修复（路径规范化、环检测、失败即停、诊断、import 行解析、`qname` 多点、幂等）；B 作用域隔离（在 A 之上做模块编译环境、导出集合、加载后裁剪、别名表重做、`:modules/:unimport/:reload`，推荐作为 V1）；C 完整模块系统（canonical module id、引用解析 pass、导出列表、选择性导入/hiding/re-export、算子前缀、字段类型定向）。建议 A→B→C 渐进。

V1 可见性建议：导出本文件顶层值、类型、构造器、能力、效果、别名、字段与 fixity；依赖的普通值不导出；导出签名可达的依赖类型/构造器随之透传（当前没有抽象类型，否则调用者无法标注 `A.Col`、无法构造 `A.Red`）；隐式候选按“导出签名可达”导出。

代价：依赖泄漏带来的写法会失效（现有 `utils/Json`、`utils/data/Map` 与测试可能依赖），需要迁移；canonical 类型身份需要引用解析和显示映射；算子/字段归属、候选可见性都要单独决策；测试与文档成本明显高于一次小修。

2026-10-17 待决：①类型/构造器是否按可达性透传；②隐式候选默认导出策略；③算子 V1 全局+冲突检测还是直接前缀；④字段 V1 全局唯一还是类型定向；⑤同一模块是否允许多别名（V1 建议只允许一个，V2 用 canonical id）；⑥`:load` 是否严格清理；⑦文件内 import 是否继续 hoisted；⑧是否保留过渡开关；⑨别名与类型名冲突按错误处理。以上确认后再更新语言参考。

2026-10-23 复核（主工作区 HEAD `d10efca`）：import 相关代码没有变化，上文列出的泄漏、非隔离编译、路径身份、算子全局、候选泄漏、环与缺文件行为全部重新实测成立。本轮 HEAD 已修的是相邻问题：`|`/`$` 进入 `isOpChar` 且用 `reservedOps` 拒绝保留符号，`|>` 取代 `=>`；`type` 右值在声明处展开并做类型检查；同一作用域重定义 data 改为直接报 `Duplicate data declaration`。最后一点直接影响导入重构：`:reload` 与重新 import 必须先卸载旧导出（类型/构造器/字段/别名/同义词），否则第二次加载必然失败；这一约束已写入 37 的 Phase 1 陷阱与验收清单。

2026-10-23 实施记录（V1 已采用到主源码）：用户明确要求“直接帮我改代码”，在 `app/Main.hs`、`src/Interp/Types.hs`、`src/Interp/Parser.hs`、`src/Interp/Builtin.hs` 实施了作用域隔离。采用的默认决策（未逐条等待确认，均取 37 中的推荐项）：①类型/构造器/效果按导出签名可达透传，可达类型的构造器值也一并导出；②模块自己的 `implicit def` 全部作为候选导出，依赖的候选不导出；③算子保持全局，`applyView` 检测同名冲突；④字段保持全局唯一，跨模块重名报冲突；⑤一个模块只允许一个用户别名，换名先 `:unimport`；⑥`:load` 仍是脚本模式（不清理旧定义），`:reload` 针对导入先卸载再加载；⑦文件内 import 继续 hoisted；⑧不保留过渡开关；⑨别名与内建类型名冲突按错误处理。另外：模块编译环境固定为 Prelude/builtins（不继承调用者会话）；模块闭包在加载时捕获依赖值，因此加载后可安全裁剪依赖的普通值；模块失败不提交、缺文件/解析失败停止当前脚本。迁移：`utils/Json/analysis.txt` 原先依赖 `parseJson.txt` 的传递泄漏使用 `E`/`M`，已补成显式导入（`../Effects.txt as E`、`../data/Map.txt as M`）。

2026-10-23 验收证据（隔离副本 `%TEMP%\interp-hunt3`，GHC 9.6.7，`cabal build exe:interp` 通过）：`test.txt` 与 `test/parse-errors.txt` 金标通过（后者因错误信息新增文件路径而更新期望）；依赖值不再泄漏（`L.leafVal` 报 unbound，`P.parentVal` 正常）；`import leaf as Lf` 可成功；模块看不到调用者的 `map` 与其它 import；`./x` 与 `x` 归一为同一模块并拒绝重复别名；环、缺文件、字段/算子冲突均给出定向错误且不再执行后续语句；类型/构造器/效果/记录字段/类型别名/隐式候选跨模块可用；`:modules`、`:unimport`、`:reload`（含 data 类型）工作；Map 库与 JSON 解析（`parseJson.txt`、`analysis.txt`）端到端通过。

验收：见 [37 §12](../TODO/37-模块导入重构.md) 的清单，至少覆盖路径归一、环、缺文件、隔离、依赖不泄漏、类型透传、别名重命名、幂等/reload、错误定位与全量回归。

2026-11-14 实施记录（Stage 1+2 已采用到主源码）：用户拍板「方案甲：文件名 = 模块名 + 搜索路径」，并确定：选择性导入只在显式 `unqualified` 时去掉前缀、且必须带正选择列表；重定义报 duplicate；dotted 模块名；隐式字典默认自动导入但可 hiding。落地：①语法——`module Data.Map (a, T, (op));` 头（点分大写名、最多一个、导出列表可选），`import Data.Map [as M] [(sel) [unqualified] | hiding (sel)];`，旧路径导入保留且仍要求 `as`；②解析/加载——`moduleHeaderOf`/`stripModuleHeader`，名字导入在 `[".", "utils"]` 搜索并校验头名，导出列表经 `restrictExportsByList` 裁剪（列类型带构造子、列 effect 带操作），`applyImportSel` 做选择性/hiding，`checkSelNames` 报未导出名，`checkBareClash` 报裸名与本文件定义冲突，`addBareIfNeeded` 注入裸值；③类型身份——新增 `Qualify.renameTypeRefs(Stmt)`，类型检查前把裸名 `TCon`/`PCtor` 改写为限定名；裸名表 `sBare` 随 Session 传播（`applyView` 合并、`restrictSession` 清空、`:unimport` 精确撤回），REPL、`:t` 与模块体同样生效；④库迁移——`utils/data` → `utils/Data`（`Data.Map` ⇒ `Data/Map.itr`，Windows 大小写不敏感曾掩盖目录名不匹配），`parseJson.itr` 改用名字导入；`editor` 示例同步。证据：`cabal test` 341/0，`run-golden.sh` 全绿，新增 `test/modsel*.txt` 四组金标（选择性+裸名、裸名冲突、导出列表、hiding），parsejson 端到端仍绿。

2026-11-14 追加（跨行模块头）：用户反馈导出列表只能写一行不方便。`moduleHeaderOf` 改为基于 `moduleHeaderSpan`——从模块头起始行解析（megaparsec 记录的 `stateOffset` 换算被消费的行数），导出列表可跨行；`stripModuleHeader` 按起止行号整段清空且保留行数，正文/报错行号不变。头部行尾不得再跟正文（报 `unexpected content after the module header`），多个头仍报错。复用的两条边界：没有 `;` 也可，头部后面的行必须从新行开始。`utils/Data/Map.itr` 改用多行完整导出列表，`test/modsel-exp.txt` 也改成跨行写法作为金标。VS Code 扩展同步：`module`/`hiding`/`unqualified` 高亮与补全，新增多行 `module` snippet 与名字导入/裸名/hiding 导入 snippet（0.2.0）。

2026-11-16 追加：导出列表补齐对本模块**自己的**类型/构造子/effect/ability/同义词的裁剪（此前只裁值与算子，`PState` 这类内部类型会以 `C.PState` 泄漏）；依赖模块的可达类型仍按 V1 的可达性规则透传，保证签名里的 `T.Table` 可被命名。首个数据处理库 M1 落地：`utils/Data/Table.itr`（Table 模型 + 访问器）与 `utils/Data/Csv.itr`（RFC 4180 子集解析/序列化 + `Error CsvError` 入口），验收 `test/csv-m1.txt` 已入金标。


### 2026-10-24：传播约束的命名与字典共享（讨论中）

接续 DN-002。用户在 `AGENTS/_adjust.md` 发现：`g x y z w = (x < y, z < w)` 推导出两个类型不同却同名的 `o` 槽，无法通过现有按名字选择的 `@{o=...}` 唯一指定。此前遗漏 @ 的示例已由用户撤回，不作为缺陷证据。

另一个问题是 `h x y = (x < 1, y < 1)` 合并为一个 `Ord Int` 需求后，调用者无法分别控制两处比较。建议区分：一个槽表示共享字典；两个槽表示独立选择；两槽仍可显式传入同一字典。因此不建议默认按调用位置拆开全部需求，也不建议隐去真实约束。独立选择时先由定义者显式声明两槽，并在内部两个调用处用 @{o=...} 连接；普通推导保留共享行为。

待决设计：对自动传播的不同类型同名槽，选择要求显式命名的稳定接口，还是自动消歧名字并建立可追踪来源。自动编号会让重排或增加内部需求影响公开参数名；不能仅修改 Pretty，需同步 Scheme、Wanted、分组和显式调用匹配。用户尚未确认方案。本次仅静态讨论，没有修改或运行实现，也不声称旧隔离测试覆盖当前问题。


### 2026-10-24 实施：自动槽命名与按类型合并

接续前述讨论。用户接受按能力分别使用 ord0/ord1/show0 的编号，并明确要求直接修改。已在保留用户 AutoImplicit/wtdSearch 等前置改动的基础上补齐传播分组、命名、递归临时接口与最终 Scheme。自动需求按类型合并；本地显式参数保留名字与独立性；自动槽名不用于候选按名搜索。普通非递归局部 lambda 使用开放孔路径外传捕获需求；查询 :t f 保留已有槽位，新包装定义重新推导接口。

目的：解决 g 的不同类型同名槽无法显式指定，同时保留 h 的默认共享语义。代价：包装/let 别名的传播接口可能由原参数名改成 ord0，同类型传播槽会合并；调整定义内部需求顺序可能改变编号。长期稳定接口仍应显式命名。具体规则、改动和验证边界见 [38](../TODO/38-隐式需求自动命名与合并.md)。

严格编译与独立端到端验收已在当前源码隔离副本运行。原始 test/Spec.hs 的旧导入在基线不能编译；另用兼容接口的 398 条历史套件作对照，基线和修改后为同样 7 失败，相关命名期望已按新规则更新，不声称全量测试全绿。交付日志保留在 interepter-autoimp-lab-20261024/build-autoimp，写回后另外重建主源码并运行同一端到端用例。app/utils 未改动。

**2026-12-29 · 显式重导出（初步讨论）**

用户询问显式重导出的用途和必要性。在当前本地 Stream 模块上实测，单独导入 Container.Stream.List 可用 eachList，不能通过该别名调用依赖模块的 each。额外导入 Effect.Stream 后，each 可找到 List 实例。若多个子模块需要稳定的统一入口，可考虑独立聚合模块按名转发公开定义，保留规范身份，隐式候选须明确选择。需处理重名、重复导入和卸载时共享名字的可见性。现有两次导入可用，建议等出现重复需求再实现。语法与候选策略待定。

**2026-12-29 · 用户决定实现至 R2，已落地**

R1 用 `A.foo` 按名转发，R2 用 `module A` 整体转发此次导入的公开集合。保留默认导入边界，不做 R3 改名。聚合模块可把流操作与选定的实例组织为一个稳定入口。整模块转发会跟随上游新增的公开名字，可能引入重名或新隐式候选，需要稳定接口时优先按名列出。

实现将公开拼写映射到定义处的规范名，另行保存类型检查所需的签名依赖和来源文件。选择列表外自动参与本地搜索的隐式候选不自动转发。同源声明去重，异源同名拒绝，卸载时保留其他路径仍在引用的声明。导出列表解析结果由文本列表改为 `ExportItem` 列表。

本地 Stream 入口转发 `module S` 与 `L.iterableList`，单次导入后 `S.fromYield (S.each [1,2,3])` 得到 `[1, 2, 3]`。独立回归见 `test/reexports.py`，覆盖多层转发、记录、effect、隐式候选、可见性、冲突、检查服务和 REPL 生命周期。用法见语言参考 §9.3。

## DN-014：SCC 依赖与泛化 —— `deps` 参数误判 bug（2026-11-13 修复）

问题/初衷：用户定义的 `$`（`def ($) f x = f x`）在 Prelude 里被特化成 `((Bool -> Bool) -> (Bool -> Bool))`，导致 `readFile` 里 `raise $ FileError …` 报 `expected FileError but got Bool`；hover 的泛化 scheme 也随之变单态。

根因：`Eval.deps` 用 body 的 `freeVars` 计算依赖时**没有扣掉函数自己的参数**。`$` 的参数叫 `f`，而用户又在 Prelude 里加了顶层 `def f`，于是 `$` 被误判为依赖 `f`、与 `f` 形成假循环 SCC；循环组按单态推断，`$` 被 `f` 的 Bool 用法统一成单态。

修复：`deps` 改为 `freeVars body` 减去 `map paramName ps`（显式 + 隐式参数）。runtime（Eval）与 typecheck（TypeCheck 共用同一 `deps`）一起修正。

验证：Prelude `$` 恢复多态 `Forall a0 a1 e0. ((a0 ->{e0} a1) -> (a0 ->{e0} a1))`；`interp --check-types utils/prelude.itr` 0 诊断；`cabal test` 340/0、golden 全绿。

代价/边界：这是潜伏 bug——任何“参数名恰与某个顶层 def 同名”的函数都会中招；修复严格更正确（去掉假依赖），但会改变受影响程序的 SCC 分组（只影响原本误判的组）。同日的运算符 AST span（编辑器支持，见 DN-009）与此独立。

## DN-015：数据处理库（Table / Csv / Group / Report）与 M1–M3 验收（2026-11-23）

问题/初衷：用户想用一条真实管线（CSV → 过滤/分组/聚合/排序 → 报表，读写真实文件）试水最近的模块系统、effect、隐式字典与 unqualified 导入。

采用形态：`utils/Data/Table.itr`（stringly 行模型 + 访问器 + 行列变换 + 稳定归并排序，非法数值永远排最后）、`utils/Data/Csv.itr`（RFC 4180 子集：引号/转义/引号内换行、CRLF 归一、BOM/空行跳过、参差行报行号；`CsvError` 与 `PipelineError = PF FileError | PC CsvError`）、`utils/Data/Group.itr`（按 key 字典序分组 + count/sum/avg/min/max，非法单元格跳过，avg 整数除）、`utils/Report.itr`（等宽文本表 + Markdown 表，`|`/换行转义）。

关键决策：①错误统一走参数化 `Effects.Error`，纯层抛 `CsvError`、文件层包成 `PipelineError`；②排序不用 prelude 的 `sort`（快排且不稳定），自写稳定归并；③`FilePath` 保持 `type = String`——评估过 `data FilePath = FilePath String`：本语言无 newtype/deriving/coercion，包裹后字面量、拼接、`Show/Ord` 与 `FileError`/Json/Csv 全仓调用点成本高，收益只有自描述，暂不引入；④库层 API 一律显式列在模块头导出列表里。

验收：`test/csv-m1.txt`（16 个解析/序列化用例 + round-trip + Table 访问器）与 `test/pipeline.txt`（真实读写 `test/sales.csv`/`test/bad.csv` → `test/out/summary.csv` + `report.md` 并读回）都已入 `run-golden.sh`（marker 过滤，避免模块回显行号抖动）；`cabal test` 347/0。

代价/边界：整文件读入内存；递归深度约几千行（解释器无尾调用优化）；无 Float（avg 为整数除）、无 schema 推断、无 join/pivot、无流式；报表按码点对齐，CJK 双宽会偏。性能优化（一次遍历的聚合、CSE/TCO）按基准数据再决定，见本轮性能讨论。

## DN-016：Canonical 模块身份——别名只作用于源码层（2026-11-24）

问题/初衷：用户在 REPL 里先 `import Data.Csv`，再 `import Data.Table`（默认别名 `Table`）、`import Effects`（默认别名 `Effects`），结果 `loadCsv` 的类型是 `T.Table`（Csv 源码内部 `import Data.Table as T` 的别名），与 `Table.Table` 不兼容；`runError` 也一样——Csv 的 effect 标签是 `E.Error`，用 `Effects.Error` 的 handler 接不住，成功路径的类型里错误类型退化成无约束变量，失败路径直接 `Unhandled effect operation: E.Error.E.raise`。根因是类型/构造子/effect 身份按**调用者/源码别名**字符串比较，模块内部依赖别名会随导出签名泄漏。既有金标没炸纯属巧合（parsejson 恰好也 `import Effects as E`）。

方案（已实施，用户要求“一劳永逸”）：别名只保留为源码层访问前缀，**模块身份一律用规范名**——模块头声明的名字（`Data.Table`）；无模块头的路径导入回退到别名。具体：①`ModuleRef` 新增 `mrName`；`loadModule` 用规范名 `qualifyProgram`，并用模块自己的「导入别名 → 规范名」表先跑 `Qualify.resolveAliases`；导出集合、`restrictExportsByList`、`applyImportSel`、`addBareIfNeeded`、`checkSelNames`、`unloadModule` 全部改用规范名前缀。②顶层批次在 `execBatch`/`checkTypesFile`/`doTypeOf` 里用 `sessionAliasMap`（`sImports` 的别名 → 规范名）执行 `resolveAliases`，把 `T.foo`/`T.Table` 与 `E.Error` 解析成规范名，运行期构造子名也随之统一。③同一个规范名被两个不同文件声明时在导入期报错（模块体内与顶层 `applyView` 各查一次）。

行为变化：`show`/`:t`/错误信息/模块回显显示规范名（`def Data.Table.headers`、`ModSelP.b`）；`test/modsel-hidden.expected.txt` 因此更新。新增回归 `test/alias-id.txt`：故意用默认别名（`Table`/`Effects`/`Csv`）消费内部用 `T`/`E` 的库，覆盖类型统一、错误捕获与写文件。`cabal test` 347/0，`run-golden.sh` 全绿。

剩余边界：一个模块仍只允许一个用户别名（换名先 `:unimport`）；无头文件规范名回退别名，同一文件经不同别名仍是不同身份；编辑器 hover 的 symbols 现在输出规范名，按别名写的限定引用（`T.foo`）需要扩展侧再做一次别名映射（后续）；`resolveAliases` 不改写 `Handle` 的操作臂名（裸名）与算子名（全局）。

## DN-017：Float 与数值字面量（flex vars + 边界默认化，2026-11-24）

问题/初衷：数据管线只能算整数，`avg`/金额/比率需要小数；同时希望 `5 + 1.2` 能work，而不是强制 `5.0`。评估过 Haskell 式 `Num a => a`、`Int :<: Float` 子类型与完整 Num ability：子类型要重写统一/强制转换且与 ability 字典的 coherence 冲突，被否决；完整 Num ability 推迟（待第三种数值类型或用户自定义数值类型时再做）。

方案（已实施）：①新增 `TFloat`/`VFloat Double`、浮点字面量 `1.5`、`Ord`/`Show` 实例与 `floatCompare/floatShow/stringToFloat/intToFloat/floatToInt` 原语，prelude 提供 `toFloat/fromFloat/readFloat`；②整数字面量推断成**数值柔性变量**（`Counter.numFlex`），只允许落成 Int/Float：算术 `BOpr` 先统一操作数，再由 `numericType` 接受 Int/Float/柔性变量（普通类型变量仍按旧行为钉成 Int）；`^` 保持 Int-only；③默认化：`closeBinding`（def/顶层表达式边界）、`typeChecker`、`settle` 每轮与批次边界把未决柔性变量默认 `Int`，纯 do/let 内部不默认（共享变量可见后文约束：`do { a = 5 + 2; b = a + 1.2; b }` → Float）；泛化排除柔性变量的根（`flexRootsOf`），因此绑定共享、按 MR 风格单态；④字面量定稿：类型检查后用 span 类型表把 Float 位置的 `ILit` 改写为 `FLit`（`Qualify.floatifyLiterals`），保证运行期值与类型一致；⑤误用检查：柔性变量落到非数值具体类型时报 `NumericLitMismatch`（如 `if 1 ...`、`[1,true]`），错误带表达式 span；隐式约束求解前先默认化，避免 `show 5` 的伪歧义。

语义与限制：整数字面量与 Float 的混合由字面量承担；**非字面量 Int 与 Float 仍是类型错**（无子类型）；模式字面量 Int-only；`^` 不支持 Float 底数；`Float` 是 IEEE 双精度（NaN 的 `==` 为 false）；默认化是 MR 风格的（`def x = 5` → Int，`def f x = x + 1` → Int→Int，`def h x = x + 1.2` → Float→Float）。

验证：`cabal test` 357/0；`run-golden.sh` 全绿（新增 `test/float.txt`）；基线中既有的类型错误文案按新规则更新（如 `1 2` 报 “numeric literal cannot have type function”，`if 1 ...` 报 Bool）。编辑器扩展补 Float 高亮/补全。

## DN-018：数值塔落地——算术移入 prelude 的 ability（2026-11-25）

背景：Float 之后 `<`/`Ord` 已是 prelude 泛型，但 `+ - * / ^` 仍是内置 `BOpr`，导致 Int/Float 各写一套。用户选择「一个 Num 承载公共操作 + 独立 Fractional」的平铺方案（方案 A/2）：`Num` 含 `fromInt'/plus'/minus'/times'/negate'/abs'/signum'/pow'`（`^` 的指数固定为 Int），`Fractional` 只有 `divide'`；不引入 superclass（原型证明现有解析器不会自动把父字典当给定），泛型签名需要哪几个能力就写哪几个约束。

语言侧：`opTable` 只留 `== !=`（删除 `OArith/LitOpr/OpLt…`）；一元负号 `-e` 抽象为 `0 - e`（字面量仍直接折叠，并穿透 `At`，避免在 Num 实例里自引用）；新增原语 `intAdd/intMinus/intTimes/intNeg/intDiv/intMod/intPow`、`floatAdd/floatMinus/floatTimes/floatNeg/floatDiv/floatPow/floatSqrt/floatExp/floatLog/floatPowF`（`intDiv/intMod` 向下取整；除零/负指数沿用原错误；Float 走 IEEE）；`BOpr` 推断/求值只剩相等。

prelude：`Num`/`Fractional` ability、`+ - * / ^ fromInt abs negate signum` 前缀函数与 fixity、`numInt/numFloat/numComplex/fractionalFloat/fractionalComplex` 实例；`div/mod/even/odd/gcd` 改为 Int 普通函数；`sum` 用 `fromInt 0` 保持多态；`_showInt` 改用整数原语；Complex 的 `pow'` 从恒等改为真正的整数幂，乘除复用 `_complexMul/_complexDiv`，`negate'/fromInt'/show` 修正。`**`/`sqrt` 此时仍是 Float 专用，Floating 接口见 DN-019。

实现细节：算术 helper 的隐式参数是命名的，因此具体类型的约束会以 auto 命名隐藏参数进入 def scheme，调用点自动补；为减少噪音，`Pretty` 在显示层隐藏「auto 命名的**闭合**字典」（`{num0 :: Num Int}`），显式命名槽与开放约束仍显示。曾尝试在 def 边界直接解闭合 named 约束，但会与会话/递归 SCC 的预置 scheme 产生洞不一致（递归调用把字典当首参），已回退；相关测试迁移见 Spec。

验证：`cabal test` 357/0；`run-golden.sh` 全绿（`test/expected.txt`、`test/float.txt`、`test/check-types.expected.json` 按新语义重生成；`test.txt` 的 `1/0` 改为 `div 1 0`）。测试基建：`runSrc`/`progSteps`/`okProg` 改为 prelude 起点（运算符不再是内置）；`test/check-types` 新增 `(+)` 的 span 类型。

## DN-019：Floating/Complex 收尾、Number 聚合与求值性能（2026-11-26）

Floating：prelude 增加 `ability Floating a = Floating { sqrt', log', exp', powF' }`，`sqrt/log/exp/(**)` 泛化为 `{f :: Floating a} =>`；Float 实例直连原语；Complex 移到 `utils/Num/Complex.itr`，用极坐标实现 exp/log/sqrt，`powF' = exp (y * log x)`。回归：`test/complex.txt`（norm、sqrt、exp、log、`z ^ 2`、正负虚部显示）。

Number 聚合：`Data.Group` 保留 Int 与 Number(Float) 两套聚合（sum/count/avg/min/max）；`Data.Table` 增加 `sortByNumberColumn(Desc)`（`readFloat` 解析，非法值排最后）。`test/numcols.txt` 验收；数据管线 `test/sales.csv` 增加 price 小数列，summary 混用 `sumIntCol`（金额/数量）与 `sumNumberCol/avgNumberCol`（price），按 avg_price 小数降序排序。

求值性能（重大）：profiling 显示 `mapFailure` 占 62% 分配——它把 span 递归映射进 continuation，`At` 节点层层重新包 continuation，链长随执行步数增长，整体 O(n²)。改为只给计算头部补 span（`Primitive`/`Request` 自带 `Maybe Span`，失败时 `runC.atSource` 挂上）：200 行 CSV 的 `loadCsv` 从 67 s / 188 GB 降到 1.3 s / 2.9 GB；fib 27 6.7→3.8 s，H_4000 6.8→0.7 s。深度守卫 `maxDepth` 10000→100000：计数器实为「累计应用层数」（尾递归也累加），2000 行 CSV 解析需要 >50000 步；失控递归仍在 ~3 s / 77 MiB 被 `Recursion Limited` 拦住（golden 体检超时相应放宽到 15 s）。

基准：新增 `bench/`（2000 行 CSV 管线、fib 27、H_4000、1000 元素排序），`bench/run.sh` 记录墙钟与 `+RTS -s` 分配，基线见 `bench/results.md`；exe 开 `-rtsopts` 以便取分配统计（仍是默认 -O0）。

验证：`cabal test` 357/0；`run-golden.sh` 全绿（新增/更新 `test/complex.txt`、`test/numcols.txt`、`test/pipeline.txt`）；`bench/run.sh` 四个基准均通过自校验。

## DN-020：字面量重载——上下文适配（保留 MR，整数 + 小数）（2026-11-26）

背景：Floating/Complex 之后，`z + 2`、`2 * z`、`z + 1.5` 仍不成立——字面量只能落 Int/Float。用户选择「上下文适配、保留 MR」：字面量在上下文已确定时可落到任意 `Num`/`Fractional` 类型，但无注解函数里的字面量变量不泛化（`def inc x = x + 1` 仍是 `Int -> Int`）；整数与小数都支持。

推断与默认化：`FLit` 额外携带精确的分子/分母（parser 算 `digits / 10^小数位`）。`ILit` → `NLit IEnv Integer`（`Counter.numFlex` 柔性变量）；`FLit` → `RLit IEnv Double Int Int`（`fracFlex`）。字面量不再生成隐式约束：字典在定稿阶段才需要，否则 prelude 里 `numInt` 等实例的自身字面量会在编译它们自己时自引用。默认化带出目标类型：未决的整数根 → `Int`，小数根 → `Float`；整数与小数共享同一个根时优先 `Float`（Int 可无损进 Float）。

定稿（TypeCheck.hs `elaborateLiterals`）：整批检查完后按 span → 最终类型表消去 `NLit`/`RLit`。`Int`/`Float` 变常量（`ILit`/`FLit`，快速路径与旧行为一致）；其它具体类型 `resolveWanted` 出 `Num T`/`Fractional T` 字典，用 `projectionExpr` 投影 `fromInt'`/`fromRational'` 现场构造（如 `fromInt @Complex 3`）。类型里还有自由变量（`let (a,b) = 1 in ...`）或找不到实例时报 `NumericLitMismatch`（保持旧文案与 span）。定稿错误按语句隔离：表达式记 `TyExpr (Left …)`、def 记 `TyDefFailed`，不拖垮整批。

配套改动：`Fractional` ability 增加 `fromRational' :: Int -> Int -> a`（Float/Complex 实例：`floatDiv (intToFloat n) (intToFloat d)`）；顺带修了 `ctorFields` 的去重——导入模块时字段表 `unionWith (++)` 会产生重复的 FieldInfo，记录构造按重复 order 生成双份参数，导致 `Num { … }` 在带 `import` 的文件里报 `expected Int but got Wrap`。

语义：`z + 2`、`2 * z`、`z + 1.5`、`1.5 * z`、`(5 :: Complex)`、`(1.5 :: Complex)` 全部成立；用户自定义 `Wrap`（只写 `Num`/`Fractional` 实例）同样支持 `w + 2`、`w + 0.25`、`(7 :: Wrap)`。限制：MR 不变（无注解函数默认 Int；DN-023 改为有参 def 泛化）；模式字面量仍只匹配 Int；函数类型/元组等无实例类型报 NumericLitMismatch。

验证：`cabal test` 360/0（新增 MR 与小数默认化断言）；`run-golden.sh` 全绿（新增 `test/lit-overload.txt`：Complex + 自定义 Wrap + 默认化；基线/float 的 NumericLitMismatch span 更精确，已重生成）；`bench/run.sh` 四项成绩与 DN-019 基线持平（Int/Float 仍走常量快速路径）。

## DN-021：隐式候选与导入选择（2026-11-26 修复）

问题（用户实测）：`import Num.Complex (Complex, i) unqualified; 1 + i` 报 `No implicit value of type Num Num.Complex.Complex`。文档 §9.3 的约定是「隐式候选默认随模块自动导入，可用 `hiding (名字)` 排除」，但 `applyImportSel` 的正选择用 `restrictTo` 把 sTEnv/sEnv 收窄到选中名，连 `implicit def` 的定义本体也删掉了；`sImp` 里仍留着候选名，搜索「看得到名字、查不到绑定」。

修复（app/Main.hs）：①正选择保留 `meImps` 里的（限定）隐式候选，只收窄普通值；②`hiding` 改为按限定名过滤 `sImp`（此前按裸名过滤，而 sImp 存的是规范名，实际只靠删 sTEnv 间接生效，留下悬空候选）；③`restrictExportsByList` 现在按模块头的导出列表裁剪 `meImps`——implicit def 也是本模块声明的名字，未列出就不导出（§9.3），正选择则在导出集合内把它们全部带上。

验证：REPL 实测 `1 + i` → `Complex 1.0 1.0`、`i + 1.5` → `Complex 1.5 1.0`；`import Num.Complex as C hiding (numComplex)` 后 `1 + C.i` 正确报 NoImplicit，`show C.i` 仍可用；`import Data.Map (empty)` 下 `Map.insert` 仍 unbound。golden 新增 `test/modsel-imp.txt`（只选 `Complex` 类型 + 依赖自动导入的 Num/Fractional/Show 做运算）。

## DN-022：Fractional/Floating 约束下的默认化 + 闭合字典的诚实显示（2026-11-27）

问题（用户用自建 `Num.Ratio` 实测）：`2 / 3` 报 `No implicit value of type Fractional Int`；`def _toFloat (x :: Ratio) = x.n / x.d;` 回显成 `Ratio -> Int`，到调用点才报缺 `Fractional Int`。

① **默认化看约束**：此前只按字面量种类默认（整数 Int / 小数 Float），没看已有约束。`2 / 3` 的类型变量明明带着 `Fractional a`，仍先默认 Int，随后必然找不到实例。现在 `defaultFlexSeeds` 收集 `Fractional`/`Floating` 约束涉及的根，优先默认 `Float`（对应 Haskell 默认 `Double` 的规则）。`2 / 3` → Float `0.666…`，`sqrt 2` → `1.414…`，`def half x = x / 2` → `Float -> Float`；只有 `Num` 约束时仍默认 Int（`5 + 2` 不变）。

② **闭合且无候选的字典要看得见**：`(/)` 的隐式槽是命名的，`closeBinding` 对闭合命名 want 一律延迟；分组后成为 AutoImplicit 闭合谓词，而显示层（DN-018）默认隐藏闭合 auto 字典。`Fractional Int` 在本环境没有候选时，def 类型看起来是纯函数，却在调用点必然失败。现在 `closeBindingWithOpen` 对「闭合、无自由变量」的隐藏谓词做一次解析探测：能解析（`Num Int`、`Show Float` 等）保持隐藏；解析不出来则改成命名谓词，类型里显式显示 `{fractional0 :: Fractional Int} => …`，与 `:t` 的接口显示一致。

验证：`cabal test` 363/0（新增 `2 / 3`、`sqrt 2`、`half` 类型、`{Fractional Foo}` 可见三项断言）；`run-golden.sh` 全绿（基线无变化）。用户侧的正确写法是 `toFloat x.n / toFloat x.d`，或在 `Ratio` 模块里补齐 `Num`/`Fractional` 实例后写 `(2 / 3 :: Ratio)`。

## DN-023：字面量重载方案 A——字面量随有参 def 泛化（2026-11-28）

背景：DN-020 的「上下文适配」只让裸表达式/具体类型受益；`Math.Dual` 这类泛型实例里每个字面量都要写 `fromInt n`，`def inc x = x + 1` 也仍是 `Int -> Int`。用户选择方案 A：字面量变成普通的 `Num`/`Fractional` 约束，随有参 def 泛化；MR 只保留给「无参绑定 / 表达式」。

语义：
- `ILit`/`FLit` 推断成柔性变量 + `Num`/`Fractional` want（`wtdLit` 标记）；有参 def（`ps` 非空，含只有隐式参数的 def，如 `(+)`）不默认、随类型泛化：`def inc x = x + 1 : Num a => a -> a`，`def half x = x / 2 : (Fractional a, Num a) => a -> a`，`def fact/fib` 同理。
- 无参 def、let/do 绑定、顶层表达式仍是 MR：默认化按**类约束**驱动（`Num` → Int，`Fractional`/`Floating` → Float；歧义变量在 poly def 里也默认），`def x = 1 + 0.5` 仍是 Float。
- 用户 `implicit def numDual = Num { … 0 … } :: Num (Dual a)` 里的字面量现在直接是 `a`，实例 scheme 自动带 `Num a` 上下文，不必再写 `fromInt`；`implicit def` 一律泛化（不按 MR 单态默认），否则实例会被钉成 `Num (Dual Int)`。
- Int/Float 位置的字面量 want 在 close 前丢弃、按 span 类型变常量（避免 prelude 自举时解析自身实例）；其它具体类型走正常 wanted 机制解字典，泛化时成为隐藏字典参数，定稿阶段用填好的字典构造 `fromInt'`/`fromRational'` 投影调用。
- 显示隐藏闭合的自动字典（`{num0 :: Num Int}`），开放的 `{num0 :: Num a}` 照常显示。

实现中修的两个连带问题：
① `Eval` 的 let-rec 判定：定稿可能在 RHS 外包一层 `Lambda "$implicit…"`，它不是源码函数绑定。`recRhs` 跳过这些隐藏 lambda 再看是否用户 lambda；否则 `let x = x + 1` 会被当成自引用。
② settle 收敛与 closeBinding 漂移：最终函数体是按上一轮 `next` scheme 展开的，而最后一次 `closeBinding` 可能再改变隐藏字典集合，造成「函数体参数」与 scheme 不一致（递归调用/`length` 等 helper 出现字典当列表用）。现在 final 阶段若检测到 scheme 漂移，就用最终 scheme 再展开一轮（最多两轮）。

代价：prelude helper 也会携带闭合隐藏字典（如 `length :: {num0 :: Num Int} => [a] -> Int`），调用点多传字典；bench 相比 DN-019 基线慢约 25–50%（fib 3.8→5.0s、float-sum 0.73→1.10s、list 1.08→1.43s、pipeline 3.6→4.7s），后续可用「闭合可解字典直接内联」优化。

验证：`cabal test` 364/0（有参 def 泛化、MR 无参默认、DictCall 等断言已更新）；`run-golden.sh` 全绿（`test/expected.txt` 中 inc/twice_inc/count/fact/fib 的类型更新为泛型 scheme）；`TestOrd` 风格模块探针（高阶排序 + 模块隐藏字典）通过；bench 自校验通过。

## DN-024：内层边界不得替外层绑定默认化（2026-11-28）

症状（用户报）：`Math.Dual.floatingDual` 的 scheme 是 `Floating (Dual Float)`，而不是 `Floating a => Floating (Dual a)`。同文件的 `numDual`/`fractionalDual` 都正常泛化。

定位：只有含 `let` 的那个实例塌了——`powF' = lambda x y -> let base = x.primal ** y.primal in Dual base base`。去掉 let（直接写两次）就正常泛化。

根因：默认化（DN-023 的「类约束驱动」规则）把 want 类型里出现的任何未定变量都当成本边界的新字面量变量。字段投影生成的行约束是 `{primal : v | r}`，`r`（记录变量）在环境里、`v`（字段变量）不在，于是内层 let 边界认为 `v` 归自己管，按 `Floating v` 把它钉成 Float；Float 再顺着记录类型倒灌进外层 def 的参数变量，实例整体单态化。`inferLet` 原有的 `escaping` 判定只看 `ftv(want) ∩ ftvTEnv env`，逐条 want 判断，看不见这种「同处一个约束」的连接。

修法：
- 新增 `splitWanted`：以环境里的变量为种子，沿 want 类型取**传递闭包**；凡与外层变量相连的 want 都归外层（`inferred` 一路带出到 def 边界），本边界只处理剩下的。`inferLet` 与非 lambda 的 `StrictLet` 都改用它。
- `closeBindingWithOpen` 多收一个 `inherited`（外层所有的变量）：默认化跳过它们，量化 `needed`/`genVars` 也排除它们（否则 let 的方案会把 `base :: a` 泛化成独立类型变量）。
- `defaultFlexSeeds`/`defaultAllFlexIn`/`defaultFlexInWanted` 统一收 `owned :: Set Int`，各调用点传 `ftvTEnv` 相应环境；settle 里只传**环境**、不传本批 scheme（批内绑定的类型变量正是待默认/待泛化的对象）。

连带修正：`typeOfExprWECore` 对裸 `Var` 直接回显绑定的 scheme，不再走推断。否则 `:t h` 会把实例化出的新鲜变量默认掉，`def h x = x + 1` 明明能 `h 2.5`，`:t` 却报 `Int -> Int`。这使 `:t 名字` == def 回显，也是 `run-golden.sh` 那条 `:t` 断言更新的原因。

验证：`cabal test` 366/0（新增两条：let 不钉死外层约束、实例体里的 let 之后仍是泛化实例）；`run-golden.sh` 全绿；`bench/run.sh` 四项自校验通过（fib 4777ms、float-sum 1077ms、list-ops 1475ms、pipeline 4728ms，与 DN-023 基线在噪声内）；`utils/Math/Dual.itr` 现在 `floatingDual : Forall a0. {floating0, fractional0, num0} => Floating (Dual a0)`，`differential sqrt 4.0 = 0.25`。

## DN-025：同名 effect 的多实例（保守 A）（2026-11-29）

背景：`effect Error e { raise :: e -> a }` 的行按**名字**记账。`normalizeEff` 把同名条目的参数列表两两 `unify` 再 `take 1`，所以一个函数里 raise 两种互不兼容的载荷（`E1` 与 `E2`，或 `Errs a` 与 `Errs (Type a)`）直接炸成 `Type mismatch` / `Occurs check`；用户的 workaround 是把所有错误塞进一个 sum，而这个 sum 的幻影参数又会在别处二次冲突（DN-024 之后的设计讨论）。

改法（"保守"= 能统一的仍旧合并，统一不了的才并存；不改变单实例程序的任何行为）：
- 表示不动：`effParams :: Map Text [[T']]` 本来就容得下多条实例，问题全在语义层。
- `normalizeEff` 改为**分组**：每个名字的参数列表用 `mergeArgs`/`tryMergeT`（纯尝试、无副作用、不需要回滚 Counter）分组，能统一的吸收，统一不了的新起一条。`frozen`（本行的 `effVars`）里的行变量不许被钉成具体载荷 —— 否则 `handle Error e in …` 这类通用 handler 会把残差行吞掉。
- `pairOff`/`cancelShared`：`unifyEff` 的抵消、`checkEff` 的包含（`rowSubsumed`）、`resolveEff` 的关系重写（`subtractRow`）、handler 的残差（`removeEffs`）全部改成按**实例**配对。旧代码按名字整删，会把尚未处理的同名实例静默丢掉。
- `removeEffs n ps e`：只摘与 `ps` 能统一的实例；名字下还有实例时**不**写 `effExclusions` 掩码（掩码是按名字的，此时掩掉等于谎报"这里不再有 Error"）。
- 显示：`prettyEff` 一个名字打多条。
- 跨模块 handler：`denvOperations` 的键是 effect 名，而 `restrictSession`/`deleteExports` 拿 `meOps`（**操作名**）去过滤它 → 导入后整张表被清空，消费方永远写不出 `handle`。改成按 `meEffs` 过滤；`inferHandler` 再把裸名按尾名解析到限定的 effect 与操作名（`handle Error e in` + arm 里 `raise err res ->`）。
- 原计划的两项**不需要做**：op 消歧（`raise` 的载荷类型来自实参，行实例天然类型导向）和字典槽键（effect 不走 Wanted/隐藏字典槽，那是 ability 的机制）。

效果：
```
two     :: Int -> {Error E1, Error E2} a          -- 两条并存
catchE1 :: (Unit -> {Error e, tail} x) -> {tail} Either e x
half    :: Int -> {Error E2} Either E1 a          -- 只摘掉 E1，E2 留在残差
both    :: Int -> Either E2 (Either E1 a)         -- 两层 handler 各自摘一条
```

仍然按名字记账的地方（后续要做完整 A 时得补）：`effExclusions` 的粒度是名字（处理了 E1 之后无法同时断言 tail 不含任何 Error）；`effRels`/`relationClosure` 按名字；同名 ≥3 实例时 `pairOff` 的贪心配对顺序决定谁先被摘（当前按 `Ord T'` 的顺序，稳定但不保证唯一最优）。

性能踩坑：`normalizeEff` 一开始把全局 `effTypeSub` 当作分组累积的起点，于是 `M.difference su base` 会在**每个表达式节点**（`inferExpr` 每步都调 normalizeEff）上遍历整张替换表 —— bench 慢 5–8 倍而 alloc 不变（纯编译期）。改成先把 base 压进行、分组只带本轮新增的绑定后回到基线。

验证：`cabal test` 370/0（新增 4 条：并存、handler 残差、两层 handler、可统一仍旧合并）；`test/eff-multi.txt` + 金标（跨模块 handler 与裸名解析）；`run-golden.sh` 基线全绿（其余金标逐字未变）；`bench/run.sh` 四项自校验通过（fib 5235 / float-sum 1146 / list-ops 1527 / pipeline 5043 ms，alloc 与 DN-023 基线一致）。

顺带发现（**未修**，HEAD 上同样复现）：`do { a = runError (lambda u -> raise (E1 1)); putStrLn (show a); }` 这类"结果类型歧义"的写法报 `Recursive dictionary constraints did not converge within 64 rounds`，而不是干净的歧义/默认化错误。属于既有的诊断缺陷。

## DN-026：Logic 层的模型求值与两个跨模块缺口（2026-11-29）

`utils/Logic/Calculus.itr`（λ-项：shift/subst/betaReduce/eval/infer/pretty）+ `utils/Logic/Semantic.itr`（一阶量词句法 → 项 → 模型真值）落地。语义层的形状：

- 值域只有三项：`data V = VEntity String | VTruth Bool | VFun (V -> V)`。`e→t` 就是「吃 `VEntity` 给 `VTruth`」的 `VFun`，量词是两层 `VFun`，`Abstr` 直接闭包化（`VFun (lambda v -> denote (v:env) m body)`）。因此**不需要给 `eval` 开 δ 规则**：常量解释全在 `_constV`，靠 `Const` 自带的类型用 `==` 分派（`typeE`/`typeb`/`typeD`/`typeConj` 是 def 而不是构造子，不能当模式用）。
- 模型是纯数据：`Model universe unary binary`（一元外延 + 二元外延），所以同一句话换模型即可换真值，也方便以后枚举模型做逻辑后承。
- 边界 `interpret :: Model -> String -> Either String Bool`：`parse` 与 `infer` 的两条 `Error` 实例各由 `handle Error ParseError in` / `handle Error (TypeError SemBasicT) in` 收口 —— 这是 DN-025 的第一个真实用例（pre-A 时两种载荷会撞成 `Error` 参数冲突），且不再外泄 `Console`。
- 验收 `test/logic.txt`：11 句 + 换模型 + 4 条 de Bruijn 等式（β、不捕获、代入移位、shift）全绿。

过程中撞到的两个语言缺口（**都未修**）：

1. **跨模块记录构造不可用**（**2026-12-09 已修，见 DN-030**）：`Model { universe = ... }` 在消费方一律失败 —— 选择性 `unqualified` 导入后裸名报「`Model` is not a record constructor」，别名/限定名 `Z.Model { ... }`、`Logic.Semantic.Model { ... }` 连解析都过不了（记录名的注册按本模块构造子，`renameTypeRefStmt`/`sFields` 那条链没覆盖记录构造语法）。当前绕过方式：位置构造 `Model [...] [...] [...]`（跨模块可用）。
2. **闭合隐藏字典推迟到调用点**（DN-022/DN-023 显示规则的余波）：`Calculus.pretty` 需要 `Show (Type a)`，该字典在定义处可解析因而被隐藏，但只 `import Logic.Semantic` 的下游拿不到 `Logic.Calculus.showTypeA` → `No implicit value of type Show (Type SemBasicT)`。本次的规避是把 `prettyTypeError` 写成不打印类型/项；根治方案仍是在定义处内联闭合可解字典（DN-018 想做但回退掉的那件事，顺带能削掉 bench 里传字典的开销）。

同日追加（一阶公式 + 推理）：`denote` 改成吃一张常量代数表 `Alg { aPred, aRel, aConj, aDet }` —— `modelAlg` 给外延（句子 → 真值）、`freeAlg` 给语法树（句子 → `Formula`），两条路共用同一个 walk，`Abstr` 闭包与量词嵌套都不必重写。量词的约束变元名取抽象深度（`x0/x1/…`，同一公式内不撞车；跨句子不 canon —— 主语 DP 的那层抽象会吃掉一个深度，所以 `alice loves every farmer`  binder 是 `x1`）。推理层：`holdsIn`（Tarski 满足，assignment 绑变元）+ `modelsOver`（把公式里出现的一元/二元谓词名穷举成 2^n 与 2^(n²) 个解释）+ `entailsIn` / `entailsValid`。`test/logic.txt` 验收：Barbara 三段论在 2 元论域上枚举 64 个模型判为**有效**，`∀x(f→g) ⊭ ∃x g` 判为**反例**，`m3 ⊨ {every farmer sleeps} ∴ some farmer sleeps` 为真。

第三个缺口：**import 列表不能跨行** —— `import M (a, b,\n c) unqualified` 报 `unexpected end of input`，而模块头的导出列表支持多行；长列表只能挤一行。（**2026-12-09 已修，见 DN-030 追加**）

## DN-027：def 类型签名——检查而非假设（2026-12-08）

动机是多态递归：`Data.FingerTree.consT` 的递归点在 `FingerTree v (Node v a)` 上，类型参数每轮变复杂，而 `settle` 给批内绑定的是**单态**临时变量，于是撞 Occurs check。多态递归的自动推导本就不可判定（Kfoury 1990、Mayr–Tiwari 1998），要写得出来只能靠签名——所以补签名，而不是继续调推断。

语法选了复用现有注解机器，而不是 Haskell 那一套：

```
def consT { m :: Measured v a } (x :: a) (ft :: FingerTree v a) :: FingerTree v a = match ft with …
```

`forall` 不要（注解里的小写名早就隐式量化，`prepareDecl` 已按编号统一改名，同名即同变量），`C =>` 也不要（隐式参数 `{ m :: C }` 就是语境语法，签名体和函数体共用一套写法）。新增的只有 `=` 前那个结果注解槽位——`::` 在参数标注 `(x :: T)` 里已经能吃，槽位无冲突。

**语义是检查，不是假设**：签名先算成声明单类型，函数体照旧推断，最后统一 + 校验签名确实兑现。直接把签名塞进环境当公理是错的（体可能更窄）。四点实现：

1. `declaredMono`：显式参数逐个进箭头。**没标注的参数变量不算「声明过的」**——`def g x :: Int = x + 1` 把 `x` 收窄成 `Int` 是正常结果，不该报「签名过宽」。用户写下的变量集合单独记着，只用于第 4 步。
2. `openRows`：签名箭头里没写 effect 行的地方开成行变量。否则任何带效果的 def 都加不了签名（`def logIt (s :: String) :: Unit = putStrLn s` 会因 `requires {Console}, allowed {}` 被拒）。写出 `{Console}` 仍按上界用（`{FileIO}` 挡不住 `Console` ✓）；写 `{}` 与省略同义，也就是**目前没有「显式要求纯」的语法**。
3. `settle` 的 `seeds`/`nextRaw` 对签名 def 量化声明变量 → 递归点 `instantiateFull` 每次拿一个新实例 → 多态递归成立。坑在编号：声明变量参与统一后会被改写到对侧变量上（`v` → 27313），若照原编号量化，量化集和内容脱钩，递归又退回单态；若改追新编号，scheme 每轮换绑定名，`next /= applyTEnv su schs` 永不相等，64 轮燃料烧完。做法是每轮把根**改回声明时的编号**（`renOf` + `canon`，只对签名 def 生效），绑定名稳定、定点检测照旧。
4. `verifySignature`：收尾时签名里每个变量必须 (a) 仍是变量（没被钉死）(b) 两两不同（没被合并）(c) 落在最终 `sVars` 里。否则报 `SignatureNotMet`，并按三种失败形态给不同 note。少了这一步就不健全：递归点已经按更一般的签名用过了。

与 A1 模式方程的交互：多条同名方程共用一个签名（只写在首行也覆盖其余方程），写出不一致的签名在解析期就定向报错（`equations for `sz` have different type signatures`）。

**遗留**：`utils/Data/FingerTree.itr` 的 `consT` 加签名后不再撞 Occurs check，但变成 `Recursive dictionary constraints did not converge within 64 rounds`。根因不在签名，在隐式搜索的闭目标限制（`TypeCheck/Implicit.hs` 的 `unless (isClosedType target) $ failAt …`）：`Measured v (Node v a)` 含变量就不查实例，于是每轮在递归点新起一层 `Measured v (Node v (Node …))`，约束集无界增长。修法候选（本次未做）：候选实例**无条件**（`sPreds` 空）且头部唯一匹配时允许开目标——这会顺带削掉 `deep`/`_mDigit` 上那条其实能自动补的 `measured1` 约束，但会改一批 `:t` 显示与金标，值得单独一条 DN。

验收：hspec 13 条（钉类型 / PR / PR 对照无签名报错 / 开放行 / 行上界 / 未标注参数 / 三种签名过宽 / 普通不匹配 / 未知类型定位 / 隐式字典递归 / 多方程共用签名 / 签名不一致），`test/sig.txt` + 金标 8 行；`383 examples, 0 failures`；其余金标文件 `--regen` 后逐字节不变；bench alloc 持平（fib 20049 vs 20047 MB）。

## DN-028：无前提实例兑现含变量的字典目标（2026-12-08）

DN-027 的遗留：`consT` 加了签名后不再撞 Occurs check，却改成 `Recursive dictionary constraints did not converge within 64 rounds`。逐轮 trace 出来的形态很清楚——**类型和量化集每轮都稳定，只有 `sPreds` 每轮多一层**：`Measured v (Node v a)` → `Measured v (Node v (Node v a))` → …。根因是 `TypeCheck/Implicit.hs` 里 `unless (isClosedType target) $ failAt (AmbiguousImpType target)`：隐式搜索只接受**闭合**目标，于是明明存在的 `implicit def measuredNode = … :: Measured v (Node v a)` 用不上，约束只能一路外抛、并在多态递归点按签名实例逐层加深，把 64 轮燃料烧光。

Haskell 的实例选择本来不看变量定没定：拿目标去匹配实例 **head**，唯一命中就用。所以补上这条规则（`dischargeOpen` + `instanceForOpen`）：

- 候选**自身没有上下文**（`sPreds` 空）且实例头**唯一**匹配 → 当场兑现，洞直接填成候选引用，这条约束不再作为 def 的约束外抛。
- 有前提的候选不动（`Monoid (Maybe a)`、`C (a, Int)` 这类仍需调用方自备，与原来一致）。
- 匹配不唯一不动（两条 `C [a]` 实例共存时不猜，约束原样保留，闭合目标才报 `AmbiguousImp`）。
- 同边界里用户声明**并使用**的同类型隐式参数不动（不能拿全局实例顶掉用户点名要的字典）。
- 闭合目标仍走 `resolveWanted` 原路径（`NoImplicit` / `AmbiguousImp` 的报错更有信息量）。

**钩子位置是性能问题。** 第一版挂在 `inferExpr` 每个节点后（和 `resolveFieldWanted` 并排），bench alloc 直接炸：float-sum 3086→4129 MB、list-ops 5405→6456 MB —— 因为每个表达式节点都要把全部候选 scheme 实例化一遍。改成两处**边界级**扫描后不但回到基线，还因为少传了隐藏字典参数略降：

| bench | DN-027 后 | 逐节点扫描 | 边界扫描 |
| --- | --- | --- | --- |
| fib | 20047 MB | 21123 MB | **19935 MB** |
| float-sum | 3086 MB | 4129 MB | **2972 MB** |
| list-ops | 5405 MB | 6456 MB | **5290 MB** |
| pipeline | 20373 MB | 22487 MB | **20118 MB** |

两处扫描缺一不可：`settle` 里每组约束定形后一次（防止约束在轮次间生长，这是 consT 能过的前提），`closeBindingWithOpen` 分区前一次（收掉「统一完成后才显出形状」的那些——`measure x` 的结果变量要与本边界类型合上，目标才看得出是 `Measured v (Node v a)`；只在推断期扫会漏掉这一类）。

效果：`def useList (xs :: [a]) :: Int = cvOf xs` 从 `{c0 :: C [a0]} =>` 变成无约束；`Group` 侧 `def catAll (x :: [a]) (y :: [a]) :: [a] = G.mappend x y` 同样干净；`deep` 不再带那条本可自动补的 `measured1`；多态递归的 `go` 只剩真正需要的 `{c0 :: C a0}`；`utils/Data/FingerTree.itr` 的 `consT`/`snocT` 双双通过。

已知边界（未处理）：声明了但函数体没用到的隐式参数，仍按既有规则被丢弃（`def f { d :: C [a] }` 里 `d` 没出现 → scheme 不带它）；同一类型既是用户声明的槽、又从被调函数继承下来时会留下两条同型约束（`{d :: C [a0], c0 :: C [a0]}`），那是 `nameGroups` 的既有行为。

验收：hspec 5 条（开目标兑现 / 多态递归不再加深约束 / 有前提实例不兑现 / 歧义不猜 / 声明并使用的参数不被顶掉）+ `test/inst-open.txt` 金标 6 行；`388 examples, 0 failures`；其余金标逐字节不变；bench 见上表。

## DN-046：dependent type 可行性研究（2026-12-22，研究分支 research/dependent-types）

**状态：研究/未确认。** 用户提出「先用一个分支研究一下要不要加入 dependent type」。完整调研、探针与验收建议见 [research-dt/README.md](research-dt/README.md)；本节只记结论与待决。

问题与初衷：评估把 dependent type 加入主语言的价值、代价与兼容性，再决定是否值得实验。

现状证据（探针 `docs/research-dt/probes/`，当前分支实测）：类型层无 kind、无类型级归约（`Types.hs:182`）；构造子 scheme 一律 `∀ params. args -> D params`（`Declarations.hs:100-110`），解析期禁止构造子出现非参数类型变量（`Parser.hs:725-729`）；`unify` 只看全局替换、没有局部 given 等式（`Solver.hs:97`）。phantom index 能写能标注但无细化：`vhead (v :: Vec a (S n))` 接收 `VNil` 编译通过、运行期落 `impossible`；`eval : Expr t -> t` 因各 arm 不能细化 `t` 报 Type mismatch。另一方面，现有 ability 能自动兑现索引等式 `Add Z m m` / `Add (S n) m (S p) ← Add n m p`（残量或错误和留约束）。无 kind 意味着 `data Z/S` 今天就是类型，不需要 promotion 机制。

方案梯度：L1 GADT-lite（indexed ADT，局部 given 等式 + skolem/untouchable，索引擦除、运行时不改）；L1.5 = L1 + 现有 ability 关系表达索引算术；L2 类型级函数/const generics（需类型级求值、终止/合流、卡住等式）；L3 完整 Π + universe + totality（双向检查 + 转换检查 + 终止/正性/覆盖，放弃 HM 自动推断，与效果行、隐式字典、可选签名、`impossible` 语义正面冲突）。

助手建议（未确认）：不做 L3；L2 不必先行（L1.5 的关系字典已能解 `Add` 一类等式）。若需求成立，做 timeboxed L1 原型，按 `research-dt/README.md` §5 的验收程序（`vhead` 静态拒绝、`eval : Expr t -> t`、带 `Add` 前提的 `append`、反例、417 例与金标零回归 + 检查耗时上限）决定 go/no-go；否则只记档。L1 的硬点是 solver 的局部 given/untouchable 纪律（签名 rigid 变量只能被给定假设、不能被提交替换，否则 `verifySignature` 报错）以及 `exhaustive`/缓存键（`hasWantSource`）与之对齐。

代价（预估）：语法（构造子级 `C :: T` 或 where 块二选一）、`DataDecl` 构造子信息 fan-out 约 8-9 处（Qualify 3、Synonym、Pretty 2、Declarations、Pattern、Eval 仅元数）、`Pattern.patType` 返回值扩展、`inferArm` 分支作用域、`Solver` 局部等式，运行时零改动。

待决：动机/用例（typed AST、长度/维度、证明、纯兴趣）；做到哪一档；是否动手原型及语法选型；是否继续在本分支按主目录保护规则只交付补丁。

## DN-045：do 绑定里的自引用 lambda 按 let 递归打结（2026-12-14）

问题：用户在 `pDivmod` 里对比 `let go = lambda r acc -> … in …` 和 do 绑定 `go = lambda r acc -> …;`：前者递归可用，后者要么 `go is an unbound variable`（无外层同名），要么**静默捕获外层同名 `go`**（实测 `def go n = n + 100; def f4 x = do { go = lambda n -> if n <= 0 then 0 else go (n - 1); go x }; f4 2` 在改前返回 `101`）。根因：do 非末尾语句脱糖成 `StrictLet`，RHS 在 `n` 入环境之前推断/求值（顺序语义，DN-008：绑定只对后续语句可见）；而 `let` 的 `inferLet` 对「RHS 是 lambda 且自由变量含 n」专门走递归绑定组打结。`StrictLet` 是严格顺序节点：负责效果顺序（`irNow` 上并 + Eval 严格求值）、非 lambda RHS 的 wants 不关闭/不默认（`do { a = 5 + 2; b = a + 1.2; b }` → Float，而 `let a = 5 + 2 in a + 1.2` 会提前默认成 Int 报错）、带效果绑定的单态值限制、以及 lambda RHS 的 `splitWanted` + `closeBindingWithOpen` 泛化——这些语义都要保留。

决策（用户确认）：只对「RHS 是自引用 lambda」的 do 绑定按 `let` 同款递归打结，其余 do 绑定语义不动。
- Infer `StrictLet` 分支（Infer.hs）：`stripAt rhs` 是 `Lambda` 且 `S.member n (freeVars rhs)` → 直接 `inferLet env ienv n rhs body`（走递归绑定组 + DN-044 的 splitLocal，产出 `Let` 节点）。
- Eval `StrictLet` 分支：加与 `Let` 相同的 `recRhs` → `recEnv` 打结兜底（推断已产出 `Let`，这是直接求值路径的保险）。

效果：`do { go = lambda … go …; … }` 与 `let go = lambda … in` 同型同值；外层同名 `go` 不再被捕获（`f4 2` → `0`）；非自引用 do 绑定不变（`do { a = 5 + 2; b = a + 1.2; b }` → Float `8.2`、`do { f = lambda x -> x + 1; (f 1, f 1.5) }` → `(Int, Float)`）。（`let n = e in` 的非 lambda 绑定仍按 Let 自己的边界默认/延迟语义，未改。）

证据：hspec `417 examples, 0 failures`（新增 DN-045 回归 3 条）；金标全绿且逐字节不变。

## DN-044：递归 let-lambda 的内层边界拆分外层相连的 want（2026-12-14）

问题（用户 `Math.Polynomial.Core` 的 `pDivmod`）：`c = rLead / qLead` 报 `Cannot determine the type required by implicit parameter Fractional a0 ... in definition of pDivmod`。根因：`let go = lambda …` 是**自递归** let-lambda，走 `inferLet` 的递归分支 `inferBindingGroupWithNotes … [Def "go" [] Nothing rhs]`，这条路径没有像非递归分支 / `StrictLet` lambda 分支那样调用 `splitWanted`：`go` 体的 `/` 产生 want `Fractional a_sig`，而 `a_sig` 是外层 `(p :: Poly1 a)` 的参数标注变量（在 `outer = env` 的 `ftvTEnv` 里 → 进 `ownedC`）→ 内层边界既不能泛化也不能默认，`badWs` 抛 `AmbiguousImpType`。

修复：
- `inferBindingGroupWithNotes` 加 `splitLocal :: Bool` 并返回第三个值 outward wants；`finish` 在 `splitLocal` 时按 `splitWanted envNow (irWanted r)` 拆分，用 `closeBindingWithOpen … open=otd 的洞 / inherited=ownedByOutward otd / localWs`（跳过 `defaultAllFlexIn`/`flexCheck`，与 `inferLet` 非递归分支一致）；outward 经 `inferLet` 的返回冒泡给外层边界。顶部 `inferBindingGroup` 传 `splitLocal=False`（行为不变）、丢弃 outward。
- 顺手把 `splitWanted` 的 `rooted/envRoots` 也改成 zonk 后取自由变量（与 DN-043 同款浅解析修复）。

效果：`pDivmod :: Forall a0. {Fractional a0, Num a0, Num (Poly1 a0)} => Poly1 a0 -> Poly1 a0 -> (Poly1 a0, Poly1 a0)`（`Num (Poly1 a0)` 是 `numPoly1` 带前提、DN-028 不自动兑现的既有行为）；最小复现 `let go = lambda y -> … go (y / x)` 与非递归版同样得到 `{Fractional (Poly1 a0)} => Poly1 a0 -> Poly1 a0`。

证据：hspec `414 examples, 0 failures`（新增回归 1 条）；金标全绿且逐字节不变。

## DN-043：默认化根集合看 zonk 后的类型（rootOf 修复）（2026-12-14）

问题（用户在 `Math.Polynomial.Core` 写 `Num (Poly1 a)` 实例时发现）：把 `fromInt'` 写成内联注解 `lambda n -> con (fromInt n :: a)`（与外层 `:: Num (Poly1 a)` 同名共享类型变量）时 `numPoly1` 被推断成 `{num0 :: Num [Int]} => Num (Poly1 [Int])`，而其它写法保持多态。根因在 `defaultFlexSeeds` 的 `rootOf`：

```haskell
rootOf t = S.fromList [j | i <- S.toList (ftv t), Just j <- [resolve i]]
resolve i = case apply sub (TVar i) of TVar j -> Just j; _ -> Nothing
```

它只跟直接的 var→var 链。内联注解 + `times'` 的类型统一产生 `a ↦ [b]`（复合替换）后，`apply sub (TVar a)` 不是 TVar → `rootOf` 返回空 → `tyRoots` 漏掉 zonked 结果类型里仍自由的 `b` → `mono=False` 的默认化把 `b` 当歧义变量默认成 `Int`。

修复：`rootOf t = ftv (apply sub t)`（`apply` 递归替换到底，结果即 zonked 类型的自由变量）。修复后四种 `fromInt'` 写法一致给出 `{Num [a0], Num a0} => Num (Poly1 [a0])`；把 `times'` 改成 Poly1 级（`lambda p q -> mkPoly1 (_times p.coeffs q.coeffs)`）后得到正常的 `{Num a0} => Num (Poly1 a0)`。

（`Poly1 [a0]` 的来源是用户代码里 `times' = _opr1 _times` 的类型错位：`_opr1` 要系数级 `a -> a -> a`，`_times :: [b] -> [b] -> [b]` 是列表级，统一成 `a := [b]`。`{Num a0}` 来自 `_times` 的 `+/*`，`{Num [a0]}` 来自 `normalize` 的 `== 0` 字面量约束，不是本次 bug。）

证据：hspec `413 examples, 0 failures`（新增回归：内联 `:: a` + `_opr1 _times` 场景保持 `Poly1 [a0]`）；金标全绿且逐字节不变。

## DN-042：lambda 体绑定视同有参 def（不按 MR 单态默认）（2026-12-14）

问题：用户看 `prelude` 的 `findMaybe = let _find = lambda n a l -> … in _find 0` 时发现 `_find` 被推断成 `Int -> … -> Maybe Int`，而顶层写 `def findTop n a l = …` 却是 `{Num a0} => …`。根因：`inferLet` 把自递归 lambda 的 let 包成零参数 `Def n [] Nothing rhs` 交给 `inferBindingGroupWithNotes`，而 `monoOf` 只看 `Decl` 的参数表是否为空（`lambda n a l` 的参数在体里）→ 判成「无参绑定」走 MR；非递归 let lambda（`inferLet` 另一支 `closeBindingWithOpen True`）与 do 绑定（`StrictLet` 的 lambda 分支）也硬编码 `mono=True`。于是同一函数 `def f n = n + 1`（泛化）与 `let f = lambda n -> n + 1`（默认成 `Int -> Int`）行为不一致，是脱糖细节泄漏。

决策：**lambda 体绑定视同有参 def**（用户确认）。`monoOf` 改成 `null ps0 && not (isLambdaBody b)`；`inferLet` 非递归分支按 `isLambdaBody rhs` 决定 mono；`StrictLet` 的 lambda 分支改 `mono=False`。`isLambdaBody = stripAt` 后看是否 `Lambda`。真正的无参值绑定（`def n5 = 5`、`def var = Poly1 [fromInt 0, fromInt 1]`、`let x = 5`、未标注签名的）仍是 MR。

效果：
- `let f = lambda n -> n + 1 in (f 0, f 1.5)` → `(Int, Float)`（改前：`1.5` 报 NumericLitMismatch Int）；`let g = lambda n -> n + 1 in g 1.5` → `Float`。
- `def lam = lambda x -> x + 1` → `Forall a. {Num a} => a -> a`；`do { f = lambda x -> x + 1; f 1.5 }` → `Float`。
- 递归 let-lambda 泛化后仍按 `mono=False` 路径走通（`_find` 方案带 `{Num a}`）；`findMaybe` 本身是无参 let 体绑定，仍是 MR 默认 → `Forall a. a -> [a] -> Maybe Int`（不变）。
- prelude 此前用户已加 `length l :: Int`、`take/drop/index (n :: Int)`；本改动不需要再改 prelude（`Map._fromList` 的 `let go = lambda …`、`Json.formatObject` 的 `go` 都随金标回归通过）。
- 无参非 lambda：`def n5 = 5 : Int`、`def half = 1.5 : Float`、`def var = Poly1 [fromInt 0, fromInt 1] : Poly1 Int`、`let x = 5` 不变。

证据：hspec `412 examples, 0 failures`（新增 DN-042 回归 3 条）；金标全绿且逐字节不变。

## DN-041：签名声明变量豁免默认化（rigid）（2026-12-14）

问题：用户写 `Math.Polynomial.Core` 的 `def var :: Poly1 a = Poly1 [fromInt 0, fromInt 1]` 时发现 `var` 总被推断成 `Poly1 Int`（加不加 `fromInt` 一样），带签名版直接报 `SignatureNotMet`（"signature is more general than the body allows: Poly1 a0, but the body has Poly1 Int"）。根因两层：
1. 无参 def 走 MR（`monoOf` 只看参数是否为空）；`defaultFlexSeeds` 的默认化按**数值类约束**驱动（`numCtx` 收集所有 `Num <TVar>` 的 want，不看 `wtdLit`、不看是否柔性变量），`mono=True` 时 `tyRoots` 也不豁免 → `fromInt` 实例化出的普通变量 `a` 与字面量柔性变量一样被钉成 `Int`（DN-022/DN-023 既定语义）。
2. 签名是 DN-027 后加的「检查而非假设」：`declaredMono` 把签名变量放进 `declVars` 用于 settle 递归方案，但默认化路径不认识它——`finish`/`settle` 的 `defaultAllFlexIn`、`finish` 的 `flexCheck`、`closeBindingWithOpen` 的 `defaultFlexInWanted`/`flexExcl` 都只看 `ftvTEnv outer`，于是声明变量先被默认成 Int，`verifySignature` 再报错。

修复（rigid = `sigMap` 的 `declVars`，签名与 `(x :: T)` 参数标注里用户写下的变量）：
- `closeBinding` / `closeBindingWithOpen` 新增 `rigid :: Set Int` 参数（无签名处传 `S.empty`）：
  - 默认化并入 owned：`defaultAllFlexIn`/`defaultFlexInWanted` 的 owned 传 `owned ∪ rigid`（`defaultFlexSeeds` 的 `rootOf` 按当前替换解析到根，字面量柔性变量与声明变量共享根时同样豁免）；
  - `flexExcl`（mono 时排掉柔性根，防 `def n5 = 5` 泛化）减去 `rigidRoots`：声明变量即使和柔性变量同根也要留在 `needed`/`sVars` 里（否则 `verifySignature` 报变量逃逸）；
  - rigid 不进 `ownedC`（不是「外层拥有」，要在本边界量化）。
- `finish` 调 `closeBinding` 传 `rigid = declVars n`；`flexCheck` 拆出 `flexCheckChecked exempt ids`（`flexCheck = flexCheckChecked S.empty`），豁免 `exempt` 解析后的根；`settle` wave 的 `defaultAllFlexIn` owned 同样并入该 def 的 `declVars`，避免 provisional 方案先把声明变量钉死。

效果：`def var :: Poly1 a = Poly1 [fromInt 0, fromInt 1]` 与 `def varL :: Poly1 a = Poly1 [0, 1]` 都得到 `Forall a0. {Num a0} => Poly1 a0`；运行期 `asFloat var` → `[0.0, 1.0]`、`asInt var` → `[0, 1]`。`def n5 = 5` 仍是 `Int`、`def half = 1.5` 仍是 `Float`、无签名的 `def var = Poly1 [fromInt 0, fromInt 1]` 仍是 `Poly1 Int`（MR 语义不变）。`utils/Math/Polynomial/Core.itr`（用户文件）未改；要拿多态 `var` 给它加签名即可。

证据：hspec `409 examples, 0 failures`（新增 DN-041 回归 2 条）；金标全绿且逐字节不变。

## DN-040：约束求解工作列表终态——given/wanted 分层，solve → zonk → 泛化（2026-12-14）

**状态：已实施（P1 终态）。**

问题：隐式字典求解此前散成四处各自为政的有状态/无状态步骤：边界的 `dischargeAndRefine`（一次扫描：兑现+改进）、`closeBindingWithOpen` 里对闭合 want 的 `resolveWanted`、`programCheckerCore.solveAll`（顶层表达式的重试循环）、`settle` 的 `dischargeOpen`。规则相同但时机/重试/排序各写一遍；「改进提交后别的 want 变可解」只能靠下一轮 settle/finish 兜。

终态（Implicit.hs 的 `solveWanteds` / `runWantedRounds` / `StepRes` / `SolveResult`）：
- **given / wanted 分层**：`wtdBind = Just n` 的用户具名隐式参数是 given，不参与候选搜索与兑现，原样进残差；「具名/自动名且闭合」的 want（`deferWanted`）也延迟进残差（成为命名谓词由调用方供给）；与 given 同型的未名 want 不被实例顶掉（`declared` 集）。
- **solve（工作列表）**：每个 want 按统一规则分派——R1 无名且闭合 → `resolveWanted` 递归构造字典；R2 开放 + 作用域里唯一「无前提」匹配候选 → 兑现成 `Var` 候选（DN-028）；R3 开放 + 唯一候选头 → `refineFrom` 实例改进（DN-033，严格减少自由变量才提交，提交后留在待解）；其余（字面量 open want、具名闭合 want）留残差。每轮按 `wantedKey`（当前替换下）规范排序逐条尝试；只要本轮有解出或 R3 提交（进度），剩余项就再入队下一轮；整轮无进度则收敛。fuel=128；失败按规范顺序输出。
- **zonk**：收敛后统一用最终替换 `applyWanted` 刷新残差（按输入顺序返回；下游 `nameGroups`/隐藏参数顺序不变）。
- **泛化**：`closeBindingWithOpen` 拿 zonked 残差照旧做 concrete/outward 划分、`badWs` 检查、`nameGroups`、`Forall` 构造。死参数 `resolveClosed` 与恒空的 `captured` 路径删除（两个调用点都传 False）。`srFailed` 在 `badWs` 检查之后按 `litWantFail` 映射报出（保持既有时序）。
- **两处接入**：`closeBindingWithOpen`（`CloseBoundary`）与顶层表达式 `programCheckerCore`（`ResolveAll`，替代原 `solveAll` 重试循环）；`settle` 的 `dischargeOpen` 是无状态过滤（只兑现、不提交替换），保持原样并注明不并入工作列表。

代价/边界：
- 分类必须与旧 `eligibleIn`/`deferWanted` 完全对齐（踩过一次：具名闭合 want 一度被送进 R1 → prelude `ordOrdering` 报 NoImplicit）。
- R2/R3 每轮重算候选命中（旧实现整个扫描只算一次）：改进后新可兑现的 want 同轮就能解掉，更精确；bench 未见回退。
- 工作列表 fuel=128 只防病态循环；正常收敛 ≤ 约束数轮。

证据：hspec `407 examples, 0 failures`（新增 given 保留回归 1 条）；金标全绿且逐字节不变；bench RUNS=3（best，-O2）：fib 4894 ms / 16246 MB，float-sum 819 ms / 1491 MB，list-ops 1011 ms / 2247 MB，pipeline 3473 ms / 9671 MB；空脚本启动 0.59 s；hspec 2.5–2.9 s。

## DN-039：SCC 级增量、约束求解顺序无关、worklist 化 settle（2026-12-14）

**状态：已实施（P1 后三件）。**

1. **worklist 化 settle**（Infer.hs）：旧 `settle` 每轮把整组 def 全部重推直到整组 α 稳定；无自引用的单 def 组要空跑第 2 轮「确认」。现在按组内依赖图（`freeVars` 减去参数、交组名）维护 dirty 集：只重推 dirty def；方案 α 变化只传播给「体里引用了它」的 def 与依赖它的 def；被本轮替换顺手特化的 clean def 也计入传播（`touchedClean`）；带 implicit 的组保守全组重推（组员方案同时是隐式候选，按类型匹配）。pipeline 上 settle 轮数 1261 → 990（二轮组 446 → 191）。
2. **SCC 级缓存**（TypeCheck.hs）：外层不动点用 `sccCheckerElabCached`，按 SCC（有序名字列表）缓存结果；戳 = 该 SCC 可能观测到的环境的 α 指纹——体里自由引用名字的方案全字段 α 键（`alphaSchemeFull`，含 sDictCall/sEffCs/sInitEff）+ 「可能产生 want」时全部候选帧名字（impNames/outerI）的方案 + `ftvTEnv`（裸编号集合，跨轮稳定）。无 want 且引用方案未变的 SCC 跨轮直接复用；pipeline 实测每轮 76–84 个 SCC 命中。`alphaSchemeKey` 及其重命名工具移到 Solver.hs 共享。
3. **运行模式模块缓存**（app/Main.hs）：`interp <file>` 是一次性进程，`runFile` 打开既有 `moduleMemo`（原本只在 `--check-types`/`--check-server` 生效）。同一条 import 链上重复出现的模块只编译一次（pipeline 的 Container.Map / Effects 等从 2 次变 1 次）；Entry 仍带 mtime+size 递归校验，REPL 保持关闭。
4. **约束求解顺序无关**（Solver.hs / TypeCheck.hs / Implicit.hs）：新增 `alphaTypeKey`（单类型首现重编号的规范串，类型/效应变量共享编号空间）与 `wantedKey`（字面量 want 排最后，非字面量约束优先尝试、失败也优先报告，保持既有报错文案）。
   - `programCheckerCore` 顶层表达式的 `solveAll`：每轮按 `wantedKey`（当前替换下的类型）排序后再逐个尝试；重试顺序与报告的第一个错误不再依赖 want 列表（AST 遍历）顺序。
   - `dischargeAndRefine`：有状态的 `refineFrom` 提交按 `wantedKey` 排序执行；返回的 kept 仍按输入顺序（scheme 谓词/隐藏参数顺序不变）。
   - 其余核对：候选搜索按词法作用域帧序（确定性）；`predlessName` 要求唯一候选（顺序无关）；候选自身谓词按方案顺序（确定性）。

代价/边界：
- SCC 缓存的 soundness 依赖 `hasWantSource` 静态判定的保守性（字面量 / `$fld@`·`$upd@` marker / DictCall / ImplicitParam / 引用带谓词的方案，任一为真就带上全部候选名字，宁可不命中）。**以后新增会产生 want 的表达式构造必须同步 `hasWantSource`**，否则可能错误复用。
- `solveAll` 的排序只改「尝试/报告顺序」，不改谓词在方案里的存储顺序（金标逐字节不变）。

证据：hspec `406 examples, 0 failures`（新增顺序无关回归 1 条）；金标全绿且逐字节不变；bench RUNS=3（best，-O2）：fib 4836 ms / 16243 MB，float-sum 819 ms / 1488 MB，list-ops 1009 ms / 2245 MB，pipeline 3661 ms / 9663 MB（P1 第一批后为 5101/993/1208/5604，P1 前为 6651/2083/2254/13142）；空脚本启动 0.59 s（P1 前 2.2 s）；`test/pipeline.txt` 整跑 1.94 s（P1 前 4.0 s）。

## DN-038：类型检查可观测性 + 两层不动点的显式失败与增量短路（2026-12-14）

**状态：已实施（P1 第一批）。**

问题：三层收敛启发式（settle 64 轮燃料、finish 漂移重跑、外层实例/普通 6 轮不动点）都靠「收敛即正确」，失败静默接受；每轮跑了多少、方案怎么演化，只能靠读代码猜。P1 的第一步是把它们变成可观测、可判定的，再谈重构。

实施：
1. `INTERP_DEBUG_WANTS=1`（`TypeCheck/Common.hs` 的 `dbgWants`，惰性读一次环境变量）：stderr 打印 settle 每轮是否稳定与漂移键、finish 每轮 clean/drifted、外层每轮是否短路/稳定/漂移。默认零开销。
2. 外层不动点不收敛改为显式报错 `InstanceFixpointNotConverged`（此前最后一轮无论稳定与否都静默返回）。
3. `finish` 的漂移判定修成 α 归一（`alphaSchemeKey`）：原判定用裸编号 `schemeKey`，而每轮重推都给显式参数发新类型变量编号，于是**几乎每个绑定组合每轮都判为 drifted、空跑满 3 轮 finish**（prelude 实测：`drifted`→`drifted`→`drifted` 直到轮数用尽）。改为 α 比较后多数组合 1 轮 clean，少数 2 轮。
4. 外层不动点增量短路：ordinary 的结果只依赖 `(impT', outer)`；若本轮 implicit scheme 与上一轮 ordinary 检查所见的逐键 α 相等，直接复用上一轮 ordinary 绑定（跳过整遍 ordinary 重推）。prelude 实测第 2 轮输出 `implicit stable vs last round, reuse 131 ordinary bindings`。

代价/边界：
- 短路假设 ordinary 推断是 `(impT', outer)` 的确定函数（当前成立；若以后把跨轮共享的 Counter 可变状态引入 ordinary 路径，需重新评估）。
- 不收敛报错后，此前静默「能用」的病理程序会变成显式类型错误；目前 hspec 404 条与全部金标均未触发。
- 试过一个「elaborated body 前导 lambda 数 == 显式参数数 + 方案谓词数」的结构探针：局部 let-rec（0 个显式参数、体本身是 lambda）无法区分隐藏字典 lambda 与用户 lambda，已撤掉；真正有效的守卫是 α 漂移 + 不收敛报错。

证据：hspec `405 examples, 0 failures`（5.2s → 3.2s）；金标全绿且逐字节不变；bench RUNS=3（best）：fib 6651→5101 ms / alloc 19717→16794 MB，float-sum 2083→993 ms / 4954→2039 MB，list-ops 2254→1208 ms / 5709→2796 MB，pipeline 13142→5604 ms / 26681→13884 MB；空脚本启动 2.2s → 0.83s。

顺带收尾 `Data → Container` 迁移：`utils/Json.itr` / `utils/Test.itr` 的 `import Data.*` 改 `Container.*`；`utils/Data/Report.itr` 模块头改 `module Data.Report`，`test/pipeline.txt` 同步 `import Data.Report;` —— `pipeline` / `parsejson` 两条金标恢复全绿。

## DN-037：尾调用蹦床与深度守卫（2026-12-14）

**2026-12-21 · P3 启动与列表处理（隔离副本已验收，主源码未采用）**。用户同意继续性能优化。为降低短脚本重复检查 Prelude 的成本，隔离版构建时嵌入静态检查结果，启动时逐字核对，改动后回退，运行效果逐次执行。常驻检查服务在 Prelude 变化时清除模块缓存。另以累加器实现列表反转，按输入顺序构造 CSV 字段，并减少匹配和类型检查分配。代价是可执行文件增大，定制 Prelude 需重新构建才能跨进程命中，长字段仍有复制开销。是否在主项目采用及是否扩展到依赖模块待定。见 [P3 验证与补丁](p3-20261221/README.md)。

**2026-12-21 · P2 递归字典复用（隔离副本已验收，主源码未采用）**。用户要求继续优化递归、参数传递和 Prelude 初始化。仅在直接递归且原样转发生成的字典参数时复用绑定，按位置访问实参，已证明的整数比较可省去重复分派。遇到不支持的节点时重新构造环境。初版在列表匹配上反复构建计划导致 CSV 分配回升，已收紧条件。可选 --batch 只复用无导入且内容未变的 Prelude 静态检查，逐文件重放初始化效果。代价包括额外的运行时值和蹦床分支、计划驻留以及符号分析的维护成本。是否扩展到模式分支需独立验证。见[实验与补丁](p2-20261221/README.md)。

**2026-12-21 · P1 求值优化（隔离副本验证，主源码尚未采用）**。针对递归调用分配过多的问题，试验顶层闭包裁剪、连续应用、字段投影及已知整数原语快速路径。短脚本补测后，增量调整 Prelude 初始化，复用第一次读取和解析结果，并验证限定名、字段和运算符优先级。保留深度守卫、字典选择和通用回退。代价是运行时需要维护快速路径与隐式构造子依赖。是否进一步做递归字典复用待验证。见[性能对照和边界](p1-20261221/README.md)。

**状态：已实施到主源码（P0 基线守卫第一批）。**

问题：`maxDepth` 统计的是「累计应用链长」，尾递归也累加——任何超过 10 万步的单链（真实数据循环）都会被 `Recursion Limited` 拦下。根因不是栈安全本身：`evaluate` 对纯代码是直接递归，闭包体在 `applyValue` 里同步展开，尾调用根本没有蹦床；累计上限实际上在替代宿主栈保护。

目的：尾递归按常数空间的循环迭代执行；深度守卫回归本职——拦住**非尾**失控链（待续 continuation 在堆上累积，失控实测 ~250 MB/s）。

方案：`Types.Computation` 新增 `Call Env Depth E' Continuation`；`applyValue` 的闭包应用不再直接 `evaluate`，而是返回 `Call`；`runCWith` 增加纯函数 `drive`（只消化 `Call`，自递归尾调用由 GHC 编译成跳转）——monad transformer 只在 `Primitive`/`Request` 边界出现。第一版把 `Call` 的消化放在 monadic loop 里，整套 spec 慢 30 倍以上，已弃。`evaluate` 增加尾位置参数：if 分支 / match 臂 / let 与 do 的体 / `At`·`AnnT` 继承尾位置；App 的函数与参数非尾；闭包体按调用点是否为尾位置决定 `d` 是否 +1。handler 内必须由 `handleC` 自己驱动 `Call`（`loop (bindC (evl …) k)`），否则 Request 会绕过 handler 直接冒到宿主——第一版正是这样挂了 5 条 handler/do 测试。

代价：每次闭包调用多一个 `Call` 节点与一次续体组合；纯尾死循环不再被守卫拦截（与多数语言一致，靠 Ctrl-C 停）。`run-golden.sh` 的体检 2 改用非尾失控 `1 + f n`；hspec 新增 150000 层尾递归回归。

证据：hspec `405 examples, 0 failures`（含新增尾递归回归）；金标除 `pipeline`/`parsejson` 外逐字节不变。这两条红是 `utils/` 的 `Data → Container` 迁移未收尾（`Json.itr` 仍 import `Data.Map`；`Report.itr` 头名 `Report` 与其新位置 `Data/` 不一致），不是本次改动引入。bench（-O2、RUNS=1）：fib 5766 / float 1958 / list 2171 / pipeline 10076 ms；同机同日 -O1 旧 exe 为 7019 / 2476 / 3354 ms（pipeline 当时断链无法对照）。非尾失控 2.4 s 报 `Recursion Limited 100001`；`count 300000` 通过。

待决：纯尾死循环是否需要可选的全局步数/时间预算（默认关）；`maxDepth` 是否随 continuation 开销重新定标。

## DN-036：`ability … derived`——尾撇字段自动生成访问器（2026-12-13）

用户观察：所有 ability 都跟着一模一样的样板——字段 `f'` 加一个手写访问器 `def f { s :: A p… } = s.f';`，问能不能合并。这些访问器不只是省字：泛型代码靠它们带上 `{s :: A p…}` 隐式约束（`edges g` 之所以能泛型，是因为 `edges` 本身带约束）。

**采用**：能力声明末尾可选 `derived` 关键字（opt-in，不改现有文件）：

```text
ability Something a = Something { ab' :: a -> a, raw :: a } derived;
-- 生成 def ab { s :: Something a } = s.ab';
-- raw 不带尾撇，不生成
```

语义细则：只为**尾撇字段** `f'` 生成 `f`（去掉一个 `'`）；生成物的 scheme/隐藏字典机制与手写 def 完全同构（binder 名固定 `s`，显示 `{s :: Something a}`）；非尾撇字段视为「不公开」，跳过；与用户自己的同名 def 冲突走现有 `Duplicated definition`；生成物参与导出列表校验与裸名导入（在 `recProgram` 之后、`mergePatternDefs` 之前插入，管线其余部分无感）。没写 `derived` 的能力行为逐字不变。

实现：`DataDecl` 加 `dDerived :: Bool`（`parseDataCore` 在 `sh` 时于分号前吃 `derived`）；`Parser.deriveAbilityAccessors` 扫 `StmtAbility` 生成 `StmtDef`（body 直接构 `$fld@f'` 标记应用，字典参数名 `s`），行号沿用能力声明行。**没有**做「默认派生 + 逐字段 opt-out」：`prelude.itr`/`Data.Abilities`/`Data.Graph.Abilities` 的访问器都是手写的，默认开会让它们全变重复定义；也没有做逐字段选择语法（YAGNI，真需要再扩展成 `deriving (…)` 列表）。

验收：Spec 新增 5 条（scheme 与手写一致、调用点解字典求值 42、非尾撇不生成、无 derived 不生成、同名冲突报 DuplicateDef）；新金标 `test/derived.txt`（同文件 derived + 路径导入带导出列表的 `derived-mod.txt`，`count`/`ab` 各得 42）。`403 examples, 0 failures`、`run-golden.sh` 全绿。

## DN-035：同尾默认别名的 unqualified 导入不再报错（2026-12-10）

DN-035 追加（2026-12-10）：**裸名冲突的诊断定位改按 ImportDecl**。用户反馈 WDG.itr 的红线落错行：`weightedEdges` 是第二段 import（`Data.Graph.Abilities`，第 5–9 行）带进来的，但诊断按**别名** `Abilities` 找到了第一条同别名导入（`Data.Abilities`，第 4 行）。现在 `checkBareClash` 返回具体的 `ImportDecl`，`importSpanOfDecl` 按声明相等定位（同名别名的两条不再混淆），消息里的来源也从别名换成模块名/路径（`bare import from `Data.Graph.Abilities``）。新增金标 `test/dupalias-clash.txt`（`Group` / `Data.Group` 同尾别名 + 本文件定义 `countG`）锁定「诊断必须落在第二条 import」。

用户写 `import Data.Abilities (…) unqualified; import Data.Graph.Abilities (…) unqualified;` 报 `module alias 'Abilities' is already used for Data/Abilities.itr`。根因不是裸名冲突，而是**默认别名**：名字导入不写 `as` 时别名取模块名最后一段，两个模块都叫 `Abilities`，`checkImportTarget` 直接拒绝——即使两个导入都不需要别名做限定引用。

规则调整：**后出现的同别名导入只要带 `unqualified` 就允许**（`unqualified` 导入只用裸名选择，不占用别名）；视图照常合并、裸名照常注入，但 `sImports/sModAlias` 里的别名登记**保持第一个导入**，所以限定引用 `Abilities.x` 仍归首个模块。后出现的同别名导入若**不带** `unqualified`，仍报错，提示改成 `as <Alias>`（原提示是 REPL 口吻的 `:unimport`，一并改掉）。模块体内的同名别名导入由新的 `dupAliasError` 按同一规则检查；模块自己的 `aliasMap` 用 `M.fromListWith (keep first)` 保留首个导入做限定改写（此前 `M.fromList` 会让后者静默覆盖）。

两处容易踩的边都验证过：`import Group (Monoid) unqualified; import Data.Group (Group) unqualified;` 可用（`tests/dupalias.txt` 金标，裸名 `mappend` 与类型 `Group` 同时工作）；把第二个导入改成限定形式仍按预期报错并提示 `as`。裸名本身的选择冲突不受影响（两个 unqualified 选中同名值仍报 duplicate）。验收：`398 examples, 0 failures`、`run-golden.sh` 全绿（新增同尾别名语料）。

## DN-034：编辑器检查耗时剖析与流程清理（2026-12-10）

用户反馈：保存后要等很久才出类型提示。给 `--check-types` 加阶段计时（prelude / read / imports / 目标文件）与两处轮数探针后，在 `utils/Data/Graph/UDGraph.itr` 上的原始分布：

```text
prelude        1.5s
imports       11.2s   ├─ FingerTree 自身 ~5.8s（依赖 Effects/Group/Abilities 之上）
                      ├─ Map 被**完整检查两遍** 1.9s+2.3s（UDGraph 与 Set 各导一次）
                      └─ Seq 自身 ~0.9s、Set 自身 ~0.2s、Abilities ×6（各 ~15ms）
目标文件       2.4s
合计          15.1s
```

两个轮数探针的结论：**settle 不是瓶颈**（1278 次收敛里 588 次 0 轮、684 次 1 轮、仅 6 次 2 轮）；大头是**模块级重复**——每个模块的 programChecker 外层不动点至少跑 2 轮（部分 3 轮），且同一模块在一次检查里被重复编译。据此做两项清理：

**1. 单次检查内的模块缓存（`moduleMemo`）。** `loadModule` 以规范路径为键缓存 `(ModuleRef, 视图 Session)`，**只在 `--check-types` 模式启用**（进程一次性、文件不变，天然无失效问题；REPL/运行模式关闭，避免编辑模块文件后拿到过期视图）。UDGraph 的 imports 11.2s→8.9s（Map 第二遍 2.3s→0ms）。

**2. 外层不动点的收敛条件收紧。** 原条件 `ordStable && impStable` 里的 `impStable` 是拿本轮 `impT'` 与上一轮比——**首轮必然失败**（初始为空），等于强制每个带实例的模块多跑一整轮（实例 pass + 普通 pass）。而正确性只需 `ordStable`：实例体用的是本轮 env 里上一轮普通 scheme，稳定后即最终 ordinary scheme；普通体用的是本轮现算的 `impT'`，天然配套。普通定义稳定即停（6 轮上限保留）。之前的 3 轮模块（左=4）全部降为 2 轮。

**效果**（同机）：UDGraph 检查 15.1s→11.1s（-26%）；`--check-types` pipeline 4.8s、numcols 3.8s；bench：fib 7.1→6.0s、pipeline 14.1→11.0s、float-sum 2.1→1.7s、list-ops 2.5→2.1s（全 `ok`）。验收：`398 examples, 0 failures`、`run-golden.sh` 全绿。

**剩余结构（诚实账）**：FingerTree 自身 ~5s 是它 40+ 个 def × 每个 def 2 轮（settle 0-1 轮 + finish 收尾）× 每轮的环境规模（prelude 139 def + Group/Effects/Abilities 候选）决定的；prelude 每次进程启动还要 1.5s。**下一步（当日已实施，见下方追加）**：把 `--check-types` 做成常驻进程（stdin 逐行收文件路径、复用 prelude 与 `moduleMemo`、模块文件按 mtime 失效），编辑器保存时的温启动延迟可降到「目标文件自身」≈2.4s（UDGraph）/1-2s（普通脚本）；扩展端需改为长连接协议。另一个方向是给 prelude/module scheme 落盘缓存，但 Session 结构序列化成本高、收益上限只有 1.5s。

DN-034 追加（2026-12-10）：**常驻检查进程落地**。解释器新增 `interp --check-server`：stdin 每行一个路径，每个请求输出一行 JSON；进程内复用 prelude 与模块缓存。模块缓存条目升级为 `(mtime, size, 直接依赖规范路径列表, ModuleRef, 视图)`，命中时递归校验直接依赖的 stamp（依赖改了就整条失效），实测：编辑被 import 的模块文件后，**不重启进程**的下一次请求立即看到新类型（`Int` → `String`）。单个请求异常只回一条错误诊断、不退出。扩展（0.2.3）改为懒启动常驻子进程（按 workspace root 复用；60s 超时或进程退出自动回退单次 `--check-types`）；任一 `.itr` 保存会清空扩展侧结果缓存（模块变化可能影响其它文件），模块级失效交给服务端 mtime 校验；`deactivate` 时杀进程。实测（冷/温同一会话）：UDGraph `--check-server` 首请求 16.1s（含进程内 prelude），第二请求 **3.1s**；pipeline 温请求 **79ms**。`run-golden.sh` 新增「--check-server 两个请求两行合法 JSON」检查。全部：`398 examples, 0 failures`、金标全绿。

## DN-033：实例改进——开放字典确定下来的变量要钉住（2026-12-10）

用户报告：`Data.Graph.UDGraph.topologySort` 的 scheme 里莫名多一个 `a1`（`Container (Map a0 Int) (a1, Int)`、`Container (Seq a0) a1`），且去掉 do 里两处类型标注也仍在。复现缩到最小：

```
def h (s :: Seq v) = fromList (toList s) :: Seq v
-- 修复前：{Container (Seq a0) a1} => Seq a0 -> Seq a0
-- 修复后：{Container (Seq a0) a0} => Seq a0 -> Seq a0
```

**根因**：`Container c a` 没有 fundep，`fromList` 的结果变量 `c` 与元素 `a` 只通过实例头 `Container (Seq x) x` 的**重复变量**发生关系。当这条约束在本边界是 open 目标时字典解不掉（`containerSeq` 等没有前提、但它们的目标里带变量；`containerMap` 有 `Ord k` 前提），DN-028 的即时兑现不管它，于是 `a` 一直悬空、被泛化成新变量。do 注解是另一条引信（表达式标注的变量是标注内局部量化的），但删掉它只是换了个来源。

**修法（实例改进）**：`dischargeOpen` 的候选扫描结果顺带做一步——唯一候选（按名字去重）命中后，补一次双向 `unify (实例头, 目标)`，**只提交变量绑定、不接字典**。守卫与 DN-031 的 pin 规则一致，宁可不猜：
- 目标自由变量数必须**严格减少**且不引入候选自己的新鲜变量（`Container (Seq a0) a1 → Container (Seq a0) a0` ✓；`Show a0`、`Measured v (Node v a)` 不减少 ✗）；
- 裸变量头（`C a`）不匹配任何刚体候选头，`C a` 不会被唯一的 `C Int` 顶掉；
- 字面量 want、用户声明并使用的隐式参数不动。

放在 `closeBindingWithOpen`（settle 的循环不跑改进，避免被批内临时 scheme 定死）：新函数 `dischargeAndRefine` 与原本的兑现**共用一次候选扫描**——分开跑两遍会把每个 want 的候选实例化翻倍，fib 实测 6.6s→12s；合并后 fib 7.1s、pipeline 14.1s（DN-028 之后 10.6s，剩余增量来自唯一命中时的 unify，`bench` 仍全 `ok`）。返回的 kept wants 一律重新 `apply (effTypeSub)`。

**已知边界**：改进只收紧类型，不新增/消去约束本身；目标头部是裸变量（`Container a0 a1` 的 carrier 未知）时无法改进——这是诚实的（字典确实由调用方定）。`topologySort` 最终 scheme：`{Ord a0, Container (Map a0 Int) (a0, Int), Container (Set a0) a0, Container (Map a0 (Set a0)) (a0, Set a0), Container (Seq a0) a0, Sized (Map a0 (Set a0))} => UDG a0 -> Maybe [a0]`，单变量。

验收：`398 examples, 0 failures`（新增「开放字典的实例改进」回归：带 `Ord` 前提的实例保持约束、负载变量钉回）；`run-golden.sh` 全绿、无金标 diff；`bench/run.sh` 全 `ok`。

## DN-032：可读性专项——类型显示、错误 positions/note、模式变量 hover（2026-12-10）

用户的原始诉求：错误看不懂、红色波浪线范围怪、hover 类型「太晕」、`(.)` 不可定义。逐项方案与取舍：

**1. 类型显示（`Pretty.printT'`/`prettyS'`/`prettyEff`）。** 全限定名太吵、auto 字典名（`container0 ::`）没信息、`Forall` 后的箭头层层加括号。改成：类型/effect 名只留尾段（`Data.Set.Set` → `Set`，`shortName`；`$` 前缀的内部合成名原样）；右嵌套箭头扁平化（`a -> b -> c`）；`AutoImplicit` 谓词只显示约束本身。**保留 `Forall a0 a1.` 前缀**（用户明确要求），变量仍按首次出现重编号。显式命名槽（`{o :: Ord a}`）不变。`(.)` 被限定名/字段访问语法占用，不改为算子；用户自己在 prelude 加 `(<<)`（`def (<<)` + `infixr 9` 今天就可用，实测 11/13 两例通过）。

**2. 错误提示。** 三类改进，文案保持英文（用户要求 notes 里不要中文）：
- **导入/重复类**回归可定位：`loadImportsBestEffort` 的诊断范围覆盖整条 import 语句（跨行也罩住）；裸名冲突按别名找到那条 import；`DuplicateDef` 无 span 时由 `secondDefSpan` 指到第二次定义的整行。
- **span 精确化**：`App`/`DictCall` 的失败挂到实参（`locAt`）并保留 callee note；`if` 条件、比较运算、`match` 分支统一失败挂到具体子表达式并加语境 note（「the condition of `if` must be Bool.」等）；非穷尽 match 挂 scrutinee。
- **文案**：`NumericLitMismatch` 说明「字面量类型被另一处用法定死」（`f 1 + f "s"` 这类此前会把锅甩给 `1`）；`String` 与 `[a]` 的错配追加「String is an opaque type here, not [Char]」专项 note。

**3. 模式变量 hover。** `P'` 加 `PAt Span`（`Parser.withPatSpan` 包每个模式原子），`inferArm` 把绑定变量的 span→类型记进 `spanTypes`，`--check-types` 的 `types` 数组自然带上，扩展端无需改动；`exhaustive`/`matchP`/`patType`/`qualify`/`prettyP` 等消费方剥壳。构造子名走符号表，本来就能 hover。

**4. 顺手**：`symbolsOf` 过滤 `$`/`#` 开头的内部名（保留用户算子 `$`）；扩展 README 校正「未保存编辑不生效」的过时说法（脏缓冲区写临时副本再查，早已生效）与模式 hover 覆盖。

验收：`396 examples, 0 failures`（Spec 里 53 处显示断言 + 3 处 predicate 机械更新）；`run-golden.sh` 全绿（`--regen` 顺带补上 `modfield`/`print-r3` 两处此前不在 regen 列表里的金标）；`bench/run.sh` 四项 `ok`。

DN-032 追加（2026-12-10）：**记录脱糖错误补位置**。`implicit def containerA = Container { toList' = … }` 漏 `fromList'` 时，错误只有 `` `Container` still needs field `fromList'`. ``、`badSpan` 拿不到 span（marker 是裸 `Var`，位置在外层 `At`），VS Code 的波浪线落在文件开头的 `module` 行。修法：`desugarE/desugarP` 把最近一层 `At`/`PAt` 的 span 往下带（`pend`），`recBuild/patBuild/ctorFields` 用它；`badSpan` 首行改成 `sl:sc:el:ec:` 四元组，`Main.parseErrSpan` 认得（兼容 Megaparsec 的 `path:line:col:`），`stripOwnPos` 把 JSON 诊断里的定位行去掉。现在 `--check-types` 给出 `sl:5,sc:27,el:5,ec:66` 正好罩住那个 `Container { … }` 字面量；记录**模式**里的「字段不对/重复」同样定位。回归：Spec 新增「记录构造缺字段：错误带行:列定位」。

## DN-031：隐藏字典跨道的三层根因——settle 收敛、实例体与普通 scheme 的不动点、实例匹配钉不住变量（2026-12-09）

症状链：`Data.Group.groupBy` 在 pipeline/numcols/parsejson 三份语料里要么报 `Recursive dictionary constraints did not converge within 64 rounds`，要么跑起来后 `Eval Error: Pattern match is not exhaustive: no arm matches (EmptyCtr Data.Map.Leaf <closure m>)` —— `_toList` 拿到的是 `emptyMap` 的 EmptyCtr 字典而不是 Container 字典。三个独立根因依次暴露：

**1. settle 的定点判等不认 α-排列。** 最小 3-def 复现（`groupBy → _mapToGroup empty → toGroup`）的燃烧批是 `TG.groupBy`，每轮 scheme 是同一棵树、类型变量编号整体轮换（`Container (Map a b) (String,Table) => c -> Table -> [Group]` 的 (a,b,c) 每轮换序）。原来的 `next /= applyTEnv su schs` 直接比结构，永远不等。现改成 `alphaSchemeKey`：谓词按出现顺序 + 类型做**首次出现重编号**（按 id 升序不是排列不变的，第一版就栽在这），`AutoImplicit` 的名字抹掉（容器/数字类自动名的序号会漂）。settle 2 轮内收敛，3-def 复现退化为正确的「隐式歧义」错误而不是烧燃料。

**2. 实例体与普通 def 各对着过期的 scheme 展开（运行时字典错位的真凶）。** `programCheckerCore` 原来是三趟：普通 def（得 scheme₁）→ 隐式实例（对着 scheme₁ 展开）→ 普通 def 再查一遍（对着实例方案，得最终 scheme₂）。问题在**实例体停留在 scheme₁ 上**：`containerMap` 的 `fromList' = _fromList` 按 scheme₁ 的 `{Ord, EmptyCtr} => …` 补了**两个**字典洞，而 `_fromList` 末轮前提收敛成 `{Ord}` —— 运行时 `_fromList` 闭包只有一个字典 λ，多出来的 EmptyCtr 实参就顺位喂给了值参数 `l`，`go empty EmptyCtr` 在 `match l with [] | (k,v):rest` 上炸。现在改成不动点：每轮「实例（对上一轮普通 scheme）→ 普通 def（对本轮实例 scheme）」，用 α-等价比较双方 scheme，稳定即停（6 轮上限）。实例体与普通体因此总是配套。

**3. 实例匹配选得中、钉不住（结果变量悬空）。** `toList ft`（含 `show`）里 `Container (FingerTree Int Int) a` 的 `a` 只能由实例头 `Container (FingerTree v a) a` 的**重复变量**钉成 Int。`matchCandidateType` 原来只允许候选侧变量绑定，目标侧的 `a` 永远悬空 → 匹配失败 → 一路 `Show [a]` 歧义。现在：
   - 单向匹配补一条：候选变量**已定形**且对位是目标变量时，把它的值原样钉到目标变量上（重复变量头就靠这条）；候选侧是实例自己写死的形状/字面构造时**不钉**（否则 `C a` 会被唯一存在的 `cInt :: C Int` 顶掉，DN-028 的四条回归就是这么红的）。
   - `resolveWanted` 对**非闭合目标**：选中唯一候选后补一次双向 `unify`，只有目标自由变量数确实减少才接受（`Container (FingerTree Int Int) a → … Int`）；钉不住（`Show a` 裸变量）仍报原来的「无法确定隐式参数类型」歧义。`matchCandidate` 因此多返回一个实例化头类型。
   - 顶层表达式的隐式解析从「按 wants 顺序一次过」改成「失败留到下一轮重试」：`Show [a]` 先试会失败，`Container` 解出钉住 `a=Int` 之后重试即中。

**附带**：`utils/Data/FingerTree.itr` 的 `containerFingerTree` 早就该泛化成 `∀v a. {Monoid v, Measured v a} => Container (FingerTree v a) a`，此前算出来 `sVars=[]`（变量被当成外层拥有）——根因就是第 2 条的 scheme 代际错位，不修不动点，单独改 `closeBinding` 永远对不齐。

验收：`396 examples, 0 failures`；`test/run-golden.sh` 基线全绿（pipeline/numcols/parsejson 三条恢复，parsejson 顺带补回 `import Data.Map as M;`，见 DN-030 末尾的缺口 #2 绕过）；`FingerTree Int Int` 的 `fromList → toList` 端到端打印 `[1,2,3]`（无任何类型标注，`containerFingerTree` 的谓词在调用点自动解出）。`bench/run.sh` 四项全 `ok`。代价：最大模块图（pipeline）类型检查 6801→11044 ms、alloc 24068→33290 MB——多一轮实例/普通不动点 + 顶层隐式重试；后续可只在本轮任一 scheme 漂移时重查受影响的下游 SCC。

## DN-030：跨模块记录构造可写、导出表校验、隐式实例跨模块可见（2026-12-09）

DN-026 缺口 #1 的修法落地，顺带补上它暴露的两处配套问题。

**1. 记录构造的构造子名按「使用处拼写 → 规范名」解析。** 字段表（`FieldTab`）按**规范构造子名**登记（`Data.Abilities.Container`），而源码里写的是裸名（unqualified 导入的 `Container`）或别名限定名（`A.Container`）。`runProgWithAt` 里的记录脱糖（`recProgram` → `ctorFields`）跑在别名/裸名改写**之前**，于是永远查不到 → 报「不是 record constructor」。现在 `Tabs` 带上两张表（`sBare` 与 `sessionAliasMap`），脱糖时先做拼写映射；映射表按**模块自己的导入**构造（`compileModule` 里用 `imps/views` 现算，因为 `applyLoaded` 在该路径 `register=False`，会话的 `sImports` 不含本模块的别名）。查不到再退「尾段唯一匹配」，尾段撞名报定向歧义。发射的构造子是**规范名**，后续的 `resolveAliasStmt`/`renameTypeRefStmt` 自然是恒等。记录**模式**同一条路径（`patBuild`）一起修好。

**2. 导出表不许写不存在的名字。** `compileModule` 在裁剪导出集之前先 `validateExports`：每个导出名（按本模块规范名限定）必须出现在导出宇宙里（本模块定义的值/类型/构造子/effect/ability/同义词/算子，或经签名可达透传的依赖名字），否则报 ``module export list names `X`, but it is neither defined in this module nor reachable through its exports``。立刻抓出一条真 bug：`utils/Json.itr` 的导出表里有 `runErrors`，全仓没人定义它（改名后忘了同步），此前被静默裁掉。

**3. 隐式实例要跟着模块视图走。** `restrictSession` 原来只按 `meVals` 留 `sTEnv/sEnv`，而隐式实例的 scheme 不在 `meVals` 里 → 导入方看得到候选名（`sImp` 由 `meImps` 过滤）却查不到 scheme，`empty` 这类会报「No implicit value … is available」。改成 `meVals ∪ meImps` 一起留。`Data.Map` 的导出表也补上了 `emptyMap, containerMap`（模块有导出列表时，隐式实例必须在列表里才会导出，§9.3）。

**已知代价**：模块视图带更多候选后，最大模块图（bench pipeline：Csv+Table+Group+Map+Report）的**类型检查**变慢：pipeline 4939→6801 ms、alloc 20121→24068 MB（fib/float-sum/list-ops 持平）。给 `matchCandidate` 加了「头构造子粗筛」没有改善，说明开销不在候选实例化，而在更大的环境/视图合并上，后续可查（不影响运行时语义）。

**顺带**：`test/pipeline.txt`、`test/numcols.txt`、`bench/pipeline.itr` 都加了 `import Data.Map as M;` —— 这只是 DN-026 缺口 #2（隐藏字典推迟到调用点）的标准绕过：`groupBy` 内部用 `empty` 建的字典是隐藏的，调用方得能看见 `emptyMap`。

验收：`396 examples, 0 failures`；`test/run-golden.sh` 全绿（pipeline/numcols/parsejson 三条随之恢复）；`utils/Data/{Map,Set}.itr` 的 `Container { … }` 记录构造按原样通过（`Data.Map.containerMap : {ord0 :: Ord a0} => Container (Map a0 a1) (a0, a1)`、`Data.Set.containerSet : {ord0} => Container (Set a0) a0`），Set 的行为探针（size=7 / union·inter·diff / subset / isEmpty / deleteMin·deleteMax）全对。

DN-030 追加（2026-12-09）：**import 语句可以跨行了**。语法层本来就支持（`parseImportLine` 是普通 megaparsec，换行当空白），卡住的是**按行切分**的抽取：`importLines`/`importLinesWithNo`/`blanckImportLines` 每个物理行单独喂给解析器，多行写法在第一行就 `unexpected end of input`。现在统一走 `importSpans`：从 `import ` 开头的行起，圆括号没配平（`netParens`，跳过字符串里的括号）就继续吃下一行；遇到下一条 import 或文件末尾就停（写歪了照常报错）。`blanckImportLines` 按 span 的起止行**整段清空**（行号不变），`importLines`/`importLinesWithNo` 用同一条扫描。选择表、`as`、`hiding`、`unqualified` 都可以跨行；子句顺序不变（`as` 在选择表/hiding **之前**）。验收：`test/modsel.txt` 的首个 import 改成跨行写法（金标随之重生成，只有 echo 行号位移），另用自包含模块验证了模块路径的跨行 import（选择 `( … ) unqualified` 与 `hiding ( … )` 两种）。

## DN-029：`impossible`——穷尽检查的兜底臂不该污染效果行（2026-12-08）

DN-028 的附带发现：`utils/Data/FingerTree.itr` 用 `E.raise Unit` 收那些「按构造到不了」的分支，结果 `Effects.Error ()` 一路爬到公共 API：

```
def viewL      : ... => (FingerTree a0 a1 -> {Effects.Error Unit} Maybe (a1, FingerTree a0 a1))
def _smallTree : ... => ([a1] -> {Effects.Error Unit} FingerTree a0 a1)
```

根因是表达的缺口：`match` 要求穷尽，而列表长度（`[a]`、`[a,b]`…）不可证穷尽，兜底臂**必须**有一个体；当时唯一能填「任意类型」的逃逸口就是 `raise`，而 `raise` 的语义恰恰是「可恢复、要进签名的失败」——正好是不该塞进签名的那种。

三个候选：

1. **纯 `.itr` 自递归底**：`def panic (m :: String) :: a = panic m;`（DN-027 之后签名让它合法）。实测 `Forall a0. (String -> a0)` ✓ 效果行干净 ✓，但要跑满 100001 层才 `Recursion Limited`，**消息丢失**。
2. **host 原语** `panic :: forall a. String -> a`。现成范本就在代码里：`$fieldErr`（`Builtin.hs` 的 `Forall {0,1}. String -> a -> b` + `applyPrim` 抛 `Located` 错误），照抄约三行。干净，但要占一个内置名、消息得手写、位置信息得额外传。
3. **语言节点** `impossible`——选了这条。

选 3 的理由：**位置免费**（`withSpan` 产出 `At sp (Impossible …)`，`evaluate` 的 `At` 分支已有 `catchError (throwError . addSpan sp)`，报错自动带 `文件:行:列` 并指到那一臂）；**无参数约定**（不用编消息、不用挑一个假实参）；语义上「这一臂不需要匹配任何类型」正是穷尽检查兜底臂该有的意思，对齐 Rust 的 `unreachable!()`、Agda 的空 case。消息做成可选后缀：`impossible "digit 只可能是 1..4 个元素"`。

语义三条，都很小：

- 推断：结果类型取 `fresh`，`irWanted = []`（不发隐式约束），`irNow = emptyEff`（不带 effect）。于是它能填元组、函数返回类型、任何臂位置。
- 求值：`Impossible m -> Failed (Located Nothing (Unreachable m))`，文案 `Reached a branch marked impossible[: 消息].`。
- 泛化照常：`def boom (x :: Unit) :: a = impossible` → `Forall a0. (Unit -> a0)`。

边界与注意：

- `impossible` 进了 `reserved`，但 `symbol` 自带 `nextNotVar` 词边界，所以 `impossibleThing` 仍是普通名字（已测）。
- **没有放宽穷尽检查**：漏臂照报 `not exhaustive`（已测）。它是给「已经写了所有可达臂」的位置用的。
- 它是表达式不是函数：当值传参时按求值顺序就会 trap（`map impossible []` 也炸，call-by-value 使然）。
- 加 `E'` 节点的遍历 fan-out 共 10 处（Parser 的 desugar、Synonym、Qualify 三份、TypeCheck 的两份、Elaboration 的两份、Eval 的 evaluate/freeVars、Infer 的 inferExprCore、Pretty 的两处）——`-Werror=incomplete-patterns` 会把它们全部列出来，加节点时别手工猜。

顺带记录 `handle` 的两个语法点（写金标时踩到）：

- 效果类型实参表一路吃到 `in`，所以**没有参数的 effect 不写尾巴名**——`handle Err in expr with { return v -> …; die w res -> …; }`；`Error e` 那种带参数的才写 `handle Error e in …`（那里的 `e` 是类型实参）。这不是缺陷，只是 `ts <- many (notFollowedBy "in" *> parseTypeAtom)` 的直接后果。
- **0 元操作写不出 handler 臂**（真缺口，未修）：`parseHandle` 的臂固定吃两个绑定名（`op arg res ->`），所以 `effect Tick { now :: Unit }` 这种无实参操作没有任何合法臂形，`handle` 掉不了它。要修就是让 `arm` 的绑定数量跟着操作的箭头元数走（少给一个 binder 就少绑一个），顺带允许 `effect Halt { halt :: a }` 这类「只有停下、没有载荷」的效果。

验收：hspec 8 条（效果行干净 / `raise` 对照 / 带消息 trap / 无消息 trap / 元组位置 / 底在返回类型 / 穷尽检查未削弱 / 词边界）+ `test/impossible.txt` 金标 8 行；`396 examples, 0 failures`；其余金标逐字节不变；bench alloc 持平（19936 / 2973 / 5292 / 20121 MB）。
