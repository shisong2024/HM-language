# Language Reference：当前语言参考

更新于 2026-12-29，已纳入显式重导出 R1/R2。具体边界见[文档入口](README.md)。未来方案与决策见 [Design Notes](DesignNotes.md)。

主源码已采用 R0–R5、ability/固定 effect 基础版、参数化 effect/深层 handler/do（commit `2df939b effects and handlers`）、模块系统（隔离编译 + 名字导入 + 导出列表 + 选择性/hiding/unqualified，Stage 1/2）、Float、数值字面量重载与 Num/Fractional/Floating 数值塔（prelude）、同名 effect 的多实例（DN-025）、def 类型签名与多态递归（DN-027）、无前提实例兑现含变量的字典目标（DN-028）、`impossible` 兜底臂（DN-029）、跨模块记录构造与 import 跨行（DN-030）。高阶类型构造器和 ability 多态方法见[H3R1 用法与边界](H3R1.md)。

第 6、7 节描述 ability/固定 effect 基础版。第 10 节的参数化 effect/handler/do 也已进入主源码，`cabal run interp` 直接支持；[36](../TODO/36-参数化Effect与深层Handler完整代码.md) 保留其完整代码、原理与验证记录。

## 1. 运行与程序组织

Cabal 包与可执行文件名为 `interp`，目录名为 `interepter`。从项目根目录运行：

```bash
cabal build
cabal run interp
cabal run interp -- example.txt
```

启动时读取相对路径 `utils/prelude.itr`。`Unit`、`Maybe`、`Ord`、`Show` 等类型及常用函数由当前 Prelude 提供，不能当作都由类型检查器内建。

编辑器工具可调用 `interp --check-types <file>`：只做解析 / 导入 / 类型检查、**不求值**，输出一行 JSON（带 Span 的表达式类型、定义 scheme、可见名字 scheme、带 Span 的诊断），供 VS Code 扩展做悬停与波浪线。检查协议 v2 保留原有 `t` 字段，提供 `display`、符号的 `full` 和 `slots`、调用处的 `resolutions`、诊断的 `code` 与 `severity`。检查模式对 Prelude 与传递导入也只做静态检查。见 [VS Code 插件说明](../editor/vscode-interp/README.md)。

程序声明与表达式通常以 `;` 结束。REPL 的 `:t` 接受省略末尾分号。空白不构成缩进语法；换行本身不是块边界。`--` 注释可出现在行首或代码末尾，字符串中的 `--` 不启动注释。

| REPL 命令 | 含义 |
|---|---|
| `:help` | 帮助 |
| `:kind List` | 查询类型或类型构造器的 kind |
| `:type-full expr` | 查看完整类型、量词和隐式槽名 |
| `:info show` | 查看绑定的类型及可显式传入的隐式参数 |
| `:instances Show` | 按构造器列出当前会话可见的候选 |
| `:resolve Show [Maybe Int]` | 查看闭合类型的字典选择和依赖 |
| `:explain show [Just 1]` | 检查表达式并展示实例选择，不求值 |
| `:t expr` | 推断类型及立即效果，不执行表达式 |
| `:load path` | 以脚本模式加载文件（内容并入当前会话） |
| `import "path" as M` | 按路径导入模块（隔离编译，别名必填） |
| `import Data.Map [as M] [(…)] [unqualified]` | 按模块名导入（见 §9） |
| `:modules` | 列出已导入模块（别名、路径、规范化路径） |
| `:reload` | 卸载并重新加载全部导入模块 |
| `:unimport M` | 卸载模块 M（按导出集合精确删除） |
| `:implicits` | 列出会话候选，提示潜在 head 重叠 |
| `:trace` | 显示上一次求值批次的输出事件，不重放输出 |
| `:q` | 退出 |

当前 `:t` 类型标签显示为 `Type:`，普通批次求值输出使用 `Type :`。这些是显示格式，不是语言语法。

## 2. 值、函数与表达式

基础类型包括任意精度整数 `Int`、双精度浮点 `Float`（2026-11-24 起）、`Bool`、`String`、同质列表 `[a]` 和异构元组 `(a, b, ...)`。`Unit` 当前通过 Prelude 的 `data Unit = Unit;` 提供，使用 `Unit` 值。

数值字面量与重载（`2026-11-24` 起，`2026-11-26` 扩展）：字面量在**同一个批次/表达式**内是「柔性」的——整数字面量可以落到任何带 `Num` 实例的类型，小数字面量落到任何带 `Fractional` 实例的类型。未受约束时在定义/批次边界默认：整数 → `Int`，小数 → `Float`。因此 `5 + 1.2` 是 `Float`，`5 + 2` 是 `Int`，`do { a = 5 + 2; b = a + 1.2; b }` 里的 `a` 会跟着变成 `Float`；`z + 2`、`2 * z`、`z + 1.5`（`z :: Complex`）都成立，`(5 :: Complex)` 与 `(1.5 :: Complex)` 也是 `Complex`。没有子类型：**已经求值为 `Int` 的表达式不能与 `Float` 混用**；模式字面量仍只匹配 `Int`。

字面量的泛化（2026-11-28，DN-023）：**有参数**的 def 里的字面量随参数泛化——`def inc x = x + 1` 是 `Num a => a -> a`，`def half x = x / 2` 是 `(Fractional a, Num a) => a -> a`，`inc 2.5` 与 `half 3` 都成立；`implicit def` 实例体里可以按字段类型直接写字面量（如 `Dual a` 的 `Num` 实例里写 `0`）。**无参** def、let/do 绑定与顶层表达式仍是 MR：默认化按约束选类型（`Num` → Int，`Fractional`/`Floating` → Float），`def x = 1 + 0.5` 是 Float、`def n = 5` 是 Int。落到没有对应实例的类型时报 `NumericLitMismatch`（如 `if 1 then ...`、`1 2`）。**lambda 体绑定视同有参 def**（2026-12-14，DN-042）：`let f = lambda n -> n + 1`、`def f = lambda n -> n + 1`、do 绑定 `f = lambda n -> n + 1` 随类型泛化（`Num a => a -> a`），不再 MR 默认成 `Int -> Int`；只有真正的无参值绑定仍 MR。签名里显式写下的类型变量（`def var :: Poly1 a = …`）不受默认化影响（DN-041）。

默认化也会看已有约束：类型被 `Fractional`/`Floating` 约束要求时，未定的字面量变量默认 `Float`（`2 / 3`、`sqrt 2` 都得到 `Float`），否则整数默认 `Int`。def 类型里**闭合且本环境没有候选**的字典约束不会被隐藏（如 `{fractional0 :: Fractional Int} => …`），能自动补齐的闭合字典仍然隐藏。

内层边界不替外层做主（2026-11-28，DN-024）：`let`/`strict let` 这类中间边界只默认化**自己新引入**的柔性变量；凡与外层绑定变量相连的约束（含字段投影的行约束 `{f : v | r}` 把 `v` 连到 `r`）都原样上抛给外层 def 泛化。所以实例体里写 `let base = x.primal ** y.primal in …` 不会把 `Floating (Dual a)` 塌成 `Floating (Dual Float)`。`:t 名字` 现在直接回显该绑定的 scheme（与 `def` 回显一致），不再因默认化显示成单态。

算术（2026-11-25 起）由 prelude 的 ability 承担，不再内建：
- `Num a`：`+ - * negate abs signum fromInt (^)`；`^` 的指数是 `Int`（重复乘法的代价是任意 Num 类型都可实现）。
- `Fractional a`：`(/)` 与 `fromRational'`（字段，`Int -> Int -> a`；小数字面量重载时用分子/分母构造）；Float、Complex，Int 没有。
- Int 的除法/取模是普通函数 `div`/`mod`（向下取整，底层原语）。
- `Floating a`：`sqrt`、`exp`、`log`、`**`（字段 `sqrt'/exp'/log'/powF'`）——2026-11-26 起 `**`/`sqrt` 不再是 Float 专用。
- `Complex`（`utils/Num/Complex.itr`）：`Complex { real, imagine }`，带 `Num`/`Fractional`/`Floating`/`Show` 实例与 `norm`；`sqrt z`、`exp z`、`log z`、`z ** n` 都走通用接口（极坐标实现），`show` 对负虚部输出 `1.0-2.0i` 这类形式。
`Ord Float`/`Show Float` 已提供；转换与解析用 `toFloat`、`fromFloat`、`readFloat`。隐式字典由调用点自动补齐；实现层 **auto 命名**的字典（如 `{num0 :: Num Int}`、`{container0 :: Container (Set a) a}`）一律不在类型显示里露出容器名（2026-12-10 起，`{Num Int}`、`{Container (Set a0) a0}`），只有用户**显式命名**的槽（如 `{o :: Ord a}`）才带名字。

```text
def square x = x * x;
def choose b x y = if b then x else y;
def identity x = x;
(lambda x y -> x + y) 2 3;
let (x, y) = (2, 3) in x + y;
```

函数以空格应用，支持柯里化与部分应用。普通函数参数、lambda 参数是名字；**def 的参数也可以是模式，且同名 def 可写成多条方程**（2026-10-31 起，见下）。顶层定义按依赖分组处理，支持递归与互递归。

`let` 的模式必须不可失败，例如变量、通配符或由它们组成的元组。可能失败的列表/构造器模式应使用 `match`。普通局部 lambda 绑定可以递归；不要据此推断任意局部值都支持安全递归。

核心求值器按值调用：函数与实参先求值，元组/列表元素按顺序求值，`if` 只执行所选分支。但隐式 elaboration 会改变表达式形状：带字典约束的绑定可能变为隐藏字典函数，执行绑定时只是构造闭包，实际计算发生在补入字典后的使用处。第 6 节说明这个区别。

**`guard` 块（2026-10-31 起）** 是多分支条件的语法糖，在解析期脱糖为嵌套 `if`。用花括号分块、分号分隔分支，每分支写作 `条件 -> 结果`，并以 `else -> 结果` 兜底：

```text
def classify n = guard {
    n < 0  -> "neg";
    n == 0 -> "zero";
    else   -> "pos"
};
classify (-5);   -- "neg"
```

按源码顺序取第一个成立的分支；条件必须是 `Bool`——写成非 `Bool` 会把它强制成 `Bool`（如 `def f n = guard { n -> 1; else -> 2 }` 使 `n :: Bool`，`f` 得 `Bool -> Int`）。`else` 只能出现一次且必须在最后，缺失、多写或位置不对都会解析失败；空 `guard { }` 也失败。`guard` 是表达式，可作语句、也可嵌进算式，但与 `if` 一样不是原子表达式，作子表达式时用括号：`1 + (guard { true -> 2; else -> 3 })`。

**模式函数方程（2026-10-31 起）**：`def` 的参数可以直接写模式（构造子、`cons`、列表、元组、record、字面量），不必再手写 `match`。单条方程在解析期脱糖为对参数的 `match`，因此与手写版逐字等价，并复用 `match` 的推断、穷尽性检查与求值：

```text
data Person = Person { name :: String, age :: Int };
def getName (Person n a) = n;              -- 等价于 def getName p = match p with Person n a -> n;
def getAge (Person { age = a }) = a;       -- record 模式参数
def sum2 (x, y) = x + y;                   -- 元组模式参数
def f (x :: Int) (Person n a) = x + a;     -- 可与 (x :: T) 标注混用，标注仍钉住类型
getName (Person "Ann" 30);                 -- "Ann"
```

**同一 parse 单元（一个文件 / 一行 REPL 输入）里同名的多条 `def` 合并成一个多方程函数**，按源码顺序取第一条匹配的方程：

```text
data Shape = Circle Int | Rect Int Int;
def area (Circle r)  = r * r;
def area (Rect w h)  = w * h;              -- 两条方程合起来对 Shape 穷尽
def len []      = 0;
def len (x : xs) = 1 + len xs;             -- 递归多方程
area (Rect 3 4);                           -- 12
len [1, 2, 3];                             -- 3
```

规则与边界：
- **穷尽性交给 `match`**：单条方程只覆盖多构造子类型的一部分（如只有 `def unsafe (MkW n) = n`）会报非穷尽；补齐其余构造子的方程即可。合并后仍缺构造子同样报非穷尽。
- **各方程元数必须一致**，否则报 `equations for \`f\` have different numbers of arguments`；**隐式参数必须一致**，否则报 `inconsistent implicit parameters`。
- 合并只发生在**同一 parse 单元内**：REPL 里分两行输入的两个同名 `def` 仍是后定义遮蔽前定义，不合并。
- **全是普通参数**（不含任何模式）的重名 `def` **不合并**，仍按既有的 `Duplicated definition` 报错——避免把误写的重复定义悄悄变成方程。
- 算子同样适用：`def (<+>) [] ys = ys; def (<+>) (x : xs) ys = x : (xs <+> ys);`。
- 尚不支持 pattern guard（分支里再绑定变量并带失败路径）；简单的多分支条件用 `guard { … }`。

## 3. 类型推断与注解

语言采用 HM 风格的自动泛化与实例化。每次使用多态定义都会独立实例化量化变量。类型构造器可应用于类型，例如 `Maybe Int`、`Ord [Int]`；也支持类型变量应用 `f a` 和命名构造器的部分应用（如 `Either e`）。`List a` 与 `[a]` 等价，`List` 是保留的内建类型名。类型别名仍须写满实参。

```haskell
ability Functor f = Functor { fmap :: (a -> b) -> f a -> f b };
```

这里 `f` 的 kind 为 `Type -> Type`，在字典中共享。方法的 `a` 和 `b` 每次投影独立实例化，也可写成 `fmap :: forall a b. (a -> b) -> f a -> f b`。多态方法初始化不能产生立即效果，构造时必须给齐字段，通用记录更新不能替换多态字段。显式 `forall` 仅用于 ability 字段。参见[标准库实现](../utils/Container/Functor.itr)和[跨模块示例](../test/hkt.itr)。

```text
def asInt x = x :: Int;
(lambda x -> x + 1) :: Int -> Int;
```

类型注解使用 `::`。必要时用括号界定被注解表达式。**支持 `(x :: T)` 形式的显式参数类型标注**（2026-10-31 起）：它把该参数的类型钉住。例如 `def getName (r :: Person) = r.name` 得到单态的 `Person -> String`，而不是对任何带 `name` 字段的类型都成立的多态投影（见 §4）。标注里可含类型变量（`(o :: Ord a)` 照常泛化）；标注中的未知类型会报错。

同一个 `def` 的隐式参数与 body 注解中，同名源变量 `a` 共享；不同定义独立。`let` 绑定值 RHS 内的注解保留局部范围，不参加外层定义的共享，`in` 后续表达式仍属于外层 body。裸注解中常用单个小写字母作为变量；`data`/`type` 声明的显式参数表另有名字绑定。

```text
def same {o1 :: Ord a} {o2 :: Ord a} x y =
    (o1.cmp' x x, o2.cmp' y y);
-- x、y 的类型相同。

def independent {o1 :: Ord a} {o2 :: Ord b} x y =
    (o1.cmp' x x, o2.cmp' y y);
-- a、b 独立。
```

注解中的类型变量属于当前推断机制；不要将它等同于 higher-rank 或显式刚性全称量化。

### 3.1 def 类型签名

`=` 之前可以写结果注解，与参数标注合起来构成这个 `def` 的类型签名：

```text
def depth (n :: Nested a) :: Int = match n with …;
def consT { m :: Measured v a } (x :: a) (ft :: FingerTree v a) :: FingerTree v a = …;
```

- 签名里的小写名**隐式量化**，并与同一 `def` 的参数标注、隐式参数按名字共享（见 §3）。没有 `forall`，也没有 `C =>`：语境就用隐式参数 `{ m :: Measured v a }` 的写法，签名体和函数体同一套语法。
- 签名**只钉类型**：类约束和 effect 行仍由推断补齐，`:t` 回显补齐后的 scheme。`def logIt (s :: String) :: Unit = putStrLn s` 得 `(String -> {Console} Unit)`。
- 箭头没写 effect 行表示**行未知**（开放），不是「纯」；写出 `{Console}` 就是上界（`{FileIO}` 容不下 `Console`）。目前没有要求「纯」的语法。
- 没标注的参数不算签名的一部分，仍由函数体定形：`def g x :: Int = x + 1` 得 `(Int -> Int)`，不会报「签名过宽」。
- **签名是检查、不是假设**：函数体必须真的和签名一样多态。签名变量被钉成具体类型、两个变量被统一、或声明变量逃出作用域，都会报 `The signature is more general than the body allows`，并指出是哪一种。
- 换来的是**多态递归**：递归点每次实例化签名，所以 `FingerTree v a → FingerTree v (Node v a)` 这种类型参数变复杂的递归写得出来。多态递归不可自动推导（不可判定），要用就写签名。
- 多条模式方程共用一个签名：写在任一条上即可覆盖整组；写出互不一致的签名在解析期就报错。

## 4. ADT、模式与 Record

```text
data Tree a = Leaf | Node a (Tree a) (Tree a);
type Name = String;
data Person = Person { personName :: String, personAge :: Int };

def age p = p.personAge;
def older p = p { personAge = p.personAge + 1 };
def label p = match p with Person { personName = n } -> n;
```

支持位置构造器、Record 构造（跨模块也可：裸名 / 别名限定名按导入解析，见 §9）、字段读取、不可变字段更新、Record 模式、列表与元组模式。模式检查包含重复变量与穷尽性检查；各构造器分支应覆盖可能输入。

**`impossible` 兜底臂（2026-12-08 起，DN-029）。** 有些分支按构造到不了，但穷尽检查仍要求写出来——最典型的是在**列表**上做长度模式（`[a]`、`[a, b]`……永远差一个兜底）。用 `raise` 收场会让整条调用链的效果行多出 `Error`；`impossible` 是这一位置的专用写法：

```text
def toDigit l = match l with
      [a] -> One a
    | [a, b] -> Two a b
    | _ -> impossible "digit 只可能是 1..4 个元素";   -- Forall a. [a] -> Digit a
```

它是一个表达式，不是函数：结果类型取新鲜变量（能填任何位置，包括元组、函数返回类型），**不产生任何 effect**，也不发隐式约束。真跑到就抛求值错误 `Reached a branch marked impossible[: 消息]`，位置指向那一行。消息可省略。它是保留字，但按词边界生效（`impossibleThing` 仍是普通名字）。

取向提示：`Error e` 表示**可恢复、要进签名**的失败；到不了的分支是程序 bug，两者不该共用一条 effect 行。能用类型消灭分支时优先改类型（比如让函数吃 `Digit a` 而不是 `[a]`），确实消灭不了才用 `impossible`。

**字段解析是类型驱动的（2026-10-31 起）。** 字段表为 `Map Text [FieldInfo]`（一个字段名可属于多个构造子），`DEnv` 另存 `denvFields`（data→字段→(构造子,下标)）。字段访问 `r.f` 与更新 `r{f=v}` 不再在解析期脱糖：parser 保留 marker，类型检查器拿到 scrutinee 的具体 `TCon d _` 后才选出构造子与下标、现场构造投影/更新 `Match`。因此**跨 data 的同名字段现在被允许**：`Person { name }` 与 `Cat { name }` 可以共存，`p.name` 按 `p` 的类型解析。（同一 data 内字段名仍须唯一。）记录构造 `C { f = v }` 与记录模式 `C { f = p }` 因写明了构造子名，仍在解析期消歧。

**字段多态。** `def getName r = r.name`（不加标注）对**任何**带 `name` 字段的 record 类型都成立，类型显示为记录行约束：

```text
def getName r = r.name;              -- Forall a0 a1. {name : a1 | a0} => a0 -> a1
def setname r x = r { name = x };    -- Forall a0 a1. {name := a1 | a0} => a0 -> a1 -> a0
getName (Person "Ann" 30);           -- "Ann"
getName (Cat "Tom");                 -- "Tom"（同一函数，不同 data、不同字段类型）
```

约束里 `{name : a1 | a0}` 读作「a0 有字段 name，类型 a1」，`{name := a1 | a0}` 读作「可把 a0 的 name 更新为 a1」。调用点记录类型具体化后自动解析；若具体类型没有该字段则报错（`` `name` is not a field of `B` ``）。

**收窄字段多态的两种方式：**
- **钉到单个类型**：用参数标注 `def getName (r :: Person) = r.name`，得单态 `Person -> String`，传 `Cat` 会报类型不匹配。
- **只允许某几个类型（白名单）**：用 ability + implicit 实例（§6），这是名义派发：

```text
ability HasName a = HasName { getName :: a -> String };
implicit def personName = HasName { getName = lambda p -> p.name } :: HasName Person;
implicit def catName    = HasName { getName = lambda c -> c.name } :: HasName Cat;
def nameOf {d :: HasName a} x = d.getName x;   -- 只有 Person、Cat 可用
nameOf (Dog "Rex");                            -- ✗ No implicit value of type HasName Dog
```

结构化字段访问（`r.name`＝任何带该字段的类型，开放）与 ability 白名单（只有写了实例的类型，受控）是两种取向，按需选用。当前**没有**完整 row polymorphism（匿名字段记录、记录扩展、`{ f : t | r }` 作为一等类型）。

字段属于某个构造器。多构造器 ADT 的一个字段可能不在所有构造器中存在；读取或更新不含该字段的构造器会产生运行期字段错误。因此“类型知道所属 ADT”不等于“访问在所有值上都成功”。

嵌套 `match` 的 `|` 可能被内层消费，必要时用括号隔开。当前没有 `end`、花括号 match block 或缩进块语法（`guard { … }` 用花括号分块，但它是条件表达式而非 match，见 §2）。

## 5. 运算符

```text
def (|>) x f = f x;
infixl 1 |>;
3 |> square;
(+) 1 2;
(+ 1) 2;
(1 +) 2;
```

支持自定义运算符、引用以及左右段。`infixl`、`infixr`、`infix` 指定结合性，优先级为 0–9 的单个数字。语法保留的 `=`、`->` 等不作为普通可定义运算符；内建运算符 fixity 不可随意重定义。

`==`、`!=` 仍是内建结构比较，不通过用户定义的 `Eq` 字典。`<`、`>`、`<=`、`>=` 的通用排序行为由 Prelude 的 `Ord` 字典定义。算术/除法/取模由 `Num`/`Fractional` 与 `div`/`mod` 承担（见上文数值段落）。

## 6. Ability、隐式参数与字典

基础版用 `ability` 声明可参与隐式传递的接口：

```text
ability Ord a = Ord { cmp' :: a -> a -> Ordering };
ability Show a = Show { show' :: a -> String };
ability Writer { emit :: String -> {Console} Unit };
```

前两条是当前 Prelude 定义形式，不需要在已加载 Prelude 的会话里重复声明。第三条省略 `= Writer`，构造器默认与能力同名。能力只能有一个 Record 构造器，或使用 `ability Proof = Proof;` 声明无字段标记；不支持多个构造器和位置载荷。字段可以是方法，也可以是普通配置值。方法不会自动导出为全局函数，仍通过字典字段访问。

**`derived`：自动生成访问器（2026-12-13 起，DN-036）。** 在能力声明末尾写 `derived`，会为每个**尾撇字段** `f'` 生成一个访问器 `def f { s :: A p… } = s.f';`，与手写版本同构（同样携带 `{s :: A p…}` 隐式约束、同样参与导出列表与裸名导入）：

```text
ability Something a = Something { ab' :: a -> a, raw :: a } derived;
-- 自动得到：def ab { s :: Something a } = s.ab';
-- `raw` 不带尾撇 → 不生成
```

不带 `derived` 时行为不变。生成物与手写 def 同名会报 `Duplicated definition`；非尾撇字段视为不公开（可继续用 `s.raw` 自己取值）。

隐式参数的类型必须是已声明能力的完整应用，例如 `Ord Int`、`Show a`；`implicit def` 的结果和隐式上下文也必须满足此规则。能力的类型别名可以使用，普通 `data` 包装能力不会自动获得资格。`Int`、普通数据类型、函数和裸类型变量不能作为隐式参数，未使用的源隐式参数也会被检查。普通 data 的隐式使用已在基础版采用时收紧；需要普通数据依赖时使用显式参数，或设计一个能力包装。

字典是一等值，可以由普通 `def` 保存、显式传给函数、从函数返回。`implicit def` 将字典或字典工厂注册到搜索空间。只构造一个普通字典值，不会自动注册。

普通数据仍使用 `data`，可以通过普通参数显式传递。Ability 复用现有 Record 构造、模式匹配与字段访问机制（字段访问现已类型驱动、跨 data 同名字段允许，见 §4）。同一存活作用域不能将已有类型从 `data` 改成 `ability`，或反向改变。

```text
def compareWith {o :: Ord a} x y = o.cmp' x y;
def reverseIntOrder = Ord { cmp' = lambda x y -> ordInt.cmp' y x } :: Ord Int;
compareWith 1 2;
compareWith @{o = reverseIntOrder} 1 2;
```

`@{o = expr}` 精确补入具名槽位，普通参数仍按函数应用传递。重复、未知、类型不匹配或同名多槽位无法唯一识别时会报错。具名接口当前需要可识别的调用头；不能假设任意高阶参数 `f` 都支持 `f @{o=...}`。

未使用的隐式参数可以被去除。被使用的具名约束会保留并向调用者传播，即使类型已经具体，也不会无条件提前选取默认字典。

```text
def renderPair x y = (show x, show y);
```

两次 `show` 分别实例化，因此 x、y 可以不同类型，对应约束自动外传。

2026-10-24：自动外传的需求在应用当前类型替换后，按能力类型合并，然后按首次出现顺序生成槽名。`Ord` 使用 `ord0`、`ord1`，`Show` 使用 `show0`、`show1`；编号与显示类型变量 a0/a1 无关。相同需求共享一个槽，不同类型不会为了合并而主动统一。显式声明的、实际使用的参数保留名字且互相独立，即使类型相同；自动名字跳过显式名字，避免冲突。模块限定能力取最后一段名称并将首字母小写，同名基础名共享去重命名空间。

```text
def g x y z w = (x < y, z < w);
-- {ord0 :: Ord a0, ord1 :: Ord a1} => ...
def h x y = (x < 1, y < 1);
-- {ord0 :: Ord Int} => ...
h @{ord0 = reverseIntOrder} 1 2;
```

名字在定义的方案中保存，调用时不随实际类型改变。自动名字只用于选择字典槽，不用于候选按名搜索。新包装定义（包括 `let alias = f`）重新推导接口，故不会自动继承 f 的显式参数名，传播来的同类型槽也会合并；需要保留独立选择时，在包装定义中显式声明并逐项连接。`:t f` 查询已有绑定本身时保留其原接口。调整定义内部需求顺序或数量可能改变自动名字，稳定公开 API 宜显式命名。

### 搜索规则

1. 源显式参数保留既有按名搜索：优先在原作用域帧中查找同名候选，同名存在但不匹配时不默默换成别的候选，找不到同名才走类型匹配。编译器生成的 ord0/show0 等公开槽名不参与按名搜索。
2. 从内层帧向外搜索。某层零匹配才继续；一匹配选定；多匹配报歧义。
3. 同层不采用“更具体优先”。父候选选定后才求解其上下文，不根据子目标能否成功给父候选排名或回溯选择。
4. 候选变量独立刷新并单向匹配。搜索不决定 wanted 的普通类型变量；仍不确定时约束外传或在实际调用处报错。
5. **无前提候选可以兑现含变量的目标**：候选自身没有上下文、且实例头唯一匹配时，`C [a]`、`Measured v (Node v a)` 这类含变量的目标当场解掉，不再作为 def 的约束外抛（DN-028）。有前提的候选、匹配不唯一（歧义）、以及同边界已有用户声明的同类型隐式参数，一律不动，照旧约束外传或在实际调用处报错；闭合目标仍走原有的按名搜索与歧义报错。
6. 子字典递归构造为普通 `App` 表达式。使用原 wanted 的作用域，保留调用位置。

批次声明时的内层帧与持久会话帧不同。加载/导入后的候选会合并到会话；不能假定新候选永久屏蔽旧默认值。

### 候选限制

上下文变量必须出现在结果 head 中；直接依赖自身结果 head 的候选拒绝。递归搜索检测具体目标的路径循环，并限制为 64 层，以阻止持续增长的目标挂死。

自动字典构造不得产生立即效果；可以保存带固定效果标签的函数字段。候选 head/context 中的开放效果变量或残余效果关系暂不支持。这不禁止普通高阶函数的效果多态。

### 带约束绑定的求值

当前 `closeBinding` 可将约束变为隐藏 lambda。例如：

```text
let u = putStrLn (show 1) in 2;
```

这里 `show` 带具名字典约束，`u` 可能成为字典函数；未使用 `u` 就不执行其输出。这是目前从源码能够解释的行为，本轮未执行此示例。它不同于没有隐式约束的普通严格 let，也是未来顺序块必须明确处理的边界。

## 7. 效果

```text
effect Audit;
def mark x = x :: Int;
(lambda x -> x) :: Int -> {Audit} Int;

def greet s = putStrLn s;
-- String -> {Console} Unit

(lambda s -> putStrLn s) :: String -> {Console} Unit;
```

基础版通过 `effect Name;` 声明固定静态效果标签。`Console` 内建可用，显式写 `effect Console;` 也允许。同批重复声明会报错，跨批再次声明同一标签允许。类型与效果使用不同命名空间，效果声明不生成值、构造器、操作或字典。上面的纯函数可满足 `{Audit}` 上界，但声明 Audit 本身不产生任何实际操作。

注解中的效果名必须已声明；函数箭头、Record/能力字段及未使用的类型别名中的效果名都会检查。导入模块的标签使用**规范模块名**（如 `{Data.X.Audit}`），与调用者的别名无关；`Console` 保持全局内建身份。

箭头上的集合描述调用可能产生的潜在效果；表达式另有立即效果。取出函数或构造闭包不自动执行其 body；调用会将函数潜在效果和求值实参的立即效果传播出去。分支/模式分支采用保守合并，即使运行时某个分支未执行，其效果仍可能出现在静态集合中。

未写效果标签的箭头表示纯上界，例如 `String -> Unit` 不接受需要 Console 的函数。纯函数可以满足允许额外固定标签的上界。普通函数参数/返回值位置有相应方向检查，不能把效果包含当成无条件对称相等。

`handle` 的写法有两个坑：效果类型实参表一路吃到 `in`，所以**没有参数的 effect 不写尾巴名**（`handle Err in expr with { return v -> …; die w res -> …; }`，带参数的才写 `handle Error e in …`，那里的 `e` 是类型实参）；每条臂固定两个绑定名（操作实参 + 续体），因此**实参为 0 的操作目前写不出臂**——`effect Tick { now :: Unit }` 无法被 `handle`（要让臂的绑定数跟着操作元数走才能修）。

在 `data Stream a = Stream { run :: Unit -> {Yield a} Unit };` 这样的定义里，运行输出流时允许 `Yield b`。若 `map` 在输出流的运行函数中调用 `f` 并执行 `yield (f x)`，可以推断出 `(a -> {Yield b} b) -> Stream a -> Stream b`。这里 `f` 的返回值为 `b`，它可以是纯函数，也可以在返回前额外发出 `b`。因此每个输入未必只产生一个输出。这个上界不允许未处理的 `Console`，构造输出流本身也不执行 `f`。

内部支持效果变量和高阶传播，例如 map 的回调效果可以传播到 map 的执行箭头。用户当前能在注解中写固定的大写标签集合；没有显式效果变量绑定/forall 语法。完整的开放集合约束求解能力仍有限，不把 R4 说成任意效果类型系统。

`putStr`、`putStrLn` 引入 Console，求值器记录输出事件，再由 Main 重放。`:t` 不执行这些操作；错误之前已经产生的事件可以保留。空效果集合只表示没有被追踪的效果，不保证终止、不保证不会除零或发生运行期错误。

效果标签没有自动对应的字典值。基础版必须先声明 `effect FileIO;` 才能写 `{FileIO}`，但这仍不会创建文件操作或 handler。主版本已采用此声明检查。

能力与效果分别描述隐式依赖和调用上界。例如 Writer 的 emit 方法可以携带 Console；调用该字段会传播 Console，构造 Writer 或取出字段本身不执行方法。纯 mock 可以满足带 Console 上界的方法类型，通过该接口调用仍保守保留 Console。自动搜索得到的字典必须纯构造，不能借此隐藏立即副作用。

主版本已支持 `{State s}` 等参数化效果与深层 handler（见第 10 节，commit `2df939b`）：操作是普通函数调用，没有 `perform` 关键字；用户仍不能书写显式效果变量语法（`{e0 \\ State}` 只是内部残余效果记法）。语言级可恢复异常与可变状态操作不是内建，而由用户用 `effect`+`handler` 自行定义（如 `Error`/`State`）。内部高阶效果传播仍保留。

## 8. Prelude 与 Tuple

当前工作区的入口为 `show`，`Show` 字段名为 `show'`；`showInt` 已是 `Show Int` 字典，整数格式化函数为 `_showInt`。不要继续将旧文档中的 `showInt n` 当作当前接口。

当前还存在 Ord/Show 的列表、Maybe、Either 等实例，以及二元组 Show 实例。`showStr` 使用 `id`，字符串展示目前不会自动添加引号或转义；“展示字符串必须可重新解析”不是现有保证。

元组按固定元数区分类型，二元 `(a,b)` 与三元 `(a,b,c)` 不同。普通 HM 实例不能一次覆盖所有元数；二元嵌套 `(a,(b,c))` 可以递归组合二元实例，但不等同于三元元组。实例是否存在以当前 Prelude 为准。

Prelude 正在演进；其未提交改动属于用户。本轮文档维护不改写 Prelude。

## 9. 导入、模块与诊断

### 9.1 模块头与语法

模块文件（`.itr`）开头可写一行模块头，声明模块名与可选导出列表（导出列表可跨行）：

```text
module Data.Map (
    Map,
    empty,
    insert,
    (<>)
);
```

- 模块名是**点分大写名**（`Data.Map`）。点分名映射到目录：`Data.Map` ⇔ `<搜索目录>/Data/Map.itr`。
- 导出列表可省；省略时按 §9.3 的默认规则导出全部。空列表 `module M ();` 表示什么都不导出。
- 条目可以是值、类型（连带其构造子）、effect（连带其操作）、类型别名或算子（写作 `(op)`）。
- 一个文件最多一个模块头；不带模块头的文件仍可被**路径导入**，但不能被名字导入。

导入有两条路径：

```text
import Data.Map;                      -- 名字导入，限定名默认取最后一段：Map.empty
import Data.Map as M;                 -- 名字导入 + 显式别名
import "lib/foo.itr" as F;            -- 路径导入（兼容旧写法，别名必填）
import Data.Map (empty, insert);          -- 选择性导入
import Data.Map (Map, empty) unqualified; -- 选择性导入 + 裸名
import Data.Map hiding (empty);           -- 隐藏若干导出
```

分号可省略。路径可以加引号，也可以不加（不加时不能含空白和 `;`）。别名必须大写起始且只含字母数字/`_`/`'`；`Prelude` 与内建类型名（`Int`、`Bool`、`String`、`Float` 等）不能作别名。`unqualified` 只能与正选择列表同用（`hiding … unqualified` 与无列表的 `unqualified` 都是解析错误）。

默认别名取模块名最后一段。两个导入的最后一段相同时（如 `Data.Abilities` 与 `Data.Graph.Abilities`）：**后出现的导入只要带 `unqualified` 就允许**——它不占用别名做限定引用，裸名选择照常注入；限定引用始终归第一个导入。后出现的同别名导入若不带 `unqualified` 仍报错，并提示加 `as <Alias>` 区分。

相对**路径导入**按当前文件所在目录解析，支持 `/`、`\`、`..` 和绝对路径；反斜杠统一按 `/` 处理。**名字导入**在搜索路径 `[".", "utils"]`（相对进程工作目录）里找 `<段/路径>.itr`，并校验文件头声明的模块名与请求一致；找不到、无模块头或名字不符都报错。模块身份是**规范化绝对路径**：`x`、`./x`、`a/../x` 指向同一模块；Windows 下比较时忽略大小写。相同路径不能再用另一个别名导入（先 `:unimport`）。

### 9.2 隔离编译

模块的编译环境 = Prelude/builtins + **该文件自己 import 的模块导出**，不继承调用者会话：REPL 里的定义、调用者导入的其它模块都不可见。因此同一模块的行为与谁导入它、以什么顺序导入无关。模块定义与调用者处于不同批次，模块失败不会把半成品写进会话。

### 9.3 导出与可见性

导入只并入该模块的导出：

- 本文件顶层 `def`、`implicit def`（作为隐式候选）；
- 本文件的类型、构造器、能力、效果及其操作、类型别名、字段、算子；
- **导出签名可达的依赖类型/构造器/效果**也会一并透传（否则调用者能写出 `A.Col` 却无法构造 `A.Red` 或写 `{A.Audit}`）。

依赖的**普通值默认不导出**。`import P` 之后，P 内部 `import "leaf" as L` 的 `L.f` 不可见，需要自己显式导入 leaf。依赖的隐式候选也不随导入传递；需要时可直接导入定义它的模块，或由中间模块显式重导出。

模块头的**导出列表**在默认集合上再裁剪：列出的值/算子保留；列出的类型保留并连带其构造子；列出的 effect 保留并连带其操作；未列出的**本模块自己声明的**名字不进入会话。裁剪只影响导出集合，模块内部照常可见；导出签名里可达的**依赖模块**类型仍会透传（否则调用者无法命名 `T.Table` 这类出现在签名里的类型）。

**选择性与 hiding** 在导入侧再收窄一次：`import M (a, b)` 只让 `M.a`、`M.b` 进入会话；`import M hiding (a)` 排除 `M.a`，其余照常。隐式候选默认随模块自动导入，可用 `hiding (名字)` 排除。选择/hiding 里写了模块没导出的名字会报 `module \`M\` does not export \`x\``。

**裸名（unqualified）** 让正选择列表里的名字额外以不带前缀的形式可用：值、构造子、类型与类型别名都支持（`import Data.Map (Map, empty) unqualified` 之后可以直接写 `empty`、`x :: Map k v`、模式 `Node l r`）。实现上类型/构造子引用会在类型检查前改写回规范名，所以类型身份仍是 `Data.Map.Map`，不会因裸名分裂。裸名与**本文件自己的同名定义**或**另一个导入的裸名**冲突时都报 `duplicate definition`。effect 与算子暂不支持裸名（操作名在模块内已被限定，裸名无解析路径）。

算子仍是全局名字，不随模块限定：两个模块定义同名算子会报冲突。字段名不再全局唯一：跨模块的同名字段允许共存，字段访问/更新按 scrutinee 的具体（带规范模块名的）data 类型解析，故无歧义（2026-10-31 起）。

别名规则：别名只是**源码层**的访问前缀；模块自己的值/类型/构造子/effect 在会话里一律以**规范名**（模块头声明的名字，如 `Data.Table`）存储。批处理前 `T.foo` 会被解析成 `Data.Table.foo`，因此模块内部的依赖别名（库源码里的 `import Data.Table as T`）不会泄漏给调用者，调用者用什么别名导入都得到同一类型身份。一个模块仍只允许一个用户别名；一个别名只指向一个模块。重复导入同一别名+同一文件会先卸载再加载（等同对单个模块做 `:reload`）。`:unimport M` 会连同该导入带进来的裸名一起撤回。`show`/错误信息/`:t` 里显示的是规范名。

#### 显式重导出（R1/R2）

聚合模块可以在导出列表里混用本地名字、按名重导出和整模块重导出。例如，下面的入口把流操作和 List 实例放在一起，假设本地已有这两个模块。

```itr
module Stream (
    module S,
    L.iterableList
)
import Effect.Stream as S;
import Container.Stream.List as L;
```

把入口保存为 `Stream.itr`，同目录的调用方只需导入一次。

```itr
import "Stream.itr" as S;
S.fromYield (S.each [1,2,3]);
```

- **R1 按名转发**。`L.iterableList` 只转发该公开实例。转发 `A.Tree` 或 `A.Yield` 时连带此次导入可见的构造器或操作。算子在导出列表中写作 `A.(+++)`，表达式仍使用全局算子 `+++`。
- **R2 整模块转发**。`module S` 转发本文件中以 `S` 导入的公开名字，包括其中的隐式实例。若只需部分接口，可用 `import M as S (foo, bar);` 或 `import M as S hiding (internal);` 限定范围。正选择列表外自动参与本地搜索的隐式候选不会随之转发。
- **名字与身份**。调用者使用入口的别名，如 `S.each`，定义仍属于 `Effect.Stream`。同一声明经多条路径到达时只保留一份，卸载一条路径后其余路径仍可用。不同声明占用同一导出名时会报错，可在入口按名选择或用 `hiding` 排除冲突。
- **边界**。两种写法都要求直接导入对应别名。私有名、被排除的名字和仅因签名可达而保留的依赖不能借此转发。`:reload` 保留选择列表、`hiding` 与裸名设置。

Haskell API 的 `moduleHeaderOf` 和 `moduleHeaderSpan` 现在使用 `[ExportItem]` 表示导出列表，分别用 `ExportLocal`、`ExportFrom` 和 `ExportModule` 区分三种条目。

### 9.4 失败与诊断

导入环报 `cyclic import: a -> b -> a`。缺文件、解析失败或类型检查失败时整次导入失败：REPL 保持会话原状；`:load` 与文件模式停止后续语句，文件模式退出码非 0。错误信息带文件路径与行号（`path:line:col`），模块内部的错误指向模块文件。未导入别名的 `X.f` 目前报 `X.f is an unbound variable`，尚无 “did you mean” 建议。

### 9.5 `:load` 与 import 的区别

`import` 是模块模式：隔离编译、只合并导出。`:load path` 是脚本模式：文件内容按顺序并入当前会话（不隔离），文件里的 `import` 仍按模块隔离编译后合并导出。`:load` 不会清理旧定义；重复加载含 `data` 的文件会报 `Duplicate data declaration`，需要重载时用 `:reload`（针对导入）或新会话。

### 9.6 当前缺口

尚不支持重导出时改名或抽象类型（导出类型必然连带构造子）；算子不能限定（`M.***` 未支持）；effect/算子不能裸名导入；一个模块仍只允许一个用户别名（换名要先 `:unimport`）；无模块头的文件（只能路径导入）规范名回退为别名，因此同一文件在不同别名下仍是不同身份；选择性只裁剪普通值（含构造子值），隐式候选默认随模块导入、可用 hiding 排除；类型/构造子/效果/别名仍按模块导出集合可见（都带规范名前缀，不会撞名）；`:load` 不具备事务性清理。

已有源码位置、定义/调用说明、隐式缺候选/歧义、效果不匹配与求值错误。类型检查器有局部恢复机制，但当前 Main 遇到一个坏定义时可能拒绝整批提交；“能够继续检查”不等于“其余定义一定成功提交”。

当前没有 pattern guard、完整 row polymorphism（匿名字段记录、记录扩展、`{ f : t | r }` 作为一等类型）、任意位置的 higher-rank 类型或 GAT。**模式函数方程（模式参数 + 同名多方程合并）已支持**（脱糖成 `match`，见 §2）。**`guard { … }` 多分支条件已支持**（脱糖成嵌套 `if`，见 §2）。**同名字段与字段多态（投影/更新）已支持**（见 §4），但那是类型驱动的结构化字段访问，不是完整 row polymorphism；受控白名单用 ability 实例表达。Ability、固定 effect、参数化 effect、深层 handler 与 do 均已进入主源码（见第 10 节）；do 的支持范围与限制见 §10。

源码对应入口：[Parser](../src/Interp/Parser.hs)、[TypeCheck](../src/Interp/TypeCheck.hs)、[Eval](../src/Interp/Eval.hs)、[Types](../src/Interp/Types.hs)、[Main](../app/Main.hs)、[Prelude](../utils/prelude.itr)。历史测试证据见 [归档](../TODO/archive/README.md)，当前验收工作见 [路线](../TODO/32-当前路线与验收.md)。

## 10. 参数化 Effect、handler 与 do

本节特性已进入主源码（commit `2df939b effects and handlers`），`cabal run interp` 直接支持。2026-10-30 在 HEAD `9e56a12` 的 exe 上实测：下面的 `handle Error ...` 得 `Left "bad"`，`handle State ...` 得 `(11, 11)`，`do { x = 1 + 1; x * 2 }` 得 `4`，`readFileRaw`/`writeFileRaw` 类型与本文一致。原理、完整代码与验证记录见 [36](../TODO/36-参数化Effect与深层Handler完整代码.md)。

**同名 effect 的多实例（2026-11-29，DN-025）**：效应行按 (effect 名, 参数) 记实例，不再按名字强行合并。一个函数可以同时 raise 两种载荷，行里就是两条：

```text
effect Error e { raise :: e -> a };
data E1 = E1 Int;
data E2 = E2 String;
def two x = match x with 0 -> raise (E1 1) | _ -> raise (E2 "s");
-- two : Int -> {Error E1, Error E2} a
```

通用 handler 只摘掉它能匹配的那一条实例，其余留在残差行里：`half x = handle Error e in (two x) Unit with { return v -> Right v; raise err resume -> Left err };` 得到 `half : Int -> {Error E2} Either E1 a`；两层 handler 则 `Either E2 (Either E1 a)`。能统一的载荷仍旧并成一条（`raise (E1 1)` 与 `raise (E1 2)` 仍是一行 `{Error E1}`），所以现有程序的类型显示不变。`handle Error (Errs e) in …` 可显式指认实例；裸名 `handle Error …` 在跨模块处也能解析到限定的 `Module.Error` 及其操作名（以前导入后 `denvOperations` 被按操作名过滤掉，消费方根本写不出 `handle`）。

```text
effect State s { get :: Unit -> s, set :: s -> Unit };
effect Error e { raise :: e -> a };

handle Error String in do { raise "bad"; 99 } with {
    return x -> Right x;
    raise err resume -> Left err;
};
-- Left "bad"；99 不执行。

(handle State Int in do { x=get Unit; set (x+1); get Unit } with {
    return x -> lambda state -> (x,state);
    get u resume -> lambda state -> resume state state;
    set value resume -> lambda state -> resume Unit value;
}) 10;
-- (11,11)
```

声明操作的所属效果自动加入第一条调用箭头；`get` 的类型为 `Unit -> {State s} s`。操作是可传递的普通函数值，但调用发出请求。操作接收一个显式参数，多参数可用 Tuple；复杂效果类型参数加括号，例如 `{State (Int,String)}`。没有隐式操作参数或显式 forall 语法；操作声明自身的额外类型变量按每次调用实例化，在 handler 分支中按刚性变量检查。

Handler 显式指定目标效果及类型参数，并且必须有 return 分支、完整且不重复的操作分支。`resume` 是该分支绑定的普通局部名字，不是关键字；可以不用，但同一恢复值最多调用一次。深层恢复会重新进入同一个 handler，操作分支和 return 分支的代码则在它之外执行，因此可以向外层转发。最近的同名 handler 优先，没有具名 effect 实例；一个未处理效果行中的同名参数必须统一。

静态结果消除被处理计算的目标效果，保留其他效果、return/操作分支产生的效果，以及恢复后返回函数的潜在效果。类型显示中的 `{e0 \\ State}` 是内部残余效果记法，用户不能把它当作已经支持的源类型语法。

`do { x=f a; g x; h x }` 从左到右执行全部语句，返回最后表达式；未使用的绑定也初始化。支持遮蔽、嵌套和末尾分号；不支持空块、以绑定结尾或模式绑定。绑定名只在后续语句可见；纯 lambda 保持多态，执行效果的值初始化采用保守泛化限制。普通 let 仍保留既有字典延迟行为，不能把两者混同。例外：do 绑定写成自引用 lambda（`go = lambda … go …;`）时按 `let go = lambda … in` 同款递归打结（2026-12-14，DN-045）；其余 do 绑定仍是非递归顺序语义。

State/Error 的处理器由用户代码实现，示例与通用 `runState`、`runError`、显式回滚 `attempt` 都在 36 配套程序中。Error 本身不保证状态回滚，嵌套处理顺序决定返回状态是否被保留。

主版本的宿主接口包括（FileIO 操作在 2026-11-13 由 `readFile`/`writeFile` 改名为 `readFileRaw`/`writeFileRaw`，作为底层原语；用户可在 Prelude 里用同名 `readFile`/`writeFile` 包成 raising 版本）：

```text
putStr       : String -> {Console} Unit
putStrLn     : String -> {Console} Unit
readFileRaw  : String -> {FileIO} Either String String
writeFileRaw : (String,String) -> {FileIO} Either String Unit
```

Console 继续记录输出事件并按既有批次规则重放。FileIO 默认进行 UTF-8 文本整文件读写，路径相对解释器进程工作目录，失败返回 Left；调用发生时执行文件操作。用户 handler 可以拦截两者做 mock，宿主接口不允许被 effect 声明改写。需要把文件错误转换成 Error 时，用户显式匹配 Either 并调用 raise。

本次仍未加入多次恢复、异步、具名效果实例或资源区域类型。一次性检查由运行时令牌执行；会话保存使用记录，尚未设计令牌回收。更多原理、完整补丁、限制及复现命令见 36。
