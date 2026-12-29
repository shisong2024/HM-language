# Interp Language — VS Code 扩展

给 `interp` 语言的编辑器支持：**语法高亮（TextMate）** + **关键字/内建类型补全** + **snippets** + **括号/注释/缩进配置** + **悬停显示表达式/模式变量类型** + **错误波浪线（含保存与编辑后重查）**。

高亮是纯词法层；**类型悬停/诊断**由新增的 `interp --check-types <file>` 提供——它只做解析 + 导入 + 类型检查、**不求值**，输出一行 JSON（每个带 span 的表达式类型 + 带 span 的错误）。

## 目录

```
vscode-interp/
├─ package.json                     扩展清单（语言/语法/snippets 贡献点 + main）
├─ language-configuration.json      括号、`--` 注释、自动闭合、缩进、词选择
├─ extension.js                     关键字/内建类型补全（纯 JS，无需编译）
├─ syntaxes/interp.tmLanguage.json  TextMate 语法（着色规则；含 `module` 头、跨行 import 与 `hiding`/`unqualified`）
├─ snippets/interp.code-snippets    def/data/module/import/match/guard/do/handle/effect/... 片段
├─ examples/demo.itr                覆盖各语法的展示样例
└─ .vscode/launch.json              F5 调试配置（零依赖，直接跑）
```

## 运行（推荐：F5 开发宿主）

1. 用 VS Code 打开**本文件夹** `editor/vscode-interp/`。
2. 按 **F5**（或运行面板选 “Run Interp Extension”）。会弹出一个 **Extension Development Host** 窗口，并自动打开 `examples/`。
3. 在里面打开 `demo.itr`，即可看到高亮；输入 `def`/`guard`/`match` 等触发补全与 snippets。

> 纯 JS、无 `npm install`、无编译步骤，F5 直接可用。

## 安装与更新

### 一键脚本（推荐）

```bash
bash editor/vscode-interp/update.sh
```

走 **VS Code 官方安装器**：先用 `npx @vscode/vsce` 打包 `.vsix`，再 `code --install-extension --force`。这样 VS Code 会把扩展**登记进 `extensions.json`** 并清除 `.obsolete`（手动把目录拷进 `extensions/` 在新版 VS Code **不会**被登记，表现为“列表里没有、`.itr` 变 Plain Text”）。

- **前置**：Node（`npx`）与 `code` 在 PATH 上。
- **更新流程**：改完源码 → 重跑 `update.sh` → Reload Window（改了 `package.json` 贡献点则完全重启）。

### 自动（可选）：目录 junction

不想每次跑 `update.sh`，可让扩展目录**直接指向源码**（PowerShell，先删掉拷贝安装的目录）：

```powershell
Remove-Item -Recurse -Force "$env:USERPROFILE\.vscode\extensions\local.interp-lang-0.2.4"
New-Item -ItemType Junction `
  -Path   "$env:USERPROFILE\.vscode\extensions\local.interp-lang-0.2.4" `
  -Target "E:\_love\interepter\editor\vscode-interp"
```

之后改完源码 Reload 即可；`package.json` 贡献点变更仍建议完全重启。

> ⚠️ **实测（VS Code 1.146）不推荐 junction**：VS Code **不会加载** extensions 目录里的 junction——扩展不出现在列表、`.itr` 变 Plain Text，还会把目录名写进 `~/.vscode/extensions/.obsolete`（下次启动甚至删掉目录）。遇到就用 `bash update.sh`（现在走官方安装器）重装，再完全重启 VS Code。**默认请用 `update.sh`，不要用 junction。**

### 打包 .vsix（可选，需要 Node）

```bash
cd editor/vscode-interp
npx --yes @vscode/vsce package        # 生成 interp-lang-0.2.4.vsix
code --install-extension interp-lang-0.2.4.vsix
```

> VSIX 覆盖安装前，记得把 `package.json` 的 `version` 加一，否则同版本可能被跳过。

## 文件后缀 & 让它作用于现有 `.txt`

扩展默认注册后缀 **`.itr`**。你现有程序都是 `.txt`，两种办法二选一：

1. 把要上色的程序存成 `.itr`（最干净，不影响其它 `.txt`）。
2. 在你自己的 **用户/工作区 settings.json**（`E:/_love/.vscode/settings.json`，在本扩展沙盒之外，需你手动加）里做关联，例如：
   ```json
   { "files.associations": { "**/interepter/**/*.txt": "interp" } }
   ```
   注意：这会把匹配到的 `.txt`（含 `*.expected.txt` 之类）都当 interp 上色；按需收紧 glob。

## 覆盖了什么

- **注释** `--`（行注释，无块注释）
- **字符串** `"..."` 及转义 `\n \t \r \\ \" \uXXXX`
- **关键字**：控制类 `let in if then else match with guard do handle return lambda impossible`；声明类 `def data type ability effect implicit infix infixl infixr import as`
- **常量**：`true false`、整数
- **内建类型**：`Int Bool String`
- **运算符**：`:: -> |>` 单独着色；其余符号 `+-*/^=<>!%&~?|$:` 统一为运算符
- **名字**：大写开头 → 类型/构造子；`def` 后名字 → 函数名；`.field` → 成员；其余小写 → 变量
- **标点**：`; , { } ( ) [ ]`
- **补全**：关键字 + 内建类型（`extension.js`）；结构片段（snippets）
- **编辑器行为**：`--` 行注释切换、括号自动闭合/配对、`{` 后回车自动缩进

## 类型悬停 & 诊断

- `interp.typeDisplay` 默认 `compact`。选 `full` 可以看量词和自动生成的槽名，选 `debug` 可以看检查器的原始类型。定义处和使用处的类型分开展示。
- 悬停在 `show [Just 1]` 的 `show` 上，可查看 `showList`、`showMaybe`、`showInt` 的依赖关系。显式参数的选择显示在对应的 `@{...}` 参数上。仍待泛化的参数只显示约束。
- `interp.checkDelay` 默认 450 毫秒，设为 0 可关闭输入后的自动检查。打开、保存与悬停仍可触发检查。不同项目使用各自的检查进程，旧版本的结果会被丢弃。
- Problems 面板显示诊断代码。检查器不可用时显示 E0901，建议核对 `interp.executable` 和源文件目录的写权限。
- 配套 REPL 提供 `:kind List`、`:type-full show`、`:info show`、`:instances Show`、`:resolve Show [Maybe Int]` 和 `:explain show [Just 1]`。最后两条只查询，不执行用户表达式。


- 把鼠标停在任意表达式（变量、字面量、函数应用、`r.name`…）上，显示它在**该处**的类型；取包含光标的**最内层** span。
- 在 `data T a = T a;` 中，第一个 `T` 显示 kind `Type -> Type`，第二个显示构造器类型 `a -> T a`。检查器通过 JSON 的 `kinds` 数组提供类型声明和引用的范围及 kind。在 `Ord (List a)` 上悬停 `List` 会显示 `Type -> Type`。同样支持自定义类型、类型别名、ability 和带模块前缀的引用。模块路径不会触发同名构造器的悬停。
- 签名检查缺少更细的错误位置时，红线标在出错的 `def` 或 `implicit def` 名字上。
- `--` 注释里的词**不弹** hover（注释里提到函数名也不会误触）。
- 打开/保存文件时会跑一次检查，把带 span 的类型与错误缓存下来；**hover 读缓存**，不会每次悬停都起进程。
- 检查走**常驻进程** `interp --check-server`（stdin 每行一个路径、每个请求回一行 JSON）：进程内复用 prelude 与已检查模块（按文件 mtime 失效），保存后的温启动只重查目标文件——UDGraph 这类重依赖文件从 ~11s 降到 ~3s，普通脚本几十到几百 ms。进程异常退出/超时会自动回退单次 `--check-types`。
- **未保存的编辑也会反映**：扩展把脏缓冲区写到同目录临时文件再检查（import 解析不受影响），hover 用的就是这份临时内容；波浪线在最新检查完成时刷新。
- 出错时显示红色波浪线（来自同一份 JSON 的 `diagnostics`）。**语法错误、程序级类型错误、导入失败**也会以诊断形式出现（带位置）；其中**导入失败不再让整文件失去类型**——失败的 import 报诊断，其余代码照常检查、仍可 hover。

### 可执行文件路径

扩展按以下顺序找 `interp`：
1. 设置 `interp.executable`（若填了）；
2. 问 `cabal list-bin exe:interp`（`optimization: 2` 的产物在 `.../x/interp/opt/build/...`）；cabal 不可用时扫 `dist-newstyle/build/.../x/interp/{opt/,}build/interp/interp.exe` 取 mtime 更新者（项目根＝从被检查文件向上找到含 `utils/prelude.itr` 的目录）；
3. 退回 PATH 上的 `interp`。

注意：如果设置里 `interp.executable` 指向了旧的 `.../x/interp/build/interp/interp.exe`，会拿到 `optimization: 2` 之前的过期二进制（新编译器的修复看不到）——请清空该设置让它自动发现，或改成 `opt` 路径 / `cabal list-bin` 的输出。

只要文件在 `interepter/` 树下且已 `cabal build`，F5 开发宿主里 hover 应可直接工作（根 = `E:/_love/interepter`）。换机器/路径时，在设置里把 `interp.executable` 填成 exe 绝对路径即可。

先拿 `examples/hover-demo.itr` 试：悬停到 `add`、`area`、`Person`、`"Ann"`、`1 + 1` 上；`match` 臂里的模式绑定变量（如 `(Person n a)` 的 `n`/`a`）同样可 hover。

## 已知边界

- 纯词法着色，可能有少量误判（例如把某处大写名当类型、把符号串当运算符）；这是 TextMate 的固有精度，够用即可。
- Oniguruma 正则与 JS 正则略有差异；本语法只用两者通用的子集。
- 悬停/波浪线基于 `--check-types`；未保存编辑会被写入临时副本一起检查。尚无定义跳转与语义补全。导入模块读取磁盘版本。
- hover 覆盖：**表达式**（变量/字面量/应用/`r.name`…）、**`def` 名**、**模式里的绑定变量**（`(Person n a)` 的 `n`/`a`）与**构造子名**（走符号表）。

改完 `syntaxes/*.json` 后，在开发宿主里执行命令 **“Developer: Reload Window”** 即可刷新，无需重启 F5。
