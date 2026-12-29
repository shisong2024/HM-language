#!/usr/bin/env bash
#
# interp 金标回归测试。
#
# 特点：不需要 hspec，直接跑已构建的 exe —— 秒级、零依赖。
#       exe 优先用 `cabal list-bin` 定位（-O2 产物在 opt/ 子目录），
#       没有 cabal 时退化为扫 dist-newstyle 里最新的 interp.exe。
#       细粒度断言在 test/Spec.hs（用 test/run-spec.sh 跑），两者互补：
#        run-spec.sh    测库 API 的语义（优先级、泛化、Span、渲染器）
#        run-golden.sh  测**端到端 stdout**，覆盖 Main.hs 的接线与格式
#
# 用法：
#     test/run-golden.sh
#     test/run-golden.sh --regen          # 用当前 exe 重新生成三个金标文件
#     INTERP=/path/to/interp.exe test/run-golden.sh
#
# 退出码：0 = 基线全绿；1 = 基线有回归；2 = 找不到 exe。
#
# 三个语料：
#   test.txt                      正确行为基线，必须一直通过
#   test/parse-errors.txt         刻意写坏的行。方案甲（整文件解析）下解析错误是
#                                 整文件级的，所以这类语料一个文件只能放一条 ——
#                                 看到第一条错误就停了。
#   test/known-bugs.txt           已知缺陷，金标记的是"当前错误输出"。
#                                 所以它一旦"失败"，说明有 bug 被修好了 —— 那是好消息，
#                                 此时应更新 test/known-bugs.current.txt。
#
# 注意：Windows 上 exe 输出是 CRLF，这里统一过滤 \r 后比较，
#      所以金标文件存的是 LF，换到 Linux 构建也能用。

set -uo pipefail

cd "$(dirname "$0")/.." || exit 2

# Pin both Prelude and named imports, including WSL -> Windows launches.
export INTERP_STDLIB=test/fixtures/stdlib
export WSLENV="INTERP_STDLIB${WSLENV:+:$WSLENV}"

EXE="${INTERP:-}"
if [ -z "$EXE" ]; then
    # optimization: 2 时 cabal 的产物在 .../x/interp/opt/build/...，
    # 让 cabal 自己报路径，避免拿错（或拿到旧的）二进制。
    EXE=$(cabal list-bin exe:interp 2>/dev/null || true)
fi
if [ -z "$EXE" ] || [ ! -x "$EXE" ]; then
    EXE=$(ls -1t dist-newstyle/build/*/ghc-*/interp-*/x/interp/*/build/interp/interp.exe 2>/dev/null | head -1)
fi

if [ -z "$EXE" ] || [ ! -x "$EXE" ]; then
    echo "找不到解释器：dist-newstyle 下没有 interp.exe" >&2
    echo "先跑 cabal build，或用 INTERP=/path/to/interp.exe 指定。" >&2
    exit 2
fi

# 规范化：去掉 CR，保证跨平台可比。
# 注意 `|| true` 是必须的：脚本开了 pipefail，而 runFile 在解析错误时会
# exitWith (ExitFailure 1) —— 那正是我们要的行为，不该让它把
# "stdout 逐字节相同"误判成回归。这里只关心 stdout。
#
# timeout 是兜底：解释器一旦死循环，每个语料都会挂住 30 秒。
actual () { { timeout 30 "$EXE" "$1" < /dev/null 2>&1 || true; } | tr -d '\r'; }

# --check-types 的 JSON 输出：过滤掉庞大的 symbols（随 prelude 变化），
# 只保留 types / defs / diagnostics，做稳定金标。需要 node。
check_types_json () {
    "$EXE" --check-types "$1" 2>/dev/null | node -e '
let s = "";
process.stdin.on("data", d => s += d).on("end", () => {
  const lines = s.split(/\r?\n/).map(l => l.trim()).filter(l => l.startsWith("{"));
  if (!lines.length) { console.log("<no json>"); return; }
  const j = JSON.parse(lines[lines.length - 1]);
  console.log(JSON.stringify({ types: j.types || [], defs: j.defs || [], diagnostics: j.diagnostics || [] }, null, 2));
});'
}

# 第一条诊断的「位置 + 单行消息」：用于锁定红色波浪线落在哪一行。
diag_first () {
    "$EXE" --check-types "$1" 2>/dev/null | node -e '
let s = "";
process.stdin.on("data", d => s += d).on("end", () => {
  const lines = s.split(/\r?\n/).map(l => l.trim()).filter(l => l.startsWith("{"));
  if (!lines.length) { console.log("<no json>"); return; }
  const j = JSON.parse(lines[lines.length - 1]);
  const d = (j.diagnostics || [])[0] || {};
  const msg = String(d.msg || "").trim().split(/\r?\n/).join(" ");
  console.log(`${d.sl}:${d.sc}-${d.el}:${d.ec} ${msg}`);
});'
}

# ---------------------------------------------------------------------------
# 体检：先确认解释器不会在 REPL 里死循环
#
# 判据：喂一行 1+1，15 秒内应当正常跑完（读到 EOF 会自己打 Bye. 退出）。
# 拿不到 124 以外的退出码就当健康。
# ---------------------------------------------------------------------------

printf '1+1;\n' | timeout 15 "$EXE" >/dev/null 2>&1
if [ $? -eq 124 ]; then
    echo "★ 解释器在 REPL 里死循环了（喂 1+1 之后 15 秒不返回）。" >&2
    echo "  已知原因：src/Interp/Parser.hs 的" >&2
    echo "      sc = skipMany (void hspace <|> void eol)" >&2
    echo "  hspace 是 takeWhileP，匹配 0 个字符也算成功 —— skipMany 于是永不终止。" >&2
    echo "  修法：import hspace1，写成 skipMany (hspace1 <|> void eol)。" >&2
    echo "  详见 TODO/07-REPL会话.md 与本次测试报告。" >&2
    exit 2
fi

# ---------------------------------------------------------------------------
# 体检 2：非尾失控递归必须被深度守卫拦住
#
# 判据：喂一句**非尾**自递归定义 + 一句调用，15 秒内应当打印 "Recursion Limited"。
#
# 为什么用非尾（`1 + f n`）：尾调用自 P0 起走 `Call` 蹦床，是常数空间的
# 循环迭代（和多数语言一致，纯尾死循环只能 Ctrl-C）；计深的是非尾调用链。
# 不接守卫时非尾失控是**内存炸弹**：待续 continuation 以 ~250 MB/s 增长
# （6 秒 1.5 GB、14 秒 3.3 GB），会把整台机器拖死，比体检 1 危险得多。
#
# 超时给到 15 秒：maxDepth = 100000，非尾链跑到上限约数秒；慢机器留足余量。
#
# 和体检 1 不同，这里**不 exit**：失控递归不影响金标语料本身（test.txt 里
# 没有自递归不终止的用例），所以报警之后继续把语料跑完，最后计入 fail。
#
# ⚠️ 本项只查「守卫够不够硬」，查不出「守卫是不是【过度】触发」——
#    后者表现为本项绿、而 test.txt 基线红（层数受限的合法递归被误伤）。
#    2026-09-23 的修法漏了成功路径的深度还原，正是这个方向，见 TODO/02-栈安全.md。
# ---------------------------------------------------------------------------

rout=$(printf 'def f n = if n == 0 then 1 else 1 + f n;\nf 1;\n' | timeout 15 "$EXE" 2>&1 | tr -d '\r')
rrc=$?
guard_ok=1
if [ "$rrc" -eq 124 ]; then
    guard_ok=0
elif ! printf '%s' "$rout" | grep -qF 'Recursion Limited'; then
    guard_ok=0
    rout_msg="既没超时、也没报 Recursion Limited，实际输出："
fi

# ---------------------------------------------------------------------------
# --regen：拿当前 exe 的输出覆盖金标
#
# ⚠️ 这是"把现状固化下来"，不是"让测试通过"。跑完必须自己 diff 一遍，
#    确认新输出确实是对的 —— 否则就是把 bug 写进基线了。
# ---------------------------------------------------------------------------

if [ "${1:-}" = "--regen" ]; then
    echo "解释器：$EXE"
    echo
    for pair in "test.txt:test/expected.txt" \
                "test/parse-errors.txt:test/parse-errors.expected.txt" \
                "test/known-bugs.txt:test/known-bugs.current.txt" \
                "test/modsel.txt:test/modsel.expected.txt" \
                "test/modsel-clash.txt:test/modsel-clash.expected.txt" \
                "test/modsel-hidden.txt:test/modsel-hidden.expected.txt" \
                "test/modsel-hide.txt:test/modsel-hide.expected.txt" \
                "test/float.txt:test/float.expected.txt" \
                "test/modfield.txt:test/modfield.expected.txt" \n                "test/print-r3.txt:test/print-r3.expected.txt"; do
        corpus=${pair%%:*}; golden=${pair##*:}
        actual "$corpus" > "$golden"
        echo "已重写 $golden（$(wc -l < "$golden") 行，来自 $corpus）"
    done
    # csv-m1 只固化 BEGIN/END 之间的段落（与 check 的过滤方式一致）
    actual test/csv-m1.txt | sed -n '/===CSV-BEGIN===/,/===CSV-END===/p' > test/csv-m1.expected.txt
    echo "已重写 test/csv-m1.expected.txt（$(wc -l < test/csv-m1.expected.txt) 行，来自 test/csv-m1.txt）"
    # 同尾别名下裸名冲突的诊断位置（第一条诊断）。
    diag_first test/dupalias-clash.txt > test/dupalias-clash.expected.txt
    echo "已重写 test/dupalias-clash.expected.txt（来自 test/dupalias-clash.txt）"
    # ability derived 自动访问器（只固化 BEGIN/END 段落）。
    actual test/derived.txt | tr -d '' | sed -n '/===DERIVED-BEGIN===/,/===DERIVED-END===/p' > test/derived.expected.txt
    echo "已重写 test/derived.expected.txt（$(wc -l < test/derived.expected.txt) 行，来自 test/derived.txt）"
    # 同尾默认别名的 unqualified 导入（只固化 BEGIN/END 段落）。
    actual test/dupalias.txt | tr -d '\r' | sed -n '/===DUPALIAS-BEGIN===/,/===DUPALIAS-END===/p' > test/dupalias.expected.txt
    echo "已重写 test/dupalias.expected.txt（$(wc -l < test/dupalias.expected.txt) 行，来自 test/dupalias.txt）"
    # pipeline 同样只固化标记区间
    actual test/pipeline.txt | sed -n '/===PIPE-BEGIN===/,/===PIPE-END===/p' > test/pipeline.expected.txt
    echo "已重写 test/pipeline.expected.txt（$(wc -l < test/pipeline.expected.txt) 行，来自 test/pipeline.txt）"
    # Floating + Complex（sqrt/exp/log/**，Complex 算术与显示）。
    actual test/complex.txt | tr -d '\r' | sed -n '/===COMPLEX-BEGIN===/,/===COMPLEX-END===/p' > test/complex.expected.txt
    echo "已重写 test/complex.expected.txt（$(wc -l < test/complex.expected.txt) 行，来自 test/complex.txt）"
    # Number 家族（Float 聚合与数值排序）。
    actual test/numcols.txt | tr -d '\r' | sed -n '/===NUMCOLS-BEGIN===/,/===NUMCOLS-END===/p' > test/numcols.expected.txt
    echo "已重写 test/numcols.expected.txt（$(wc -l < test/numcols.expected.txt) 行，来自 test/numcols.txt）"
    # 字面量重载（整数/小数落到 Complex 与自定义 Num 类型）。
    actual test/lit-overload.txt | tr -d '\r' | sed -n '/===LIT-BEGIN===/,/===LIT-END===/p' > test/lit-overload.expected.txt
    echo "已重写 test/lit-overload.expected.txt（$(wc -l < test/lit-overload.expected.txt) 行，来自 test/lit-overload.txt）"
    # 选择性导入仍带隐式候选（§9.3 回归）。
    actual test/modsel-imp.txt | tr -d '\r' | sed -n '/===MODSELIMP-BEGIN===/,/===MODSELIMP-END===/p' > test/modsel-imp.expected.txt
    echo "已重写 test/modsel-imp.expected.txt（$(wc -l < test/modsel-imp.expected.txt) 行，来自 test/modsel-imp.txt）"
    actual test/eff-multi.txt | tr -d '\r' | sed -n '/===EFFMULTI-BEGIN===/,/===EFFMULTI-END===/p' > test/eff-multi.expected.txt
    echo "已重写 test/eff-multi.expected.txt（$(wc -l < test/eff-multi.expected.txt) 行，来自 test/eff-multi.txt）"
    actual test/logic.txt | tr -d '\r' | sed -n '/===LOGIC-BEGIN===/,/===LOGIC-END===/p' > test/logic.expected.txt
    echo "已重写 test/logic.expected.txt（$(wc -l < test/logic.expected.txt) 行，来自 test/logic.txt）"
    actual test/sig.txt | tr -d '' | sed -n '/===SIG-BEGIN===/,/===SIG-END===/p' > test/sig.expected.txt
    echo "已重写 test/sig.expected.txt（$(wc -l < test/sig.expected.txt) 行，来自 test/sig.txt）"
    actual test/inst-open.txt | tr -d '\r' | sed -n '/===INST-BEGIN===/,/===INST-END===/p' > test/inst-open.expected.txt
    echo "已重写 test/inst-open.expected.txt（$(wc -l < test/inst-open.expected.txt) 行，来自 test/inst-open.txt）"
    actual test/impossible.txt | tr -d '\r' | sed -n '/===IMP-BEGIN===/,/===IMP-END===/p' > test/impossible.expected.txt
    echo "已重写 test/impossible.expected.txt（$(wc -l < test/impossible.expected.txt) 行，来自 test/impossible.txt）"

# 别名身份回归
    actual test/alias-id.txt | sed -n '/===ALIAS-BEGIN===/,/===ALIAS-END===/p' > test/alias-id.expected.txt
    echo "已重写 test/alias-id.expected.txt（$(wc -l < test/alias-id.expected.txt) 行，来自 test/alias-id.txt）"

    if command -v node >/dev/null 2>&1 && [ -f test/check-types.itr ]; then
        check_types_json test/check-types.itr > test/check-types.expected.json
        echo "已重写 test/check-types.expected.json（来自 test/check-types.itr）"
    fi
    echo
    echo "现在自己 diff 一遍，确认新输出是对的："
    echo "    git diff -- $golden 2>/dev/null || diff 旧文件 新文件"
    exit 0
fi

fail=0

# 体检 2 的结论在这里计入（它排在 fail 初始化之前，所以单独存了 guard_ok）。
if [ "$guard_ok" -eq 0 ]; then
    echo "★ 体检 2 未过：失控递归没有被深度守卫拦住。" >&2
    if [ "$rrc" -eq 124 ]; then
        echo "  现象：5 秒不返回，期间以 ~250 MB/s 持续吃内存。" >&2
    else
        echo "  现象：${rout_msg:-输出异常}" >&2
        printf '%s\n' "$rout" | sed 's/^/    /' >&2
    fi
    echo "  原因：两种情况 ——" >&2
    echo "    (a) 守卫没接到递归路径上：App / Handle / Match 臂的求值都要经过" >&2
    echo "        evaluate 入口的 d 检查；非尾调用在 applyValue 里 d+1。" >&2
    echo "        失控非尾递归于是变成 ~250 MB/s 的内存炸弹（表现为超时）。" >&2
    echo "    (b) 守卫接了，但 RecursionLimited 没渲染出来。" >&2
    echo "        修法：查 Pretty.hs 的 prettyEvalError 有没有 RecursionLimited 分支。" >&2
    echo "  ⚠️ 体检 2 通过【不代表】深度守卫就是对的 ——" >&2
    echo "     还有一种反向缺陷：成功路径没还原深度，守卫会【过度】触发。" >&2
    echo "     那时本项是绿的，但 test.txt 基线会红（fib 15 报 Depth 1001）。" >&2
    echo "     详见 TODO/02-栈安全.md 与 TODO/08-当前问题.md。" >&2
    echo >&2
    fail=1
fi

check () {
    local corpus="$1" golden="$2" label="$3"
    if [ ! -f "$corpus" ]; then
        echo "跳过 $label（找不到 $corpus）"
        return
    fi
    if [ ! -f "$golden" ]; then
        echo "跳过 $label（找不到金标 $golden）"
        return
    fi
    if actual "$corpus" | diff -u "$golden" - >/dev/null; then
        echo "✓ $label"
    else
        echo "✗ $label —— 与 $golden 不一致："
        actual "$corpus" | diff -u "$golden" - | sed 's/^/    /'
        fail=1
    fi
}

echo "解释器：$EXE"
echo

check test.txt test/expected.txt "基线（test.txt）"

check test/parse-errors.txt test/parse-errors.expected.txt "解析错误（test/parse-errors.txt）"

# 模块 × 字段多态：导入两个各带同名 `name` 字段的模块，验证按 scrutinee 类型解析、
# 字段更新保留未改字段、以及多态 `getn r = r.name` 作用于导入类型（DN-004 的实现）。
# fixture：test/modfield-a.txt、test/modfield-b.txt（被 test/modfield.txt import）。
check test/modfield.txt test/modfield.expected.txt "模块×字段多态（test/modfield.txt）"

# Stage 2 模块导入：选择性 + unqualified 裸名（值/构造子/类型）+ hiding + 导出列表。
# fixture：test/modsel-a.txt、test/modsel-b.txt、test/modsel-exp.txt。
check test/modsel.txt test/modsel.expected.txt "选择性导入 + 裸名（test/modsel.txt）"
check test/modsel-clash.txt test/modsel-clash.expected.txt "裸名与本文件定义冲突（test/modsel-clash.txt）"
check test/modsel-hidden.txt test/modsel-hidden.expected.txt "导出列表隐藏（test/modsel-hidden.txt）"
check test/modsel-hide.txt test/modsel-hide.expected.txt "hiding 隐藏（test/modsel-hide.txt）"

# CSV 库 M1：解析/序列化/错误定位/Table 访问器（utils/Data/Csv.itr、Table.itr）。
# 只比 BEGIN/END 之间的段落，避开 import 时模块回显的行号抖动。
if [ -f test/csv-m1.txt ] && [ -f test/csv-m1.expected.txt ]; then
    if diff -u test/csv-m1.expected.txt \
        <( { timeout 30 "$EXE" test/csv-m1.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===CSV-BEGIN===/,/===CSV-END===/p' ) >/dev/null; then
        echo "✓ CSV 库 M1（test/csv-m1.txt）"
    else
        echo "✗ CSV 库 M1 —— 与 test/csv-m1.expected.txt 不一致："
        diff -u test/csv-m1.expected.txt \
            <( { timeout 30 "$EXE" test/csv-m1.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===CSV-BEGIN===/,/===CSV-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# M3 数据管线：CSV → 过滤/分组/聚合/降序 → 写 summary.csv + report.md → 读回校验。
# fixture：test/sales.csv、test/bad.csv；输出目录 test/out/。
if [ -f test/pipeline.txt ] && [ -f test/pipeline.expected.txt ]; then
    if diff -u test/pipeline.expected.txt \
        <( { timeout 30 "$EXE" test/pipeline.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===PIPE-BEGIN===/,/===PIPE-END===/p' ) >/dev/null; then
        echo "✓ M3 数据管线（test/pipeline.txt）"
    else
        echo "✗ M3 数据管线 —— 与 test/pipeline.expected.txt 不一致："
        diff -u test/pipeline.expected.txt \
            <( { timeout 30 "$EXE" test/pipeline.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===PIPE-BEGIN===/,/===PIPE-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# Float 与数值字面量（标量类型、默认化、do 共享、显示/解析/限制）。
check test/float.txt test/float.expected.txt "Float 与数值字面量（test/float.txt）"

# Floating + Complex（sqrt/exp/log/**，Complex 算术与显示）。
if [ -f test/complex.txt ] && [ -f test/complex.expected.txt ]; then
    if diff -u test/complex.expected.txt \
        <( { timeout 30 "$EXE" test/complex.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===COMPLEX-BEGIN===/,/===COMPLEX-END===/p' ) >/dev/null; then
        echo "✓ Floating + Complex（test/complex.txt）"
    else
        echo "✗ Floating + Complex —— 与 test/complex.expected.txt 不一致："
        diff -u test/complex.expected.txt \
            <( { timeout 30 "$EXE" test/complex.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===COMPLEX-BEGIN===/,/===COMPLEX-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# Number 家族（Float 聚合）与数值排序。
if [ -f test/numcols.txt ] && [ -f test/numcols.expected.txt ]; then
    if diff -u test/numcols.expected.txt \
        <( { timeout 30 "$EXE" test/numcols.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===NUMCOLS-BEGIN===/,/===NUMCOLS-END===/p' ) >/dev/null; then
        echo "✓ Number 家族（test/numcols.txt）"
    else
        echo "✗ Number 家族 —— 与 test/numcols.expected.txt 不一致："
        diff -u test/numcols.expected.txt \
            <( { timeout 30 "$EXE" test/numcols.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===NUMCOLS-BEGIN===/,/===NUMCOLS-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 选择性导入仍自动带上模块的隐式候选（§9.3）。
if [ -f test/modsel-imp.txt ] && [ -f test/modsel-imp.expected.txt ]; then
    if diff -u test/modsel-imp.expected.txt \
        <( { timeout 30 "$EXE" test/modsel-imp.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===MODSELIMP-BEGIN===/,/===MODSELIMP-END===/p' ) >/dev/null; then
        echo "✓ 选择性导入 × 隐式候选（test/modsel-imp.txt）"
    else
        echo "✗ 选择性导入 × 隐式候选 —— 与 test/modsel-imp.expected.txt 不一致："
        diff -u test/modsel-imp.expected.txt \
            <( { timeout 30 "$EXE" test/modsel-imp.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===MODSELIMP-BEGIN===/,/===MODSELIMP-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 字面量重载：整数/小数按上下文落到 Complex / 自定义 Num·Fractional 类型。
if [ -f test/lit-overload.txt ] && [ -f test/lit-overload.expected.txt ]; then
    if diff -u test/lit-overload.expected.txt \
        <( { timeout 30 "$EXE" test/lit-overload.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===LIT-BEGIN===/,/===LIT-END===/p' ) >/dev/null; then
        echo "✓ 字面量重载（test/lit-overload.txt）"
    else
        echo "✗ 字面量重载 —— 与 test/lit-overload.expected.txt 不一致："
        diff -u test/lit-overload.expected.txt \
            <( { timeout 30 "$EXE" test/lit-overload.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===LIT-BEGIN===/,/===LIT-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 同名 effect 多实例（保守 A）：一个函数并行两种载荷，handler 只摘自己那条。
if [ -f test/eff-multi.txt ] && [ -f test/eff-multi.expected.txt ]; then
    if diff -u test/eff-multi.expected.txt \
        <( { timeout 30 "$EXE" test/eff-multi.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===EFFMULTI-BEGIN===/,/===EFFMULTI-END===/p' ) >/dev/null; then
        echo "✓ 同名 effect 多实例（test/eff-multi.txt）"
    else
        echo "✗ 同名 effect 多实例 —— 与 test/eff-multi.expected.txt 不一致："
        diff -u test/eff-multi.expected.txt \
            <( { timeout 30 "$EXE" test/eff-multi.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===EFFMULTI-BEGIN===/,/===EFFMULTI-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# Logic：模型求值（Montague 风格）+ de Bruijn 代入回归。
if [ -f test/logic.txt ] && [ -f test/logic.expected.txt ]; then
    if diff -u test/logic.expected.txt \
        <( { timeout 30 "$EXE" test/logic.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===LOGIC-BEGIN===/,/===LOGIC-END===/p' ) >/dev/null; then
        echo "✓ Logic 模型求值（test/logic.txt）"
    else
        echo "✗ Logic 模型求值 —— 与 test/logic.expected.txt 不一致："
        diff -u test/logic.expected.txt \
            <( { timeout 30 "$EXE" test/logic.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===LOGIC-BEGIN===/,/===LOGIC-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# def 类型签名（DN-027）：多态递归、开放 effect 行、多条方程共用签名。
if [ -f test/sig.txt ] && [ -f test/sig.expected.txt ]; then
    if diff -u test/sig.expected.txt \
        <( { timeout 30 "$EXE" test/sig.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===SIG-BEGIN===/,/===SIG-END===/p' ) >/dev/null; then
        echo "✓ def 类型签名（test/sig.txt）"
    else
        echo "✗ def 类型签名 —— 与 test/sig.expected.txt 不一致："
        diff -u test/sig.expected.txt \
            <( { timeout 30 "$EXE" test/sig.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===SIG-BEGIN===/,/===SIG-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# `impossible` 兜底臂（DN-029）：类型任意、效果行干净，函数照旧能正常调用。
if [ -f test/impossible.txt ] && [ -f test/impossible.expected.txt ]; then
    if diff -u test/impossible.expected.txt \
        <( { timeout 30 "$EXE" test/impossible.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===IMP-BEGIN===/,/===IMP-END===/p' ) >/dev/null; then
        echo "✓ impossible 兜底臂（test/impossible.txt）"
    else
        echo "✗ impossible 兜底臂 —— 与 test/impossible.expected.txt 不一致："
        diff -u test/impossible.expected.txt \
            <( { timeout 30 "$EXE" test/impossible.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===IMP-BEGIN===/,/===IMP-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 无前提实例兑现含变量的目标（DN-028）：开目标就地解掉、有前提与歧义候选不动。
if [ -f test/inst-open.txt ] && [ -f test/inst-open.expected.txt ]; then
    if diff -u test/inst-open.expected.txt \
        <( { timeout 30 "$EXE" test/inst-open.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===INST-BEGIN===/,/===INST-END===/p' ) >/dev/null; then
        echo "✓ 无前提实例兑现开目标（test/inst-open.txt）"
    else
        echo "✗ 无前提实例兑现开目标 —— 与 test/inst-open.expected.txt 不一致："
        diff -u test/inst-open.expected.txt \
            <( { timeout 30 "$EXE" test/inst-open.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===INST-BEGIN===/,/===INST-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 别名身份回归：Csv 内部用 T/E，调用者用默认别名（Table/Effects）也必须一致。
if [ -f test/alias-id.txt ] && [ -f test/alias-id.expected.txt ]; then
    if diff -u test/alias-id.expected.txt \
        <( { timeout 30 "$EXE" test/alias-id.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===ALIAS-BEGIN===/,/===ALIAS-END===/p' ) >/dev/null; then
        echo "✓ 别名身份回归（test/alias-id.txt）"
    else
        echo "✗ 别名身份回归 —— 与 test/alias-id.expected.txt 不一致："
        diff -u test/alias-id.expected.txt \
            <( { timeout 30 "$EXE" test/alias-id.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===ALIAS-BEGIN===/,/===ALIAS-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# ability derived：尾撇字段自动生成访问器（导出列表 + 裸名导入）。
if [ -f test/derived.txt ] && [ -f test/derived.expected.txt ]; then
    if diff -u test/derived.expected.txt         <( { timeout 30 "$EXE" test/derived.txt < /dev/null 2>&1 || true; } | tr -d ''            | sed -n '/===DERIVED-BEGIN===/,/===DERIVED-END===/p' ) >/dev/null; then
        echo "✓ ability derived 自动访问器（test/derived.txt）"
    else
        echo "✗ ability derived 自动访问器 —— 与 test/derived.expected.txt 不一致："
        diff -u test/derived.expected.txt             <( { timeout 30 "$EXE" test/derived.txt < /dev/null 2>&1 || true; } | tr -d ''                | sed -n '/===DERIVED-BEGIN===/,/===DERIVED-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 默认别名同尾的两个模块一起 unqualified 导入（第二个不占别名）。
if [ -f test/dupalias.txt ] && [ -f test/dupalias.expected.txt ]; then
    if diff -u test/dupalias.expected.txt \
        <( { timeout 30 "$EXE" test/dupalias.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===DUPALIAS-BEGIN===/,/===DUPALIAS-END===/p' ) >/dev/null; then
        echo "✓ 同尾默认别名的 unqualified 导入（test/dupalias.txt）"
    else
        echo "✗ 同尾默认别名的 unqualified 导入 —— 与 test/dupalias.expected.txt 不一致："
        diff -u test/dupalias.expected.txt \
            <( { timeout 30 "$EXE" test/dupalias.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===DUPALIAS-BEGIN===/,/===DUPALIAS-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# 同尾别名下裸名冲突：红色波浪线必须落在真正引入该名字的第二条 import 上。
if command -v node >/dev/null 2>&1 && [ -f test/dupalias-clash.txt ] && [ -f test/dupalias-clash.expected.txt ]; then
    if diag_first test/dupalias-clash.txt | diff -u test/dupalias-clash.expected.txt - >/dev/null; then
        echo "✓ 同尾别名下裸名冲突的诊断定位（test/dupalias-clash.txt）"
    else
        echo "✗ 同尾别名下裸名冲突的诊断定位 —— 与 test/dupalias-clash.expected.txt 不一致："
        diag_first test/dupalias-clash.txt | diff -u test/dupalias-clash.expected.txt - | sed 's/^/    /'
        fail=1
    fi
fi

# H3R1 requires both a successful process and matching output.
if timeout 60 "$EXE" test/hkt.itr < /dev/null 2>&1 | tr -d '\r' |
    sed -n '/===HKT-BEGIN===/,/===HKT-END===/p' | diff -u test/hkt.expected.txt -; then
    echo "✓ H3R1 (List, Maybe, Either, Map, Seq)"
else
    echo "✗ H3R1 (test/hkt.itr)"
    fail=1
fi

# JSON round-trip（test/parsejson.txt）：只比 BEGIN/END 之间的段落，避开 import 回显。
if [ -f test/parsejson.txt ] && [ -f test/parsejson.expected.txt ]; then
    if diff -u test/parsejson.expected.txt \
        <( { timeout 30 "$EXE" test/parsejson.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
           | sed -n '/===JSON-BEGIN===/,/===JSON-END===/p' ) >/dev/null; then
        echo "✓ JSON round-trip（test/parsejson.txt）"
    else
        echo "✗ JSON round-trip —— 与 test/parsejson.expected.txt 不一致："
        diff -u test/parsejson.expected.txt \
            <( { timeout 30 "$EXE" test/parsejson.txt < /dev/null 2>&1 || true; } | tr -d '\r' \
               | sed -n '/===JSON-BEGIN===/,/===JSON-END===/p' ) | sed 's/^/    /'
        fail=1
    fi
fi

# --check-types 结构化输出（编辑器接口）：过滤 symbols，只比 types/defs/diagnostics。
if command -v node >/dev/null 2>&1 && [ -f test/check-types.itr ] && [ -f test/check-types.expected.json ]; then
    if check_types_json test/check-types.itr | diff -u test/check-types.expected.json - >/dev/null; then
        echo "✓ --check-types 结构化输出（test/check-types.itr）"
    else
        echo "✗ --check-types 结构化输出 —— 与 test/check-types.expected.json 不一致："
        check_types_json test/check-types.itr | diff -u test/check-types.expected.json - | sed 's/^/    /'
        fail=1
    fi
else
    echo "· 跳过 --check-types 结构化输出（无 node 或缺 fixture/金标）"
fi

# --check-server 常驻检查：一个会话两个请求，各回一行合法 JSON（编辑器走这条路）。
if command -v node >/dev/null 2>&1 && [ -f test/check-types.itr ]; then
    srv_lines=$( { printf 'test/check-types.itr\ntest/check-types.itr\n' | timeout 60 "$EXE" --check-server || true; } \
        | tr -d '\r' | grep -c '^{' || true)
    srv_ok=$( { printf 'test/check-types.itr\ntest/check-types.itr\n' | timeout 60 "$EXE" --check-server || true; } \
        | tr -d '\r' | grep '^{' | node -e "let s='';process.stdin.on('data',d=>s+=d).on('end',()=>{const ls=s.split(/\n/).filter(Boolean);let ok=0;for(const l of ls){try{JSON.parse(l);ok++;}catch(e){}}console.log(ok);})" )
    if [ "$srv_lines" = "2" ] && [ "$srv_ok" = "2" ]; then
        echo "✓ --check-server 常驻检查（两个请求两行 JSON）"
    else
        echo "✗ --check-server 常驻检查 —— 期望 2 行合法 JSON，实际 $srv_lines 行 / 合法 $srv_ok"
        fail=1
    fi
fi

# ---------------------------------------------------------------------------
# 已知缺陷：这里的"失败"是预期的
# ---------------------------------------------------------------------------

echo
if actual test/known-bugs.txt | diff -u test/known-bugs.current.txt - >/dev/null; then
    echo "· 已知缺陷行为未变（test/known-bugs.txt）"
    if [ -s test/known-bugs.txt ]; then
        echo "  里面固化了 $(grep -c . test/known-bugs.txt) 条当前错误的输出"
        echo "  （正文就是 test/known-bugs.txt 本身，配套金标是 test/known-bugs.current.txt）。"
    else
        echo "  当前为空 —— 没有已知缺陷被固化。"
        echo "  新发现的缺陷请写进 test/known-bugs.txt 并重生成 test/known-bugs.current.txt。"
    fi
    echo "  修好一条，这里就会报警 —— 这正是它的用途。"
else
    echo "★ 已知缺陷的输出变了 —— 有缺陷被修好（也可能是有新回归）："
    actual test/known-bugs.txt | diff -u test/known-bugs.current.txt - | sed 's/^/    /'
    echo
    echo "  逐条确认确实是修复后，更新金标："
    echo "      \"$EXE\" test/known-bugs.txt < /dev/null 2>&1 | tr -d '\\r' > test/known-bugs.current.txt"
    echo "  修好的条目应移进 test.txt，并重生成 test/expected.txt。"
fi

# ---------------------------------------------------------------------------
# REPL：逐行喂管道
#
# 这里测的是 app/Main.hs 的接线 —— 会话状态（def 跨行可见）、类型回显、
# 解析错误不中断、以及类型变量编号的**显示**。
#
# ⚠️ 2026-09-25：原来这里断言的是「第二行不是 a0」（拿显示值当计数器单调性的探针）。
# 那条已经过时：`prettyS'` / `prettyT'` 现在在**显示层**按首次出现重编号
# （见 TODO 11 §5），每行都从 a0 起，计数器仍然单调但显示上看不见了。
# 计数器单调性改在 test/Spec.hs 的「计数器跨行单调」里直接断 prNext —— 那才是
# 正确的层次（它是 instantiate 不撞号的前提，而撞号的症状是挂死，不是显示错）。
# 这里改成钉住显示层本身：编号必须从 a0 起，不能把计数器原值（a100+）漏给用户。
#
# 曾经有个缺陷：`line <- getLine` 排在 `done <- isEOF` 之前，最后一行被丢掉。
# 现在的 loop 已经把 isEOF 挪到 getLine 前面，所以这条是正向断言。
# ---------------------------------------------------------------------------

echo
repl_check () {
    local label="$1" input="$2" needle="$3"
    local out
    out=$(printf '%b' "$input" | "$EXE" 2>&1 | tr -d '\r')
    if printf '%s' "$out" | grep -qF -- "$needle"; then
        echo "✓ $label"
    else
        echo "✗ $label —— 输出里找不到「$needle」："
        printf '%s\n' "$out" | sed 's/^/    /'
        fail=1
    fi
}

# 2026-09-27：语句分隔符改成 `;`（换行不再是终结符），所以下面每条语句末尾都带 `;`。
# 2026-09-28：`:t` 是例外 —— doTypeOf 现在走 run（只认表达式），尾部 `;` 可有可无。
repl_check "REPL 求值了管道输入的最后一行"        '1+1;\n'                 'Value: 2'
repl_check "REPL 跨行保持定义（def 后能用）"      'def f x = x + 1;\nf 10;\n' 'Value: 11'
repl_check "REPL 里 0 参 def 也能用"              'def x = 1;\nx;\n'      'Value: 1'
repl_check "REPL 的 :t 打印表达式类型"            ':t 1+1\n'              'Type: Int'
# 尾部分号可有可无（两种写法都得收），但两条语句仍必须拒。
repl_check "REPL 的 :t 尾部带分号也收"            ':t 1+1;\n'             'Type: Int'
# 2026-11-28：`:t 名字` 改为直接回显绑定的方案（方案 A 的默认化会把实例化的
# 新鲜变量钉成 Int，旧断言 `Int -> Int` 与 def 回显自相矛盾）。
repl_check "REPL 的 :t 认得会话里的 def"          'def f x = x + 1;\n:t f\n' '{Num a0} => a0 -> a0'
repl_check "REPL 解析错误不退出、继续下一行"      '(((\n1+1;\n'           'Value: 2'
repl_check "REPL 类型变量显示从 a0 起编号"        'lambda a -> a;\nlambda b -> b;\n' 'a0 -> a0'
# 会话跑很久之后计数器会到 100+，显示层必须把它压回 a0/a1（旧行为会打 a1xx）。
# 2026-10-30：exe 启动即自动加载 prelude，计数器在首个提示符前就已远超 100，因此不必
#   再 :load（重复加载 prelude 现在会报 "Duplicate data declaration: Unit"，见 DN-013）。
#   map 的类型现在带效果变量 {e0}（R4 效果跟踪），needle 相应更新。
repl_check "长会话里 :t 仍从 a0 起编号（不泄漏计数器原值）" \
    ':t map\n' '(a0 -> {e0} a1) -> [a0] -> {e0} [a1]'

# 2026-09-23 补：def 体调用另一个 def。
# 之前缺这条，于是 Eval.hs「闭包只捕获本 SCC 的 knot」的缺陷没被发现 ——
# 表现为第二行定义的 def 求值时报「上一行的 def is an unbound variable」。
repl_check "REPL def 体能调用上一行定义的 def" \
    'def f x = x + 1;\ndef g x = f x;\ng 1;\n' 'Value: 2'
repl_check "REPL 用户报的 max2/max3 三行会话" \
    'def max2 a b = if a < b then b else a;\ndef max3 a b c = if max2 a b == a then if max2 a c == a then a else c else if max2 b c == b then b else c;\nmax3 1 4 3;\n' \
    'Value: 4'

# R3 pure output requests must be replayed by the file driver exactly once.
if diff -u test/print-r3.expected.txt <(actual test/print-r3.txt); then
    echo "R3 output golden passed"
else
    echo "R3 output golden failed"
    fail=1
fi

echo
if [ "$fail" -eq 0 ]; then
    echo "基线全绿。"
else
    echo "基线有回归，见上面的 diff。"
fi
exit $fail
