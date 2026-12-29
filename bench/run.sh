#!/usr/bin/env bash
#
# interp 基准：fib / float-sum / list-ops / 2000 行 CSV 管线。
#
# 用法：
#     bench/run.sh                  # 每个跑一次
#     RUNS=3 bench/run.sh           # 每个跑三次，取最好成绩
#     INTERP=/path/to/interp.exe bench/run.sh
#
# 说明：
#   * 墙钟计时（date +%s%N），包含启动 + 类型检查 + 求值 + 回显，不含数据生成。
#   * 分配量取自 +RTS -s（需要 exe 以 -rtsopts 构建；不可用时显示 "-"）。
#   * 每次运行都校验输出，校验失败计入结果并让脚本退出 1。
#   * 结果写到 bench/results-latest.txt；基线见 bench/results.md。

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

RUNS="${RUNS:-1}"
mkdir -p bench/data bench/out
[ -f bench/data/sales-big.csv ] || bash bench/gen-csv.sh

# RTS 统计是否可用（-rtsopts）：空输入进 REPL，读完 EOF 立即退出。
printf '' | "$EXE" +RTS -s >/dev/null 2>&1 && rts_ok=1 || rts_ok=0

alloc_mb () {
    local bytes
    bytes=$(printf '%s\n' "$1" | sed -n 's/.* \([0-9][0-9,]*\) bytes allocated in the heap.*/\1/p' | head -1 | tr -d ',')
    if [ -z "$bytes" ]; then
        echo "-"
    else
        awk -v b="$bytes" 'BEGIN { printf "%.0f", b / 1048576 }'
    fi
}

RESULTS=""
run_one () {
    local name=$1 file=$2 pattern=$3
    local best="" out="" ms r t0 t1
    for ((r = 1; r <= RUNS; r++)); do
        if [ "$rts_ok" -eq 1 ]; then
            t0=$(date +%s%N)
            out=$( { timeout 300 "$EXE" "$file" +RTS -s < /dev/null 2>&1 || true; } | tr -d '\r' )
            t1=$(date +%s%N)
        else
            t0=$(date +%s%N)
            out=$( { timeout 300 "$EXE" "$file" < /dev/null 2>&1 || true; } | tr -d '\r' )
            t1=$(date +%s%N)
        fi
        ms=$(( (t1 - t0) / 1000000 ))
        printf '    %-10s run %d: %6d ms\n' "$name" "$r" "$ms"
        if [ -z "$best" ] || [ "$ms" -lt "$best" ]; then best=$ms; fi
    done
    local ok="ok" mb="-"
    printf '%s\n' "$out" | grep -Eq "$pattern" || ok="FAIL"
    [ "$rts_ok" -eq 1 ] && mb=$(alloc_mb "$out")
    RESULTS="${RESULTS}${name}\t${best}\t${mb}\t${ok}\n"
    printf '  %-10s best %6d ms   alloc %s MB   %s\n\n' "$name" "$best" "$mb" "$ok"
}

echo "解释器：$EXE"
echo "RUNS=$RUNS  RTS=$rts_ok"
echo

run_one fib        bench/fib.itr        '^fib\(27\) = 196418$'
run_one float-sum  bench/float-sum.itr  '^h\(4000\) = '
run_one list-ops   bench/list-ops.itr   'len=1000$'
run_one pipeline   bench/pipeline.itr   '^pipeline: rows=1976 groups=4$'

{
    echo "# interp bench $(date -u +%Y-%m-%dT%H:%M:%SZ)"
    echo "# exe: $EXE"
    echo "# runs: $RUNS (best)"
    printf 'bench\tbest_ms\talloc_mb\tcheck\n'
    printf '%b' "$RESULTS"
} > bench/results-latest.txt

echo "已写入 bench/results-latest.txt"

printf '%b' "$RESULTS" | grep -q 'FAIL' && exit 1
exit 0