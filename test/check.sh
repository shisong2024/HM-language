#!/usr/bin/env bash
#
# 基线守卫：构建 + hspec + 金标 + bench 冒烟，一次跑齐。
#
# 用法：
#     bash test/check.sh
#
# 说明：
#   * hspec 用 cabal 编出来的 -O2 程序跑（run-spec.sh 的 -O0 版本快编慢跑，
#     只适合临时验证补丁）。
#   * bench 用 RUNS=1 冒烟：只为拦住输出校验失败，成绩以 bench/run.sh 为准。
#   * 任一步失败不中断后续步骤（尽量一次暴露全部回归），最后汇总退出码。
#
set -uo pipefail

cd "$(dirname "$0")/.." || exit 2

fail=0
step () {
    local name="$1"; shift
    echo
    echo "== $name =="
    "$@"
    local rc=$?
    if [ "$rc" -ne 0 ]; then
        echo "!! $name 失败（exit $rc）"
        fail=1
    fi
}

step "build (cabal, -O2)" cabal build all test:interp-test

TEST_EXE=$(cabal list-bin test:interp-test 2>/dev/null)
if [ -z "$TEST_EXE" ] || [ ! -x "$TEST_EXE" ]; then
    echo "找不到 hspec 可执行文件（cabal list-bin test:interp-test）" >&2
    exit 2
fi
step "hspec" "$TEST_EXE" --seed 42

INTERP_BIN="${INTERP:-$(cabal list-bin exe:interp)}"
step "static check isolation" python3 test/check-isolation.py "$INTERP_BIN"
step "type and ability queries" python3 test/qol.py "$INTERP_BIN"
step "implicit interfaces" python3 test/autoimp-regression.py "$INTERP_BIN"
step "module re-exports" python3 test/reexports.py "$INTERP_BIN"
step "editor" node test/editor-qol.js

step "golden" bash test/run-golden.sh

step "bench (RUNS=1 smoke)" env RUNS=1 bash bench/run.sh

echo
if [ "$fail" -eq 0 ]; then
    echo "✅ 基线全绿"
else
    echo "❌ 有失败项，见上面各段"
fi
exit "$fail"
