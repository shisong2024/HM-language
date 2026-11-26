#!/usr/bin/env bash
# 生成 2000 行基准 CSV。确定性输出：同一脚本永远产出同一份数据。
# 每 97 行 amount 写成 "x"（验证聚合跳过非法值），其余 amount 有 0 值（会被过滤）。

set -euo pipefail
cd "$(dirname "$0")/.."

mkdir -p bench/data

awk 'BEGIN {
    n = 2000;
    split("east,west,north,south", R, ",");
    split("Widget,Gadget,Doohickey,Gizmo,Bolt", P, ",");
    print "region,product,amount,qty,price";
    for (i = 1; i <= n; i++) {
        amt = ((i % 97) == 0) ? "x" : sprintf("%d", (i * 37) % 500);
        printf "%s,%s,%s,%d,%.2f\n", R[(i % 4) + 1], P[(i % 5) + 1], amt, (i % 5) + 1, ((i * 13) % 20000) / 100.0;
    }
}' > bench/data/sales-big.csv

echo "已生成 bench/data/sales-big.csv（2000 数据行）"