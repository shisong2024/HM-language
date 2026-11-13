#!/usr/bin/env bash
# 安装 / 更新本扩展到 VS Code。
#
# 用法（Git Bash）：
#   bash editor/vscode-interp/update.sh
#
# 走 VS Code 官方安装器（打包 .vsix 后 `code --install-extension`），因为：
#   - 手动把目录拷进 extensions/ 在新版 VS Code **不会**登记进 extensions.json，
#     表现为“扩展列表里没有、.itr 变 Plain Text”；
#   - 官方安装器会正确登记并清除 .obsolete 标记。
set -euo pipefail

SRC="$(cd "$(dirname "$0")" && pwd)"
cd "$SRC"

if ! command -v npx >/dev/null 2>&1; then
  echo "✗ 需要 npx（安装 Node.js）来打包 .vsix" >&2
  exit 1
fi
if ! command -v code >/dev/null 2>&1; then
  echo "✗ 找不到 code 命令（VS Code 未加入 PATH）" >&2
  exit 1
fi

VSIX_DIR="$(mktemp -d)"
VSIX="$VSIX_DIR/interp-lang.vsix"
trap 'rm -rf "$VSIX_DIR"' EXIT

echo "→ 打包 .vsix …"
npx --yes @vscode/vsce package --no-dependencies --allow-missing-repository -o "$VSIX" >/dev/null

echo "→ 用 VS Code 官方安装器安装 …"
VSIX_WIN="$(cygpath -w "$VSIX" 2>/dev/null || echo "$VSIX")"
code --install-extension "$VSIX_WIN" --force

echo ""
echo "✓ 完成。若 VS Code 正开着，通常它会提示 Reload；否则完全重启 VS Code。"
echo "  之后打开 .itr 文件，右下角语言模式应显示 “Interp”。"
