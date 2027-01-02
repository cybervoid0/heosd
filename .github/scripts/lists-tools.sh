#!/usr/bin/env bash
# Checks that heosd starts without a config or a device, and lists its tools
# over stdio.
#   lists-tools.sh ./heosd
#   lists-tools.sh npx heos-mcp
set -euo pipefail

config=$(mktemp -d)
answers=$(printf '%s\n' \
  '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"ci","version":"0"}}}' \
  '{"jsonrpc":"2.0","method":"notifications/initialized"}' \
  '{"jsonrpc":"2.0","id":2,"method":"tools/list"}' |
  XDG_CONFIG_HOME=$config "$@" stdio)
if ! grep -q '"name":"heos_status"' <<<"$answers"; then
  echo "did not list its tools; it answered:"
  echo "$answers"
  exit 1
fi
echo "ok: lists its tools"
