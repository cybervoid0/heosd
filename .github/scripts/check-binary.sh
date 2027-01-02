#!/usr/bin/env bash
# Checks that a built heosd will run on somebody else's computer.
#   check-binary.sh ./heosd
# 1. It needs only libraries that every system has.
# 2. It starts without a config or a device, and lists its tools over stdio.
set -euo pipefail
bin=$1

case $(uname) in
  Darwin) foreign=$(otool -L "$bin" | tail -n +2 | awk '{print $1}' | grep -vE '^(/usr/lib/|/System/)' || true) ;;
  MINGW* | MSYS*) foreign=$(ldd "$bin" | grep -viE '=> /c/windows/' || true) ;;
  *) foreign=$(ldd "$bin" | awk '{print $1}' | grep -vE '^(linux-vdso|/lib.*/ld-linux|lib(c|m|dl|rt|pthread|util)\.so)' || true) ;;
esac
if [[ -n $foreign ]]; then
  echo "needs libraries that may be missing elsewhere:"
  echo "$foreign"
  exit 1
fi

"$(dirname "$0")/lists-tools.sh" "$bin"
echo "ok: $(du -h "$bin" | cut -f1), system libraries only"
