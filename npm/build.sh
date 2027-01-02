#!/usr/bin/env bash
# Makes the npm packages out of the binaries that CI has built.
#   npm/build.sh <folder with heosd-*.tar.gz> <output folder>
# Gives heos-mcp and one heos-mcp-<system> per binary, ready for npm publish.
set -euo pipefail
binaries=$(cd "$1" && pwd)
mkdir -p "$2"
out=$(cd "$2" && pwd)
here=$(cd "$(dirname "$0")" && pwd)
# The path goes as an argument: only then does Git Bash on Windows translate it.
version=$(node -p 'require(process.argv[1]).version' "$here/heos-mcp/package.json")

for target in darwin-arm64 linux-x64 linux-arm64 win32-x64; do
  dir=$out/heos-mcp-$target
  mkdir -p "$dir"
  tar -xzf "$binaries/heosd-$target.tar.gz" -C "$dir"
  cp "$here/../LICENSE" "$dir"
  echo "The heosd binary for $target. Install [heos-mcp](https://www.npmjs.com/package/heos-mcp) instead: it picks the right one." >"$dir/README.md"
  node - "$target" "$version" >"$dir/package.json" <<'JS'
const [target, version] = process.argv.slice(2);
const [os, cpu] = target.split("-");
console.log(JSON.stringify({
  // npm took the plain name of the Windows package for spam.
  name: `${os === "win32" ? "@shenshin/" : ""}heos-mcp-${target}`,
  version,
  description: `The heosd binary for ${target}, used by heos-mcp`,
  license: "MIT",
  homepage: "https://github.com/cybervoid0/heosd",
  repository: { type: "git", url: "git+https://github.com/cybervoid0/heosd.git" },
  os: [os],
  // Windows on ARM runs programs for x64 as well.
  cpu: os === "win32" ? [cpu, "arm64"] : [cpu],
  ...(os === "linux" ? { libc: ["glibc"] } : {}),
  files: [os === "win32" ? "heosd.exe" : "heosd"],
}, null, 2));
JS
done

mkdir -p "$out/heos-mcp"
cp -R "$here/heos-mcp/." "$out/heos-mcp/"
cp "$here/../LICENSE" "$out/heos-mcp/"
