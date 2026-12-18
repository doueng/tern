#!/usr/bin/env bash
# Tern's final binary links and boots, built as guix.scm builds it: only
# Tern's build.zig, build.zig.zon, src and LICENSE, snabb's build.zig,
# build.zig.zon, runtime and LICENSE copied in as deps/snabb, the
# aarch64-linux-musl target, ReleaseSafe, stripped (T372). The build runs
# the binary once to dump its image, so a binary that links but cannot
# boot fails here too. T400: two strong memchr exports, one in each repo,
# broke only this combined build; each repo's own checks passed.
#   test/guix_link.sh [SNABB_DIR]     default deps/snabb, else ../snabb
# snabb's check.sh runs it against its own checkout (TERN_DIR).
# The build directory persists ($XDG_CACHE_HOME/tern/guix-link), so a
# rerun reuses Zig's cache.
set -euo pipefail
tern=$(cd "$(dirname "$0")/.." && pwd)
snabb=${1:-$(if [ -e "$tern/deps/snabb" ]; then echo "$tern/deps/snabb"; else echo "$tern/../snabb"; fi)}
snabb=$(realpath "$snabb")
work=${XDG_CACHE_HOME:-$HOME/.cache}/tern/guix-link
mkdir -p "$work"
rm -rf "$work/src" "$work/deps" "$work/out"
cp -r "$tern/build.zig" "$tern/build.zig.zon" "$tern/src" "$tern/LICENSE" "$work/"
mkdir -p "$work/deps/snabb"
cp -r "$snabb/build.zig" "$snabb/build.zig.zon" "$snabb/runtime" "$snabb/LICENSE" "$work/deps/snabb/"
virke=$(if [ -e "$tern/deps/virke" ]; then echo "$tern/deps/virke"; elif [ -e "$tern/../virke" ]; then echo "$tern/../virke"; else echo ""; fi)
if [ -n "$virke" ]; then
  virke=$(realpath "$virke")
  mkdir -p "$work/deps/virke"
  cp -r "$virke/build.zig" "$virke/build.zig.zon" "$virke/src" "$virke/LICENSE" "$work/deps/virke/"
  # snabb's own build imports virke too (deps/virke beside its build.zig).
  mkdir -p "$work/deps/snabb/deps"
  ln -sfn ../../virke "$work/deps/snabb/deps/virke"
fi
if [ -n "${ZIG:-}" ]; then zig() { "$ZIG" "$@"; }
elif command -v guix >/dev/null; then zig() { guix shell -e "(load \"$snabb/zig.scm\")" -- zig "$@"; }
fi
cd "$work"
zig build -p out -Dtarget=aarch64-linux-musl --release=safe -Dstrip=true
test -x out/tern
echo "guix link: out/tern built and booted against $snabb ($(du -h out/tern | cut -f1))"
