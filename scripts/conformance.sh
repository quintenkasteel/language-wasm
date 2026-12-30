#!/usr/bin/env bash
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
curl -fsSL --retry 3 https://codeload.github.com/WebAssembly/spec/tar.gz/9d36019973201a19f9c9ebb0f10828b2fe2374aa -o "$tmp/spec.tgz"
echo "84c1c529561c0cfc3b2bdc96eca8d98f6b275e6d9d82e90641313750338beb8a  $tmp/spec.tgz" | sha256sum -c -
mkdir "$tmp/core"
tar xzf "$tmp/spec.tgz" -C "$tmp/core" --strip-components=3 --wildcards '*/test/core/*.wast'
python3 scripts/spec.py "$tmp/core" "$tmp/modules" > "$tmp/manifest"
stack --system-ghc run wasm-conformance -- "$tmp/manifest" "$tmp/rebuilt"
# Only read Haskell-generated outputs. Never substitute reference output.
find "$tmp/rebuilt" -type f \( -name '*.wasm' -o -name '*.wat' \) -print0 |
  xargs -0 -P 2 -n 1 wasm-tools validate --features=-all,wasm3
python3 scripts/runtime.py "$tmp/modules" "$tmp/rebuilt"
