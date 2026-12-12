#!/usr/bin/env bash
# Build the browser package that is published to npm as `mutsu`.
set -euo pipefail

# The browser crate (ADR-20842). `--out-dir` is relative to the crate, so the
# package still lands in ./pkg; `--out-name` keeps the file names the site and
# the npm package import (mutsu.js, mutsu_bg.wasm) rather than mutsu_wasm.*.
wasm-pack build crates/mutsu-wasm --target web --out-dir ../../pkg --out-name mutsu
# wasm-pack copies the license from the crate directory, which has none.
cp LICENSE pkg/LICENSE
cp site/assets/embed.js pkg/embed.js
cp site/assets/worker-client.js pkg/worker-client.js
cp site/assets/wasm-worker.js pkg/wasm-worker.js
cp docs/browser-embedding.md pkg/README.md

# wasm-pack supplies mutsu.js, mutsu.d.ts, mutsu_bg.wasm, package.json, and the
# license files. Keep the hand-written Web Component and guide beside them.
node scripts/prepare-npm-package.mjs pkg/package.json
