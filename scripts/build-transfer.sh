#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
cargo build --manifest-path src/transfer/Cargo.toml --locked --target-dir dist/transfer \
  --target wasm32-unknown-unknown --release
install -m 644 dist/transfer/wasm32-unknown-unknown/release/transfer_demo.wasm transfer.wasm
