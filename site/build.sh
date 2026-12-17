#!/bin/bash
set -e
cd "$(dirname "$0")/.."
export K1_HOME="$PWD"
export PATH="$PWD/target/debug:$PATH"
make -C modules/core/libs wasm
k1 build -D web --no-cache examples/refchess
cp examples/refchess/.k1-out/refchess examples/refchess/refchess.wasm
python3 site/gen-data.py
python3 site/gen-highlight.py
k1_test --tests-dir site/examples
hugo --source site --minify --cleanDestinationDir "$@"
