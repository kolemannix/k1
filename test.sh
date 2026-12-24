#!/bin/bash
set -ex
export RUST_BACKTRACE=1
export K1_HOME=$(pwd)

profile=dev-opt
k1=target/$profile/k1
k1_single_thread=target/single-thread/$profile/k1
k1_test_filter=$1
wasmtime=$(command -v wasmtime || true)
logs=target/test-logs

rm -rf $logs
mkdir -p $logs

c_libs() {
    make -C modules/core/libs clean build
    make -C test_src/ffi_abi_test/libs clean build
    if [ -n "$wasmtime" ]; then
        make -C modules/core/libs wasm
    fi
}

cargo build --features=llvm-sys/prefer-dynamic,single-thread --profile $profile --target-dir target/single-thread --bin k1 > $logs/single-thread-build.log 2>&1 &
single_thread_build=$!
( set -e; c_libs ) > $logs/c-libs.log 2>&1 &
c_libs_build=$!
cargo build --features=llvm-sys/prefer-dynamic --profile $profile --bin k1_test --bin k1
wait $single_thread_build || { cat $logs/single-thread-build.log; exit 1; }
wait $c_libs_build || { cat $logs/c-libs.log; exit 1; }

export PATH="$(pwd)/tools/k1bindgen/.k1-out:$PATH"
$k1 build --no-cache tools/k1bindgen

unit() {
    cargo test --lib --features=llvm-sys/prefer-dynamic,lsp
    cargo check --features=llvm-sys/prefer-dynamic,lsp --bin lsp
}

test_src() {
    $k1 setup test_src/http_test
    $k1 setup test_src/tls_test
    target/$profile/k1_test $k1_test_filter
    $k1 test test_src/module_test -D verbose -D cfglib.backlog=7 -- cli-params | grep -q '1 passed, 0 failed'
    $k1 test test_src/module_test | grep -q '4 passed, 0 failed'
    $k1 check test_src/module_test -D bogus 2>&1 | grep -q "unexpected field 'bogus'"
    $k1 test --optimize --no-cache --skip-static test_src/suite1
    $k1 test --debug --no-cache --skip-static test_src/suite1
    $k1_single_thread test --optimize --no-cache test_src/suite1
    if [ -n "$wasmtime" ]; then
        $k1 test --optimize --no-cache --target wasm64-wasi --skip-static test_src/suite1
    fi
}

httpapp() {
    rm -rf examples/httpapp/.k1-out/cache
    $k1 build --no-cache examples/httpapp
    $k1 build examples/httpapp
}

refchess() {
    $k1 test --optimize --no-cache examples/refchess
    if [ -n "$wasmtime" ]; then
        $k1 test --optimize --no-cache --target wasm64-wasi --skip-static examples/refchess
    fi
}

fractal() {
    $k1 run --no-cache examples/fractal > /dev/null
}

klib() {
    $k1 build --no-cache examples/klib
    make -C examples/klib/consumer clean run
}

lanes=()
pids=()
lane() {
    local name=$1
    shift
    ( set -e; start=$SECONDS; "$@"; echo "ok   $name ($((SECONDS - start))s)" ) > $logs/$name.log 2>&1 &
    lanes+=($name)
    pids+=($!)
}

lane unit unit
lane test_src test_src
lane refchess refchess
lane k1bindgen $k1 test --no-cache tools/k1bindgen
lane k1bindgen-expected $k1 test --no-cache --skip-runtime tools/k1bindgen/test
lane uv $k1 test --no-cache modules/uv
lane http $k1 test --no-cache modules/http
lane repl $k1 test --no-cache modules/repl
lane httpapp httpapp
lane sqlite $k1 test --no-cache modules/sqlite
lane dbx $k1 run --no-cache examples/dbx
lane tls $k1 test --no-cache modules/tls
lane profiling $k1 build --no-cache perf/profiling
lane logreport $k1 run --no-cache examples/logreport
lane btree $k1 test --no-cache examples/btree
lane explicit-layout $k1 run --no-cache examples/explicit-layout
lane brotli $k1 run --optimize --no-cache examples/brotli_parity
if [ "$(uname -s)" = Darwin ]; then
    lane gengame $k1 build --no-cache examples/gengame
fi
lane fractal fractal
lane watch-sort $k1 build --no-cache examples/watch-sort
lane watch-memory $k1 build --no-cache examples/watch-memory
lane klib klib
lane reload_test env K1_EXE=$(pwd)/$k1 $k1 run examples/reload_test

set +x
failed=()
for i in "${!pids[@]}"; do
    if wait ${pids[$i]}; then
        tail -n 1 $logs/${lanes[$i]}.log
    else
        failed+=(${lanes[$i]})
    fi
done
for name in "${failed[@]}"; do
    echo "FAIL $name, $logs/$name.log:"
    cat $logs/$name.log
done
[ ${#failed[@]} -eq 0 ]

status=0
git grep --untracked -c nocommit -- '*.rs' '*.c' '*.h' '*.k1' || status=$?
if [ $status -eq 0 ]; then
    echo "Everything passed! But we're failing since there are nocommit messages"
    exit 1
elif [ $status -ne 1 ]; then
    echo "nocommit check failed: git grep exited $status"
    exit 1
fi
