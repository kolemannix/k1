os := os()
linux-bundle := "k1-linux-x86"
manylinux := "quay.io/pypa/manylinux_2_34_x86_64@sha256:994ad4b59d4eb3be4b84f177b001ef8d5fea57b81e83b4f9171dfcc4a6d6bdee"
debian := "docker.io/library/debian:trixie-slim@sha256:ab3b3c8c5159eebfca4376430132d53c4d425f869c765ecbe47177a030da575d"
image := "ghcr.io/kolemannix/k1"
llvm-release := "llvm-23.1.2-k1-1"
llvm-linux-sha256 := "42697626cad3f9a3c8cec23c3bd53540e1503fce2dbc900d017334b9d5ee2b0e"
llvm-macos-sha256 := "cda6fb9c2ffe2158fdfdd975ffb0b14032c574038ce593fe394877371c120961"
llvm-url := "https://github.com/kolemannix/k1/releases/download/" + llvm-release + "/" + llvm-release
bundle-name := if os == "linux" {
  linux-bundle
} else if os == "macos" {
  "k1-macos"
} else {
  error("Unsupported OS: " + os)
}
export LLVM_SYS_231_PREFIX := env_var_or_default("LLVM_SYS_231_PREFIX", justfile_directory() + "/llvm/install-llvm")

run-frag +args:
  RUST_BACKTRACE=full RUST_LOG=info cargo run --features=llvm-sys/prefer-dynamic --bin k1 -- {{args}}

# Run the current scratch file; use for writing reproducers or not-yet-working code, then move it to test_src/ when done or fixed
a:
  just run-frag run sandbox

# fastest path to checking compiler correctness; suite1 covers most features.
ts1:
  cargo build --features=llvm-sys/prefer-dynamic --bin k1
  target/debug/k1            --no-cache test test_src/suite1
  target/debug/k1 --optimize --no-cache test --skip-static test_src/suite1

ts1-wasm:
  make -C modules/core/libs wasm
  just run-frag --no-cache --target wasm64-wasi test --skip-static test_src/suite1
  just run-frag --optimize --no-cache --target wasm64-wasi test --skip-static test_src/suite1

# compressed source view for agents: items, signatures, comments; fn bodies the diff touches in full
map *paths:
  python3 tools/codemap.py {{paths}}

# The fractal demo: same program natively, under wasmtime, and on a canvas
fractal:
  just run-frag run examples/fractal

fractal-wasi:
  make -C modules/core/libs wasm
  just run-frag -D web run examples/fractal

fractal-web:
  make -C modules/core/libs wasm
  just run-frag -D web build examples/fractal
  python3 -m http.server -d examples 8088

# The reference chess engine: perft and search suites natively and under wasmtime
refchess:
  just run-frag --optimize test examples/refchess

refchess-wasm:
  make -C modules/core/libs wasm
  just run-frag --optimize --target wasm64-wasi test examples/refchess

refchess-wasm-web:
  make -C modules/core/libs wasm
  just run-frag -D web build examples/refchess
  cp examples/refchess/.k1-out/refchess examples/refchess/refchess.wasm

refchess-web: refchess-wasm-web
  python3 -m http.server -d examples 8088

refchess-uci:
  just run-frag --optimize run examples/refchess

# Cross-built freestanding k1 library consumed by a C bootstrap, run in docker.
# The clang/ld.lld/llvm-nm binaries here play the CONSUMER's toolchain, not k1's
ts-freestanding:
  make -C modules/core/libs nocrt
  just run-frag --no-cache build examples/freestanding_lib
  llvm/install-llvm/bin/llvm-nm --undefined-only examples/freestanding_lib/.k1-out/freestanding_lib.o | awk '$2 !~ /^k1_platform_/ && $2 !~ /^(memcpy|memmove|memset|memcmp|bcmp)$/' | awk 'END { exit NR != 0 }'
  llvm/install-llvm/bin/clang --target=x86_64-unknown-linux-gnu -ffreestanding -nostdinc -O2 -fno-stack-protector -c examples/freestanding_lib/consumer/consumer.c -o examples/freestanding_lib/.k1-out/consumer.o
  llvm/install-llvm/bin/ld.lld -z separate-loadable-segments examples/freestanding_lib/.k1-out/consumer.o examples/freestanding_lib/.k1-out/freestanding_lib.o modules/core/libs/libk1rt-nocrt.a -o examples/freestanding_lib/.k1-out/consumer_bin
  docker run --rm --platform linux/amd64 -v {{justfile_directory()}}/examples/freestanding_lib/.k1-out:/w alpine:latest /w/consumer_bin | grep -cxE 'k1 sum: 100|103' | grep -x 2

# Dev loop for a reloadable app: rebuild on source change
watch dir:
  watchexec -w {{dir}} -e k1 -- target/debug/k1 build {{dir}}

# The language site: hugo dev server, the full build (wasm demo, benchmark data, showcase check, hugo), and publishing that build
site: refchess-wasm-web
  hugo server --source site --port 1313 --buildDrafts --renderToMemory

site-build:
  cargo build --features=llvm-sys/prefer-dynamic --bin k1 --bin k1_test
  site/build.sh

site-deploy: site-build
  npx wrangler deploy

# exhaustive path; notably builds and runs every project in examples
test:
  ./test.sh

lsp:
  cargo build --features lsp --bin lsp

  rm ~/.k1/bin/k1lsp
  cp target/debug/lsp ~/.k1/bin/k1lsp

  just install-modules

build-profile:
  cargo build --profile profiling --bin k1 --features=llvm-sys/force-static

# std/json against simdjson and serde_json on the perf/json corpus
bench-json:
  cargo build --features=llvm-sys/prefer-dynamic --bin k1
  K1=target/debug/k1 content/showcase/benchmarks/json/run.sh

profile-suite1: build-profile
  hyperfine --warmup 100 'K1_HOME=. target/profiling/k1 --no-cache t --skip-runtime test_src/suite1'

profile-stress: build-profile
  python3 perf/gen_stress.py 3600
  hyperfine --warmup 2 'K1_HOME=. target/profiling/k1 --no-cache c perf/stress100'
  K1_HOME=. target/profiling/k1 --no-cache --chatty c perf/stress100 2> perf/latest_stress.txt

# metaprogramming stress: 200 #meta define-soa expansions in one file
profile-soa: build-profile
  hyperfine --warmup 2 'K1_HOME=. target/profiling/k1 --no-cache c perf/soa_x_200.k1'

profile-magic: build-profile
  hyperfine --warmup 1 'K1_HOME=. target/profiling/k1 --no-cache c perf/magic.k1'
  K1_HOME=. target/profiling/k1 --no-cache --chatty c perf/magic.k1 2> perf/latest_magic.txt

valgrind-linux:
  git pull
  cargo build --profile profiling
  valgrind --tool=callgrind --dump-instr=yes --collect-jumps=yes --callgrind-out-file=cg.out target/profiling/k1 c test_src/suite1

bundle:
  just bundle-{{os}}

bundle-macos: linux-sysroot
  ./builds/bundle.sh builds/{{bundle-name}}

# glibc 2.34 container (builds/Dockerfile-linux) so the bundle runs on older distros
bundle-linux:
  podman build --platform linux/amd64 -t k1-linux-build --build-arg BASE={{manylinux}} --build-arg LLVM_URL={{llvm-url}} --build-arg LLVM_SHA256={{llvm-linux-sha256}} --build-arg RUST_VERSION=$(rustc --version | cut -d' ' -f2) -f builds/Dockerfile-linux builds
  podman run --platform linux/amd64 --rm -v {{justfile_directory()}}:/k1:ro -v {{justfile_directory()}}/builds:/out -v k1-cargo-registry:/root/.cargo/registry -v k1-linux-target:/work/target k1-linux-build /k1/builds/build_linux.sh builds/{{linux-bundle}}

# The bundle-linux tarball installed at /opt/k1 on a bare Debian, for CI and Linux builds
image tag="local":
  podman build --platform linux/amd64 --build-arg BASE={{debian}} --build-arg BUNDLE={{linux-bundle}} -t {{image}}:{{tag}} -f builds/Dockerfile-image builds

# What linking and compiling C for intel64-linux needs, copied out of the glibc 2.34 image
linux-sysroot:
  podman run --platform linux/amd64 --rm -v {{justfile_directory()}}/builds:/builds:ro -v {{justfile_directory()}}/modules/core/libs:/out {{manylinux}} /builds/linux_sysroot.sh /out/intel64-linux-sysroot

# Builds both bundles from a clean, pushed master, pushes the image as `tag`, and uploads the bundles as a draft GitHub release `tag` (vYYYY.MM.NN)
release tag title=(trim_start_match(tag, "v") + " alpha build"):
  #!/usr/bin/env bash
  set -euo pipefail
  [ {{os}} = macos ] || { echo "release runs on macOS: it builds the macOS bundle natively and the Linux one in podman"; exit 1; }
  [ -z "$(git status --porcelain --untracked-files=no)" ] || { echo "tracked changes in the working tree"; exit 1; }
  git fetch origin master
  [ "$(git rev-parse HEAD)" = "$(git rev-parse origin/master)" ] || { echo "HEAD is not origin/master"; exit 1; }
  ! gh release view {{tag}} >/dev/null 2>&1 || { echo "release {{tag}} exists"; exit 1; }
  podman login --get-login ghcr.io >/dev/null || { echo "podman login ghcr.io first: the image is pushed there"; exit 1; }
  just bundle-macos
  just bundle-linux
  just image {{tag}}
  podman push {{image}}:{{tag}}
  gh release create {{tag}} --draft --target "$(git rev-parse HEAD)" --title "{{title}}" --generate-notes builds/k1-macos.tar.gz builds/{{linux-bundle}}.tar.gz

# After changing llvm/: bump llvm-release, run llvm-linux and llvm-macos, upload both files from builds/ as a
# release of that name, and set the two sha256s

# Builds LLVM in the bundle's base image
llvm-linux:
  podman run --platform linux/amd64 --rm -v {{justfile_directory()}}/llvm:/src:ro -v {{justfile_directory()}}/builds:/out {{manylinux}} sh -c 'mkdir /llvm && cd /llvm && cp /src/get_llvm.sh /src/*.patch . && CC=gcc CXX=g++ ./get_llvm.sh && ln -s llvm-config install-llvm/bin/llvm-config-23 && XZ_OPT="-T0 -6" tar -cJf /out/{{llvm-release}}-linux-x86_64.tar.xz install-llvm && sha256sum /out/{{llvm-release}}-linux-x86_64.tar.xz'

llvm-macos:
  #!/usr/bin/env bash
  set -euxo pipefail
  out={{justfile_directory()}}/builds/{{llvm-release}}-macos-arm64.tar.xz
  work=$(mktemp -d)
  cp llvm/get_llvm.sh llvm/*.patch "$work" && cd "$work"
  ./get_llvm.sh -DCMAKE_OSX_DEPLOYMENT_TARGET=15.0 -DCMAKE_OSX_ARCHITECTURES=arm64
  ln -s llvm-config install-llvm/bin/llvm-config-23
  tar -cf - install-llvm | xz -T0 -6 > "$out"
  rm -rf "$work"
  shasum -a 256 "$out"

# Replaces llvm/install-llvm with the release's prebuilt LLVM, in place of building it with llvm/get_llvm.sh
llvm-fetch-macos:
  curl -sSfL -o builds/llvm.tar.xz {{llvm-url}}-macos-arm64.tar.xz
  echo "{{llvm-macos-sha256}}  builds/llvm.tar.xz" | shasum -a 256 -c -
  rm -rf llvm/install-llvm && tar -xJf builds/llvm.tar.xz -C llvm && rm builds/llvm.tar.xz

install: bundle
  tar -xzf builds/{{bundle-name}}.tar.gz -C builds
  cd builds/{{bundle-name}} && ./install.sh

install-linux host:
  scp builds/{{linux-bundle}}.tar.gz {{host}}:
  ssh {{host}} 'tar -xzf {{linux-bundle}}.tar.gz && cd {{linux-bundle}} && ./install.sh && cd && rm -rf {{linux-bundle}}*'

install-modules:
  rsync -a --exclude .k1-out modules/ ~/.k1/modules/

repl +args:
  RUST_BACKTRACE=1 RUST_LOG=info \
    cargo run --features=llvm-sys/prefer-dynamic -- repl {{args}}

server +args:
  RUST_BACKTRACE=1 cargo run --bin k1 -- server {{args}}
