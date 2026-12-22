os := os()
linux-arch := if arch() == "x86_64" { "x86" } else { "arm64" }
linux-bundle := "k1-linux-" + linux-arch
linux-platform := if linux-arch == "x86" { "linux/amd64" } else if linux-arch == "arm64" { "linux/arm64" } else { error("linux-arch is x86 or arm64") }
manylinux := if linux-arch == "x86" { "quay.io/pypa/manylinux_2_34_x86_64@sha256:994ad4b59d4eb3be4b84f177b001ef8d5fea57b81e83b4f9171dfcc4a6d6bdee" } else { "quay.io/pypa/manylinux_2_34_aarch64@sha256:9499a83a7cf5aadb19f1cc97e3c91a26fc9e0dbf364601dd73a35c0fe140887e" }
debian := "docker.io/library/debian:trixie-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0"
image := "ghcr.io/kolemannix/k1"
llvm-release := "llvm-23.1.2-k1-1"
llvm-arch := if linux-arch == "x86" { "x86_64" } else { "arm64" }
llvm-linux-sha256 := if linux-arch == "x86" { "42697626cad3f9a3c8cec23c3bd53540e1503fce2dbc900d017334b9d5ee2b0e" } else { "6c506584a10e254942c34fe09ac173cc629fdf3e4ad90f973237b521a2fab960" }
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
  target/debug/k1 test --no-cache test_src/suite1
  target/debug/k1 test --no-cache --optimize --skip-static test_src/suite1

ts1-wasm:
  make -C modules/core/libs wasm
  just run-frag test --no-cache --target wasm64-wasi --skip-static test_src/suite1
  just run-frag test --optimize --no-cache --target wasm64-wasi --skip-static test_src/suite1

# compressed source view for agents: items, signatures, comments; fn bodies the diff touches in full
map *paths:
  python3 tools/codemap.py {{paths}}

# The fractal demo: same program natively, under wasmtime, and on a canvas
fractal:
  just run-frag run examples/fractal

fractal-wasi:
  make -C modules/core/libs wasm
  just run-frag run -D web examples/fractal

fractal-web:
  make -C modules/core/libs wasm
  just run-frag build -D web examples/fractal
  python3 -m http.server -d examples 8088

# The reference chess engine: perft and search suites natively and under wasmtime
refchess:
  just run-frag test --optimize examples/refchess

refchess-wasm:
  make -C modules/core/libs wasm
  just run-frag test --optimize --target wasm64-wasi examples/refchess

refchess-wasm-web:
  make -C modules/core/libs wasm
  just run-frag build -D web examples/refchess
  cp examples/refchess/.k1-out/refchess examples/refchess/refchess.wasm

refchess-web: refchess-wasm-web
  python3 -m http.server -d examples 8088

refchess-uci:
  just run-frag run --optimize examples/refchess

# Cross-built freestanding k1 library consumed by a C bootstrap, run in docker.
# The clang/ld.lld/llvm-nm binaries here play the CONSUMER's toolchain, not k1's
ts-freestanding:
  make -C modules/core/libs nocrt
  just run-frag build --no-cache examples/freestanding_lib
  llvm/install-llvm/bin/llvm-nm --undefined-only examples/freestanding_lib/.k1-out/freestanding_lib.o | awk '$2 !~ /^k1_platform_/ && $2 !~ /^(memcpy|memmove|memset|memcmp|bcmp)$/' | awk 'END { exit NR != 0 }'
  llvm/install-llvm/bin/clang --target=x86_64-unknown-linux-gnu -ffreestanding -nostdinc -O2 -fno-stack-protector -c examples/freestanding_lib/consumer/consumer.c -o examples/freestanding_lib/.k1-out/consumer.o
  llvm/install-llvm/bin/ld.lld -z separate-loadable-segments examples/freestanding_lib/.k1-out/consumer.o examples/freestanding_lib/.k1-out/freestanding_lib.o modules/core/libs/libk1rt-nocrt.a -o examples/freestanding_lib/.k1-out/consumer_bin
  docker run --rm --platform linux/amd64 -v {{justfile_directory()}}/examples/freestanding_lib/.k1-out:/w alpine:latest /w/consumer_bin | grep -cxE 'k1 sum: 100|103' | grep -x 2

# Dev loop for a reloadable app: rebuild on source change
watch dir:
  watchexec -w {{dir}} -e k1 -- target/debug/k1 build {{dir}}

# The language site: hugo dev server, the full build (wasm demo, measurement data, card examples, hugo), and publishing that build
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

profile-suite1: build-profile
  hyperfine --warmup 100 'K1_HOME=. target/profiling/k1 t --no-cache --skip-runtime test_src/suite1'

profile-stress: build-profile
  python3 perf/gen_stress.py 3600
  hyperfine --warmup 2 'K1_HOME=. target/profiling/k1 c --no-cache perf/stress100'
  K1_HOME=. target/profiling/k1 c --no-cache --chatty perf/stress100 2> perf/latest_stress.txt

# metaprogramming stress: 200 #meta define-soa expansions in one file
profile-soa: build-profile
  hyperfine --warmup 2 'K1_HOME=. target/profiling/k1 c --no-cache perf/soa_x_200.k1'

profile-magic: build-profile
  hyperfine --warmup 1 'K1_HOME=. target/profiling/k1 c --no-cache perf/magic.k1'
  K1_HOME=. target/profiling/k1 c --no-cache --chatty perf/magic.k1 2> perf/latest_magic.txt

valgrind-linux:
  git pull
  cargo build --profile profiling
  valgrind --tool=callgrind --dump-instr=yes --collect-jumps=yes --callgrind-out-file=cg.out target/profiling/k1 c test_src/suite1

bundle:
  just bundle-{{os}}

bundle-macos:
  ./builds/bundle.sh builds/{{bundle-name}}

# glibc 2.34 container (builds/Dockerfile-linux) so the bundle runs on older distros
bundle-linux:
  podman build --platform {{linux-platform}} -t {{linux-bundle}}-build --build-arg BASE={{manylinux}} --build-arg LLVM_URL={{llvm-url}}-linux-{{llvm-arch}}.tar.xz --build-arg LLVM_SHA256={{llvm-linux-sha256}} --build-arg RUST_VERSION=$(rustc --version | cut -d' ' -f2) -f builds/Dockerfile-linux builds
  podman run --platform {{linux-platform}} --rm -v {{justfile_directory()}}:/k1:ro -v {{justfile_directory()}}/builds:/out -v k1-cargo-registry:/root/.cargo/registry -v {{linux-bundle}}-target:/work/target {{linux-bundle}}-build /k1/builds/build_linux.sh builds/{{linux-bundle}}

# Produces the k1 linux base docker image; with k1 installed + c toolchain + cmake
image tag="local":
  podman build --platform {{linux-platform}} --build-arg BASE={{debian}} --build-arg BUNDLE={{linux-bundle}} -t {{image}}:{{tag}} -f builds/Dockerfile-image builds

# Builds the macOS and both Linux bundles from a clean, pushed master, pushes the two-arch image as `tag`, and records it with the bundles in a draft GitHub release `tag` (vYYYY.MM.NN)
release tag title=(trim_start_match(tag, "v") + " alpha build"):
  #!/usr/bin/env bash
  set -euo pipefail
  [ {{os}} = macos ] || { echo "release runs on macOS: it builds the macOS bundle natively and the Linux ones in podman"; exit 1; }
  [ -z "$(git status --porcelain --untracked-files=no)" ] || { echo "tracked changes in the working tree"; exit 1; }
  git fetch origin master
  [ "$(git rev-parse HEAD)" = "$(git rev-parse origin/master)" ] || { echo "HEAD is not origin/master"; exit 1; }
  ! gh release view {{tag}} >/dev/null 2>&1 || { echo "release {{tag}} exists"; exit 1; }
  podman login --get-login ghcr.io >/dev/null || { echo "podman login ghcr.io first: the image is pushed there"; exit 1; }
  just bundle-macos
  for a in x86 arm64; do just linux-arch=$a bundle-linux image {{tag}}-$a; done
  podman manifest create {{image}}:{{tag}} {{image}}:{{tag}}-x86 {{image}}:{{tag}}-arm64
  digest_file=$(mktemp)
  trap 'rm -f "$digest_file"' EXIT
  podman manifest push --digestfile "$digest_file" {{image}}:{{tag}}
  image_digest=$(cat "$digest_file")
  printf -v image_notes '### Container image\n\n`%s`\n\nImmutable digest: `%s@%s`' '{{image}}:{{tag}}' '{{image}}' "$image_digest"
  gh release create {{tag}} --draft --target "$(git rev-parse HEAD)" --title "{{title}}" --generate-notes --notes "$image_notes" builds/k1-macos.tar.gz builds/k1-linux-x86.tar.gz builds/k1-linux-arm64.tar.gz

# After changing llvm/: bump llvm-release, run llvm-macos and llvm-linux for each linux-arch, upload the files from
# builds/ as a release of that name, and set the sha256s

# Builds LLVM in the bundle's base image
llvm-linux:
  podman run --platform {{linux-platform}} --rm -v {{justfile_directory()}}/llvm:/src:ro -v {{justfile_directory()}}/builds:/out {{manylinux}} sh -c 'mkdir /llvm && cd /llvm && cp /src/get_llvm.sh /src/*.patch . && CC=gcc CXX=g++ ./get_llvm.sh && ln -s llvm-config install-llvm/bin/llvm-config-23 && XZ_OPT="-T0 -6" tar -cJf /out/{{llvm-release}}-linux-{{llvm-arch}}.tar.xz install-llvm && sha256sum /out/{{llvm-release}}-linux-{{llvm-arch}}.tar.xz'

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

# Replaces llvm/install-llvm with the release's prebuilt LLVM for this host, in place of building it with llvm/get_llvm.sh
llvm-fetch:
  curl -sSfL -o builds/llvm.tar.xz {{llvm-url}}-{{ if os == "linux" { "linux-" + llvm-arch } else { "macos-arm64" } }}.tar.xz
  echo "{{ if os == "linux" { llvm-linux-sha256 } else { llvm-macos-sha256 } }}  builds/llvm.tar.xz" | shasum -a 256 -c -
  rm -rf llvm/install-llvm && tar -xJf builds/llvm.tar.xz -C llvm && rm builds/llvm.tar.xz

install: bundle
  tar -xzf builds/{{bundle-name}}.tar.gz -C builds
  cd builds/{{bundle-name}} && ./install.sh

install-linux host:
  b=k1-linux-$(ssh {{host}} uname -m | sed 's/x86_64/x86/; s/aarch64/arm64/') && scp builds/$b.tar.gz {{host}}: && ssh {{host}} "tar -xzf $b.tar.gz && cd $b && ./install.sh && cd && rm -rf $b*"

install-modules:
  rsync -a --exclude .k1-out modules/ ~/.k1/modules/

repl +args:
  RUST_BACKTRACE=1 RUST_LOG=info \
    cargo run --features=llvm-sys/prefer-dynamic -- repl {{args}}

server +args:
  RUST_BACKTRACE=1 cargo run --bin k1 -- server {{args}}
