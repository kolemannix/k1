# Third-party notices

k1 is MIT licensed (`LICENSE`). It includes or links the work below, each under its
own license.

## In this repository

| Component | Where | License | Text |
|---|---|---|---|
| libbacktrace | `modules/core/libs/vendor/libbacktrace` | BSD-3-Clause | `LICENSE` there |
| Ryu | `modules/core/libs/ryu` | BSL-1.0 | `LICENSE-Boost` there |
| musl (`fma`, `fmod`) | `modules/core/libs/musl` | MIT | `COPYRIGHT` there |
| ffc (fast_float) | `modules/core/libs/ffc.h`, `modules/core/ffc.h.k1` | MIT | in `ffc.h` |
| Brotli | `modules/brotli` (a k1 port) and `modules/brotli/vendor` | MIT | `vendor/LICENSE` |
| llhttp | `modules/http/vendor` | MIT | `LICENSE` there |
| SDL3 | `modules/sdl3/vendor` | Zlib | `LICENSE.txt` there |
| SQLite | `modules/sqlite/vendor` | public domain | in `sqlite3.c` |
| stb_truetype | `modules/stb/vendor` | MIT or public domain | in `stb_truetype.h` |
| Mbed TLS, TF-PSA-Crypto | `modules/tls/vendor` | Apache-2.0 or GPL-2.0-or-later | `LICENSE` there |
| libuv | `modules/uv/vendor` | MIT | `LICENSE`, `LICENSE-extra` there |
| msgpack-test-suite | `test_src/stdlib/msgpack-test-suite` | MIT | `LICENSE` there |

## Added by a release bundle

| Component | Where | License | Text |
|---|---|---|---|
| LLVM, Clang, LLD | linked into `k1`, `k1lsp`, `k1_test`, `k1bindgen`; headers in `lib/clang` | Apache-2.0 WITH LLVM-exception | `licenses/LLVM.txt` |
| Rust standard library | linked into `k1`, `k1lsp`, `k1_test` | MIT or Apache-2.0 | https://github.com/rust-lang/rust |
| Rust crates | linked into `k1`, `k1lsp`, `k1_test` | per crate | `licenses/rust-crates.txt` |
| glibc | `modules/core/libs/intel64-linux-sysroot` | LGPL-2.1-or-later | `licenses/glibc` there |
| libgcc, libstdc++ | `modules/core/libs/intel64-linux-sysroot` | GPL-3.0-or-later WITH GCC-exception-3.1 | `licenses/libgcc` there |
| Linux kernel headers | `modules/core/libs/intel64-linux-sysroot/usr/include` | GPL-2.0-only WITH Linux-syscall-note | in each header |

The sysroot files are unmodified copies from AlmaLinux 9 packages; `packages` in the
sysroot names the exact versions, whose sources are at https://repo.almalinux.org/vault/.
