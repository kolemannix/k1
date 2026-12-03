<p align="center">
  <a href="https://k1lang.org">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="site/static/mark/k1-banner-dark.svg">
      <img src="site/static/mark/k1-banner-light.svg" alt="k1: a very good programming language" width="720">
    </picture>
  </a>
</p>

<p align="center">
  <a href="https://k1lang.org">k1lang.org</a>
</p>

<p align="center">
  <a href="https://k1lang.org/#install">Get k1</a>&nbsp;&nbsp;&nbsp;&nbsp;
  <a href="https://k1lang.org/tenets/">Read the tenets</a>&nbsp;&nbsp;&nbsp;&nbsp;
  <a href="https://discord.gg/3NazSTsUw">Come hang out on Discord</a>
</p>

high performance, best-in-class compile times, unrivaled metaprogramming, one-line reflection, machine-optimal algebraic data types with pattern matching, automatic portable SIMD, ad-hoc polymorphism, extensible syntax, real generics, fully programmable builds, powerful control flow (`never` type, `defer`), precise and convenient memory management, C in, C out, and no runtime

## Get k1

Run the following command; [read the script first](https://k1lang.org/install.sh) if that is your thing. This will put the compiler, language server, and module library under `~/.k1`.

```bash
curl -fsSL https://k1lang.org/install.sh | sh
```

## Status

I'm building commercial applications in k1, and have prototyped native games, and desktop apps. It's highly usable, fast, and enjoyable.

Some of the std code, and the included `modules`, are more AI-assisted than I'd like. It's an incredibly useful scaffolding technique, but ultimately
in the long term, antithetical to the project. I'd love community support and help to build out the ecosystem with craft and care.

Consider joining me in making it even better and building software with it.

## [Tenets](https://k1lang.org/tenets/)

1. Programming is worth doing
2. Provide the programmer power and control; do not take it away
3. Compile fast
4. Run fast
5. Metaprogramming should be the same as programming
6. data is just data
7. No forced abstractions, no forced costs
8. Abilities, not inheritance
9. You can just do things

## Contributing setup

To build from source, you'll want Rust (via [`rustup`](https://rustup.rs)), [`just`](https://github.com/casey/just#installation), cmake, clang,
and k1's own LLVM 23 build. It carries a compile-speed patch and provides the static `libclang.a` that `k1bindgen` links. Build it once with
[llvm/get_llvm.sh](llvm/get_llvm.sh), which installs into `llvm/install-llvm`, where the Justfile looks by default:

```bash
(cd llvm && ./get_llvm.sh)
```

`just ts1` builds the dev compiler and runs the fast test suite. To install the release compiler, language server and `modules` to `~/.k1`, run the command below. On Linux it builds the release bundle in a glibc 2.34 [podman](https://podman.io) container, with its own LLVM build inside the image, so the result runs on any distro since 2021:

```bash
just install
```

As the install command suggests, you'll want to add `~/.k1/bin` to your `PATH`.

To smoke test your installation:

```bash
# Check out the available commands
k1
# Run a simple program
k1 run <(echo 'fn main(): i32 { println("hello k1!"); 0 }')
```

There is a [neovim plugin](https://github.com/kolemannix/k1.nvim) as well as a VSCode extension located here in the repo
inside [tools/vscode-k1](tools/vscode-k1).

For now, the language server support really helps bridge the complete lack of documentation, just let your editor teach you the language!

[MIT license](LICENSE)
