---
title: Installing k1
description: Install k1 with one line, or build it from source.
---

Run the following command; [read the script first] if that is your thing.

```bash
curl -fsSL https://k1lang.org/install.sh | sh
```

This will put the compiler, language server, and module library under `~/.k1`.

Set `K1_VERSION` to a release tag, like `v2026.09.01`, to install that release instead of the latest.

As of `v0.1.0`, here is approximately what you get:

```sh
├── bin
│   ├── k1
│   ├── k1_test
│   ├── k1bindgen
│   └── k1lsp
├── lib
│   └── clang
├── modules
│   ├── brotli
│   ├── core
│   ├── freetype
│   ├── harfbuzz
│   ├── http
│   ├── sdl3
│   ├── sqlite
│   ├── stb
│   ├── std
│   └── uv
```

```bash
k1 run examples/refchess
```
