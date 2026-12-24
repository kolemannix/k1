# k1bindgen

Writes a K1 binding for a C header, using libclang. Its arguments are the fields of
`bindgen-args` in `k1bindgen.k1`; `modules/stb/build.k1` has the smallest real call.

## Known bugs

- **`static inline` functions are bound as externs.** They have no symbol, so a call
  type-checks and then fails to link. `modules/sdl3/c.k1` has 15 (`SDL_PointInRect`,
  `SDL_RectEmpty`, ...). Fix: give `visit-root`'s `:FunctionDecl` arm the
  `getCursorLinkage(current) is :External` check its `:VarDecl` arm has; regenerate sdl3.
- **Anonymous enum constants are dropped.** `enum { X = 1 };` emits nothing. stb lacks
  `STBTT_vmove/vline/vcurve/vcubic`, uv lacks `UV_PIPE_NO_TRUNCATE` and
  `UV_THREAD_PRIORITY_*`, freetype lacks all of `FT_Err_*`. Fix: `append-enum` writes each
  member of an anonymous enum as a constant of the enum's integer type; regenerate the three.
- **Enum members that repeat a value are dropped.** K1 rejects duplicate tag values, so the
  later name disappears: sdl3 has no `PIXELFORMAT_RGBA32`. Fix: write each one after the type
  as `let <name>: <enum> = :<first member with that value>`.
- **`va_list` is `ptr` everywhere.** Right for a parameter. As a struct field it is 24 bytes on
  x86-64 Linux and 32 on arm64 Linux, and the layout check trusts clang's size for it. Fix:
  `ptr` only when clang says 8 bytes, as the `long double` arm does; parameters keep `ptr`.
- **System typedefs outside the built-in table dangle.** `time_t f(void);` binds as
  `): time_t`, which fails with `Type 'time_t' not found`; likewise `off_t`, `pid_t`, `uid_t`,
  `socklen_t`. uv works around it with `-opaque=uv_pid_t`, so `os_getpid()` returns an
  `opaque[4, 4]`. Mapping each to the host's scalar would fix the error, but several differ by
  OS (`mode_t` is 16 bits on macOS, 32 on Linux), so it waits on the next item.
- **A binding bakes in the host it was generated on.** clang reads the host's headers and the
  file is checked in for every target. uv's macOS binding has `UV_EAGAIN = -35` (Linux: -11)
  and `sem` as `opaque[4, 4]` (glibc's `sem_t` is 32 bytes); `long double` maps to `f64`
  because the Mac's is 8 bytes; uv's setup picks `-opaque=uv_barrier_t` from the build target
  while clang parses host headers. `c-layouts` cannot see any of it: its numbers come from the
  same parse. Open choice: bindings are per host and a cross build needs a native setup;
  setup passes `--target` and a sysroot; or one binding per OS is checked in.
- **With `-include`, an enum's members are filtered by name.** The enum comes out empty unless
  every member is listed too (tls lists `MBEDTLS_MD_NONE` and the rest by hand), and a kept
  definition that refers to an excluded name dangles. Fix: members follow their enum, and
  `-exclude` can still drop one.
- **A typedef'd array parameter loses its element typedef.** `typedef size_t sizes[2];
  void f(sizes s);` binds `s: ?*u64` where `?*size` is meant. Same ABI.

## Todo

- **Bitfields, the rest.** Unsigned bitfields bind as `$std/deftype/bitfield` units named
  `<record>-bits-<n>`, so such a binding needs std; `-opaque=<record>` opts a record out. Still
  an error and an opaque blob: a signed field wider than one bit (the macro's getters are
  unsigned), a bitfield in a union or an anonymous record, and one that crosses its type's
  unit under `packed`. Unnamed bits and gaps come out as `pad-<bit>` members with accessors; an
  unnamed member in the macro would drop them. An enum-typed field reads as its integer.
- **Layouts K1 cannot spell bind opaque** ("layout is neither natural nor packed"): an
  over-aligned field or record, `#pragma pack(2)` and wider, a bitfield whose declared type
  alone sets the record's alignment (`char tag; unsigned f : 3;` is 4 bytes, aligned to 4), a
  `: 0` that leaves a gap between units, and a flexible array member aligned wider than the
  rest of its struct (K1 gives `array[t, 0]` alignment 1). An `@align` annotation would cover
  the first three, explicit padding fields the gap.
- **C11 anonymous members.** `struct s { int tag; union { int a; float b; }; };` is an error
  and an opaque blob. It could bind a synthesized member, `anon0: union { .. }`, read as
  `x.anon0.a`.
- **Type macro constants the way C does.** Every integer macro is `i64`, so `dbx.k1` writes
  `ROW.low[i32]`, `BUSY.low[i32]`, `UTF8.low[u8]`, and `sdl3/ext.k1` restates flag macros by
  hand. C's rule: no suffix is `i32` (wider when the value needs it), `u` is `u32`, `l`/`ll`
  is `i64`, `ul`/`ull` is `u64`. Changes every binding and the casts at its use sites.
- **`-opaque=<typedef>` should hide the record it names.** uv pairs each of 28
  `-opaque=uv_x_t` lines with `-exclude=uv_x_s$` to keep the private struct out. With that,
  the pairs go, and so does the `$` suffix in `should-include-name`, which only uv uses.
- **Delete `-prelude-file`.** Its one user is uv's five `@expose use` lines, which work in the
  `ns libuv {}` block of the hand-written `uv.k1`.
- **Generate `libclang_manual.k1` with the tool.** It is about 1,500 hand-written lines and
  has drifted from the pinned header. Needs the system-typedef bug fixed
  (`clang_getFileTime` returns `time_t`); a small hand file keeps
  `impl to-string for CXString` and `tu-flag`.
- **Logging.** `log-level` is never set, so `debug(..)` only builds strings. Delete it, or add
  `-verbose`. The older plan: lazy messages, push/pop verbosity, tags to switch on and off
  (`struct`, `enum`, `root`), then move it to std.
- **Layout asserts that all check something, and get run.** An assert on
  `alias x = <named type>` repeats that type's own; one on a pointer alias is always
  `(8, 8, [])`. No `test.sh` lane runs the `c-layouts` test of stb, sdl3, harfbuzz or
  freetype. Written as module-level `#static types/assert-layout[..]` lines they would run on
  every compile, and the fixture lane would not need `--skip-runtime`.
- **A `test.sh` lane that regenerates the vendored bindings and diffs them.** A bindgen change
  reruns no module setup, so both bindgen lanes can pass while a consumer's next regeneration
  differs. It takes about a second for stb, http, sdl3, sqlite, tls and uv; harfbuzz and
  freetype read brew's headers. The arguments live in each module's `fn setup` and would need
  exposing.
- **Output polish, with the next regeneration of every binding.** A function type with no
  parameters prints as `fn(`, a blank line, `)`; each `assert-layout` offset list ends `, ]`;
  `use types/assert-layout` is written even with no asserts.
