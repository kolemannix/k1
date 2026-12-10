LLM-maintained K1 notes; fix wrong lines on sight. Read `k1-syntax-basics.md` first.

# K1 Advanced Surfaces

## Compile-time values
- `#static e` runs `e` in the VM. Literal types: `let a: 42 = #static 40 + 2`,
  `'c'`, `3.14`, `"hi"`. `.from-static()` returns to a runtime value.
- Baked values (`#static`, global initializers) may hold `*fn` pointers: a table
  built at compile time links in every function it points to.
- `fn f[i: static int](x: int)`, called `f[3](x)` or `f[type-of(three)](x)`
  (`let three: static int = 3`). A static param's name is its value in expressions.
- `#if c { } else { }` as statement or expression; `#for xs { }` unrolls.
- `#if k1/platform` is the target even in static code, which runs on
  `k1/host-platform`. OS-specific code reachable from both uses
  `k1/select-os(macos = fn. ..., linux = fn. ...)`: the unselected arm never links.
- `#type e` turns a `types/type-id` into a type.

## Context params
```k1
fn add-tracked(context hist: *list[string])(x: int, y: int): int
add-tracked(context history)(1, 2)                    // explicit
let(context) history: *list[string] = mem/new([])     // or implicit from scope
fn greet[w: writer](context out: w)(name: string)
let(context(impl writer)) out: *string-builder = sb.&  // ability-keyed
```
- An ability-keyed var is the only kind that solves an ability-constrained param
  during inference, and it is authoritative (conflict with other args is an error;
  pass the context explicitly). Its declared type must implement the ability
  itself, so ref-implemented writers need a ref binding. It also registers under
  its concrete type. Several abilities: most keys hit wins; ties are ambiguous.
- A context param can't be `some fn`: its type comes from its own arg.
- A context writer is a region's sink (html components, `html/markup`, macro
  output, which reaches it as `core/get-context-writer()` instead of assuming the
  caller's name, the `code-builder` a generator's emit fns share as `context cb`);
  a writer a call writes to (`print-to`, `format-uint`, adapters) is a plain param.

## Metaprogramming: `code`
- `code = { text: string, spans: list[code-span{start, len, source: u64}] }`;
  text without a span is sourceless. Errors in spanned bytes point at the original
  source; sourceless ones stay in the generated file with a note naming the call.
- A string literal (either quote, holes or not) whose expected type is `code`
  elaborates as `code`: literal parts keep spans, `code`, `code-token` and
  `span[code-token]` holes splice with spans, other holes print sourceless. `.fmt` works too. Ascribe when nothing expects it:
  `` `1 + 2`: code ``. A string *value* is a type error in `code` position; wrap it
  with `code/from-string(s)` (no alloc). `code` has no `print`; `.text` is the escape.
- Escapes resolve before emission: `\n` emits a newline; `\\n` emits an escape.
  Emit `\$` for holes the generated code should interpolate. `meta/str-lit(s)`
  quotes any string as a K1 literal.
- `\ stmt` quotes a parsed statement as `code`; `\{ ... }` quotes a brace group
  that only has to lex (text is the inside).
- `code-builder` (one buffer, no per-part alloc): `cb.write(tmpl, ...)`/`writeln`,
  `cb.write(s)` (sourceless), `write-code(c)`, `write-token(t)`,
  `write-tokens(ts)` (restores spacing), `write-spanned(text, source)`, `line(c)`,
  `block(h, fn[cb]. ...)`, `block-close(h, close, fn[cb]. ...)`,
  writer `join`/`join-with`, `indent`/`dedent`, `build()` (no copy).
  Every `code`-typed template costs its own builder: in hot emitters prefer
  `cb.writeln(...)` over `cb.line("...")`.
- Emit conditions with explicit parens (`(not a) and b`).
- `#debug name(...)`, `#debug $name(...)` and `#debug #meta ...` write every
  expansion made while evaluating the marked expression to `.k1-out/generated/`
  and name each in an info diagnostic at the call, with the typed result for
  an expression; speculative inference evals report nothing.
  An emitted file's header names the macro or `#meta`
  block, the call site, the enclosing function with its type args, and the
  macro's static args. `#debug macro` does not parse.

## `#meta`, macros, `pre`
```k1
#meta "let n: u64 = 255"                 // definition-level; body yields code
#meta pre/make-point("my-point")
macro debug(e: code) { #if build-debug "log/debug($e)" else "" }   // returns code implicitly
debug(expensive())                        // expression call site
$pre/make-point(my-point)                 // definition-level macro call; `$` adjacent to name
$routes(route) { get home "/" }           // a brace group on a `$` call's line is its last arg, quoted
let page = $html/markup { <p>"hi"</p> }   // `$` works in expressions too; parens optional before a group
ns pre { macro make-point(name: code) { "type $name = { x: i32, y: i32 }" } }
```
- Macro params: `code` gets the argument's source and span; `span[code-token]`
  gets it lexed; any other type is evaluated statically. Every param is annotated.
  Unused params don't warn. Macros are not values; self-recursive expansion errors.
  Hygiene is emitting fully qualified names (`http/llhttp/method`), by design: no
  definition-site resolution, and caller-side shadowing is not a caveat.
- Expression macros expand at typecheck: define them in the same module or
  upstream. Definition-level `$`/`#meta` run early: the macro or fn lives in `ns pre`
  or upstream. Their static args see the module's types, globals, abilities, impls
  and namespaces from any file in any order (an `#if`'d one only after it), and the
  output of the metaprograms above them. Looking up an ability declares all its impls,
  so their headers name only types that exist by then (emitted above the lookup). Fns
  they call come from `ns pre` or upstream. Output may contain more `#meta`/`$`
  (expanded in order) or `macro` defs (binds a static arg once per ns: `define-scaled`
  in `test_src/suite1/test_meta.k1`).
- `meta/eval[t](expr: code): t` evaluates code at the call site while the macro
  runs, `t` written or taken from the expected type: a static arg asked for mid-run,
  in the macro or a fn it calls, by `#static`'s rules.
  `meta/try-eval[t](expr: code): result[t, string]` is the same, with any failure as
  `:err`: fold what's known, emit a runtime call otherwise. `meta/type-of(expr: code)`
  is `meta/eval("type-of($expr)")`, a `types/type-id`, and `expr` may name a runtime
  local since the operand never runs; `types/id-from-code(type-expr: code)` does the
  same for a spelled type: ask with these, answer with emission. Other
  compile-time code gets an error. They have no runtime form: a call in runtime code
  is a compile error. An argument that is a type takes a type param, `macro m[t]()`
  with `types/id[t]`, and no eval; tokens that only form a type inside the macro:
  `content/showcase/examples/macro_record.k1`.
- Compile-time code reads only static values: in `#static`, `#if` and static args a
  runtime local from outside the body is an error ("'n' is a runtime value"), but not
  globals, static lets or the body's own locals. `type-of(x)` is x's type in type
  position and its `types/type-id` in expression position; either way x is only
  typechecked, never run, so it reads runtime locals: `#if type-of(n) == types/id[int]`.
- Macros, `#static`, `#meta`, `#if` and static match never run in the generic pass: the
  result takes its expected type. With none, a discarded one (a statement, `let _`, `defer`, or
  the body of `while`, `for`, `loop` or a no-else `if`) is `{}`, and any other use is an
  error, so a variable holding one needs a type (`let s: stmt[t] = query[t](...)`). The
  code is checked once per specialization.
- `code-token = { kind: ident|number|string|char|punct, text, source, spacing:
  none|inline|newline, parts }`; keywords are `ident`; a string literal is one
  token whose `parts` are `:text { value (cooked), source }` and
  `:expr { tokens, spec, source }`. `tok.fail(msg)` errors at the token.
  `token-cursor` (`expect`, `expect-ident`, `eat-until-close`) walks them.
- Worked examples: `std/html` (`$html/write { <p class=$c>$t</p> }` writes to
  the context writer, `$html/markup { ... }` binds one and returns a `dom/node`;
  tag structure checked at compile time; `attr=${value}` values: `bool` on boolean
  attrs emits bare/nothing, `opt` omits on `:none`), `std/deftype`.
- `std/deftype` macros share one shape, `$std/deftype/kind(name) { members }`: the
  head is `name` or `name(uint-type)` (smallest fit when unnamed), members are
  `name` or `name = expr`, each value run by `meta/eval`.
  - `string-enum(status(u8)) { new = "New", pending }`: the enum, `to-value`,
    `from-value`, `members`, `print`, `from-string`.
  - `flags(init(u32)) { audio = 0x10, video, media = audio | video }`: `{ bits: u32 }`,
    a constant per member (a value is a mask and sees the members above it; a bare
    one takes the next free bit), `bitwise`, `print`, and `init/flag`, the enum of
    single-bit members tagged by bit index (`init/flag/members`), with `has(flag)`, `with(flag, is-on)`,
    `has-any(mask)`, `has-all(mask)`, `from-flag`, `from-bits`. `x | .{ ... }` is
    still struct update.
  - `bitfield(ship(u16)) { shielded, sector-id = 5 }`: `{ bits: u16 }`, a value is a
    bit width (bare is one bit, a `bool`), `get-x`, `with-x`, `x-mask`, `print`.
  - `flag-sum(shape(u8), [rounded, even]) { circle({ r: i32 }) = [rounded], dot }`:
    a sum whose tag packs the flags, a predicate per flag, and per flag the subtype
    `shape-rounded` with `as-rounded`, `as-shape` and, when layouts match, `view-rounded`.
- `std/html/dom`: `node` tree, one fn per tag taking `span[node]` (`:attr` entries
  are attributes). A template's `${value}` (or `$name`) goes in as markup when its type
  implements `dom/to-node` (`node` does), escaped text otherwise. Tag names
  collide with locals and the `div` ability: `use std/html/dom as h`.

## Reflection and type synthesis
- `types/id[t]` -> `type-id`: `.name() .schema() .instance-info() .size() .stride()
  .align() .info()`. `types/size[t]`/`stride`/`align` fold to constants. No-layout
  types (never, ZST, abstract) report size 0, align 1.
- Schemas are sums: `:struct .{ fields, packed }`, `:union .{ fields }`,
  `:reference`, `:either`, `:array`, `:function`, `:int(_)`, ...
- `id.impl-of[iterable[item = int]]()` -> `?impl-info` `{ kind, args }`: what
  `iterable@(t)` resolves to for exactly `t`, deriving or instantiating it.
  `kind` is `:direct`, `:blanket` or `:compiler` (derived, no impl block); `args`
  names each impl param's type; a given impl param must match. Runs only in the
  VM: runtime code wraps it in `#static`.
- A bare generic name is a type: `types/id[list]` is `list[t]`; instances report it
  as parent (`types/instance-info[list[int]]`, `.is-instance-of[list]`; `.elem-of[list]` is
  `:some` its first arg).
- Fn member types: a fn name in type position is its `type-of(do-it)`, displayed
  `fn do-it` (schema `:named-function .{ function-type-id, param-names }`):
  `do-it.return`, `do-it.arg-name`. A fn type has `.return` and positional
  `.param-0` (spelling provisional).
- Synthesis: `types/make-struct(:struct|:union|:packed, [types/field[i64]("x")])`,
  `make-either(tag-type: ?type-id, variants)` / `make-either-default`
  (`variant-data[t]("a")`, `variant-empty("b")`; a variant's `tag` is `:none`,
  `:some int-value` or `:null`), `make-reference`, `make-array`,
  `make-fn`, `make-instance`. Use with `type(alias) p = #type types/make-...`.
  On a struct, packed or union `id`, keeping its kind: `id.map-struct(fn t. ...)`
  remaps each field's type, `id.remove-fields(["a"])` drops fields (an absent name
  crashes), `id.combine-structs(b)` appends b's fields (kinds must match, a shared
  name must agree in type). Type-param forms: `types/remove-fields[t](names)`,
  `types/combine-structs[a, b]()`. A generic type's `#type` runs once at definition:
  `type c[t] = #type types/id[{ a: t }].map-struct(...)` substitutes per instance, but
  a bare param (`types/id[t].map-struct(...)`) has no fields yet and crashes.

## dyn
`dyn[ability[params bound]]` = `{ table: { fn ptr per dispatchable fn }, state: ptr }`.
`r.to-dyn[source[t = u8]]` from `*s` (no alloc), from a value it allocates first;
`let d: dyn[...] = r.to-dyn()`. Dispatches defaults, overrides, by-value receivers
(thunk), and self-free fns (no state passed). Excluded per fn: self outside the
receiver, own type params, context params. No dispatchable fns = no dyn type. Its
state pointer means a dyn can't cross `#static` into a runtime constant.

## Layout
- `opaque[size, align]`. `union { a: u32, f: f32 }`: a literal sets at most one
  member, `.{}` is fully uninit. `packed { tag: u8, v: u64 }`: align 1, no padding;
  `.&` of a field warns. `types/assert-layout[t](size, align, [offsets])`.
- `let(returned) r: t = ...` names the return slot (RVO).
- A by-value aggregate argument is a snapshot taken where it is evaluated:
  `f(p.*, bump(p))` and `f(s, s.&)` see the value from before the write. The sret
  slot never aliases an argument. Not yet true of vector builtins: a bare variable
  operand is read when the op runs, so `v + bump(v.&)` sees the write.
- A param is not a place: no assignment, no implicit address (`p.push(x)` and
  passing `p` for a `*t` are errors). A written `p.&` is its address for the call
  only, for reading: it may be the caller's storage, a temporary or constant data,
  so writing through it or keeping it past the call is undefined.

## Globals and fn modifiers
- `let g = 1` immutable global; `let(mutable, tls, extern("sym")) ...`, at most one
  of `extern`/`export`, each with an optional symbol name. An `extern` global has no
  initializer and takes its library from the enclosing `ns(lib("foo"))`.
- `fn(inline)`: body copied at every direct call, all modes and the VM; needs a
  body; inline-only cycles error; rejected in reloadable namespaces.
  `fn(cold)` (diverging fns already are): never IR-inlined, LLVM `cold`.
  `fn(noinline)`: the out-of-line half of a fast path.
- `fn(extern)` / `fn(extern("sym"))` declares FFI; provider via `ns(lib("foo"))`
  (whole ns, openings must agree) or `fn(extern, lib("foo"))`.
- A variadic C fn ends in `c-varargs` (`use core/c-varargs`), which is also legal last
  in fn pointer types: `fcntl(fd: c-int, cmd: c-int, c-varargs): c-int`. The call
  passes one struct whose fields are the extra args in order, `.{}` for none, each
  already C-promoted (physically a 32/64-bit integer, f64 or pointer, so i32 enums
  pass too): `fcntl(fd, F_SETFL, .{ flags })`.
- `fn(export)` / `fn(export("sym"))`: concrete, non-ability, with body; duplicate
  symbols error.

## Modules and build.k1
- A dir with `build.k1` (may be empty) is a module: every `.k1` under it, minus
  folders it ignores, submodule and dependency folders, folders with their own
  `build.k1`, and dot-folders. A lone file is a program; file names mean nothing.
  `build.k1` compiles on the host against core+std only. All entry points are
  optional and take their parameter only when they use it:
  - `fn build(req: k1/build-request): k1/build-config`, primary only:
    `req.default`, `req.host`, `req.editor`; reads the program's own params.
    `cpu`/`features` `""` = target default; `b.no-std = true` drops std.
  - `fn editor(req): k1/editor-settings`, primary, editor compiles
    (`test-on-check`, `show-test-output`, `check-on-save`,
    `check-debounce-ms`, `0` = server default).
  - `fn module()` / `fn module(b: k1/build-config)` returns data (`k1/module` in
    builtin.k1): `.0 | .{ library = true, depend = ["sqlite", "./deps/dbx"],
    submodules = [.{ dir = "web", depend = ["store"] }], ignore = ["attic"],
    link = [.{ name = "uv", link-type = :static }], link-args, setup-inputs,
    setup-outputs, configure }`.
  - `fn setup()` / `fn setup(ctx: k1/setup-ctx)` declares setup; runs on the
    host, cwd = module dir, when `setup-outputs` are missing or stale against
    `setup-inputs`, `build.k1`, params and target; failure leaves no stamp;
    editor compiles skip it while that `build.k1` is unsaved. All setups finish
    before program source is read.
- `depend`: `/`, `./`, `../` is a folder relative to that `build.k1`; a bare name
  is the library the program chose by that name, else `$K1_HOME/modules/<name>`.
  A library is named for its folder; one name with two folders errors. A module
  sees core, std, its submodules and its own `depend`, never transitive deps, so
  macro output naming a library needs the caller to depend on it.
- A submodule is a folder of the module's own code compiled separately, keyed
  `app/dir` and written `dir/...` in the owner. It sees core, std and its
  `depend` (sibling submodules first, then libraries), never its owner; it has no
  `build.k1`, no nesting, and `k1/module-dir()` is its own folder. `k1 test` runs
  the program's and its submodules' tests; the CLI given a submodule folder works
  on the owner.
- Params: `let params: { f: t } = k1/module-params(defaults)` in a module's
  `build.k1`. The program's `configure` is a backtick literal keyed by library
  name (`.{ http = .{ tlog = ${b.optimize} } }`), each value merged over that
  library's defaults; only the program configures, and never itself. `-D f`,
  `-D f=expr`, `-D http.tlog=false` merge last, as one more configure literal
  (no module = the program, no `=expr` = `true`). The program's own are final
  before its `fn build`; a library's after all manifests run (readable in
  `fn setup`, not `fn module`). Program code reads `params.f` inside the
  module, `y/params.f` elsewhere.
- Plan cached in `.k1-out/cache/plan-*`. The editor compiles the nearest
  `build.k1` at or below the workspace root whose module holds the file, else the
  file alone.
- Host facts: `b.target`, `ctx.build.target`, `k1/host-platform.dylib-ext()`.
  `k1/module-dir()` is the dir of the module whose namespace compiles the call
  (all macro output counts as the caller's).
- A `library = true` primary emits `lib<name>.{dylib,so}` and a fat `lib<name>.a` exposing
  only exports (`examples/klib`). `k1 run` rejects it; `k1 test` accepts it.

## Concurrency
- Atomics are ops on ordinary memory (`core/atomic.k1`): `load store xchg
  fetch-add/sub/and/or/xor/min/max cmpxchg cmpxchg-weak fence`;
  `cmpxchg` returns `{ prev, ok }`. Integer-sized scalars (`ptr` for non-arith).
  Orderings (`:relaxed :acquire :release :acq-rel :seq-cst`) must be literals;
  `atomic/cell[t]` matches over a runtime one.
- `std/thread/task[t]`: `task/spawn(fn[x]. work(x)).join()`; raw
  `thread/start`/`join` over `*fn(*t) -> ptr`.

## Stdlib notes
- `std/files` (posix, works in `#static`): `read-to-string write-entire-file
  list-dir make-dir link rename remove remove-dir` return `result[_, files/error]`
  (`not-found()`, `already-exists()`); `exists` is a bool.
- `std/fd`: `read read-all write-all open-to-read open-to-write close file-size pipe
  poll-readable` and `reader` over `core/platform/io/file-handle`; single `write`
  stays in `core/platform/io`.
- `std/hash`: a type implements `hash-to[h: hasher](self, *h)`, feeding its parts to
  the hasher; `x.hash()` runs it through `wordhasher` (fast, fixed seed).
- `std/time`: `unix-nanos()`, `unix-seconds()`; monotonic `read-cpu-counter()` +
  `elapsed-nanos`/`elapsed-ms`.
- `std/sys`: `fill-random(bytes: buffer[u8])` is host entropy, `random(upper-bound)`
  an unbiased draw. `std/ulid`: `make()`, `is-valid`; `write-crockford-base32(w,
  bits, digit-count)` writes the low 5-bit groups high first (at most 13).
- `std/utf8`: `len()` stays bytes; `count-code-points` counts non-continuation
  bytes (exact on valid UTF-8); `code-points(text)` iterates `u32`, one U+FFFD per
  maximal invalid subpart (Unicode 3.9, as browsers decode).
- `std/codec`: blanket `encode`/`decode` walk `codec/shape` and drive an
  `encoder`/`decoder` backend (data-model events); a concrete or `for w[t]`
  `encode`/`decode` impl overrides for every format. A backend's static `encode-name` pre-encodes field and
  variant names at meta time; `is-positional()` decodes records in field order.
  Unimplemented backend methods default to failing (encoder methods crash, decoder
  methods return `:wrong-type`) unless they derive from another: `read-int`/`read-uint`/
  `read-float` narrow `read-number`, `write-field-name` is `write-key`, `write-unit-variant`
  is `write-string`, `error` builds from `location()` (default `:none`), and a variant is a name
  string or a one-entry map on both sides.
  `begin-seq` returns a capacity hint, which the blanket decode preallocates: the element
  count when the format has it, else 0. A backend reading untrusted counts caps all hints
  of one decode by the input's byte count (msgpack's `capacity-budget`).
- `std/json`: `to-string`, `write(w, v)`, `to-string-pretty`, `parse[t]`,
  `to-value`/`from-value` (the `json` tree, no text). Options are a static type arg
  naming a `codec/opts` global: `json/parse-with[t, camel](s)`. Unescaped decoded
  strings borrow the input. `use std/json/json` shadows the ns: write `json/json`.
  `a.merge(b)` is a deep merge: object members merge recursively, anything else is
  `b`'s, `null` included (it composes patches; RFC 7396's apply would delete).
- `std/msgpack`: `to-bytes`, `write(w, v)`, `parse[t](bytes)`; ints take the
  smallest format, floats are float64, eithers are a name or a one-entry map.
- `std/url`: `url/parse` borrows; accessors are zero-copy, still-encoded views;
  path/query/fragment accept any visible byte, `normalized()` is strict RFC 3986;
  `resolve`, `path-segments`, `query-pairs`, `url/builder`, `url/percent`,
  `url/form`. `http/request-head.url` is parsed (400 if not).
- SIMD (`core/vector.k1`): `eq-lanes lt-lanes gt-lanes to-mask shuffle-bytes`
  (16 lanes, pshufb), `vector/shuffle(a, b, mask)` (static lane indices into a
  then b), `vector/shift-bytes[k](prev, cur)`. Library byte scans
  vectorize: `index-of`/`position` first; a stop-at-any-of-N scan follows
  `std/url` `find-stop` (`vector/splat` + `load-unchecked` over `k1/simd-bytes`
  lanes, scalar tail); `json` `find-byte-to-escape` ORs `eq-lanes`/`lt-lanes` classes.
