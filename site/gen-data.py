#!/usr/bin/env python3
import json, re, pathlib, subprocess, sys
repo = pathlib.Path(__file__).resolve().parent.parent
out = repo / "site" / "data"

def need(cond, msg):
    if not cond:
        sys.exit(f"gen-data: {msg}")

stress = (repo / "perf" / "latest_stress.txt").read_text()
m = re.search(r"took (\d+)ms \(([\d.]+) line/s, (\d+) lines\)", stress)
need(m, "no timing line in perf/latest_stress.txt")
stress_ms, stress_lps, stress_lines = int(m.group(1)), float(m.group(2)), int(m.group(3))

ct = (repo / "site/measurements/compile-times/results.md").read_text()
lines = re.search(r"^\| k1 \| (\d+) \|", ct, re.M)
need(lines, "no k1 line count in compile-times results")
k1_lines = int(lines.group(1))

NO_CHECK_MODE = {"Go", "Java", "Kotlin", "C#"}

def mode_rows(label):
    if f"### {label}" not in ct:
        return None
    sec = ct[ct.index(f"### {label}"):]
    table = re.search(r"\n(\|[^\n]*\n)+", sec).group(0)
    header = [h.strip() for h in table.strip().splitlines()[0].strip("|").split("|")]
    need("N=100 wall s" in header, f"{label} table has no N=100 column")
    col = header.index("N=100 wall s")
    rows = {}
    for line in table.strip().splitlines()[2:]:
        cells = [c.strip() for c in line.strip("|").split("|")]
        lang, wall = cells[0], re.match(r"([\d.]+) ±", cells[col])
        if not wall or "hand-rolled" in lang or "warm cache" in lang or (label == "typecheck only" and lang in NO_CHECK_MODE):
            continue
        rows[lang] = int(round(float(wall.group(1)) * 1000))
    need("k1" in rows, f"{label} table missing k1")
    return rows

cx = (repo / "site/measurements/comptime/results.md").read_text()

def derive_rows(size):
    sec = cx[cx.index("## reflect-serialize\n"):]
    secs = {}
    for n, lang, t in re.findall(r"^\| (\d+) \| ([^|]+) \| ([\d.]+) ±", sec, re.M):
        secs[(int(n), lang)] = float(t)
    rows = {}
    for (n, lang), t in secs.items():
        if n == size:
            rows[lang] = int(round((t - secs[(0, lang)]) / size * 1e6))
    need("k1" in rows and len(rows) > 1, f"reflect-serialize table has no k1 row at {size}")
    return rows

def bar_rows(rows):
    order = sorted(rows.items(), key=lambda kv: kv[1])
    return [{"name": lang, "value": v, "k1": lang == "k1", "pct": round(v / order[-1][1] * 100, 2)} for lang, v in order]

compile_panels = []
for label in ["typecheck only", "debug build"]:
    rows = mode_rows(label)
    if rows:
        compile_panels.append({"label": label.removesuffix(" only"), "unit": "ms", "rows": bar_rows(rows)})
need(compile_panels and compile_panels[0]["label"] == "typecheck", "no typecheck table in compile-times results")
timing = {
  "lines": k1_lines,
  "compile": compile_panels,
  "stress": {"lines": stress_lines, "ms": stress_ms, "lines_per_s": round(stress_lps)},
  "comptime": [{"label": "derive a JSON serializer from a type", "unit": "µs", "rows": bar_rows(derive_rows(1000))}],
}
(out / "timing.json").write_text(json.dumps(timing, indent=2) + "\n")

def run(cmd):
    r = subprocess.run(cmd, shell=True, cwd=repo, stdin=subprocess.DEVNULL, capture_output=True, text=True)
    need(r.returncode == 0, f"{cmd}: exit {r.returncode}\n{r.stderr}")
    return r.stdout.rstrip("\n")

def quote(label, path, first="", end="}"):
    lines = (repo / path).read_text().splitlines()
    start = next((i for i, l in enumerate(lines) if l.startswith(first)), None)
    need(start is not None, f"{path}: no line starting with {first!r}")
    stop = len(lines) - 1 if end is None else next((i for i in range(start + 1, len(lines)) if lines[i] == end), None)
    need(stop is not None, f"{path}: no line {end!r} after {first!r}")
    return {"label": label, "kind": "k1" if path.endswith(".k1") else "text", "code": "\n".join(lines[start:stop + 1]), "path": path}

def output(path):
    return {"kind": "text", "code": run(f"k1 run {path}")}

def core_types(*names):
    lines = (repo / "modules/core/builtin.k1").read_text().splitlines()
    decls = {re.split(r"[\[ ]", l)[1]: l for l in lines if l.startswith("type ")}
    return {"label": "in core", "kind": "k1", "code": "\n".join(decls[name] for name in names)}

def basic(title, name, blurb, core=None, ir=None):
    path = f"site/examples/basics_{name}.k1"
    program = quote("", path, end=None)
    if ir:
        program["label"] = "program"
        cmd = f"site/ir.sh {path} {ir}"
        program["alt"] = {"label": "llvm ir", "kind": "text", "code": f"$ {cmd}\n{run(cmd)}"}
    blocks = [program, output(path)]
    if core:
        blocks.insert(0, core)
    return {"title": title, "blurb": blurb, "blocks": blocks}

basics = [
  basic("Functions and variables", "functions",
    ""),
  basic("list, span, and buffer", "spans",
    """These are all `ptr` + `len` types. `list` in `k1` is the growable one (a 'dynamic array'), backed by a `buffer`.

    Most of modern reasonably performant programming comes from laying out data contiguously, so `k1`'s core types are all variants of this contiguous 'array' concept. (The alternative is pointer soup; tons of indirection)

`buffer[t]` is the raw construct that means 'this is memory that *can* hold `t`s' contiguously, but may not be fully initialized

`span[t]` is a read-only, fully constructed, typically 'borrowed', though `k1` has no formal notion of ownership, view of a buffer (often called a slice), which always holds valid values for its entire length.

The closures in the below examples have no runtime cost, by the way""",
    core=core_types("buffer", "span", "list", "string")),
  basic("Structs", "structs",
    "Structs let us say 'and' at the type level. They're the basic building block of all data composition. `k1` has both named and anonymous structs, and understands their structure and lets you talk about it like typescript. More on that later"),
  basic("either", "enums",
    """`either`s let us say 'or' at the typelevel. Together with structs, we can 'and' and 'or' our way to any shape of data. This combination is often called "Algebraic Data Types". `k1` will construct a bare integer enum at runtime, or a tagged union, depending on whether any of your variants have payloads. Core types like `result` and `opt` will be familiar to Rust users, and are defined as simply as this. `?u8` is shorthand for `opt[u8]` and is a 2 byte struct at runtime; `none = null` makes `?*t` a single pointer, with null as `:none`""",
    core=core_types("opt", "result")),
  basic("Optionals and results", "optionals",
    ""),
  basic("Control flow", "control_flow",
    "loops with value-breaks, a `never` type that models divergence, user-accessible `.try` for error returns, and my favorite, a _binding and matching_ early return construct, which can be chained, called `require`"),
  basic("First-class functions and lambdas", "lambdas",
    "Lambdas compile to bare metal functions. `some fn int -> int` selects the physical representation for each argument: a direct call for a named function or a lambda, an indirect call through a `*fn`, a dynamic call through a `dyn[fn]`."),
  basic("Abilities", "abilities",
    "k1 uses `ability` to define and implement interfaces, and do all kinds of ad-hoc polymorphism, that leaves no runtime trace. `impl ours/greet for theirs/cat` is an independent 3rd party, neither the cat nor greet, teaching cat how to greet. This is an immensely powerful decoupling, contrast with inheritance-based implementation. An ability can have both ability-side and impl-side type parameters. `to[t]` is an ability-side parameter; a type can be `to` for as many `t`s as it can convert to; but `iterable[t]` is an impl-side parameter: a type can implement iterable _once_ and provide only one type that it iterates over. (similar to Rust traits' associated types)",
    ir="""'greet|@"introduce' 'is-best-friend'"""),
  basic("Generics", "generics",
    "Types and functions can accept types as parameters; this is your standard parametric polymorphism ('inputs over shapes') that allows writing code we call 'generic'. This happens entirely at compile-time, and understands abilities as type-bounds."),
  basic("References", "references",
    "These are really just pointers. They are nonnull, but it's not that hard to manufacture a null one; I'm not too interested in stopping you. The untyped pointer, always a word-sized address is called `ptr`."),
  basic("Early execution", "early",
    "`k1` can run any code at compile-time. It's really useful, really fast, and really fun. Many more examples in Beyond",
    ir="'println|memcpy|10 x i64]' fib"),
]

cards = [
  {"title": "typesafe, runtime-optimal http routing",
   "blurb": "The macro is a plain function named `define` that receives a list of tokens, parses into endpoints, validates for uniqueness, generates a sum type representing each possible route, puts them in a trie, and generates a hand-written dispatcher; there's no runtime routing tree structure like in every other HTTP framework.",
   "blocks": [
     quote("route declaration", "examples/httpapp/app.k1", "$http/routing/define(route) {"),
     quote("macro definition", "modules/http/routing.k1", "macro define(name: code, body: span[code-token]) {"),
     quote("usage; handling a request", "examples/httpapp/app.k1", "  if route/parse-request(req.head) is {", "  }"),
   ]},
  {"title": "html+k1 templating dsl, implemented with a macro",
   "blurb": "`html/markup` is just a macro in std. Tags, attributes, k1 expressions, `#for`, and `#if` are parsed while compiling and become calls that directly build up the rendered html; skipping an intermediate AST/DOM tree.",
   "blocks": [
     quote("usage", "site/excerpts/sign_in.k1", "fn render-sign-in-form"),
     quote("std/html: the macro returns k1 source", "modules/std/html.k1", "macro markup(markup: span[code-token]) {"),
     quote("std/html: #for becomes a k1 for", "modules/std/html.k1", "    fn eat-directive-for", "    }"),
   ]},
  {"title": "compile-time sql queries and schema-driven codegen",
   "blurb": "'dbx' is a k1 sqlite library that will read and execute your schema migrations at compile-time, generate a row type and insert/update queries for each table, and typecheck your own queries at compile-time",
   "blocks": [
     quote("db schema, the actual sql migrations", "site/excerpts/db.k1", "let schema: dbx/schema", "$dbx/define([schema])"),
     quote("your queries", "site/excerpts/db.k1", "fn read-org", None),
     quote("dbx: the macros", "site/excerpts/dbx.k1", "macro define(schemas: code) {", None),
     quote("a caught error", "site/excerpts/dbx_error.txt", end=None),
   ]},
  {"title": "One-line reflection",
   "blurb": "`types/schema[t]` returns a plain value describing any type",
   "blocks": [
     quote("std/settings: help text from a struct", "modules/std/settings.k1", "fn help-text[t](summary: string): string {"),
     quote("match on a type's schema", "site/examples/reflect_pointers.k1", "fn has-pointers(id: type-id): bool {"),
     quote("usage", "site/examples/reflect_pointers.k1", "type point = { x: f32, y: f32 }", None),
   ]},
  {"title": "Specialty types via macros",
   "blurb": "`std/deftype/flags` turns a list of names into a bit-set type with its own flag enum, set operations and printing in 84 lines. You could write your own variant in minutes to perfectly suit your style or conventions. The emitted code is written to a file that you can jump to and read in your editor, updating on every save.",
   "blocks": [
     quote("declaration; this is just a macro call", "site/excerpts/view_options.k1", "$std/deftype/flags(view-options)"),
     quote("what the macro emits", "modules/std/deftype.k1", "    type ${declared.name} = { bits: $backing }", "    }"),
     quote("using the type", "site/excerpts/view_options.k1", "fn make-reveal-toggles"),
   ]},
  {"title": "OKLCH at compile-time",
   "blurb": "",
   "blocks": [
     quote("the math", "site/examples/palette_oklch.k1", "fn oklch(l: f32, c: f32, h: f32): srgb8 {"),
     quote("the palette", "site/examples/palette_oklch.k1", "let UI-HUE: f32 = 267.0", "let ORANGE: srgb8 = oklch(0.782, 0.1063, 74.8)"),
     quote("the CSS", "site/examples/palette_oklch.k1", "let CSS: string = {"),
     output("site/examples/palette_oklch.k1"),
   ]},
  {"title": "SIMD in the standard library",
   "blurb": "Searching a string compares a whole vector of bytes at a time. `vector[u8, k1/simd-bytes]` is the target's natural width. The plain bytes fast path is simply picked by reflecting on `t`.",
   "blocks": [
     quote("usage", "site/examples/simd_index_of.k1", "fn main() {"),
     quote("core/string: a string is just a span[char]", "modules/core/string.k1", "  fn index-of-string", "  }"),
     quote("core/buffer: bytes take the vector path", "modules/core/buffer.k1", "  fn index-of-buffer", "  }"),
     quote("core/buffer: the scan", "modules/core/buffer.k1", "  fn index-of-bytes", "  }"),
   ]},
  {"title": "hot reload",
   "blurb": "Put your request handler, or your game tick fn, in an `ns(reload)`, and a hot-reloadable library and API is generated. The reloadable code includes the transitive closure of everything it calls, so you only need your entrypoint(s) to be reloadable!",
   "blocks": [
     quote("the namespace", "site/examples/sys_reload.k1", "let(mutable) pokes: i64 = 0"),
     quote("poke twice, edit the greeting, k1 build", "site/excerpts/sys_reload.txt", end=None),
     quote("the program", "site/examples/sys_reload.k1", "fn main() {"),
   ]},
]
(out / "basics.json").write_text(json.dumps(basics, indent=2) + "\n")
(out / "carousel.json").write_text(json.dumps(cards, indent=2) + "\n")
print(f"timing.json: {k1_lines} lines, {len(compile_panels)} compile panels, stress {stress_lines} lines {stress_ms} ms")
print(f"carousel.json: {len(cards)} cards, basics.json: {len(basics)} cards")
