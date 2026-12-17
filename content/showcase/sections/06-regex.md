# A regex engine that runs at compile time

`$regex/define(name, "pattern")` compiles a regex while your program
compiles, and expands into three plain functions: `name-scan` (the DFA),
`name(s): bool` (anchored match) and `name-find(s)` (leftmost-longest search).
The engine is under 300 lines of ordinary k1 further down the same file.

One pattern, a number with an optional fraction:

```k1
$regex/define(number, "[0-9]+([.][0-9]+)?")
```

`number` is the anchored match, `number-find` the search:

```k1
  for s in ["42", "3.14", "3.", ".5", "1e5"] { println("number(\"$s\") = ${number(s)}") }
  let rest = "total: 12.5 units, 3 left"
  while number-find(rest) is :some m {
    println("found ${rest.slice(m.start, m.end)}")
    rest = rest.drop(m.end)
  }
```

```text
number("42") = true
number("3.14") = true
number("3.") = false
number(".5") = false
number("1e5") = false
found 12.5
found 3
```

## What the macro emitted

The macro logs its expansion, so compiling prints this for `number`:

```text
[regex_dfa.k1:282 info] fn number-scan(s: string): ?size {
  let state = 0
  let end: ?size = :none
  for c in s {
    state = if state is {
      0 -> if (c >= '0' and c <= '9') 1 else break,
      1 -> if c == '.' 2 else if (c >= '0' and c <= '9') 1 else break,
      2 -> if (c >= '0' and c <= '9') 3 else break,
      3 -> if (c >= '0' and c <= '9') 3 else break,
      _ -> break,
    }
    if state == 1 or state == 3 { end = :some(it-index + 1) }
  }
  end
}
fn number(s: string): bool {
  number-scan(s) is :some n and n == s.len()
}
fn number-find(s: string): ?{ start: size, end: size } {
  for start in 0.until(s.len() + 1) {
    if number-scan(s.drop(start)) is :some n { return :some .{ start, end = start + n } }
  }
  :none
}
```

No 256-entry transition table. The state count is known at compile time, so
the match arms *are* the automaton: 1 is the integer part, `.` moves to 2, 3
is the fraction.

The DFA is minimized. An identifier pattern has three character ranges, and
subset construction turns them into eight states; `ident` ends up with two:

```k1
$regex/define(ident, "[A-Za-z_][A-Za-z0-9_]*")
```

```text
[regex_dfa.k1:282 info] fn ident-scan(s: string): ?size {
  let state = 0
  let end: ?size = :none
  for c in s {
    state = if state is {
      0 -> if (c >= 'A' and c <= 'Z') or c == '_' or (c >= 'a' and c <= 'z') 1 else break,
      1 -> if (c >= '0' and c <= '9') or (c >= 'A' and c <= 'Z') or c == '_' or (c >= 'a' and c <= 'z') 1 else break,
      _ -> break,
    }
    if state == 1 { end = :some(it-index + 1) }
  }
  end
}
```

## The engine

Recursive descent, building a Thompson NFA as it parses. `*` `+` `?` just add
epsilon edges to the fragment it just parsed:

```k1
  fn repeat(self: *parser): frag {
    let f = self.atom()
    loop {
      if self.eat('*') {
        let s = self.state()
        self.eps(s, f.start)
        self.eps(f.end, s)
        f = .{ start = s, end = s }
      } else if self.eat('+') self.eps(f.end, f.start)
      else if self.eat('?') self.eps(f.start, f.end)
      else break
    }
    f
  }
```

```k1
  fn atom(self: *parser): frag {
    let c = self.next()
    if c is {
      '(' -> {
        let f = self.alt()
        if not self.eat(')') self.fail("expected `)`")
        f
      },
      '[' -> self.class(),
      '.' -> self.range(0, 255),
      '\\' -> { let e = self.next(); self.range(e.as-u8(), e.as-u8()) },
      '*' or '+' or '?' -> self.fail("nothing to repeat"),
      _ -> self.range(c.as-u8(), c.as-u8()),
    }
  }
```

Subset construction, one row of 256 optional targets per DFA state:

```k1
fn build(nfa: list[nstate], start: size, accept: size): dfa {
  let sets: list[list[size]] = [closure(nfa, [start])]
  let d: dfa = .{ rows = [], accept = [] }
  let i = 0
  while i < sets.len() {
    let set = sets.[i]
    d.accept.append(set.contains(accept))
    let row = list/new[?size](capacity = 256)
    for b in 0.until(256) {
      let moved = list/empty[size]()
      for n in set {
        if nfa.[n].edge is :some e and b >= e.lo and b <= e.hi { moved.append(e.next) }
      }
      row.append(if moved.is-empty() :none else {
        let target = closure(nfa, moved)
        :some(sets.position(target) ? { sets.append(target); sets.len() - 1 })
      })
    }
    d.rows.append(row)
    i = i + 1
  }
  d
}
```

And the emitter just writes k1 source with `code-builder`. (`${name}-scan`
needs the braces: `$name-scan` is the kebab-case identifier `name-scan`.)

```k1
fn emit(name: string, d: dfa): code {
  let accepting = list/empty[string]()
  for a in d.accept { if a accepting.append("state == ${it-index}") }
  let init = if d.accept.[0] ":some 0" else ":none"
  let cb-storage = code-builder/new()
  let cb = cb-storage.&
  cb.block("fn ${name}-scan(s: string): ?size", fn[cb, d, accepting, init]. {
    cb.line("let state = 0")
    cb.line("let end: ?size = $init")
    cb.block("for c in s", fn[cb, d, accepting]. {
      cb.block-close("state = if state is", "}", fn[cb, d]. {
        for row in d.rows { cb.line("${it-index} -> ${arm(row)},") }
        cb.line("_ -> break,")
      })
      cb.line("if ${string/join(accepting, " or ")} { end = :some(it-index + 1) }")
    })
    cb.line("end")
  })
  cb.block("fn $name(s: string): bool", fn[cb, name]. {
    cb.line("${name}-scan(s) is :some n and n == s.len()")
  })
  cb.block("fn ${name}-find(s: string): ?{ start: size, end: size }", fn[cb, name]. {
    cb.block("for start in 0.until(s.len() + 1)", fn[cb, name]. {
      cb.line("if ${name}-scan(s.drop(start)) is :some n { return :some .{ start, end = start + n } }")
    })
    cb.line(":none")
  })
  cb.build()
}

macro define(name: code, pattern: string) {
  let generated = emit(name.text, compile(pattern))
  k1/emit-compiler-message(k1/location(), :info, generated.text)
  generated
}
```

None of it is a comptime dialect. Same `list`, `?size`, `string-builder` and
`loop` as the runtime program; the engine would run unchanged at runtime.

## A malformed pattern

```k1
$regex/define(broken, "(ab|cd*")
```

```text
┌────────────────────────────────────────╴
/Users/knix/dev/k1/content/showcase/examples/regex_dfa_wrong.k1:31:4: error
├─────
│     }
│   
│     fn fail(self: parser, msg: string): never {
│ ->    crash("regex `${self.pat}` at offset ${self.pos}: $msg")
│       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
│     }
│   
├─────
│  regex `(ab|cd*` at offset 7: expected `)`
│  backtrace, most recent call last:
│    regex_dfa_wrong/pre/regex/define         regex_dfa_wrong.k1:274
│    regex_dfa_wrong/pre/regex/compile        regex_dfa_wrong.k1:193
│    regex_dfa_wrong/pre/regex/parser/alt     regex_dfa_wrong.k1:50
│    regex_dfa_wrong/pre/regex/parser/concat  regex_dfa_wrong.k1:67
│    regex_dfa_wrong/pre/regex/parser/repeat  regex_dfa_wrong.k1:77
│    regex_dfa_wrong/pre/regex/parser/atom    regex_dfa_wrong.k1:94
│    regex_dfa_wrong/pre/regex/parser/fail    regex_dfa_wrong.k1:31
│    core/crash                               builtin.k1:1264
│    core/platform/process/abort              platform.k1:134
└────────────────────────────────────────╴
Module regex_dfa_wrong failed compiling with 1 errors
```

The engine's own `crash` is the diagnostic, and the VM trace walks the descent
back to the macro. It stops in `define`'s body, though, not at the
`define(broken, ...)` call. That's a compiler gap, not an engine one.

## Elsewhere

- C++ (CTRE): template metaprogramming parses the pattern into a type-level
  AST; a bad pattern is a template instantiation error.
- Rust: a proc-macro crate on `syn` and `quote`. The `regex` crate itself is a
  runtime engine.
- Zig: comptime can build the tables and `inline for` can unroll the loop, but
  there's no emitted function to read.
