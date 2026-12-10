# Stored types: k1 declarations as the schema, SQLite as the heap

Design sketch; §7 step 1 is built in `sandbox/stored-types`. Grounded in the
vendored SQLite (3.53.4, `modules/sqlite/vendor/sqlite3.c`), outyear (`oy/`,
`deps/dbx`) and Pattern Data's backend schema. Line numbers are into those files
as of 2026-12-10.

## 1. The idea

One k1 type declares a whole database. `table[t]` fields are tables; every other
field is columns or an inline blob. Comptime generates the DDL, a handle
`{ db: *sqlite3, stmts: [N]*sqlite3/stmt }` with one prepared statement per
accessor, and accessors and mutators per field. The handle opens on a memdb
(`vfs=memdb`, or deserialized bytes; `:memory:` is the pager's own in-memory
mode, not memdb, so `SQLITE_SERIALIZE_NOCOPY` returns null for it); persisting is
"put the bytes somewhere",
including a blob row in another database. dbx's typed `sql(...)`, its dynamic
`value` path and raw SQL all run on the same handle: they are the layer
underneath, not a competitor.

The database stays self-describing: `sqlite_schema` holds the generated DDL, and a
`k1_type` table holds the schema of every inline blob type and the generating
root type's hash.

## 2. How directly can we read a row?

What `sqlite3_step` and `sqlite3_column_*` actually do:

- `OP_Column` (sqlite3.c:99581) runs once per result column inside `step`. It gets
  the record with `sqlite3BtreePayloadFetch`, a pointer into the B-tree page for
  the part of the row stored locally. An integer or float column is decoded from
  its serial type straight into a VDBE register (`sqlite3VdbeSerialGet`). A text or
  blob column that fits on the page is **memcpy'd into the register's own buffer**
  with two NUL bytes appended (99798–99822). Overflow content is copied through
  `sqlite3VdbeMemFromBtree`.
- `OP_ResultRow` (98352) points `pResultRow` at those registers and returns
  `SQLITE_ROW`.
- `sqlite3_column_int64(stmt, i)` (95099) is `columnMem`, which locks `db->mutex`
  and bounds-checks to get `&pResultRow[i]` (95014). Then `sqlite3_value_int64`
  checks a flag and returns the decoded integer, and `columnMallocFailure` unlocks.
  Opened with `SQLITE_OPEN_NOMUTEX` (190755) the connection has no mutex, and the
  lock and unlock are null checks.

So "`column_int64` straight into the field" means the integer is already decoded
when `step` returns, and each column read is a call, a bounds check and a flag
check. The real cost is inside `step`: VDBE dispatch, the B-tree seek and one
`OP_Column` per column. Text has already been copied once, page to register.

The read paths, from most convenient to most direct:

| Level | Path | Copies per text column | API | Use |
|---|---|---|---|---|
| 0 | dbx today: `column_type` branch, box in `dbx/value`, `from-value` | page→register, plus boxing | public | dynamic and handwritten queries |
| 1 | typed slots: `column_int64`/`column_double`/`column_text`+`column_bytes` picked at comptime from the field type | page→register | public | **default for generated accessors** |
| 2 | whole row packed into one blob column, decoded in k1 | page→register (once per row) | public | inline lists and sums |
| 3 | `sqlite3BtreePayloadFetch` from a statement's cursor | none | private (`SQLITE_PRIVATE`; needs a C shim in the amalgamation's translation unit, which `modules/sqlite/build.k1` could compile) | not recommended: tied to one SQLite version |
| 4 | walk the memdb image's B-trees with a generated k1 decoder | none | the documented file format | hot read loops |

Level 1 views: `column_text` points into the register and stays valid until the
next `step`, `reset` or `finalize`. Generated iterators hand out `string` views
that live only inside the loop body, and you copy into an arena only what you keep.

Level 4 is the Eskil path without a second representation. After
`sqlite3_deserialize` (or `vfs=memdb`) the database is one contiguous buffer.
`sqlite3_serialize(db, "main", &sz, SQLITE_SERIALIZE_NOCOPY)` returns that buffer
without copying (sqlite3.c:56089; it returns null for a database that isn't
memdb). The file format is a public, long-stable contract, much more stable than
the internals behind level 3. A comptime-generated reader per table can seek the
table's B-tree and decode records in place, with no VDBE and no copies. The rules:

- read only between write transactions: dirty pages live in the pager until
  commit, and a resizeable store can reallocate at commit;
- follow overflow pages;
- `WITHOUT ROWID` tables are index-shaped B-trees.

`memdbFetch` (55816) can also let SQLite's own pager read pages in place, when the
buffer is fixed-size and `mmap_size > 0`. A writable memdb is resizeable, so its
pager copies each page into the page cache instead: the image plus the cache. Writes
always go through SQL, so this replaces "derive a k1-side cache, then convert back"
with "read the bytes SQLite owns". There's nothing to convert back.

Measured in `sandbox/stored-types` (10k rows plus 100k children, `--optimize`): a
level 1 point lookup of a 6-column row is 399 ns, of which `bind` + `step` +
`reset` alone is 341 ns; dbx's path on the same connection is 514 ns. A full scan
is 112 ns a row against 67 for bare steps (dbx: 184). `step` is most of the cost,
so build level 4 only for a loop that proves it needs it.

## 3. Declaring storage

Storage is decided by the field's type, not by annotations:

| Field type | Stored as |
|---|---|
| scalar, `string`, enum, any `dbx/sql-value` | one column |
| `dbx/value` (null, int, real, text, blob) | one `ANY` column: in a `STRICT` table it gets BLOB affinity, so values keep their own type uncoerced (sqlite3.c:129244), and the type check accepts anything (99982) |
| struct | flattened columns: `place_parent`, `place_rank` |
| `?struct` | nullable column group plus a generated all-or-none check |
| `either` | `<field>_tag` plus payload columns per variant, with generated checks (what outyear writes by hand for `derivation`) |
| `table[t]` | its own table; rows get a generated rowid. Inside another table's row type, it becomes a child table with a parent key column, cascading by construction |
| `table-map[k, t]` | its own table keyed by a domain key `k`: primary key (parent, k) |
| `ref[t]` | the key of a row in `t`'s table, with a generated foreign key |
| `list[t]`, `map[k, v]` | **inline**: one blob column |
| the root type | a one-row table for its non-table fields (replaces `check (id = 1)` tables) |

**Own table or inline:** `table[t]` when you find elements by value, reference
them from elsewhere, or change one without rewriting its siblings. `list[t]` when
the list is always read and written whole with its owner.

Child keys: generated `table[t]` ids are rowids, unique across the table, so a
child only needs its immediate parent's id. `table-map` keys are unique only
within their parent, so their children carry the full key path.

Inline encoding: start with `std/msgpack`, keyed by field name. It describes
itself and survives added, removed and reordered fields, as Marshall does. A native
layout image checked by schema hash can come later as the fast path.

Indexes and constraints go in a comptime spec next to the type. Field paths are
checked at comptime, like dbx's `column-types`.

## 4. outyear's whole model

Today: 12 tables in `oy/schema/001_init.sql` plus wren's 4. dbx generates row
types from the SQL, and `model.k1` converts between rows and the model by hand.

```k1
type item-id = { value: i64 }

type org = {
  name:         string,
  next-item-id: i64,
  demo-kind:    ?demo-kind,
  setting:      ?string,
  users:        table[user],
  funds:        table[fund],
  school-years: table[school-year],
}

type user = { email: ?string, name: string, created-at: i64, signed-in-at: ?i64 }

type fund = { name: string, is-operating: bool }

type school-year = { start-date: date, budgets: table[budget] }

type budget = {
  name:     ?string,
  openings: table-map[ref[fund], { opening-cents: i64 }],
  items:    table-map[item-id, item],
  edits:    table[budget-edit],
}

type derivation = either { item(item-id), fund(ref[fund]) }

type category = { slug: string, flow, fund: ?ref[fund] }

type item = {
  name:           string,
  person-name:    ?string,
  place:          { parent: ?item-id, rank: i64 },
  is-group:       bool,
  is-sensitive:   bool,
  value:          list[i64],
  timeline,
  growth-rate-bp: list[i64],
  ?derivation,
  transfer-fund:  ?ref[fund],
  note:           ?string,
  tags:           list[string],
  category:       ?category,
}

type budget-edit = {
  user:       ref[user],
  created-at: i64,
  label:      string,
  is-undone:  bool,
  changes:    list[budget-change],
  inverse:    list[budget-change],
}

let spec: stored/spec = .{ indexes = [
  .{ on = "users(email)",                                    unique = true },
  .{ on = "funds(name)",                                     unique = true },
  .{ on = "funds(is-operating)",                             unique = true, where = "is-operating" },
  .{ on = "school-years.budgets(name)",                      unique = true },
  .{ on = "school-years.budgets()",                          unique = true, where = "name is null" },
  .{ on = "school-years.budgets.items(place.parent, place.rank)" },
  .{ on = "school-years.budgets.items(category.slug)",       unique = true },
  .{ on = "school-years.budgets.edits()",                    where = "is-undone" },
] }

$stored/define(org, spec)
```

`item` is `model.item` (model.k1:17–31) almost exactly: the stored type and the
model type become one declaration. Its generated table matches today's `item`
plus `category`:

```sql
create table item (
  budget_id integer not null references budget(id) on delete cascade,
  item_id integer not null,
  name text not null,
  person_name text,
  place_parent integer,
  place_rank integer not null,
  is_group integer not null,
  is_sensitive integer not null,
  value blob not null,
  timeline_start_delay integer not null,
  timeline_years integer,
  growth_rate_bp blob not null,
  derivation_tag text check (derivation_tag in ('item', 'fund')),
  derivation_item integer,
  derivation_fund integer references fund(id),
  transfer_fund integer references fund(id),
  note text,
  tags blob not null,
  category_slug text,
  category_flow text check (category_flow in ('income', 'expense', 'data')),
  category_fund integer references fund(id),
  primary key (budget_id, item_id),
  check ((derivation_tag = 'item') = (derivation_item is not null)),
  check ((derivation_tag = 'fund') = (derivation_fund is not null)),
  check ((category_slug is null) = (category_flow is null))
) strict, without rowid;
```

Generated surface (sketch):

```k1
let db      = store/load(bytes).try
let general = db.funds.insert(.{ name = "General", is-operating = true }).try
let b       = db.budgets(sy).insert(.{ name = :none }).try
db.items(b).put(id, item).try
db.items(b).set-name(id, "Salaries").try
for it in db.items(b).list-children(:some parent) { total = total + it.value.[0] }
let found   = db.funds.find-by-name("General")
let rows    = sql("select ... from item where ...").list(db.conn).try
let saved   = db.save()
```

**12 tables become 8.** `setting` folds into the root. `category` folds into
`item` as a nullable group. `item_tag` and `budget_edit_change` become inline
lists: nothing queries tags or changes by value; changes are read by edit, in
order (db.k1:177–182).

**Code that disappears:**

- `model.k1`: `item/from-row` and `to-row` (33–92), `budget-change` to and from rows
  (130–219), `budget/from-aggregate` (222–233)
- `db.k1`: the `change-kind` enum (22–28), the `column-types` overrides (31–42),
  `find-budget-aggregate`'s four queries, and seven manual deletes in
  `delete-budget` plus three in `delete-item` (now cascades)

**Not settled:**

- `item-id` is allocated from `org.next-item-id` and shared across budgets
  (comparison pages), so `items` is a `table-map`. Allocation stays app code.
- `item-change` is a hand-written per-field change sum. Comptime could generate
  `stored/change[item]` with `apply` and `inverse`, but the list operations
  (`year-value`, `cut-year-values`, `add-tag`, `remove-tag`) don't fall out of
  whole-field sets. The alternative is SQLite's session extension:
  `sqlite3changeset_invert` exists (sqlite3.c:12658) but needs
  `SQLITE_ENABLE_SESSION` and `SQLITE_ENABLE_PREUPDATE_HOOK`. Neither is in
  `modules/sqlite/build.k1`'s defines today; both can be added through its
  `compile-defines` param. Changesets are row-level, so labels and users stay in
  `budget-edit`.
- outyear edits by cloning a `budget`, mutating it and diffing. With a handle you
  would mutate inside a transaction and record changes as you go. That's a real
  behavior change, not a free port.
- wren's 4 tables: embed a `wren: wren/store` field whose tables get the `wren_`
  prefix.
- `tree` and `budget-projection` stay k1 computations. They're derived data, not
  a conversion layer.

## 5. Transforms: two schemas in, a migration out

Every stored database records the hash of the root type that wrote it. A release
freezes the root type as a snapshot module (`store/v4.k1`, written by a tool, the
way dbx's numbered `.sql` files and `checksums` work today). Opening a file whose
hash names `v3` runs the transform `v3 → v4`, derived at comptime from the two
type declarations by walking both `types/schema`s by field name:

| Change | Derived step |
|---|---|
| field added | ZII default (`.0`); free, since zero-is-initialized is already the k1 idiom |
| field removed | dropped (hint required: it destroys data) |
| `t` → `?t`, `i32` → `i64` | widening copy |
| `?t` → `t` | hint: a default or a fn |
| renamed | hint: `renames = [.{ from = "x", to = "y" }]`, the same shape as `codec/opts.renames` |
| `list[t]` ↔ `table[t]` | the same logical data in a new storage: explode a blob into rows, or gather rows into a blob |
| struct ↔ flattened, `either` reshaped | column-group rewrite |
| anything semantic | hint: `fn(old: v3/item): item` for that type |

Running it: each changed table gets SQLite's table rebuild (create new, copy,
drop old, rename) in one transaction. Pure column moves are generated as
`insert into new select ... from old` and run entirely inside SQLite. Only
rows that touch inline blobs or a hint fn go row by row through k1. A transform
built only from lossless steps (rename, add with default, storage moves) can
generate its inverse, a down-migration, for free.

Inline msgpack blobs evolve lazily too, at read time, the way Marshall does.
Tables migrate eagerly, blobs can wait. So can `ANY` columns: after a type change,
old rows can keep the old type and the reader converts when it meets one, so the
eager rebuild is optional for that column.

The same machinery covers any "schema A to schema B" move, not just versions:

- **outyear's own port**: dbx's SQL-first schema (row types already exist) to the
  `org` declaration above. The `category` and `item_tag` folds and the
  `budget_edit_change` gather are storage-move steps.
- **imports**: Pattern Data Postgres rows into a k1 store.
- **sync**: a peer on an older version is a transform away.

A file with an unknown hash is refused, never guessed at.

## 6. Pattern Data stress test

Pattern Data has 640 migrations creating 271 tables (39 dropped), and 237 tables
generated by Typo. It's one shared Postgres database.

| Pattern | Where | Handled by | Status |
|---|---|---|---|
| typed value columns as a hand-written sum | `cell_value_history`: `boolean_value`, `date_value`, `text_value`, `float_value`, `integer_value`, `multi_select_value` | `either` column group, or one `ANY` column for the scalar cases with the field's declared type saying how to read it (multi-select still needs a list blob) | covered |
| user-defined schemas at runtime | `dataset`, `dataset_field`, `dataset_field_value`; `field`, `cell` | no compile-time type exists. `ANY` value columns plus dbx's dynamic `value` path. In a per-tenant SQLite they could even be real tables created at runtime, since the schema lives in the file | dynamic layer, outside stored types |
| history tables | 15 `*_history` tables with `transaction_id`, `editor_puid`, `transaction_source` | `history[t]` wrapper, or session changesets | open |
| audit columns | `created_at/by`, `updated_at/by` on most tables | an embedded struct, flattened | covered |
| inline JSON and arrays | `config jsonb` ×11, `labels`/`select_options`/`permissions` as `text[]` | `list[t]` inline; PD already makes the inline-or-table call by hand. Needs a knob to store a struct as a blob instead of columns | covered, knob open |
| polymorphic references | `entity_type text` plus an id | `either` of `ref`s | covered |
| soft delete | `deactivated_at/by` | plain fields, or a spec option | open |
| tenancy | `lens` referenced 112 times, `case` 80 | the database is shared truth across analytics replication, Looker, Salesforce sync: the inversion doesn't apply to the whole. A database file per case is where it might; speculative | out of scope |

## 7. Next

1. Port outyear's `item` table through a derived transform from the current schema.
2. Build the level 4 reader only after a measured loop needs it.
