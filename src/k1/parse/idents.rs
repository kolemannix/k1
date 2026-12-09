use crate::kmem::MSlice;
use crate::kmem::Mem;
use crate::nz_u32_id;
use crate::parse::ParsedProgram;
use crate::parse::{AstHandle, AstSlice};
use crate::vpool::VPool;
use crate::{impl_copy_if_small, lex::Span};

nz_u32_id!(StringId);

impl StringId {
    pub const EMPTY: StringId = StringId(std::num::NonZeroU32::new(1).unwrap());
}

impl Ord for StringId {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.as_u32().cmp(&other.as_u32())
    }
}

impl PartialOrd for StringId {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

pub type IdentSlice = AstSlice<StringId>;

#[derive(Clone, Copy)]
pub struct IdentSpanned {
    pub name: StringId,
    pub span: Span,
}

impl IdentSpanned {
    pub fn make(ident: StringId, span: Span) -> Self {
        IdentSpanned { name: ident, span }
    }
    pub fn make_anon(ident: StringId) -> Self {
        IdentSpanned { name: ident, span: Span::NONE }
    }
}

#[derive(Clone)]
///```txt
///A [q]ualified identifier; as in, foo/bar/baz/thing
///                                 ^^^^^^^^^^^ ^^^^^
///                                 path[3]     name
///```
pub struct QIdent {
    pub name: StringId,
    pub name_span: Span,
    path: AstHandle<AstSlice<IdentSpanned>>,
}
impl_copy_if_small!(16, QIdent);
impl QIdent {
    pub fn naked(name: StringId, span: Span) -> QIdent {
        QIdent { name, name_span: span, path: AstHandle::nil() }
    }
    pub fn make(
        mem: &mut Mem<ParsedProgram>,
        path: AstSlice<IdentSpanned>,
        name: StringId,
        name_span: Span,
    ) -> QIdent {
        QIdent { name, name_span, path: mem.push_slice_h(path) }
    }
    pub fn with_span(&self, span: Span) -> QIdent {
        QIdent { name_span: span, ..*self }
    }
    pub fn has_path(&self) -> bool {
        !self.path.is_nil()
    }
    pub fn path(&self, mem: &Mem<ParsedProgram>) -> AstSlice<IdentSpanned> {
        mem.get_slice_h(self.path)
    }
    pub fn path_handle(&self) -> AstHandle<AstSlice<IdentSpanned>> {
        self.path
    }
}

#[allow(non_snake_case)]
#[derive(Clone, Copy)]
pub(crate) struct BuiltinIdents {
    pub null: StringId,
    pub main: StringId,
    pub next: StringId,
    pub _self: StringId,
    pub self_: StringId,
    pub it: StringId,
    pub string: StringId,
    pub len: StringId,
    pub iter: StringId,
    pub it_index: StringId,
    pub as_: StringId,
    pub low: StringId,
    pub trunc: StringId,
    pub to_f32: StringId,
    pub to_f64: StringId,
    pub narrow: StringId,
    pub list: StringId,
    pub with_capacity: StringId,
    pub list_lit: StringId,
    pub optelse_lhs: StringId,
    pub lambda_env_var_name: StringId,
    pub fn_ptr: StringId,
    pub env_ptr: StringId,
    pub state: StringId,
    pub table: StringId,
    pub asterisk: StringId,
    pub index_ref: StringId,
    pub bang: StringId,
    pub amp: StringId,
    pub payload: StringId,
    pub load: StringId,
    pub load_async: StringId,
    pub loaded_version: StringId,
    pub watch: StringId,
    pub reload: StringId,
    pub load_ns: StringId,
    pub load_ns_async: StringId,
    pub ns_version: StringId,
    pub watch_ns: StringId,
    pub try_: StringId,
    pub try_value: StringId,
    pub defer_value: StringId,
    pub if_target: StringId,
    pub to_dyn: StringId,
    pub to_static: StringId,
    pub from_static: StringId,
    pub equals: StringId,
    pub tag: StringId,
    pub tag_enum: StringId,
    pub element: StringId,
    pub value: StringId,
    pub module: StringId,
    pub module_params: StringId,
    pub setup: StringId,
    pub setup_ctx: StringId,
    pub build_config: StringId,
    pub build_request: StringId,
    pub build: StringId,
    pub editor_settings: StringId,
    pub editor: StringId,
    pub root_module_name: StringId,
    pub core: StringId,
    pub std: StringId,
    pub k1: StringId,
    pub types: StringId,
    pub optref: StringId,
    pub type_schema: StringId,
    pub type_info: StringId,
    pub impl_info: StringId,
    pub impl_of: StringId,
    pub int_kind: StringId,
    pub int_value: StringId,
    pub float_kind: StringId,
    pub float_value: StringId,
    pub type_id: StringId,
    pub layout: StringId,
    pub source_location: StringId,
    pub array: StringId,
    pub vector: StringId,
    pub pre: StringId,
    pub iterator: StringId,
    pub iterable: StringId,
    pub iterable_var: StringId,
    pub opt: StringId,
    pub dyn_: StringId,
    pub opaque: StringId,
    pub ordering: StringId,
    pub c_varargs: StringId,
    pub buffer: StringId,
    pub mem: StringId,
    pub span: StringId,
    pub add: StringId,
    pub sub: StringId,
    pub mul: StringId,
    pub div: StringId,
    pub rem: StringId,
    pub scalar_cmp: StringId,
    pub sum: StringId,
    pub writer: StringId,
    pub print: StringId,
    pub print_precise: StringId,
    pub int_bits: StringId,
    pub neg: StringId,
    pub overflow_arith: StringId,
    pub test: StringId,
    pub outcome: StringId,
    pub invoke: StringId,
    pub lt: StringId,
    pub le: StringId,
    pub gt: StringId,
    pub ge: StringId,

    pub string_builder: StringId,
    pub code: StringId,
    pub code_span: StringId,
    pub code_token: StringId,
    pub code_builder: StringId,
    pub builder: StringId,
    pub bitwise: StringId,
    pub arena_tmp: StringId,
    pub t: StringId,
    pub phony: StringId,
    pub underscore: StringId,
    pub none: StringId,
    pub some: StringId,
    pub test_compile: StringId,
    pub write: StringId,
    pub writeln: StringId,
    pub fmt: StringId,
    pub subject: StringId,
    pub fmtargs: StringId,
    pub e: StringId,
    pub comparable: StringId,
    pub true_: StringId,
    pub false_: StringId,
    pub return_: StringId,
    pub break_: StringId,
    pub continue_: StringId,
    pub packed: StringId,
    pub type_of: StringId,
    pub static_: StringId,
    // type-schema variant names; must match types/type-schema in builtin.k1
    pub char: StringId,
    pub bool: StringId,
    pub ptr: StringId,
    pub int: StringId,
    pub float: StringId,
    pub enum_: StringId,
    pub struct_: StringId,
    pub union: StringId,
    pub reference: StringId,
    pub either: StringId,
    pub other: StringId,
    pub never: StringId,
    pub function: StringId,
    pub function_pointer: StringId,
    pub named_function: StringId,
    pub base_struct: StringId,
    pub newline: StringId,
}

#[allow(non_snake_case)]
#[derive(Clone, Copy)]
pub(crate) struct BuiltinFunctions {
    pub list_with_capacity: QIdent,
    pub list_push: QIdent,
    pub list_from_span: QIdent,
    pub Iterator_next: QIdent,
    pub Iterable_iterator: QIdent,
    pub try__is_ok: QIdent,
    pub try__get_value: QIdent,
    pub try__get_error: QIdent,
    pub try__error: QIdent,
    pub core_checked_index: QIdent,
    pub core_enum_unknown_name: QIdent,
    pub core_print_print_to: QIdent,
    pub core_print_precise_print_precise_to: QIdent,
    pub fmt_pad_new: QIdent,
    pub fmt_pad_group: QIdent,
    pub fmt_pad_align_left: QIdent,
    pub fmt_pad_align_right: QIdent,
    pub fmt_pad_align_center: QIdent,
    pub fmt_pad_align_zeros: QIdent,
    pub buffer_allocate: QIdent,
    pub buffer_index_unchecked: QIdent,
    pub buffer_from_span: QIdent,
    pub mem_new: QIdent,
    pub span_wrapBuffer: QIdent,
    pub span_to_array: QIdent,
    pub equals__equals: QIdent,
    pub equals__not_equals: QIdent,
    pub add__add: QIdent,
    pub sub__sub: QIdent,
    pub mul__mul: QIdent,
    pub div__div: QIdent,
    pub rem__rem: QIdent,
    pub ScalarCmp_lt: QIdent,
    pub ScalarCmp_le: QIdent,
    pub ScalarCmp_gt: QIdent,
    pub ScalarCmp_ge: QIdent,
    pub StringBuilder_new: QIdent,
    pub StringBuilder_build: QIdent,
    pub CodeBuilder_new: QIdent,
    pub CodeBuilder_build: QIdent,
    pub CodeBuilder_write_code: QIdent,
    pub CodeBuilder_write_token: QIdent,
    pub CodeBuilder_write_tokens: QIdent,
    pub CodeBuilder_write_spanned: QIdent,
    pub bitwise_and: QIdent,
    pub bitwise_or: QIdent,
    pub bitwise_xor: QIdent,
    pub bitwise_shl: QIdent,
    pub bitwise_shr: QIdent,
    pub test_outcome_failure: QIdent,
    pub test_suite: QIdent,
    pub test_runner_main: QIdent,
    pub types_type_id_impl_of: QIdent,
}

/// Long strings get a sampled hash: O(1) instead of hashing megabytes of
/// metaprogram output. Dedup stays exact — a hash hit is always confirmed by a
/// full content compare in `Interner::intern`/`lookup`, which must both use
/// this same function so probes and inserts agree.
fn content_hash(b: &[u8]) -> u64 {
    use std::hash::Hasher;
    let mut h = fxhash::FxHasher::default();
    if b.len() <= 256 {
        h.write(b);
    } else {
        let mid = b.len() / 2;
        h.write_usize(b.len());
        h.write(&b[..64]);
        h.write(&b[mid..mid + 64]);
        h.write(&b[b.len() - 64..]);
    }
    h.finish()
}

const SHORT_LEN: usize = 8;

fn short_key(b: &[u8]) -> u64 {
    let len = b.len();
    if len >= 4 {
        let lo = u32::from_le_bytes([b[0], b[1], b[2], b[3]]) as u64;
        let hi = u32::from_le_bytes([b[len - 4], b[len - 3], b[len - 2], b[len - 1]]) as u64;
        lo | hi << (8 * (len - 4))
    } else if len > 0 {
        b[0] as u64
            | (b[len / 2] as u64) << (8 * (len / 2))
            | (b[len - 1] as u64) << (8 * (len - 1))
    } else {
        0
    }
}

fn short_hash(key: u64, len: usize) -> u64 {
    (key ^ (len as u64) << 60).wrapping_mul(0x517c_c1b7_2722_0a95)
}

#[derive(Clone, Copy)]
struct ShortEntry {
    key: u64,
    len: u8,
    id: StringId,
}

pub struct Interner {
    bytes: Mem<IdentPool>,
    entries: VPool<MSlice<u8, IdentPool>, StringId>,
    short: hashbrown::HashTable<ShortEntry>,
    long: hashbrown::HashTable<StringId>,
}

impl Interner {
    fn make() -> Interner {
        Interner {
            bytes: Mem::make(),
            entries: VPool::make_with_hint("idents", 65536),
            short: hashbrown::HashTable::with_capacity(65536),
            long: hashbrown::HashTable::with_capacity(4096),
        }
    }

    pub fn make_small() -> Interner {
        Interner {
            bytes: Mem::make(),
            entries: VPool::make_with_hint("plan-strings", 64),
            short: hashbrown::HashTable::with_capacity(64),
            long: hashbrown::HashTable::with_capacity(64),
        }
    }

    fn get_str(
        bytes: &Mem<IdentPool>,
        entries: &VPool<MSlice<u8, IdentPool>, StringId>,
        id: StringId,
    ) -> &'static str {
        unsafe { std::str::from_utf8_unchecked(bytes.getn(*entries.get(id))) }
    }

    pub fn get(&self, id: StringId) -> &'static str {
        Self::get_str(&self.bytes, &self.entries, id)
    }

    pub fn intern(&mut self, s: &str) -> StringId {
        let b = s.as_bytes();
        if b.len() <= SHORT_LEN {
            let (key, len) = (short_key(b), b.len());
            let hash = short_hash(key, len);
            if let Some(e) = self.short.find(hash, |e| e.key == key && e.len as usize == len) {
                return e.id;
            }
            let id = self.entries.add(self.bytes.pushn(b));
            let entry = ShortEntry { key, len: len as u8, id };
            self.short.insert_unique(hash, entry, |e| short_hash(e.key, e.len as usize));
            return id;
        }
        let hash = content_hash(b);
        let Interner { bytes, entries, long, .. } = self;
        if let Some(id) = long.find(hash, |&id| Self::get_str(bytes, entries, id) == s) {
            return *id;
        }
        let id = entries.add(bytes.pushn(b));
        long.insert_unique(hash, id, |&id| {
            content_hash(Self::get_str(bytes, entries, id).as_bytes())
        });
        id
    }

    fn lookup(&self, s: &str) -> Option<StringId> {
        let b = s.as_bytes();
        if b.len() <= SHORT_LEN {
            let (key, len) = (short_key(b), b.len());
            let hash = short_hash(key, len);
            return self.short.find(hash, |e| e.key == key && e.len as usize == len).map(|e| e.id);
        }
        let hash = content_hash(b);
        self.long.find(hash, |&id| self.get(id) == s).copied()
    }

    pub fn snap(&self, w: &mut crate::snap::SnapWriter) {
        self.bytes.snap(w);
        self.entries.snap(w);
    }

    pub fn restore(&mut self, r: &mut crate::snap::SnapReader) {
        self.bytes.restore(r);
        self.entries.restore(r);
        self.short.clear();
        self.long.clear();
        let Interner { bytes, entries, short, long } = self;
        for (id, slice) in entries.iter_with_ids() {
            let b = bytes.getn(*slice);
            if b.len() <= SHORT_LEN {
                let entry = ShortEntry { key: short_key(b), len: b.len() as u8, id };
                short.insert_unique(short_hash(entry.key, b.len()), entry, |e| {
                    short_hash(e.key, e.len as usize)
                });
            } else {
                long.insert_unique(content_hash(b), id, |&id| {
                    content_hash(Self::get_str(bytes, entries, id).as_bytes())
                });
            }
        }
    }
}

pub struct IdentPool {
    pool: std::cell::RefCell<Interner>,
    /// b for builtins
    pub(crate) b: BuiltinIdents,
    /// f for functions
    pub(crate) f: BuiltinFunctions,
}
impl IdentPool {
    pub fn intern(&self, s: impl AsRef<str>) -> StringId {
        self.pool.borrow_mut().intern(s.as_ref())
    }
    pub fn intern_mut(&mut self, s: &str) -> StringId {
        self.pool.get_mut().intern(s)
    }
    pub fn lookup(&self, s: impl AsRef<str>) -> Option<StringId> {
        unsafe { &*self.pool.as_ptr() }.lookup(s.as_ref())
    }
    pub fn get_string(&self, id: StringId) -> &'static str {
        unsafe { &*self.pool.as_ptr() }.get(id)
    }

    pub fn snap(&self, w: &mut crate::snap::SnapWriter) {
        w.write_section("idents");
        self.pool.borrow().snap(w);
        w.write_t(&self.b);
        w.write_t(&self.f);
    }

    pub fn restore(&mut self, r: &mut crate::snap::SnapReader) {
        r.section("idents");
        self.pool.get_mut().restore(r);
        self.b = r.read_t();
        self.f = r.read_t();
    }

    pub fn len(&self) -> usize {
        self.pool.borrow().entries.len()
    }

    /// All interned strings in insertion order.
    pub fn iter(&self) -> impl Iterator<Item = (StringId, &'static str)> {
        let pool = self.pool.borrow();
        pool.entries
            .iter_with_ids()
            .map(|(id, slice)| {
                (id, unsafe { std::str::from_utf8_unchecked(pool.bytes.getn(*slice)) })
            })
            .collect::<Vec<_>>()
            .into_iter()
    }

    /// Total bytes of string content in the pool.
    pub fn content_bytes(&self) -> usize {
        self.pool.borrow().entries.iter().map(|s| s.len() as usize).sum()
    }

    #[allow(non_snake_case)]
    pub fn make(mem: &mut Mem<ParsedProgram>) -> Self {
        let mut pool = Interner::make();
        let empty = pool.intern("");
        debug_assert_eq!(empty, StringId::EMPTY);

        macro_rules! intern {
            ($name: expr) => {
                pool.intern($name)
            };
        }

        macro_rules! intern_path {
            ($($name: expr),*) => {
                mem.pushn(&[$(IdentSpanned::make_anon($name)),*])
            }
        }

        let b = BuiltinIdents {
            null: intern!("null"),
            main: intern!("main"),
            next: intern!("next"),
            _self: intern!("_self"),
            self_: intern!("self"),
            it: intern!("it"),
            string: intern!("string"),
            len: intern!("len"),
            iter: intern!("iter"),
            it_index: intern!("it-index"),
            as_: intern!("as"),
            low: intern!("low"),
            trunc: intern!("trunc"),
            to_f32: intern!("to-f32"),
            to_f64: intern!("to-f64"),
            narrow: intern!("narrow"),
            list: intern!("list"),
            with_capacity: intern!("with-capacity"),
            list_lit: intern!("__list_lit"),
            optelse_lhs: intern!("optelse_lhs"),
            lambda_env_var_name: intern!("__lambda_env"),
            fn_ptr: intern!("fn_ptr"),
            env_ptr: intern!("env_ptr"),
            state: intern!("state"),
            table: intern!("table"),
            asterisk: intern!("*"),
            index_ref: intern!("index-ref"),
            bang: intern!("!"),
            amp: intern!("&"),
            payload: intern!("payload"),
            load: intern!("load"),
            load_async: intern!("load-async"),
            loaded_version: intern!("loaded-version"),
            watch: intern!("watch"),
            reload: intern!("reload"),
            load_ns: intern!("load-ns"),
            load_ns_async: intern!("load-ns-async"),
            ns_version: intern!("ns-version"),
            watch_ns: intern!("watch-ns"),
            try_: intern!("try"),
            try_value: intern!("try_value"),
            defer_value: intern!("defer_value"),
            if_target: intern!("if_target"),
            to_dyn: intern!("to-dyn"),
            to_static: intern!("to-static"),
            from_static: intern!("from-static"),
            equals: intern!("equals"),
            tag: intern!("tag"),
            tag_enum: intern!("tag-enum"),
            element: intern!("element"),
            value: intern!("value"),
            module: intern!("module"),
            module_params: intern!("module-params"),
            setup: intern!("setup"),
            setup_ctx: intern!("setup-ctx"),
            build_config: intern!("build-config"),
            build_request: intern!("build-request"),
            build: intern!("build"),
            editor_settings: intern!("editor-settings"),
            editor: intern!("editor"),
            root_module_name: intern!("_root"),
            core: intern!("core"),
            std: intern!("std"),
            k1: intern!("k1"),
            types: intern!("types"),
            optref: intern!("optref"),
            type_schema: intern!("type-schema"),
            type_info: intern!("type-info"),
            impl_info: intern!("impl-info"),
            impl_of: intern!("impl-of"),
            int_kind: intern!("int-kind"),
            int_value: intern!("int-value"),
            float_kind: intern!("float-kind"),
            float_value: intern!("float-value"),
            type_id: intern!("type-id"),
            layout: intern!("layout"),
            source_location: intern!("source-location"),
            array: intern!("array"),
            vector: intern!("vector"),
            pre: intern!("pre"),
            iterator: intern!("iterator"),
            iterable: intern!("iterable"),
            iterable_var: intern!("__iterable"),
            opt: intern!("opt"),
            dyn_: intern!("dyn"),
            opaque: intern!("opaque"),
            ordering: intern!("ordering"),
            c_varargs: intern!("c-varargs"),
            buffer: intern!("buffer"),
            mem: intern!("mem"),
            span: intern!("span"),
            add: intern!("add"),
            sub: intern!("sub"),
            mul: intern!("mul"),
            div: intern!("div"),
            rem: intern!("rem"),
            scalar_cmp: intern!("scalar-cmp"),
            sum: intern!("sum"),
            writer: intern!("writer"),
            print: intern!("print"),
            print_precise: intern!("print-precise"),
            int_bits: intern!("int-bits"),
            neg: intern!("neg"),
            overflow_arith: intern!("overflow-arith"),
            test: intern!("test"),
            outcome: intern!("outcome"),
            invoke: intern!("invoke"),
            lt: intern!("lt"),
            le: intern!("le"),
            gt: intern!("gt"),
            ge: intern!("ge"),
            string_builder: intern!("string-builder"),
            code: intern!("code"),
            code_span: intern!("code-span"),
            code_token: intern!("code-token"),
            code_builder: intern!("code-builder"),
            builder: intern!("builder"),
            bitwise: intern!("bitwise"),
            arena_tmp: intern!("arena-tmp"),
            t: intern!("t"),
            phony: intern!("phony"),
            underscore: intern!("_"),
            none: intern!("none"),
            some: intern!("some"),
            test_compile: intern!("test-compile"),
            write: intern!("write"),
            writeln: intern!("writeln"),
            fmt: intern!("fmt"),
            subject: intern!("subject"),
            fmtargs: intern!("fmtargs"),
            e: intern!("e"),
            comparable: intern!("comparable"),
            true_: intern!("true"),
            false_: intern!("false"),
            return_: intern!("return"),
            break_: intern!("break"),
            continue_: intern!("continue"),
            packed: intern!("packed"),
            type_of: intern!("type-of"),
            static_: intern!("static"),
            char: intern!("char"),
            bool: intern!("bool"),
            ptr: intern!("ptr"),
            int: intern!("int"),
            float: intern!("float"),
            enum_: intern!("enum"),
            struct_: intern!("struct"),
            union: intern!("union"),
            reference: intern!("reference"),
            either: intern!("either"),
            other: intern!("other"),
            never: intern!("never"),
            function: intern!("function"),
            function_pointer: intern!("function-pointer"),
            named_function: intern!("named-function"),
            base_struct: intern!("base_struct"),
            newline: intern!("\n"),
        };

        macro_rules! make_fn {
            ($path: expr, $name: expr) => {{
                let path = $path;
                let name = $name;
                QIdent::make(mem, path, name, Span::NONE)
            }};
        }

        let path_core_list = intern_path!(b.core, b.list);
        let list_with_capacity = make_fn!(path_core_list, b.with_capacity);
        let list_push = make_fn!(path_core_list, intern!("push"));
        let list_from_span = make_fn!(path_core_list, intern!("from-span"));

        let path_core_iterator = intern_path!(b.core, b.iterator);
        let Iterator_next = make_fn!(path_core_iterator, b.next);

        let path_core_iterable = intern_path!(b.core, b.iterable);
        let Iterable_iterator = make_fn!(path_core_iterable, intern!("iterator"));

        let path_core = intern_path!(b.core);
        let core_checked_index = make_fn!(path_core, intern!("checked-index"));
        let core_enum_unknown_name = make_fn!(path_core, intern!("enum-unknown-name"));

        let path_core_print = intern_path!(b.core, b.print);
        let core_print_print_to = make_fn!(path_core_print, intern!("print-to"));
        let path_core_print_precise = intern_path!(b.core, b.print_precise);
        let core_print_precise_print_precise_to =
            make_fn!(path_core_print_precise, intern!("print-precise-to"));

        let path_fmt_pad = intern_path!(b.core, b.fmt, intern!("pad"));
        let fmt_pad_new = make_fn!(path_fmt_pad, intern!("new"));
        let fmt_pad_group = make_fn!(path_fmt_pad, intern!("group"));
        let fmt_pad_align_left = make_fn!(path_fmt_pad, intern!("align-left"));
        let fmt_pad_align_right = make_fn!(path_fmt_pad, intern!("align-right"));
        let fmt_pad_align_center = make_fn!(path_fmt_pad, intern!("align-center"));
        let fmt_pad_align_zeros = make_fn!(path_fmt_pad, intern!("align-zeros"));

        let path_try = intern_path!(b.try_);
        let try__is_ok: QIdent = make_fn!(path_try, intern!("is-ok"));
        let try__get_value: QIdent = make_fn!(path_try, intern!("get-value"));
        let try__get_error: QIdent = make_fn!(path_try, intern!("get-error"));
        let try__error: QIdent = make_fn!(path_try, intern!("error"));

        let path_core_buffer = intern_path!(b.core, b.buffer);
        let buffer_allocate: QIdent = make_fn!(path_core_buffer, intern!("allocate"));
        let buffer_index_unchecked: QIdent = make_fn!(path_core_buffer, intern!("index-unchecked"));
        let buffer_from_span: QIdent = make_fn!(path_core_buffer, intern!("from-span"));

        let path_mem = intern_path!(b.mem);
        let mem_new: QIdent = make_fn!(path_mem, intern!("new"));

        let path_core_span = intern_path!(b.core, b.span);
        let span_wrapBuffer: QIdent = make_fn!(path_core_span, intern!("wrap-buffer"));
        let span_to_array: QIdent = make_fn!(path_core_span, intern!("to-array"));

        let path_core_equals = intern_path!(b.core, b.equals);
        let equals__equals: QIdent = make_fn!(path_core_equals, b.equals);
        let equals__not_equals: QIdent = make_fn!(path_core_equals, intern!("not-equals"));

        let add__add: QIdent = make_fn!(intern_path!(b.add), b.add);
        let sub__sub: QIdent = make_fn!(intern_path!(b.sub), b.sub);
        let mul__mul: QIdent = make_fn!(intern_path!(b.mul), b.mul);
        let div__div: QIdent = make_fn!(intern_path!(b.div), b.div);
        let rem__rem: QIdent = make_fn!(intern_path!(b.rem), b.rem);

        let path_scalar_cmp = intern_path!(b.scalar_cmp);
        let ScalarCmp_lt: QIdent = make_fn!(path_scalar_cmp, b.lt);
        let ScalarCmp_le: QIdent = make_fn!(path_scalar_cmp, b.le);
        let ScalarCmp_gt: QIdent = make_fn!(path_scalar_cmp, b.gt);
        let ScalarCmp_ge: QIdent = make_fn!(path_scalar_cmp, b.ge);

        let path_stringbuilder = intern_path!(b.core, b.string_builder);
        let StringBuilder_new: QIdent = make_fn!(path_stringbuilder, intern!("new"));
        let StringBuilder_build: QIdent = make_fn!(path_stringbuilder, intern!("build"));

        let path_codebuilder = intern_path!(b.core, b.code_builder);
        let CodeBuilder_new: QIdent = make_fn!(path_codebuilder, intern!("new"));
        let CodeBuilder_build: QIdent = make_fn!(path_codebuilder, intern!("build"));
        let CodeBuilder_write_code: QIdent = make_fn!(path_codebuilder, intern!("write-code"));
        let CodeBuilder_write_token: QIdent = make_fn!(path_codebuilder, intern!("write-token"));
        let CodeBuilder_write_tokens: QIdent = make_fn!(path_codebuilder, intern!("write-tokens"));
        let CodeBuilder_write_spanned: QIdent =
            make_fn!(path_codebuilder, intern!("write-spanned"));

        let path_core_bitwise = intern_path!(b.core, b.bitwise);
        let bitwise_and = make_fn!(path_core_bitwise, intern!("bit-and"));
        let bitwise_or = make_fn!(path_core_bitwise, intern!("bit-or"));
        let bitwise_xor = make_fn!(path_core_bitwise, intern!("xor"));
        let bitwise_shl = make_fn!(path_core_bitwise, intern!("shift-left"));
        let bitwise_shr = make_fn!(path_core_bitwise, intern!("shift-right"));

        let path_core_test_outcome = intern_path!(b.core, b.test, b.outcome);
        let test_outcome_failure = make_fn!(path_core_test_outcome, intern!("failure"));
        let path_core_k1_test = intern_path!(b.core, b.k1, b.test);
        let test_suite = make_fn!(path_core_k1_test, intern!("suite"));
        let test_runner_main = make_fn!(intern_path!(b.std, intern!("test-runner")), b.main);
        let types_type_id_impl_of = make_fn!(intern_path!(b.core, b.types, b.type_id), b.impl_of);

        let f = BuiltinFunctions {
            list_with_capacity,
            list_push,
            list_from_span,
            Iterator_next,
            Iterable_iterator,
            try__is_ok,
            try__get_value,
            try__get_error,
            try__error,
            core_checked_index,
            core_enum_unknown_name,
            core_print_print_to,
            core_print_precise_print_precise_to,
            fmt_pad_new,
            fmt_pad_group,
            fmt_pad_align_left,
            fmt_pad_align_right,
            fmt_pad_align_center,
            fmt_pad_align_zeros,
            buffer_allocate,
            buffer_index_unchecked,
            buffer_from_span,
            mem_new,
            span_wrapBuffer,
            span_to_array,
            equals__equals,
            equals__not_equals,
            add__add,
            sub__sub,
            mul__mul,
            div__div,
            rem__rem,
            ScalarCmp_lt,
            ScalarCmp_le,
            ScalarCmp_gt,
            ScalarCmp_ge,
            StringBuilder_new,
            StringBuilder_build,
            CodeBuilder_new,
            CodeBuilder_build,
            CodeBuilder_write_code,
            CodeBuilder_write_token,
            CodeBuilder_write_tokens,
            CodeBuilder_write_spanned,
            bitwise_and,
            bitwise_or,
            bitwise_xor,
            bitwise_shl,
            bitwise_shr,
            test_outcome_failure,
            test_suite,
            test_runner_main,
            types_type_id_impl_of,
        };

        Self { pool: std::cell::RefCell::new(pool), b, f }
    }
}

#[cfg(test)]
mod test {
    use super::*;

    fn make_pool() -> IdentPool {
        let mut mem = Mem::make();
        IdentPool::make(&mut mem)
    }

    #[test]
    fn short_key_packs_bytes_little_endian() {
        let src = b"abcdefgh";
        for len in 0..=SHORT_LEN {
            let mut expected = 0u64;
            for (i, &byte) in src[..len].iter().enumerate() {
                expected |= (byte as u64) << (8 * i);
            }
            assert_eq!(short_key(&src[..len]), expected, "len {len}");
        }
    }

    #[test]
    fn intern_dedup_and_roundtrip() {
        let p = make_pool();
        let a = p.intern("hello");
        let b = p.intern("hello");
        let c = p.intern("world");
        assert_eq!(a, b);
        assert_ne!(a, c);
        assert_eq!(p.get_string(a), "hello");
        assert_eq!(p.get_string(c), "world");
        assert_eq!(p.lookup("hello"), Some(a));
        assert_eq!(p.lookup("nope"), None);
        assert_eq!(p.intern(""), p.intern(""));
    }

    #[test]
    fn builtins_resolve() {
        let p = make_pool();
        assert_eq!(p.lookup("null"), Some(p.b.null));
        assert_eq!(p.get_string(p.b.self_), "self");
    }

    #[test]
    fn big_strings_use_sampled_hash_and_still_dedup() {
        let p = make_pool();
        let big_a: String = "a".repeat(100_000);
        let mut big_b = big_a.clone();
        // Differs only outside the sampled windows (head/mid/tail 64 bytes)
        big_b.replace_range(200..201, "b");

        let a1 = p.intern(&big_a);
        let a2 = p.intern(&big_a);
        let b1 = p.intern(&big_b);
        assert_eq!(a1, a2);
        assert_ne!(a1, b1);
        assert_eq!(p.get_string(a1), big_a);
        assert_eq!(p.get_string(b1), big_b);
        assert_eq!(p.lookup(&big_a), Some(a1));
    }

    #[test]
    fn pointers_stable_across_growth() {
        let p = make_pool();
        let id = p.intern("stable");
        let ptr_before = p.get_string(id).as_ptr();
        for i in 0..100_000 {
            p.intern(format!("filler_{i}"));
        }
        assert_eq!(p.get_string(id).as_ptr(), ptr_before);
    }
}
