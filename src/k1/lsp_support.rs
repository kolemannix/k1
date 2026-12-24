use crate::kmem::Mem;
use crate::lex::{Span, TokenKind, is_ident_char, lex};
use crate::parse::{FileId, ParsedExpr, ParsedId, ParsedProgram, StringId};
use crate::typer::dump::TypeDisplayMode;
use crate::typer::scopes::{Provenance, ScopeId, ScopeMember};
use crate::typer::types::{BuiltinMemberKind, FnParamKind, Type};
use crate::{SV8, typer::*};
use fxhash::FxHashSet;
use smallvec::smallvec;

pub enum LangItem {
    Expr(TypedExprId),
    Defn(ParsedId),
}

pub fn is_point_in_span(
    ast: &ParsedProgram,
    file_id: FileId,
    line: u32,
    col: u32,
    span: Span,
) -> bool {
    let source = ast.sources.get(file_id);
    let Some(line_info) = source.get_line(&ast.mem, line as usize) else {
        return false;
    };
    let point = source.base + line_info.start_char + col;
    span.global_start <= point && point < span.end()
}

pub fn find_entity_at_point(
    k1: &TypedProgram,
    file_id: FileId,
    // 0-based
    line: u32,
    // 0-based
    col: u32,
) -> Option<LsEntity> {
    let ls_entities = k1.ls_entities.borrow();
    if let Some(entities) = ls_entities.get(&file_id) {
        for entity in entities {
            if is_point_in_span(&k1.ast, file_id, line, col, entity.span) {
                return Some(*entity);
            }
        }
    }
    None
}

pub fn get_hover_message_for_entity(k1: &mut TypedProgram, entity: LsEntity) -> String {
    match entity.kind {
        LsEntityKind::Namespace(ns_id) => {
            let ns = k1.namespaces.get(ns_id);
            let companion_type = match ns.companion_type_id {
                None => "None".to_string(),
                Some(type_id) => format!("Companion Type: {}", k1.type_id_to_string(type_id)),
            };
            let ns_name_qualified = k1.namespace_id_to_string(ns_id);
            format!("ns {ns_name_qualified}. {companion_type}")
        }
        LsEntityKind::Function { function_id, is_defn } => {
            format!(
                "{}\n{}",
                if is_defn { "Function" } else { "Call" },
                k1.function_id_to_string(function_id, false)
            )
        }
        LsEntityKind::Ability(ability_id) => {
            let ability = k1.abilities.get(ability_id);
            let mut msg = "ability ".to_string();
            k1.write_namespace_path(&mut msg, k1.scopes.nearest_parent_namespace(ability.scope_id));
            for function_ref in k1.mem.getn(ability.functions) {
                msg.push('\n');
                msg.push_str(&k1.function_id_to_string(function_ref.function_id, false));
            }
            msg
        }
        LsEntityKind::Variable { variable_id } => {
            let v = k1.variables.get(variable_id);
            let kind_str = match v.kind {
                VariableKind::FnParam(_) => "Param".to_string(),
                VariableKind::Stack => "Local".to_string(),
                VariableKind::StackSynthetic => "Compiler-generated".to_string(),
                VariableKind::Global(global_id) => {
                    let global = k1.globals.get(global_id);
                    format!(
                        "Global const={}, export={}",
                        global.is_constant,
                        global.linkage.is_exported()
                    )
                }
            };
            let type_str = k1.type_id_to_string(v.type_id);
            format!("{}\n{}", type_str, kind_str)
        }
        LsEntityKind::Type { type_id, applied_type_id } => {
            let layout_string = match k1.get_layout(type_id) {
                None => "No layout".to_string(),
                Some(layout) => format!("Size: {}, Align: {}", layout.size, layout.align),
            };
            let type_string = k1.type_id_to_string_ext(type_id, TypeDisplayMode::Expand);
            let applied_type_string = match applied_type_id {
                None => "".to_string(),
                Some(type_id) => format!("Applied: {}", k1.type_id_to_string(type_id)),
            };
            format!("{type_string}\n{layout_string}\n{applied_type_string}")
        }
        LsEntityKind::Variant { type_id, .. } => {
            let layout_string = match k1.get_layout(type_id) {
                None => "No layout".to_string(),
                Some(layout) => format!("Size: {}, Align: {}", layout.size, layout.align),
            };
            let type_string = k1.type_id_to_string(type_id);
            format!("{type_string}\n{layout_string}")
        }
        LsEntityKind::StructField { type_id, field_index } => {
            let struct_type = k1.types.get(type_id).as_struct().unwrap();
            let field = k1.mem.get_nth(struct_type.fields, field_index as usize);
            let field_type_string = k1.type_id_to_string(field.type_id);
            format!("{}: {}", k1.ident_str(field.name), field_type_string)
        }
    }
}

pub fn get_entity_definition_span(k1: &TypedProgram, entity_kind: LsEntityKind) -> Span {
    let span = match entity_kind {
        LsEntityKind::Namespace(ns_id) => {
            k1.ast.get_span_for_id(k1.namespaces.get(ns_id).parsed_id)
        }
        LsEntityKind::Function { function_id, .. } => k1.get_function_span(function_id),
        LsEntityKind::Ability(ability_id) => {
            k1.ast.get_span_for_id(ParsedId::Ability(k1.abilities.get(ability_id).ast_id))
        }
        LsEntityKind::Variable { variable_id } => k1.variables.get(variable_id).defn_span,
        LsEntityKind::Type { type_id, .. } => match k1.get_defn_info(type_id) {
            Some(d) => k1.ast.get_span_for_id(d.ast_id),
            None => Span::NONE,
        },
        LsEntityKind::Variant { type_id, variant_index } => match k1.types.get(type_id) {
            Type::Sum(sum) => {
                let variant = k1.sum_variant_by_index(sum.variants, variant_index);
                variant.name_span
            }
            Type::Enum(enum_type) => {
                let member = k1.mem.get_nth(enum_type.member_values, variant_index as usize);
                member.name_span
            }
            _ => {
                eprintln!("Invalid Variant entity; type is not a sum or enum!");
                Span::NONE
            }
        },
        LsEntityKind::StructField { type_id, field_index, .. } => match k1.types.get(type_id) {
            Type::Struct(struct_type) => {
                let field = k1.mem.get_nth(struct_type.fields, field_index as usize);
                field.span
            }
            _ => {
                eprintln!("Invalid StructField entity; type is not a struct!");
                Span::NONE
            }
        },
    };
    k1.remap_call_arg_span(span)
}

pub fn splice_completion_marker(content: &str, mut offset: usize) -> String {
    offset = offset.min(content.len());
    while offset > 0 && !content.is_char_boundary(offset) {
        offset -= 1;
    }
    let bytes = content.as_bytes();
    let mut wstart = offset;
    while wstart > 0 && is_ident_char(bytes[wstart - 1] as char) {
        wstart -= 1;
    }
    let mut wend = offset;
    while wend < bytes.len() && is_ident_char(bytes[wend] as char) {
        wend += 1;
    }
    let mut spliced = format!("{}{}", &content[..wstart], COMPLETION_MARKER);
    let mut cursor_end = spliced.len();
    spliced.push_str(&content[wend..]);

    let mut mem: Mem = Mem::make();
    loop {
        mem.reset(false);
        // Delimiters open at the cursor, and how many the text leaves unclosed
        let lexed = lex(&mut mem, &spliced);
        let mut is_marker_code = false;
        let mut open: Vec<(char, Option<char>)> = Vec::new();
        let mut unclosed = 0isize;
        let mut open_string_quote = None;
        for token in lexed.tokens {
            let token_start = lexed.get_token_start_len(*token).0 as usize;
            let interpolated_quote = open_string_quote;
            open_string_quote = match token.kind.as_string() {
                Some(string) if !string.done => Some(string.delim.char()),
                _ => None,
            };
            let closer = match token.kind {
                TokenKind::OpenParen => ')',
                TokenKind::OpenBracket => ']',
                TokenKind::OpenBrace => '}',
                TokenKind::CloseParen | TokenKind::CloseBracket | TokenKind::CloseBrace => {
                    unclosed -= 1;
                    if token_start < cursor_end {
                        open.pop();
                    }
                    continue;
                }
                TokenKind::Ident => {
                    is_marker_code |= token_start == wstart;
                    continue;
                }
                _ => continue,
            };
            unclosed += 1;
            if token_start < cursor_end {
                open.push((closer, interpolated_quote));
            }
        }
        if !is_marker_code {
            return spliced;
        }

        // An interpolation its line leaves open: close it and its string, then lex again
        let line_rest = spliced[cursor_end..].lines().next().unwrap_or("");
        if let Some(depth) = open.iter().rposition(|(_, quote)| quote.is_some())
            && !line_rest.contains('}')
        {
            let mut closing = String::new();
            for (closer, _) in open[depth..].iter().rev() {
                closing.push(*closer);
            }
            if open[depth].1 == Some('"') && !line_rest.contains('"') {
                closing.push('"');
            }
            spliced.insert_str(cursor_end, &closing);
            cursor_end += closing.len();
            continue;
        }

        // The rest close behind the cursor
        let mut closers = String::new();
        for (closer, _) in open.iter().rev().take(unclosed.max(0) as usize) {
            closers.push(*closer);
        }
        spliced.insert_str(cursor_end, &closers);
        return spliced;
    }
}

pub struct CompletionCandidate {
    pub label: String,
    pub kind: NameKind,
    pub detail: String,
    pub sort_group: u8,
    /// LSP snippet text inserted instead of the label
    pub snippet: Option<String>,
}

impl CompletionCandidate {
    fn new(label: &str, kind: NameKind, detail: String, sort_group: u8) -> Self {
        CompletionCandidate { label: label.to_string(), kind, detail, sort_group, snippet: None }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub enum NameKind {
    Field,
    Variant,
    Method,
    Variable,
    Function,
    Type,
    Namespace,
    Ability,
    Keyword,
}

const KEYWORDS: &[&str] = &[
    "fn", "let", "mut", "and", "or", "if", "else", "while", "loop", "ns", "for", "in", "ability",
    "impl", "is", "not", "where", "context", "use", "require", "defer", "return", "break",
    "continue",
];

pub fn collect_completions(
    k1: &mut TypedProgram,
    site: CompletionSite,
) -> Vec<CompletionCandidate> {
    let mut items: Vec<CompletionCandidate> = vec![];
    let mut keywords: &[&str] = &[];
    match site {
        CompletionSite::Member { receiver_type_id, scope_id } => {
            let base_type_id = k1.get_type_id_dereferenced(receiver_type_id);

            // Struct fields
            if let Type::Struct(st) = k1.types.get(k1.get_type_family_type(base_type_id)) {
                for field in k1.mem.getn(st.fields) {
                    items.push(CompletionCandidate::new(
                        k1.ident_str(field.name),
                        NameKind::Field,
                        k1.type_id_to_string(field.type_id),
                        0,
                    ));
                }
            }

            // Builtin members
            let mut seen_methods = FxHashSet::default();
            let receiver = k1.type_id_to_string(receiver_type_id);
            k1.visit_builtin_members(receiver_type_id, |name, kind| {
                let label = k1.ident_str(name);
                let (type_params, result, sort_group) = match kind {
                    BuiltinMemberKind::Field(type_id) => {
                        let detail = k1.type_id_to_string(type_id);
                        items.push(CompletionCandidate::new(label, NameKind::Field, detail, 0));
                        return;
                    }
                    BuiltinMemberKind::TagEnum => {
                        let detail = format!("{}.tag-enum", k1.type_id_to_string(base_type_id));
                        items.push(CompletionCandidate::new(label, NameKind::Field, detail, 0));
                        return;
                    }
                    BuiltinMemberKind::Method(type_id) => ("", k1.type_id_to_string(type_id), 1),
                    BuiltinMemberKind::ToTarget => ("[t]", "'t".to_string(), 2),
                    BuiltinMemberKind::ToDyn(None) => ("[t]", "dyn['t]".to_string(), 2),
                    BuiltinMemberKind::ToDyn(Some(function_type)) => {
                        ("", format!("dyn[{}]", k1.type_id_to_string(function_type)), 2)
                    }
                };
                seen_methods.insert(name);
                let detail = format!("fn {label}{type_params}(self: {receiver}): {result}");
                items.push(CompletionCandidate::new(label, NameKind::Method, detail, sort_group));
            });

            // Dynamic dispatch: the slots of an ability object
            let tmp_mark = k1.tmp.mark();
            if let Type::AbilityObject(ao) = *k1.types.get(base_type_id) {
                let ability = *k1.abilities.get(ao.signature.specialized_ability_id);
                let table = k1.get_ability_object_table_type(&ao);
                let pairs = k1.get_ability_impl_subst_pairs(ao.signature, base_type_id);
                for slot in k1.mem.getn(k1.types.get(table).expect_struct().fields) {
                    if !seen_methods.insert(slot.name) {
                        continue;
                    }
                    let fn_ref = ability.find_function_by_name(&k1.mem, slot.name).unwrap();
                    let declared_type = k1.get_function(fn_ref.function_id).type_id;
                    let function_type = k1.substitute_in_type(declared_type, &pairs);
                    let signature =
                        FunctionSignature::make_no_generics(Some(slot.name), function_type);
                    let detail =
                        k1.function_signature_to_string(&signature, Some(fn_ref.function_id));
                    items.push(CompletionCandidate::new(
                        k1.ident_str(slot.name),
                        NameKind::Method,
                        format!("fn {detail}"),
                        1,
                    ));
                }
            }

            // Method scopes: the array and vector builtins, then the type's companion
            let builtin_scope = k1.get_builtin_method_scope(base_type_id);
            let companion_scope =
                k1.get_companion_namespace(base_type_id).map(|ns| k1.namespaces.get(ns).scope_id);
            for (method_scope, methods_only) in [(builtin_scope, false), (companion_scope, true)] {
                let Some(method_scope) = method_scope else { continue };
                for (name, function_id, _) in k1.scopes.iter_scope_functions(method_scope) {
                    if (!methods_only || k1.get_function(function_id).is_method())
                        && seen_methods.insert(name)
                    {
                        let (label, detail) =
                            (k1.ident_str(name), k1.function_id_to_string(function_id, false));
                        items.push(CompletionCandidate::new(label, NameKind::Method, detail, 1));
                    }
                }
            }

            // Ability methods: the impl the compiler's search finds for each ability
            let mut ability_names = k1.tmp.new_list(0);
            for (ability_id, ability) in k1.abilities.iter_with_ids() {
                if ability.base_ability_id == ability_id {
                    ability_names.push_grow(&mut k1.tmp, ability.name);
                }
            }
            let ability_ids =
                k1.collect_method_ability_ids(scope_id, receiver_type_id, ability_names.as_slice());
            let self_type_id = k1.get_type_family_type(receiver_type_id);
            for ability_id in ability_ids.as_slice() {
                let Ok((impl_handle, _)) = k1.find_or_generate_ability_impl_for_type(
                    self_type_id,
                    *ability_id,
                    &[],
                    true,
                    scope_id,
                    Span::NONE,
                ) else {
                    continue;
                };
                let impl_id = impl_handle.full_impl_id;
                for fn_ref in k1.mem.getn(k1.abilities.get(*ability_id).functions) {
                    if !k1.get_function(fn_ref.function_id).is_method()
                        || seen_methods.contains(&fn_ref.function_name)
                    {
                        continue;
                    }
                    let Ok((_, signature)) = k1.resolve_ability_impl_fn_callee(
                        impl_id,
                        fn_ref.index,
                        scope_id,
                        Span::NONE,
                    ) else {
                        continue;
                    };
                    seen_methods.insert(fn_ref.function_name);
                    let detail =
                        k1.function_signature_to_string(&signature, Some(fn_ref.function_id));
                    items.push(CompletionCandidate::new(
                        k1.ident_str(fn_ref.function_name),
                        NameKind::Method,
                        format!("fn {detail}"),
                        1,
                    ));
                }
            }
            k1.tmp.reset_to(tmp_mark);

            // Sum accessors: the fallback once nothing else has the name
            if let Type::Sum(sum) = *k1.types.get(base_type_id) {
                for variant in k1.mem.getn(sum.variants) {
                    let Some(payload) = variant.payload else { continue };
                    let label = format!("{SUM_ACCESSOR_PREFIX}{}", k1.ident_str(variant.name));
                    if seen_methods.insert(k1.ast.idents.intern(&label)) {
                        let is_value = receiver_type_id == base_type_id;
                        let view = if is_value { payload } else { k1.add_reference_type(payload) };
                        let result = k1.synth_optional_type(view);
                        let result = k1.type_id_to_string(result);
                        let detail = format!("fn {label}(self: {receiver}): {result}");
                        items.push(CompletionCandidate::new(&label, NameKind::Method, detail, 1));
                    }
                }
            }
        }
        CompletionSite::Scope { scope_id } | CompletionSite::CallArg { scope_id, .. } => {
            collect_scope_chain(k1, scope_id, &mut items);
            keywords = KEYWORDS;
        }
        CompletionSite::Annotation { scope_id } => {
            let k1: &TypedProgram = k1;
            let mut seen = Seen::default();
            k1.scopes.visit_annotation_scopes(
                scope_id,
                k1.ast.idents.b.annotations,
                |_, candidate, _| {
                    collect_completion_candidates_in_scope_immediate(
                        k1, candidate, &mut seen, &mut items, true,
                    );
                    true
                },
            );
        }
        CompletionSite::Path { path_scope_id, is_absolute } => {
            collect_completion_candidates_in_scope_immediate(
                k1,
                path_scope_id,
                &mut Seen::default(),
                &mut items,
                true,
            );
            if is_absolute {
                for name in k1.scopes.iter_module_names(path_scope_id) {
                    items.push(CompletionCandidate::new(
                        k1.ident_str(name),
                        NameKind::Namespace,
                        "module".to_string(),
                        5,
                    ));
                }
            }
        }
        CompletionSite::TypeMember { type_id, access } => {
            let tmp_mark = k1.tmp.mark();
            let tmp = k1.get_tmp_unsafe();
            let mut members = tmp.new_list(0);
            k1.visit_type_members(type_id, access, |name, kind| {
                if members.iter().all(|(seen, _)| *seen != name) {
                    members.push_grow(tmp, (name, kind));
                }
            });
            for &(name, kind) in members.iter() {
                let member_type_id = k1.eval_type_member(type_id, kind);
                items.push(CompletionCandidate::new(
                    k1.ident_str(name),
                    NameKind::Type,
                    k1.type_id_to_string(member_type_id),
                    0,
                ));
            }
            k1.tmp.reset_to(tmp_mark);
        }
        CompletionSite::Variant { type_id } => {
            let type_id = match k1.types.get(type_id) {
                Type::Generic(g) => g.inner,
                _ => type_id,
            };
            match k1.types.get(type_id) {
                Type::Sum(sum) => {
                    for v in k1.mem.getn(sum.variants) {
                        items.push(CompletionCandidate::new(
                            k1.ident_str(v.name),
                            NameKind::Variant,
                            match v.payload {
                                Some(payload) => k1.type_id_to_string(payload),
                                None => String::new(),
                            },
                            0,
                        ));
                    }
                }
                Type::Enum(e) => {
                    for v in k1.mem.getn(e.member_values) {
                        items.push(CompletionCandidate::new(
                            k1.ident_str(v.name),
                            NameKind::Variant,
                            format!("= {}", v.int_value),
                            0,
                        ));
                    }
                }
                _ => {}
            }
        }
        CompletionSite::StructField { type_id, parsed_struct_id } => {
            let Type::Struct(st) = k1.types.get(type_id) else { return items };
            let ParsedExpr::Struct(parsed) = k1.ast.exprs.get(parsed_struct_id) else {
                return items;
            };
            let present = k1.ast.mem.getn(k1.ast.mem.get(*parsed).fields);
            let mut all_fields = String::new();
            for field in k1.mem.getn(st.fields) {
                if present.iter().any(|f| f.name == field.name) {
                    continue;
                }
                let name = k1.ident_str(field.name);
                if !all_fields.is_empty() {
                    all_fields.push_str(", ");
                }
                all_fields.push_str(&format!("{name} = ${{{}:{name}}}", items.len() + 1));
                items.push(CompletionCandidate::new(
                    name,
                    NameKind::Field,
                    k1.type_id_to_string(field.type_id),
                    1,
                ));
            }
            if items.len() > 1 {
                items.push(CompletionCandidate {
                    label: "all fields".to_string(),
                    kind: NameKind::Field,
                    detail: all_fields.clone(),
                    sort_group: 0,
                    snippet: Some(all_fields),
                });
            }
        }
    }
    for kw in keywords {
        items.push(CompletionCandidate::new(kw, NameKind::Keyword, String::new(), 9));
    }
    items.sort_by(|a, b| {
        (a.sort_group, a.label.starts_with('_'), &a.label).cmp(&(
            b.sort_group,
            b.label.starts_with('_'),
            &b.label,
        ))
    });
    items
}

pub struct SignatureHelpInfo {
    pub label: String,
    /// Substrings of label, one per non-context param (including self)
    pub params: Vec<String>,
    /// Index into params of the arg the cursor is on
    pub active_param: u32,
}

pub fn signature_help_info(k1: &TypedProgram, site: CompletionSite) -> Option<SignatureHelpInfo> {
    let CompletionSite::CallArg { function_id, arg_index, .. } = site else { return None };
    let function = k1.get_function(function_id);
    let Type::Function(ft) = k1.types.get(function.type_id) else { return None };
    let params: Vec<String> = k1
        .mem
        .getn(ft.logical_params())
        .iter()
        .enumerate()
        .filter(|(_, p)| p.kind != FnParamKind::Context)
        .map(|(index, p)| {
            let name = k1.get_declared_param_name(function_id, index);
            format!("{}: {}", k1.ident_str(name), k1.type_id_to_string(p.type_id))
        })
        .collect();
    let mut label = format!("fn {}({})", k1.ident_str(function.name), params.join(", "));
    if ft.return_type != k1.builtin_types.empty {
        label.push_str(": ");
        label.push_str(&k1.type_id_to_string(ft.return_type));
    }
    Some(SignatureHelpInfo { label, params, active_param: arg_index })
}

type Seen = FxHashSet<(StringId, NameKind)>;

fn collect_scope_chain(k1: &TypedProgram, scope_id: ScopeId, items: &mut Vec<CompletionCandidate>) {
    let mut seen = Seen::default();
    let mut current = Some(scope_id);
    while let Some(scope_id) = current {
        collect_completion_candidates_in_scope_immediate(k1, scope_id, &mut seen, items, false);
        current = k1.scopes.get_scope(scope_id).parent;
    }
}

fn collect_completion_candidates_in_scope_immediate(
    k1: &TypedProgram,
    scope_id: ScopeId,
    seen: &mut Seen,
    items: &mut Vec<CompletionCandidate>,
    exposed_only: bool,
) {
    for (name, member, prov) in k1.scopes.iter_scope_members(scope_id) {
        if exposed_only && !prov.is_exposed() {
            continue;
        }
        let (kind, sort_group) = match member {
            ScopeMember::Variable(_) => (NameKind::Variable, 2),
            ScopeMember::Function(_) => (NameKind::Function, 3),
            ScopeMember::Type(_) if exposed_only && name == k1.ast.idents.b.self_ => continue,
            ScopeMember::Type(_) => (NameKind::Type, 4),
            ScopeMember::Namespace(ns_id)
                if k1.namespaces.get(ns_id).namespace_type != NamespaceKind::User =>
            {
                continue;
            }
            ScopeMember::Namespace(_) => (NameKind::Namespace, 5),
            ScopeMember::Ability(_) => (NameKind::Ability, 6),
        };
        if !seen.insert((name, kind)) {
            continue;
        }
        let detail = match member {
            ScopeMember::Variable(variable_id) => {
                k1.type_id_to_string(k1.variables.get(variable_id).type_id)
            }
            ScopeMember::Function(function_id) => k1.function_id_to_string(function_id, false),
            ScopeMember::Type(type_id) => k1.type_id_to_string(type_id),
            ScopeMember::Namespace(_) => "ns".to_string(),
            ScopeMember::Ability(_) => "ability".to_string(),
        };
        items.push(CompletionCandidate::new(k1.ident_str(name), kind, detail, sort_group));
    }
}

pub struct WorkspaceSymbol {
    pub name: String,
    pub kind: NameKind,
    pub container: String,
    pub span: Span,
}

pub fn collect_workspace_symbols(k1: &TypedProgram, query: &str) -> Vec<WorkspaceSymbol> {
    let mut symbols = vec![];
    for (ns_id, ns) in k1.namespaces.iter() {
        let mut container = String::new();
        k1.write_namespace_path(&mut container, ns_id);
        let function_kind = match ns.namespace_type {
            NamespaceKind::TypeCompanion | NamespaceKind::Ability => NameKind::Method,
            NamespaceKind::User | NamespaceKind::Root => NameKind::Function,
        };
        for (name, member, prov) in k1.scopes.iter_scope_members(ns.scope_id) {
            if prov != Provenance::Defined || !matches_query(k1.ident_str(name), query) {
                continue;
            }
            let defn = |entity| get_entity_definition_span(k1, entity);
            let (kind, span) = match member {
                ScopeMember::Namespace(ns_id)
                    if k1.namespaces.get(ns_id).namespace_type == NamespaceKind::User =>
                {
                    (NameKind::Namespace, defn(LsEntityKind::Namespace(ns_id)))
                }
                ScopeMember::Function(function_id) => {
                    (function_kind, defn(LsEntityKind::Function { function_id, is_defn: true }))
                }
                ScopeMember::Type(type_id)
                    if k1.get_defn_info(type_id).is_some_and(|info| info.name == name) =>
                {
                    (NameKind::Type, defn(LsEntityKind::Type { type_id, applied_type_id: None }))
                }
                ScopeMember::Variable(variable_id) => {
                    (NameKind::Variable, defn(LsEntityKind::Variable { variable_id }))
                }
                ScopeMember::Ability(ability_id) => {
                    (NameKind::Ability, defn(LsEntityKind::Ability(ability_id)))
                }
                _ => continue,
            };
            if span == Span::NONE {
                continue;
            }
            symbols.push(WorkspaceSymbol {
                name: k1.ident_str(name).to_string(),
                kind,
                container: container.clone(),
                span,
            });
        }
    }
    symbols
}

fn matches_query(name: &str, query: &str) -> bool {
    let mut name_chars = name.chars();
    query.chars().all(|q| name_chars.any(|c| c.eq_ignore_ascii_case(&q)))
}

pub fn get_expr_at_point(
    k1: &mut TypedProgram,
    file: FileId,
    line_index: u32,
    char_index: u32,
) -> Option<String> {
    let mut matching_exprs: SV8<_> = smallvec![];
    for (expr_id, node) in k1.exprs.nodes.iter_with_ids() {
        let span = k1.remap_call_arg_span(node.span);
        if is_point_in_span(&k1.ast, file, line_index, char_index, span) {
            matching_exprs.push((expr_id, span.len));
        }
    }
    matching_exprs.sort_by_key(|(_, len)| *len);
    if let Some((expr_id, _)) = matching_exprs.first() {
        let type_id = k1.exprs.get_type(*expr_id);
        let type_string = k1.type_id_to_string(type_id);
        let layout_string = match k1.get_layout(type_id) {
            None => "No layout".to_string(),
            Some(layout) => format!("Size: {}, Align: {}", layout.size, layout.align),
        };
        let expr_string = k1.expr_to_string(*expr_id);
        let kind_name = k1.exprs.get(*expr_id).kind_name();
        let msg = format!("Kind: {kind_name}\n`{expr_string}`\n`{type_string}`\n{layout_string}",);
        return Some(msg);
    }
    None
}

#[cfg(test)]
mod completion_tests {
    use super::*;
    use crate::compiler::{
        Command, CompileProgramError, CompileRequest, LspCompileOptions, compile_program,
    };

    const M: &str = COMPLETION_MARKER;

    #[test]
    fn splice_marker() {
        assert_eq!(splice_completion_marker("foo.", 4), format!("foo.{M}"));
        assert_eq!(splice_completion_marker("foo.ba", 6), format!("foo.{M}"));
        // Mid-word: the whole word is replaced
        assert_eq!(splice_completion_marker("let ab = cd", 5), format!("let {M} = cd"));
        assert_eq!(splice_completion_marker("x = ", 4), format!("x = {M}"));
        assert_eq!(splice_completion_marker("ns/", 3), format!("ns/{M}"));
        // Kebab idents are one word
        assert_eq!(splice_completion_marker("a-long-name", 6), M.to_string());
        // Open delimiters the text leaves unclosed close behind the cursor
        assert_eq!(splice_completion_marker("{ f(a, [b.\n}", 10), format!("{{ f(a, [b.{M}])\n}}"));
        assert_eq!(splice_completion_marker("f(\"${b.}\")", 7), format!("f(\"${{b.{M}}}\")"));
        // An interpolation being typed closes with its string
        assert_eq!(splice_completion_marker("f(\"${g(b.\n", 9), format!("f(\"${{g(b.{M})}}\")\n"));
    }

    /// Compiles `src` (cursor sigil `@@`) in completion mode: the file goes to
    /// disk verbatim, the marker-spliced version is the source override
    fn compile_with_cursor(test_name: &str, src: &str) -> Box<TypedProgram> {
        let cursor = src.find("@@").expect("fixture needs an @@ cursor");
        let content = src.replace("@@", "");
        let spliced = splice_completion_marker(&content, cursor);
        compile_check(test_name, &content, Some(spliced))
    }

    fn compile_check(test_name: &str, content: &str, spliced: Option<String>) -> Box<TypedProgram> {
        static SET_HOME: std::sync::Once = std::sync::Once::new();
        SET_HOME.call_once(|| unsafe {
            std::env::set_var("K1_HOME", env!("CARGO_MANIFEST_DIR"));
        });
        let dir = std::env::temp_dir().join("k1_completion_tests");
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join(format!("{test_name}.k1"));
        std::fs::write(&path, content).unwrap();
        let completion = spliced.is_some();
        let mut source_overlay = fxhash::FxHashMap::default();
        if let Some(spliced) = spliced {
            source_overlay.insert(crate::kpath::canonicalize_owned(&path).unwrap(), spliced);
        }
        let mut request = CompileRequest::new(path, Command::Check);
        request.tools.cache = false;
        request.build.editor = true;
        request.lsp = LspCompileOptions {
            source_overlay: source_overlay.into(),
            completion,
            ..Default::default()
        };
        match compile_program(request) {
            Ok(program) => Box::new(program),
            Err(CompileProgramError::TyperFailure(program)) => program,
            Err(CompileProgramError::Build(message)) => panic!("{message}"),
        }
    }

    /// 0-based (line, col) of the first occurrence of `needle` in `src`
    fn point_of(src: &str, needle: &str) -> (u32, u32) {
        let offset = src.find(needle).unwrap();
        let line = src[..offset].matches('\n').count() as u32;
        let col = (offset - src[..offset].rfind('\n').map_or(0, |i| i + 1)) as u32;
        (line, col)
    }

    fn main_file_id(k1: &TypedProgram, test_name: &str) -> FileId {
        let wanted = format!("{test_name}.k1");
        for (file_id, source) in k1.ast.sources.iter() {
            if source.filename_str(&k1.ast.idents) == wanted {
                return file_id;
            }
        }
        panic!("no source named {wanted}")
    }

    fn entity_at(k1: &TypedProgram, test_name: &str, src: &str, needle: &str) -> Option<LsEntity> {
        let (line, col) = point_of(src, needle);
        find_entity_at_point(k1, main_file_id(k1, test_name), line, col)
    }

    fn labels(k1: &mut TypedProgram) -> Vec<String> {
        let site =
            k1.completion.as_ref().and_then(|cs| cs.site).expect("expected a completion site");
        collect_completions(k1, site).into_iter().map(|c| c.label).collect()
    }

    #[test]
    fn member_completion_on_struct() {
        let mut k1 = compile_with_cursor(
            "member",
            r#"
ns completion-member

type point = { x: int, y: int }

ns for point {
  fn magnitude(self: point): int {
    self.x * self.x + self.y * self.y
  }
}

ability describe {
  fn describe(self): int
}

impl describe for point {
  fn describe(self: point): int { self.x }
}

ability bump {
  fn bump(*self): int
}

impl bump for point {
  fn bump(self: *point): int {
    self.x = self.x + 1
    self.x
  }
}

fn use-it(): int {
  let p: point = .{ x = 1, y = 2 }
  p.@@
  0
}
"#,
        );
        assert!(matches!(
            k1.completion.as_ref().unwrap().site,
            Some(CompletionSite::Member { .. })
        ));
        let labels = labels(&mut k1);
        assert!(labels.contains(&"x".to_string()));
        assert!(labels.contains(&"y".to_string()));
        assert!(labels.contains(&"magnitude".to_string()));
        assert!(labels.contains(&"describe".to_string()));
        // Impl self param is *point; the deref'd base still finds it
        assert!(labels.contains(&"bump".to_string()));
        // Impls nothing has instantiated yet: derived, and core's blanket one
        assert!(labels.contains(&"equals".to_string()));
        assert!(labels.contains(&"to-string".to_string()));
    }

    #[test]
    fn type_member_completion() {
        let mut k1 = compile_with_cursor(
            "type_member",
            "ns completion-type-member\n\ntype shape = either { circle(int), dot }\n\nfn use-it(c: shape:@@): int { 0 }\n",
        );
        assert_eq!(labels(&mut k1), ["circle"]);
    }

    #[test]
    fn member_completion_in_unfinished_code() {
        let mut k1 = compile_with_cursor(
            "unfinished",
            r#"
ns completion-unfinished

ability describe {
  fn describe(self): int
}
fn check(a: int, b: int): bool { a > b }

fn use-it[t: describe](x: t): int {
  if check(x.@@
  let after = 3
  0
}
"#,
        );
        assert_eq!(labels(&mut k1), ["describe", "as", "narrow", "to-dyn"]);
    }

    #[test]
    fn scope_completion() {
        let mut k1 = compile_with_cursor(
            "scope",
            r#"
ns completion-scope

fn helper(): int { 3 }

fn use-it(): int {
  let alpha = 1
  let beta = 2
  let gamma = @@
  gamma
}
"#,
        );
        assert!(matches!(k1.completion.as_ref().unwrap().site, Some(CompletionSite::Scope { .. })));
        let labels = labels(&mut k1);
        assert!(labels.contains(&"alpha".to_string()));
        assert!(labels.contains(&"beta".to_string()));
        assert!(labels.contains(&"helper".to_string()));
        assert!(labels.contains(&"fn".to_string()));
        // Not yet defined at the cursor
        assert!(!labels.contains(&"gamma".to_string()));
    }

    #[test]
    fn path_completion() {
        let mut k1 = compile_with_cursor(
            "path",
            r#"
ns completion-path

ns util {
  fn helper(): int { 3 }
  fn helper-two(): int { 4 }
}

fn use-it(): int {
  util/@@
  0
}
"#,
        );
        assert!(matches!(k1.completion.as_ref().unwrap().site, Some(CompletionSite::Path { .. })));
        let labels = labels(&mut k1);
        assert!(labels.contains(&"helper".to_string()));
        assert!(labels.contains(&"helper-two".to_string()));
        assert!(!labels.contains(&"use-it".to_string()));
        assert!(!labels.contains(&"fn".to_string()));
    }

    #[test]
    fn absolute_path_completion() {
        let mut k1 = compile_with_cursor("absolute", "fn use-it(): int {\n  /@@\n  0\n}\n");
        let labels = labels(&mut k1);
        assert!(labels.contains(&"absolute".to_string()));
        assert!(labels.contains(&"core".to_string()));
        assert!(!labels.contains(&"use-it".to_string()));
    }

    #[test]
    fn variant_completion_named() {
        let mut k1 = compile_with_cursor(
            "variant_named",
            r#"
ns completion-variant-named

type color = either(u8) { red, green, blue }

fn use-it(): int {
  color:@@
  0
}
"#,
        );
        assert!(matches!(
            k1.completion.as_ref().unwrap().site,
            Some(CompletionSite::Variant { .. })
        ));
        assert_eq!(labels(&mut k1), vec!["blue", "green", "red"]);
    }

    #[test]
    fn variant_completion_bare() {
        let mut k1 = compile_with_cursor(
            "variant_bare",
            r#"
ns completion-variant-bare

type shape = either { circle(int), square }

fn use-it(): int {
  let s: shape = :@@
  0
}
"#,
        );
        assert!(matches!(
            k1.completion.as_ref().unwrap().site,
            Some(CompletionSite::Variant { .. })
        ));
        assert_eq!(labels(&mut k1), vec!["circle", "square"]);
    }

    #[test]
    fn variant_completion_in_pattern() {
        let mut k1 = compile_with_cursor(
            "variant_pattern",
            r#"
ns completion-variant-pattern

type shape = either { circle(int), square }

fn use-it(s: shape): int {
  if s is :@@ { 1 } else { 0 }
}
"#,
        );
        assert!(matches!(
            k1.completion.as_ref().unwrap().site,
            Some(CompletionSite::Variant { .. })
        ));
        assert_eq!(labels(&mut k1), vec!["circle", "square"]);
    }

    #[test]
    fn call_arg_signature_help() {
        let mut k1 = compile_with_cursor(
            "callarg",
            r#"
ns completion-callarg

fn add2(a: int, b: int): int { a + b }

fn use-it(): int {
  add2(1, @@)
}
"#,
        );
        let site = k1.completion.as_ref().unwrap().site.expect("expected a site");
        assert!(matches!(site, CompletionSite::CallArg { arg_index: 1, .. }));
        let info = signature_help_info(&k1, site).unwrap();
        assert_eq!(info.label, "fn add2(a: i64, b: i64): i64");
        assert_eq!(info.params, vec!["a: i64", "b: i64"]);
        assert_eq!(info.active_param, 1);
        // The site still serves completions, as scope completions
        assert!(labels(&mut k1).contains(&"add2".to_string()));
    }

    #[test]
    fn struct_field_completion() {
        let mut k1 = compile_with_cursor(
            "struct_field",
            r#"
ns completion-struct-field

type point = { x: int, y: int, z: int }

fn use-it(): int {
  let p: point = .{ y = 2, @@ }
  p.x
}
"#,
        );
        let site = k1.completion.as_ref().unwrap().site.expect("expected a site");
        assert!(matches!(site, CompletionSite::StructField { .. }));
        assert_eq!(
            labels(&mut k1),
            vec!["all fields".to_string(), "x".to_string(), "z".to_string()]
        );
        let items = collect_completions(&mut k1, site);
        let all = items.iter().find(|c| c.label == "all fields").unwrap();
        assert_eq!(all.snippet.as_deref(), Some("x = ${1:x}, z = ${2:z}"));
        assert!(items.iter().filter(|c| c.snippet.is_some()).count() == 1);
    }

    #[test]
    fn earlier_error_still_yields_site() {
        let mut k1 = compile_with_cursor(
            "earlier_error",
            r#"
ns completion-fallback

fn use-it(): int {
  let bad: int = "nope"
  let x = @@
  0
}
"#,
        );
        let site = k1.completion.as_ref().unwrap().site.expect("expected a site");
        assert!(matches!(site, CompletionSite::Scope { .. }));
        assert!(labels(&mut k1).contains(&"use-it".to_string()));
    }

    #[test]
    fn annotation_completion() {
        let mut k1 = compile_with_cursor(
            "annotation",
            r#"
ns completion-annotation

ns annotations { type route = { path: string } }

@inline @r@@ fn helper(): int { 3 }
"#,
        );
        let labels = labels(&mut k1);
        assert!(labels.contains(&"route".to_string()));
        assert!(labels.contains(&"lifecycle-hook".to_string()));
        assert!(!labels.contains(&"helper".to_string()));
    }

    const MACRO_SRC: &str = r#"
ns lsp-macro

fn incr(): int { 1 }
macro twice(e: code) {
  "$e + $e"
}
fn use-it(): int {
  let y = 2
  let x = twice(incr() + y)
  x
}
"#;

    #[test]
    fn hover_inside_macro_arg() {
        let k1 = compile_check("hover_macro_arg", MACRO_SRC, None);
        assert_eq!(k1.messages.borrow().len(), 0, "expected a clean compile");
        let entity = entity_at(&k1, "hover_macro_arg", MACRO_SRC, "incr() + y")
            .expect("entity at incr in arg");
        let LsEntityKind::Function { function_id, is_defn: false } = entity.kind else {
            panic!("expected a function reference")
        };
        assert_eq!(k1.ident_str(k1.get_function(function_id).name), "incr");
        let entity =
            entity_at(&k1, "hover_macro_arg", MACRO_SRC, "y)").expect("entity at y in arg");
        assert!(matches!(entity.kind, LsEntityKind::Variable { .. }));
    }

    const SAME_LINE_SRC: &str = r#"
ns lsp-macro-same-line

macro twice(e: code) {
  "$e + $e"
}
fn use-it(): int {
  let y = 2
  twice(y) + twice(y)
}
"#;

    /// Identical emitted text on one line still parses per call site, so the
    /// second site's argument spans are its own
    #[test]
    fn hover_second_identical_macro_call() {
        let k1 = compile_check("hover_same_line", SAME_LINE_SRC, None);
        assert_eq!(k1.messages.borrow().len(), 0, "expected a clean compile");
        let entity =
            entity_at(&k1, "hover_same_line", SAME_LINE_SRC, "y)\n}").expect("entity at second y");
        assert!(matches!(entity.kind, LsEntityKind::Variable { .. }));
    }

    #[test]
    fn completion_inside_macro_arg() {
        let mut k1 = compile_with_cursor(
            "completion_macro_arg",
            r#"
ns lsp-macro-completion

type point = { x: int, y: int }
macro twice(e: code) {
  "$e + $e"
}
fn use-it(): int {
  let p: point = .{ x = 1, y = 2 }
  twice(p.@@)
}
"#,
        );
        assert!(labels(&mut k1).contains(&"x".to_string()));
    }

    const SYMBOLS_SRC: &str = r#"
ns lsp-symbols

type sym-point = { x: int, y: int }
type sym-alias = sym-point
ns for sym-point {
  fn sym-length(self: sym-point): int { self.x + self.y }
}
ability sym-describe {
  fn sym-describe(self): int
}
let sym-limit: int = 10
ns sym-inner {
  fn sym-helper(): int { 3 }
}
use sym-inner/sym-helper
fn sym-main(): int { sym-helper() }
"#;

    #[test]
    fn workspace_symbols() {
        let k1 = compile_check("workspace_symbols", SYMBOLS_SRC, None);
        assert_eq!(k1.messages.borrow().len(), 0, "expected a clean compile");
        let mut found = vec![];
        for symbol in collect_workspace_symbols(&k1, "") {
            let content = k1.ast.sources.get_span_content(&k1.ast.mem, symbol.span);
            assert!(content.contains(&symbol.name), "{} at {content}", symbol.name);
            if symbol.name.starts_with("sym-") {
                found.push(format!("{}/{}", symbol.container, symbol.name));
            }
        }
        found.sort();
        assert_eq!(
            found,
            vec![
                "workspace_symbols/lsp-symbols/sym-alias",
                "workspace_symbols/lsp-symbols/sym-describe",
                "workspace_symbols/lsp-symbols/sym-describe/sym-describe",
                "workspace_symbols/lsp-symbols/sym-inner",
                "workspace_symbols/lsp-symbols/sym-inner/sym-helper",
                "workspace_symbols/lsp-symbols/sym-limit",
                "workspace_symbols/lsp-symbols/sym-main",
                "workspace_symbols/lsp-symbols/sym-point",
                "workspace_symbols/lsp-symbols/sym-point/sym-length",
            ]
        );
        let mut fuzzy = vec![];
        for symbol in collect_workspace_symbols(&k1, "SYMLEN") {
            fuzzy.push(symbol.name);
        }
        assert_eq!(fuzzy, vec!["sym-length"]);
    }

    const ABILITY_SRC: &str = r#"
ns lsp-ability

ability greet {
  fn greet(self): int
}
impl greet for int {
  fn greet(self: int): int { self }
}
fn call-greet[t](x: t): int where t: greet { x.greet() }
fn use-it(): int { call-greet(3) }
"#;

    #[test]
    fn ability_entities() {
        let mut k1 = compile_check("ability_entities", ABILITY_SRC, None);
        assert_eq!(k1.messages.borrow().len(), 0, "expected a clean compile");
        let defn_entity = entity_at(&k1, "ability_entities", ABILITY_SRC, "greet {")
            .expect("entity at ability name");
        let LsEntityKind::Ability(ability_id) = defn_entity.kind else {
            panic!("expected an ability at its definition")
        };
        for needle in ["greet for int", "greet { x"] {
            let entity = entity_at(&k1, "ability_entities", ABILITY_SRC, needle)
                .unwrap_or_else(|| panic!("entity at {needle}"));
            assert!(matches!(entity.kind, LsEntityKind::Ability(id) if id == ability_id));
            let definition = get_entity_definition_span(&k1, entity.kind);
            assert_eq!(definition, defn_entity.span);
            assert_eq!(k1.ast.sources.get_span_content(&k1.ast.mem, definition), "greet");
        }
        let hover = get_hover_message_for_entity(&mut k1, defn_entity);
        assert!(hover.starts_with("ability ability_entities/lsp-ability/greet\n"), "{hover}");
    }

    const DEFN_MACRO_SRC: &str = r#"
use std/deftype
$deftype/string-enum(color) { red, green }

ns lsp-defn-macro

fn use-it(c: color): string { c.to-value() }
"#;

    #[test]
    fn goto_definition_of_macro_generated_type() {
        let k1 = compile_check("goto_defn_macro", DEFN_MACRO_SRC, None);
        assert_eq!(k1.messages.borrow().len(), 0, "expected a clean compile");
        let entity = entity_at(&k1, "goto_defn_macro", DEFN_MACRO_SRC, "color): string")
            .expect("entity at type");
        let definition = get_entity_definition_span(&k1, entity.kind);
        let source = k1.ast.sources.source_by_span(definition);
        assert_eq!(source.file_id, main_file_id(&k1, "goto_defn_macro"));
        assert_eq!(k1.ast.sources.get_span_content(&k1.ast.mem, definition), "color");
        let (line, col) = point_of(DEFN_MACRO_SRC, "color)");
        let defn_line = source.get_line_for_span_start(&k1.ast.mem, definition).unwrap();
        assert_eq!(defn_line.line_index, line);
        assert_eq!(
            source.local_from_global_offset(definition.global_start) - defn_line.start_char,
            col
        );

        let method = entity_at(&k1, "goto_defn_macro", DEFN_MACRO_SRC, "to-value() }")
            .expect("entity at method");
        let method_definition = get_entity_definition_span(&k1, method.kind);
        assert_eq!(k1.ast.sources.get_span_content(&k1.ast.mem, method_definition), "to-value");
        let generated = k1.ast.sources.source_by_span(method_definition);
        let generated_path = k1.ast.idents.get_string(generated.file_path).to_string();
        let on_disk = std::fs::read_to_string(&generated_path).unwrap();
        assert_eq!(on_disk, generated.content(&k1.ast.mem));
        let method_line =
            generated.get_line_for_span_start(&k1.ast.mem, method_definition).unwrap();
        let method_col = generated.local_from_global_offset(method_definition.global_start)
            - method_line.start_char;
        let inside =
            find_entity_at_point(&k1, generated.file_id, method_line.line_index, method_col)
                .expect("entity inside the generated file");
        assert_eq!(get_entity_definition_span(&k1, inside.kind), method_definition);

        let list_generated = || {
            let mut names = vec![];
            for entry in std::fs::read_dir(crate::kpath::parent(&generated_path)).unwrap() {
                names.push(entry.unwrap().file_name());
            }
            names.sort();
            names
        };
        let before = list_generated();
        compile_check("goto_defn_macro", DEFN_MACRO_SRC, None);
        assert_eq!(list_generated(), before);
        compile_check("goto_defn_macro", &DEFN_MACRO_SRC.replace("red", "blue"), None);
        assert!(!std::path::Path::new(&generated_path).exists());
        assert_eq!(list_generated().len(), before.len());
    }

    const HOVER_DEFN_SRC: &str = r#"
ns lsp-hover-defn

type opts = { key-case: either { snake, kebab }, n: int }
fn is-snake(o: opts): bool { o.key-case is :snake }
"#;

    #[test]
    fn hover_shows_definitions() {
        let mut k1 = compile_check("hover_defn", HOVER_DEFN_SRC, None);
        let field = entity_at(&k1, "hover_defn", HOVER_DEFN_SRC, "key-case is").unwrap();
        assert_eq!(get_hover_message_for_entity(&mut k1, field), "key-case: either snake, kebab");
        let ty = entity_at(&k1, "hover_defn", HOVER_DEFN_SRC, "opts)").unwrap();
        let message = get_hover_message_for_entity(&mut k1, ty);
        assert_eq!(message.lines().next(), Some("opts({ key-case: either snake, kebab, n: i64 })"));
    }
}
