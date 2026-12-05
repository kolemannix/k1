use super::*;

#[derive(Clone, Copy)]
pub(super) enum PatternTarget {
    Variable(VariableId),
    Expr(TypedExprId),
}

#[derive(Clone, Copy)]
enum MatchCell {
    Any,
    Pattern(TypedPatternId),
}

#[derive(Clone, Copy)]
struct MatchMatrix {
    cells: TmpSlice<MatchCell>,
    rows: u32,
    columns: u32,
}

#[derive(Clone, Copy)]
enum MatchCtor {
    Bool(bool),
    Enum(u32),
    Sum(u32),
    Struct,
    Reference,
    Test(TypedPatternId),
}

#[derive(Clone, Copy)]
enum PatternHead {
    Any,
    Ctor(MatchCtor),
}

pub(crate) type MatchWitnessId = Handle<MatchWitness, MemTmp>;

#[derive(Clone, Copy)]
pub(crate) struct MatchWitness {
    type_id: TypeId,
    kind: MatchWitnessKind,
    children: TmpSlice<MatchWitnessId>,
}

#[derive(Clone, Copy)]
enum MatchWitnessKind {
    Any,
    Open,
    Ctor(MatchCtor),
}

struct SpecializedMatch {
    matrix: MatchMatrix,
    query: TmpSlice<MatchCell>,
    columns: TmpSlice<TypeId>,
    arity: usize,
}

impl TypedProgram {
    pub(super) fn check_pattern_exhaustiveness(
        &mut self,
        subject_type: TypeId,
        all_unguarded_patterns: &[TypedPatternId],
        subject_span: Span,
        skip_build_message: bool,
    ) -> K1Result<()> {
        let mark = self.tmp.mark();
        let mut root_cells = self.tmp.new_list(all_unguarded_patterns.len() as u32);
        root_cells.extend_iter(all_unguarded_patterns.iter().copied().map(MatchCell::Pattern));
        let root_cells = root_cells.to_slice();
        let columns = self.tmp.pushn(&[subject_type]);
        let mut first_useless = None;

        for (index, pattern) in all_unguarded_patterns.iter().copied().enumerate() {
            let matrix = MatchMatrix { cells: root_cells, rows: index as u32, columns: 1 };
            let query = self.tmp.pushn(&[MatchCell::Pattern(pattern)]);
            if self.match_useful(matrix, query, columns).is_none()
                && first_useless.is_none()
                && !self.patterns.pattern_never_useless(pattern)
                && !self.pattern_matches_uninhabited(pattern)
            {
                first_useless = Some(pattern);
            }
        }

        let matrix = MatchMatrix {
            cells: root_cells,
            rows: all_unguarded_patterns.len() as u32,
            columns: 1,
        };
        let wildcard = self.tmp.pushn(&[MatchCell::Any]);
        let missing = self.match_useful(matrix, wildcard, columns);
        let missing_message = missing.map(|witnesses| {
            let mstr = if skip_build_message {
                "Unhandled patterns".into()
            } else {
                let witness = self.tmp.getn(witnesses)[0];
                k1_format_user!(
                    self,
                    "Non-exhaustive match; this pattern is not covered:\n- {}",
                    witness
                )
            };
            self.ast.idents.intern(mstr)
        });
        let useless_message = first_useless.map(|pattern| {
            let span = self.patterns.get(pattern).span();
            let message = k1_format_user!(self, "This pattern handled no cases: {}", pattern);
            (span, self.ast.idents.intern(message))
        });
        self.tmp.reset_to(mark);

        if let Some(message) = missing_message {
            return self.make_fail(message, subject_span);
        }
        if let Some((span, message)) = useless_message {
            return self.make_fail(message, span);
        }
        Ok(())
    }

    fn match_useful(
        &mut self,
        matrix: MatchMatrix,
        query: TmpSlice<MatchCell>,
        columns: TmpSlice<TypeId>,
    ) -> Option<TmpSlice<MatchWitnessId>> {
        debug_assert_eq!(matrix.columns, query.len());
        debug_assert_eq!(matrix.columns, columns.len());

        if self.match_matrix_has_any_row(matrix) {
            return None;
        }
        if matrix.columns == 0 {
            return Some(MSlice::empty());
        }

        let query_cells = self.tmp.getn(query);
        if matrix.rows == 0 && query_cells.iter().all(|cell| matches!(cell, MatchCell::Any)) {
            let column_types = self.tmp.getn(columns);
            if column_types
                .iter()
                .all(|type_id| self.get_type_variable_counts(*type_id).is_inhabited)
            {
                let mut witnesses = self.tmp.new_list(column_types.len() as u32);
                for type_id in column_types {
                    witnesses.push(self.add_match_witness(
                        *type_id,
                        MatchWitnessKind::Any,
                        MSlice::empty(),
                    ));
                }
                return Some(witnesses.to_slice());
            }
        }

        let first_type = self.tmp.getn(columns)[0];
        match self.match_cell_head(query_cells[0]) {
            PatternHead::Ctor(ctor) => self.match_useful_ctor(matrix, query, columns, ctor),
            PatternHead::Any => self.match_useful_any(matrix, query, columns, first_type),
        }
    }

    fn match_useful_any(
        &mut self,
        matrix: MatchMatrix,
        query: TmpSlice<MatchCell>,
        columns: TmpSlice<TypeId>,
        type_id: TypeId,
    ) -> Option<TmpSlice<MatchWitnessId>> {
        if type_id == self.builtin_types.string() {
            return self.match_useful_open(matrix, query, columns, type_id);
        }

        match *self.types.get(type_id) {
            Type::Bool => self
                .match_useful_ctor(matrix, query, columns, MatchCtor::Bool(false))
                .or_else(|| self.match_useful_ctor(matrix, query, columns, MatchCtor::Bool(true))),
            Type::Enum(enum_type) => {
                for index in 0..enum_type.member_values.len() {
                    if let Some(witness) =
                        self.match_useful_ctor(matrix, query, columns, MatchCtor::Enum(index))
                    {
                        return Some(witness);
                    }
                }
                if enum_type.partial {
                    return self.match_useful_open(matrix, query, columns, type_id);
                }
                None
            }
            Type::Sum(sum_type) => {
                for index in 0..sum_type.variants.len() {
                    if let Some(witness) =
                        self.match_useful_ctor(matrix, query, columns, MatchCtor::Sum(index))
                    {
                        return Some(witness);
                    }
                }
                None
            }
            Type::Struct(_) => match self.get_as_container_instance(type_id) {
                Some((_, ContainerKind::Buffer | ContainerKind::Span)) => {
                    self.match_useful_open(matrix, query, columns, type_id)
                }
                _ => self.match_useful_ctor(matrix, query, columns, MatchCtor::Struct),
            },
            Type::Reference(refer) => {
                if self.get_type_variable_counts(refer.inner_type).is_inhabited {
                    self.match_useful_ctor(matrix, query, columns, MatchCtor::Reference)
                } else {
                    self.match_useful_open(matrix, query, columns, type_id)
                }
            }
            Type::Never | Type::Function(_) => None,
            _ => self.match_useful_open(matrix, query, columns, type_id),
        }
    }

    fn match_useful_ctor(
        &mut self,
        matrix: MatchMatrix,
        query: TmpSlice<MatchCell>,
        columns: TmpSlice<TypeId>,
        ctor: MatchCtor,
    ) -> Option<TmpSlice<MatchWitnessId>> {
        let type_id = self.tmp.getn(columns)[0];
        let specialized = self.specialize_match(matrix, query, columns, type_id, ctor);
        let children =
            self.match_useful(specialized.matrix, specialized.query, specialized.columns)?;
        Some(self.wrap_match_witnesses(type_id, ctor, specialized.arity, children))
    }

    fn match_useful_open(
        &mut self,
        matrix: MatchMatrix,
        query: TmpSlice<MatchCell>,
        columns: TmpSlice<TypeId>,
        type_id: TypeId,
    ) -> Option<TmpSlice<MatchWitnessId>> {
        let specialized = self.default_match(matrix, query, columns);
        let tail = self.match_useful(specialized.matrix, specialized.query, specialized.columns)?;
        let tail_witnesses = self.tmp.getn(tail);
        let mut result = self.tmp.new_list((tail_witnesses.len() + 1) as u32);
        result.push(self.add_match_witness(type_id, MatchWitnessKind::Open, MSlice::empty()));
        result.extend(tail_witnesses);
        Some(result.to_slice())
    }

    fn specialize_match(
        &mut self,
        matrix: MatchMatrix,
        query: TmpSlice<MatchCell>,
        columns: TmpSlice<TypeId>,
        type_id: TypeId,
        ctor: MatchCtor,
    ) -> SpecializedMatch {
        let child_types = self.match_ctor_child_types(type_id, ctor);
        let arity = child_types.len() as usize;
        let new_columns_count = matrix
            .columns
            .checked_sub(1)
            .and_then(|count| count.checked_add(child_types.len()))
            .expect("pattern matrix column count overflow");
        let old_cells = self.tmp.getn(matrix.cells);
        let mut selected_rows = 0u32;
        for row in 0..matrix.rows as usize {
            let first = old_cells[row * matrix.columns as usize];
            if self.match_cell_accepts_ctor(first, ctor) {
                selected_rows += 1;
            }
        }

        let new_cell_count = selected_rows
            .checked_mul(new_columns_count)
            .expect("pattern matrix cell count overflow");
        let mut new_cells = self.tmp.new_list(new_cell_count);
        for row in 0..matrix.rows as usize {
            let row_start = row * matrix.columns as usize;
            let first = old_cells[row_start];
            if !self.match_cell_accepts_ctor(first, ctor) {
                continue;
            }
            for child_index in 0..arity {
                new_cells.push(self.match_cell_child(first, ctor, child_index));
            }
            new_cells.extend(&old_cells[row_start + 1..row_start + matrix.columns as usize]);
        }

        let old_query = self.tmp.getn(query);
        let mut new_query = self.tmp.new_list(new_columns_count);
        for child_index in 0..arity {
            new_query.push(self.match_cell_child(old_query[0], ctor, child_index));
        }
        new_query.extend(&old_query[1..]);

        let old_columns = self.tmp.getn(columns);
        let mut new_columns = self.tmp.new_list(new_columns_count);
        new_columns.extend(self.tmp.getn(child_types));
        new_columns.extend(&old_columns[1..]);

        SpecializedMatch {
            matrix: MatchMatrix {
                cells: new_cells.to_slice(),
                rows: selected_rows,
                columns: new_columns_count,
            },
            query: new_query.to_slice(),
            columns: new_columns.to_slice(),
            arity,
        }
    }

    fn default_match(
        &mut self,
        matrix: MatchMatrix,
        query: TmpSlice<MatchCell>,
        columns: TmpSlice<TypeId>,
    ) -> SpecializedMatch {
        let new_columns_count = matrix.columns - 1;
        let old_cells = self.tmp.getn(matrix.cells);
        let mut selected_rows = 0u32;
        for row in 0..matrix.rows as usize {
            if matches!(
                self.match_cell_head(old_cells[row * matrix.columns as usize]),
                PatternHead::Any
            ) {
                selected_rows += 1;
            }
        }

        let new_cell_count = selected_rows
            .checked_mul(new_columns_count)
            .expect("pattern matrix cell count overflow");
        let mut new_cells = self.tmp.new_list(new_cell_count);
        for row in 0..matrix.rows as usize {
            let row_start = row * matrix.columns as usize;
            if matches!(self.match_cell_head(old_cells[row_start]), PatternHead::Any) {
                new_cells.extend(&old_cells[row_start + 1..row_start + matrix.columns as usize]);
            }
        }

        let old_query = self.tmp.getn(query);
        let old_columns = self.tmp.getn(columns);
        SpecializedMatch {
            matrix: MatchMatrix {
                cells: new_cells.to_slice(),
                rows: selected_rows,
                columns: new_columns_count,
            },
            query: self.tmp.pushn(&old_query[1..]),
            columns: self.tmp.pushn(&old_columns[1..]),
            arity: 0,
        }
    }

    fn match_matrix_has_any_row(&self, matrix: MatchMatrix) -> bool {
        let cells = self.tmp.getn(matrix.cells);
        (0..matrix.rows as usize).any(|row| {
            let start = row * matrix.columns as usize;
            cells[start..start + matrix.columns as usize]
                .iter()
                .all(|cell| matches!(self.match_cell_head(*cell), PatternHead::Any))
        })
    }

    fn match_cell_head(&self, cell: MatchCell) -> PatternHead {
        let MatchCell::Pattern(pattern) = cell else { return PatternHead::Any };
        match self.patterns.get(pattern) {
            TypedPattern::Wildcard(_) | TypedPattern::Variable(_) => PatternHead::Any,
            TypedPattern::LiteralBool(value, _) => PatternHead::Ctor(MatchCtor::Bool(*value)),
            TypedPattern::Enum(pattern) => PatternHead::Ctor(MatchCtor::Enum(pattern.index)),
            TypedPattern::Sum(pattern) => PatternHead::Ctor(MatchCtor::Sum(pattern.variant_index)),
            TypedPattern::Struct(_) => PatternHead::Ctor(MatchCtor::Struct),
            TypedPattern::Reference(_) => PatternHead::Ctor(MatchCtor::Reference),
            _ => PatternHead::Ctor(MatchCtor::Test(pattern)),
        }
    }

    fn match_cell_accepts_ctor(&self, cell: MatchCell, ctor: MatchCtor) -> bool {
        match self.match_cell_head(cell) {
            PatternHead::Any => true,
            PatternHead::Ctor(head) => self.match_ctors_equal(head, ctor),
        }
    }

    fn match_ctors_equal(&self, left: MatchCtor, right: MatchCtor) -> bool {
        match (left, right) {
            (MatchCtor::Bool(a), MatchCtor::Bool(b)) => a == b,
            (MatchCtor::Enum(a), MatchCtor::Enum(b)) => a == b,
            (MatchCtor::Sum(a), MatchCtor::Sum(b)) => a == b,
            (MatchCtor::Struct, MatchCtor::Struct) => true,
            (MatchCtor::Reference, MatchCtor::Reference) => true,
            (MatchCtor::Test(a), MatchCtor::Test(b)) => a == b,
            _ => false,
        }
    }

    fn match_cell_child(&self, cell: MatchCell, ctor: MatchCtor, child_index: usize) -> MatchCell {
        let MatchCell::Pattern(pattern) = cell else { return MatchCell::Any };
        match (self.patterns.get(pattern), ctor) {
            (TypedPattern::Sum(sum), MatchCtor::Sum(_)) => {
                sum.payload.map(MatchCell::Pattern).unwrap_or(MatchCell::Any)
            }
            (TypedPattern::Struct(struc), MatchCtor::Struct) => self
                .patterns
                .get_slice(struc.fields)
                .iter()
                .find(|field| field.field_index as usize == child_index)
                .map(|field| MatchCell::Pattern(field.pattern))
                .unwrap_or(MatchCell::Any),
            (TypedPattern::Reference(reference), MatchCtor::Reference) => {
                MatchCell::Pattern(reference.inner_pattern)
            }
            (TypedPattern::Wildcard(_) | TypedPattern::Variable(_), _) => MatchCell::Any,
            _ => MatchCell::Any,
        }
    }

    fn match_ctor_child_types(&mut self, type_id: TypeId, ctor: MatchCtor) -> TmpSlice<TypeId> {
        match ctor {
            MatchCtor::Sum(index) => {
                let sum = *self.types.get(type_id).expect_sum();
                self.mem
                    .get_nth(sum.variants, index as usize)
                    .payload
                    .map(|payload| self.tmp.pushn(&[payload]))
                    .unwrap_or(MSlice::empty())
            }
            MatchCtor::Struct => {
                let struc = *self.types.get(type_id).expect_struct();
                let mut fields = self.tmp.new_list(struc.fields.len());
                fields.extend_iter(self.mem.getn(struc.fields).iter().map(|field| field.type_id));
                fields.to_slice()
            }
            MatchCtor::Reference => {
                let reference = self.types.get(type_id).expect_reference();
                self.tmp.pushn(&[reference.inner_type])
            }
            _ => MSlice::empty(),
        }
    }

    fn wrap_match_witnesses(
        &mut self,
        type_id: TypeId,
        ctor: MatchCtor,
        arity: usize,
        witnesses: TmpSlice<MatchWitnessId>,
    ) -> TmpSlice<MatchWitnessId> {
        let witnesses = self.tmp.getn(witnesses);
        let children = self.tmp.pushn(&witnesses[..arity]);
        let wrapped = self.add_match_witness(type_id, MatchWitnessKind::Ctor(ctor), children);
        let mut result = self.tmp.new_list((witnesses.len() - arity + 1) as u32);
        result.push(wrapped);
        result.extend(&witnesses[arity..]);
        result.to_slice()
    }

    fn add_match_witness(
        &mut self,
        type_id: TypeId,
        kind: MatchWitnessKind,
        children: TmpSlice<MatchWitnessId>,
    ) -> MatchWitnessId {
        self.tmp.push_h(MatchWitness { type_id, kind, children })
    }

    pub(crate) fn display_match_witness<W: std::fmt::Write + ?Sized>(
        &self,
        witness_id: MatchWitnessId,
        out: &mut W,
    ) -> std::fmt::Result {
        let witness = *self.tmp.get(witness_id);
        match witness.kind {
            MatchWitnessKind::Any => out.write_str("_"),
            MatchWitnessKind::Open => {
                write!(out, "<{}>", self.type_id_to_string(witness.type_id))
            }
            MatchWitnessKind::Ctor(MatchCtor::Bool(value)) => write!(out, "{value}"),
            MatchWitnessKind::Ctor(MatchCtor::Enum(index)) => {
                let enum_type = *self.types.get(witness.type_id).expect_enum();
                let member = self.mem.get_nth(enum_type.member_values, index as usize);
                write!(out, ":{}", self.ident_str(member.name))
            }
            MatchWitnessKind::Ctor(MatchCtor::Sum(index)) => {
                let sum = *self.types.get(witness.type_id).expect_sum();
                let variant = self.mem.get_nth(sum.variants, index as usize);
                write!(out, ":{}", self.ident_str(variant.name))?;
                if let Some(child) = self.tmp.getn(witness.children).first() {
                    out.write_str("(")?;
                    self.display_match_witness(*child, out)?;
                    out.write_str(")")?;
                }
                Ok(())
            }
            MatchWitnessKind::Ctor(MatchCtor::Struct) => {
                let struc = *self.types.get(witness.type_id).expect_struct();
                let fields = self.mem.getn(struc.fields);
                let children = self.tmp.getn(witness.children);
                let mut any_written = false;
                for (field_index, child) in children.iter().enumerate() {
                    if matches!(self.tmp.get(*child).kind, MatchWitnessKind::Any) {
                        continue;
                    }
                    out.write_str(if any_written { ", " } else { ".{ " })?;
                    any_written = true;
                    write!(out, "{} = ", self.ident_str(fields[field_index].name))?;
                    self.display_match_witness(*child, out)?;
                }
                out.write_str(if any_written { " }" } else { "_" })
            }
            MatchWitnessKind::Ctor(MatchCtor::Reference) => {
                let child = self.tmp.getn(witness.children)[0];
                self.display_match_witness(child, out)?;
                out.write_str("*")
            }
            MatchWitnessKind::Ctor(MatchCtor::Test(pattern)) => self.display_pattern(pattern, out),
        }
    }

    pub(super) fn compile_pattern_to_type(
        &mut self,
        pat_expr: ParsedPatternId,
        target_type_id: TypeId,
        scope_id: ScopeId,
        allow_bindings: bool,
    ) -> K1Result<TypedPatternId> {
        let parsed_pattern_expr = self.ast.patterns.get(pat_expr);
        match parsed_pattern_expr {
            ParsedPattern::Wildcard(span) => Ok(self.patterns.add(TypedPattern::Wildcard(*span))),
            ParsedPattern::Literal(literal_expr_id) => {
                let span = self.ast.exprs.get_span(*literal_expr_id);
                match self.ast.exprs.get(*literal_expr_id).expect_literal() {
                    ParsedLiteral::Char(c) => match self.types.get(target_type_id) {
                        Type::Char => Ok(self.patterns.add(TypedPattern::LiteralChar(*c, span))),
                        _ => Err(kerr!(
                            self,
                            self.ast.get_pattern_span(pat_expr),
                            "unrelated pattern type char will never match {}",
                            target_type_id
                        )),
                    },
                    ParsedLiteral::Int(int_literal) => match self.types.get(target_type_id) {
                        Type::Integer(_) => {
                            let int_value =
                                self.eval_integer_value(*int_literal, span, Some(target_type_id))?;
                            let value_id = self.static_values.add(StaticValue::Int(int_value));
                            Ok(self.patterns.add(TypedPattern::LiteralInteger(value_id, span)))
                        }
                        _ => Err(kerr!(
                            self,
                            self.ast.get_pattern_span(pat_expr),
                            "integer literal pattern will never match {}",
                            target_type_id
                        )),
                    },
                    ParsedLiteral::Float { text_span } => match self.types.get(target_type_id) {
                        Type::Float(_) => {
                            let float_value =
                                self.eval_float_value(*text_span, Some(target_type_id))?;
                            let value_id = self.static_values.add(StaticValue::Float(float_value));
                            Ok(self.patterns.add(TypedPattern::LiteralFloat(value_id, span)))
                        }
                        _ => Err(kerr!(
                            self,
                            self.ast.get_pattern_span(pat_expr),
                            "float literal pattern will never match {}",
                            target_type_id
                        )),
                    },
                    ParsedLiteral::Bool(b) => match self.types.get(target_type_id) {
                        Type::Bool => Ok(self.patterns.add(TypedPattern::LiteralBool(*b, span))),
                        _ => Err(kerr!(
                            self,
                            self.ast.get_pattern_span(pat_expr),
                            "bool literal pattern will never match {}",
                            target_type_id
                        )),
                    },
                    ParsedLiteral::String(string_id) => {
                        if self.get_type_family_type(target_type_id) == self.builtin_types.string()
                        {
                            Ok(())
                        } else {
                            Err(kerr!(
                                self,
                                self.ast.get_pattern_span(pat_expr),
                                "string literal pattern will never match {}",
                                target_type_id
                            ))
                        }?;
                        Ok(self.patterns.add(TypedPattern::LiteralString(*string_id, span)))
                    }
                }
            }
            ParsedPattern::Variable(ident_id, span) => {
                if *ident_id == self.ast.idents.b.null {
                    match self.types.get(target_type_id) {
                        Type::Pointer => Ok(self.patterns.add(TypedPattern::PointerNull(*span))),
                        _ => Err(kerr!(
                            self,
                            self.ast.get_pattern_span(pat_expr),
                            "'null' is a pattern on ptr, not {}",
                            target_type_id
                        )),
                    }
                } else {
                    if !allow_bindings {
                        kbail!(self, *span, "Bindings are not allowed here");
                    }
                    Ok(self.patterns.add(TypedPattern::Variable(VariablePattern {
                        name: *ident_id,
                        type_id: target_type_id,
                        span: *span,
                    })))
                }
            }
            ParsedPattern::Sum(sum_pattern) => {
                let sum_pattern = *sum_pattern;
                let sum_pattern_span = sum_pattern.span;

                if self.string_is_completion_marker(sum_pattern.variant_name, true) {
                    self.set_completion_site(CompletionSite::Variant { type_id: target_type_id });
                }

                match self.types.get(target_type_id) {
                    Type::Sum(sum_type) => {
                        if let Some(name) = sum_pattern.sum_name {
                            match self.scopes.find_type(scope_id, name) {
                                None => {
                                    kbail!(
                                        self,
                                        sum_pattern.span,
                                        "No type named '{}'",
                                        self.ident_str(name).blue()
                                    );
                                }
                                Some((named_type, _)) => {
                                    // Consider generics: 'Opt.Some' applies to all Opt[T]s, so we consider
                                    // the 'base' type
                                    let base_type = match self.get_instance_info(target_type_id) {
                                        Some(info) => info.generic_parent,
                                        None => target_type_id,
                                    };
                                    if base_type != named_type {
                                        kbail!(
                                            self,
                                            sum_pattern.span,
                                            "Impossible pattern: sum pattern refers to type '{}' which is not the same as match target '{}'",
                                            self.type_id_to_string_ext(
                                                named_type,
                                                dump::TypeDisplayMode::Expand
                                            )
                                            .blue(),
                                            self.type_id_to_string_ext(
                                                base_type,
                                                dump::TypeDisplayMode::Expand
                                            )
                                            .blue()
                                        );
                                    }
                                }
                            }
                        }
                        let Some(matching_variant) =
                            self.sum_variant_by_name(sum_type.variants, sum_pattern.variant_name)
                        else {
                            kbail!(
                                self,
                                sum_pattern.span,
                                "Impossible pattern: No variant named '{}' in {}",
                                sum_pattern.variant_name,
                                target_type_id,
                            );
                        };

                        let matching_variant_index = matching_variant.index;
                        let matching_variant_name = matching_variant.name;
                        self.emit_ls_entity(
                            sum_pattern.span,
                            LsEntityKind::Variant {
                                type_id: target_type_id,
                                variant_index: matching_variant_index,
                            },
                        );

                        let payload_pattern = match &sum_pattern.payload_pattern {
                            None if matching_variant.payload == Some(EMPTY_TYPE_ID) => {
                                Some(self.patterns.add(TypedPattern::Wildcard(sum_pattern_span)))
                            }
                            None => None,
                            Some(payload_expr) => {
                                let payload_type_id =
                                    matching_variant.payload.ok_or_else(|| {
                                        kerr!(
                                            self,
                                            sum_pattern.span,
                                            "Impossible pattern: Variant '{}' has no payload",
                                            matching_variant.name
                                        )
                                    })?;
                                let payload_pattern = self.compile_pattern_to_type(
                                    *payload_expr,
                                    payload_type_id,
                                    scope_id,
                                    allow_bindings,
                                )?;
                                Some(payload_pattern)
                            }
                        };

                        let sum_pattern = TypedSumPattern {
                            sum_type_id: target_type_id,
                            variant_index: matching_variant_index,
                            variant_name: matching_variant_name,
                            payload: payload_pattern,
                            span: sum_pattern_span,
                        };
                        Ok(self.patterns.add(TypedPattern::Sum(sum_pattern)))
                    }
                    Type::Enum(e) => {
                        if let Some(name) = sum_pattern.sum_name {
                            match self.scopes.find_type(scope_id, name) {
                                None => {
                                    kbail!(
                                        self,
                                        sum_pattern.span,
                                        "No type named '{}'",
                                        self.ident_str(name).blue()
                                    );
                                }
                                Some((named_type, _)) => {
                                    // No need to consider generics
                                    if target_type_id != named_type {
                                        kbail!(
                                            self,
                                            sum_pattern.span,
                                            "Impossible pattern: sum pattern refers to type '{}' which is not the same as match target '{}'",
                                            named_type,
                                            target_type_id,
                                        );
                                    }
                                }
                            }
                        }
                        let Some((matching_value_index, matching_value)) =
                            self.enum_value_by_name(e.member_values, sum_pattern.variant_name)
                        else {
                            kbail!(
                                self,
                                sum_pattern.span,
                                "Impossible pattern: No value named '{}' in {}",
                                sum_pattern.variant_name,
                                target_type_id
                            );
                        };
                        let matching_value_name = matching_value.name;
                        self.emit_ls_entity(
                            sum_pattern.span,
                            LsEntityKind::Variant {
                                type_id: target_type_id,
                                variant_index: matching_value_index as u32,
                            },
                        );

                        let enum_pattern = TypedEnumPattern {
                            enum_type_id: target_type_id,
                            member_name: matching_value_name,
                            index: matching_value_index as u32,
                            int_value: matching_value.int_value,
                            span: sum_pattern_span,
                        };
                        Ok(self.patterns.add(TypedPattern::Enum(enum_pattern)))
                    }
                    _ => Err(kerr!(
                        self,
                        sum_pattern.span,
                        "this pattern will never match {}",
                        target_type_id
                    )),
                }
            }
            ParsedPattern::Struct(struct_pattern) => {
                let target_type = self.types.get(target_type_id);
                let struct_pattern = *struct_pattern;
                let expected_struct = *target_type.as_struct().ok_or_else(|| {
                    kerr!(
                        self,
                        struct_pattern.span,
                        "Impossible pattern: Match target '{}' is not a struct",
                        target_type_id
                    )
                })?;
                self.check_unique_field_names(
                    self.ast.mem.getn(struct_pattern.fields),
                    |(name, pattern_id)| (*name, self.ast.get_pattern_span(*pattern_id)),
                )?;
                let mut fields = self.patterns.mem.new_list(struct_pattern.fields.len());
                for (field_name, field_parsed_pattern_id) in
                    self.ast.mem.getn(struct_pattern.fields)
                {
                    let (expected_field_index, expected_field) =
                        expected_struct.find_field(&self.mem, *field_name).ok_or_else(|| {
                            kerr!(
                                self,
                                self.ast.get_pattern_span(*field_parsed_pattern_id),
                                "Impossible pattern: Struct has no field named '{}'",
                                self.ident_str(*field_name).blue()
                            )
                        })?;
                    let field_type_id = expected_field.type_id;
                    let field_pattern = self.compile_pattern_to_type(
                        *field_parsed_pattern_id,
                        field_type_id,
                        scope_id,
                        allow_bindings,
                    )?;
                    fields.push(TypedStructPatternField {
                        name: *field_name,
                        pattern: field_pattern,
                        field_index: expected_field_index as u32,
                        field_type_id: expected_field.type_id,
                    });
                }
                if struct_pattern.all_fields {
                    let named = self.ast.mem.getn(struct_pattern.fields);
                    let mut missing = String::new();
                    for field in self.mem.getn(expected_struct.fields) {
                        if named.iter().any(|(name, _)| *name == field.name) {
                            continue;
                        }
                        if !missing.is_empty() {
                            missing.push_str(", ");
                        }
                        missing.push_str(self.ident_str(field.name));
                    }
                    if !missing.is_empty() {
                        kbail!(self, struct_pattern.span, "pattern is missing fields {}", missing);
                    }
                }
                let struct_pattern = TypedStructPattern {
                    struct_type_id: target_type_id,
                    fields: fields.to_slice(),
                    span: struct_pattern.span,
                };
                Ok(self.patterns.add(TypedPattern::Struct(struct_pattern)))
            }
            ParsedPattern::Reference(reference_pattern) => {
                let Type::Reference(r) = self.types.get(target_type_id) else {
                    kbail!(
                        self,
                        reference_pattern.span,
                        "Reference pattern will never match non-reference {}",
                        target_type_id
                    );
                };
                let reference_pattern_span = reference_pattern.span;
                let inner_pattern = self.compile_pattern_to_type(
                    reference_pattern.inner,
                    r.inner_type,
                    scope_id,
                    allow_bindings,
                )?;
                Ok(self.patterns.add(TypedPattern::Reference(TypedReferencePattern {
                    inner_pattern,
                    span: reference_pattern_span,
                })))
            }
            ParsedPattern::Type(parsed_type_pattern) => {
                let parsed_type_pattern = *parsed_type_pattern;
                let type_id = self.eval_type_expr(parsed_type_pattern.type_expr, scope_id)?;
                let inner_pattern = self.compile_pattern_to_type(
                    parsed_type_pattern.inner,
                    type_id,
                    scope_id,
                    allow_bindings,
                )?;
                let typed_pattern_id = self.patterns.add(TypedPattern::Type(TypePattern {
                    inner_pattern,
                    type_id,
                    span: parsed_type_pattern.span,
                }));
                Ok(typed_pattern_id)
            }
        }
    }

    pub(super) fn check_unique_bindings(
        &self,
        sorted_bindings: &[VariablePattern],
    ) -> K1Result<()> {
        for window in sorted_bindings.windows(2) {
            if window[0].name == window[1].name {
                kbail!(
                    self,
                    window[1].span,
                    "Duplicate binding of name '{}'; normally we like shadowing but this is probably never good.",
                    window[1].name
                );
            }
        }
        Ok(())
    }

    fn check_arm_bindings(
        &self,
        expected_bindings: &[VariablePattern],
        pattern: TypedPatternId,
        bindings: &[VariablePattern],
    ) -> K1Result<()> {
        if bindings.len() != expected_bindings.len() {
            kbail!(
                self,
                self.patterns.get(pattern).span(),
                "Patterns in a multiple pattern arm must have the exact same bindings"
            );
        }
        for (exp_binding, this_binding) in expected_bindings.iter().zip(bindings.iter()) {
            if exp_binding.name != this_binding.name {
                kbail!(
                    self,
                    this_binding.span,
                    "Patterns in a multiple pattern arm must have the exact same bindings"
                );
            }
            if exp_binding.type_id != this_binding.type_id {
                kbail!(
                    self,
                    this_binding.span,
                    "Patterns in a multiple pattern arm must have the exact same bindings; but the type differs for {}: {} vs {}",
                    exp_binding.name,
                    exp_binding.type_id,
                    this_binding.type_id
                );
            }
        }
        Ok(())
    }

    pub(super) fn eval_match_expr(
        &mut self,
        parsed_match: parse::ParsedMatch,
        match_expr_span: Span,
        ctx: EvalExprContext,
        allow_bindings: bool,
        fallback_expr: Option<TypedExprId>,
    ) -> K1Result<TypedExprId> {
        pub(super) fn synth_match_scrutinee(
            k1: &mut TypedProgram,
            subject: TypedExprId,
            span: Span,
        ) -> TypedExprId {
            match k1.types.get(k1.exprs.get_type(subject)) {
                Type::Reference(_) => {
                    let deref = k1.synth_dereference(subject);
                    synth_match_scrutinee(k1, deref, span)
                }
                Type::Sum(_) => k1.synth_sum_get_tag(subject, span),
                Type::Enum(_) => k1.synth_enum_get_value(subject, span),
                _ => subject,
            }
        }

        let subject_expr =
            self.eval_expr(parsed_match.match_subject, ctx.with_no_expected_type())?;

        let match_subject_variable =
            self.synth_variable_defn_simple(self.ast.idents.b.subject, subject_expr, ctx.scope_id);

        let parsed_cases = parsed_match.cases;
        let parsed_pattern_count: u32 = self
            .ast
            .mem
            .getn(parsed_cases)
            .iter()
            .map(|parsed_case| parsed_case.patterns.len())
            .sum();

        let mut typed_arms: TmpList<TypedMatchArm> = self.tmp.new_list(parsed_pattern_count + 1);

        let mut expected_arm_type_id = ctx.expected_type_id;

        let mut all_unguarded_patterns: List<TypedPatternId, MemTmp> =
            self.tmp.new_list(parsed_pattern_count);
        let mut last_unguarded_arm: Option<usize> = None;
        let subject_variable = self.variables.get(match_subject_variable.variable_id);
        let subject_type = subject_variable.type_id;
        let subject_expr_span = subject_variable.defn_span;

        // Core loop to build up the typed, compiled match arms
        let mut first_error = None;
        for parsed_case in self.ast.mem.getn(parsed_cases) {
            let mut first_bindings: Option<&[VariablePattern]> = None;
            for parsed_pattern_id in parsed_case.patterns.as_slice(&self.ast.mem).iter() {
                let pattern = self.compile_pattern_to_type(
                    *parsed_pattern_id,
                    subject_type,
                    ctx.scope_id,
                    allow_bindings,
                )?;
                let pattern_bindings =
                    self.patterns.get_pattern_bindings(&mut self.tmp, pattern).as_slice();
                match first_bindings {
                    None => {
                        self.check_unique_bindings(pattern_bindings)?;
                        first_bindings = Some(pattern_bindings)
                    }
                    Some(first_bindings) => {
                        self.check_arm_bindings(first_bindings, pattern, pattern_bindings)?
                    }
                }

                if parsed_case.guard_condition_expr.is_none() {
                    all_unguarded_patterns.push(pattern);
                }

                // Note: We compile the arm's consequent expression and the guard condition as many times as there are patterns, since each
                // one has its own scope. To get around this we'd have to create only one compiled arm even for
                // multi-pattern binding arms, and have the condition be a boolean OR of the various
                // arms, and somehow compile in the right variables defns based on which one passed.
                // Which isn't possible to know at compile time. So I think this is just where we are.
                // It'd be nice to re-use the typed expr across different scopes, but we can't do that
                //
                // The solution once again is to compile things multiple times if needed, and just make
                // compilation fast
                {
                    let pattern_eval_ctx = if pattern_bindings.is_empty() {
                        ctx.with_no_expected_type()
                    } else {
                        let arm_scope_id = self.scopes.add_child_scope(
                            ctx.scope_id,
                            ScopeType::MatchArm,
                            ScopeOwnerId::None,
                        );
                        ctx.with_scope(arm_scope_id).with_no_expected_type()
                    };
                    let mut instrs: TmpList<MatchingConditionInstr> = self.tmp.new_list(8);
                    let case = self.compile_pattern_into_values(
                        pattern,
                        PatternTarget::Variable(match_subject_variable.variable_id),
                        &mut instrs,
                        false,
                        true,
                        pattern_eval_ctx,
                    )?;

                    if let Some(guard_condition_expr_id) = parsed_case.guard_condition_expr {
                        let guard_condition_expr = self.eval_expr(
                            guard_condition_expr_id,
                            pattern_eval_ctx.with_expected_type(Some(BOOL_TYPE_ID)),
                        )?;
                        let guard_condition_type = self.exprs.get_type(guard_condition_expr);
                        if let Err(msg) = self.check_types(
                            BOOL_TYPE_ID,
                            guard_condition_type,
                            pattern_eval_ctx.scope_id,
                        ) {
                            kbail!(
                                self,
                                self.ast.exprs.get_span(guard_condition_expr_id),
                                "Expected boolean condition: {msg}"
                            );
                        };
                        instrs.push_grow(
                            &mut self.tmp,
                            MatchingConditionInstr::cond(guard_condition_expr),
                        );
                    };

                    // Once we've evaluated the conditions, we can eval the consequent expression inside of it,
                    // since the bindings are now available
                    let consequent_result = self.eval_expr_with_coercion(
                        parsed_case.expression,
                        EvalExprContext {
                            expected_type_id: expected_arm_type_id,
                            ..ctx.with_scope(pattern_eval_ctx.scope_id)
                        },
                        true,
                    );
                    let consequent_expr = match consequent_result {
                        Err(err) => {
                            if ctx.is_speculative() {
                                return Err(err);
                            }
                            self.report(err);
                            first_error = Some(err);
                            continue;
                        }
                        Ok(expr) => expr,
                    };
                    let consequent_expr_type = self.exprs.get_type(consequent_expr);

                    let consequent_expr = if consequent_expr_type != NEVER_TYPE_ID {
                        let arm_type = self.get_type_family_type(consequent_expr_type);
                        if expected_arm_type_id.is_none() {
                            expected_arm_type_id = Some(arm_type);
                        }
                        self.check_and_coerce_expr(
                            arm_type,
                            consequent_expr,
                            pattern_eval_ctx.scope_id,
                            false,
                        )?
                    } else {
                        consequent_expr
                    };

                    // An arm over an uninhabited variant can never match: it is
                    // typechecked but not lowered, so codegen never sees its
                    // impossible bindings
                    if !self.pattern_matches_uninhabited(pattern) {
                        typed_arms.push(TypedMatchArm {
                            case,
                            condition: MatchingCondition { instrs: self.mem.pushn(&instrs) },
                            consequent_expr,
                        });
                        if parsed_case.guard_condition_expr.is_none() {
                            last_unguarded_arm = Some(typed_arms.len() - 1);
                        }
                    }
                }
            }
        }

        if let Some(err) = first_error {
            return Err(err);
        }

        match fallback_expr {
            None => {
                self.check_pattern_exhaustiveness(
                    subject_type,
                    all_unguarded_patterns.as_slice_mut(),
                    subject_expr_span,
                    false,
                )?;
                if let Some(last_unguarded_arm) = last_unguarded_arm {
                    while typed_arms.len() > last_unguarded_arm + 1 {
                        typed_arms.pop();
                    }
                }
            }
            Some(fallback_value) => typed_arms.push(TypedMatchArm {
                case: None,
                condition: MatchingCondition { instrs: MSlice::empty() },
                consequent_expr: fallback_value,
            }),
        }
        let scrutinee = if typed_arms.iter().any(|arm| arm.case.is_some()) {
            let subject_ref = self.synth_variable_ref(match_subject_variable.variable_id);
            Some(synth_match_scrutinee(self, subject_ref, subject_expr_span))
        } else {
            None
        };

        // The result type of the match is the type of the first non-never arm, or never
        // They've already been typechecked against each other.
        let match_result_type = typed_arms
            .iter()
            .find_map(|arm| {
                let conseqent_type = self.exprs.get_type(arm.consequent_expr);
                if conseqent_type != NEVER_TYPE_ID { Some(conseqent_type) } else { None }
            })
            .unwrap_or(NEVER_TYPE_ID);
        let arms = self.mem.pushn(typed_arms.as_slice());
        Ok(self.add_match_expr(
            TypedMatchExpr {
                subject_defn: Some(match_subject_variable.defn_stmt),
                scrutinee,
                arms,
            },
            match_result_type,
            match_expr_span,
        ))
    }

    pub(super) fn eval_static_match_expr(
        &mut self,
        match_expr_id: ParsedExprId,
        ctx: EvalExprContext,
    ) -> K1Result<TypedExprId> {
        let ParsedExpr::Match(parsed_match) = self.ast.exprs.get(match_expr_id) else { panic!() };
        let parsed_match = *parsed_match;
        let span = self.ast.exprs.get_span(match_expr_id);
        if self.is_generic_pass(ctx.scope_id) {
            return self.synth_deferred_static(ctx, span);
        }
        let subject =
            self.execute_static_expr(parsed_match.match_subject, ctx.with_no_expected_type())?;
        let subject_span = self.ast.exprs.get_span(parsed_match.match_subject);
        let subject_type = self.get_static_value_type(subject);

        let cases = self.ast.mem.getn(parsed_match.cases);
        let mut arms = self.tmp.new_list(cases.len() as u32);
        let mut patterns = self.tmp.new_list(cases.len() as u32);
        for case in cases {
            if let Some(guard_expr) = case.guard_condition_expr {
                kbail!(
                    self,
                    self.ast.exprs.get_span(guard_expr),
                    "Guard conditions are not supported in static match"
                );
            }
            let mut first_bindings: Option<&[VariablePattern]> = None;
            for pattern_id in case.patterns.as_slice(&self.ast.mem) {
                let compiled =
                    self.compile_pattern_to_type(*pattern_id, subject_type, ctx.scope_id, true)?;
                let bindings =
                    self.patterns.get_pattern_bindings(&mut self.tmp, compiled).as_slice();
                match first_bindings {
                    None => {
                        self.check_unique_bindings(bindings)?;
                        first_bindings = Some(bindings)
                    }
                    Some(first_bindings) => {
                        self.check_arm_bindings(first_bindings, compiled, bindings)?
                    }
                }
                patterns.push_grow(&mut self.tmp, compiled);
                arms.push_grow(&mut self.tmp, (compiled, case.expression));
            }
        }
        self.check_pattern_exhaustiveness(subject_type, patterns.as_slice(), subject_span, false)?;

        let mut bindings = self.tmp.new_list(4);
        let mut winner = None;
        for (pattern_id, expression) in arms.iter() {
            bindings.clear();
            if self.check_static_pattern_matches(*pattern_id, subject, &mut bindings)? {
                winner = Some(*expression);
                break;
            }
        }
        let Some(winner) = winner else {
            self.ice_span(span, "Exhaustive static match matched no arm")
        };
        if bindings.is_empty() {
            return self.eval_expr(winner, ctx);
        }
        let mut block = self.new_block_builder(
            ctx.scope_id,
            ScopeType::MatchArm,
            span,
            bindings.len() as u32 + 1,
        );
        for (name, span, value_id) in bindings.iter() {
            let initializer = self.add_static_constant_expr(*value_id, *span);
            let defn = self.synth_variable_defn_visible(*name, initializer, block.scope_id, *span);
            self.push_block_stmt_id(&mut block, defn.defn_stmt);
        }
        let body = self.eval_expr(winner, ctx.with_scope(block.scope_id))?;
        let body_type = self.exprs.get_type(body);
        self.push_block_expr_id(&mut block, body);
        Ok(self.exprs.add_block(block, body_type))
    }

    fn check_static_pattern_matches(
        &mut self,
        pattern_id: TypedPatternId,
        value_id: StaticValueId,
        bindings: &mut List<(StringId, Span, StaticValueId), MemTmp>,
    ) -> K1Result<bool> {
        let pattern = *self.patterns.get(pattern_id);
        let value = *self.static_values.get(value_id);
        let matched = match (pattern, value) {
            (TypedPattern::Wildcard(_), _) => true,
            (TypedPattern::Variable(vp), _) => {
                bindings.push_grow(&mut self.tmp, (vp.name, vp.span, value_id));
                true
            }
            (TypedPattern::Type(tp), _) => {
                self.get_static_value_type(value_id) == tp.type_id
                    && self.check_static_pattern_matches(tp.inner_pattern, value_id, bindings)?
            }
            (TypedPattern::Reference(_), _) => kbail!(
                self,
                pattern.span(),
                "A {} pattern cannot be matched statically: a reference has no compile-time identity",
                pattern.kind_name()
            ),
            (TypedPattern::LiteralBool(b, _), StaticValue::Bool(v)) => b == v,
            (TypedPattern::LiteralBool(b, _), StaticValue::Zero(_)) => !b,
            (TypedPattern::LiteralChar(c, _), StaticValue::Char(v)) => c == v,
            (TypedPattern::LiteralChar(c, _), StaticValue::Zero(_)) => c == 0,
            (TypedPattern::LiteralInteger(lit, _), StaticValue::Int(v)) => {
                matches!(*self.static_values.get(lit), StaticValue::Int(l) if l == v)
            }
            (TypedPattern::LiteralInteger(lit, _), StaticValue::Zero(_)) => {
                matches!(*self.static_values.get(lit), StaticValue::Int(l) if l.is_zero())
            }
            (TypedPattern::LiteralFloat(lit, _), StaticValue::Float(v)) => {
                matches!(*self.static_values.get(lit), StaticValue::Float(l) if l == v)
            }
            (TypedPattern::LiteralFloat(lit, _), StaticValue::Zero(_)) => {
                matches!(*self.static_values.get(lit), StaticValue::Float(l) if l.as_f64() == 0.0)
            }
            (TypedPattern::LiteralString(s, _), StaticValue::String(v)) => s == v,
            (TypedPattern::LiteralString(s, _), StaticValue::Zero(_)) => {
                self.ident_str(s).is_empty()
            }
            (TypedPattern::Enum(ep), StaticValue::Enum(_, v)) => ep.int_value == v,
            (TypedPattern::Enum(ep), StaticValue::Zero(_)) => ep.int_value.is_zero(),
            (TypedPattern::Sum(sp), StaticValue::Sum(_) | StaticValue::Zero(_)) => {
                let (variant_index, payload) = match value {
                    StaticValue::Sum(sv) => (sv.variant_index, sv.payload),
                    _ => {
                        let Type::Sum(sum_type) = self.types.get(sp.sum_type_id) else {
                            self.ice_span(sp.span, "Sum pattern over a non-sum type")
                        };
                        let Some(zero_variant) =
                            self.mem.getn(sum_type.variants).iter().find(|v| v.tag_value.is_zero())
                        else {
                            self.ice_span(sp.span, "Zero value of a sum type with no zero tag")
                        };
                        let zero_variant = *zero_variant;
                        let payload = zero_variant
                            .payload
                            .map(|p| self.static_values.add(StaticValue::Zero(p)));
                        (zero_variant.index, payload)
                    }
                };
                sp.variant_index == variant_index
                    && match (sp.payload, payload) {
                        (Some(payload_pattern), Some(payload)) => {
                            self.check_static_pattern_matches(payload_pattern, payload, bindings)?
                        }
                        (Some(_), None) => {
                            self.ice_span(sp.span, "Payload pattern against a payload-less value")
                        }
                        (None, _) => true,
                    }
            }
            (TypedPattern::Struct(stp), StaticValue::Struct(_) | StaticValue::Zero(_)) => {
                let mut all_match = true;
                for field in self.patterns.get_slice(stp.fields) {
                    let field_value = match value {
                        StaticValue::Struct(sv) => {
                            *self.static_values.mem.get_nth(sv.fields, field.field_index as usize)
                        }
                        _ => self.static_values.add(StaticValue::Zero(field.field_type_id)),
                    };
                    if !self.check_static_pattern_matches(field.pattern, field_value, bindings)? {
                        all_match = false;
                        break;
                    }
                }
                all_match
            }
            (TypedPattern::PointerNull(_), StaticValue::Zero(_)) => true,
            (TypedPattern::PointerNull(_), StaticValue::Int(v)) => v.is_zero(),
            (pattern, value) => self.ice_span(
                pattern.span(),
                format!(
                    "Static match: {} pattern against {} value",
                    pattern.kind_name(),
                    value.kind_name()
                ),
            ),
        };
        Ok(matched)
    }

    /// A pattern over an uninhabited variant (e.g. `:err e` on result[t, never])
    /// kills no ctors, but is not useless: generic code must write the arm
    pub(super) fn pattern_matches_uninhabited(&self, pattern_id: TypedPatternId) -> bool {
        match self.patterns.get(pattern_id) {
            TypedPattern::Sum(sp) => {
                let payload_uninhabited = match self.types.get(sp.sum_type_id) {
                    Type::Sum(sum_type) => self
                        .mem
                        .getn(sum_type.variants)
                        .get(sp.variant_index as usize)
                        .is_some_and(|v| !self.is_variant_inhabited(v)),
                    _ => false,
                };
                payload_uninhabited
                    || sp.payload.is_some_and(|p| self.pattern_matches_uninhabited(p))
            }
            TypedPattern::Struct(stp) => self
                .patterns
                .mem
                .getn(stp.fields)
                .iter()
                .any(|f| self.pattern_matches_uninhabited(f.pattern)),
            TypedPattern::Reference(refer) => self.pattern_matches_uninhabited(refer.inner_pattern),
            _ => false,
        }
    }

    /// Accumulates a list of 'MatchingConditionInstr' while 'compiling' a pattern match.
    /// Basically, every part of a pattern match boils down to either
    /// - A boolean condition to be evaluated
    /// - A new variable binding
    fn materialize_pattern_target(&mut self, target: PatternTarget) -> TypedExprId {
        match target {
            PatternTarget::Variable(variable_id) => self.synth_variable_ref(variable_id),
            PatternTarget::Expr(expr) => expr,
        }
    }

    fn is_wildcard_pattern(&self, pattern_id: TypedPatternId) -> bool {
        matches!(self.patterns.get(pattern_id), TypedPattern::Wildcard(_))
    }

    pub(super) fn compile_pattern_into_values(
        &mut self,
        pattern_id: TypedPatternId,
        target: PatternTarget,
        instrs: &mut TmpList<MatchingConditionInstr>,
        is_immediately_inside_reference_pattern: bool,
        hoist_case: bool,
        ctx: EvalExprContext,
    ) -> K1Result<Option<StaticValueId>> {
        let pat = self.patterns.get(pattern_id);
        match pat {
            TypedPattern::Struct(struct_pattern) => {
                let pattern_fields = struct_pattern.fields;
                let is_referencing = is_immediately_inside_reference_pattern;
                let mut struct_base = None;
                for pattern_field in self.patterns.get_slice(pattern_fields).iter() {
                    if self.is_wildcard_pattern(pattern_field.pattern) {
                        continue;
                    }
                    let base = match struct_base {
                        Some(base) => base,
                        None => {
                            let target_expr = self.materialize_pattern_target(target);
                            let base = self.synth_dereference_when(target_expr, is_referencing);
                            struct_base = Some(base);
                            base
                        }
                    };
                    let get_struct_field = self.synth_field_access(
                        base,
                        pattern_field.field_index as usize,
                        Span::NONE,
                    );
                    let final_field = if is_referencing {
                        // Infallible: when referencing, struct_base is a Deref
                        self.synth_address_of(get_struct_field, Span::NONE, None).unwrap()
                    } else {
                        get_struct_field
                    };
                    let struct_field_variable = self.synth_variable_defn_simple(
                        pattern_field.name,
                        final_field,
                        ctx.scope_id,
                    );
                    instrs.push_grow(
                        &mut self.tmp,
                        MatchingConditionInstr::Binding {
                            let_stmt: struct_field_variable.defn_stmt,
                        },
                    );
                    self.compile_pattern_into_values(
                        pattern_field.pattern,
                        PatternTarget::Variable(struct_field_variable.variable_id),
                        instrs,
                        is_referencing,
                        false,
                        ctx,
                    )?;
                }
                Ok(None)
            }
            TypedPattern::Sum(sum_pattern) => {
                let sum_pattern = *sum_pattern;
                let is_referencing = is_immediately_inside_reference_pattern;
                let sum_type = self.types.get(sum_pattern.sum_type_id).expect_sum();
                let variant =
                    self.sum_variant_by_index(sum_type.variants, sum_pattern.variant_index);
                let variant_name = variant.name;
                let variant_index = variant.index;
                let has_payload = variant.payload.is_some();
                let case = self.static_values.add_int(variant.tag_value);
                let payload = match sum_pattern.payload {
                    None => None,
                    Some(payload_pattern) => {
                        if !has_payload {
                            kbail!(
                                self,
                                sum_pattern.span,
                                "Impossible pattern: Variant '{}' does not have data",
                                variant_name
                            );
                        }
                        if self.is_wildcard_pattern(payload_pattern) {
                            None
                        } else {
                            Some(payload_pattern)
                        }
                    }
                };
                if hoist_case && payload.is_none() {
                    return Ok(Some(case));
                }
                let target_expr = self.materialize_pattern_target(target);
                let sum_base = self.synth_dereference_when(target_expr, is_referencing);
                if !hoist_case {
                    let subject = self.synth_sum_get_tag(sum_base, sum_pattern.span);
                    instrs.push_grow(
                        &mut self.tmp,
                        MatchingConditionInstr::IntEquals { subject, value: case },
                    );
                }

                if let Some(payload_pattern) = payload {
                    let get_payload_expr =
                        self.synth_sum_get_payload(sum_base, variant_index, sum_pattern.span);
                    let final_payload_expr = if is_referencing {
                        // Infallible: when referencing, sum_base is a Deref
                        self.synth_address_of(get_payload_expr, Span::NONE, None).unwrap()
                    } else {
                        get_payload_expr
                    };
                    let payload_variable = self.synth_variable_defn_simple(
                        variant_name,
                        final_payload_expr,
                        ctx.scope_id,
                    );
                    instrs.push_grow(
                        &mut self.tmp,
                        MatchingConditionInstr::Binding { let_stmt: payload_variable.defn_stmt },
                    );
                    self.compile_pattern_into_values(
                        payload_pattern,
                        PatternTarget::Variable(payload_variable.variable_id),
                        instrs,
                        is_referencing,
                        false,
                        ctx,
                    )?;
                };
                Ok(if hoist_case { Some(case) } else { None })
            }
            TypedPattern::Variable(variable_pattern) => {
                let variable_ident = variable_pattern.name;
                let variable_span = variable_pattern.span;
                let target_expr = self.materialize_pattern_target(target);
                let binding_variable = self.synth_variable_defn_visible(
                    variable_ident,
                    target_expr,
                    ctx.scope_id,
                    variable_span,
                );
                instrs.push_grow(
                    &mut self.tmp,
                    MatchingConditionInstr::Binding { let_stmt: binding_variable.defn_stmt },
                );
                Ok(None)
            }
            TypedPattern::Wildcard(_span) => Ok(None),
            TypedPattern::Reference(reference_pattern) => {
                let inner_pattern = reference_pattern.inner_pattern;
                let target = if is_immediately_inside_reference_pattern {
                    let target_expr = self.materialize_pattern_target(target);
                    PatternTarget::Expr(self.synth_dereference(target_expr))
                } else {
                    target
                };
                self.compile_pattern_into_values(
                    inner_pattern,
                    target,
                    instrs,
                    true,
                    hoist_case,
                    ctx,
                )
            }
            TypedPattern::PointerNull(span) => {
                let span = *span;
                let target_expr = self.materialize_pattern_target(target);
                let ptr_null_expr = self.add_static_constant_expr(StaticValuePool::NULLPTR, span);
                let is_null_expr = self.synth_equals_call_simple(target_expr, ptr_null_expr, span);
                instrs.push_grow(&mut self.tmp, MatchingConditionInstr::cond(is_null_expr));
                Ok(None)
            }
            TypedPattern::Type(pattern) => {
                // We want to push a cond to instrs representing whether the type matches
                let pattern = *pattern;
                let target_type = match target {
                    PatternTarget::Variable(variable_id) => self.variables.get(variable_id).type_id,
                    PatternTarget::Expr(expr) => self.exprs.get_type(expr),
                };
                let pattern_did_match = target_type == pattern.type_id;
                debug!(
                    "type {} == {}? {pattern_did_match}",
                    self.type_id_to_string(target_type),
                    self.type_id_to_string(pattern.type_id)
                );
                let cond = self.synth_bool(pattern_did_match, pattern.span);
                instrs.push_grow(&mut self.tmp, MatchingConditionInstr::cond(cond));
                let inner_target = if pattern_did_match {
                    // The variable is already of the correct type, so don't do anything at all
                    target
                } else {
                    // The type pattern failed, and the consequent code will never run, but we need
                    // it to typecheck
                    PatternTarget::Expr(self.synth_phony(pattern.type_id, pattern.span))
                };
                self.compile_pattern_into_values(
                    pattern.inner_pattern,
                    inner_target,
                    instrs,
                    false,
                    false,
                    ctx,
                )?;
                Ok(None)
            }
            literal_pat => {
                let literal_pat = *literal_pat;
                let case = match literal_pat {
                    TypedPattern::Enum(e) => self.static_values.add_int(e.int_value),
                    TypedPattern::LiteralChar(byte, _) => {
                        self.static_values.add(StaticValue::Char(byte))
                    }
                    TypedPattern::LiteralInteger(int_value, _) => int_value,
                    TypedPattern::LiteralBool(bool_value, _) => {
                        StaticValuePool::get_bool_id(bool_value)
                    }
                    TypedPattern::LiteralFloat(_, _) | TypedPattern::LiteralString(_, _) => {
                        let target_expr = self.materialize_pattern_target(target);
                        let target_expr = self.synth_dereference_when(
                            target_expr,
                            is_immediately_inside_reference_pattern,
                        );
                        let literal_expr = match literal_pat {
                            TypedPattern::LiteralFloat(float_value, span) => {
                                self.add_static_constant_expr(float_value, span)
                            }
                            TypedPattern::LiteralString(string_id, span) => {
                                self.synth_string_literal(string_id, span)
                            }
                            _ => unreachable!(),
                        };
                        let span = self.exprs.get_span(literal_expr);
                        let condition =
                            self.synth_equals_call_simple(target_expr, literal_expr, span);
                        instrs.push_grow(&mut self.tmp, MatchingConditionInstr::cond(condition));
                        return Ok(None);
                    }
                    _ => {
                        unreachable!(
                            "should only be literal patterns from here: {}",
                            self.pattern_to_string(pattern_id)
                        )
                    }
                };
                if hoist_case {
                    return Ok(Some(case));
                }
                let target_expr = self.materialize_pattern_target(target);
                // Literal patterns don't do anything special for references; they just need to
                // function on the de-rereferenced target. Whereas structs, sums, even
                // reference patterns do different and unique things when matching on
                // references
                let target_expr = self
                    .synth_dereference_when(target_expr, is_immediately_inside_reference_pattern);
                let subject = match literal_pat {
                    TypedPattern::Enum(e) => self.synth_enum_get_value(target_expr, e.span),
                    _ => target_expr,
                };
                instrs.push_grow(
                    &mut self.tmp,
                    MatchingConditionInstr::IntEquals { subject, value: case },
                );
                Ok(None)
            }
        }
    }
}
