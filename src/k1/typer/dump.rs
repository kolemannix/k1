use std::fmt::{Display, Formatter, Write};

use crate::typer::pattern_match::MatchWitnessId;

use super::*;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum TypeDisplayMode {
    /// Named types by name
    Name,
    /// Names plus expanded bodies
    Expand,
    /// Structure only for abi identity
    Structural,
    Symbol,
}

impl TypeDisplayMode {
    fn get_list_separator(self) -> &'static str {
        if self == TypeDisplayMode::Symbol { "," } else { ", " }
    }
}

impl Display for TypedProgram {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        let skip_variables = true;
        f.write_str("Module ")?;
        f.write_str(self.ast.name_str())?;
        f.write_str("\n")?;
        self.dump_types(f)?;
        f.write_str("--- Namespaces ---\n")?;
        for (id, namespace) in self.namespaces.iter() {
            write!(f, "ns {:02} ", id.as_u32())?;
            f.write_str(self.ident_str(namespace.name))?;
            f.write_str("\n")?;
        }
        if !skip_variables {
            f.write_str("--- Variables ---\n")?;
            for variable_id in self.variables.iter_ids() {
                write!(f, "var {:02} ", variable_id)?;
                let variable = self.variables.get(variable_id);
                self.display_variable(variable, f)?;
                f.write_str("\n")?;
            }
        }
        f.write_str("--- Functions ---\n")?;
        for (id, _) in self.function_iter() {
            write!(f, "fn {:02} ", id.0)?;
            self.display_function(id, f, false)?;
            f.write_str("\n")?;
        }
        f.write_str("--- Ability Impls ---\n")?;
        self.dump_ability_impls(f)?;
        f.write_str("--- Scopes ---\n")?;
        for (id, _scope) in self.scopes.iter() {
            write!(f, "scope {:02} ", id)?;
            self.display_scope(id, f)?;
            f.write_str("\n")?;
        }
        f.write_str("--- Static Values ---\n")?;
        self.dump_static_values(f)?;
        Ok(())
    }
}

/// Dumping impl
impl TypedProgram {
    pub fn scope_id_to_string(&self, scope_id: ScopeId) -> String {
        let mut s = String::new();
        self.display_scope(scope_id, &mut s).unwrap();
        s
    }

    pub fn display_scope(&self, scope_id: ScopeId, w: &mut impl Write) -> std::fmt::Result {
        let scope = self.scopes.get_scope(scope_id);
        self.write_namespace_path(w, self.scopes.nearest_parent_namespace(scope_id));
        writeln!(w, ", scope type: {}", scope.scope_type.short_name())?;

        let mut first = true;
        for (id, variable_id, _) in self.scopes.iter_scope_variables(scope_id) {
            if first {
                w.write_str("\tVARS\n")?;
                first = false;
            }
            write!(w, "\t{} -> ", self.ident_str(id))?;
            let variable = self.variables.get(variable_id);
            self.display_variable(variable, w)?;
            w.write_str("\n")?;
        }
        let mut first = true;
        for (_name, function_id, _) in self.scopes.iter_scope_functions(scope_id) {
            if first {
                w.write_str("\tFUNCTIONS\n")?;
                first = false;
            }
            w.write_str("\t")?;
            self.display_function(function_id, w, false)?;
            w.write_str("\n")?;
        }
        let mut first = true;
        for (ident, type_id, _) in self.scopes.iter_scope_types(scope_id) {
            if first {
                w.write_str("\tTYPES\n")?;
                first = false;
            }
            w.write_str("\t")?;
            self.write_ident(w, ident)?;
            w.write_str(" -> ")?;
            self.display_type_id(w, type_id, TypeDisplayMode::Expand)?;
            w.write_str("\n")?;
        }
        let mut first = true;
        for (name, namespace_id, _) in self.scopes.iter_scope_namespaces(scope_id) {
            if first {
                w.write_str("\tNAMESPACES\n")?;
                first = false;
            }
            let namespace = self.namespaces.get(namespace_id);
            writeln!(w, "\tns {} -> {}", self.ident_str(name), self.ident_str(namespace.name))?;
        }
        Ok(())
    }

    fn display_variable(&self, var: &Variable, w: &mut impl Write) -> std::fmt::Result {
        self.write_ident(w, var.name)?;
        w.write_str(": ")?;
        self.display_type_id(w, var.type_id, TypeDisplayMode::Name)?;
        Ok(())
    }

    pub fn display_type_id<W: fmt::Write + ?Sized>(
        &self,
        w: &mut W,
        ty: TypeId,
        mode: TypeDisplayMode,
    ) -> std::fmt::Result {
        let mut visited = Vec::new();
        self.display_type_id_ext(w, ty, mode, &mut visited)
    }

    // Silly function but so commonly needed its worth the call-site ergonomics
    pub fn type_id_to_string_opt(&self, type_id: Option<TypeId>) -> String {
        type_id.map(|t| self.type_id_to_string(t)).unwrap_or("<no type>".to_string())
    }

    pub fn type_id_to_string(&self, type_id: TypeId) -> String {
        self.type_id_to_string_ext(type_id, TypeDisplayMode::Name)
    }

    pub fn dump_type_id_to_string(&self, type_id: TypeId) -> String {
        let mut s = String::new();
        self.dump_type(&mut s, type_id).unwrap();
        s
    }

    pub fn type_kind_to_string(&self, type_id: TypeId) -> &'static str {
        let ty = self.types.get(type_id);
        ty.kind_name()
    }

    pub fn type_id_to_string_ext(&self, type_id: TypeId, mode: TypeDisplayMode) -> String {
        // Note: This is happy path code because we use the type names for more than errors
        // But I think its ok to allocate the string; idk its probably way too big of an allocation
        // for most types and we'd be better off using one of our arenas
        let mut s = String::with_capacity(1028);
        self.display_type_id(&mut s, type_id, mode).unwrap();
        s
    }

    pub fn write_type_spelling(&self, w: &mut String, type_id: TypeId) {
        if let Some(defn_info) = self.get_defn_info(type_id) {
            let instance = self.get_instance_info(type_id).copied();
            let named_type_id = match instance {
                Some(instance) => instance.generic_parent,
                None => type_id,
            };
            let chain = self.get_namespace_chain(defn_info.namespace_id);
            let path = std::iter::once(StringId::EMPTY).chain(chain[1..].iter().copied());
            let resolved = self
                .scopes
                .find_path_scope(Scopes::ROOT_SCOPE_ID, path, None, |_, _| {})
                .ok()
                .and_then(|scope_id| self.scopes.find_type_exposed(scope_id, defn_info.name));
            if resolved == Some(named_type_id) {
                for segment in chain[1..].iter().chain(std::iter::once(&defn_info.name)) {
                    w.push('/');
                    w.push_str(self.ident_str(*segment));
                }
                if let Some(instance) = instance {
                    w.push('[');
                    for (index, arg) in self.get_type_slice(instance.type_args).iter().enumerate() {
                        if index > 0 {
                            w.push_str(", ");
                        }
                        self.write_type_spelling(w, *arg);
                    }
                    w.push(']');
                }
                return;
            }
        }
        write!(w, "(#type /core/types/type-id/make({}))", type_id.as_u32()).unwrap();
    }

    fn display_defn_name<W: fmt::Write + ?Sized>(
        &self,
        w: &mut W,
        type_id: TypeId,
        defn_info: TypeDefnInfo,
        mode: TypeDisplayMode,
        visited: &mut Vec<TypeId>,
    ) -> std::fmt::Result {
        self.write_ident(w, defn_info.name)?;
        let Some(spec_info) = self.get_instance_info(type_id) else { return Ok(()) };
        w.write_str("[")?;
        let type_args = self.get_type_slice(spec_info.type_args);
        for (index, t) in type_args.iter().enumerate() {
            self.display_type_id_ext(w, *t, mode, visited)?;
            let last = index == type_args.len() - 1;
            if !last {
                w.write_str(mode.get_list_separator())?;
            }
        }
        w.write_str("]")?;
        Ok(())
    }

    fn display_type_id_ext<W: fmt::Write + ?Sized>(
        &self,
        w: &mut W,
        type_id: TypeId,
        mode: TypeDisplayMode,
        visiting: &mut Vec<TypeId>,
    ) -> std::fmt::Result {
        if let Some(reserved) =
            self.type_defn_context.stack.iter().find(|e| e.reserved_type_id == Some(type_id))
        {
            return self.write_ident(w, self.ast.get_type_defn(reserved.parsed_id).name);
        }
        let defn_info = self.get_defn_info(type_id);
        if let Some(enclosing) = visiting.iter().position(|t| *t == type_id) {
            if mode == TypeDisplayMode::Structural {
                return write!(w, "#{enclosing}");
            }
            if let Some(defn_info) = defn_info {
                self.write_ident(w, defn_info.name)?;
            }
            return Ok(());
        }
        if mode == TypeDisplayMode::Symbol {
            let mut depth = 0;
            for t in visiting.iter() {
                if !matches!(self.types.get(*t), Type::Reference(_)) {
                    depth += 1;
                }
            }
            if depth >= 2 {
                return w.write_str("..");
            }
            match self.types.get(type_id) {
                Type::Struct(_) if defn_info.is_none() => return w.write_str("{..}"),
                Type::Enum(_) | Type::Sum(_) if defn_info.is_none() => return w.write_str("either{..}"),
                Type::Function(_) | Type::FunctionIdReference(_) => return w.write_str("fn"),
                Type::Lambda(_) => return w.write_str("lambda"),
                Type::StaticValue(svt) => {
                    return match svt.value_id.map(|value_id| *self.static_values.get(value_id)) {
                        Some(StaticValue::Int(i)) => write!(w, "{}", i.to_i128()),
                        Some(StaticValue::Bool(b)) => write!(w, "{b}"),
                        _ => w.write_str(".."),
                    };
                }
                _ => {}
            }
        }

        visiting.push(type_id);
        match self.types.get(type_id) {
            Type::Char => w.write_str("char"),
            Type::Integer(int_type) => {
                write!(w, "{}", int_type)?;
                Ok(())
            }
            Type::Enum(se) => {
                if mode == TypeDisplayMode::Structural {
                    let partial = if se.partial { ", partial" } else { "" };
                    // Member values are abi: they cross the boundary
                    write!(w, "enum({}{partial}) ", se.int_type)?;
                    for (idx, member) in self.mem.getn(se.member_values).iter().enumerate() {
                        if idx > 0 {
                            w.write_str(", ")?;
                        }
                        self.write_ident(w, member.name)?;
                        write!(w, "={}", member.int_value.to_i128())?;
                    }
                } else {
                    if let Some(defn_info) = defn_info {
                        self.display_defn_name(w, type_id, defn_info, mode, visiting)?;
                        if mode == TypeDisplayMode::Expand {
                            w.write_str("(")?;
                        }
                    }
                    let is_named = defn_info.is_some();
                    if !is_named || mode == TypeDisplayMode::Expand {
                        w.write_str("either ")?;
                        for (idx, member) in self.mem.getn(se.member_values).iter().enumerate() {
                            if idx > 0 {
                                w.write_str(", ")?;
                            }
                            self.write_ident(w, member.name)?;
                        }
                        if is_named {
                            w.write_str(")")?;
                        }
                    }
                }
                Ok(())
            }
            Type::Float(float_type) => match float_type {
                FloatType::F32 => write!(w, "f32"),
                FloatType::F64 => write!(w, "f64"),
            },
            Type::Bool => w.write_str("bool"),
            Type::Pointer => w.write_str("ptr"),
            Type::Struct(struc) => {
                match defn_info {
                    Some(defn_info) if mode != TypeDisplayMode::Structural => {
                        self.display_defn_name(w, type_id, defn_info, mode, visiting)?;
                        if mode == TypeDisplayMode::Expand {
                            w.write_str("(")?;
                            self.display_struct_fields(w, struc, mode, visiting)?;
                            w.write_str(")")?;
                        }
                    }
                    _ => self.display_struct_fields(w, struc, mode, visiting)?,
                }
                Ok(())
            }
            Type::TypeParameter(tv) => {
                if mode == TypeDisplayMode::Expand {
                    self.write_namespace_path(w, self.scopes.nearest_parent_namespace(tv.scope_id));
                    w.write_str(".")?;
                    w.write_str("'")?;
                    self.write_ident(w, tv.name)?;
                } else {
                    w.write_str("'")?;
                    self.write_ident(w, tv.name)?;
                }
                if let Some(static_constraint) = tv.static_constraint {
                    w.write_str(": ")?;
                    self.display_type_id_ext(w, static_constraint, mode, visiting)?;
                }
                Ok(())
            }
            Type::FunctionTypeParameter(ftp) => {
                w.write_str("some ")?;
                self.display_type_id_ext(w, ftp.function_type, mode, visiting)?;
                Ok(())
            }
            Type::InferenceHole(hole) => {
                w.write_str("'")?;
                write!(w, "{}", hole.index)?;
                if let Some(stat) = hole.static_type {
                    w.write_str(": ")?;
                    self.display_type_id_ext(w, stat, mode, visiting)?;
                }
                Ok(())
            }
            Type::Reference(r) => {
                w.write_char('*')?;
                self.display_type_id_ext(w, r.inner_type, mode, visiting)?;
                Ok(())
            }
            Type::Sum(e) if mode == TypeDisplayMode::Structural => {
                // Tag type and tag values are abi
                write!(w, "either({}) ", e.tag_type)?;
                for (idx, v) in self.mem.getn(e.variants).iter().enumerate() {
                    if idx > 0 {
                        w.write_str(", ")?;
                    }
                    self.write_ident(w, v.name)?;
                    if let Some(payload) = &v.payload {
                        w.write_str("(")?;
                        self.display_type_id_ext(w, *payload, mode, visiting)?;
                        w.write_str(")")?;
                    }
                    if v.is_null {
                        w.write_str("=null")?;
                    } else {
                        write!(w, "={}", v.tag_value.to_i128())?;
                    }
                }
                Ok(())
            }
            Type::Sum(e) => {
                if let Some(defn_info) = defn_info {
                    self.display_defn_name(w, type_id, defn_info, mode, visiting)?;
                    if mode == TypeDisplayMode::Expand {
                        w.write_str("(")?;
                    }
                }
                let is_named = defn_info.is_some();
                if !is_named || mode == TypeDisplayMode::Expand {
                    w.write_str("either ")?;
                    for (idx, v) in self.mem.getn(e.variants).iter().enumerate() {
                        self.write_ident(w, v.name)?;
                        if let Some(payload) = &v.payload {
                            w.write_str("(")?;
                            self.display_type_id_ext(w, *payload, mode, visiting)?;
                            w.write_str(")")?;
                        }
                        if v.is_null {
                            w.write_str(" = null")?;
                        }
                        let last = idx == e.variants.len() as usize - 1;
                        if !last {
                            w.write_str(", ")?;
                        }
                    }
                    if is_named {
                        w.write_str(")")?;
                    }
                }
                Ok(())
            }
            Type::Opaque(opaque) => match defn_info {
                Some(defn_info) if mode != TypeDisplayMode::Structural => {
                    self.display_defn_name(w, type_id, defn_info, mode, visiting)?;
                    if mode == TypeDisplayMode::Expand {
                        w.write_str("(")?;
                        write!(w, "opaque[{}, {}]", opaque.size, opaque.align)?;
                        w.write_str(")")?;
                    }
                    Ok(())
                }
                // An opaque IS its layout; structural keeps the numbers
                _ => write!(
                    w,
                    "opaque[{}{}{}]",
                    opaque.size,
                    mode.get_list_separator(),
                    opaque.align
                ),
            },
            Type::Never => w.write_str("never"),
            Type::Generic(generic) => {
                let defn_info = defn_info.unwrap();
                self.write_ident(w, defn_info.name)?;
                w.write_str("[")?;
                for (idx, param) in self.mem.getn(generic.params).iter().enumerate() {
                    self.write_ident(w, self.get_type_parameter(*param).name)?;
                    let last = idx == generic.params.len() as usize - 1;
                    if !last {
                        w.write_str(mode.get_list_separator())?;
                    }
                }
                w.write_str("]")?;
                if mode == TypeDisplayMode::Expand {
                    w.write_str("(")?;
                    self.display_type_id_ext(w, generic.inner, mode, visiting)?;
                    w.write_str(")")?;
                }
                Ok(())
            }
            Type::Function(fun) => {
                w.write_str("fn(")?;
                for (idx, param) in self.mem.getn(fun.physical_params).iter().enumerate() {
                    if fun.is_lambda && idx == 0 {
                        if mode == TypeDisplayMode::Name {
                            continue;
                        }
                        w.write_str("(env)")?;
                    }
                    if param.kind == FnParamKind::Context {
                        w.write_str("(ctx)")?;
                    }
                    self.display_type_id_ext(w, param.type_id, mode, visiting)?;
                    let last = idx == fun.physical_params.len() as usize - 1;
                    if !last {
                        w.write_str(", ")?;
                    }
                }
                w.write_str(")")?;
                if fun.return_type != self.builtin_types.empty {
                    w.write_str(" -> ")?;
                    self.display_type_id_ext(w, fun.return_type, mode, visiting)?;
                }
                Ok(())
            }
            Type::FunctionPointer(fp) => {
                w.write_str("*")?;
                self.display_type_id_ext(w, fp.function_type_id, mode, visiting)?;
                Ok(())
            }
            Type::FunctionIdReference(fr) => {
                w.write_str("fn ")?;
                self.write_ident(w, self.get_function(fr.function_id).name)?;
                Ok(())
            }
            Type::Lambda(lam_id) => {
                write!(w, "fnlam(")?;
                let lam = self.lambda_types.get(*lam_id);
                self.display_type_id_ext(w, lam.function_type, mode, visiting)?;
                w.write_str(")")?;
                Ok(())
            }
            Type::LambdaObject(lambda_object) => {
                w.write_str("dyn[")?;
                self.display_type_id_ext(w, lambda_object.function_type, mode, visiting)?;
                w.write_str("]")
            }
            Type::AbilityObject(ao) if mode == TypeDisplayMode::Structural => {
                w.write_str("dyn(")?;
                self.display_type_id_ext(w, ao.struct_representation, mode, visiting)?;
                w.write_str(")")?;
                Ok(())
            }
            Type::AbilityObject(ao) => {
                let ability = self.abilities.get(ao.signature.specialized_ability_id);
                w.write_str("dyn[")?;
                self.write_ident(w, ability.name)?;
                let args = self.get_type_slice(ao.signature.impl_arguments);
                if !args.is_empty() {
                    let base = self.abilities.get(ability.base_ability_id);
                    let mut impl_params =
                        self.mem.getn(base.parameters).iter().filter(|p| p.is_impl_param);
                    w.write_str("[")?;
                    for (index, arg) in args.iter().enumerate() {
                        if index > 0 {
                            w.write_str(mode.get_list_separator())?;
                        }
                        if let Some(param) = impl_params.next() {
                            self.write_ident(w, param.name)?;
                            w.write_str(if mode == TypeDisplayMode::Symbol { "=" } else { " = " })?;
                        }
                        self.display_type_id_ext(w, *arg, mode, visiting)?;
                    }
                    w.write_str("]")?;
                }
                w.write_str("]")?;
                Ok(())
            }
            Type::StaticValue(svt) => {
                w.write_str("static[")?;
                self.display_type_id_ext(w, svt.family_type_id, mode, visiting)?;
                if let Some(value_id) = svt.value_id {
                    w.write_str(", ")?;
                    self.display_static_value_ext(
                        w,
                        value_id,
                        mode != TypeDisplayMode::Expand,
                        visiting,
                    )?;
                }
                w.write_str("]")?;
                Ok(())
            }
            typ @ (Type::Array(array_type) | Type::Vector(array_type)) => {
                w.write_str(if matches!(typ, Type::Vector(_)) { "vector[" } else { "array[" })?;
                self.display_type_id_ext(w, array_type.element_type, mode, visiting)?;
                w.write_str(mode.get_list_separator())?;
                let concrete_count = self.get_concrete_count_of_array(array_type.size_type);
                if let Some(size) = concrete_count {
                    write!(w, "{}", size)?;
                } else {
                    self.display_type_id_ext(w, array_type.size_type, mode, visiting)?;
                }
                w.write_str("]")
            }
        }?;
        let popped = visiting.pop().unwrap();
        debug_assert_eq!(popped, type_id);
        Ok(())
    }

    fn display_struct_fields<W: fmt::Write + ?Sized>(
        &self,
        w: &mut W,
        struc: &StructType,
        mode: TypeDisplayMode,
        visited: &mut Vec<TypeId>,
    ) -> std::fmt::Result {
        if struc.fields.is_empty() {
            return w.write_str("empty");
        }

        match struc.record_kind {
            RecordKind::Struct => {}
            RecordKind::Union => w.write_str("union ")?,
            RecordKind::Packed => w.write_str("packed ")?,
        }

        w.write_str("{ ")?;
        for (index, field) in self.mem.getn(struc.fields).iter().enumerate() {
            if index > 0 {
                w.write_str(", ")?;
            }
            self.write_ident(w, field.name)?;
            w.write_str(": ")?;
            self.display_type_id_ext(w, field.type_id, mode, visited)?;
        }
        w.write_str(" }")
    }

    pub fn display_function(
        &self,
        function_id: FunctionId,
        w: &mut impl Write,
        display_block: bool,
    ) -> std::fmt::Result {
        let function = self.get_function(function_id);
        if function.linkage.is_external() {
            w.write_str("extern ")?;
        }
        if function.builtin_type.is_some() {
            w.write_str("builtin ")?;
        }

        w.write_str("fn ")?;
        let mut sig = function.signature();
        match function.specialization_info {
            Some(spec_info) => {
                sig.name = Some(self.functions.get(spec_info.parent_function).name);
            }
            None => {}
        }
        self.display_function_signature(w, &sig, function.specialization_info, Some(function_id))?;
        if display_block {
            w.write_str(" ")?;
            if let Some(block) = &function.body_block {
                self.display_expr_id(*block, w, 0)?;
            } else {
                w.write_str("{no_body}")?;
            }
        }
        Ok(())
    }

    pub fn block_to_string(&self, block: &TypedBlock) -> String {
        let mut s = String::new();
        self.display_block(block, &mut s, 0).unwrap();
        s
    }

    fn display_block(
        &self,
        block: &TypedBlock,
        w: &mut impl Write,
        indentation: usize,
    ) -> std::fmt::Result {
        if block.statements.is_empty() {
            w.write_str("{}")?;
            return Ok(());
        }
        w.write_str("{\n")?;
        for (idx, stmt) in self.mem.getn(block.statements).iter().enumerate() {
            self.display_stmt(*stmt, w, indentation + 1)?;
            if idx < block.statements.len() as usize - 1 {
                w.write_str(";")?;
            }
            w.write_str("\n")?;
        }
        w.write_str(&"  ".repeat(indentation))?;
        w.write_str("}")?;
        Ok(())
    }

    pub fn stmt_to_string(&self, stmt: TypedStmtId) -> String {
        let mut s = String::with_capacity(256);
        self.display_stmt(stmt, &mut s, 0).unwrap();
        s
    }

    fn display_stmt(
        &self,
        stmt: TypedStmtId,
        w: &mut impl Write,
        indentation: usize,
    ) -> std::fmt::Result {
        w.write_str(&"  ".repeat(indentation))?;
        match self.stmts.get(stmt) {
            TypedStmt::Expr(expr, _) => self.display_expr_id(*expr, w, indentation),
            TypedStmt::Let(let_stmt) => {
                w.write_str("let ")?;
                self.display_variable(self.variables.get(let_stmt.variable_id), w)?;
                w.write_str(" = ")?;
                match let_stmt.initializer {
                    None => w.write_str("uninit")?,
                    Some(initializer) => self.display_expr_id(initializer, w, indentation)?,
                };
                Ok(())
            }
            TypedStmt::Assignment(assignment) => {
                self.display_expr_id(assignment.destination, w, indentation)?;
                w.write_str(" = ")?;
                self.display_expr_id(assignment.value, w, indentation)
            }
            TypedStmt::Require(require_stmt) => {
                w.write_str("require ")?;
                self.display_matching_condition(w, &require_stmt.condition, indentation)?;
                if let Some(else_body) = require_stmt.else_body {
                    w.write_str(" else ")?;
                    self.display_expr_id(else_body, w, indentation)?;
                }
                Ok(())
            }
        }
    }

    pub fn expr_to_string(&self, expr: TypedExprId) -> String {
        let mut s = String::new();
        self.display_expr_id(expr, &mut s, 0).unwrap();
        s
    }

    pub fn expr_to_string_with_type(&self, expr: TypedExprId) -> String {
        let mut s = String::new();
        self.display_expr_id(expr, &mut s, 0).unwrap();
        s.push_str(": ");
        self.display_type_id(&mut s, self.exprs.get_type(expr), TypeDisplayMode::Name).unwrap();
        s
    }

    pub fn display_expr_id(
        &self,
        expr_id: TypedExprId,
        w: &mut impl Write,
        indentation: usize,
    ) -> std::fmt::Result {
        let expr_type = self.exprs.get_type(expr_id);
        match self.exprs.get(expr_id) {
            TypedExpr::Struct(struc) => {
                if struc.fields.is_empty() {
                    w.write_str(".{}")?;
                    return Ok(());
                }

                w.write_str(".{\n")?;
                for (idx, field) in self.mem.getn(struc.fields).iter().enumerate() {
                    if idx > 0 {
                        w.write_str(",\n")?;
                    }
                    w.write_str(&"  ".repeat(indentation + 1))?;
                    self.write_ident(w, field.name)?;
                    w.write_str(": ")?;
                    match field.expr {
                        None => w.write_str("uninit")?,
                        Some(expr) => self.display_expr_id(expr, w, indentation)?,
                    }
                }
                w.write_str("\n")?;
                w.write_str(&"  ".repeat(indentation))?;
                w.write_str("}")
            }
            TypedExpr::StructFieldAccess(field_access) => {
                self.display_expr_id(field_access.base_struct, w, indentation)?;
                w.write_str(".")?;
                let struct_type = self.exprs.get_type(field_access.base_struct);
                let fields = self.types.get(struct_type).expect_struct().fields;
                let name = self.mem.get_nth(fields, field_access.field_index as usize).name;
                self.write_ident(w, name)?;
                Ok(())
            }
            TypedExpr::ArrayGetElement(array_get) => {
                // array.get(index) / array.getRef(index)
                self.display_expr_id(array_get.base_array, w, indentation)?;
                w.write_str(".get(")?;
                self.display_expr_id(array_get.index, w, indentation)?;
                w.write_str(")")?;
                Ok(())
            }
            TypedExpr::Variable(v) => {
                let variable = self.variables.get(v.variable_id);
                self.write_ident(w, variable.name)
            }
            TypedExpr::ScalarOp(op) => {
                write!(w, "{}(", op.kind.kind_name())?;
                for (index, operand) in self.mem.getn(op.operands).iter().enumerate() {
                    if index > 0 {
                        w.write_str(", ")?;
                    }
                    self.display_expr_id(*operand, w, indentation)?;
                }
                w.write_str(")")
            }
            TypedExpr::Call { call_id, .. } => {
                let call = self.calls.get(*call_id);
                match &call.callee {
                    Callee::StaticLambda { function_id, .. } => {
                        let name = self.get_function(*function_id).name;
                        self.write_ident(w, name)?;
                    }
                    Callee::StaticFunction(function_id) => {
                        let name = self.get_function(*function_id).name;
                        self.write_ident(w, name)?;
                    }
                    Callee::Abstract { .. } => {
                        w.write_str("abstract ")?;
                        let signature = self.get_callee_function_signature(&call.callee);
                        self.display_function_signature(w, &signature, None, None)?;
                    }
                    Callee::Builtin { .. } => {
                        w.write_str("builtin ")?;
                        let signature = self.get_callee_function_signature(&call.callee);
                        self.display_function_signature(w, &signature, None, None)?;
                    }
                    Callee::DynamicFunction { function_pointer_expr } => {
                        self.display_expr_id(*function_pointer_expr, w, indentation)?;
                    }
                    Callee::DynamicLambda(callee_expr) => {
                        self.display_expr_id(*callee_expr, w, indentation)?;
                    }
                    Callee::DynamicAbilityFn { object_expr, slot_index, .. } => {
                        self.display_expr_id(*object_expr, w, indentation)?;
                        write!(w, ".dyn[{}]", slot_index)?;
                    }
                    Callee::DynamicAbstract { callee_expr, .. } => {
                        self.display_expr_id(*callee_expr, w, indentation)?;
                    }
                };
                w.write_str("(")?;
                for (idx, arg) in self.mem.getn(call.args).iter().enumerate() {
                    if idx > 0 {
                        w.write_str(", ")?;
                    }
                    self.display_expr_id(*arg, w, indentation)?;
                }
                w.write_str(")")
            }
            TypedExpr::Block(block) => self.display_block(block, w, indentation),
            TypedExpr::Match(typed_match) => {
                if let Some(stmt) = typed_match.subject_defn {
                    self.display_stmt(stmt, w, indentation)?;
                }
                w.write_str("is ")?;
                if let Some(scrutinee) = typed_match.scrutinee {
                    w.write_str("switch ")?;
                    self.display_expr_id(scrutinee, w, indentation)?;
                    w.write_str(" ")?;
                }
                w.write_str("{\n")?;
                for (idx, case) in self.mem.getn(typed_match.arms).iter().enumerate() {
                    w.write_str(&"  ".repeat(indentation + 1))?;
                    match case.case {
                        None => writeln!(w, "ARM {idx}").unwrap(),
                        Some(value) => {
                            writeln!(w, "ARM {idx} case {}", self.static_value_to_string(value))
                                .unwrap()
                        }
                    }
                    self.display_matching_condition(w, &case.condition, indentation + 1)?;

                    w.write_str(&"  ".repeat(indentation + 2))?;
                    w.write_str("-> ")?;
                    self.display_expr_id(case.consequent_expr, w, indentation + 2)?;
                    if idx < typed_match.arms.len() as usize - 1 {
                        w.write_str("\n")?;
                    }
                }
                w.write_str("\n")?;
                w.write_str(&"  ".repeat(indentation))?;
                w.write_str("}")
            }
            TypedExpr::WhileLoop(while_loop) => {
                w.write_str("while ")?;
                self.display_matching_condition(w, &while_loop.condition, indentation)?;
                w.write_str(" ")?;
                self.display_expr_id(while_loop.body, w, indentation)
            }
            TypedExpr::LoopExpr(loop_expr) => {
                w.write_str("loop ")?;
                let TypedExpr::Block(body_block) = self.exprs.get(loop_expr.body_block) else {
                    unreachable!()
                };
                self.display_block(body_block, w, indentation)
            }
            TypedExpr::Deref(deref) => {
                self.display_expr_id(deref.target, w, indentation)?;
                w.write_str(".*")
            }
            TypedExpr::AddressOf(addr_of) => {
                self.display_expr_id(addr_of.target_expr, w, indentation)?;
                w.write_str(".&")
            }
            TypedExpr::SumConstructor(enum_constr) => {
                w.write_str(".")?;
                let enum_type = self.types.get(expr_type).expect_sum();
                let variant =
                    self.sum_variant_by_index(enum_type.variants, enum_constr.variant_index);
                self.write_ident(w, variant.name)?;
                if let Some(payload) = &enum_constr.payload {
                    w.write_str("(")?;
                    self.display_expr_id(*payload, w, indentation)?;
                    w.write_str(")")?;
                }
                Ok(())
            }
            TypedExpr::Cast(cast) => {
                self.display_expr_id(cast.base_expr, w, indentation)?;
                write!(w, ".as({}) ", cast.cast_type)?;
                self.display_type_id(w, expr_type, TypeDisplayMode::Name)
            }
            TypedExpr::SumGetTag(get_tag) => {
                self.display_expr_id(get_tag.sum_expr, w, indentation)?;
                w.write_str(".tag.value")?;
                Ok(())
            }
            TypedExpr::SumGetPayload(get_payload_expr) => {
                self.display_expr_id(get_payload_expr.sum_expr, w, indentation)?;
                w.write_str(".")?;
                let enum_type = self.get_expr_type(get_payload_expr.sum_expr).expect_sum();
                let variant =
                    self.sum_variant_by_index(enum_type.variants, get_payload_expr.variant_index);
                self.write_ident(w, variant.name)?;
                Ok(())
            }
            TypedExpr::Enum(e) => {
                let enum_type = self.types.get(expr_type).expect_enum();
                let value = self.mem.get_nth(enum_type.member_values, e.value_index as usize);
                w.write_str(".")?;
                self.write_ident(w, value.name)?;
                Ok(())
            }
            TypedExpr::EnumGetValue(egv) => {
                self.display_expr_id(egv.enum_expr, w, indentation)?;
                w.write_str(".value")?;
                Ok(())
            }
            TypedExpr::Return(ret) => {
                w.write_str("return(")?;
                self.display_expr_id(ret.value, w, indentation)?;
                w.write_char(')')
            }
            TypedExpr::Break(brk) => {
                w.write_str("break(")?;
                self.display_expr_id(brk.value, w, indentation)?;
                w.write_char(')')
            }
            TypedExpr::Continue { .. } => w.write_str("continue()"),
            TypedExpr::Lambda(lambda_expr) => {
                w.write_char('\\')?;
                let lambda_type_id = self.types.get(lambda_expr.lambda_type).as_lambda().unwrap();
                let lambda_type = self.lambda_types.get(lambda_type_id);
                let fn_type = self.types.get(lambda_type.function_type).as_function().unwrap();
                w.write_str("env=[")?;
                self.display_type_id(w, lambda_type.env_type, TypeDisplayMode::Name).unwrap();
                w.write_str("]")?;
                for (index, arg) in self.mem.getn(fn_type.logical_params()).iter().enumerate() {
                    self.write_ident(
                        w,
                        self.get_declared_param_name(lambda_type.function_id, index),
                    )?;
                    w.write_str(": ")?;
                    self.display_type_id(w, arg.type_id, TypeDisplayMode::Name)?;
                }
                w.write_str(" -> ")?;
                let lambda_body =
                    self.get_function(lambda_type.function_id).body_block.as_ref().unwrap();
                self.display_expr_id(*lambda_body, w, indentation)?;
                Ok(())
            }
            TypedExpr::FunctionPointer(fp) => {
                let fun = self.get_function(fp.function_id);
                self.write_ident(w, fun.name)?;
                w.write_str(".&")
            }
            TypedExpr::FunctionIdReference(fr) => {
                let fun = self.get_function(fr.function_id);
                self.write_ident(w, fun.name)
            }
            TypedExpr::StaticValue(s) => {
                if s.is_typed_as_static {
                    w.write_str("#static ")?;
                    self.display_static_value(w, s.value_id, false)?;
                    Ok(())
                } else {
                    self.display_static_value(w, s.value_id, false)?;
                    Ok(())
                }
            }
        }
    }

    pub fn static_value_to_string(&self, id: StaticValueId) -> String {
        self.static_value_to_string_ext(id, false)
    }

    pub fn static_value_to_string_ext(&self, id: StaticValueId, pretty: bool) -> String {
        let mut s = String::with_capacity(256);
        self.display_static_value(&mut s, id, pretty).unwrap();
        s
    }

    pub fn display_static_value<W: Write + ?Sized>(
        &self,
        w: &mut W,
        id: StaticValueId,
        pretty: bool,
    ) -> std::fmt::Result {
        let mut visited = Vec::new();
        self.display_static_value_ext(w, id, pretty, &mut visited)
    }

    fn display_static_value_ext<W: Write + ?Sized>(
        &self,
        w: &mut W,
        id: StaticValueId,
        pretty: bool,
        visiting: &mut Vec<TypeId>,
    ) -> std::fmt::Result {
        let value = *self.static_values.get(id);
        self.display_static_value_inline(w, &value, pretty, visiting)
    }

    fn display_static_value_inline<W: Write + ?Sized>(
        &self,
        w: &mut W,
        value: &StaticValue,
        pretty: bool,
        visiting: &mut Vec<TypeId>,
    ) -> std::fmt::Result {
        match value {
            StaticValue::Empty(type_id) => {
                if pretty {
                    w.write_str("empty")
                } else {
                    w.write_str("empty[")?;
                    self.display_type_id_ext(w, *type_id, TypeDisplayMode::Name, visiting)?;
                    w.write_str("]")?;
                    Ok(())
                }
            }
            StaticValue::Bool(b) => write!(w, "{}", *b),
            StaticValue::Char(c) => write!(w, "{}", *c as char),
            StaticValue::Int(i) => {
                if pretty {
                    write!(w, "{}", i.to_i128())
                } else {
                    write!(w, "{}", i)
                }
            }
            StaticValue::Enum(enum_type_id, int_value) => {
                if pretty {
                    let enum_type = self.types.get(*enum_type_id).expect_enum();
                    let value_name = self
                        .mem
                        .getn(enum_type.member_values)
                        .iter()
                        .find(|m| m.int_value == *int_value)
                        .unwrap();
                    w.write_char(':')?;
                    self.write_ident(w, value_name.name)?;
                    Ok(())
                } else {
                    self.display_type_id_ext(w, *enum_type_id, TypeDisplayMode::Name, visiting)?;
                    write!(w, "({})", int_value)
                }
            }
            StaticValue::Float(f) => {
                if pretty {
                    write!(w, "{}", f.as_f64())
                } else {
                    write!(w, "{}", f)
                }
            }
            StaticValue::String(s) => {
                if pretty {
                    write!(w, "{}", self.get_string(*s))
                } else {
                    write!(w, "\"{}\"", self.get_string(*s))
                }
            }
            StaticValue::FunctionPointer(_, function_id) => {
                self.write_ident(w, self.get_function(*function_id).name)?;
                w.write_str(".&")
            }
            StaticValue::Pointer(pointee) => {
                self.display_static_value_ext(w, *pointee, pretty, visiting)?;
                w.write_str(".&")
            }
            StaticValue::Zero(type_id) => {
                if !pretty {
                    self.display_type_id_ext(w, *type_id, TypeDisplayMode::Name, visiting)?;
                }
                w.write_str(".0")
            }
            StaticValue::Struct(_) if let Some(type_id) = self.get_type_id_from_value(value) => {
                w.write_str("types/id[")?;
                self.display_type_id_ext(w, type_id, TypeDisplayMode::Name, visiting)?;
                w.write_str("]")
            }
            StaticValue::Struct(static_struct) => {
                w.write_str(".{ ")?;
                let fields = self.types.get(static_struct.type_id).expect_struct().fields;
                for (idx, (field_value_id, field_type)) in self
                    .static_values
                    .get_slice(static_struct.fields)
                    .iter()
                    .zip(self.mem.getn(fields).iter())
                    .enumerate()
                {
                    if idx > 0 {
                        w.write_str(", ")?;
                    }
                    self.write_ident(w, field_type.name)?;
                    w.write_str(": ")?;
                    self.display_static_value_ext(w, *field_value_id, pretty, visiting)?;
                }
                w.write_str(" }")
            }
            StaticValue::Sum(static_enum) => {
                let sum_type = self.types.get(static_enum.sum_type_id).expect_sum();
                let sum_defn = self.get_defn_info(static_enum.sum_type_id);
                match sum_defn {
                    Some(defn) => {
                        self.write_ident(w, defn.name)?;
                    }
                    None => {}
                };
                write!(w, ".")?;
                let variant =
                    self.sum_variant_by_index(sum_type.variants, static_enum.variant_index);
                self.write_ident(w, variant.name)?;
                match static_enum.payload {
                    None => {}
                    Some(payload_id) => {
                        write!(w, "(")?;
                        self.display_static_value_ext(w, payload_id, pretty, visiting)?;
                        write!(w, ")")?;
                    }
                };
                Ok(())
            }
            StaticValue::LinearContainer(cont) => {
                if !pretty {
                    w.write_str(cont.kind.name())?;
                }
                self.display_static_items(
                    w,
                    self.static_values.get_slice(cont.elements),
                    pretty,
                    visiting,
                )?;
                Ok(())
            }
            StaticValue::RawContainer(raw) => {
                if !pretty {
                    w.write_str(raw.kind.name())?;
                }
                write!(w, "[")?;
                for index in 0..raw.len() {
                    if index > 0 {
                        write!(w, ", ")?;
                    }
                    let element = self.decode_raw_element(raw, index);
                    self.display_static_value_inline(w, &element, pretty, visiting)?;
                }
                write!(w, "]")
            }
        }
    }

    fn display_static_items<W: Write + ?Sized>(
        &self,
        w: &mut W,
        elements: &[StaticValueId],
        pretty: bool,
        visiting: &mut Vec<TypeId>,
    ) -> std::fmt::Result {
        write!(w, "[")?;
        for (index, elem) in elements.iter().enumerate() {
            self.display_static_value_ext(w, *elem, pretty, visiting)?;
            let last = index == elements.len() - 1;
            if !last {
                write!(w, ", ")?;
            }
        }
        write!(w, "]")?;
        Ok(())
    }

    fn display_matching_condition(
        &self,
        w: &mut impl Write,
        cond: &MatchingCondition,
        indentation: usize,
    ) -> std::fmt::Result {
        for instr in self.mem.getn(cond.instrs) {
            match instr {
                MatchingConditionInstr::Binding { let_stmt, .. } => {
                    self.display_stmt(*let_stmt, w, indentation)?;
                }
                MatchingConditionInstr::Cond { value } => {
                    w.write_str(&"  ".repeat(indentation))?;
                    w.write_str("cond ")?;
                    self.display_expr_id(*value, w, indentation)?;
                }
                MatchingConditionInstr::IntEquals { subject, value } => {
                    w.write_str(&"  ".repeat(indentation))?;
                    w.write_str("cond ")?;
                    self.display_expr_id(*subject, w, indentation)?;
                    write!(w, " == {}", self.static_value_to_string(*value))?;
                }
            }
            w.write_str("\n")?;
        }
        Ok(())
    }

    pub fn function_id_to_string(&self, function_id: FunctionId, display_block: bool) -> String {
        let mut s = String::new();
        self.display_function(function_id, &mut s, display_block).unwrap();
        s
    }

    pub fn display_pattern<W: std::fmt::Write + ?Sized>(
        &self,
        pattern: TypedPatternId,
        w: &mut W,
    ) -> std::fmt::Result {
        match self.patterns.get(pattern) {
            TypedPattern::LiteralChar(value, _) => write!(w, "{value}"),
            TypedPattern::LiteralInteger(value_id, _) => {
                self.display_static_value(w, *value_id, true)
            }
            TypedPattern::LiteralFloat(value_id, _) => {
                self.display_static_value(w, *value_id, true)
            }
            TypedPattern::LiteralBool(bool, _) => write!(w, "{bool}"),
            TypedPattern::LiteralString(string_id, _) => {
                write!(w, "\"{}\"", self.get_string(*string_id))
            }
            TypedPattern::Variable(var) => self.write_ident(w, var.name),
            TypedPattern::Wildcard(_) => w.write_str("_"),
            TypedPattern::Sum(sum_pat) => {
                self.write_ident(w, sum_pat.variant_name)?;
                if let Some(payload) = sum_pat.payload {
                    w.write_str("(")?;
                    self.display_pattern(payload, w)?;
                    w.write_str(")")?;
                };
                Ok(())
            }
            TypedPattern::Enum(e) => {
                self.write_ident(w, e.member_name)?;
                Ok(())
            }
            TypedPattern::Struct(struct_pat) => {
                w.write_str("{ ")?;
                for (index, field_pat) in
                    self.patterns.get_slice(struct_pat.fields).iter().enumerate()
                {
                    self.write_ident(w, field_pat.name)?;
                    w.write_str(": ")?;
                    self.display_pattern(field_pat.pattern, w)?;
                    let last = index == struct_pat.fields.len() as usize - 1;
                    if !last {
                        w.write_str(", ")?;
                    } else {
                        w.write_str(" ")?;
                    }
                }
                w.write_str("}")?;
                Ok(())
            }
            TypedPattern::Reference(reference_pattern) => {
                self.display_pattern(reference_pattern.inner_pattern, w)?;
                w.write_str("*")?;
                Ok(())
            }
            TypedPattern::Type(type_pattern) => {
                w.write_str("type[")?;
                self.display_type_id(w, type_pattern.type_id, TypeDisplayMode::Name)?;
                w.write_str("](")?;
                self.display_pattern(type_pattern.inner_pattern, w)?;
                Ok(())
            }
            TypedPattern::PointerNull(_) => w.write_str("null"),
        }
    }

    pub fn display_ability_signature(
        &self,
        w: &mut impl Write,
        sig: TypedAbilitySignature,
    ) -> std::fmt::Result {
        let ability = self.abilities.get(sig.specialized_ability_id);
        self.write_ident(w, ability.name)?;
        if ability.parameters.is_empty() && ability.kind.arguments(self).is_empty() {
            return Ok(());
        }
        // Argument slices zip with the base ability's params: ability-side then impl-side
        let base = self.abilities.get(ability.base_ability_id);
        let base_params = self.mem.getn(base.parameters);
        write!(w, "[")?;
        let mut ability_params = base_params.iter().filter(|p| p.is_ability_side_param());
        for arg in ability.kind.arguments(self) {
            if let Some(param) = ability_params.next() {
                self.write_ident(w, param.name)?;
                w.write_str(" := ")?;
            }
            w.write_str(&self.type_id_to_string(*arg))?;
            w.write_str(", ")?;
        }
        let mut impl_params = base_params.iter().filter(|p| !p.is_ability_side_param());
        for arg in self.get_type_slice(sig.impl_arguments) {
            w.write_str("impl ")?;
            if let Some(param) = impl_params.next() {
                self.write_ident(w, param.name)?;
                w.write_str(" := ")?;
            }
            w.write_str(&self.type_id_to_string(*arg))?;
            w.write_str(", ")?;
        }
        write!(w, "]")?;
        Ok(())
    }

    pub fn ability_signature_to_string(&self, sig: TypedAbilitySignature) -> String {
        let mut s = String::new();
        self.display_ability_signature(&mut s, sig).unwrap();
        s
    }

    pub fn display_ability_impl(
        &self,
        w: &mut impl Write,
        id: AbilityImplId,
        display_functions: bool,
    ) -> std::fmt::Result {
        let i = self.ability_impls.get(id);
        let kind_str = match i.kind {
            AbilityImplKind::Concrete => "concrete",
            AbilityImplKind::Blanket => "blanket",
            AbilityImplKind::BlanketInstance { .. } => "blanket_instance",
            AbilityImplKind::TypeParamConstraint => "constraint",
            AbilityImplKind::Builtin => "builtin",
        };
        write!(w, "{kind_str:10} ")?;
        self.display_ability_signature(w, i.signature())?;
        write!(w, " for ")?;
        self.display_type_id(w, i.self_type_id, TypeDisplayMode::Name)?;
        if display_functions {
            w.write_str(" {\n")?;
            for ability_impl_fn in self.mem.getn(i.functions) {
                w.write_str("\t\t")?;
                match ability_impl_fn {
                    Some(AbilityImplFunction::FunctionId(ability_impl_fn)) => {
                        self.display_function(*ability_impl_fn, w, false)?
                    }
                    Some(AbilityImplFunction::Abstract(sig)) => {
                        w.write_str("abstract ")?;
                        self.display_function_signature(w, sig, None, None)?;
                    }
                    None => {
                        w.write_str("pending")?;
                    }
                    Some(AbilityImplFunction::Unavailable(_)) => {
                        w.write_str("unavailable")?;
                    }
                };
                writeln!(w)?;
            }
            w.write_str("}\n")?;
        }
        Ok(())
    }

    pub fn ability_impl_to_string(&self, id: AbilityImplId, display_functions: bool) -> String {
        let mut s = String::new();
        self.display_ability_impl(&mut s, id, display_functions).unwrap();
        s
    }

    pub fn pattern_to_string(&self, pattern_id: TypedPatternId) -> String {
        let mut s = String::new();
        self.display_pattern(pattern_id, &mut s).unwrap();
        s
    }

    pub fn pretty_print_types(&self, types: &[TypeId], sep: &str) -> String {
        let mut s = String::new();
        let mut first = true;
        for type_id in types.iter() {
            if !first {
                s.push_str(sep)
            }
            write!(s, "{}", self.type_id_to_string_ext(*type_id, TypeDisplayMode::Expand)).unwrap();
            first = false;
        }
        s
    }

    pub fn pretty_print_type_substitutions(
        &self,
        types: &[TypeSubstitutionPair],
        sep: &str,
    ) -> String {
        let mut s = String::new();
        let mut first = true;
        for pair in types.iter() {
            if !first {
                s.push_str(sep)
            }
            write!(
                s,
                "{} -> {}",
                self.type_id_to_string_ext(pair.from, TypeDisplayMode::Name),
                self.type_id_to_string_ext(pair.to, TypeDisplayMode::Name)
            )
            .unwrap();
            first = false;
        }
        s
    }

    pub fn write_ident<W: Write + ?Sized>(&self, w: &mut W, ident: StringId) -> std::fmt::Result {
        w.write_str(self.ident_str(ident))
    }

    pub fn display_qident<W: Write + ?Sized>(&self, w: &mut W, ident: &QIdent) -> std::fmt::Result {
        for ns in self.ast.mem.getn(ident.path(&self.ast.mem)) {
            self.write_ident(w, ns.name)?;
            write!(w, "/")?;
        }
        self.write_ident(w, ident.name)
    }

    pub fn qident_to_string(&self, ident: &QIdent) -> String {
        let mut s = String::with_capacity(128);
        self.display_qident(&mut s, ident).unwrap();
        s
    }

    pub fn function_signature_to_string(
        &self,
        fn_signature: &FunctionSignature,
        declaration: Option<FunctionId>,
    ) -> String {
        let mut s = String::new();
        self.display_function_signature(&mut s, fn_signature, None, declaration).unwrap();
        s
    }

    pub fn display_function_signature(
        &self,
        w: &mut impl Write,
        signature: &FunctionSignature,
        specialization_info: Option<SpecializationInfo>,
        declaration: Option<FunctionId>,
    ) -> std::fmt::Result {
        if let Some(name) = signature.name {
            self.write_ident(w, name)?;
        }
        if !signature.type_params.is_empty() {
            w.write_char('[')?;
            for (idx, tp) in self.mem.getn(signature.type_params).iter().enumerate() {
                if idx > 0 {
                    w.write_str(", ")?;
                }
                self.write_ident(w, self.get_type_parameter(*tp).name)?;
                // FIXME: render the type param constraints, including fnlikes
            }
            w.write_char(']')?;
        } else if let Some(spec_info) = specialization_info {
            let parent_type_params = self.get_function(spec_info.parent_function).type_params;
            w.write_char('[')?;
            for (index, arg) in self.get_type_slice(spec_info.type_arguments).iter().enumerate() {
                if index > 0 {
                    w.write_str(", ")?;
                }
                if let Some(param) = self.mem.getn(parent_type_params).get(index) {
                    self.write_ident(w, self.get_type_parameter(*param).name)?;
                    w.write_str(" := ")?;
                }
                w.write_str(&self.type_id_to_string(*arg))?;
            }
            w.write_char(']')?;
        }
        w.write_char('(')?;
        let function_type = self.types.get(signature.function_type).as_function().unwrap();
        for (idx, param) in self.mem.getn(function_type.logical_params()).iter().enumerate() {
            if idx > 0 {
                w.write_str(", ")?;
            }
            if let Some(declaration) = declaration {
                self.write_ident(w, self.get_declared_param_name(declaration, idx))?;
                w.write_str(": ")?;
            }
            self.display_type_id(w, param.type_id, TypeDisplayMode::Name)?;
        }
        w.write_str(")")?;
        if function_type.return_type != self.builtin_types.empty {
            w.write_str(": ")?;
            self.display_type_id(w, function_type.return_type, TypeDisplayMode::Name)?;
        }
        Ok(())
    }

    pub fn dump_types_to_string(&self) -> String {
        let mut s = String::new();
        self.dump_types(&mut s).unwrap();
        s
    }

    pub fn dump_type(&self, w: &mut impl Write, id: TypeId) -> std::fmt::Result {
        write!(w, "type #{:02} {:10} ", id, self.types.get(id).kind_name())?;
        let tvar_info = self.get_type_variable_counts(id);
        let l = match self.get_layout_nonmut(id) {
            Some(layout) => format!("layout: size={},align={}", layout.size, layout.align),
            None => "layout: none".to_string(),
        };
        let defn_name = self.get_defn_info(id).map(|i| self.ident_str(i.name));
        write!(w, "defn_name={} {}", defn_name.unwrap_or("-"), l)?;
        write!(
            w,
            "tparams={} holes={}",
            tvar_info.type_parameter_count, tvar_info.inference_hole_count
        )?;
        writeln!(w)?;
        self.display_type_id(w, id, TypeDisplayMode::Expand)?;
        Ok(())
    }

    pub fn dump_types(&self, w: &mut impl Write) -> std::fmt::Result {
        w.write_str("--- TYPES ---\n")?;
        for id in self.types.iter_ids() {
            writeln!(w)?;
            self.dump_type(w, id)?;
            w.write_str("\n")?;
        }
        Ok(())
    }

    pub fn dump_ability_impls(&self, w: &mut impl Write) -> std::fmt::Result {
        for (self_type_id, impls) in self.ability_impl_table.iter() {
            writeln!(
                w,
                "impls for {}",
                self.type_id_to_string_ext(*self_type_id, TypeDisplayMode::Expand)
            )?;
            for impl_handle in impls.as_slice(&self.mem) {
                w.write_str("\t")?;
                self.display_ability_impl(w, impl_handle.full_impl_id, true)?;
                w.write_str("\n")?;
            }
        }
        Ok(())
    }

    pub fn dump_blanket_impls(&self, w: &mut impl Write) -> std::fmt::Result {
        for (base_ab, impls) in self.blanket_impls.iter() {
            writeln!(
                w,
                "{:02} {}: {}",
                base_ab.0,
                self.ident_str(self.abilities.get(*base_ab).name),
                impls.len()
            )
            .unwrap();
        }
        Ok(())
    }

    pub fn dump_static_values(&self, w: &mut impl Write) -> std::fmt::Result {
        for (id, _value) in self.static_values.iter_with_ids() {
            write!(w, "{:04} ", id.as_u32())?;
            self.display_static_value(w, id, false)?;
            writeln!(w)?;
        }
        Ok(())
    }
}

#[derive(Clone, Copy)]
pub struct K1DisplayArgs {
    /// What exactly this does for each type is up to the implementor
    pub verbose: bool,
    pub user_facing: bool,
}
impl K1DisplayArgs {
    pub const fn user_facing() -> Self {
        Self { verbose: false, user_facing: true }
    }
    pub const fn verbose() -> Self {
        Self { verbose: true, user_facing: false }
    }
}

pub trait DepDisplay<Dep, Args> {
    fn fmt(&self, w: &mut dyn Write, dep: &Dep, args: &Args) -> std::fmt::Result;
}

impl<D, A> DepDisplay<D, A> for str {
    fn fmt(&self, f: &mut dyn Write, _dep: &D, _args: &A) -> std::fmt::Result {
        f.write_str(self)
    }
}

impl<D, A> DepDisplay<D, A> for Cow<'static, str> {
    fn fmt(&self, f: &mut dyn Write, _dep: &D, _args: &A) -> std::fmt::Result {
        f.write_str(self)
    }
}

impl<D, A> DepDisplay<D, A> for String {
    fn fmt(&self, f: &mut dyn Write, _dep: &D, _args: &A) -> std::fmt::Result {
        f.write_str(self)
    }
}

impl<D, A> DepDisplay<D, A> for anyhow::Error {
    fn fmt(&self, f: &mut dyn Write, _dep: &D, _args: &A) -> std::fmt::Result {
        f.write_str(&self.to_string())
    }
}

impl<D, A, T> DepDisplay<D, A> for &T
where
    T: DepDisplay<D, A> + ?Sized,
{
    fn fmt(&self, w: &mut dyn Write, dep: &D, args: &A) -> std::fmt::Result {
        (**self).fmt(w, dep, args)
    }
}

use core::fmt;

pub struct DepFmt<'d, 'a, 'v, D, A, T: ?Sized> {
    value: &'v T,
    dep: &'d D,
    args: &'a A,
}

impl<'d, 'a, 'v, D, A, T: ?Sized> fmt::Display for DepFmt<'d, 'a, 'v, D, A, T>
where
    T: DepDisplay<D, A>,
{
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        self.value.fmt(f, self.dep, self.args)
    }
}

pub fn depfmt<'d, 'a, 'v, D, A, T: ?Sized>(
    dep: &'d D,
    args: &'a A,
    value: &'v T,
) -> DepFmt<'d, 'a, 'v, D, A, T> {
    DepFmt { value, dep, args }
}

impl DepDisplay<TypedProgram, K1DisplayArgs> for MStr<MemTmp> {
    fn fmt(
        &self,
        w: &mut dyn Write,
        _k1: &TypedProgram,
        _args: &K1DisplayArgs,
    ) -> std::fmt::Result {
        w.write_str(self.as_str())
    }
}

impl DepDisplay<TypedProgram, K1DisplayArgs> for StringId {
    fn fmt(&self, w: &mut dyn Write, k1: &TypedProgram, _args: &K1DisplayArgs) -> std::fmt::Result {
        w.write_str(k1.ident_str(*self))
    }
}

impl DepDisplay<TypedProgram, K1DisplayArgs> for QIdent {
    fn fmt(&self, w: &mut dyn Write, k1: &TypedProgram, _args: &K1DisplayArgs) -> std::fmt::Result {
        k1.display_qident(w, self)
    }
}

impl DepDisplay<TypedProgram, K1DisplayArgs> for TypeId {
    fn fmt(&self, f: &mut dyn Write, k1: &TypedProgram, args: &K1DisplayArgs) -> std::fmt::Result {
        let mode = if args.verbose { TypeDisplayMode::Expand } else { TypeDisplayMode::Name };
        k1.display_type_id(f, *self, mode)
    }
}

impl<A> DepDisplay<TypedProgram, A> for MatchWitnessId {
    fn fmt(&self, f: &mut dyn Write, k1: &TypedProgram, _args: &A) -> std::fmt::Result {
        k1.display_match_witness(*self, f)
    }
}

impl<A> DepDisplay<TypedProgram, A> for TypedPatternId {
    fn fmt(&self, f: &mut dyn Write, k1: &TypedProgram, _args: &A) -> std::fmt::Result {
        k1.display_pattern(*self, f)
    }
}

impl DepDisplay<TypedProgram, K1DisplayArgs> for StaticValueId {
    fn fmt(&self, f: &mut dyn Write, k1: &TypedProgram, args: &K1DisplayArgs) -> std::fmt::Result {
        let pretty = args.user_facing;
        k1.display_static_value(f, *self, pretty)
    }
}

macro_rules! dep_display_via_display {
    ($($t:ty),* $(,)?) => { $(
        impl DepDisplay<TypedProgram, K1DisplayArgs> for $t {
            fn fmt(
                &self,
                f: &mut dyn Write,
                _k1: &TypedProgram,
                _args: &K1DisplayArgs,
            ) -> std::fmt::Result {
                write!(f, "{self}")
            }
        }
    )* };
}

dep_display_via_display!(
    u8,
    u32,
    u64,
    usize,
    i32,
    i64,
    colored::ColoredString,
    IntegerType,
    TypedIntValue,
    std::path::Display<'_>,
);

impl DepDisplay<TypedProgram, K1DisplayArgs> for crate::bc::UnitKind {
    fn fmt(
        &self,
        f: &mut dyn Write,
        _k1: &TypedProgram,
        _args: &K1DisplayArgs,
    ) -> std::fmt::Result {
        write!(f, "{self:?}")
    }
}

pub struct BoundedLineWriter<'a> {
    out: &'a mut String,
    budget: usize,
}

impl std::fmt::Write for BoundedLineWriter<'_> {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
        for c in s.chars() {
            let escape =
                crate::lex::SHARED_STRING_ESCAPED_CHARS.iter().find(|e| e.output as char == c);
            let len = if escape.is_some() { 2 } else { 1 };
            if len > self.budget {
                return Err(std::fmt::Error);
            }
            self.budget -= len;
            match escape {
                Some(e) => {
                    self.out.push('\\');
                    self.out.push(e.sentinel);
                }
                None => self.out.push(c),
            }
        }
        Ok(())
    }
}

pub fn write_bounded_line(
    out: &mut String,
    budget_chars: usize,
    write: impl FnOnce(&mut BoundedLineWriter) -> std::fmt::Result,
) {
    let mut w = BoundedLineWriter { out, budget: budget_chars };
    if write(&mut w).is_err() {
        w.out.push('…');
    }
}
