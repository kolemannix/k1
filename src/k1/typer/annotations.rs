use super::*;
use crate::parse::{ParsedAnnotation, ParsedAnnotationValue};

bitflags! {
    #[repr(transparent)]
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub(super) struct CoreAnnotations: u16 {
        const Builtin = 1;
        const Extern = 1 << 1;
        const Export = 1 << 2;
        const Lib = 1 << 3;
        const WasmImport = 1 << 4;
        const Inline = 1 << 5;
        const Cold = 1 << 6;
        const Test = 1 << 7;
        const LifecycleHook = 1 << 8;
        const Returned = 1 << 9;
        const Mutable = 1 << 10;
        const Tls = 1 << 11;
        const StaticPersist = 1 << 12;
        const Reload = 1 << 13;
        const Expose = 1 << 14;
        const Origins = Self::Builtin.bits() | Self::Extern.bits() | Self::Export.bits();
        const Providers = Self::Lib.bits() | Self::WasmImport.bits();
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum AnnotationTarget {
    Type,
    Field,
    Variant,
    Fn,
    Param,
    Global,
    Local,
    Ability,
    Impl,
    Namespace,
    Use,
}

impl AnnotationTarget {
    fn describe(self) -> (&'static str, CoreAnnotations) {
        type Core = CoreAnnotations;
        match self {
            AnnotationTarget::Type => ("a type", Core::Builtin),
            AnnotationTarget::Field => ("a field", Core::empty()),
            AnnotationTarget::Variant => ("a variant", Core::empty()),
            AnnotationTarget::Fn => (
                "a fn",
                Core::Origins
                    | Core::Providers
                    | Core::Inline
                    | Core::Cold
                    | Core::Test
                    | Core::LifecycleHook,
            ),
            AnnotationTarget::Param => ("a parameter", Core::empty()),
            AnnotationTarget::Global => (
                "a global",
                Core::Origins | Core::Providers | Core::Mutable | Core::Tls | Core::StaticPersist,
            ),
            AnnotationTarget::Local => ("a local", Core::Returned),
            AnnotationTarget::Ability => ("an ability", Core::empty()),
            AnnotationTarget::Impl => ("an impl", Core::empty()),
            AnnotationTarget::Namespace => ("a namespace", Core::Providers | Core::Reload),
            AnnotationTarget::Use => ("a use", Core::Expose),
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct EvaluatedAnnotations {
    pub values: PermSlice<StaticValueId>,
    pub core: CoreAnnotations,
    pub intrinsic: Option<StringId>,
    pub linkage: Linkage,
    pub provider: Option<ExternProvider>,
    pub fn_flags: TypedFunctionFlags,
}

impl TypedProgram {
    pub(super) fn eval_annotations(
        &mut self,
        annotations: AstSlice<ParsedAnnotation>,
        scope_id: ScopeId,
        target: AnnotationTarget,
    ) -> K1Result<EvaluatedAnnotations> {
        let mut evaluated = EvaluatedAnnotations {
            values: MSlice::empty(),
            core: CoreAnnotations::empty(),
            intrinsic: None,
            linkage: Linkage::Standard,
            provider: None,
            fn_flags: TypedFunctionFlags::empty(),
        };
        if annotations.is_empty() {
            return Ok(evaluated);
        }
        let (target_name, target_core) = target.describe();
        let mut values = self.mem.new_list(annotations.len());
        for annotation in self.ast.mem.getn(annotations) {
            let span = annotation.span;
            let type_id = self.find_annotation_type(&annotation.name, scope_id)?;
            if values.iter().any(|value| self.get_static_value_type(*value) == type_id) {
                kbail!(self, span, "@{} is here twice", &annotation.name);
            }

            // Value
            let ctx = EvalExprContext::make(scope_id);
            let value_id = match annotation.value {
                ParsedAnnotationValue::Zero => self.add_zero_static_value(type_id, span)?,
                ParsedAnnotationValue::Variant(variant) => {
                    self.execute_static_expr(variant, ctx.with_expected_type(Some(type_id)))?
                }
                ParsedAnnotationValue::Fields(args) => {
                    let Type::Struct(struct_type) = self.types.get(type_id) else {
                        kbail!(
                            self,
                            span,
                            "{} is an either, so its annotation needs a variant, as in @{}:variant",
                            &annotation.name,
                            &annotation.name
                        );
                    };
                    let fields = self.mem.getn(struct_type.fields);
                    let args = self.ast.mem.getn(args);
                    let tmp_mark = self.tmp.mark();
                    let mut placed: TmpList<Option<ParsedExprId>> =
                        self.tmp.new_list(fields.len() as u32);
                    placed.fill_to_cap(None);
                    self.place_args(
                        placed.as_slice_mut(),
                        args.len(),
                        |index| (args[index].name, args[index].value),
                        |arg| self.ast.exprs.get_span(arg),
                        |index| fields[index].name,
                        span,
                        "annotation ",
                    )?;
                    let mut field_values = self.tmp.new_list(fields.len() as u32);
                    for (field, arg) in fields.iter().zip(placed.as_slice()) {
                        field_values.push(match *arg {
                            None => self.add_zero_static_value(field.type_id, span)?,
                            Some(arg) => {
                                let arg_ctx = ctx.with_expected_type(Some(field.type_id));
                                let value = self.execute_static_expr(arg, arg_ctx)?;
                                let value_type_id = self.get_static_value_type(value);
                                if let Err(msg) =
                                    self.check_types(field.type_id, value_type_id, scope_id)
                                {
                                    kbail!(
                                        self,
                                        self.ast.exprs.get_span(arg),
                                        "Type mismatch for field {}: {}",
                                        field.name,
                                        msg
                                    );
                                }
                                value
                            }
                        });
                    }
                    let value =
                        self.static_values.add_struct_from_slice(type_id, field_values.as_slice());
                    self.tmp.reset_to(tmp_mark);
                    value
                }
            };
            values.push(value_id);

            // Core facts
            let info = self.get_defn_info(type_id).unwrap();
            if self.namespaces.get(info.namespace_id).scope_id != self.scopes.annotations_scope_id {
                continue;
            }
            let value = self.static_values.get(value_id);
            let name = match value.as_struct().map(|s| self.static_values.get_slice(s.fields)) {
                Some([name]) => self.static_values.get(*name).as_string(),
                _ => None,
            }
            .filter(|name| *name != StringId::EMPTY);
            let member = match value.as_enum() {
                Some((_, member)) => member.to_zext_bits() as usize,
                None => 0,
            };
            let module_id = self.get_scope_module(scope_id);
            let core = match self.ident_str(info.name) {
                "builtin" => {
                    evaluated.intrinsic = name;
                    CoreAnnotations::Builtin
                }
                "extern" => {
                    let namespace_id = self.scopes.nearest_parent_namespace(scope_id);
                    evaluated.linkage = Linkage::External {
                        module_id,
                        provider: self.namespaces.get(namespace_id).extern_provider,
                        symbol_name: name,
                    };
                    CoreAnnotations::Extern
                }
                "export" => {
                    evaluated.linkage = Linkage::Exported { symbol_name: name };
                    CoreAnnotations::Export
                }
                "lib" => {
                    evaluated.provider = name.map(ExternProvider::Lib);
                    CoreAnnotations::Lib
                }
                "wasm-import" => {
                    evaluated.provider = name.map(ExternProvider::WasmImport);
                    CoreAnnotations::WasmImport
                }
                "inline" => {
                    evaluated.fn_flags |=
                        [TypedFunctionFlags::Inline, TypedFunctionFlags::NoInline][member];
                    CoreAnnotations::Inline
                }
                "cold" => {
                    evaluated.fn_flags |= TypedFunctionFlags::Cold;
                    CoreAnnotations::Cold
                }
                "test" => {
                    evaluated.fn_flags |= [
                        TypedFunctionFlags::TestStatic | TypedFunctionFlags::TestRuntime,
                        TypedFunctionFlags::TestStatic,
                        TypedFunctionFlags::TestRuntime,
                    ][member];
                    CoreAnnotations::Test
                }
                "lifecycle-hook" => {
                    evaluated.fn_flags |= TypedFunctionFlags::LifecycleHook;
                    CoreAnnotations::LifecycleHook
                }
                "returned" => CoreAnnotations::Returned,
                "mutable" => CoreAnnotations::Mutable,
                "tls" => CoreAnnotations::Tls,
                "static-persist" => CoreAnnotations::StaticPersist,
                "reload" => CoreAnnotations::Reload,
                "expose" => CoreAnnotations::Expose,
                name => self.ice_span(span, format!("core annotation {name} is not handled")),
            };
            if !target_core.contains(core) {
                kbail!(self, span, "@{} does not go on {}", &annotation.name, target_name);
            }
            for (group, members) in [
                (CoreAnnotations::Origins, "@builtin, @extern or @export"),
                (CoreAnnotations::Providers, "@lib or @wasm-import"),
            ] {
                if group.contains(core) && evaluated.core.intersects(group) {
                    kbail!(self, span, "Only one of {} goes on {}", members, target_name);
                }
            }
            evaluated.core |= core;
            if evaluated.intrinsic.is_some() && target != AnnotationTarget::Fn {
                kbail!(self, span, "@builtin names an intrinsic only on a fn");
            }
            if CoreAnnotations::Providers.contains(core) {
                match evaluated.provider {
                    None => kbail!(self, span, "@{} needs a name", &annotation.name),
                    Some(ExternProvider::Lib(lib))
                        if self.plan.get_module_lib(module_id, self.ident_str(lib)).is_none() =>
                    {
                        kbail!(self, span, "This module has no library named '{}'", lib);
                    }
                    Some(_) => {}
                }
            }
        }
        if evaluated.provider.is_some() && target != AnnotationTarget::Namespace {
            let Linkage::External { provider, .. } = &mut evaluated.linkage else {
                let span = self.ast.mem.getn(annotations)[0].span;
                kbail!(self, span, "@lib and @wasm-import go beside @extern");
            };
            *provider = evaluated.provider;
        }
        evaluated.values = values.to_slice();
        Ok(evaluated)
    }

    pub(super) fn compile_annotations_for_type_defn(
        &mut self,
        parsed_id: ParsedTypeDefnId,
        scope_id: ScopeId,
    ) -> K1Result<PermSlice<StaticValueId>> {
        let defn = *self.ast.get_type_defn(parsed_id);
        if defn.annotations.is_empty() {
            return Ok(MSlice::empty());
        }
        match self.type_annotations.get(&parsed_id) {
            Some(Some(annotations)) => return Ok(*annotations),
            Some(None) => {
                kbail!(
                    self,
                    defn.name_span,
                    "The annotations on {} depend on themselves",
                    defn.name
                )
            }
            None => {}
        }
        self.type_annotations.insert(parsed_id, None);
        let target = AnnotationTarget::Type;
        let evaluated =
            self.eval_annotations(defn.annotations, scope_id, target).and_then(|evaluated| {
                if evaluated.core.contains(CoreAnnotations::Builtin) && defn.value_expr.is_some() {
                    kbail!(self, defn.name_span, "@builtin goes on a type with no definition");
                }
                Ok(evaluated.values)
            });
        let annotations = evaluated.unwrap_or_else(|e| {
            self.report(e);
            MSlice::empty()
        });
        self.type_annotations.insert(parsed_id, Some(annotations));
        Ok(annotations)
    }

    fn find_annotation_type(&mut self, name: &QIdent, scope_id: ScopeId) -> K1Result<TypeId> {
        let annotations = self.ast.idents.b.annotations;
        let found_scope_id = if name.has_path() {
            let path_scope_id = self.resolve_qident(scope_id, name)?;
            self.scopes.find_exposed_namespace_scope(path_scope_id, annotations)
        } else {
            match self.scopes.find_annotation_scope(scope_id, name.name, annotations) {
                Ok(found) => found,
                Err((a, b)) => kbail!(
                    self,
                    name.name_span,
                    "@{} is ambiguous: {} and {} both have it",
                    name,
                    self.namespace_id_to_string(self.scopes.nearest_parent_namespace(a)),
                    self.namespace_id_to_string(self.scopes.nearest_parent_namespace(b))
                ),
            }
        };
        if self.string_is_completion_marker(name.name, true) {
            let site = if name.has_path() {
                CompletionSite::Path {
                    path_scope_id: found_scope_id.unwrap_or(scope_id),
                    is_absolute: false,
                }
            } else {
                CompletionSite::Annotation { scope_id }
            };
            self.set_completion_site(site);
        }
        let Some(found_scope_id) = found_scope_id
            .filter(|found_scope_id| self.scopes.has_exposed_type(*found_scope_id, name.name))
        else {
            kbail!(self, name.name_span, "No annotation named {} here", name);
        };
        let type_id = self.eval_type_application(
            parse::TypeApplication {
                name: QIdent::naked(name.name, name.name_span),
                args: MSlice::empty(),
                span: name.name_span,
            },
            None,
            found_scope_id,
        )?;
        if self.type_defn_context.stack.iter().any(|e| e.reserved_type_id == Some(type_id)) {
            kbail!(self, name.name_span, "@{} is still being defined", name);
        }
        let is_nominal = self.get_defn_info(type_id).is_some();
        let type_ok =
            matches!(self.types.get(type_id), Type::Struct(_) | Type::Sum(_) | Type::Enum(_));
        if !is_nominal || !type_ok {
            kbail!(
                self,
                name.name_span,
                "An annotation is a named struct or either; {} is {}",
                name,
                type_id
            );
        }
        Ok(type_id)
    }

    fn add_zero_static_value(&mut self, type_id: TypeId, span: Span) -> K1Result<StaticValueId> {
        if !self.get_type_variable_counts(type_id).is_zero_safe {
            kbail!(self, span, "{} has no zero, so it cannot be left out", type_id);
        }
        Ok(self.static_values.add(StaticValue::Zero(type_id)))
    }
}
