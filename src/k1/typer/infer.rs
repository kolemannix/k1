use super::trace::TraceKind;
/// Inference in the `typer` phase.
///
/// Obviously the lines are really blurry, and I honestly might just prefer to leave everything in
/// typer.rs, but tooling starts to have bad latency around 15k lines, and there's a clear enough
/// theme here that it feels ok to break it out. But this is by no means an encapsulation, just
/// a rough-cut grouping
///
/// <todo, one day a write up about our inference
use super::*;
use crate::spair;
use crate::{kbail, kerr};

/// Wiring for reusing argument evaluations done during inference (see infer_types):
/// a value argument is evaluated once with the caller's context. If its parameter type
/// is hole-free once the argument's own type has been learned from, later learning can
/// no longer change it, and the argument is recorded here for eval_function_call to
/// reuse instead of re-evaluating
pub(crate) struct InferArgStash<'a> {
    /// The caller's evaluation context; when it is inference-mode, stashed exprs are
    /// inference-mode results, which is exactly what the later argument walks of the
    /// same (discarded) call would produce
    pub ctx: EvalExprContext,
    /// Value arguments that must not be stashed; fnlike type params get their
    /// values from determine_fnlike_type_args_for_call instead of the argument pass
    pub excluded_args: &'a [ParsedExprId],
    pub erase_statics: bool,
    /// Output: each stashed argument keyed by its parsed expr, so consumers splice by
    /// identity rather than depending on argument alignment order
    pub stashed: &'a mut TmpList<(ParsedExprId, TypedExprId)>,
}

pub(crate) enum InferenceFailure {
    Mismatch {
        expected: TypeId,
        actual: TypeId,
        reason: &'static str,
        span: Span,
    },
    Unsolved {
        params: MSlice<TypeId, MemTmp>,
        arguments: MSlice<(TypeId, TypeId), MemTmp>,
        solutions: MSlice<TypeSubstitutionPair, MemTmp>,
        span: Span,
    },
    Error(K1Message),
}

impl TypedProgram {
    /// Performs type inference given an input of, essentially, (expected type, actual type) and
    /// a series of parameters to solve for, and performs unification/matching on those pairs.
    ///
    /// allow_mismatch allows inference to continue when a term does not match with its position's
    /// type.
    /// It is currently used to avoid reporting a mismatch on the return type
    /// before we're able to learn more about the rest of the inference.
    /// We get a better error message if we wait to report the mismatch until the end
    pub(crate) fn infer_types(
        &mut self,
        all_type_params: &[TypeId],
        // Sometimes, we don't need to solve everything. An example is when resolving
        // an ability call, we don't need to solve for the impl-side params, as they will come
        // once we look up the impl.
        //
        // But in this case we still instantiate all the params as type holes, so that we can
        // detect inconsistencies, and so that we don't have to bind type variables to themselves
        // as a separate step
        must_solve_params: &[TypeId],
        inference_pairs: &[InferenceInputPair],
        span: Span,
        scope_id: ScopeId,
        stash: Option<InferArgStash>,
    ) -> Result<(TmpSlice<TypeId>, TmpSlice<TypeId>), InferenceFailure> {
        if self.inference_context_stack.is_empty() {
            self.ictx_push();
        }

        self.ictx_mut().origin_stack.push(span);
        let frame = self.trace_push(TraceKind::TypeInfer, span.global_start, 0);
        let result = self.infer_types_inner(
            all_type_params,
            must_solve_params,
            inference_pairs,
            span,
            scope_id,
            stash,
        );

        self.trace_pop(frame);
        let popped = self.ictx_mut().origin_stack.pop().unwrap();
        debug_assert_eq!(popped, span);
        if self.ictx().origin_stack.is_empty() {
            debug!("Resetting inference context");
            self.ictx_pop();
        }
        result
    }

    pub(crate) fn infer_generic_instance(
        &mut self,
        type_params: TypeIdSlice,
        self_type: TypeId,
        type_args: &[CallTypeArg],
        value_pairs: &[InferenceInputPair],
        erase_statics: bool,
        stashed: &mut TmpList<(ParsedExprId, TypedExprId)>,
        ctx: EvalExprContext,
        span: Span,
    ) -> K1Result<TypeId> {
        let self_info = self.get_instance_info(self_type).copied();
        if let Some(expected) = ctx.expected_type_id
            && type_args.is_empty()
            && value_pairs.is_empty()
            && let Some(expected_info) = self.get_instance_info(expected)
            && self_info.is_some_and(|i| i.generic_parent == expected_info.generic_parent)
        {
            return Ok(expected);
        }
        let type_params = self.mem.getn(type_params);
        let self_args = self_info.map_or(&[][..], |info| self.get_type_slice(info.type_args));
        let mut pairs: TmpList<InferenceInputPair> =
            self.tmp.new_list((type_args.len() + value_pairs.len()) as u32 + 1);
        for type_arg in type_args {
            pairs.push(InferenceInputPair {
                arg: TypeOrParsedExpr::Type(type_arg.type_id),
                param_type: self_args[type_arg.param_index as usize],
                allow_mismatch: false,
            });
        }
        if let Some(expected) = ctx.expected_type_id {
            pairs.push(InferenceInputPair {
                arg: TypeOrParsedExpr::Type(expected),
                param_type: self_type,
                allow_mismatch: true,
            });
        }
        pairs.extend(value_pairs);
        let stash = InferArgStash { ctx, excluded_args: &[], erase_statics, stashed };
        let (solutions, _all_solutions) = self
            .infer_types(type_params, type_params, &pairs, span, ctx.scope_id, Some(stash))
            .map_err(|f| self.render_inference_failure(f))?;
        let solution_pairs = self.zip_types_to_subst_pairs(type_params, self.tmp.getn(solutions));
        self.check_type_args_constraints(&solution_pairs, span, ctx.scope_id)?;
        for type_arg in type_args {
            let self_arg = self_args[type_arg.param_index as usize];
            let solved = self.substitute_in_type(self_arg, &solution_pairs);
            if let Err(msg) = self.check_types(type_arg.type_id, solved, ctx.scope_id) {
                kbail!(self, span, "{}", msg);
            }
        }
        Ok(self.substitute_in_type(self_type, &solution_pairs))
    }

    pub(crate) fn is_evaluating_for_inference(&self, ctx: EvalExprContext) -> bool {
        ctx.is_inference()
            || ctx.expected_type_id.is_some_and(|expected| !self.is_type_free_of_holes(expected))
    }

    pub(crate) fn get_self_instance_of_generic(
        &mut self,
        generic: TypeId,
    ) -> (TypeIdSlice, TypeId) {
        let params = self.types.get(generic).expect_generic().params;
        (params, self.instantiate_generic_type(generic, self.mem.getn(params)))
    }

    pub(crate) fn get_generic_to_infer(&self, type_id: TypeId) -> Option<TypeId> {
        match self.get_instance_info(type_id) {
            _ if self.types.get(type_id).as_generic().is_some() => Some(type_id),
            Some(info) if !self.is_type_free_of_holes(type_id) => Some(info.generic_parent),
            _ => None,
        }
    }

    pub(crate) fn is_type_free_of_holes(&self, type_id: TypeId) -> bool {
        let counts = self.get_type_variable_counts(type_id);
        counts.inference_hole_count == 0 && counts.unresolved_static_count == 0
    }

    fn get_expected_type_so_far(&mut self, gen_param: TypeId, frame_start: u32) -> TypeId {
        let frame_slots = &self.ictx().slots[frame_start as usize..];
        match frame_slots.iter().find(|s| s.param_type == gen_param) {
            Some(slot) => slot.solution.unwrap_or(slot.hole_type),
            None if self.type_variable_counts.get(gen_param).type_parameter_count == 0 => gen_param,
            None => {
                let frame_slot_count = self.ictx().slots.len() as u32 - frame_start;
                let mut frame_subst: TmpList<TypeSubstitutionPair> =
                    self.tmp.new_list(frame_slot_count);
                for s in &self.ictx().slots[frame_start as usize..] {
                    frame_subst.push(spair! { s.param_type => s.solution.unwrap_or(s.hole_type) });
                }
                self.substitute_in_type(gen_param, &frame_subst)
            }
        }
    }

    fn infer_types_inner(
        &mut self,
        all_type_params: &[TypeId],
        must_solve_params: &[TypeId],
        inference_pairs: &[InferenceInputPair],
        span: Span,
        scope_id: ScopeId,
        mut stash: Option<InferArgStash>,
    ) -> Result<(TmpSlice<TypeId>, TmpSlice<TypeId>), InferenceFailure> {
        let infer_depth = self.ictx().origin_stack.len();
        let frame_start = self.ictx().slots.len() as u32;
        for (idx, param) in all_type_params.iter().enumerate() {
            let hole_index = idx as u32 + frame_start;

            let static_type = self.types.get(*param).as_type_parameter().unwrap().static_constraint;

            let type_hole = self.get_inference_hole(hole_index, static_type);

            self.ictx_mut().slots.push(InferenceSlot {
                param_type: *param,
                hole_type: type_hole,
                solution: None,
                fully_solved: false,
            });
        }

        let slots_are_final = must_solve_params.len() == all_type_params.len();

        // Used for the error message, mainly
        let mut arguments: TmpList<(TypeId, TypeId)> =
            self.tmp.new_list(inference_pairs.len() as u32);
        let mut deferred_errors: TmpList<(K1Message, TypeId)> = self.tmp.new_list(0);
        let mut first_mismatch: Option<InferenceFailure> = None;
        // The heart of the inference process:
        // - For each pair of (<actual type> <expected type>), we 'pattern match' on the types
        //   and learn what we can about all of the type holes
        // - The parameter type is 'instantiated' first: each type parameter like 'T' maps
        //   directly to its current solution if we have one, or to its inference hole like '0
        //   otherwise. Getting the 'expected type so far' in one pass this way gives us
        //   better results for later arguments once we've learned from prior ones, and
        //   solved params never materialize types with holes in them.
        let pair_count = inference_pairs.len();
        let mut retry_pairs: List<u32, MemTmp> = self.tmp.new_list(0);
        let mut pair_cursor = 0;
        while pair_cursor < pair_count + retry_pairs.len() {
            let is_retry = pair_cursor >= pair_count;
            let index = if is_retry {
                retry_pairs.as_slice()[pair_cursor - pair_count] as usize
            } else {
                pair_cursor
            };
            pair_cursor += 1;
            let InferenceInputPair { arg: expr, param_type: gen_param, allow_mismatch } =
                &inference_pairs[index];
            debug!("[infer {infer_depth}] Inferring call argument {} / {}", index + 1, pair_count);

            let expected_type_so_far = self.get_expected_type_so_far(*gen_param, frame_start);
            debug!(
                "[infer {infer_depth}] Expected type is: {}",
                self.type_id_to_string(expected_type_so_far)
            );

            let mut stash_candidate: Option<(ParsedExprId, TypedExprId, ScopeId)> = None;
            let (argument_type, argument_span) = match expr {
                TypeOrParsedExpr::Type(type_id) => (*type_id, span),
                TypeOrParsedExpr::Parsed(parsed_expr) => {
                    let expected_is_concrete = self.is_type_free_of_holes(expected_type_so_far);
                    let stash_ctx = match &stash {
                        Some(st)
                            if (expected_is_concrete || slots_are_final)
                                && !st.excluded_args.contains(parsed_expr) =>
                        {
                            Some(st.ctx)
                        }
                        _ => None,
                    };
                    let eval_ctx = match stash_ctx {
                        Some(ctx) => ctx
                            .with_expected_type(Some(expected_type_so_far))
                            .with_is_method_receiver(false),
                        None => EvalExprContext::make(scope_id)
                            .with_inference()
                            .with_expected_type(Some(expected_type_so_far)),
                    };
                    match self.eval_expr_with_coercion(*parsed_expr, eval_ctx, false) {
                        Ok(expr_id) => {
                            if stash_ctx.is_some() {
                                stash_candidate = Some((*parsed_expr, expr_id, eval_ctx.scope_id));
                            }
                            let mut expr_type = self.exprs.get_type(expr_id);
                            if stash.as_ref().is_some_and(|s| s.erase_statics) {
                                expr_type = self.get_type_family_type(expr_type);
                            }
                            let expr_span = self.exprs.get_span(expr_id);
                            debug!(
                                "[infer {infer_depth}] Actual type is: {}",
                                self.type_id_to_string(expr_type)
                            );
                            (expr_type, expr_span)
                        }
                        Err(e) => {
                            // A lambda or variant literal evaluated against an expected
                            // type that still has holes fails easily (its param/enum types
                            // aren't known yet); the post-inference argument pass
                            // re-evaluates it concretely and reports the real error if it
                            // is genuinely mis-written. But a failure against a concrete
                            // expected type is still a real error right now
                            match self.ast.exprs.get(self.ast.exprs.skip_type_hint(*parsed_expr)) {
                                ParsedExpr::Lambda(_) | ParsedExpr::Variant(_)
                                    if !expected_is_concrete =>
                                {
                                    if is_retry {
                                        deferred_errors.push_grow(&mut self.tmp, (e, *gen_param));
                                    } else {
                                        retry_pairs.push_grow(&mut self.tmp, index as u32);
                                    }
                                    continue;
                                }
                                _ => return Err(InferenceFailure::Error(e)),
                            }
                        }
                    }
                }
            };
            arguments.push((argument_type, *gen_param));
            debug!(
                "[infer {infer_depth}] unify {} =:= {}",
                self.type_id_to_string(argument_type),
                self.type_id_to_string(expected_type_so_far),
            );
            if let Err(reason) =
                self.unify_and_find_substitutions(argument_type, expected_type_so_far)
                && !allow_mismatch
                && first_mismatch.is_none()
            {
                first_mismatch = Some(InferenceFailure::Mismatch {
                    expected: expected_type_so_far,
                    actual: argument_type,
                    reason,
                    span: argument_span,
                });
            }

            // After each pair is 'walked', we apply the constraints of any param that just
            // became fully solved. Solving one param can transitively solve others (including
            // inside apply_constraints_to_inferred_type itself); the queue picks those up too
            while let Some(slot_index) = self.ictx_mut().newly_solved.pop() {
                let slot = self.ictx().slots[slot_index as usize];
                let solution = slot.solution.unwrap();
                debug!(
                    "[infer {infer_depth}] ****** GOT NEWLY SOLVED PARAM {} -> {}",
                    self.type_id_to_string(slot.param_type),
                    self.type_id_to_string(solution)
                );
                self.apply_constraints_to_inferred_type(
                    slot.param_type,
                    solution,
                    scope_id,
                    argument_span,
                )
                .map_err(InferenceFailure::Error)?;
            }

            if let Some((parsed_expr, expr_id, arg_scope_id)) = stash_candidate {
                let final_type = self.get_expected_type_so_far(*gen_param, frame_start);
                if self.is_type_free_of_holes(final_type) {
                    if let Ok(coerced) =
                        self.check_and_coerce_expr(final_type, expr_id, arg_scope_id, false)
                    {
                        stash
                            .as_mut()
                            .unwrap()
                            .stashed
                            .push_grow(&mut self.tmp, (parsed_expr, coerced));
                    }
                }
            }
        }

        let mut solutions: List<TypeId, MemTmp> = self.tmp.new_list(must_solve_params.len() as u32);
        let mut unsolved_params: List<TypeId, MemTmp> =
            self.tmp.new_list(must_solve_params.len() as u32);
        // Parallel to all_type_params; TypeId::PENDING marks an unsolved param
        let mut all_solutions: List<TypeId, MemTmp> =
            self.tmp.new_list(all_type_params.len() as u32);

        for (idx, param) in all_type_params.iter().enumerate() {
            let slot = self.ictx().slots[frame_start as usize + idx];
            debug_assert_eq!(slot.param_type, *param);
            let is_must_solve = must_solve_params.contains(param);
            if let Some(solution) = slot.solution {
                all_solutions.push(solution);
                if is_must_solve {
                    solutions.push(solution);
                };
            } else {
                all_solutions.push(TypeId::PENDING);
                if is_must_solve {
                    unsolved_params.push(*param);
                }
            }
        }
        if !unsolved_params.is_empty() {
            if let Some(mismatch) = first_mismatch {
                return Err(mismatch);
            }
            for (error, gen_param) in deferred_errors.as_slice().iter().copied() {
                let expected_type = self.get_expected_type_so_far(gen_param, frame_start);
                if !self.is_type_free_of_holes(expected_type) {
                    return Err(InferenceFailure::Error(error));
                }
            }
            let mut solved_pairs: List<TypeSubstitutionPair, MemTmp> =
                self.tmp.new_list(self.ictx().slots.len() as u32);
            for s in &self.ictx().slots {
                if let Some(sol) = s.solution {
                    solved_pairs.push(spair! { s.param_type => sol });
                }
            }
            return Err(InferenceFailure::Unsolved {
                params: unsolved_params.to_slice(),
                arguments: arguments.to_slice(),
                solutions: solved_pairs.to_slice(),
                span,
            });
        }
        debug!("INFER DONE {}", self.pretty_print_types(solutions.as_slice(), ", "));
        Ok((solutions.to_slice(), all_solutions.to_slice()))
    }

    pub(crate) fn render_inference_failure(&self, failure: InferenceFailure) -> K1Message {
        match failure {
            InferenceFailure::Mismatch { expected, actual, reason, span } => kerr!(
                self,
                span,
                "(unify fail) Passed value does not match expected type: expected {} but got {}\nReason: {}",
                expected,
                actual,
                reason
            ),
            InferenceFailure::Unsolved { params, arguments, solutions, span } => {
                let params = self
                    .tmp
                    .getn(params)
                    .iter()
                    .map(|p| self.ident_str(self.types.get(*p).as_type_parameter().unwrap().name))
                    .collect::<Vec<_>>()
                    .join(", ");
                if arguments.is_empty() {
                    return kerr!(self, span, "Could not solve for {}", params);
                }
                kerr!(
                    self,
                    span,
                    "Could not solve for {} given arguments:\n{}\nSolutions: {}",
                    params,
                    self.tmp
                        .getn(arguments)
                        .iter()
                        .map(|(passed_type, param_type)| {
                            format!(
                                "{}: {}",
                                self.type_id_to_string_ext(
                                    *passed_type,
                                    dump::TypeDisplayMode::Name
                                ),
                                self.type_id_to_string_ext(
                                    *param_type,
                                    dump::TypeDisplayMode::Name
                                ),
                            )
                        })
                        .collect::<Vec<_>>()
                        .join("\n"),
                    self.pretty_print_type_substitutions(self.tmp.getn(solutions), ", ")
                )
            }
            InferenceFailure::Error(error) => error,
        }
    }

    /// Called from infer_types
    ///
    /// Each time we get a _concrete_ substitution for a param,
    /// if the param has constraints,
    /// we need to 'learn' from the constraints, adding an inference pair to the mix
    /// for each ability param and ability impl param in that constraint.
    /// Consider:
    /// fn find[T, I: Iterator[Item = T]](i: I, fn: \T -> bool)
    /// find(myList, \i i.isEven())
    ///      ^
    /// We need to learn T FROM THE ABILITY IMPL FOR ITERATOR FOR MYLIST, so that we can infer the
    /// type of the function param in \i i.isEven(). We can't learn it from just the callsite.
    pub(crate) fn apply_constraints_to_inferred_type(
        &mut self,
        type_param_id: TypeId,
        solution_type_id: TypeId,
        scope_id: ScopeId,
        span: Span,
    ) -> K1Result<()> {
        let infer_depth = self.ictx().origin_stack.len();
        if let Some(static_type) = self.get_type_parameter(type_param_id).static_constraint {
            debug!(
                "[infer {infer_depth}] > learning from STATIC param {} := {}. static type: {}",
                self.type_id_to_string(type_param_id),
                self.type_id_to_string(solution_type_id),
                self.type_id_to_string(static_type),
            );
            let Some(solution_static_type) = self.get_value_type_id_of_type(solution_type_id)
            else {
                error!(
                    "The solution was not a static type; this is probably crashworthy because we shouldn't have accepted it"
                );
                return Ok(());
            };
            let subst_set = self.make_inference_substitution_set();
            let static_type_subst = self.substitute_in_type(static_type, &subst_set);
            // TODO: This function should probably just report the findings, not apply new
            // substitutions, because there may be other things we need to do when we learn a type
            // like when we learn a static type param I think we may need to do more
            let _ = self.unify_and_find_substitutions(solution_static_type, static_type_subst);
            return Ok(());
        }
        let constraint_impls = self.get_constrained_ability_impls_for_type(type_param_id);

        if constraint_impls.is_empty() {
            return Ok(());
        }

        debug!(
            "[infer {infer_depth}] > learning from param {} := {}. constraints: {}",
            self.type_id_to_string(type_param_id),
            self.type_id_to_string(solution_type_id),
            constraint_impls.len()
        );
        let subst_set = self.make_inference_substitution_set();

        for constraint in constraint_impls.as_slice() {
            let constraint_signature = self.ability_impls.get(constraint.full_impl_id).signature();

            let sig = self.substitute_in_ability_signature(&subst_set, constraint_signature, span);
            debug!(
                "[infer {infer_depth}] trying to learn from sig: {}",
                self.ability_signature_to_string(sig)
            );

            let specialized_ability = self.abilities.get(sig.specialized_ability_id);
            let base_ability_id = specialized_ability.base_ability_id;
            let ability_args = specialized_ability.kind.arguments(self);
            let impl_handle = match self.find_valid_ability_impl(
                solution_type_id,
                base_ability_id,
                ability_args,
                scope_id,
                span,
            ) {
                Err(msg) => {
                    debug!("[infer {infer_depth}] deferring to the call's other args: {msg}");
                    continue;
                }
                Ok(Some(impl_handle)) => impl_handle,
                Ok(None) => match self.generate_builtin_ability_impl_for_type(
                    solution_type_id,
                    base_ability_id,
                    scope_id,
                    span,
                ) {
                    Ok(impl_handle) => impl_handle,
                    Err(_) if !ability_args.iter().all(|a| self.is_type_free_of_holes(*a)) => {
                        debug!("[infer {infer_depth}] deferring until the ability args are solved");
                        continue;
                    }
                    Err(msg) => {
                        let signature = self.ability_impls.get(constraint.full_impl_id).signature();
                        kbail!(
                            self,
                            span,
                            "Could not satisfy ability constraint {} for given type {} = {} due to: {msg}",
                            self.ability_signature_to_string(signature),
                            type_param_id,
                            solution_type_id
                        );
                    }
                },
            };
            let the_impl = self.ability_impls.get(impl_handle.full_impl_id);
            let ability_arg_iterator = self
                .abilities
                .get(sig.specialized_ability_id)
                .kind
                .arguments(self)
                .iter()
                .zip(self.abilities.get(the_impl.ability_id).kind.arguments(self));
            let impl_arg_iterator = self
                .get_type_slice(sig.impl_arguments)
                .iter()
                .zip(self.get_type_slice(the_impl.impl_arguments));
            for (constrained_type, found_impl_type) in ability_arg_iterator.chain(impl_arg_iterator)
            {
                debug!(
                    "[infer {infer_depth}] I will unify impl args {} and {}",
                    self.type_id_to_string(*constrained_type),
                    self.type_id_to_string(*found_impl_type)
                );
                let _ = self.unify_and_find_substitutions(*found_impl_type, *constrained_type);
            }
        }
        Ok(())
    }

    /// Returns the solved type params; each value argument that inference already
    /// evaluated is appended to `stashed_args` for the caller to splice in instead of
    /// re-evaluating
    pub(crate) fn infer_and_constrain_call_type_args(
        &mut self,
        fn_call: &ParsedCall,
        call_type_args: &[CallTypeArg],
        call_span: Span,
        generic_function_sig: FunctionSignature,
        ctx: EvalExprContext,
        args_and_params: &ArgsAndParams,
        stashed_args: &mut TmpList<(ParsedExprId, TypedExprId)>,
    ) -> K1Result<TmpSlice<TypeId>> {
        debug!("infer_and_constrain_call_type_args");
        debug_assert!(generic_function_sig.has_type_params());
        let type_params = generic_function_sig.type_params;
        let solved_type_params = if call_type_args.len() == type_params.len() as usize {
            let mut passed_types: TmpList<TypeId> = self.tmp.new_list(type_params.len());
            for call_type_arg in call_type_args {
                passed_types.push(call_type_arg.type_id);
            }
            passed_types.to_slice()
        } else {
            let return_type = self
                .types
                .get(generic_function_sig.function_type)
                .as_function()
                .unwrap()
                .return_type;
            let inference_pairs = self.get_call_inference_pairs(
                self.mem.getn(type_params),
                call_type_args,
                ctx.expected_type_id,
                return_type,
                args_and_params,
            );
            let excluded_args = args_and_params.get_fnlike_args(
                generic_function_sig.fnlike_type_params,
                &mut self.tmp,
                &self.mem,
            );
            let stash = Some(InferArgStash {
                ctx,
                excluded_args: self.tmp.getn(excluded_args),
                erase_statics: false,
                stashed: stashed_args,
            });
            let (solutions, _all_solutions) = self
                .infer_types(
                    self.mem.getn(type_params),
                    self.mem.getn(type_params),
                    self.tmp.getn(inference_pairs),
                    call_span,
                    ctx.scope_id,
                    stash,
                )
                .map_err(|f| self.render_inference_failure(f))?;
            solutions
        };

        let params_to_solutions_pairs = self.zip_types_to_subst_pairs(
            self.mem.getn(type_params),
            self.tmp.getn(solved_type_params),
        );
        for (index, pair) in params_to_solutions_pairs.iter().enumerate() {
            let span = match call_type_args.iter().find(|arg| arg.param_index == index as u32) {
                Some(call_type_arg) => call_type_arg.span,
                None => call_span,
            };
            self.check_type_constraints(
                pair.from,
                pair.to,
                &params_to_solutions_pairs,
                ctx.scope_id,
                span,
            )
            .map_err(|e| {
                kerr!(
                    self,
                    e.span,
                    "{}. Therefore, cannot call function '{}' with given types: {}",
                    e.message,
                    fn_call.name.name,
                    self.pretty_print_types(self.tmp.getn(solved_type_params), ", ")
                )
            })?;
        }
        Ok(solved_type_params)
    }

    pub(crate) fn get_call_inference_pairs(
        &mut self,
        type_params: &[TypeId],
        call_type_args: &[CallTypeArg],
        expected_type: Option<TypeId>,
        return_type: TypeId,
        args_and_params: &ArgsAndParams,
    ) -> TmpSlice<InferenceInputPair> {
        let mut pairs: TmpList<InferenceInputPair> =
            self.tmp.new_list(type_params.len() as u32 + 1 + args_and_params.args.len());
        for call_type_arg in call_type_args {
            pairs.push(InferenceInputPair {
                arg: TypeOrParsedExpr::Type(call_type_arg.type_id),
                param_type: type_params[call_type_arg.param_index as usize],
                allow_mismatch: false,
            });
        }
        let args = self.tmp.getn(args_and_params.args);
        let params = self.mem.getn(args_and_params.params);
        for (arg, param) in args.iter().zip(params) {
            let Some(MaybeTypedExpr::Typed(typed_arg)) = arg else { continue };
            pairs.push(InferenceInputPair {
                arg: TypeOrParsedExpr::Type(self.exprs.get_type(*typed_arg)),
                param_type: param.type_id,
                allow_mismatch: false,
            });
        }
        if let Some(expected) = expected_type {
            pairs.push(InferenceInputPair {
                arg: TypeOrParsedExpr::Type(expected),
                param_type: return_type,
                allow_mismatch: true,
            });
        }
        for (arg, param) in args.iter().zip(params) {
            let Some(MaybeTypedExpr::Parsed(parsed_arg)) = arg else { continue };
            pairs.push(InferenceInputPair {
                arg: TypeOrParsedExpr::Parsed(*parsed_arg),
                param_type: param.type_id,
                allow_mismatch: false,
            });
        }
        pairs.to_slice()
    }

    pub(crate) fn determine_fnlike_type_args_for_call(
        &mut self,
        original_function_sig: FunctionSignature,
        type_args: &[TypeId],
        args_and_params: &ArgsAndParams,
        ctx: EvalExprContext,
    ) -> K1Result<(TmpSlice<TypeId>, TmpSlice<TypedExprId>)> {
        if original_function_sig.fnlike_type_params.is_empty() {
            return Ok((MSlice::empty(), MSlice::empty()));
        }

        let mut fnlike_type_args: List<TypeId, MemTmp> =
            self.tmp.new_list(original_function_sig.fnlike_type_params.len());
        let mut fnlike_type_arg_values: TmpList<TypedExprId> =
            self.tmp.new_list(original_function_sig.fnlike_type_params.len());
        let mut subst_pairs: TmpList<TypeSubstitutionPair> =
            self.tmp.new_list(original_function_sig.type_params.len());
        for (param, arg) in self.mem.getn(original_function_sig.type_params).iter().zip(type_args) {
            subst_pairs.push(TypeSubstitutionPair { from: *param, to: *arg });
        }

        for function_type_param in self.mem.getn(original_function_sig.fnlike_type_params) {
            let corresponding_arg = self
                .tmp
                .get_nth(args_and_params.args, function_type_param.value_param_index as usize)
                .unwrap();
            let expected = self.substitute_in_type(function_type_param.type_id, &subst_pairs);
            let value = match corresponding_arg {
                MaybeTypedExpr::Typed(typed) => {
                    self.check_and_coerce_expr(expected, typed, ctx.scope_id, false)?
                }
                MaybeTypedExpr::Parsed(parsed) => self.eval_expr_with_coercion(
                    parsed,
                    ctx.with_expected_type(Some(expected)),
                    true,
                )?,
            };
            fnlike_type_arg_values.push(value);
            fnlike_type_args.push(self.exprs.get_type(value));
        }
        if !fnlike_type_args.is_empty() {
            debug!(
                "We're passing fnlike_type_args! {}",
                self.pretty_print_types(fnlike_type_args.as_slice(), ", ")
            );
        }
        Ok((fnlike_type_args.to_slice(), fnlike_type_arg_values.to_slice()))
    }

    /// Record that inference hole `hole_type` must be `to`.
    ///
    /// Setting an already-solved slot overwrites it, as solutions can improve
    fn set_hole_solution(&mut self, hole_type: TypeId, to: TypeId) {
        debug!(
            "set_hole_solution {} := {}",
            self.type_id_to_string(hole_type),
            self.type_id_to_string(to),
        );
        if hole_type == to {
            return;
        }
        let Type::InferenceHole(hole) = self.types.get(hole_type) else {
            unreachable!("set_hole_solution called on a non-hole")
        };
        let index = hole.index as usize;
        let slot = self.ictx().slots[index];

        match slot.solution {
            Some(existing) if existing == to => {}
            Some(existing) => {
                self.set_slot_solution(index, to);

                // If the previous solution is another unsolved hole,
                // set that hole's solution as well. Example:
                // '1 -> '2
                // set_hole_solution('1, int)
                //  -> set_hole_solution('2, int)
                if matches!(self.types.get(existing), Type::InferenceHole(_)) {
                    self.set_hole_solution(existing, to);
                }
            }
            None => self.set_slot_solution(index, to),
        }
    }

    /// Assign `to` as slot `index`'s solution and keep every slot maximally resolved:
    /// the incoming solution is normalized against what's already solved, then the
    /// newly learned fact is propagated into other slots' partial solutions.
    /// Slots that become hole-free are queued on `newly_solved` for constraint application
    fn set_slot_solution(&mut self, index: usize, to: TypeId) {
        // Normalize the incoming solution against everything solved so far, so that
        // solutions stay maximally resolved regardless of learning order
        let to = if self.get_type_variable_counts(to).inference_hole_count > 0 {
            let slot_count = self.ictx().slots.len() as u32;
            let mut known: TmpList<TypeSubstitutionPair> = self.tmp.new_list(slot_count);
            for s in &self.ictx().slots {
                if let Some(sol) = s.solution {
                    known.push(spair! { s.hole_type => sol });
                }
            }
            self.substitute_in_type(to, &known)
        } else {
            to
        };

        let hole_type = {
            let slot = &mut self.ictx_mut().slots[index];
            slot.solution = Some(to);
            slot.hole_type
        };
        if self.get_type_variable_counts(to).inference_hole_count == 0 {
            let slot = &mut self.ictx_mut().slots[index];
            if !slot.fully_solved {
                slot.fully_solved = true;
                self.ictx_mut().newly_solved.push(index as u32);
            }
        }

        // Propagate the new fact into other slots' still-partial solutions
        let pair = [spair! { hole_type => to }];
        for i in 0..self.ictx().slots.len() {
            if i == index {
                continue;
            }
            let s = self.ictx().slots[i];
            let Some(sol) = s.solution else { continue };
            if s.fully_solved {
                continue;
            }
            let new_sol = self.substitute_in_type(sol, &pair);
            if new_sol == sol {
                continue;
            }
            let now_solved = self.get_type_variable_counts(new_sol).inference_hole_count == 0;
            let slot = &mut self.ictx_mut().slots[i];
            slot.solution = Some(new_sol);
            if now_solved {
                slot.fully_solved = true;
                self.ictx_mut().newly_solved.push(i as u32);
            }
        }
    }

    /// Used for fixing up the constraint signatures:
    /// For each param they mention, if its solved, use the solution, otherwise use the
    /// inference hole so we can learn more about it
    fn make_inference_substitution_set(&mut self) -> TmpList<TypeSubstitutionPair> {
        // Innermost frame first: every call to a generic fn shares that fn's param
        // TypeIds, so a call nested in its own argument list overlaps two frames with
        // identical param_types. Substitution takes the first matching pair, and the
        // signatures being fixed up belong to the innermost (current) call; without the
        // rev, an outer frame's solved slot makes the signature concrete and the inner
        // call learns nothing (inference.k1 covers this)
        let slot_count = self.ictx().slots.len() as u32;
        let mut pairs: TmpList<TypeSubstitutionPair> = self.tmp.new_list(slot_count);
        for slot in self.ictx().slots.iter().rev() {
            let solved = if slot.fully_solved { slot.solution } else { None };
            pairs.push(spair! { slot.param_type => solved.unwrap_or(slot.hole_type) });
        }
        pairs
    }

    fn unify_and_find_substitutions(
        &mut self,
        passed_type: TypeId,
        slot_type: TypeId,
    ) -> Result<(), &'static str> {
        // passed_type           slot_type          -> result
        //
        // int                    '0                 -> '0 := int
        // List[int]              List['0]           -> '0 := int
        // Pair[int, string]      Pair['0, '1]        -> '0 := int, '1 := string
        // fn(int) -> int         Fn('0) -> '0        -> '0 := int
        // fn() -> List[string]   Fn() -> List['0]   -> '0 := string
        //
        // Recursive
        //
        // one day: Higher-order types (I dont see why not?)
        // List[int]              F[int]            -> F := List
        debug!(
            "unify_and_find_substitutions.\n  passed {}\n  slot   {}",
            self.type_id_to_string(passed_type).blue(),
            self.type_id_to_string(slot_type).blue()
        );
        let counts = self.type_variable_counts.get(slot_type);
        if counts.inference_hole_count == 0 {
            debug!("no type holes: {}", self.type_id_to_string(slot_type));
            return Ok(());
        }

        if let (Some(passed_info), Some(slot_info)) =
            (self.get_instance_info(passed_type), self.get_instance_info(slot_type))
        {
            if passed_info.generic_parent != slot_info.generic_parent {
                return Err("Unrelated types");
            }
            let passed_args = self.get_type_slice(passed_info.type_args);
            let slot_args = self.get_type_slice(slot_info.type_args);
            for (passed_arg, slot_arg) in passed_args.iter().zip(slot_args) {
                self.unify_and_find_substitutions(*passed_arg, *slot_arg)?;
            }
            return Ok(());
        }

        let passed_type = match self.types.get(passed_type) {
            Type::TypeParameter(tp) if tp.static_constraint.is_some() => {
                tp.static_constraint.unwrap()
            }
            _ => passed_type,
        };

        let slot_type = match self.types.get(slot_type) {
            Type::TypeParameter(tp) if tp.static_constraint.is_some() => {
                tp.static_constraint.unwrap()
            }
            _ => slot_type,
        };

        debug!(
            "  RESOLVED unify_and_find_substitutions.\n  passed {}\n  slot   {}",
            self.type_id_to_string(passed_type).blue(),
            self.type_id_to_string(slot_type).blue()
        );

        match (self.types.get(passed_type), self.types.get(slot_type)) {
            _ if passed_type == slot_type => Ok(()),
            (Type::InferenceHole(_passed_hole), _slot_type) => {
                // Note: We may eventually need an 'occurs' check to prevent recursive
                // substitutions; for now they don't seem to be occurring though, and it'll
                // be obvious if they ever do
                self.set_hole_solution(passed_type, slot_type);
                Ok(())
            }
            (_passed_type, Type::InferenceHole(_slot_hole)) => {
                // Note: We may eventually need an 'occurs' check to prevent recursive
                // substitutions; for now they don't seem to be occurring though, and it'll
                // be obvious if they ever do
                self.set_hole_solution(slot_type, passed_type);
                Ok(())
            }
            (Type::Reference(passed_ref), slot) => {
                // For the purposes of inference, we ignore the difference between
                // write and read pointers, since they'll still fail typecheck in the end
                // but we'd like to infer successfully to get a good message
                match slot.as_reference() {
                    // This performs a single-layer deref.
                    // This improves error messages, and also allows us to infer correctly even when an auto-deref is needed
                    None => self.unify_and_find_substitutions(passed_ref.inner_type, slot_type),

                    // Here in infer/unify, we're really after capturing the programmer's intent as
                    // best as we can, and typechecking/coercion takes care of whether to ultimately
                    // let the code through, so we can be a little generous
                    Some(slot_ref) => self
                        .unify_and_find_substitutions(passed_ref.inner_type, slot_ref.inner_type),
                }
            }
            (Type::FunctionPointer(fp), Type::Reference(slot_reference)) => {
                self.unify_and_find_substitutions(fp.function_type_id, slot_reference.inner_type)
            }
            (passed, Type::Reference(slot_reference)) if passed.as_reference().is_none() => {
                // We expect a reference and provide a non-reference
                // Unify as if the address_of rule is applied, but only if the inner type would match
                // Actually we have to just do it, because it could be a hole or a type variable
                self.unify_and_find_substitutions(passed_type, slot_reference.inner_type)
            }
            (Type::Struct(passed_struct), Type::Struct(struc)) => {
                // Structs must have all same field names in same order

                // One day, we could do better, infer on as many fields match...
                let passed_fields = passed_struct.fields;
                let fields = struc.fields;
                if passed_fields.len() != fields.len() {
                    return Err("field count");
                }
                for (idx, field) in self.mem.getn(fields).iter().enumerate() {
                    let passed_field = self.mem.get_nth(passed_fields, idx);
                    if field.name != passed_field.name {
                        return Err("field names");
                    }
                    self.unify_and_find_substitutions(passed_field.type_id, field.type_id)?;
                }
                Ok(())
            }
            (Type::Sum(passed_enum), Type::Sum(param_enum_type)) => {
                // Enum example
                // type Result<T, E> = enum Ok(T) | Err(E)
                // fn unwrap<T, E>(self: Result<T, E>): T {
                //  (self as Result<T,E>.Ok).payload
                // }
                // unwrap(Result<int, string>.Ok(1))
                // passed_expr: Result<int, string>, argument_type: Result<T, E>
                // passed_expr: enum Ok(int), Err(string), argument_type: enum Ok(T), Err(E)
                // Enum must have same variants with same tags, walk each variant and recurse on its payload
                let passed_variants = passed_enum.variants;
                let variants = param_enum_type.variants;
                if passed_variants.len() != variants.len() {
                    return Err("variant count");
                }
                for (variant, passed_variant) in
                    self.mem.getn(variants).iter().zip(self.mem.getn(passed_variants))
                {
                    if variant.name != passed_variant.name {
                        return Err("variant names");
                    }
                    if let Some(passed_payload) = passed_variant.payload {
                        if let Some(param_payload) = variant.payload {
                            self.unify_and_find_substitutions(passed_payload, param_payload)?;
                        } else {
                            return Err("payloads");
                        }
                    }
                }

                Ok(())
            }
            (Type::Array(passed_array), Type::Array(slot_array))
            | (Type::Vector(passed_array), Type::Vector(slot_array)) => {
                let (passed_array, slot_array) = (*passed_array, *slot_array);
                self.unify_and_find_substitutions(passed_array.size_type, slot_array.size_type)?;
                self.unify_and_find_substitutions(
                    passed_array.element_type,
                    slot_array.element_type,
                )
            }
            (Type::Function(passed_fn), Type::Function(slot_fn)) => {
                if passed_fn.logical_params().len() == slot_fn.logical_params().len() {
                    let passed_fn = *passed_fn;
                    let slot_fn = *slot_fn;
                    for (passed_param, slot_param) in self
                        .mem
                        .getn(passed_fn.logical_params())
                        .iter()
                        .zip(self.mem.getn(slot_fn.logical_params()))
                    {
                        self.unify_and_find_substitutions(
                            passed_param.type_id,
                            slot_param.type_id,
                        )?;
                    }
                    self.unify_and_find_substitutions(passed_fn.return_type, slot_fn.return_type)
                } else {
                    Err("Functions take a different number of arguments")
                }
            }
            (Type::FunctionPointer(fp1), Type::FunctionPointer(fp2)) => {
                self.unify_and_find_substitutions(fp1.function_type_id, fp2.function_type_id)
            }
            (passed, Type::FunctionTypeParameter(slot_function_type_param)) => {
                if let Some(passed_function_type) =
                    self.extract_function_type_from_functionlike(passed)
                {
                    self.unify_and_find_substitutions(
                        passed_function_type,
                        slot_function_type_param.function_type,
                    )
                } else {
                    Err("Expected a function type parameter; passed unrelated")
                }
            }
            (Type::Lambda(passed_lambda_id), Type::LambdaObject(slot_lambda_obj)) => {
                let passed_lambda = self.lambda_types.get(*passed_lambda_id);
                self.unify_and_find_substitutions(
                    passed_lambda.function_type,
                    slot_lambda_obj.function_type,
                )
            }
            (Type::LambdaObject(passed_lambda), Type::LambdaObject(param_lambda)) => self
                .unify_and_find_substitutions(
                    passed_lambda.function_type,
                    param_lambda.function_type,
                ),
            (Type::AbilityObject(passed_ao), Type::AbilityObject(slot_ao)) => {
                if passed_ao.signature.specialized_ability_id
                    != slot_ao.signature.specialized_ability_id
                {
                    return Err("Unrelated dyn ability types");
                }
                let passed_args = self.get_type_slice(passed_ao.signature.impl_arguments);
                let slot_args = self.get_type_slice(slot_ao.signature.impl_arguments);
                for (passed_arg, slot_arg) in passed_args.iter().zip(slot_args) {
                    self.unify_and_find_substitutions(*passed_arg, *slot_arg)?;
                }
                Ok(())
            }
            (Type::StaticValue(passed_value_type), Type::StaticValue(param_value_type)) => self
                .unify_and_find_substitutions(
                    passed_value_type.family_type_id,
                    param_value_type.family_type_id,
                ),
            (Type::StaticValue(passed_static), _non_static) => {
                // We infer 'through' statics, even though they'll fail typecheck without a cast.
                // This improves error messages, as we essentially end up solving the user's intent,
                // then telling them why their intent doesn't compile
                self.unify_and_find_substitutions(passed_static.family_type_id, slot_type)
            }
            (_non_value_passed, Type::StaticValue(value_type_slot))
                if value_type_slot.value_id.is_none() =>
            {
                // We infer 'through' value types, even though they'll fail typecheck without a cast.
                // This improves error messages, as we essentially end up solving the user's intent,
                // then telling them why their intent doesn't compile
                self.unify_and_find_substitutions(passed_type, value_type_slot.family_type_id)
            }
            _ => {
                debug!("  -> Non-Matching");
                // If you see 'Unrelated types', consider coming here and adding a case; its
                // a little rude and sometimes not even true
                Err("Unrelated types")
            }
        }
    }

    pub(super) fn zip_types_to_subst_pairs(
        &mut self,
        from: &[TypeId],
        to: &[TypeId],
    ) -> TmpList<TypeSubstitutionPair> {
        let mut pairs = self.tmp.new_list(from.len().min(to.len()) as u32);
        for (from, to) in from.iter().zip(to) {
            pairs.push(spair! { *from => *to });
        }
        pairs
    }
}
