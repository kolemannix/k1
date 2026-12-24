use super::*;
use crate::typer::trace::{FRAME_FLAG_EXPR_UNIT, FrameId, RESTORE_SECTIONS, TraceFrame, TraceKind};
use fxhash::FxHashMap;

impl TypedProgram {
    pub fn get_span_location(&self, span: Span) -> (&parse::SourceFile, parse::Line) {
        let source = self.ast.sources.source_by_span(span);
        let line = source.get_line_for_span_start(&self.ast.mem, span).unwrap();
        (source, line)
    }

    pub fn get_namespace_chain(&self, namespace_id: NamespaceId) -> SmallVec<[StringId; 8]> {
        let mut chain: SmallVec<[StringId; 8]> = smallvec![];
        let mut ns_id = namespace_id;
        loop {
            let namespace = self.namespaces.get(ns_id);
            chain.push(namespace.name);
            match namespace.parent_id {
                Some(parent_id) => ns_id = parent_id,
                None => break,
            }
        }
        chain.reverse();
        chain
    }

    pub fn write_namespace_path<W: std::fmt::Write + ?Sized>(&self, w: &mut W, namespace_id: NamespaceId) {
        let chain = self.get_namespace_chain(namespace_id);
        for (i, name) in chain[1..].iter().enumerate() {
            if i > 0 {
                w.write_str("/").unwrap();
            }
            w.write_str(self.ident_str(*name)).unwrap();
        }
    }

    pub fn namespace_id_to_string(&self, namespace_id: NamespaceId) -> String {
        let mut s = String::new();
        self.write_namespace_path(&mut s, namespace_id);
        s
    }

    pub fn write_qualified_name(&self, w: &mut impl std::fmt::Write, namespace_id: NamespaceId, name: &str) {
        self.write_namespace_path(w, namespace_id);
        w.write_str("/").unwrap();
        w.write_str(name).unwrap();
    }

    pub fn make_qualified_name(&self, namespace_id: NamespaceId, name: StringId) -> String {
        let mut buf = String::with_capacity(64);
        self.write_qualified_name(&mut buf, namespace_id, self.ident_str(name));
        buf
    }

    pub fn make_function_qualified_name(&self, function_id: FunctionId) -> String {
        let mut owner_id = function_id;
        let namespace_id = loop {
            let owner = self.get_function(owner_id);
            if let TypedFunctionKind::AbilityImpl(ability_id, _) = owner.kind {
                break self.scopes.nearest_parent_namespace(self.abilities.get(ability_id).scope_id);
            }
            if !owner.is_synthesized() {
                break self.get_function_namespace(owner_id);
            }
            let enclosing_id = match self.scopes.get_scope(owner.scope).parent {
                Some(parent) => self.scopes.nearest_parent_function(parent),
                None => None,
            };
            match enclosing_id {
                Some(enclosing_id) => owner_id = enclosing_id,
                None => break self.get_function_namespace(owner_id),
            }
        };
        self.make_qualified_name(namespace_id, self.get_function(function_id).name)
    }

    pub fn make_function_instance_name(&self, function_id: FunctionId) -> String {
        let mut s = self.make_function_qualified_name(function_id);
        self.display_function_type_args(&mut s, function_id).unwrap();
        s
    }

    pub fn display_function_type_args(
        &self,
        w: &mut impl std::fmt::Write,
        function_id: FunctionId,
    ) -> std::fmt::Result {
        let function = self.get_function(function_id);
        let self_type_id = match function.kind {
            TypedFunctionKind::AbilityImpl(_, self_type_id) => Some(self_type_id),
            _ => None,
        };
        let mut type_args = match function.specialization_info {
            Some(info) => self.get_type_slice(info.type_arguments),
            None => &[],
        };
        if self_type_id.is_some() {
            let own_count = match function.parsed_id {
                ParsedId::Function(parsed_function_id) => {
                    self.ast.get_function(parsed_function_id).type_params.len()
                }
                _ => 0,
            };
            type_args = &type_args[type_args.len().saturating_sub(own_count as usize)..];
        }
        let mut separator = "[";
        for type_id in self_type_id.iter().chain(type_args) {
            w.write_str(separator)?;
            separator = ",";
            self.display_type_id(w, *type_id, dump::TypeDisplayMode::Symbol)?;
        }
        if separator == "," {
            w.write_str("]")?;
        }
        Ok(())
    }

    pub fn function_symbol_name(&self, function_id: FunctionId) -> String {
        let function = self.get_function(function_id);
        let mut s = self.make_function_instance_name(function_id);
        if function.specialization_info.is_some()
            || function.is_synthesized()
            || matches!(function.kind, TypedFunctionKind::AbilityImpl(..))
        {
            write!(s, "#{}", function_id.as_u32()).unwrap();
        }
        s
    }

    pub fn global_link_symbol(&self, global: &TypedGlobal) -> String {
        let variable = self.variables.get(global.variable_id);
        match global.linkage.link_symbol(variable.name) {
            Some(symbol) => self.ident_str(symbol).to_string(),
            None => self.make_qualified_name(
                self.scopes.nearest_parent_namespace(variable.owner_scope),
                variable.name,
            ),
        }
    }

    // Errors and logging

    pub fn anyhow_from_message(&self, e: K1Message) -> anyhow::Error {
        anyhow::anyhow!("{}: {}", e.level, self.ident_str(e.message))
    }

    pub fn error_from_anyhow(&self, e: anyhow::Error, span: Span) -> K1Message {
        let string_id = self.ast.idents.intern(format!("{e}"));
        self.make_error(string_id, span)
    }

    pub fn make_error(&self, message: StringId, span: Span) -> K1Message {
        make_message(message, span, MessageLevel::Error)
    }

    pub fn make_warning(&self, message: StringId, span: Span) -> K1Message {
        make_message(message, span, MessageLevel::Warn)
    }

    pub fn make_fail<A>(&self, message: StringId, span: Span) -> K1Result<A> {
        Err(self.make_error(message, span))
    }

    pub fn report(&mut self, e: K1Message) {
        self.report_ext(e, false)
    }

    /// `emitted_sources` is sorted by `file_id` (each emission registers a fresh,
    /// strictly later source file)
    pub(super) fn emitted_source_for_file(&self, file_id: FileId) -> Option<usize> {
        self.emitted_sources.binary_search_by_key(&file_id, |e| e.file_id).ok()
    }

    /// One step back through the emitted-file table covering `span`: the same
    /// position within the chunk's source span, or the whole source span when
    /// the emitted text outran it (escapes, dedent). None when `span` is not
    /// chunk text: a real file, or glue
    fn remap_span_hop(&self, span: Span) -> Option<Span> {
        let file_id = self.ast.sources.file_of(span.global_start);
        let table = &self.emitted_sources[self.emitted_source_for_file(file_id)?];
        let local = self.ast.sources.get(file_id).local_from_global_offset(span.global_start);
        let entries = self.mem.getn(table.entries);
        let candidate = entries.partition_point(|entry| entry.start <= local);
        let &CodeChunkPos { start, end, source: source_span } =
            &entries[candidate.checked_sub(1)?];
        if local >= end {
            return None;
        }
        let offset = local - start;
        let remapped = if offset < source_span.len {
            let len = span.len.min(end - local).min(source_span.len - offset);
            Span { global_start: source_span.global_start + offset, len }
        } else {
            source_span
        };
        Some(remapped)
    }

    pub fn remap_span(&self, mut span: Span) -> Span {
        for _ in 0..16 {
            let Some(remapped) = self.remap_span_hop(span) else { break };
            span = remapped;
        }
        span
    }

    pub fn get_scope_module(&self, scope_id: ScopeId) -> ModuleId {
        let mut ns_id = self.scopes.nearest_parent_namespace(scope_id);
        loop {
            if let Some(module) = self.modules.iter().find(|m| m.namespace_id == ns_id) {
                return module.id;
            }
            match self.namespaces.get(ns_id).parent_id {
                Some(parent_id) => ns_id = parent_id,
                None => self.ice_span(Span::NONE, "namespace outside every module"),
            }
        }
    }

    fn hop_toward_call(&self, span: Span) -> Option<(Span, bool)> {
        let file_id = self.ast.sources.file_of(span.global_start);
        let call_span = self.emitted_sources[self.emitted_source_for_file(file_id)?].call_span;
        match self.remap_span_hop(span) {
            Some(remapped)
                if remapped.global_start >= call_span.global_start
                    && remapped.end() <= call_span.end() =>
            {
                Some((remapped, true))
            }
            _ => Some((call_span, false)),
        }
    }

    pub fn remap_call_arg_span(&self, mut span: Span) -> Span {
        for _ in 0..16 {
            let Some((remapped, true)) = self.hop_toward_call(span) else { break };
            span = remapped;
        }
        span
    }

    pub fn remap_span_to_file(&self, mut span: Span, file_id: FileId) -> Span {
        for _ in 0..16 {
            if self.ast.sources.file_of(span.global_start) == file_id {
                break;
            }
            let Some((remapped, _)) = self.hop_toward_call(span) else { break };
            span = remapped;
        }
        span
    }

    pub fn report_ext(&mut self, e: K1Message, no_print: bool) {
        let e = K1Message { span: self.remap_span(e.span), ..e };
        // Check for duplicates (happens a lot with generic code)
        //
        // This will be kind quadraticy if we ever have a lot of diagnostics, which could
        // happen in happy path if we're doing a lot of hints
        let is_duplicate = self.messages.borrow().iter().any(|m| {
            m.message == e.message
                && m.level == e.level
                && m.error_kind == e.error_kind
                && m.span == e.span
        });
        if is_duplicate {
            return;
        }

        if let Some(table_index) =
            self.emitted_source_for_file(self.ast.sources.file_of(e.span.global_start))
        {
            if e.level == MessageLevel::Error {
                self.emitted_sources[table_index].write_out = true
            }
        };

        let skip_print = no_print
            || (matches!(e.level, MessageLevel::Hint | MessageLevel::Warn)
                && self.error_count() > 0);

        if !skip_print {
            self.trace_clear();
            let use_color = std::io::stderr().is_terminal();
            self.write_error(&mut std::io::stderr(), &e, use_color).unwrap();
        }
        self.messages.borrow_mut().push(e);
    }

    pub fn report_hint(&mut self, span: Span, message: impl AsRef<str>) {
        self.report(K1Message {
            message: self.ast.idents.intern(message),
            span,
            level: MessageLevel::Hint,
            error_kind: ErrorKind::None,
        });
    }

    pub fn report_warn(&mut self, span: Span, message: impl AsRef<str>) {
        self.report(K1Message {
            message: self.ast.idents.intern(message),
            span,
            level: MessageLevel::Warn,
            error_kind: ErrorKind::None,
        });
    }

    pub fn write_error(
        &self,
        w: &mut impl std::io::Write,
        error: &K1Message,
        use_color: bool,
    ) -> std::io::Result<()> {
        write_error(
            w,
            &self.ast,
            self.ident_str(error.message),
            error.level,
            error.span,
            use_color,
        )?;
        let file_id = self.ast.sources.file_of(error.span.global_start);
        if let Some(emitted_index) = self.emitted_source_for_file(file_id) {
            writeln!(w, "note: in code compiled in place of this call:")?;
            self.write_location(w, self.emitted_sources[emitted_index].call_span, use_color);
        }
        Ok(())
    }

    pub fn write_location(&self, w: &mut impl std::io::Write, span: Span, use_color: bool) {
        parse::write_source_location(w, &self.ast, span, MessageLevel::Info, 6, None, use_color)
            .unwrap()
    }

    pub fn write_location_error(&self, w: &mut impl std::io::Write, span: Span, use_color: bool) {
        parse::write_source_location(w, &self.ast, span, MessageLevel::Error, 6, None, use_color)
            .unwrap()
    }

    #[track_caller]
    pub fn ice_span(&self, span: Span, msg: impl AsRef<str>) -> ! {
        let use_color = std::io::stderr().is_terminal();
        self.write_location_error(&mut std::io::stderr(), span, use_color);
        panic!("Internal Compiler Error: {}", msg.as_ref())
    }

    #[track_caller]
    pub fn ice(&self, msg: impl AsRef<str>, error: Option<&K1Message>) -> ! {
        let use_color = std::io::stderr().is_terminal();
        if let Some(error) = error {
            self.write_error(&mut std::io::stderr(), error, use_color).unwrap();
        }
        panic!("Internal Compiler Error at: {}", msg.as_ref())
    }

    /// "file.k1:line" for definitions; None for synthesized spans
    pub fn span_location(&self, span: Span) -> Option<String> {
        if span.is_none() {
            return None;
        }
        let span = self.remap_span(span);
        let source = self.ast.sources.source_by_span(span);
        let (line, _) = source.get_lines_for_span(&self.ast.mem, span)?;
        Some(format!("{}:{}", source.filename_str(&self.ast.idents), line.line_number()))
    }

    pub fn frame_label(&self, frame: &TraceFrame) -> String {
        let key = frame.key;
        let span_label = || {
            self.span_location(Span { global_start: key, len: 0 })
                .unwrap_or_else(|| "?".to_string())
        };
        let mut label = match frame.kind {
            TraceKind::PlanCheck | TraceKind::HostPlan => self.program_name().to_string(),
            TraceKind::HostWave => format!("wave {key}"),
            TraceKind::SnapStore
            | TraceKind::PassNamespaces
            | TraceKind::PassTypes
            | TraceKind::PassDeclarations
            | TraceKind::PassBodies => {
                self.ident_str(self.modules.get(ModuleId::from_u32(key).unwrap()).name).to_string()
            }
            TraceKind::SetupStamp
            | TraceKind::SetupFn
            | TraceKind::ModuleRead
            | TraceKind::ModuleCompile
            | TraceKind::Parse => self.ident_str(StringId::from_u32(key).unwrap()).to_string(),
            TraceKind::TypeInfer
            | TraceKind::StaticExec
            | TraceKind::Metaprogram
            | TraceKind::VmValueFerry => span_label(),
            TraceKind::SnapRestore => format!("{key} modules"),
            TraceKind::SnapRestoreSection => RESTORE_SECTIONS[key as usize].to_string(),
            TraceKind::SnapRoundtrip | TraceKind::Link | TraceKind::Archive => String::new(),
            TraceKind::FunctionTypecheck => {
                let function_id = FunctionId::from_u32(key).unwrap();
                match self.span_location(self.get_function_span(function_id)) {
                    Some(loc) => format!("{} {loc}", self.make_function_instance_name(function_id)),
                    None => self.make_function_instance_name(function_id),
                }
            }
            TraceKind::GlobalEval => {
                let global = self.globals.get(TypedGlobalId::from_u32(key).unwrap());
                self.ident_str(self.variables.get(global.variable_id).name).to_string()
            }
            TraceKind::FunctionSpecialize | TraceKind::MacroCall => {
                self.make_function_instance_name(FunctionId::from_u32(key).unwrap())
            }
            TraceKind::TypeInstantiate => self.type_id_to_string(TypeId::from_u32(key).unwrap()),
            TraceKind::IrLower
            | TraceKind::IrOptimize
            | TraceKind::IrInline
            | TraceKind::IrSimplify
            | TraceKind::IrPromote
            | TraceKind::Bcgen
            | TraceKind::VmRun => ir::unit_name_to_string(self, frame.get_unit_id()),
            TraceKind::CodegenPrepare | TraceKind::ReloadDylib => {
                if key == 0 {
                    "host".to_string()
                } else {
                    let ns = self.namespaces.get(NamespaceId::from_u32(key).unwrap());
                    self.ident_str(ns.name).to_string()
                }
            }
            TraceKind::Codegen => {
                if frame.data_count == 0 {
                    format!("{key} units")
                } else {
                    format!("unit {key}")
                }
            }
            TraceKind::LlvmPasses | TraceKind::LlvmEmit => match frame.parent_frame {
                Some(parent) if self.trace.frames.get(parent).kind == TraceKind::Codegen => {
                    format!("unit {key}")
                }
                _ => "merged".to_string(),
            },
            TraceKind::Thinlto => format!("{key} units"),
        };
        if frame.is_speculative() {
            label.push_str(" [spec]");
        }
        label
    }

    /// Who asked for this work: the frame that queued a drained unit, else the structural parent
    fn requester_of(&self, frame: &TraceFrame) -> Option<&TraceFrame> {
        let parent = self.trace.frames.get(frame.parent_frame?);
        if parent.kind == TraceKind::IrLower
            && let Some(requester) = parent.requester_frame
        {
            return Some(self.trace.frames.get(requester));
        }
        Some(parent)
    }

    /// Kind name and label, e.g. "typecheck main main.k1:3"
    pub fn frame_title(&self, frame: &TraceFrame) -> String {
        let label = self.frame_label(frame);
        if label.is_empty() {
            frame.kind.name().to_string()
        } else {
            format!("{} {label}", frame.kind.name())
        }
    }

    pub fn print_trace_summary(&self, out: &mut impl std::io::Write) -> std::io::Result<()> {
        let trace = &self.trace;
        let ms = |ticks: u64| trace.nanos(ticks) as f64 / 1e6;
        let wall_ns = trace.nanos(trace.wall_ticks());
        let lines: usize = self.ast.sources.iter().map(|s| s.1.line_count(&self.ast.mem)).sum();
        let lines_per_s = if lines > 0 { lines as f64 * 1e9 / wall_ns as f64 } else { 0.0 };
        writeln!(
            out,
            "program {} took {}ms ({:.2} line/s, {} lines)",
            self.ast.name_str(),
            wall_ns / 1_000_000,
            lines_per_s,
            lines
        )?;
        writeln!(out, "\t{} expressions", self.exprs.len())?;
        writeln!(out, "\t{} statements", self.stmts.len())?;
        writeln!(out, "\t{} functions", self.functions.len())?;
        writeln!(out, "\t{} types", self.type_count())?;
        let mut pools: Vec<(&str, usize)> = vec![
            ("typed exprs", self.exprs.exprs.bytes_used()),
            ("typed expr type ids", self.exprs.type_ids.bytes_used()),
            ("typed expr spans", self.exprs.spans.bytes_used()),
            ("typed stmts", self.stmts.bytes_used()),
            ("calls", self.calls.bytes_used()),
            ("functions", self.functions.bytes_used()),
            ("variables", self.variables.bytes_used()),
            ("types", self.types.bytes_used()),
            ("type instance info", self.type_instance_info.bytes_used()),
            ("type defn info", self.type_defn_info.bytes_used()),
            ("type variable counts", self.type_variable_counts.bytes_used()),
            ("phys types", self.phys_types.bytes_used()),
            ("scopes", self.scopes.bytes_used()),
            ("static values", self.static_values.pool.bytes_used()),
            ("trace frames", self.trace.frames.bytes_used()),
            ("parsed exprs", self.ast.exprs.bytes_used()),
            ("parsed stmts", self.ast.stmts.bytes_used()),
            ("parsed type exprs", self.ast.type_exprs.bytes_used()),
            ("parsed patterns", self.ast.patterns.bytes_used()),
            ("parsed functions", self.ast.functions.bytes_used()),
            ("perm arena", self.mem.bytes_used()),
            ("ast arena", self.ast.mem.bytes_used()),
        ];
        pools.sort_by_key(|(_, bytes)| std::cmp::Reverse(*bytes));
        let mut total = 0usize;
        for (name, bytes) in &pools {
            total += bytes;
            writeln!(out, "\t{:>8}kb {}", bytes / crate::KILOBYTE, name)?;
        }
        writeln!(out, "\t{:>8}kb pools total", total / crate::KILOBYTE)?;

        writeln!(out, "\t{} idents", self.ast.idents.len())?;
        writeln!(
            out,
            "\t{} emitted, {} committed, {} live, {} code words",
            self.ir.insts_emitted,
            self.ir.insts_committed,
            self.ir.live_inst_count(),
            self.bc.code.len()
        )?;
        #[cfg(feature = "profile")]
        crate::kmem::print_stranded_counters();
        if self.restored_module_count > 0 {
            let mut names: Vec<&str> = Vec::new();
            for module in self.modules.iter().take(self.restored_module_count as usize) {
                names.push(self.ident_str(module.name));
            }
            writeln!(out, "\trestored {} modules: {}", names.len(), names.join(", "))?;
        }

        let kind_count = TraceKind::COUNT;
        let mut counts = vec![0u64; kind_count];
        let mut exclusive = vec![0u64; kind_count];
        let mut speculative = vec![0u64; kind_count];
        let mut data = vec![0u64; kind_count];
        let mut root_ticks = 0u64;
        let mut codegen_wall = 0u64;
        let mut codegen_cpu = 0u64;
        for frame in trace.frames.iter() {
            let i = frame.kind as usize;
            counts[i] += 1;
            exclusive[i] += frame.exclusive_ticks();
            data[i] += frame.data_count;
            if frame.is_speculative() {
                speculative[i] += frame.exclusive_ticks();
            }
            if frame.parent_frame.is_none() {
                root_ticks += frame.ticks();
            }
            if frame.kind == TraceKind::Codegen {
                if frame.data_count == 0 {
                    codegen_wall += frame.ticks();
                } else {
                    codegen_cpu += frame.ticks();
                }
            }
        }
        writeln!(out, "\t{:<18} {:>8} {:>10} {:>6}", "kind", "count", "excl ms", "speculative %")?;
        let mut kinds = Vec::with_capacity(kind_count);
        for kind in TraceKind::ALL {
            if counts[kind as usize] > 0 {
                kinds.push(kind);
            }
        }
        kinds.sort_by_key(|kind| std::cmp::Reverse(exclusive[*kind as usize]));
        for kind in kinds {
            let i = kind as usize;
            let spec_pct = if exclusive[i] > 0 {
                speculative[i] as f64 * 100.0 / exclusive[i] as f64
            } else {
                0.0
            };
            let mut line = format!(
                "\t{:<18} {:>8} {:>10.2} {:>5.0}%",
                kind.name(),
                counts[i],
                ms(exclusive[i]),
                spec_pct
            );
            if let Some(label) = kind.data_label() {
                line.push_str(&format!("  {} {}", human_count(data[i] as i64), label));
                if kind == TraceKind::VmRun && data[i] > 0 {
                    line.push_str(&format!(
                        " ({:.2}us/instr)",
                        trace.nanos(exclusive[i]) as f64 / 1e3 / data[i] as f64
                    ));
                }
            }
            if kind == TraceKind::Codegen {
                line.push_str(&format!(
                    "  wall {:.2}ms, cpu {:.2}ms",
                    ms(codegen_wall),
                    ms(codegen_cpu)
                ));
            }
            writeln!(out, "{line}")?;
        }
        let untracked_ns = wall_ns.saturating_sub(trace.nanos(root_ticks));
        writeln!(out, "\t{:<18} {:>8} {:>10.2}", "untracked", "", untracked_ns as f64 / 1e6)?;

        let mut by_exclusive: Vec<(u64, FrameId)> = Vec::with_capacity(trace.frames.len());
        for (id, frame) in trace.frames.iter_with_ids() {
            by_exclusive.push((frame.exclusive_ticks(), id));
        }
        by_exclusive.sort_by_key(|(ticks, _)| std::cmp::Reverse(*ticks));
        writeln!(out, "\ttop frames:")?;
        for (ticks, id) in by_exclusive.iter().take(10) {
            let frame = trace.frames.get(*id);
            writeln!(
                out,
                "\t  {:>8.2}ms ({:>6.0}ms incl) {}",
                ms(*ticks),
                ms(frame.ticks()),
                self.frame_title(frame)
            )?;
        }

        let mut by_generic: FxHashMap<u32, (u64, u64)> = FxHashMap::default();
        let mut by_requester: FxHashMap<(TraceKind, u32, u8), (u64, u64)> = FxHashMap::default();
        for frame in trace.frames.iter() {
            match frame.kind {
                TraceKind::FunctionSpecialize => {
                    let entry = by_generic.entry(frame.key).or_insert((0, 0));
                    entry.0 += 1;
                    entry.1 += frame.ticks();
                    if let Some(requester) = self.requester_of(frame) {
                        let unit_flag = requester.flags & FRAME_FLAG_EXPR_UNIT;
                        let entry = by_requester
                            .entry((requester.kind, requester.key, unit_flag))
                            .or_insert((0, 0));
                        entry.0 += 1;
                        entry.1 += frame.ticks();
                    }
                }
                TraceKind::FunctionTypecheck => {
                    let function = self.get_function(FunctionId::from_u32(frame.key).unwrap());
                    if let Some(info) = &function.specialization_info {
                        let entry =
                            by_generic.entry(info.parent_function.as_u32()).or_insert((0, 0));
                        entry.1 += frame.ticks();
                        if let Some(requester) = self.requester_of(frame) {
                            let unit_flag = requester.flags & FRAME_FLAG_EXPR_UNIT;
                            let entry = by_requester
                                .entry((requester.kind, requester.key, unit_flag))
                                .or_insert((0, 0));
                            entry.1 += frame.ticks();
                        }
                    }
                }
                _ => {}
            }
        }
        let mut generics: Vec<(u32, (u64, u64))> = by_generic.into_iter().collect();
        generics.sort_by_key(|(_, (_, ticks))| std::cmp::Reverse(*ticks));
        if !generics.is_empty() {
            writeln!(out, "\ttop generics by specialization + body time:")?;
            for (key, (count, ticks)) in generics.iter().take(10) {
                writeln!(
                    out,
                    "\t  {:>8.2}ms {:>5} instances {}",
                    ms(*ticks),
                    count,
                    self.make_function_instance_name(FunctionId::from_u32(*key).unwrap())
                )?;
            }
        }
        let mut requesters: Vec<((TraceKind, u32, u8), (u64, u64))> =
            by_requester.into_iter().collect();
        requesters.sort_by_key(|(_, (_, ticks))| std::cmp::Reverse(*ticks));
        if !requesters.is_empty() {
            writeln!(out, "\ttop requesters of specializations (declaration + body time):")?;
            for ((kind, key, unit_flag), (count, ticks)) in requesters.iter().take(10) {
                let probe = TraceFrame {
                    clock_start: 0,
                    clock_end: 0,
                    child_ticks: 0,
                    data_count: 0,
                    key: *key,
                    parent_frame: None,
                    requester_frame: None,
                    kind: *kind,
                    flags: *unit_flag,
                };
                writeln!(
                    out,
                    "\t  {:>8.2}ms {:>5} declared by {}",
                    ms(*ticks),
                    count,
                    self.frame_title(&probe)
                )?;
            }
        }

        let total_ops: i64 = trace.opcode_counts.iter().sum();
        if total_ops > 0 {
            let mut counts: Vec<(crate::bc::Opcode, i64)> =
                Vec::with_capacity(trace.opcode_counts.len());
            for (op, n) in crate::bc::Opcode::ALL.into_iter().zip(&trace.opcode_counts) {
                counts.push((op, *n));
            }
            counts.sort_by_key(|(_, n)| std::cmp::Reverse(*n));
            let mut parts = Vec::with_capacity(counts.len());
            let mut other = 0i64;
            for (op, n) in counts {
                let pct = n as f64 * 100.0 / total_ops as f64;
                if pct >= 1.0 {
                    parts.push(format!("{} {:.0}% ({})", op.name(), pct, human_count(n)));
                } else {
                    other += n;
                }
            }
            if other > 0 {
                parts.push(format!(
                    "other {:.0}% ({})",
                    other as f64 * 100.0 / total_ops as f64,
                    human_count(other)
                ));
            }
            writeln!(out, "\t  ops: {}", parts.join(", "))?;
        }
        Ok(())
    }

    /// Folded stacks, one line per frame: `root;...;frame <exclusive nanos>`
    pub fn write_trace_folded(&self, out: &mut impl std::io::Write) -> std::io::Result<()> {
        let trace = &self.trace;
        let mut labels: Vec<String> = Vec::with_capacity(trace.frames.len());
        for frame in trace.frames.iter() {
            labels.push(self.frame_title(frame).replace(';', ","));
        }
        let mut path: Vec<u32> = Vec::with_capacity(32);
        for (id, frame) in trace.frames.iter_with_ids() {
            path.clear();
            path.push(id.as_u32());
            let mut cursor = frame.parent_frame;
            while let Some(parent) = cursor {
                path.push(parent.as_u32());
                cursor = trace.frames.get(parent).parent_frame;
            }
            let mut line = String::new();
            for (i, key) in path.iter().rev().enumerate() {
                if i > 0 {
                    line.push(';');
                }
                line.push_str(&labels[*key as usize - 1]);
            }
            writeln!(out, "{line} {}", trace.nanos(frame.exclusive_ticks()))?;
        }
        Ok(())
    }
}

fn human_count(n: i64) -> String {
    if n >= 1_000_000 {
        format!("{:.1}M", n as f64 / 1e6)
    } else if n >= 10_000 {
        format!("{}k", n / 1000)
    } else {
        n.to_string()
    }
}
