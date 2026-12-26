//! Precompiling a signature's parameter expressions (ADR-0133).
//!
//! A `where` clause, a non-literal default and a shape dimension are evaluated
//! by the binder on every call. They used to reach it as AST and were compiled
//! there each time (`eval_block_value(&[Stmt::Expr(expr.clone())])`). They are
//! compiled here instead, once, when the routine or closure owning the
//! signature is compiled, and stored in the `ParamCode` slot every clone of the
//! parse node shares.
use super::*;
use crate::param_code::ParamCode;

/// Where a signature's chunks are compiled: the declaring package (for
/// `$?PACKAGE`) and the routine-scoped `Pkg::&name` the chunk runs in.
struct ParamChunkScope {
    package: String,
    scope: String,
    /// The names the whole signature binds: the scope `OUTER::` names from one
    /// of its expressions.
    bound: Vec<String>,
}

impl Compiler {
    /// Compile the signature-time expressions of `param_defs` (recursively
    /// through sub-signatures) into their `ParamCode` slots.
    ///
    /// `self` is the compiler of the scope that DECLARES the routine: the
    /// chunks are standalone units rooted there, like the declaration-time
    /// chunks of ADR-0019 C5, so every name they read resolves through the env
    /// the binder prepares (the routine's captures, the parameters bound so
    /// far, `$_`). They are compiled as running inside `routine`, as the
    /// binder runs them: the chunk's package scope is the routine's own
    /// `Pkg::&routine`, the scope the runtime's `compile_block_value` gave
    /// these expressions, so a name the signature binds (`where { @x.elems }`)
    /// is read as the lexical it is instead of being package-qualified.
    pub(super) fn attach_param_chunks(&self, param_defs: &[crate::ast::ParamDef], routine: &str) {
        self.attach_param_chunks_in_package(param_defs, None, routine);
    }

    /// [`Compiler::attach_param_chunks`] for a method, whose signature belongs
    /// to `package` (the class being declared) rather than to this compiler's
    /// own current package.
    pub(super) fn attach_param_chunks_in_package(
        &self,
        param_defs: &[crate::ast::ParamDef],
        package: Option<&str>,
        routine: &str,
    ) {
        self.note_written_param_types(param_defs);
        if !param_defs.iter().any(Self::signature_needs_chunks) {
            return;
        }
        let package = package.map(str::to_string).unwrap_or_else(|| {
            self.enclosing_package
                .clone()
                .unwrap_or_else(|| self.current_package.clone())
        });
        let mut bound = Vec::new();
        Self::collect_signature_bound_names(param_defs, &mut bound);
        let scope = ParamChunkScope {
            scope: format!("{package}::&{routine}"),
            package,
            bound,
        };
        let mut sigilless = Vec::new();
        Self::collect_signature_sigilless(param_defs, &mut sigilless);
        self.attach_param_chunks_with(param_defs, &sigilless, &scope);
    }

    /// Record the type each constraint of `param_defs` names in this scope,
    /// the one that declares the routine: a block that calls the routine may
    /// declare a type of the same spelling (#23111).
    // Cost: O(p * s), p = parameters at every depth, s = scope frames.
    fn note_written_param_types(&self, param_defs: &[crate::ast::ParamDef]) {
        for pd in param_defs {
            if let Some(constraint) = &pd.type_constraint {
                if let Some(registered) = self.written_param_type(constraint) {
                    pd.code.set_written_type(registered);
                } else if constraint.contains('[')
                    && let Some(written) = self.written_type_text(constraint, true)
                {
                    pd.code.set_written_type(&written);
                }
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                self.note_written_param_types(nested);
            }
        }
    }

    /// The registered name of the class or role a plain `constraint`
    /// (`C`, `C:D`) names in this scope, when its declaration was compiled.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_param_type(&self, constraint: &str) -> Option<&str> {
        let (base, _) = crate::value::missing_param::strip_type_smiley(constraint);
        // A role body's types may be per composition, and a type capture
        // binds the spelling itself.
        if self.in_role_body
            || base.contains(['\u{0}', ':', '[', '(', '{', ' '])
            || self.type_capture_locals.contains(base)
            || self.enclosing_type_captures.contains(base)
        {
            return None;
        }
        if let Some(registered) = self.class_body_type(base) {
            return registered;
        }
        self.local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .find_map(|frame| frame.type_in_scope(base))
            .flatten()
    }

    /// The registered name of the type of a package that the bare word `name`
    /// names in this scope (`CompiledCode::package_type_words`), with the
    /// smiley `name` is written with: `C:D` is a type of its own.
    // Cost: O(s), s = scope frames.
    pub(super) fn package_type_word(&self, name: &str) -> Option<String> {
        let registered = self
            .written_param_type(name)
            .filter(|registered| crate::qualified::is_qualified_str(registered))?;
        let (_, smiley) = crate::value::missing_param::strip_type_smiley(name);
        let smiley = smiley.filter(|smiley| *smiley != ":_").unwrap_or_default();
        Some(format!("{registered}{smiley}"))
    }

    /// [`Self::written_param_type`] for a routine's return type
    /// (`CompiledCode::return_written_type`). Ask the compiler of the scope
    /// that declares the routine.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_return_type(&self, return_type: Option<&String>) -> Option<String> {
        let spec = return_type?;
        if spec.contains('[') {
            return self.written_type_text(spec, true);
        }
        self.written_param_type(spec).map(str::to_string)
    }

    /// Declare, in the unit's root scope, the types a declaration composed
    /// on its own at parse time sees around it: spelling and registered name.
    // Cost: O(t), t = `types`.
    pub fn seed_scope_types(&mut self, types: impl IntoIterator<Item = (String, String)>) {
        if let Some(frame) = self.local_scopes.first_mut().map(std::rc::Rc::make_mut) {
            for (spelled, registered) in types {
                frame.note_type_ahead(&spelled, Some(registered));
            }
        }
    }

    fn signature_needs_chunks(pd: &crate::ast::ParamDef) -> bool {
        (!pd.code.has_chunks() && Self::param_has_evaluated_exprs(pd))
            || [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
                .any(|nested| nested.iter().any(Self::signature_needs_chunks))
    }

    /// The compiled expressions of `pd`, a parameter the runtime built
    /// (introspection, `.assuming`), whose declaration no compiler visited.
    /// They are compiled on the first request and kept in the parameter's
    /// cell, so every clone of `pd` reuses them. `self` is a compiler for the
    /// context the binder runs in; its package scope is the routine's own.
    // Cost: O(1) once the cell is filled; O(e) the first time, e = the size of
    // the parameter's expressions.
    pub fn runtime_param_chunks<'p>(
        &self,
        pd: &'p crate::ast::ParamDef,
    ) -> Option<&'p crate::param_code::ParamChunks> {
        if !pd.code.has_chunks() {
            let mut bound = Vec::new();
            Self::collect_signature_bound_names(std::slice::from_ref(pd), &mut bound);
            let scope = ParamChunkScope {
                bound,
                package: self
                    .enclosing_package
                    .clone()
                    .unwrap_or_else(|| self.current_package.clone()),
                scope: self.current_package.clone(),
            };
            let defs = std::slice::from_ref(pd);
            let mut sigilless = Vec::new();
            Self::collect_signature_sigilless(defs, &mut sigilless);
            self.attach_param_chunks_with(defs, &sigilless, &scope);
        }
        pd.code.chunks()
    }

    fn attach_param_chunks_with(
        &self,
        param_defs: &[crate::ast::ParamDef],
        sigilless: &[String],
        package: &ParamChunkScope,
    ) {
        for pd in param_defs {
            if !pd.code.has_chunks() && Self::param_has_evaluated_exprs(pd) {
                let inline_where = pd
                    .where_constraint
                    .as_deref()
                    .and_then(Self::inline_where_predicate_body);
                let default_chunk = pd
                    .default
                    .as_ref()
                    .filter(|d| !Self::is_bound_without_evaluation(d))
                    .map(|d| {
                        self.compile_param_chunk(&[Stmt::Expr(d.clone())], sigilless, package, 1)
                    });
                let default_run = default_chunk
                    .as_ref()
                    .map(|chunk| crate::param_code::DefaultRun::of(chunk, pd))
                    .unwrap_or_default();
                pd.code.fill_chunks(|| crate::param_code::ParamChunks {
                    where_inline_predicate: inline_where.is_some(),
                    where_int_compare: inline_where.as_deref().and_then(|body| {
                        crate::predicate_shape::TopicIntCompare::of_body(body, "_")
                    }),
                    where_chunk: pd.where_constraint.as_deref().map(|w| {
                        let body = inline_where
                            .clone()
                            .unwrap_or_else(|| Self::where_chunk_body(w));
                        self.compile_param_chunk(&body, sigilless, package, 0)
                    }),
                    default_chunk,
                    default_run,
                    shape_chunks: pd
                        .shape_constraints
                        .as_deref()
                        .unwrap_or_default()
                        .iter()
                        .map(|dim| {
                            (!matches!(dim, Expr::Whatever | Expr::HyperWhatever)).then(|| {
                                self.compile_param_chunk(
                                    &[Stmt::Expr(dim.clone())],
                                    sigilless,
                                    package,
                                    0,
                                )
                            })
                        })
                        .collect(),
                });
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                self.attach_param_chunks_with(nested, sigilless, package);
            }
        }
    }

    /// The statements the binder evaluates for a `where` clause: a block's own
    /// statements (its placeholders are bound in the env first), otherwise the
    /// clause as one expression statement — a value the binder smartmatches
    /// against, or a truthy result for a `.method` on the topic.
    pub fn where_chunk_body(where_expr: &Expr) -> Vec<Stmt> {
        match where_expr {
            // The block is called with the value under test, not run in place,
            // so that its write to `$_` finds no container.
            Expr::AnonSub {
                body,
                is_block: true,
                ..
            } if super::body_scans::writes_topic(body) => vec![Stmt::Expr(Expr::CallOn {
                target: Box::new(where_expr.clone()),
                args: vec![Expr::MethodCall {
                    target: Box::new(Expr::Var("_".to_string())),
                    name: crate::sym!("self"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                }],
            })],
            Expr::AnonSub { body, .. } => body.clone(),
            expr => vec![Stmt::Expr(expr.clone())],
        }
    }

    /// The body of a `where` clause that is a one-argument WhateverCode over
    /// the topic (`where * < 100`, `where *.defined`): the statements the
    /// curried closure would run with its sole parameter `$_` bound. The
    /// binder binds `$_` to the value under test before running a `where`, so
    /// running this body answers the predicate directly — the same answer as
    /// building the closure and smartmatching the value against it, minus the
    /// closure creation and call on every check.
    fn inline_where_predicate_body(where_expr: &Expr) -> Option<Vec<Stmt>> {
        let built;
        let lambda = match where_expr {
            Expr::WhateverCurry(curried, ..) => {
                built = crate::whatever_curry::build_closure(curried);
                &built
            }
            other => other,
        };
        match lambda {
            Expr::Lambda {
                param,
                body,
                is_whatever_code: true,
                ..
            } if param == "_" => Some(body.clone()),
            _ => None,
        }
    }

    /// A default the binder binds as-is, never evaluating it
    /// (`Interpreter::eval_param_default`'s immutable-scalar-literal shortcut).
    fn is_bound_without_evaluation(default: &Expr) -> bool {
        crate::opcode::CompiledFunction::constant_default_value(default).is_some()
    }

    fn param_has_evaluated_exprs(pd: &crate::ast::ParamDef) -> bool {
        pd.where_constraint.is_some()
            || pd
                .default
                .as_ref()
                .is_some_and(|d| !Self::is_bound_without_evaluation(d))
            || pd.shape_constraints.as_ref().is_some_and(|s| !s.is_empty())
    }

    /// Every sigilless name the signature binds (`\x`), so a later parameter's
    /// expression reads `x` as that lexical rather than as a bareword call.
    fn collect_signature_sigilless(param_defs: &[crate::ast::ParamDef], out: &mut Vec<String>) {
        for pd in param_defs {
            if pd.sigilless && !pd.name.is_empty() {
                out.push(pd.name.clone());
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                Self::collect_signature_sigilless(nested, out);
            }
        }
    }

    /// The chunk of the signature expression `body`. `call_frames` counts the
    /// call frames Raku runs it in on top of the routine's: one for a default,
    /// so that `callframe(1)` there is the routine itself.
    fn compile_param_chunk(
        &self,
        body: &[Stmt],
        sigilless: &[String],
        package: &ParamChunkScope,
        call_frames: u32,
    ) -> crate::opcode::CompiledDeclExpr {
        let mut chunk_compiler = self.new_decl_chunk_compiler();
        chunk_compiler.callframe_block_depth = call_frames;
        // A `where &ok` reads the enclosing `&ok` as a free variable, which
        // the owning closure then captures (`force_param_chunk_captures`).
        self.inherit_outer_code_var_names(&mut chunk_compiler);
        if super::outer_ref::names_outer_scope(body) {
            self.seed_param_chunk_scopes(&mut chunk_compiler, &package.bound);
        }
        // A bare `h()` reaches a `my &h` visible at the declaration exactly as
        // it would in the routine's body: as the `&h(...)` call (#22041).
        chunk_compiler.param_chunk_visible_amps = self.visible_amp_call_targets();
        // And a routine of the scopes around the declaration as the binding
        // the owner holds (`note_param_chunk_lexsubs`).
        chunk_compiler.enclosing_lexsubs = self.lexsubs_for_methods();
        chunk_compiler.lexical_rules.clone_from(&self.lexical_rules);
        chunk_compiler.enclosing_package = Some(package.package.clone());
        chunk_compiler.set_current_package(package.scope.clone());
        chunk_compiler.is_routine = true;
        chunk_compiler.lexically_in_routine = true;
        // It runs before the routine's code does, so a `return` has nothing to
        // leave.
        chunk_compiler.in_routine_entry_phaser = true;
        chunk_compiler.seed_enclosing_sigilless(sigilless);
        chunk_compiler
            .enclosing_sigilless
            .extend(self.sigilless_locals.iter().cloned());
        chunk_compiler
            .enclosing_sigilless
            .extend(self.enclosing_sigilless.iter().cloned());
        // The expression has no line marker of its own: it runs on the line of
        // the routine's declaration, as in rakudo (#24260).
        chunk_compiler.last_source_line = self.last_source_line;
        if let Some(line) = self.last_source_line {
            chunk_compiler.code.set_emit_line(line);
        }
        let (code, fns) = chunk_compiler.compile(body);
        crate::opcode::CompiledDeclExpr {
            code: std::sync::Arc::new(code),
            fns: std::sync::Arc::new(fns),
            reads_attributes: true,
        }
    }

    /// Put `chunk`, the compiler of a signature expression, in the scopes it is
    /// written in: the one of the parameters, `bound`, and those around `self`.
    // Cost: O(s + b), s = scopes around the declaration, b = `bound`.
    fn seed_param_chunk_scopes(&self, chunk: &mut Compiler, bound: &[String]) {
        chunk.enclosing_scopes = self.full_scope_chain();
        let signature: super::lex_scope::ScopeFrame =
            bound.iter().map(|name| (name.clone(), None)).collect();
        chunk.enclosing_scopes.push(std::rc::Rc::new(signature));
        chunk.enclosing_unit_root = self.unit_root_index();
        chunk.outer_write_names = std::sync::Arc::clone(&self.outer_write_names);
    }

    /// The `&name` bindings a bare `name(...)` call written here reaches
    /// ([`Compiler::amp_binding_state`] answers `Visible`), keyed `&name`.
    // Cost: O(n * (s + r)), n = visible `&` names, as `amp_binding_state`.
    fn visible_amp_call_targets(&self) -> std::collections::HashSet<String> {
        self.visible_code_var_names()
            .into_iter()
            .filter(|key| {
                key.strip_prefix('&')
                    .is_some_and(|name| self.amp_binding_state(name) == super::AmpBinding::Visible)
            })
            .collect()
    }

    /// Mark `child` -- the compiler of the routine that owns `param_defs` --
    /// as naming lexicals by string when an expression of the signature does
    /// (`$x = EVAL q[$t]`): the binder runs it over the routine's captures,
    /// which must hold what the string may name.
    // Cost: O(c), c = chunks in the signature.
    pub(super) fn note_param_chunks_naming_lexicals(
        child: &mut Compiler,
        param_defs: &[crate::ast::ParamDef],
    ) {
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            child.code.static_name_lookup |= chunk.code.static_name_lookup;
        });
    }

    /// The names an `EVAL` in the signature `param_defs` may use
    /// ([`crate::opcode::CompiledCode::eval_reachable_syms`]).
    // Cost: O(c + n), c = chunks in the signature, n = those names.
    pub fn param_chunk_eval_syms(param_defs: &[crate::ast::ParamDef]) -> Vec<Symbol> {
        let mut syms = Vec::new();
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            syms.extend(chunk.code.eval_reachable_syms());
        });
        syms
    }

    /// Make `child` -- the compiler of the routine or closure that owns
    /// `param_defs` -- capture every outer name the signature's precompiled
    /// chunks read (a `where &ok`, a default `= $fallback`). The chunks run in
    /// the env the binder prepares from that closure's captures, so a name
    /// only they read has to be captured like one the body reads; otherwise
    /// a closure that outlives its creating scope (`sub mk { my &ok = ...;
    /// sub ($x where &ok) { } }`) no longer sees it (#18570). Names the
    /// signature binds itself, and the topic, are not outer names.
    // Cost: O(c * f), c = chunks in the signature, f = free names per chunk.
    pub(super) fn force_param_chunk_captures(
        child: &mut Compiler,
        param_defs: &[crate::ast::ParamDef],
    ) {
        let mut bound: Vec<String> = Vec::new();
        Self::collect_signature_bound_names(param_defs, &mut bound);
        let mut reads: Vec<(Symbol, bool)> = Vec::new();
        Self::collect_param_chunk_reads(param_defs, &mut reads);
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            child.absorb_outer_captures(&chunk.code);
        });
        for (sym, writes) in reads {
            let skip = sym.with_str(|name| name == "_" || bound.iter().any(|b| b == name));
            if !skip {
                sym.with_str(|name| child.note_forced_outer_scalar_capture(name, writes));
            }
        }
    }

    /// Make `child`, the compiler of the method or closure that owns
    /// `param_defs`, hold the bindings of the enclosing scopes' routines that
    /// the signature's chunks call.
    // Cost: O(c * r), c = chunks in the signature, r = routines they call.
    pub(super) fn note_param_chunk_lexsubs(
        child: &mut Compiler,
        param_defs: &[crate::ast::ParamDef],
    ) {
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            for name in &chunk.code.lexsub_refs {
                child.note_lexsub_ref(*name);
            }
        });
    }

    // Cost: O(p), p = the parameters, sub-signatures included.
    pub(super) fn collect_signature_bound_names(
        param_defs: &[crate::ast::ParamDef],
        out: &mut Vec<String>,
    ) {
        for pd in param_defs {
            if !pd.name.is_empty() {
                out.push(pd.name.clone());
                out.push(pd.storage_name().into_owned());
                out.push(pd.name.trim_start_matches('$').to_string());
            }
            for nested in pd.sub_signature.iter().chain(&pd.outer_sub_signature) {
                Self::collect_signature_bound_names(nested, out);
            }
        }
    }

    // Cost: O(c * f), as `force_param_chunk_captures`.
    pub(super) fn collect_param_chunk_reads(
        param_defs: &[crate::ast::ParamDef],
        out: &mut Vec<(Symbol, bool)>,
    ) {
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            for sym in &chunk.code.free_var_syms {
                let writes = chunk.code.free_var_writes.contains(sym);
                if !out.iter().any(|(s, _)| s == sym) {
                    out.push((*sym, writes));
                }
            }
        });
    }

    /// Run `f` on each compiled `where`, default and shape expression of
    /// `param_defs`, sub-signatures included.
    // Cost: O(p) calls of `f`, p = the parameters' chunks.
    pub(super) fn visit_param_chunks(
        param_defs: &[crate::ast::ParamDef],
        f: &mut impl FnMut(&crate::opcode::CompiledDeclExpr),
    ) {
        let mut pending: Vec<&crate::ast::ParamDef> = param_defs.iter().rev().collect();
        while let Some(pd) = pending.pop() {
            if let Some(chunks) = pd.code.chunks() {
                chunks
                    .where_chunk
                    .iter()
                    .chain(chunks.default_chunk.iter())
                    .chain(chunks.shape_chunks.iter().flatten())
                    .for_each(&mut *f);
            }
            pending.extend(pd.sub_signature.iter().flatten().rev());
            pending.extend(pd.outer_sub_signature.iter().flatten().rev());
        }
    }
}
