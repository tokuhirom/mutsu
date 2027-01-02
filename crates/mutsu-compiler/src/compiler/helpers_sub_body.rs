use super::*;
use crate::value::LiteralValueExt;

/// What a closure body is compiled as, beyond its parameters.
#[derive(Clone, Copy, Default)]
struct BodyKind<'a> {
    /// A routine body: its `return` stops here.
    is_routine: bool,
    /// The routine is `is rw` / `is raw`: its bare tail compiles to the
    /// container it denotes (ADR-0059 Slice 2).
    rw_tail: bool,
    /// A plain Block body: see `Compiler::rw_tail_block`.
    rw_tail_block: bool,
    /// The declarations a WhateverCode body shares with the surrounding source
    /// block.
    promoted_decls: &'a [String],
    /// The sigilless pointy parameter the body reads as a bare word.
    term_param: Option<&'a str>,
    /// The read-only scalar parameter of a `-> $x { }`, which has no
    /// `ParamDef` to say so.
    readonly_param: Option<&'a str>,
    /// Bind the body's call-only `my sub`s as frame lexicals (ADR-0113), as
    /// `compile_sub_body` does for a `sub`. Set for a method body, which is
    /// compiled once at its declaration and never recompiled from its AST.
    frame_lexicals: bool,
    /// See `Compiler::definite_return_marks_nested`.
    definite_return_marks_nested: bool,
}

impl Compiler {
    /// Borrow the functions compiled so far (routines declared within the body
    /// just compiled, e.g. a `sub` nested inside a method). Used by a one-shot
    /// standalone compile (method-body compilation) that needs to know whether
    /// any were produced before deciding to carry them forward.
    pub fn compiled_functions_ref(&self) -> &CompiledFns {
        &self.compiled_functions
    }

    /// Take ownership of the functions compiled so far, leaving the compiler's
    /// table empty. Used by a one-shot standalone compile (method-body
    /// compilation) that has no `compile()` call to return them through.
    pub fn take_compiled_functions(&mut self) -> CompiledFns {
        std::mem::take(&mut self.compiled_functions)
    }

    /// Import routines compiled by a child compilation unit and keep declaration
    /// plans in that unit pointing at the imported keys. Multi candidates omit
    /// their body fingerprint from the normal lookup key, so two nested units can
    /// legitimately produce the same key for different routines.
    ///
    /// Returns the imported entries under their final (post-remap) keys, so a
    /// caller building the `CompiledFunction` that owns this child unit can
    /// attach them as that routine's own [`CompiledFunction::compiled_fns`]
    /// (ADR-0019 C6e-3c) without re-deriving which keys were renamed.
    pub(super) fn import_compiled_functions(
        &mut self,
        code: &mut CompiledCode,
        compiled_functions: CompiledFns,
    ) -> CompiledFns {
        let mut remap = rustc_hash::FxHashMap::default();
        let mut imported = CompiledFns::default();
        for (key, function) in compiled_functions {
            let imported_key = if self.compiled_functions.contains_key(&key) {
                let base = key.resolve();
                let mut ordinal = 1usize;
                loop {
                    let candidate = Symbol::intern(&format!("{base}#import{ordinal}"));
                    if !self.compiled_functions.contains_key(&candidate) {
                        break candidate;
                    }
                    ordinal += 1;
                }
            } else {
                key
            };
            if imported_key != key {
                remap.insert(key, imported_key);
            }
            self.compiled_functions
                .insert_shared(imported_key, std::sync::Arc::clone(&function));
            imported.insert_shared(imported_key, function);
        }
        if !remap.is_empty() {
            code.remap_sub_decl_compiled_routine_keys(&remap);
        }
        imported
    }

    /// Recursively allocate local variable slots for sub_signature parameters
    /// (array/hash unpacking in function signatures like `sub f([$a, *@b]) { ... }`).
    fn alloc_sub_signature_locals(compiler: &mut Compiler, sub_params: &[crate::ast::ParamDef]) {
        for sp in sub_params {
            if !sp.name.is_empty() {
                compiler.declare_param(&sp.storage_name());
                // A sigilless destructured sub-param (`-> (\i, \j) { i + j }`) IS the
                // bare word within the body, so it must shadow a same-named term
                // constant (e.g. the imaginary unit `i`). Register it like the
                // single-pointy-param path does, so BareWord resolves to GetLocal.
                if sp.sigilless {
                    compiler.sigilless_locals.insert(sp.name.clone());
                }
            }
            if let Some(nested) = &sp.sub_signature {
                Self::alloc_sub_signature_locals(compiler, nested);
            }
        }
    }

    /// Mark every sigilless destructured sub-param (`-> (\i, \j)`) readonly, so a
    /// bare-word read of the name inside the body resolves the binding rather
    /// than a same-named term constant. Recurses into nested sub-signatures.
    fn mark_sigilless_subsig_params(compiler: &mut Compiler, param_defs: &[crate::ast::ParamDef]) {
        fn walk(compiler: &mut Compiler, sub_params: &[crate::ast::ParamDef]) {
            for sp in sub_params {
                if sp.sigilless && !sp.name.is_empty() {
                    compiler.emit_sigilless_readonly(&sp.name);
                }
                if let Some(nested) = &sp.sub_signature {
                    walk(compiler, nested);
                }
            }
        }
        for pd in param_defs {
            if let Some(sub_params) = &pd.sub_signature {
                walk(compiler, sub_params);
            }
        }
    }

    /// The listop invocant colon: `foo($obj:)`, and the no-paren `foo $obj: @a`,
    /// both make the first argument the *invocant*, so the call IS the method
    /// call `$obj.foo(@a)`.
    ///
    /// Every path that compiles a `Stmt::Call` must consult this before treating
    /// the argument list as ordinary positionals. `call_args_to_expr_args` below
    /// cannot express the distinction — it maps `CallArg::Invocant(e)` to a plain
    /// positional — so a tail `Stmt::Call` used to silently drop the colon and
    /// call the sub normally. That is a wrong answer wherever the method does not
    /// exist: `warn "w":` is `X::Method::NotFound` in Rakudo, not a warning
    /// (#8141).
    pub(super) fn invocant_colon_method_call(
        name: crate::symbol::Symbol,
        args: &[crate::ast::CallArg],
    ) -> Option<Expr> {
        let crate::ast::CallArg::Invocant(invocant) = args.first()? else {
            return None;
        };
        let method_args: Vec<Expr> = args[1..]
            .iter()
            .filter_map(|arg| match arg {
                crate::ast::CallArg::Positional(e) => Some(e.clone()),
                _ => None,
            })
            .collect();
        Some(Expr::MethodCall {
            target: Box::new(invocant.clone()),
            name,
            args: method_args,
            modifier: None,
            quoted: false,
            sugar: false,
        })
    }

    /// Convert `Stmt::Call`'s `Vec<CallArg>` to `Vec<Expr>` for expression-level
    /// compilation (needed when a Stmt::Call is the last statement in a sub body
    /// and its return value must be preserved as implicit return).
    ///
    /// Callers must first rule out an invocant colon with
    /// [`Compiler::invocant_colon_method_call`] — this mapping flattens
    /// `CallArg::Invocant` to a positional and would drop it.
    pub(super) fn call_args_to_expr_args(args: &[crate::ast::CallArg]) -> Vec<Expr> {
        args.iter()
            .map(|arg| match arg {
                crate::ast::CallArg::Positional(e) | crate::ast::CallArg::Invocant(e) => e.clone(),
                crate::ast::CallArg::Named {
                    name,
                    value: Some(e),
                    ..
                } => Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(name.clone()))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(e.clone()),
                    form: Default::default(),
                },
                crate::ast::CallArg::Named {
                    name, value: None, ..
                } => Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(name.clone()))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)),
                    form: Default::default(),
                },
                crate::ast::CallArg::Slip(e) => Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    expr: Box::new(e.clone()),
                    word: false,
                },
            })
            .collect()
    }

    /// Thread the `&`-sigiled lexicals visible at this point (own `&` locals —
    /// params like `&x1`, `my &f` — plus everything inherited from enclosing
    /// scopes) down to a child sub/closure compiler. `compute_free_vars` uses
    /// the set to recognise a bare call `x1(...)` as a read of the lexical
    /// `&x1` that the child must capture (see
    /// `CompiledCode::outer_code_var_names`).
    ///
    /// Filtered against `self.local_scopes` (the live scope-frame stack), NOT
    /// `self.local_map` directly: `local_map` is monotonic and deliberately
    /// keeps a name mapped to its slot after the scope that declared it has
    /// closed (`pop_local_scope`'s doc comment — needed so a POPPED SIBLING
    /// block's slot can be reused by a same-named later declaration). Using
    /// `local_map` here treated that leftover mapping as "still in scope",
    /// so a closure compiled in a sibling block that reused an earlier
    /// sibling's `&`-name (`{ my &g = -> { f() }; my &f = ... }` followed by
    /// another `{ my &g = -> { f() }; my &f = ... }`) wrongly inherited the
    /// FIRST block's now-dead `&f` slot as an "outer code var", instead of
    /// falling back to the dynamic-name-lookup path the first (genuinely
    /// forward-referencing) block itself correctly used — see
    /// `todo/tickets/sibling-block-code-var-name-leak.md` (now `news/2026-08/`).
    pub(super) fn inherit_outer_code_var_names(&self, child: &mut Compiler) {
        child.code.outer_code_var_names = self.visible_code_var_names();
        child.lexical_scope_known = self.lexical_scope_known;
    }

    /// The `&`-sigiled lexicals visible at this point, as
    /// [`Self::inherit_outer_code_var_names`] hands them down.
    // Cost: O(n + c * (s + r)), n = names of the open scopes and the inherited
    // set, c = the code variables among them, s = scope frames, r = routines.
    pub(super) fn visible_code_var_names(&self) -> std::collections::HashSet<String> {
        self.local_scopes
            .iter()
            .flat_map(|frame| frame.keys())
            .filter(|k| k.starts_with('&'))
            // A binding the BEGIN prologue declared but whose run-time half has
            // not compiled yet is a forward reference for this closure (#16351).
            .filter(|k| !(self.prologue_ended && self.static_half_amp.contains(*k)))
            .cloned()
            // A role method's closure outlives the frame that bound the role's
            // `&` parameters, so it has to capture them like any outer `&name`.
            .chain(
                self.role_type_param_names
                    .iter()
                    .filter(|n| n.starts_with('&'))
                    .cloned(),
            )
            .chain(self.code.outer_code_var_names.iter().cloned())
            // The `&` parameters of a callback body compiled on its own
            // (`.map(-> &f { -> { f() } })`), which are bound in the env.
            .chain(
                self.prebound_amp_params
                    .iter()
                    .filter(|name| name.starts_with('&'))
                    .cloned(),
            )
            // A routine of a nearer scope is what the name means.
            .filter(|key| {
                let name = key.trim_start_matches('&');
                self.amp_binding_state(name) != super::AmpBinding::ShadowedByRoutine
            })
            .collect()
    }

    /// Compile a SubDecl body to a CompiledFunction and store it.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_sub_body(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        return_type: Option<&String>,
        body: &[Stmt],
        multi: bool,
        state_group: Option<&str>,
        is_rw: bool,
        is_raw: bool,
        is_cached: bool,
        is_hidden_from_backtrace: bool,
    ) -> Option<crate::symbol::Symbol> {
        self.compile_sub_body_with_deprecation(
            name,
            params,
            param_defs,
            return_type,
            body,
            multi,
            state_group,
            is_rw,
            is_raw,
            is_cached,
            is_hidden_from_backtrace,
            None,
        )
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_sub_body_with_deprecation(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        return_type: Option<&String>,
        body: &[Stmt],
        multi: bool,
        state_group: Option<&str>,
        is_rw: bool,
        is_raw: bool,
        is_cached: bool,
        is_hidden_from_backtrace: bool,
        deprecated_info: Option<(String, String, String, String)>,
    ) -> Option<crate::symbol::Symbol> {
        let outer_args = std::mem::take(&mut self.next_body_outer_args);
        let escapes_block = std::mem::take(&mut self.next_body_escapes_block);
        let candidate = match state_group {
            Some(group) => crate::ast::stable_hash::stable_hash(group),
            None => signature_identity(param_defs),
        };
        // A parameter type naming a `constant T = Type` alias is its target
        // (#13728); the compiled function's own signature carries it too, so
        // the binder and the call-site checks judge the target (#21605).
        let resolved_param_defs = self.param_defs_with_type_aliases_resolved(param_defs);
        let param_defs: &[crate::ast::ParamDef] =
            resolved_param_defs.as_deref().unwrap_or(param_defs);
        let holds_none = std::mem::replace(&mut self.signature_holds_none, !escapes_block);
        self.attach_param_chunks(param_defs, name);
        self.signature_holds_none = holds_none;
        // Only a spec the parser can classify sinks the body here; an
        // undecidable one keeps the value for the runtime to decide (#11706).
        let sink_last_expr = return_type
            .and_then(|s| Self::is_definite_return_spec(s))
            .unwrap_or(false);
        let mut sub_compiler = Compiler::new();
        sub_compiler.enter_when_block(body, true);
        self.nest_static_info(&mut sub_compiler, name);
        // A routine nested in a fatal scope fatalizes its call results too,
        // and so does one whose own body holds `use fatal` anywhere.
        sub_compiler.fatalize_calls = self.fatalize_active();
        sub_compiler.enter_fatal_scope(body);
        self.inherit_fold_ctx(&mut sub_compiler);
        self.inherit_outer_code_var_names(&mut sub_compiler);
        sub_compiler.holds_block_routines = escapes_block;
        if escapes_block {
            self.inherit_block_lexsubs(&mut sub_compiler);
        } else {
            self.inherit_lexical_rules(&mut sub_compiler);
        }
        sub_compiler.is_routine = true;
        self.inherit_enclosing_scopes(&mut sub_compiler);
        Self::note_param_chunks_naming_lexicals(&mut sub_compiler, param_defs);
        sub_compiler.narrow_rebound_scalars(body);
        self.inherit_deferred_unit_sets(&mut sub_compiler);
        sub_compiler.user_listop_shadows = self.user_listop_shadows.clone();
        // Known before the body compiles: a routine nested in another one
        // keeps the run-time lookup of its outer `my` types
        // (`enclosing_declared_type_at_site`, #22076).
        sub_compiler.code.declared_in_routine = self.is_routine || self.lexically_in_routine;
        sub_compiler.is_routine = true;
        sub_compiler.lexically_in_routine = true;
        sub_compiler.in_role_code = self.in_role_code;
        sub_compiler.routine_top_stmt = true;
        sub_compiler.definite_return_marks_nested = Self::definite_return_marks_nested(return_type);
        // ADR-0059 Slice 2: the bare tail of an `is rw`/`is raw` routine is
        // compiled as the container it denotes (see `rw_tail`).
        sub_compiler.rw_tail = is_rw || is_raw;
        if !(is_rw || is_raw) {
            sub_compiler.readonly_return_params =
                super::readonly_return_params::readonly_return_param_names(
                    params, param_defs, body,
                );
            sub_compiler.readonly_return_param_types =
                super::readonly_return_params::readonly_return_param_user_types(
                    &sub_compiler.readonly_return_params,
                    param_defs,
                );
        }
        // A method body carries the synthetic `?CLASS` parameter injected by the
        // MethodDecl lowering. Methods always provide an implicit `*%_` / `*@_`
        // slurpy, so `%_` / `@_` are valid lexicals anywhere in the body.
        // Its `%_` is a variable around a sub that reads it only from nested
        // blocks (`RoutineSpans::outer_args`).
        sub_compiler.outer_named_args = outer_args.hash;
        sub_compiler.lexically_in_method = params.iter().any(|p| p == "?CLASS");
        sub_compiler.is_method_body = sub_compiler.lexically_in_method;
        // Propagate last_source_line so the sub body knows which line
        // the sub was defined at (for backtraces).
        sub_compiler.last_source_line = self.last_source_line;
        // Propagate distribution context so $?DISTRIBUTION works inside subs
        sub_compiler.current_distribution = self.current_distribution.clone();
        sub_compiler.static_class = self.static_class.clone();
        sub_compiler.static_class_hidden = self.static_class_hidden;
        let arity = param_defs
            .iter()
            .filter(|p| !p.named && (!p.slurpy || p.name == "_capture"))
            .count();
        let state_scope = if multi {
            if let Some(group) = state_group {
                format!("{}::&{}/shared:{}", self.current_package, name, group)
            } else {
                // The whole signature: candidates may differ only in a
                // literal, a `where`, a smiley or a named parameter (#23940).
                format!(
                    "{}::&{}/{}:{candidate:x}",
                    self.current_package, name, arity
                )
            }
        } else {
            format!("{}::&{}/{}", self.current_package, name, arity)
        };
        // Preserve the enclosing package for $?PACKAGE resolution.
        // The state_scope assigned to current_package below is a mangled name
        // (e.g. `Test2::&pkg/0`) used to scope state variables; it is not the
        // package the sub was declared in. `$?PACKAGE` must resolve to the
        // declaring package, so capture that here before overwriting.
        self.hand_rules_to(&mut sub_compiler, body);
        sub_compiler.enclosing_package = Some(
            self.enclosing_package
                .clone()
                .unwrap_or_else(|| self.current_package.clone()),
        );
        let declaration = multi.then(|| single_clone_id(&state_scope, body));
        sub_compiler.set_current_package(state_scope);
        sub_compiler.seed_native_rw_params(param_defs);
        sub_compiler.seed_native_int_param_types(param_defs);
        sub_compiler.seed_param_decl_types(param_defs);
        // Pre-allocate locals for parameters
        for param in Self::non_term_param_names(params, param_defs) {
            sub_compiler.declare_param(param);
        }
        // Also allocate from param_defs in case param names differ
        for pd in param_defs {
            if !pd.name.is_empty() {
                sub_compiler.declare_param(&pd.storage_name());
                sub_compiler.note_readonly_code_param(pd);
                sub_compiler.note_param_declaration(pd);
                // Track sigilless parameters so BareWord resolution uses
                // GetLocal for them but not for `$`-sigiled params.
                if pd.sigilless {
                    sub_compiler.sigilless_locals.insert(pd.name.clone());
                } else if pd.binds_directly_to_argument() {
                    sub_compiler.direct_bound_params.insert(pd.name.clone());
                }
            }
            if let Some(cap) = &pd.type_capture {
                sub_compiler.type_capture_locals.insert(cap.clone());
            }
            // Also allocate locals for sub_signature parameters (array unpacking)
            // so that they get proper local slots and don't leak between recursive calls.
            if let Some(sub_params) = &pd.sub_signature {
                Self::alloc_sub_signature_locals(&mut sub_compiler, sub_params);
            }
            // Also allocate locals for outer_sub_signature parameters
            if let Some(outer_params) = &pd.outer_sub_signature {
                Self::alloc_sub_signature_locals(&mut sub_compiler, outer_params);
            }
        }
        // A routine without a signature takes `*@_` / `*%_` when it reads them
        // (`compiled_routine_metadata`). The blocks after its first read see
        // its variable, as in an anonymous routine.
        if params.is_empty() && param_defs.is_empty() {
            let (positional, named) = crate::ast::implicit_args::auto_signature_uses(body);
            if positional && !outer_args.array {
                sub_compiler.declare_param("@_");
                sub_compiler.implicit_underscore = true;
            }
            if named && !outer_args.hash {
                sub_compiler.declare_param("%_");
                sub_compiler.implicit_named_underscore = true;
            }
        }
        // A method may have an ordinary parameter spelled `$self` in addition
        // to its implicit invocant. The source parser keeps the signature name
        // sigil-less for introspection, while expression parsing preserves the
        // `$self` spelling as `LEX_SELF`; give that lexical its own slot.
        if Self::signature_declares_self(params, param_defs) {
            sub_compiler.declare_param(crate::env::LEX_SELF);
        }
        // Bake the positional-param → slot map now, while `local_map` still holds
        // exactly the parameter slots (before the body can shadow them). §1.5.
        sub_compiler.note_decont_scalar_params(param_defs);
        sub_compiler.record_param_local_slots(params, param_defs);
        let import_scope_idx = sub_compiler.emit_import_scope_region(body);
        let succeed_taker = sub_compiler.emit_succeed_taker_of_body(body);
        // The body's own `use`s bind lexically in it (ADR-8751).
        sub_compiler.enter_lexical_use_block(body);
        // Hoist sub declarations within the sub body
        sub_compiler.mark_lexical_body(body);
        sub_compiler.hoist_sub_decls(body, true);
        sub_compiler.note_registered_lexsubs(body);
        // ...and the body's typed `my` declarations, which are in effect for the
        // whole routine body, not just from their textual position (see
        // `hoist_typed_var_decls`).
        sub_compiler.hoist_typed_var_decls(body);
        // Seed the body chunk's ip -> line table with the sub's definition line so
        // its prologue ops (before the body's first statement marker) already
        // carry a line.
        if let Some(line) = sub_compiler.last_source_line {
            sub_compiler.code.set_emit_line(line);
        }
        sub_compiler.emit_first_phasers(body, true);
        // If sub body contains CATCH/CONTROL, wrap in implicit try. compile_try
        // leaves the body's final-expression value on the stack; for a normal
        // value-producing sub that value is the implicit return, so keep it.
        // Only discard it when the return spec fixes the value (sink_last_expr).
        if Self::has_catch_or_control(body) {
            // The try region's scope is the routine body itself: a `CALLERS::`
            // read in it is the routine's, not an immediate block's.
            sub_compiler.routine_body_extra_scopes = 1;
            sub_compiler.next_phaser_scope_is_routine = Self::has_block_enter_leave_phasers(body);
            sub_compiler.compile_implicit_try(body);
            if sink_last_expr {
                sub_compiler.code.emit(OpCode::Pop);
                let nil_idx = sub_compiler.code.add_constant(Value::NIL);
                sub_compiler.code.emit(OpCode::LoadConst(nil_idx));
            }
        } else if Self::has_block_enter_leave_phasers(body) {
            let idx = sub_compiler.code.emit(OpCode::BlockScope {
                pre_end: 0,
                enter_end: 0,
                body_end: 0,
                keep_start: 0,
                undo_start: 0,
                post_start: 0,
                end: 0,
                is_bare_block: false,
                decont_result: !(is_rw || is_raw || crate::opcode::body_uses_return_rw(body)),
                routine_body: true,
                asks_result: Self::has_keep_or_undo(body),
            });
            // PRE phasers (forward order, before ENTER)
            sub_compiler.in_routine_entry_phaser = true;
            Self::compile_pre_phasers(&mut sub_compiler, body);
            sub_compiler.code.patch_block_pre_end(idx);
            let mut body_main: Vec<Stmt> = Vec::new();
            // Collect all ENTER phaser bodies for potential value production
            let mut enter_bodies: Vec<(Vec<Stmt>, bool, u32)> = Vec::new();
            // The routine's plain declarations exist before its ENTER phasers
            // run, so a phaser may assign them (`is_enter_hoistable_decl`).
            let routine_has_enter = body.iter().any(|s| {
                matches!(
                    s,
                    Stmt::Phaser {
                        kind: PhaserKind::Enter,
                        ..
                    }
                )
            });
            if routine_has_enter {
                sub_compiler.emit_enter_type_shells(body);
            }
            for stmt in body.iter() {
                if routine_has_enter && Compiler::is_enter_hoistable_decl(stmt) {
                    sub_compiler.compile_stmt(stmt);
                    continue;
                }
                match stmt {
                    Stmt::Phaser {
                        kind: PhaserKind::Enter,
                        body: enter_body,
                        bare,
                        spans,
                        ..
                    } => {
                        let at = Self::phaser_block_start(spans.as_deref());
                        enter_bodies.push((enter_body.clone(), *bare, at));
                    }
                    Stmt::Phaser {
                        kind:
                            PhaserKind::Leave
                            | PhaserKind::Keep
                            | PhaserKind::Undo
                            | PhaserKind::Pre
                            | PhaserKind::Post,
                        ..
                    } => {}
                    _ => body_main.push(stmt.clone()),
                }
            }
            // When the textually-last statement of the routine body is an ENTER
            // phaser (value-producing context), its entry-time value becomes the
            // routine's implicit return value (Raku semantics). The value must be
            // captured in the ENTER section and re-materialized at the end of the
            // body section: the ENTER section runs before `stack_base` is recorded
            // in `exec_block_scope_op`, so a value left directly on the stack there
            // would not be detected as the block result. Use the ENTER-result stack
            // (PushEnterResult / LoadEnterResult) to bridge the two sections.
            let last_is_enter = matches!(
                crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers),
                Some(Stmt::Phaser {
                    kind: PhaserKind::Enter,
                    ..
                })
            ) && !sink_last_expr;
            for (i, (enter_body, bare, at)) in enter_bodies.iter().enumerate() {
                let is_last_enter = i == enter_bodies.len() - 1;
                let enter_body = &sub_compiler.mark_phaser_state(enter_body, *bare, false, *at);
                if is_last_enter && last_is_enter {
                    sub_compiler.compile_phaser_body_value(enter_body, *bare);
                    sub_compiler.code.emit(OpCode::PushEnterResult);
                } else {
                    sub_compiler.compile_sunk_phaser_body(enter_body, *bare);
                }
            }
            sub_compiler.code.patch_block_enter_end(idx);
            sub_compiler.in_routine_entry_phaser = false;
            if last_is_enter {
                // The trailing ENTER provides the return value; the (earlier)
                // non-phaser body statements run in sink context.
                for stmt in &body_main {
                    sub_compiler.compile_stmt(stmt);
                }
                sub_compiler.code.emit(OpCode::LoadEnterResult);
            } else {
                Self::compile_routine_body_stmts(&mut sub_compiler, &body_main, sink_last_expr);
            }
            sub_compiler.code.patch_block_body_end(idx);
            sub_compiler.code.patch_block_keep_start(idx);
            sub_compiler.compile_exit_phasers(body, PhaserKind::Keep);
            sub_compiler.code.patch_block_undo_start(idx);
            sub_compiler.compile_exit_phasers(body, PhaserKind::Undo);
            // POST phasers (reverse order, after LEAVE)
            sub_compiler.code.patch_block_post_start(idx);
            Self::compile_post_phasers(&mut sub_compiler, body);
            sub_compiler.code.patch_loop_end(idx);
        } else if sink_last_expr {
            Self::compile_routine_body_stmts(&mut sub_compiler, body, true);
        } else {
            Self::compile_routine_body_stmts(&mut sub_compiler, body, false);
        }
        sub_compiler.close_succeed_taker(succeed_taker);
        if let Some(idx) = import_scope_idx {
            sub_compiler.code.patch_import_scope_end(idx);
        }

        let fingerprint = crate::ast::function_body_fingerprint(params, param_defs, body);
        // The package component of this sub's `compiled_fns` key must match
        // what the interpreter's `current_package()` actually is when the
        // corresponding `RegisterDecl`/call executes at runtime — i.e. the
        // REAL enclosing package, not `self.current_package` (which, while
        // compiling a sub declared directly inside a closure/block body, is
        // the synthetic `Pkg::&<closure>/N` state-scope pseudo-package the
        // closure's OWN body compile is running under). A block/closure never
        // pushes that synthetic name as the runtime current package (see
        // `runtime_current_package`'s doc comment), so a key built from it
        // could never be reconstructed by a runtime lookup that starts from
        // the real package (`Interpreter::bare_name_packages`,
        // `find_compiled_function`) — every call to such a sub fell through
        // the slow resolution ladder instead of the cached compiled-function
        // fast path
        // (`news/2026-08/nested-sub-in-block-otf-recompile-fixed.md`).
        // Owned (not borrowed): `self.import_compiled_functions` below needs
        // `&mut self`, which would otherwise conflict with a borrow of
        // `self.current_package`/`self.enclosing_package` still alive at
        // `package: key_package` further down.
        let key_package = self.runtime_current_package().to_string();
        // Include arity and fingerprint in key to avoid collisions between
        // same-named subs with different bodies in different scopes.
        let fingerprinted_key = format!("{}::{}/{}#{:x}", key_package, name, arity, fingerprint);
        let key = if multi {
            let type_sig: Vec<String> = param_defs
                .iter()
                .filter(|pd| !pd.named && (!pd.slurpy || pd.name == "_capture"))
                .map(|pd| pd.type_constraint.clone().unwrap_or_default())
                .collect();
            let by_signature = format!(
                "{}::{}{}",
                key_package,
                name,
                if !type_sig.is_empty() {
                    format!("/{}:{}", arity, type_sig.join(","))
                } else {
                    format!("/{}", arity)
                }
            );
            // A multi candidate is keyed by its positional signature, which does
            // not separate candidates that differ only in their *named*
            // parameters (`multi f(:x($))` and `multi f(:y($))` are both
            // `Pkg::f/0`). The second body would silently replace the first, and
            // registration — which hands each candidate the routine its plan
            // names — would then install one candidate's bytecode under the
            // other. Fall back to the fingerprinted key, which the dispatch-side
            // probe in `vm_call_resolve` already tries next.
            match crate::symbol::Symbol::lookup(&by_signature)
                .and_then(|sym| self.compiled_functions.get(&sym))
            {
                Some(taken) if taken.fingerprint != fingerprint => fingerprinted_key,
                _ => by_signature,
            }
        } else {
            fingerprinted_key
        };

        // Named subs are always routines — mark the compiled code so
        // call_compiled_closure catches CX::Return at the right boundary.
        sub_compiler.code.is_routine = true;
        sub_compiler.code.mark_once_sites(|| candidate);
        sub_compiler.code.single_clone = declaration.unwrap_or(0);
        // The routine's declaration line, i.e. the line the `sub`/`method`
        // keyword sits on: this is the ENCLOSING compiler's `last_source_line`
        // (the last `Stmt::SetLine` seen before the declaration statement), not
        // `sub_compiler`'s, which has since advanced through the body. It is the
        // same line `set_emit_line` seeded the prologue with above, kept here as
        // declaration metadata so `Code.line` can report it without a second
        // channel (the closure paths already read `CompiledCode::source_line`).
        sub_compiler.code.source_line = self.last_source_line;
        sub_compiler.code.declared_in_routine = self.is_routine || self.lexically_in_routine;
        sub_compiler.code.declared_in_role = self.in_role_code;
        // ADR-12529 phase 3: declared outside every routine and closure body,
        // so the program scope is this routine's lexical outer. A role body is
        // a scope between the two, as for a role method (#19980).
        sub_compiler.code.outer_is_unit = !(self.is_routine
            || self.lexically_in_routine
            || self.in_closure_body
            || self.in_role_body);
        // A value-position block (`do { my sub h {...} }`) opens a nested
        // declaration scope without setting `lexically_in_block` (#22076). The
        // scope of an `EVAL`'s unit ends like a block's.
        sub_compiler.code.declared_in_block = self.lexically_in_block
            || self.in_closure_body
            || self.decl_scope_depth > 0
            || self.in_eval_unit;
        // The import regions of the blocks the declaration sits in: the frame
        // does not hide what those blocks imported
        // (`hide_unit_names_from_frame`).
        sub_compiler.code.enclosing_import_regions =
            self.import_region_chain.iter().rev().copied().collect();
        sub_compiler.code.succeed_passes_through = !Self::body_has_toplevel_when(body);
        // ADR-0113: bind the body's call-only `my sub`s as frame lexicals.
        // Before `compute_needs_env_sync`, which finalizes the chunk.
        sub_compiler.resolve_frame_lexical_routines(body);
        sub_compiler.resolve_closures_naming_inner_routines();
        if escapes_block {
            Self::note_param_chunk_lexsubs(&mut sub_compiler, param_defs);
            sub_compiler.code.inherit_child_lexsub_refs();
        }
        self.note_lexsub_origins(&mut sub_compiler.code);
        sub_compiler.bake_static_views_closing(0);
        sub_compiler.note_routines_naming_lexicals();
        sub_compiler.code.compute_needs_env_sync();
        sub_compiler.record_routine_scoped_free();
        sub_compiler.code.constants_over_terms = sub_compiler.constants_over_terms();
        // ADR-19656: the body is a scope of this one. A forward call its own
        // routines could not settle continues the lexical lookup here.
        self.trir_forward_hand_up(&mut sub_compiler);
        // See the twin call in `compile_closure_body_of_kind`: a
        // parameter default / `where` constraint reads its outer lexicals from
        // the `ParamDef` AST at call time, invisibly to the op scan. A named
        // sub has no runtime closure-creation op, so this set is what
        // `RegisterSub` snapshots into the sub's captured env.
        self.fold_decl_time_param_captures(&mut sub_compiler.code, param_defs);
        // Again: a default's variable is a free one of the sub too.
        sub_compiler.note_nearer_free();
        // A shadowed `$OUTER::x` in the body reaches a binding of this frame
        // through a cell published right before the sub is registered (#10827).
        self.absorb_outer_captures(&sub_compiler.code);
        let own_compiled_fns = self.import_compiled_functions(
            &mut sub_compiler.code,
            std::mem::take(&mut sub_compiler.compiled_functions),
        );
        sub_compiler.code.package = Some(sub_compiler.compile_time_package_sym());
        let whatever_sites = std::mem::take(&mut sub_compiler.whatever_closure_sites);
        let return_spec_capture_free =
            return_type.is_some_and(|spec| sub_compiler.return_spec_capture_free(spec));
        let return_spec_env_free = return_spec_capture_free
            && return_type.is_some_and(|spec| sub_compiler.return_spec_env_free(spec));
        // ADR-22584 §2.1: the same question for each typed parameter, as a
        // method body asks it (`helpers_method_body.rs`), so the light path
        // may read a user-typed parameter's resolution from the routine's
        // cache.
        sub_compiler.code.param_types_capture_free =
            sub_compiler.param_types_capture_free(param_defs);
        sub_compiler.code.return_written_type = self.written_return_type(return_type);
        // A `--> T` naming a `constant T = Type` alias is its target, settled
        // here as rakudo settles it at compile time (#21605); a core type's
        // spelling that a lexical class shadows names that class (#22349).
        let resolved_return_type = return_type.map(|spec| {
            self.signature_type_resolved(spec)
                .unwrap_or_else(|| spec.clone())
        });
        let mut cf = CompiledFunction {
            code: std::sync::Arc::new(std::mem::take(&mut sub_compiler.code)),
            frame_needs_memo: Default::default(),
            positional_prologue_memo: Default::default(),
            source_file: None,
            params: params.to_vec().into(),
            param_defs: param_defs.to_vec().into(),
            return_type: resolved_return_type.clone(),
            return_spec_capture_free,
            return_spec_cache: Default::default(),
            fingerprint,
            // A routine without parameters that takes no implicit `*@_` / `*%_`
            // has the signature `()` and rejects any argument.
            empty_sig: params.is_empty()
                && param_defs.is_empty()
                && !Self::takes_implicit_slurpy(body, outer_args),
            is_rw,
            is_raw,
            is_hidden_from_backtrace,
            // ADR-0067's third rw-capability fact, computed here because a
            // compiled routine keeps no body AST to re-derive it from.
            uses_return_rw: crate::opcode::body_uses_return_rw(body),
            keeps_returned_proxy: super::compile_inputs::current_language_version_starts_with(
                "6.c",
            ),
            has_rw_positional_param: false,
            has_raw_positional_param: false,
            has_copy_positional_param: false,
            aggregate_positional_params: 0,
            is_cached,
            param_local_slots: None,
            params_fill_frame: false,
            has_inner_subs: false,
            inner_subs_are_closures: false,
            declares_inner_routines: false,
            captured_fatal_mode: self.fatal_pragma_active,
            named_call_plan: None,
            deprecated_info,
            trir: None,
            multi_trir: None,
            declared_locals: None,
            param_name_syms: Vec::new(),
            param_fast_types: Vec::new(),
            param_itemize_on_bind: Vec::new(),
            param_const_fills: Vec::new(),
            light_required_positionals: None,
            light_full_arity_only: false,
            return_fast_type: None,
            return_smiley: None,
            return_definite_const: None,
            block_phasers: crate::ast::block_phaser_stmts(body),
            // The declaring package, matching the package component of this
            // function's `compiled_fns` key (built from `key_package` above).
            package: key_package,
            compiled_fns: (!own_compiled_fns.is_empty())
                .then(|| std::sync::Arc::new(own_compiled_fns)),
            memo_cache: std::sync::Arc::new(std::sync::Mutex::new(Vec::new())),
            package_sym_cache: std::sync::OnceLock::new(),
            source_file_sym_cache: std::sync::OnceLock::new(),
            package_routine_scoped_cache: std::sync::OnceLock::new(),
            outer_var_reads_cache: std::sync::OnceLock::new(),
            names_self_or_closes_cache: std::sync::OnceLock::new(),
        };
        cf.precompute_param_local_slots();
        cf.precompute_named_call_plan(crate::opcode::named_fast::named_fast_fill);
        cf.precompute_param_name_syms();
        cf.detect_inner_subs();
        cf.compute_declared_locals();
        // ADR-0110: the typed, resolved IR, when this routine's variables,
        // types and operand kinds are all statically known. The single site
        // that attaches one, so the eligibility gate and the chunk can never
        // disagree about which routines have it. A `multi` candidate's chunk
        // goes to `multi_trir` instead, because dispatch picks its candidate
        // by signature at the call site, which is exactly the by-name
        // resolution TRIR replaces (#22600); `is rw`/`is raw`
        // on the ROUTINE decline because the caller then owns the returned
        // container. A routine that reads its call's capture
        // (`nqp::usecapture`, `nqp::p6argvmarray`) declines too: a TRIR entry
        // binds no capture for it to read.
        // A frame-lexical routine (ADR-0113) no longer sets `has_inner_subs`;
        // TRIR inlines it at its call sites (ADR-0112 Step 2), so it is
        // handed the names the frame-lexical proof admitted.
        let mut frame_lexicals: Vec<crate::symbol::Symbol> = cf
            .code
            .sub_decl_plans
            .iter()
            .filter(|p| p.frame_lexical.is_some())
            .map(|p| p.name)
            .collect();
        frame_lexicals.dedup();
        // A routine whose calls resolve through a block's lexical import sets
        // (`LexImportCall`, ADR-8751) declines too: TRIR compiles from the AST
        // and links its calls by name, so it would never consult the sets and
        // an imported routine would be an unknown function (#14140).
        if !is_rw
            && !is_raw
            && !is_cached
            // Each call reports itself, which the TRIR entry does not do.
            && cf.deprecated_info.is_none()
            && (!cf.has_inner_subs || crate::trir_compile::admits_inner_closures(&cf))
            && !cf.code.uses_capture
            // A call of a `my multi` the body declares ranks its candidates,
            // which no TRIR chunk does (`compiler/frame_lexical_family.rs`).
            && !cf.code.sub_decl_plans.iter().any(|p| p.multi && p.frame_lexical.is_some())
            // A body that reads its caller's frame (`CALLER::`,
            // `nqp::getlexcaller`) needs the frame-pushing call path, which a
            // TRIR call skips (#16888).
            && !cf.code.uses_callframe
            && cf.code.lexical_import_chains.is_empty()
        {
            let bareword_term = |name: &str| sub_compiler.trir_bareword_term(name);
            let answers_value = |name| sub_compiler.routine_answers.answers_value(name);
            let mut chunk = crate::trir_compile::compile_routine(
                crate::symbol::Symbol::intern(name),
                param_defs,
                params,
                resolved_return_type.as_deref(),
                body,
                crate::trir_compile::TrirScope {
                    routines: Some(&self.trir_routines),
                    fns: Some(&self.compiled_functions),
                    frame_lexicals: &frame_lexicals,
                    captured_fatal_mode: cf.captured_fatal_mode,
                    closure_templates: Some((&cf.code, &whatever_sites)),
                    bareword_term: Some(&bareword_term),
                    answers_value: Some(&answers_value),
                    outer_is_unit: cf.code.outer_is_unit,
                    // A return type TRIR checks through its own cache: one
                    // whose resolution needs no env, keyed by the routine's
                    // declaring package (ADR-21102 §2.5).
                    cached_return_package: (return_spec_env_free
                        && !cf.package.is_empty()
                        && !cf.package_is_routine_scoped())
                    .then(|| cf.package_sym()),
                    written_return_type: cf.code.return_written_type.as_deref(),
                },
            )
            // A role body's variables are found in the composition's scope,
            // which a TRIR call does not enter.
            .filter(|chunk| !cf.code.declared_in_role || chunk.outers.is_empty());
            if cf.is_hidden_from_backtrace
                && let Some(chunk) = &mut chunk
            {
                std::sync::Arc::make_mut(chunk).is_hidden_from_backtrace = true;
            }
            // ADR-19656: its generic calls wait for the scope that declares
            // their names.
            if let Some(chunk) = &chunk {
                self.trir_forward_queue(chunk, &frame_lexicals);
            }
            // A multi candidate's chunk runs only once its dispatch chose it
            // (#22600), so it never becomes the name's `trir`.
            if multi {
                cf.multi_trir = chunk;
            } else {
                cf.trir = chunk;
            }
        }
        // Contribute this directly-nested named sub's cell-requiring capture set
        // to the enclosing scope. Besides writes, a scalar fed to WrapVarRef
        // (`key => $value`, `Pair.new(..., $value)`, captures/list aliases) must
        // retain the captured variable's container identity across the routine
        // boundary. A named sub has no runtime closure-creation point, so box
        // these at the owner's declaration just like named-sub writes.
        // scope so `compute_free_vars` can flag the locals needing cells as
        // `needs_cell_named_sub` (the VM then boxes them at their declaration site
        // for cross-call accumulation through a shared cell — see
        // docs/captured-outer-cell-sharing.md). A named sub has no runtime creation
        // op, so this compile-time pass is the only place to surface its cell needs.
        // In addition to scalar/whole-container name rebinds (`free_var_writes`),
        // include `@`/`%` containers the sub mutates IN PLACE (push / element
        // assign — `free_var_container_writes`), so a captured outer container
        // (e.g. a user `trait_mod:<is>` pushing to an outer `@names`) is boxed too.
        // Also include free scalar call arguments: an `is rw` / `is raw` callee
        // can write through them without a name-write opcode.
        let mut nf_cell_requirements = cf.code.free_var_writes.clone();
        nf_cell_requirements.extend(cf.code.free_var_container_writes.iter().copied());
        // A free scalar passed to a call can be written through an `is rw` /
        // `is raw` parameter without any name-write opcode in this sub. Treat
        // that as a cell requirement at the declaring frame too: each worker's
        // binder must reuse the captured cell rather than minting a private one.
        nf_cell_requirements.extend(cf.code.free_var_call_arg_syms.iter().copied());
        // ADR-0032 D2 (slice 1+2): bubble this sub's container-capture edges
        // — already recorded in `cf.code.container_ref_capture_syms` by D1
        // during `sub_compiler`'s own compile above — to the enclosing
        // scope, exactly like `add_closure_code_baked` does for a closure
        // and `compile_method_body` does for a method. This replaces the
        // former `GetGlobal`-immediately-followed-by-`WrapVarRef` adjacency
        // peephole scan, which only ever saw the emitting frame's OWN
        // pattern (never bubbled past a frame that didn't own the name —
        // the exact gap probes `L`/`Z4` measured) and which forced the
        // `ContainerizePair` pop-back hack in `expr_method.rs` to keep the
        // adjacency intact.
        if !cf.code.container_ref_capture_syms.is_empty() {
            let syms = cf.code.container_ref_capture_syms.clone();
            self.bubble_container_ref_capture_syms(&syms);
        }
        self.code.named_sub_captures.push((
            nf_cell_requirements,
            cf.code.needs_cell_named_sub_free.clone(),
        ));
        // Contribute this named sub's full free-variable set (reads AND
        // writes) to the enclosing scope's ordinary closure-capture set, the
        // way `add_closure_code_baked` already does for a nested anonymous
        // closure's `free_var_syms`. A named sub has no runtime
        // closure-creation op, so this compile-time channel is the only way a
        // variable referenced ONLY inside its body reaches this scope's own
        // `free_var_syms` (see `nested_routine_free_reads`'s doc comment and
        // `news/2026-08/nested-named-sub-free-var-capture.md`).
        self.code
            .nested_routine_free_reads
            .push(cf.code.free_var_syms.clone());
        let mut lexical_free = cf.code.free_var_syms.clone();
        lexical_free.extend(cf.code.free_var_writes.iter().copied());
        let mut written_free: Vec<Symbol> = cf.code.free_var_writes.clone();
        written_free.extend(cf.code.free_var_container_writes.iter().copied());
        written_free.extend(cf.code.nested_sub_written_free.iter().copied());
        self.record_lexical_sub_free_vars(name, lexical_free, written_free);
        // An `our sub` is installed into the package registry and outlives its
        // declaring block, but a registry routine has no per-sub closure env. So
        // every lexical it READS or WRITES must be boxed into a shared cell at its
        // declaration site AND persisted into `escaped_our_lexical_cells`, so a call
        // made after the block reads the live cell instead of `Nil`. Contribute the
        // sub's full free-var set (reads ∪ writes ∪ bubbled ancestor needs) so
        // `compute_free_vars` can mark our own locals for decl-site boxing.
        if self.compiling_our_sub {
            let mut esc = cf.code.free_var_syms.clone();
            esc.extend(cf.code.free_var_writes.iter().copied());
            esc.extend(cf.code.free_var_container_writes.iter().copied());
            esc.extend(cf.code.needs_cell_named_sub_free.iter().copied());
            esc.extend(cf.code.needs_cell_escaping_our_sub_free.iter().copied());
            // An `EVAL` in a closure of the sub can name any variable around it.
            // Those of a package body and of the code around it are found
            // through the package's store: only the blocks of the body count.
            let blocks = self.package_body_frames().map_or(0, |body| body.end);
            let evalled = self.evalled_around(&cf.code).into_iter();
            esc.extend(evalled.filter(|name| {
                let declares = |n: &str| self.local_scopes[blocks..].iter().any(|f| f.declares(n));
                cf.code.package_home(*name).is_none() && name.with_str(declares)
            }));
            // Only genuine `my` lexicals are captured this way. Exclude dynamic
            // (`$*X`), attribute (`$!x`/`$.x`), special (`$/`, `$0`, `$_`, `$!`) and
            // other twigled names: those resolve through their own stores (dynamic
            // scope, the self-attribute cell, the match var, ...), and boxing them
            // would break e.g. a dynamic-var write reaching the caller. A plain
            // lexical's bare name starts with an ASCII letter.
            esc.retain(|sym| {
                sym.with_str(|s| {
                    s.trim_start_matches(['$', '@', '%', '&', '\\'])
                        .chars()
                        .next()
                        .is_some_and(|c| c.is_ascii_alphabetic())
                })
            });
            // A slotless `for -> $i` parameter has no declaration site to box
            // at; a `GLOBAL` mainline block (which does not bind per-activation
            // aliases, see `binds_lexsub_free_vars`) hands it to `RegisterSub`.
            if !self.binds_lexsub_free_vars() {
                for sym in &esc {
                    let name = sym.resolve();
                    if !self.local_map.contains_key(&name)
                        && self.for_param_names.contains(&name)
                        && !self.code.escaping_our_env_params.contains(sym)
                    {
                        self.code.escaping_our_env_params.push(*sym);
                    }
                }
            }
            self.code.escaping_our_sub_captures.push(esc);
        }
        let key = crate::symbol::Symbol::intern(&key);
        // ADR-0110 §3.3: make this routine's chunk resolvable from a later
        // call site in the same compile — and, when it has none, UNmake any
        // earlier same-named routine's, because this declaration shadows it.
        self.record_trir_routine(
            name,
            param_defs.len(),
            cf.trir.is_some().then_some((key, fingerprint)),
        );
        self.note_native_return(name, cf.return_type.as_deref(), multi);
        self.compiled_functions.insert(key, cf);
        Some(key)
    }

    /// Compile the value-producing tail expression of a routine body.
    ///
    /// For an ordinary routine that is a plain value read. For an `is rw` /
    /// `is raw` routine (`rw_tail`) the tail denotes the *storage location*
    /// the routine hands its caller (ADR-0059 Slice 2), so it is compiled
    /// exactly like a `return-rw` operand: a subscript yields the element's
    /// shared cell (or the deferred entry token for a missing hash key), a
    /// plain scalar lexical yields its own cell, and a call nested in the tail
    /// gets container-mode arguments. A plain `return EXPR` is unaffected —
    /// `return` decontainerizes, in Rakudo too.
    /// Whether `expr`, in the tail of an `rw_tail` body, is compiled as a
    /// container: always for an `is rw` routine, only for a subscript-shaped
    /// tail when `rw_tail_elems_only` (a `.map` block, #16919).
    // ast-walkers: allow -- it follows only the tail position, not a subtree.
    pub(super) fn rw_tail_shape_is_container(&self, expr: &Expr) -> bool {
        if self.rw_tail_block {
            return match expr {
                // A readonly parameter (`-> $y { $y }`) is a value, not a
                // container to hand out: read it plainly.
                Expr::Var(name) => !self.block_value_params.contains(name.as_str()),
                Expr::Index { .. } => true,
                // `{ %cache{$k} //= compute() }`: the element it assigned to.
                Expr::CompoundAssign { target, .. } => match target.peel_parens() {
                    Expr::Var(name) => {
                        Self::is_plain_lexical_name(name)
                            || Self::rw_tail_attribute_name(name).is_some()
                    }
                    Expr::MethodCall { .. } => true,
                    target if self.sigilless_local_container_name(target).is_some() => true,
                    _ => Self::assigns_to_variable_element(expr),
                },
                // `{ ($_) }` is `{ $_ }`.
                Expr::Grouped(inner) => self.rw_tail_shape_is_container(inner),
                _ => {
                    Self::assigns_to_variable_element(expr)
                        || Self::assigns_to_container(expr)
                        || Self::is_element_method_call(expr)
                        || matches!(expr, Expr::Try { .. } | Expr::DoBlock { label: None, .. })
                        // `{ (my $q = 3) }`.
                        || matches!(expr, Expr::DoStmt(stmt)
                            if matches!(stmt.as_ref(), Stmt::VarDecl { name, .. }
                                if Self::is_plain_lexical_name(name)))
                        || Self::answers_through_statement(expr)
                        || self.is_container_choice(expr)
                        || self.sigilless_local_container_name(expr).is_some()
                }
            };
        }
        !self.rw_tail_elems_only
            || Self::assigns_to_variable_element(expr)
            || matches!(
                expr,
                Expr::Index { .. } | Expr::MultiDimIndex { .. } | Expr::Ternary { .. }
            )
            || matches!(expr, Expr::Var(name) if self.rw_tail_fresh_vars.contains(name.as_str()))
    }

    pub(super) fn compile_routine_tail_expr(&mut self, expr: &Expr) {
        if let Expr::Var(name) = expr
            && self.readonly_return_params.contains(name.as_str())
        {
            // A plain parameter is read-only: the routine or block hands out
            // a per-call read-only Scalar around its value, as rakudo does
            // (#17134, #17094).
            self.with_stmt_root(|c| c.compile_expr(expr));
            self.emit_readonly_param_cell_for(name);
        } else if self.rw_tail && self.rw_tail_shape_is_container(expr) {
            self.compile_return_rw_arg(expr);
        } else if let Expr::Literal(v) = expr
            && matches!(v.view(), crate::ast::LitView::Regex { adverbs: true })
            && self.escaping_position
        {
            // A block returning an `rx/.../` the static regex tree could not
            // represent (`.grep({ rx/ ^ \w+ ':' / })`, so a plain literal,
            // not an `Expr::RegexLiteral`): the returned value answers
            // `Regex.Bool` against this block's topic, as a returned
            // `RegexLiteral` does. A regex merely stored in a variable
            // (`my $r := rx/.../`) keeps `Regex.Bool` dynamic.
            let topic = self.regex_literal_topic_capture_for_rx(&(v.to_value()));
            self.compile_literal_constant_with_topic(&(v.to_value()), topic);
        } else {
            // What a non-rw routine hands back is decontainerized below.
            let decont = self.is_routine && !self.rw_tail;
            let value_only = self.note_value_only(decont.then_some(expr));
            if let Some(cells) = self.returned_slip_cells(expr) {
                self.with_stmt_root(|c| c.compile_expr(&cells));
            } else if !self.compile_assigned_slice(expr) {
                self.with_stmt_root(|c| c.compile_expr(expr));
                self.keep_returned_slice(expr);
            }
            self.value_only_expr = value_only;
            // A `.map` callback whose tail is a call (`{ { ...; $_ }($q) }`)
            // gets the callee's container back; the eager map would keep that
            // live cell for every element, where rakudo copies each value as it
            // is pulled. Only a subscript tail is kept as a container.
            if self.rw_tail_elems_only
                && matches!(
                    expr,
                    Expr::Call { .. } | Expr::CallOn { .. } | Expr::MethodCall { .. }
                )
            {
                self.code.emit(OpCode::DerefContainer);
            } else if decont {
                self.return_value_of(expr);
            }
        }
    }

    /// Read back the assignment target `name`, which has no slot in this frame.
    // Cost: O(s), s = scopes in the chain for an `OUTER::` name, else O(1).
    pub(super) fn emit_assigned_by_name(&mut self, name: &str) {
        let bare = name.trim_start_matches(['@', '%']);
        if [
            "OUTER::",
            "OUTERS::",
            "UNIT::",
            "CALLER::",
            "CALLERS::",
            "LEXICAL::",
        ]
        .iter()
        .any(|stash| bare.starts_with(stash))
        {
            // The scope is a compile-time question; no variable is stored
            // under the written name.
            let bare = bare.to_string();
            self.compile_expr(&match name.as_bytes()[0] {
                b'@' => Expr::ArrayVar(bare),
                b'%' => Expr::HashVar(bare),
                _ => Expr::Var(bare),
            });
            return;
        }
        self.emit_variable_read_by_name(name);
    }

    /// Leave the value of a tail `my $x = ...` / `$x = ...` statement on the
    /// stack as the routine's implicit return. `global_fallback` reads a
    /// non-local assignment target by name; a non-local declaration is `Nil`.
    ///
    /// In an `is rw` / `is raw` routine (`rw_tail`) that value is the
    /// variable's *container*, exactly as a bare `$x` tail is
    /// (`compile_routine_tail_expr`): rakudo's
    /// `method precision is rw { state $p = 30 }` hands back `$p` itself, so
    /// `C.precision = 50` writes it. Boxing the slot's shared cell is the same
    /// two-op tail `return-rw my $x = 1` gets. A `:=` declaration
    /// (`my $p := Proxy.new(...)`) is excluded: the variable IS the bound
    /// object, so boxing it into a fresh cell would hide a `Proxy` (and its
    /// `.VAR`) behind a plain Scalar. The source of a bind and the values a
    /// loop collects do want the container it is bound to.
    pub(super) fn emit_tail_var_stmt_value(
        &mut self,
        stmt: &Stmt,
        name: &str,
        global_fallback: bool,
    ) {
        // The statement is the tail of a bind's source.
        let bind_source = std::mem::take(&mut self.rw_tail_branch);
        // A declaration is read back under its storage key — a sigil-less
        // constant's is its term key (#9962).
        let storage = crate::term_names::stmt_decl_storage_name(stmt).or_else(|| {
            // A sigil-less assignment target is read back under its term key
            // when it is a term (ADR-12441).
            match stmt {
                Stmt::Assign {
                    target_is_sigilless: true,
                    name,
                    ..
                } => self.sigilless_assign_target_key(name),
                _ => None,
            }
        });
        let name = storage.as_deref().unwrap_or(name);
        // The declaration was compiled under its BEGIN-time resolved name
        // (`our &infix:["\c[DOUBLE PLUS]"]`), so read it back under that one.
        let resolved = if crate::adverb_name::needs_interp(name) {
            self.resolve_adverb_name(name).ok()
        } else {
            None
        };
        let name = resolved.as_deref().unwrap_or(name);
        if let Some(&slot) = self.local_map.get(name) {
            self.code.emit(OpCode::GetLocal(slot));
        } else if global_fallback {
            self.emit_assigned_by_name(name);
        } else {
            self.emit_nil_value();
            return;
        }
        let is_bind_decl = matches!(stmt, Stmt::VarDecl { bind, .. }
            if *bind == Some(crate::ast::bind_decl::BindKind::Scalar));
        let anonymous_scalar = matches!(
            stmt,
            Stmt::VarDecl {
                anonymous: true,
                ..
            }
        ) && (name == "__ANON_STATE#"
            || crate::ast::anon_state::is_scalar(name));
        let hands_out_container = self.rw_tail || bind_source;
        if hands_out_container
            && matches!(stmt, Stmt::Assign { .. })
            && let Some(attribute) = Self::rw_tail_attribute_name(name)
        {
            // `method m is raw { $!x = 4 }`: the attribute's own container.
            let idx = self.code.add_constant(Value::str(attribute));
            self.code.emit(OpCode::AttrContainerRef(idx));
        } else if hands_out_container
            && (!is_bind_decl || bind_source)
            && (Self::is_plain_lexical_name(name) || anonymous_scalar)
        {
            self.emit_wrap_var_ref(name);
            self.code.emit(OpCode::CaptureVarCell);
        } else if hands_out_container && Self::is_dynamic_scalar(name) {
            self.emit_dynamic_variable_cell(name);
        }
    }

    /// Compile an `if`/`elsif`/`else` that is the tail statement of a routine
    /// body. For an `is rw` / `is raw` routine the taken branch's tail is the
    /// routine's return value, so it denotes a container just like a bare
    /// tail does (`method m is rw { if $c { %h<a> } else { %h<b> } }`, #9060);
    /// see `rw_tail_branch`.
    pub(super) fn compile_routine_tail_if(
        &mut self,
        cond: &Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        binding_var: &Option<String>,
        is_statement_modifier: bool,
    ) {
        let hands_out = self.rw_tail || self.rw_tail_branch;
        let saved = std::mem::replace(&mut self.rw_tail_branch, hands_out);
        self.compile_if_value(
            cond,
            then_branch,
            else_branch,
            binding_var,
            is_statement_modifier,
        );
        self.rw_tail_branch = saved;
    }

    pub(super) fn compile_routine_stmt(&mut self, stmt: &Stmt, is_tail: bool) {
        if is_tail && matches!(stmt, Stmt::ProtoDecl { .. }) {
            self.compile_expr_do_stmt(stmt);
            return;
        }
        if !is_tail {
            // A non-final `given` nets one stack value that would pollute the
            // stack under the routine's real tail value.
            self.rw_tail_branch = false;
            return self.compile_stmt_discarding_value(stmt);
        }
        self.rw_tail_branch = self.rw_tail && matches!(stmt, Stmt::Given { .. });
        // What ends a program is sunk; what ends a routine or an EVAL is not.
        self.unsunk_tail = !self.unit_tail_sinks;
        self.compile_stmt(stmt);
        self.rw_tail_branch = false;
    }

    /// Whether the last statement of a routine declares a named routine or
    /// regex, which is then what the routine answers. A `sub` in the body of a
    /// `sub` is left to the call (`Interpreter::trailing_sub_decl_value`).
    // Cost: O(1).
    fn tail_is_its_routine(&self, stmt: &Stmt) -> bool {
        match stmt {
            Stmt::SubDecl {
                name,
                name_expr: None,
                ..
            } => self.is_method_body && !name.is_empty(),
            Stmt::MethodDecl {
                name,
                name_expr: None,
                is_my,
                is_submethod,
                ..
            } => (*is_my || *is_submethod) && !name.is_empty(),
            Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } => !name.is_empty(),
            _ => false,
        }
    }

    fn compile_routine_body_stmts(
        sub_compiler: &mut Compiler,
        body: &[Stmt],
        sink_last_expr: bool,
    ) {
        if sink_last_expr {
            for stmt in body {
                // Every statement is sunk here, which keeps the stack clean for
                // the Nil below.
                sub_compiler.compile_stmt_of_sunk_block(stmt);
            }
            let nil_idx = sub_compiler.code.add_constant(Value::NIL);
            sub_compiler.code.emit(OpCode::LoadConst(nil_idx));
            return;
        }
        // Compile body statements; last Stmt::Expr should NOT emit Pop (implicit return)
        for (i, stmt) in body.iter().enumerate() {
            let is_last = i == body.len() - 1;
            if is_last {
                let stmt = sub_compiler.strip_tail_labels(stmt);
                match stmt {
                    Stmt::Expr(expr) => {
                        // Tail expression becomes the routine's value (implicit
                        // return) -> a closure here escapes the frame.
                        sub_compiler.with_escape(true, |c| c.compile_routine_tail_expr(expr));
                        // Don't emit Pop — leave value on stack as implicit return
                        continue;
                    }
                    // Stmt::Call as last statement: convert to expression-level
                    // Expr::Call so the return value is left on the stack.
                    Stmt::Call { name, args, .. } => {
                        // An invocant colon makes this a method call, not a sub
                        // call (`warn $x:` is `$x.warn`); the arg-list mapping
                        // below cannot carry that, so check it first.
                        if let Some(method_call) = Self::invocant_colon_method_call(*name, args) {
                            sub_compiler.compile_expr(&method_call);
                            continue;
                        }
                        let expr_args: Vec<Expr> = Self::call_args_to_expr_args(args);
                        sub_compiler.compile_expr(&Expr::Call {
                            name: *name,
                            args: expr_args,
                            listop: false,
                        });
                        continue;
                    }
                    Stmt::If {
                        cond,
                        then_branch,
                        else_branch,
                        binding_var,
                        is_statement_modifier,
                        ..
                    } => {
                        sub_compiler.compile_routine_tail_if(
                            cond,
                            then_branch,
                            else_branch,
                            binding_var,
                            *is_statement_modifier,
                        );
                        continue;
                    }
                    Stmt::Block(stmts) => {
                        // Bare blocks in final statement position auto-execute and
                        // produce their final value -- but raku still invokes them
                        // with zero arguments, so a placeholder inside one is an
                        // unsatisfied parameter (ADR-0048 D3/D6).
                        if sub_compiler.emit_inlined_body_placeholder_binds(stmts, ArgSupply::None)
                        {
                            continue;
                        }
                        // A tail block carrying ENTER/LEAVE/KEEP/UNDO/PRE/POST must
                        // run them through a real `BlockScope`; inlining drops the
                        // phasers entirely. Same rule as the mainline tail-block site
                        // in `compiler/mod.rs` -- `{ ...; LEAVE $service.stop() }` as
                        // a routine's last statement never cleaned up.
                        if Self::needs_phaser_block_scope(stmts) {
                            sub_compiler.compile_real_phaser_block_scope(stmts);
                        } else {
                            sub_compiler.compile_routine_tail_block(stmts);
                        }
                        continue;
                    }
                    crate::ast::sequence!(_) => {
                        // A parser wrapper (e.g. a tail `my $*x := ...` bind),
                        // not a real lexical scope -- see
                        // `compile_synthetic_block_inline`. `sub_compiler` is
                        // a fresh `Compiler` for this routine body, which
                        // never pushes its own dynamic-var scope around the
                        // body itself, so an earlier read anywhere in this
                        // body must stay visible here.
                        sub_compiler.compile_sequence_value(stmt);
                        continue;
                    }
                    Stmt::VarDecl { name, .. } => {
                        sub_compiler.compile_stmt(stmt);
                        sub_compiler.emit_tail_var_stmt_value(stmt, name, false);
                        continue;
                    }
                    s if sub_compiler.compile_type_decl_value(s) => continue,
                    // ENTER phaser as last statement: compile body inline
                    // so the value is left on stack as implicit return
                    Stmt::Phaser {
                        kind: crate::ast::PhaserKind::Enter,
                        body: ph_body,
                        ..
                    } => {
                        sub_compiler.compile_block_inline(ph_body);
                        continue;
                    }
                    // `BEGIN` runs at compile time but is still an ordinary
                    // value-producing statement, so in tail position it is the
                    // routine's implicit return.
                    Stmt::Phaser {
                        kind: crate::ast::PhaserKind::Begin,
                        body: ph_body,
                        ..
                    } => {
                        sub_compiler.compile_check_phaser_value(ph_body);
                        continue;
                    }
                    Stmt::Assign { name, .. } => {
                        sub_compiler.compile_stmt(stmt);
                        sub_compiler.emit_tail_var_stmt_value(stmt, name, true);
                        continue;
                    }
                    // `let`/`temp` as last statement is an assignment too, so it
                    // returns the assigned value. That value is what decides
                    // whether the frame keeps or restores its own `let` saves
                    // (#7646), so it must not fall through to the valueless
                    // default.
                    Stmt::Let { .. } | Stmt::TempMethodAssign { .. } => {
                        sub_compiler.compile_let_stmt_as_value(stmt);
                        continue;
                    }
                    Stmt::Say(_)
                    | Stmt::Put(_)
                    | Stmt::Print(_)
                    | Stmt::Note(_)
                    | Stmt::Take(..) => {
                        sub_compiler.compile_tail_builtin_value(stmt);
                        continue;
                    }
                    s if sub_compiler.tail_is_its_routine(s) => {
                        sub_compiler.with_escape(true, |c| c.compile_expr_do_stmt(s));
                        continue;
                    }
                    _ => {}
                }
            }
            sub_compiler.compile_routine_stmt(stmt, is_last);
        }
        sub_compiler.finish_routine_value(body);
    }

    /// The outer-lexical capture harvest of a method body the
    /// main pass did NOT compile — a method whose own name is computed
    /// (`method ::($n) {...}`), or any method of a class whose name is
    /// (`class ::($n) {...}`). Those keep the registration-time throwaway
    /// compile, so there is no main-pass `CompiledCode` to harvest from and
    /// this analysis-only compile has to stand in.
    ///
    /// Analysis-only: the body is compiled purely for its free-var metadata and any named subs the
    /// compile registers are dropped again.
    pub fn record_type_body_captures_uncompiled(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
    ) {
        let fn_keys_before: std::collections::HashSet<crate::symbol::Symbol> =
            self.compiled_functions.keys().copied().collect();
        // The type body's own compile makes the code of the signatures, in the
        // scopes they stand in.
        let own_defs = super::signature_code::params_with_own_signature_code(param_defs);
        let own_body = super::signature_code::body_with_own_signature_code(body);
        let body = own_body.as_deref().unwrap_or(body);
        let cf = self.compile_closure_body(params, &own_defs, body);
        self.compiled_functions
            .retain(|k, _| fn_keys_before.contains(k));
        // The declaring frame boxes the outer scalars this body captures, as it
        // does for a method (`compile_method_body`, ADR-0032).
        let boxed: Vec<crate::symbol::Symbol> = cf
            .container_ref_capture_syms
            .iter()
            .chain(cf.free_var_writes.iter())
            .filter(|sym| sym.with_str(crate::env::is_plain_user_lexical))
            .copied()
            .collect();
        if !boxed.is_empty() {
            self.bubble_container_ref_capture_syms(&boxed);
        }
        // Same reads fold `compile_method_body` performs on its own compile —
        // this body has no runtime closure-creation op either, so the enclosing
        // frame learns which outer lexicals it reads only through this channel
        // (see `CompiledCode::nested_routine_free_reads`).
        if !cf.free_var_syms.is_empty() {
            self.code.nested_routine_free_reads.push(cf.free_var_syms);
        }
    }

    /// Compile a closure body to a `CompiledCode` (not stored in compiled_functions).
    /// Used for Lambda, AnonSub, AnonSubParams, and BlockClosure.
    pub fn compile_closure_body(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
    ) -> CompiledCode {
        // A plain Block / pointy block hands back the container its last
        // statement denotes (`{ $x }`, `{ @a[0] }`, `{ $_ }`), unlike a `sub`.
        let kind = BodyKind {
            rw_tail: true,
            rw_tail_block: true,
            frame_lexicals: true,
            ..BodyKind::default()
        };
        self.compile_closure_body_of_kind(params, param_defs, body, kind)
    }

    /// Compile the body of a sigilless pointy block (`-> \x { }`): `term_param`
    /// shadows a same-named term constant (e.g. the imaginary unit `i`), so a
    /// bare-word read of it resolves the parameter, not the constant.
    pub fn compile_closure_body_with_term_param(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
        term_param: &str,
    ) -> CompiledCode {
        let kind = BodyKind {
            term_param: Some(term_param),
            ..BodyKind::default()
        };
        self.compile_closure_body_of_kind(params, param_defs, body, kind)
    }

    /// Compile the body of a one-parameter pointy block without traits
    /// (`-> $x { }`), whose `$` parameter `param` is read-only.
    pub fn compile_pointy_body(&mut self, param: &str, body: &[Stmt]) -> CompiledCode {
        let kind = BodyKind {
            readonly_param: (param != "_" && !param.starts_with(['@', '%', '&', '*']))
                .then_some(param),
            // As in `compile_closure_body`.
            rw_tail: true,
            rw_tail_block: true,
            frame_lexicals: true,
            ..BodyKind::default()
        };
        self.compile_closure_body_of_kind(&[param.to_string()], &[], body, kind)
    }

    /// Compile a synthesized WhateverCode body whose expression-position
    /// declarations lexically belong to the surrounding source block.
    pub fn compile_closure_body_with_promoted_decls(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
        promoted_decls: &[String],
    ) -> CompiledCode {
        let kind = BodyKind {
            promoted_decls,
            ..BodyKind::default()
        };
        self.compile_closure_body_of_kind(params, param_defs, body, kind)
    }

    /// Compile a routine body (a method, or an anonymous `sub`) as a closure
    /// chunk. `is_rw` is the routine's `is rw`/`is raw` trait: it makes the
    /// body's bare tail compile to the container it denotes (ADR-0059 Slice 2,
    /// see `rw_tail`).
    pub fn compile_routine_closure_body(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
        is_rw: bool,
    ) -> CompiledCode {
        let kind = BodyKind {
            is_routine: true,
            rw_tail: is_rw,
            ..BodyKind::default()
        };
        let mut code = self.compile_closure_body_of_kind(params, param_defs, body, kind);
        code.mark_once_sites(|| signature_identity(param_defs));
        code
    }

    /// [`Self::compile_routine_closure_body`] for a method body: its call-only
    /// inner `my sub`s become frame lexicals (ADR-0113) instead of being
    /// registered into, and rolled back out of, the routine registry on every
    /// call.
    pub fn compile_method_closure_body(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
        is_rw: bool,
        return_type: Option<&String>,
    ) -> CompiledCode {
        let kind = BodyKind {
            is_routine: true,
            rw_tail: is_rw,
            frame_lexicals: true,
            definite_return_marks_nested: Self::definite_return_marks_nested(return_type),
            ..BodyKind::default()
        };
        let mut code = self.compile_closure_body_of_kind(params, param_defs, body, kind);
        code.mark_once_sites(|| signature_identity(param_defs));
        code
    }

    /// Whether a `return` compiled here stops at this body (`OpCode::Return`).
    // Cost: O(1).
    pub fn return_is_routine(&self) -> bool {
        self.is_routine
    }

    /// Whether a Routine lexically encloses a `return` compiled here, so a
    /// non-routine body re-targets it outward instead of throwing.
    // Cost: O(1).
    pub fn return_lexically_in_routine(&self) -> bool {
        self.lexically_in_routine
    }

    fn compile_closure_body_of_kind(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[Stmt],
        kind: BodyKind<'_>,
    ) -> CompiledCode {
        let BodyKind {
            is_routine,
            rw_tail,
            rw_tail_block,
            promoted_decls,
            term_param,
            readonly_param,
            frame_lexicals,
            definite_return_marks_nested,
        } = kind;
        self.attach_param_chunks(param_defs, "<anon>");
        let mut sub_compiler = Compiler::new();
        sub_compiler.enter_when_block(body, true);
        self.nest_closure_static_info(&mut sub_compiler);
        // A closure nested in a fatal scope fatalizes its call results too,
        // and so does one whose own body holds `use fatal` anywhere.
        sub_compiler.fatalize_calls = self.fatalize_active();
        sub_compiler.enter_fatal_scope(body);
        sub_compiler.is_closure_block = !is_routine;
        sub_compiler.rw_tail = rw_tail;
        sub_compiler.rw_tail_block = rw_tail_block;
        if rw_tail_block {
            sub_compiler.block_value_params = block_value_param_names(params, param_defs);
        }
        // A block's, or a non-`rw` method's or anonymous routine's, plain
        // parameter returned bare is its read-only Scalar (#17094).
        if rw_tail_block || (is_routine && !rw_tail) {
            sub_compiler.readonly_return_params =
                super::readonly_return_params::readonly_return_param_names(
                    params, param_defs, body,
                );
            sub_compiler.readonly_return_param_types =
                super::readonly_return_params::readonly_return_param_user_types(
                    &sub_compiler.readonly_return_params,
                    param_defs,
                );
        }
        sub_compiler.promoted_expr_decl_names = promoted_decls.iter().cloned().collect();
        sub_compiler.decl_initializer_aggregates = self.decl_initializer_aggregates.clone();
        self.inherit_fold_ctx(&mut sub_compiler);
        self.inherit_outer_code_var_names(&mut sub_compiler);
        self.inherit_enclosing_scopes(&mut sub_compiler);
        sub_compiler.narrow_rebound_scalars(body);
        self.inherit_block_lexsubs(&mut sub_compiler);
        sub_compiler.note_body_rules(body);
        self.inherit_block_lexical_types(&mut sub_compiler);
        self.inherit_enclosing_enum_keys(&mut sub_compiler);
        let is_block = !is_routine && !self.next_body_wraps_construct;
        if std::mem::take(&mut self.next_body_wraps_construct) {
            sub_compiler.mark_scope_no_block();
        }
        let written_out = std::mem::take(&mut self.next_body_is_pointy);
        let implicit = |name: &str| {
            !written_out
                && param_defs
                    .iter()
                    .any(|pd| pd.name == name && pd.block_param)
        };
        sub_compiler.implicit_underscore = implicit("@_");
        sub_compiler.implicit_named_underscore =
            implicit("%_") || std::mem::take(&mut self.next_body_has_method_hash);
        sub_compiler.user_listop_shadows = self.user_listop_shadows.clone();
        sub_compiler.is_routine = is_routine;
        sub_compiler.routine_top_stmt = is_routine;
        sub_compiler.definite_return_marks_nested = definite_return_marks_nested;
        // Make the names of all constants visible at this closure's definition
        // point known to the child compiler, so a `constant X` inside the body
        // that shadows an outer constant is recognised as shadowing (and thus
        // kept purely lexical, not written back to the shared package store).
        sub_compiler.outer_constant_names = self
            .constant_vars_in_scope
            .iter()
            .chain(self.outer_constant_names.iter())
            .cloned()
            .collect();
        // A closure body is lexically inside a routine if either the parent
        // already is, or the parent itself is a routine.
        sub_compiler.lexically_in_routine =
            is_routine || self.is_routine || self.lexically_in_routine;
        sub_compiler.in_closure_body = true;
        sub_compiler.topic_is_outer = !params.is_empty();
        // `%_` / `@_` from an enclosing method stay visible inside nested
        // closures (e.g. a `do {}` block inside a `.protect: { ... }` block),
        // so carry the method context down. A nested *named sub* is not a method
        // and gets a fresh compiler via compile_sub_body, so it correctly resets.
        sub_compiler.lexically_in_method = self.lexically_in_method;
        sub_compiler.is_method_body = is_routine && self.wraps_method_body;
        sub_compiler.capture_enclosing_method_named_args = self.capture_enclosing_method_named_args;
        // Propagate the distribution context so `$?DISTRIBUTION` resolves to the
        // owning module's distribution inside a routine/method body (which is
        // compiled through this closure-body path), not Nil.
        sub_compiler.current_distribution = self.current_distribution.clone();
        sub_compiler.static_class = self.static_class.clone();
        sub_compiler.static_class_hidden = self.static_class_hidden;
        // Propagate last_source_line so closures inside blocks that
        // lack their own SetLine can still inherit the line from the
        // enclosing statement, and seed the body chunk's ip -> line table with it.
        sub_compiler.last_source_line = self.last_source_line;
        if let Some(line) = self.last_source_line {
            sub_compiler.code.set_emit_line(line);
        }
        // Give closures a unique package name so their state variables don't
        // collide with state variables in the enclosing code that happen to
        // share the same variable name.
        let closure_id = super::compile_session::mint();
        let closure_package = format!("{}::&<closure>/{}", self.current_package, closure_id);
        // Preserve the enclosing package for $?PACKAGE resolution.
        sub_compiler.in_role_code = self.in_role_code;
        // If the parent already has an enclosing_package, propagate it;
        // otherwise use the parent's current_package.
        sub_compiler.enclosing_package = Some(
            self.enclosing_package
                .clone()
                .unwrap_or_else(|| self.current_package.clone()),
        );
        sub_compiler.set_current_package(closure_package);
        // A routine body's own signature defines the native `is rw` parameters
        // in scope; a plain block is lexically inside its enclosing routine, so
        // that routine's parameters stay visible and its set carries down.
        if is_routine {
            sub_compiler.seed_native_rw_params(param_defs);
        } else {
            sub_compiler.native_rw_params = self.native_rw_params.clone();
            sub_compiler.native_ro_params = self.native_ro_params.clone();
            // The block's free variables are the enclosing scope's: a
            // captured `my int $x` keeps its declared type in the body, so
            // `$x + 1` wraps and `nqp::iscont_i($x)` answers as outside
            // (#21343). The block's own parameters shadow those names.
            sub_compiler.local_types = self.local_types.clone();
            if !sub_compiler.local_types.is_empty() {
                for name in super::native_views::signature_names(params, param_defs) {
                    sub_compiler.local_types.remove(name);
                }
            }
            self.pass_native_views(&mut sub_compiler, params, param_defs);
        }
        sub_compiler.seed_native_int_param_types(param_defs);
        sub_compiler.seed_param_decl_types(param_defs);
        // Pre-allocate locals for parameters
        for param in Self::non_term_param_names(params, param_defs) {
            sub_compiler.declare_param(param);
        }
        Self::force_param_chunk_captures(&mut sub_compiler, param_defs);
        Self::note_param_chunks_naming_lexicals(&mut sub_compiler, param_defs);
        Self::note_param_chunk_lexsubs(&mut sub_compiler, param_defs);
        // A WhateverCode is a compiler-generated callable, not a source lexical
        // scope. Its `my` declarations therefore use captured slots belonging to
        // the surrounding source block.
        for pd in param_defs {
            if !pd.name.is_empty() {
                sub_compiler.declare_param(&pd.storage_name());
                sub_compiler.note_readonly_code_param(pd);
                sub_compiler.note_param_declaration(pd);
                if pd.sigilless {
                    sub_compiler.sigilless_locals.insert(pd.name.clone());
                } else if is_routine && pd.binds_directly_to_argument() {
                    // A method / routine-valued block body: the same direct
                    // binding the `sub` path records (#16959).
                    sub_compiler.direct_bound_params.insert(pd.name.clone());
                }
            }
            if let Some(cap) = &pd.type_capture {
                sub_compiler.type_capture_locals.insert(cap.clone());
            }
            // A destructured sub-signature param (`-> (\i, \j) { i + j }`) carries
            // its real bindings in `sub_signature`. A sigilless sub-param IS the
            // bare word in the body and must shadow a same-named term constant
            // (e.g. the imaginary unit `i`); register those names so BareWord
            // resolves to the binding, not the constant.
            if let Some(sub_params) = &pd.sub_signature {
                Self::alloc_sub_signature_locals(&mut sub_compiler, sub_params);
            }
        }
        if Self::signature_declares_self(params, param_defs) {
            sub_compiler.declare_param(crate::env::LEX_SELF);
        }
        // Bake the positional-param → slot map now, while `local_map` still holds
        // exactly the parameter slots (before the body can shadow them). §1.5.
        sub_compiler.note_decont_scalar_params(param_defs);
        if let Some(param) = readonly_param {
            sub_compiler
                .readonly_scalar_params
                .insert(param.to_string());
        }
        sub_compiler.record_param_local_slots(params, param_defs);
        let own_match_var = is_block
            .then(|| sub_compiler.emit_own_match_var(body))
            .flatten();
        if !is_routine {
            sub_compiler.box_copied_params(param_defs.iter(), body);
        }
        // A `sub` declared in a *block* is lexical to it. A statement-level block
        // gets that from `BlockScope`; a block compiled as a callable has no such
        // boundary, so bracket the body with a routine-registry save/restore.
        // Emitted before the hoist below, whose `RegisterDecl` ops must fall
        // inside the range. So does an anonymous routine's body. A method's call
        // restores the registry itself, all but its rules.
        let scopes_routines = if is_routine && frame_lexicals {
            body.iter()
                .any(super::helpers_ast_utils::is_lexical_rule_decl)
        } else {
            Self::stmts_declare_routines(body)
        };
        let routine_scope_idx = if scopes_routines {
            Some(sub_compiler.code.emit(OpCode::RoutineScope { body_end: 0 }))
        } else {
            None
        };
        // A callable body executes use at runtime in mutsu. Bracket the body
        // with an import scope so an imported routine family shadows the
        // enclosing lexical family only for this invocation and is restored on
        // return or exception.
        let import_scope_idx = sub_compiler.emit_import_scope_region(body);
        let succeed_taker = sub_compiler.emit_succeed_taker_of_body(body);
        // The body's own `use`s bind lexically in it (ADR-8751).
        sub_compiler.enter_lexical_use_block(body);
        // Hoist sub declarations within the closure body
        sub_compiler.mark_lexical_body(body);
        sub_compiler.hoist_sub_decls(body, true);
        // A method body's own routines are frame lexicals, like a sub body's:
        // a closure that captured one as a binding would disqualify it.
        if is_routine && frame_lexicals {
            sub_compiler.note_registered_lexsubs(body);
        } else {
            sub_compiler.note_block_lexsubs(body);
        }
        // ...and the body's typed `my` declarations (see `hoist_typed_var_decls`).
        sub_compiler.hoist_typed_var_decls(body);
        // A sigilless pointy parameter, and the sigilless names a destructured
        // sub-signature declares, shadow a same-named term constant.
        if let Some(term) = term_param {
            sub_compiler.emit_sigilless_readonly(term);
        }
        Self::mark_sigilless_subsig_params(&mut sub_compiler, param_defs);
        sub_compiler.emit_first_phasers(body, true);
        // A block without a statement (`{;}`) answers Nil.
        if !is_routine
            && crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers).is_none()
        {
            sub_compiler.emit_nil_value();
        }
        // If body contains CATCH/CONTROL, wrap in implicit try. compile_try
        // leaves the body's final-expression value on the stack, which is the
        // closure's implicit return value, so keep it (do not Pop).
        if Self::has_catch_or_control(body) {
            // A routine's try region is the routine body itself (see
            // `compile_sub_body_with_deprecation`); a closure's is a block.
            sub_compiler.routine_body_extra_scopes = usize::from(is_routine);
            sub_compiler.next_phaser_scope_is_routine =
                is_routine && Self::has_block_enter_leave_phasers(body);
            sub_compiler.compile_implicit_try(body);
            sub_compiler.finish_routine_value(body);
        } else if Self::has_block_enter_leave_phasers(body) {
            // Body has ENTER/LEAVE/KEEP/UNDO/PRE/POST — wrap in BlockScope
            let idx = sub_compiler.code.emit(OpCode::BlockScope {
                pre_end: 0,
                enter_end: 0,
                body_end: 0,
                keep_start: 0,
                undo_start: 0,
                post_start: 0,
                end: 0,
                is_bare_block: false,
                decont_result: false,
                routine_body: is_routine,
                asks_result: Self::has_keep_or_undo(body),
            });
            sub_compiler.in_routine_entry_phaser = is_routine;
            Self::compile_pre_phasers(&mut sub_compiler, body);
            sub_compiler.code.patch_block_pre_end(idx);
            // A trailing ENTER phaser (ignoring `SetLine` markers) provides the
            // closure's implicit return value (Raku semantics). Capture it in the
            // ENTER section and re-materialize it on the value stack at the end of
            // the body (the closure returns its value via the stack, not the topic).
            let tail = crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers);
            let last_is_enter = matches!(
                tail,
                Some(Stmt::Phaser {
                    kind: PhaserKind::Enter,
                    ..
                })
            );
            let enter_last_idx =
                crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers)
                    .unwrap_or(usize::MAX);
            // The body's plain declarations exist before its ENTER phasers run
            // (`is_enter_hoistable_decl`).
            let closure_has_enter = body.iter().any(|s| {
                matches!(
                    s,
                    Stmt::Phaser {
                        kind: PhaserKind::Enter,
                        ..
                    }
                )
            });
            if closure_has_enter {
                sub_compiler.emit_enter_type_shells(body);
                for stmt in body.iter().filter(|s| Compiler::is_enter_hoistable_decl(s)) {
                    sub_compiler.compile_stmt(stmt);
                }
            }
            // ENTER phasers
            for (i, stmt) in body.iter().enumerate() {
                if let Stmt::Phaser {
                    kind: PhaserKind::Enter,
                    body: ph_body,
                    bare,
                    spans,
                    ..
                } = stmt
                {
                    let at = Self::phaser_block_start(spans.as_deref());
                    let ph_body = &sub_compiler.mark_phaser_state(ph_body, *bare, false, at);
                    if last_is_enter && i == enter_last_idx {
                        sub_compiler.compile_phaser_body_value(ph_body, *bare);
                        sub_compiler.code.emit(OpCode::PushEnterResult);
                    } else {
                        sub_compiler.compile_sunk_phaser_body(ph_body, *bare);
                    }
                }
            }
            sub_compiler.code.patch_block_enter_end(idx);
            sub_compiler.in_routine_entry_phaser = false;
            // Body (excluding phasers)
            let body_stmts: Vec<&Stmt> = body
                .iter()
                .filter(|s| !(closure_has_enter && Compiler::is_enter_hoistable_decl(s)))
                .filter(|s| {
                    !matches!(
                        s,
                        Stmt::Phaser {
                            kind: PhaserKind::Enter
                                | PhaserKind::Leave
                                | PhaserKind::Keep
                                | PhaserKind::Undo
                                | PhaserKind::Pre
                                | PhaserKind::Post,
                            ..
                        }
                    )
                })
                .collect();
            // The value-producing statement is the last non-marker statement;
            // trailing markers must not become the closure's value. A trailing
            // LEAVE/KEEP/UNDO/PRE/POST makes the value Nil, as in rakudo.
            let last_value_idx = if tail.is_some_and(crate::ast::is_nil_valued_tail_phaser) {
                None
            } else {
                crate::ast::last_value_stmt_index(&body_stmts, crate::ast::TailSkip::Markers)
            };
            for (i, stmt) in body_stmts.iter().enumerate() {
                let is_value = !last_is_enter && Some(i) == last_value_idx;
                if is_value && let Stmt::Expr(expr) = stmt {
                    // Tail expression = implicit return -> closure escapes.
                    sub_compiler.with_escape(true, |c| c.compile_routine_tail_expr(expr));
                    continue;
                }
                if is_value && let Stmt::Call { name, args, .. } = stmt {
                    let positional: Option<Vec<Expr>> = args
                        .iter()
                        .map(|arg| match arg {
                            crate::ast::CallArg::Positional(expr) => Some(expr.clone()),
                            _ => None,
                        })
                        .collect();
                    if let Some(positional_args) = positional {
                        sub_compiler.compile_expr(&Expr::Call {
                            name: *name,
                            args: positional_args,
                            listop: false,
                        });
                        continue;
                    }
                }
                if is_value && sub_compiler.compile_tail_builtin_value(stmt) {
                    continue;
                }
                // The same value-position statement forms `compile_routine_body_stmts`
                // reifies for named subs: without these a phaser-carrying method whose
                // tail is an `if`/block/decl compiled as a plain statement and returned
                // Nil (DBDish::Pg's `prepare` ends in `LEAVE {...}; if ... { .new(...) }`).
                if is_value
                    && let Stmt::If {
                        cond,
                        then_branch,
                        else_branch,
                        binding_var,
                        is_statement_modifier,
                        ..
                    } = stmt
                {
                    sub_compiler.compile_routine_tail_if(
                        cond,
                        then_branch,
                        else_branch,
                        binding_var,
                        *is_statement_modifier,
                    );
                    continue;
                }
                if is_value && let Stmt::Block(stmts) = stmt {
                    // See the tail-block site below: phasers must go through a
                    // real `BlockScope` or they are silently dropped.
                    if Self::needs_phaser_block_scope(stmts) {
                        sub_compiler.compile_real_phaser_block_scope(stmts);
                    } else {
                        sub_compiler.compile_routine_tail_block(stmts);
                    }
                    continue;
                }
                if is_value && let crate::ast::sequence!(_) = stmt {
                    // See the `Stmt::SyntheticBlock` arm above -- a parser
                    // wrapper, not a real scope.
                    sub_compiler.compile_sequence_value(stmt);
                    continue;
                }
                if is_value && let Stmt::VarDecl { name, .. } = stmt {
                    sub_compiler.compile_stmt(stmt);
                    sub_compiler.emit_tail_var_stmt_value(stmt, name, false);
                    continue;
                }
                if is_value && sub_compiler.compile_type_decl_value(stmt) {
                    continue;
                }
                if is_value && sub_compiler.tail_is_its_routine(stmt) {
                    sub_compiler.with_escape(true, |c| c.compile_expr_do_stmt(stmt));
                    continue;
                }
                if is_value && let Stmt::Assign { name, .. } = stmt {
                    sub_compiler.compile_stmt(stmt);
                    sub_compiler.emit_tail_var_stmt_value(stmt, name, true);
                    continue;
                }
                // `let`/`temp` is an assignment too — see the twin arm in
                // `compile_routine_body_stmts` (#7646).
                if is_value && matches!(stmt, Stmt::Let { .. } | Stmt::TempMethodAssign { .. }) {
                    sub_compiler.compile_let_stmt_as_value(stmt);
                    continue;
                }
                sub_compiler.compile_routine_stmt(stmt, is_value);
            }
            if last_is_enter {
                sub_compiler.code.emit(OpCode::LoadEnterResult);
            } else if last_value_idx.is_none() {
                // No value-producing statement (phaser-only closure body): the
                // implicit return is Nil.
                sub_compiler.emit_nil_value();
            }
            sub_compiler.finish_routine_value(body);
            sub_compiler.code.patch_block_body_end(idx);
            sub_compiler.code.patch_block_keep_start(idx);
            sub_compiler.compile_exit_phasers(body, PhaserKind::Keep);
            sub_compiler.code.patch_block_undo_start(idx);
            sub_compiler.compile_exit_phasers(body, PhaserKind::Undo);
            sub_compiler.code.patch_block_post_start(idx);
            Self::compile_post_phasers(&mut sub_compiler, body);
            sub_compiler.code.patch_loop_end(idx);
        } else {
            // Compile body; last Stmt::Expr leaves value on stack (implicit return)
            for (i, stmt) in body.iter().enumerate() {
                let is_last = i == body.len() - 1;
                if is_last {
                    let stmt = self.strip_tail_labels(stmt);
                    match stmt {
                        Stmt::Expr(expr) => {
                            // Tail expression = implicit return -> closure escapes.
                            sub_compiler.with_escape(true, |c| c.compile_routine_tail_expr(expr));
                            continue;
                        }
                        // A tail statement-call must keep its value on the
                        // stack as the body's implicit return:
                        // `compile_tail_stmt_call_value` compiles the
                        // expression form's call, where a plain
                        // `sub_compiler.compile_stmt(stmt)` would sink the
                        // value and return Nil instead
                        // (t/tail-stmt-call-named-value.t's role-method case).
                        Stmt::Call { name, args, .. } => {
                            sub_compiler.compile_tail_stmt_call_value(*name, args);
                            continue;
                        }
                        Stmt::If {
                            cond,
                            then_branch,
                            else_branch,
                            binding_var,
                            is_statement_modifier,
                            ..
                        } => {
                            sub_compiler.compile_routine_tail_if(
                                cond,
                                then_branch,
                                else_branch,
                                binding_var,
                                *is_statement_modifier,
                            );
                            continue;
                        }
                        Stmt::Block(stmts) | crate::ast::sequence!(stmts) => {
                            // ADR-0048 D3/D6: see the matching tail-block site in
                            // `compiler/mod.rs` -- a tail bare `{ ... }` statement
                            // is a Block invoked with zero arguments, so it gets
                            // raku's "Too few positionals passed" instead of the
                            // retired ad-hoc bare-nested-block string.
                            if matches!(stmt, Stmt::Block(_))
                                && sub_compiler
                                    .emit_inlined_body_placeholder_binds(stmts, ArgSupply::None)
                            {
                                // fatal: the block never runs
                            } else if Self::needs_phaser_block_scope(stmts) {
                                // A tail block carrying ENTER/LEAVE/KEEP/UNDO/PRE/POST
                                // must run them through a real `BlockScope` -- inlining
                                // (below) drops the phasers entirely, so a closure
                                // ending in `{ ...; LEAVE cleanup() }` never cleaned up.
                                // Mirrors the mainline tail-block site in
                                // `compiler/mod.rs`.
                                if matches!(stmt, Stmt::Block(_)) {
                                    sub_compiler.compile_real_phaser_block_scope(stmts);
                                } else {
                                    sub_compiler.compile_unhoisted_phaser_block(
                                        stmts,
                                        PhaserBlockResult::Push,
                                    );
                                }
                            } else if matches!(stmt, crate::ast::sequence!(_)) {
                                // A parser wrapper, not a real scope -- see
                                // `compile_synthetic_block_inline`.
                                sub_compiler.compile_sequence_value(stmt);
                            } else {
                                sub_compiler.compile_routine_tail_block(stmts);
                            }
                            continue;
                        }
                        Stmt::VarDecl { name, .. } => {
                            sub_compiler.compile_stmt(stmt);
                            sub_compiler.emit_tail_var_stmt_value(stmt, name, false);
                            continue;
                        }
                        s if sub_compiler.compile_type_decl_value(s) => continue,
                        s if sub_compiler.tail_is_its_routine(s) => {
                            sub_compiler.with_escape(true, |c| c.compile_expr_do_stmt(s));
                            continue;
                        }
                        Stmt::Assign { name, .. } => {
                            sub_compiler.compile_stmt(stmt);
                            sub_compiler.emit_tail_var_stmt_value(stmt, name, true);
                            continue;
                        }
                        // `let`/`temp` is an assignment too — see the twin arm
                        // in `compile_routine_body_stmts` (#7646).
                        Stmt::Let { .. } | Stmt::TempMethodAssign { .. } => {
                            sub_compiler.compile_let_stmt_as_value(stmt);
                            continue;
                        }
                        Stmt::Say(_)
                        | Stmt::Put(_)
                        | Stmt::Print(_)
                        | Stmt::Note(_)
                        | Stmt::Take(..) => {
                            sub_compiler.compile_tail_builtin_value(stmt);
                            continue;
                        }
                        // What a `.resume` makes of the `die`: `Nil`.
                        Stmt::Die(_) => {
                            sub_compiler.compile_tail_stmt_value(stmt);
                            continue;
                        }
                        _ => {}
                    }
                }
                sub_compiler.compile_routine_stmt(stmt, is_last);
            }
            sub_compiler.finish_routine_value(body);
        }
        if let Some(idx) = routine_scope_idx {
            sub_compiler.code.patch_routine_scope_end(idx);
        }
        sub_compiler.close_succeed_taker(succeed_taker);
        if let Some(idx) = import_scope_idx {
            sub_compiler.code.patch_import_scope_end(idx);
        }
        if let Some(idx) = own_match_var {
            sub_compiler.code.patch_own_match_var_body_end(idx);
        }
        // ADR-0113: before the chunk is finalized and before the imported
        // table below is renamed, exactly where `compile_sub_body` runs it.
        if frame_lexicals {
            sub_compiler.resolve_frame_lexical_routines(body);
        }
        sub_compiler.resolve_closures_naming_inner_routines();
        // Transfer any compiled functions from the closure to the parent while
        // preserving the declaration-plan references into the imported table.
        // The imported (post-remap) snapshot is this closure's own nested-sub
        // table — attach it to the closure body itself
        // (`CompiledCode::compiled_fns`) so a `SubData` built from this code at
        // runtime can resolve its nested subs' `RegisterSub` opcodes even when
        // invoked through a foreign `CompiledFns` context (e.g. a captured
        // block called from a different compilation unit's compiled code, the
        // gap identified in
        // `todo/deep/c6e-legacy-body-drop-blocked-by-gate-rejected-shapes.md`,
        // ADR-0019 C6e-3c).
        let own_compiled_fns = self.import_compiled_functions(
            &mut sub_compiler.code,
            std::mem::take(&mut sub_compiler.compiled_functions),
        );
        sub_compiler.code.compiled_fns =
            (!own_compiled_fns.is_empty()).then(|| std::sync::Arc::new(own_compiled_fns));
        sub_compiler.code.is_routine = is_routine;
        // ADR-0050: record the definition-site classification for callback
        // compilers such as the inline map/grep loop.
        sub_compiler.code.lexically_in_routine = sub_compiler.return_lexically_in_routine();
        sub_compiler.code.fatalize_calls = sub_compiler.fatalize_calls;
        sub_compiler.code.succeed_passes_through = !Self::body_has_toplevel_when(body);
        // The line the code starts on: the arrow's, which the parser puts at the
        // head of a pointy block's body, or the first statement's. The
        // enclosing statement's when the body has none.
        let first_line = body.iter().find_map(|stmt| match stmt {
            Stmt::SetLine(line, _) => Some(*line),
            _ => None,
        });
        sub_compiler.code.source_line = first_line
            .or(sub_compiler.last_source_line)
            .or(self.last_source_line);
        sub_compiler.bake_static_views_closing(0);
        sub_compiler.note_routines_naming_lexicals();
        sub_compiler.code.compute_needs_env_sync();
        // A parameter DEFAULT or `where` constraint is evaluated from the
        // `ParamDef` AST at call time and never compiles into these ops, so
        // `compute_free_vars` (which just ran, inside `compute_needs_env_sync`)
        // cannot see the outer lexicals it reads. Fold them in before the
        // capture set is consumed by `compute_upvalues` below and by
        // `add_closure_code_baked`'s parent-slot bake.
        self.fold_decl_time_param_captures(&mut sub_compiler.code, param_defs);
        // A closure in a routine reads the routine's lexicals ahead of the
        // module's same-named file-scope ones, as a nested `sub` does (#17466).
        sub_compiler.record_routine_scoped_free();
        sub_compiler.code.constants_over_terms = sub_compiler.constants_over_terms();
        sub_compiler.record_type_term_reads();
        // Promote read-only plain-lexical free variables to index-based upvalues.
        // Closure-only (this path compiles anonymous closures/blocks); named subs
        // and the top-level program never get an upvalue array at runtime.
        // Sub-signature capture params (`|c(Str $x)`) bind at call time but read
        // via GetGlobal, so they look free — exclude them so they are NOT
        // upvalue-promoted (they must read the runtime-bound env value).
        let mut runtime_bound: std::collections::HashSet<crate::symbol::Symbol> =
            std::collections::HashSet::new();
        for pd in param_defs {
            let mut names: std::collections::HashSet<String> = std::collections::HashSet::new();
            crate::compile_shared::collect_sub_signature_names(&pd.sub_signature, &mut names);
            for n in names {
                let bare = n.trim_start_matches(['$', '@', '%', '&']);
                runtime_bound.insert(crate::symbol::Symbol::intern(bare));
                runtime_bound.insert(crate::symbol::Symbol::intern(&n));
            }
        }
        // A role's type parameters are bound when the role method runs.
        for name in &sub_compiler.role_type_param_names {
            runtime_bound.insert(crate::symbol::Symbol::intern(name));
            runtime_bound.insert(crate::symbol::Symbol::intern(
                name.trim_start_matches(['$', '@', '%', '&']),
            ));
        }
        // An aggregate whose declaration's initializer is being compiled is
        // stored AFTER this closure is created: an upvalue snapshot would keep
        // the pre-store container (#15387).
        for name in &sub_compiler.decl_initializer_aggregates {
            runtime_bound.insert(crate::symbol::Symbol::intern(name));
        }
        sub_compiler.code.compute_upvalues(&runtime_bound);
        // ... nor captured by value at all: the closure reads the declared
        // container by name, which is what a name `compute_free_vars` does not
        // consider capturable (`@H`) already does (#15387).
        if !sub_compiler.decl_initializer_aggregates.is_empty() {
            let skipped: Vec<crate::symbol::Symbol> = sub_compiler
                .decl_initializer_aggregates
                .iter()
                .map(|n| crate::symbol::Symbol::intern(n))
                .collect();
            sub_compiler
                .code
                .free_var_syms
                .retain(|sym| !skipped.contains(sym));
        }
        // See the twin call in `compile_sub_body` (#10827).
        self.absorb_outer_captures(&sub_compiler.code);
        // A `samewith` in a block re-dispatches the routine the block is in
        // (`&?ROUTINE`), so that routine must take a call path that pushes
        // its dispatch context, as one that calls `samewith` itself does
        // (#20311). A routine literal's `samewith` is its own.
        if !is_routine && sub_compiler.code.uses_samewith {
            self.code.uses_samewith = true;
        }
        sub_compiler.code.package = Some(sub_compiler.compile_time_package_sym());
        // As a named sub's: the light closure call admits a user-typed
        // parameter's argument from the cache.
        sub_compiler.code.param_types_capture_free =
            sub_compiler.param_types_capture_free(param_defs);
        sub_compiler.code
    }
}

/// The plain (non-`rw`/`raw`/`copy`) scalar parameters of a Block body, whose
/// bare tail reads the value rather than handing out a container
/// (`Compiler::block_value_params`).
// Cost: O(p), p = the block's parameters.
pub fn block_value_param_names(
    params: &[String],
    param_defs: &[crate::ast::ParamDef],
) -> std::collections::HashSet<String> {
    let mut names: std::collections::HashSet<String> = param_defs
        .iter()
        .filter(|pd| {
            !pd.name.is_empty()
                && !pd.sigilless
                && !pd.slurpy
                && !pd.double_slurpy
                && !pd.name.starts_with(['@', '%', '&'])
                && !pd
                    .traits
                    .iter()
                    .any(|t| matches!(t.as_str(), "rw" | "raw" | "copy"))
        })
        .map(|pd| pd.name.clone())
        .collect();
    // A parameter with no `ParamDef` (a placeholder / simple pointy
    // parameter) has no traits: it is a plain value parameter.
    for p in params {
        if !param_defs.iter().any(|pd| &pd.name == p) {
            names.insert(p.trim_start_matches('$').to_string());
        }
    }
    names
}

/// What tells a candidate of a multi from the others of its name: its whole
/// signature, the same in every compilation of one declaration.
// Cost: O(n) in the size of the parameter ASTs.
/// What [`CompiledCode::single_clone`] holds for the `multi` candidate whose
/// `state` scope is `scope`: the same for every compile of the declaration,
/// and another for a declaration of the same signature elsewhere. The parts of
/// it that a `state` variable's key has are taken from there.
// Cost: O(n), n = size of `body`'s AST.
fn single_clone_id(scope: &str, body: &[Stmt]) -> u64 {
    let unit = mutsu_syntax::compile_session::state_key(
        scope,
        "",
        0,
        crate::ast::var_marks::DeclSite {
            at: 0,
            worries: false,
        },
    );
    unit.with_str(|unit| crate::ast::stable_hash::stable_hash(&(unit, body)))
        .max(1)
}

fn signature_identity(param_defs: &[crate::ast::ParamDef]) -> u64 {
    crate::ast::stable_hash::stable_hash(param_defs)
}
