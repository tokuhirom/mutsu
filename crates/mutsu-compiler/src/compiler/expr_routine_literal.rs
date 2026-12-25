use super::*;
use crate::symbol::Symbol;

/// Find expression-position declarations inside a synthesized WhateverCode.
/// The generated callable is transparent for lexical scoping, while explicit
/// source closures/blocks remain boundaries of their own.
// Cost: O(n), n = size of `body` outside nested scopes.
pub(super) fn collect_whatever_expr_decls(
    body: &[Stmt],
    out: &mut std::collections::HashSet<String>,
) {
    struct DeclScan<'a> {
        out: &'a mut std::collections::HashSet<String>,
    }
    impl<'ast> crate::ast_visit::Visit<'ast> for DeclScan<'_> {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if let Stmt::VarDecl { name, is_our, .. } = stmt
                && !*is_our
            {
                self.out.insert(name.clone());
            }
            crate::ast::scope_scan::walk_stmt_own_scope(self, stmt);
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if !crate::ast::scope_scan::opens_own_scope(expr) {
                crate::ast_visit::walk_expr(self, expr);
            }
        }
    }
    let mut scan = DeclScan { out };
    // A WhateverCode body is the curried expression; its statements are only
    // that expression and line markers.
    for stmt in body {
        if let Stmt::Expr(e) = stmt {
            crate::ast_visit::Visit::visit_expr(&mut scan, e);
        }
    }
}

/// The implicit slurpies an expression reads before its first block.
#[derive(Default)]
struct LeadingSlurpyReads {
    array: bool,
    hash: bool,
    block_seen: bool,
}

impl<'ast> crate::ast_visit::Visit<'ast> for LeadingSlurpyReads {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.block_seen {
            crate::ast::walk_stmt_placeholder_scope(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.block_seen {
            return;
        }
        if crate::ast::scope_scan::opens_own_scope(expr) && !crate::ast::is_blockless_prefix(expr) {
            self.block_seen = true;
            return;
        }
        crate::ast_visit::walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
        match kind {
            _ if self.block_seen => {}
            // The target of an assignment comes with its sigil.
            _ if name == "@_" => self.array = true,
            _ if name == "%_" => self.hash = true,
            _ if name != "_" => {}
            crate::ast_visit::NameKind::ArrayVar => self.array = true,
            crate::ast_visit::NameKind::HashVar => self.hash = true,
            _ => {}
        }
    }
}

/// The `@_` around a block that runs inline and declares its own.
pub(super) struct OuterArgsState {
    saved: u32,
    own: bool,
    enclosing: bool,
    slot: Option<u32>,
}

impl Compiler {
    /// Whether `name` is an implicit-slurpy spelling (`@_` / `%_`) that an
    /// enclosing scope declares as a lexical -- `sub f(*%_) { { %_ } }` -- so a
    /// nested block reads that variable instead of taking it as a placeholder.
    fn implicit_slurpy_is_outer_lexical(&self, name: &str) -> bool {
        matches!(name, "@_" | "%_")
            && (self.local_map.contains_key(name) || self.enclosing_local_names.contains(name))
    }

    /// [`Self::implicit_slurpy_is_outer_lexical`] for a block that could take
    /// `name` as its own implicit slurpy. An enclosing block that itself gets
    /// the slurpy implicitly declares it at its first read: in
    /// `{ my &b = { @_[0] = 3 }; b($v); @_ }` the inner block has its own
    /// array, in `{ @_; { @_ }() }` it reads the outer one.
    // Cost: O(1), two name lookups.
    pub(super) fn implicit_slurpy_is_declared_outside(&self, name: &str) -> bool {
        let (own, enclosing) = if name == "@_" {
            (self.implicit_underscore, self.enclosing_underscore_implicit)
        } else {
            (
                self.implicit_named_underscore,
                self.enclosing_named_underscore_implicit,
            )
        };
        let implicit = if self.local_map.contains_key(name) {
            own
        } else {
            enclosing
        };
        !implicit && self.implicit_slurpy_is_outer_lexical(name)
    }

    /// Record that `expr` reads this code's implicit `@_` / `%_`, before the
    /// first block in it: what follows a block is noted when it is compiled.
    // Cost: O(n), n = size of `expr` outside blocks, while the first read of
    // an implicit slurpy is still to come.
    pub(super) fn note_implicit_slurpy_read(&mut self, expr: &Expr) {
        if !self.implicit_underscore && !self.implicit_named_underscore {
            return;
        }
        let mut reads = LeadingSlurpyReads::default();
        crate::ast_visit::Visit::visit_expr(&mut reads, expr);
        self.implicit_underscore &= !reads.array;
        self.implicit_named_underscore &= !reads.hash;
    }

    /// [`Self::note_implicit_slurpy_read`] for the statement of a prefix.
    // Cost: O(n), n = size of `stmts`.
    pub(super) fn note_implicit_slurpy_reads(&mut self, stmts: &[Stmt]) {
        let mut reads = LeadingSlurpyReads::default();
        for stmt in stmts {
            crate::ast_visit::Visit::visit_stmt(&mut reads, stmt);
        }
        self.implicit_underscore &= !reads.array;
        self.implicit_named_underscore &= !reads.hash;
    }

    /// Whether the placeholder `ph` a block without a signature of its own
    /// reads is a variable around it: the `*%_` of a method, or a `@_` / `%_`
    /// an enclosing routine or block declares.
    // Cost: O(1).
    pub(super) fn placeholder_is_outer_slurpy(&self, ph: &str) -> bool {
        (self.lexically_in_method || self.outer_named_args) && ph == "%_"
            || self.implicit_slurpy_is_declared_outside(ph)
    }

    /// Whether `pd`, a parameter made for the `@_` / `%_` a block reads, stands
    /// for a variable around the block.
    // Cost: O(1).
    fn is_outer_legacy_slurpy(&self, pd: &crate::ast::ParamDef) -> bool {
        matches!(pd.name.as_str(), "@_" | "%_")
            && pd.slurpy
            && pd.block_param
            && self.placeholder_is_outer_slurpy(&pd.name)
    }

    /// Whether the block of an `if cond { ... }` takes the condition as its
    /// own `@_`, rather than reading the `@_` around it.
    // Cost: O(n), n = size of the condition and the branch.
    pub(super) fn branch_takes_own_args(&mut self, cond: &Expr, branch: &[Stmt]) -> bool {
        self.note_implicit_slurpy_read(cond);
        self.block_takes_own_args(branch)
    }

    /// Whether a block with this `body` declares an `@_` of its own.
    // Cost: O(n), n = size of the body's own placeholder scope.
    pub(super) fn block_takes_own_args(&self, body: &[Stmt]) -> bool {
        crate::ast::implicit_args::auto_signature_uses(body).0
            && !self.implicit_slurpy_is_declared_outside("@_")
    }

    /// Compile a `given` whose block takes the topic as its `@_`: the topic is
    /// bound where the block's placeholders are ([`Self::emit_given_args`]).
    /// The block leaves `$_` alone, as one with a signature does.
    /// False when the block takes none, and nothing is emitted.
    // Cost: O(n), n = size of the body (copied when it takes the topic), plus
    // `compile`.
    pub(super) fn given_with_own_args(
        &mut self,
        topic: &Expr,
        body: &[Stmt],
        is_statement_modifier: bool,
        compile: impl FnOnce(&mut Self, &Stmt),
    ) -> bool {
        if is_statement_modifier
            || self.given_binds_args
            || !self.branch_takes_own_args(topic, body)
        {
            return false;
        }
        let mut own_body = Vec::with_capacity(body.len() + 1);
        own_body.push(crate::rakuast::pointy_bind::hidden_topic_arg());
        own_body.extend_from_slice(body);
        let given = Stmt::Given {
            topic: topic.clone(),
            body: own_body,
            is_statement_modifier,
            with_kind: None,
        };
        let outer = self.begin_own_args();
        self.given_binds_args = true;
        compile(self, &given);
        self.given_binds_args = false;
        self.end_own_args(outer);
        true
    }

    /// Whether the block of a `when` has an `@_` of its own, which `body` does
    /// not declare yet.
    // Cost: O(n), n = size of the condition and the body.
    pub(super) fn when_takes_own_args(&mut self, cond: &Expr, body: &[Stmt]) -> bool {
        !matches!(body.first(), Some(Stmt::VarDecl { name, .. }) if name == "@_")
            && self.branch_takes_own_args(cond, body)
    }

    /// Compile a `when` whose block has an `@_` of its own: the block is called
    /// without arguments, so it is a declaration of an empty one (#24108), which
    /// is gone however the clause is left.
    // Cost: O(n), n = size of the body (copied), plus its compilation.
    pub(super) fn compile_when_with_own_args(&mut self, cond: &Expr, body: &[Stmt]) {
        let mut own_body = Vec::with_capacity(body.len() + 1);
        own_body.push(Self::plain_var_decl(
            "@_".to_string(),
            Expr::BracketArray(Vec::new(), false),
        ));
        own_body.extend_from_slice(body);
        let when = Stmt::When {
            cond: cond.clone(),
            body: own_body,
            is_statement_modifier: false,
        };
        self.with_own_args(|c| c.compile_stmt(&when));
    }

    /// Bind the `@_` of a `given` block to a copy of the topic on the stack.
    /// Whether the block has one.
    // Cost: O(1).
    pub(super) fn emit_given_args(&mut self, topic: &Expr) -> bool {
        let binds = std::mem::take(&mut self.given_binds_args);
        if binds {
            self.code.emit(OpCode::Dup);
            self.emit_block_args_bind(topic);
        }
        binds
    }

    /// Declare the `@_` of a block that runs inline. The code that binds it
    /// comes next, and [`Self::end_own_args`] after the block. Blocks in it
    /// find the name declared, and read this `@_` once the block has.
    // Cost: O(1) to emit.
    pub(super) fn begin_own_args(&mut self) -> OuterArgsState {
        // Keeping the enclosing `@_` reads it, which is no read of the program.
        let own = self.implicit_underscore;
        let saved = self.emit_args_save();
        self.implicit_underscore = true;
        let outer = OuterArgsState {
            saved,
            own,
            enclosing: std::mem::replace(&mut self.enclosing_underscore_implicit, true),
            slot: self.local_map.get("@_").copied(),
        };
        self.alloc_fresh_local("@_");
        outer
    }

    /// The block that has just bound its `@_` was made one `do` block, for the
    /// scope of its declarations: the reads in there are its own.
    // Cost: O(1).
    pub(super) fn note_wrapped_block_args(&mut self, branch: &[Stmt]) {
        if matches!(branch, [Stmt::Expr(Expr::DoBlock { .. })]) {
            self.implicit_underscore = false;
        }
    }

    /// Put back what [`Self::begin_own_args`] kept.
    // Cost: O(1) to emit.
    pub(super) fn end_own_args(&mut self, outer: OuterArgsState) {
        self.implicit_underscore = outer.own;
        self.enclosing_underscore_implicit = outer.enclosing;
        self.restore_args_slot(outer.slot);
        self.emit_if_args_restore(outer.saved);
    }

    /// Name the `@_` slot of the enclosing code again, or none: the `@_` of a
    /// block is not visible after it.
    // Cost: O(1).
    fn restore_args_slot(&mut self, slot: Option<u32>) {
        match slot {
            Some(slot) => {
                self.local_map.insert("@_".to_string(), slot);
            }
            None => {
                self.local_map.remove("@_");
            }
        }
    }

    /// Compile `body` as code that declares an `@_` of its own: a block in it
    /// that comes before the first read takes another one.
    // Cost: that of `body`.
    pub(super) fn with_own_args<R>(&mut self, body: impl FnOnce(&mut Self) -> R) -> R {
        let own = std::mem::replace(&mut self.implicit_underscore, true);
        let enclosing = std::mem::replace(&mut self.enclosing_underscore_implicit, true);
        let slot = self.local_map.get("@_").copied();
        let result = body(self);
        self.restore_args_slot(slot);
        self.implicit_underscore = own;
        self.enclosing_underscore_implicit = enclosing;
        result
    }

    /// Compile AnonSubParams expression.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_expr_anon_sub_params(
        &mut self,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        return_type: &Option<String>,
        body: &[Stmt],
        is_rw: bool,
        is_raw: bool,
        custom_traits: &[(String, Option<crate::ast::Expr>)],
        is_whatever_code: bool,
        declarator: crate::ast::RoutineDeclarator,
        routine_name: Symbol,
        prototype: Option<Symbol>,
    ) {
        // Taken first: compiling the body may compile other WhateverCodes.
        let wc_source = self.pending_wc_source.take().filter(|_| is_whatever_code);
        // A parameter type naming a `constant` alias is its target, as in a
        // sub's signature (`param_defs_with_type_aliases_resolved`, #13728).
        let resolved_defs = self.param_defs_with_type_aliases_resolved(param_defs);
        let param_defs = resolved_defs.as_deref().unwrap_or(param_defs);
        let method_literal = matches!(
            declarator,
            crate::ast::RoutineDeclarator::Method | crate::ast::RoutineDeclarator::Submethod
        );
        let method_defs;
        let method_params;
        let mut has_method_hash = false;
        let (params, param_defs) = if method_literal {
            method_defs = crate::method_signature_shared::effective_method_param_defs(
                param_defs,
                self.static_class_hidden,
            );
            has_method_hash = method_defs.len() > param_defs.len();
            method_params = method_defs
                .iter()
                .map(|pd| pd.name.clone())
                .collect::<Vec<_>>();
            (method_params.as_slice(), method_defs.as_slice())
        } else {
            (params, param_defs)
        };
        let declarator_doc = self.pending_declarator_doc.take().map(std::sync::Arc::new);
        // The parser synthesizes `*%_` for a signature-less block that reads
        // `%_`. Inside a method, however, an ordinary nested block captures
        // the method's implicit `%_`; it does not shadow it with a new empty
        // hash. RakuAST lowering resolves the same method binding; an unbound
        // placeholder keeps `block_param` false, while a read resolved to the
        // method's hash follows this inferred-parameter capture path.
        if declarator == crate::ast::RoutineDeclarator::Block
            && self.lexically_in_method
            && params.len() == 1
            && params[0] == "%_"
            && param_defs.len() == 1
            && param_defs[0].name == "%_"
            && param_defs[0].slurpy
            && param_defs[0].block_param
            && crate::ast::body_reads_args_hash(body)
        {
            let saved = self.capture_enclosing_method_named_args;
            self.capture_enclosing_method_named_args = true;
            self.compile_expr_anon_sub(body, false, true);
            self.capture_enclosing_method_named_args = saved;
            return;
        }
        // Likewise outside a method: the parser synthesizes `*@_`/`*%_` for a
        // block that reads `@_`/`%_`, but when an enclosing scope declares that
        // name (`sub f(@a, *%_) { @a.map({ to-json $_, |%_ }) }`) the block
        // reads the outer lexical and keeps the default `$_` signature, as in
        // rakudo -- it is not a placeholder at all (JSON::Fast::Hyper).
        if declarator == crate::ast::RoutineDeclarator::Block
            && !params.is_empty()
            && params.len() == param_defs.len()
            && param_defs.iter().all(|pd| self.is_outer_legacy_slurpy(pd))
        {
            self.compile_expr_anon_sub(body, false, true);
            return;
        }
        // Beside a placeholder (`{ $^a ~ @_ }`) only the other parameters stay.
        let own;
        let (params, param_defs) = if declarator == crate::ast::RoutineDeclarator::Block
            && params.len() == param_defs.len()
            && param_defs.iter().any(|pd| self.is_outer_legacy_slurpy(pd))
        {
            own = params
                .iter()
                .zip(param_defs)
                .filter(|(_, pd)| !self.is_outer_legacy_slurpy(pd))
                .map(|(name, pd)| (name.clone(), pd.clone()))
                .unzip::<_, _, Vec<_>, Vec<_>>();
            (own.0.as_slice(), own.1.as_slice())
        } else {
            (params, param_defs)
        };
        // Validate for placeholder conflicts
        if let Some(err_val) = self.check_placeholder_conflicts(params, body, None) {
            let idx = self.code.add_constant(err_val);
            self.code.emit(OpCode::LoadConst(idx));
            self.code.emit(OpCode::Die {
                user_throw: false,
                list_arg: false,
            });
            return;
        }
        // Placeholders cannot appear in blocks/subs with explicit signatures.
        // A WhateverCode is exempt: it was synthesized from `*` and owns only its
        // `*`-derived params, so a `$^name` in its body (e.g. the `$^namespace` in
        // `{ ... $^namespace ~ * => * }`) is a free variable belonging to the
        // enclosing explicit block, not an override of the WhateverCode's own
        // signature.
        if !is_whatever_code {
            let is_placeholder_param = |p: &str| {
                let name = p
                    .strip_prefix('&')
                    .or_else(|| p.strip_prefix('@'))
                    .or_else(|| p.strip_prefix('%'))
                    .unwrap_or(p);
                name.starts_with('^') || name.starts_with(':')
            };
            let has_explicit_sig =
                params.is_empty() || params.iter().all(|p| !is_placeholder_param(p));
            // Only placeholders belonging to THIS block conflict with its
            // signature. A nested block owns the placeholders written inside it
            // (`-> $b, $i { ({ $^a + $^b }, { $^a * $^b })[$i](1, 2) }` is legal),
            // so the scan must stop at every nested `{}` — the deep
            // `collect_placeholders` used to report the inner block's own `$^a`
            // as an override of the outer signature. This is the same collector
            // the `sub` declaration check uses (`placeholder_overrides_signature_error`),
            // so — as there — the implicit slurpies it reports (`@_` / `%_`) are
            // legal when explicitly declared as parameters (`-> @_ { … @_ }`).
            let declared: std::collections::HashSet<&str> =
                params.iter().map(String::as_str).collect();
            let body_placeholders: Vec<String> = crate::ast::collect_unattached_placeholders(body)
                .into_iter()
                .filter(|ph| !declared.contains(ph.as_str()))
                .filter(|ph| !self.implicit_slurpy_is_outer_lexical(ph))
                .collect();
            if has_explicit_sig && !body_placeholders.is_empty() {
                // `collect_unattached_placeholders` already returns display names
                // (`$^x`, `@_`).
                let err = super::control_block_placeholder::signature_placeholder_error(
                    &body_placeholders[0],
                );
                let idx = self.code.add_constant(err);
                self.code.emit(OpCode::LoadConst(idx));
                self.code.emit(OpCode::Die {
                    user_throw: false,
                    list_arg: false,
                });
                return;
            }
        }
        // Compile-time check: assignment to native-typed read-only params
        if let Some(err_val) = Self::check_native_readonly_param_assignment(param_defs, body) {
            let idx = self.code.add_constant(err_val);
            self.code.emit(OpCode::LoadConst(idx));
            self.code.emit(OpCode::Die {
                user_throw: false,
                list_arg: false,
            });
            return;
        }
        // Check if this is a pointy block (-> { }) vs an anonymous routine.
        //
        // `declarator` is the source spelling the parser recorded: a routine
        // spelling only when `sub`, `method` or `submethod` was actually
        // written. Every other closure that lands on this node -- a pointy
        // block, a PLACEHOLDER block (`{ $^a }`) -- is a `Block` in raku, so it
        // must take the block path: `Mu`-typed params, no `return` boundary,
        // and a `Block` gist (`-> $a { ... }`, not `sub ($^a) { ... }`). A
        // `method (...) { }` literal is NOT one of them: raku makes it a
        // `Method`, which is a `Routine` — `return` returns from it and
        // `.^name` answers `Method`.
        //
        // Every construction site records the spelling (the synthesized
        // closures record `Block`), so no body-shape guess is needed: a
        // routine's body starts with a `SetLine` marker as any multi-line
        // block's does (#13627).
        let is_pointy = !declarator.is_routine();
        // Block params have Mu (not Any) as their implicit nominal type;
        // mark them here so an unpassed untyped optional seeds Mu.
        let marked_defs: Vec<crate::ast::ParamDef>;
        let param_defs: &[crate::ast::ParamDef] = if is_pointy {
            marked_defs = param_defs
                .iter()
                .map(|pd| {
                    let mut pd = pd.clone();
                    pd.mark_block_param();
                    pd
                })
                .collect();
            &marked_defs
        } else {
            param_defs
        };
        // Pointy blocks are NOT routine boundaries for `return`.
        let mut promoted_decls = std::collections::HashSet::new();
        if is_whatever_code {
            collect_whatever_expr_decls(body, &mut promoted_decls);
        }
        let mut promoted_decls: Vec<String> = promoted_decls
            .into_iter()
            .filter(|name| {
                self.local_map.contains_key(name) || self.enclosing_local_names.contains(name)
            })
            .collect();
        promoted_decls.sort();
        for name in &promoted_decls {
            let slot = self.declare_local(name);
            self.record_block_decl(name);
            self.code.emit(OpCode::LoadNil);
            self.code.emit(OpCode::MarkVarDeclContext);
            self.code.emit(OpCode::SetLocal(slot));
        }
        let saved_method_context = self.lexically_in_method;
        self.lexically_in_method |= method_literal;
        self.next_body_has_method_hash = has_method_hash;
        self.next_body_is_pointy = declarator == crate::ast::RoutineDeclarator::PointyBlock;
        let mut compiled = if is_pointy {
            self.compile_closure_body(params, param_defs, body)
        } else if is_whatever_code {
            self.compile_closure_body_with_promoted_decls(params, param_defs, body, &promoted_decls)
        } else {
            // An anonymous `sub (...) is rw`/`is raw { ... }` hands out its
            // tail's container (ADR-0059 Slice 2); a pointy block's `is_rw` is
            // a loop-parameter trait and does not reach here.
            self.compile_routine_closure_body(params, param_defs, body, is_rw || is_raw)
        };
        self.lexically_in_method = saved_method_context;
        if is_pointy {
            compiled.is_pointy_block = true;
        }
        compiled.is_whatever_code = is_whatever_code;
        compiled.whatever_source = wc_source.map(Into::into);
        // `is hidden-from-backtrace` is written into the body's trait record.
        let compiled_hidden = body.iter().any(|stmt| {
            matches!(stmt, Stmt::Ast(node) if matches!(
                node.as_ref(),
                crate::ast::parsed::ParsedStmt::RoutineTraits(traits)
                    if traits.iter().any(|t| matches!(
                        t,
                        crate::ast::routine_trait::RoutineTrait::Is { name, .. }
                            if name == "hidden-from-backtrace"
                    ))
            ))
        });
        compiled.is_hidden_from_backtrace = compiled_hidden;
        compiled.declarator_doc = declarator_doc;
        let esc = self.escaping_position;
        let cc_idx = self.add_closure_code_baked(compiled, esc);
        let idx = self.code.add_stmt(Stmt::SubDecl {
            is_hidden_from_backtrace: compiled_hidden,
            spans: Default::default(),
            name: routine_name,
            name_expr: None,
            params: params.to_vec(),
            param_defs: param_defs.to_vec(),
            return_type: return_type.clone(),
            associativity: None,
            precedence_trait: None,
            signature_alternates: Vec::new(),
            body: body.to_vec(),
            multi: false,
            is_rw,
            is_raw,
            is_export: false,
            export_tags: Vec::new(),
            is_test_assertion: false,
            supersede: false,
            scope: crate::ast::SubScope::My,
            custom_traits: custom_traits.to_vec(),
        });
        self.code.emit(OpCode::MakeAnonSubParams(
            idx,
            Some(cc_idx),
            is_whatever_code,
            prototype,
            // A `method`/`submethod` literal is a Routine like a `sub`, but it
            // reports its own type: the closure-building opcode installs the
            // declarator's `__mutsu_callable_type` in the captured environment.
            declarator,
        ));
    }
}
