use super::*;
use crate::ast::{ControlFlowKind, TakeKind};

/// The loop whose phasers [`Compiler::expand_loop_phasers`] lowers.
#[derive(Clone, Copy)]
pub(super) enum PhasedLoop {
    /// A `for`; `owns_topic`: its body has a `$_` of its own.
    For { owns_topic: bool },
    /// A `while`, `until`, `repeat` or C-style `loop`.
    Conditional,
}

impl Compiler {
    /// Whether `body` applies the traits of a variable
    /// (`begin_prologue::lift_unit_var_traits`): it holds a `Stmt::VarTrait`
    /// step, possibly inside the blocks the lifter wrapped it in.
    // Cost: O(n), n = size of `body`'s AST.
    pub(super) fn is_var_trait_application(body: &[Stmt]) -> bool {
        use crate::ast_visit::Visit;
        struct Finder(bool);
        impl<'ast> Visit<'ast> for Finder {
            fn visit_stmt(&mut self, stmt: &'ast Stmt) {
                if matches!(stmt, Stmt::VarTrait { .. }) {
                    self.0 = true;
                } else if !self.0 {
                    crate::ast_visit::walk_stmt(self, stmt);
                }
            }
        }
        let mut finder = Finder(false);
        finder.visit_stmts(body);
        finder.0
    }

    /// Compile a CHECK phaser body wrapped in error-catching logic.
    /// If the body throws, the error is wrapped in X::Comp::BeginTime.
    pub(super) fn compile_check_phaser(&mut self, body: &[Stmt], is_begin: bool, scope: u32) {
        // ADR-0048 Phase 2: BEGIN/CHECK do not take a signature in raku. This
        // is the shared primitive both statement-position phaser kinds route
        // through (see `stmt.rs`'s `Stmt::Phaser` arms), so the check lives
        // here rather than at every caller.
        if self.emit_block_placeholder_die(body) {
            return;
        }
        let start_idx = self.code.emit(OpCode::CheckPhaserStart {
            end_ip: 0,
            is_begin,
            scope,
            // Statement-form BEGIN/CHECK: its body leaves no value on the
            // stack, so a rewritten restart can jump over it (it already ran
            // in the first compile — #17676/#17681).
            skip_on_restart: true,
        });
        // A `CATCH` in the phaser body handles that body's exceptions, including
        // ones thrown from a call inside it. Compiled inline into the enclosing
        // (mainline) code, the handler covered only a `die` executed at this
        // statement level — an exception unwinding out of a call escaped it and
        // surfaced as `X::Comp::BeginTime`. Giving the body its own block scope
        // installs the handler over the whole phaser, which is also the scope
        // raku gives it (a `my` inside `BEGIN { … }` is block-scoped either
        // way). Only done when a handler is present, so the common phaser keeps
        // its inline, scope-less shape.
        let has_handler = body
            .iter()
            .any(|s| matches!(s, Stmt::Catch(_) | Stmt::Control(_)));
        if has_handler {
            self.compile_stmt(&Stmt::Block(body.to_vec()));
        } else {
            for s in body {
                self.compile_stmt_of_sunk_block(s);
            }
        }
        self.code.emit(OpCode::CheckPhaserEnd);
        // Patch the end_ip to point to after the CheckPhaserEnd
        let end_ip = self.code.ops.len() as u32;
        if let OpCode::CheckPhaserStart {
            end_ip: ref mut e, ..
        } = self.code.ops[start_idx]
        {
            *e = end_ip;
        }
    }

    /// Like [`Self::compile_check_phaser`], but leaves the phaser body's value on
    /// the stack.
    ///
    /// A `BEGIN` in value-final position is the block's value in Raku, and Cro
    /// leans on it for a default: `Cro::HTTP::Body::MultiPartFormData::Part`
    /// answers `content-type` with
    /// `else { BEGIN Cro::MediaType.new(type => 'text', subtype-name => 'plain') }`.
    /// Compiled through the sink-context path that fallback yielded `Nil`, so a
    /// multipart part with no `Content-Type` header had no content type at all.
    ///
    /// Like the rvalue form, the body is memoized per site rather than run at
    /// true compile time (see `Compiler::compile_phaser_expr`), so it evaluates
    /// once at first use instead of once during parsing.
    pub(super) fn compile_check_phaser_value(&mut self, body: &[Stmt]) {
        // ADR-0048 Phase 2: BEGIN does not take a signature in raku, whether
        // in statement or (this function's) value/tail position — this is
        // the shared primitive every tail-position `BEGIN` call site routes
        // through (`helpers_block_inline.rs`, `helpers_control_flow.rs`,
        // `helpers_sub_body.rs`), so the check lives here rather than at
        // every caller.
        if self.emit_block_placeholder_die(body) {
            return;
        }
        // Compiled exactly like the rvalue form (`Expr::PhaserExpr`), so a
        // statement-position `BEGIN` and an expression-position one share both
        // the value and the run-once contract: `BeginOnceExpr` memoizes the
        // body per site, otherwise a `BEGIN` in a routine tail would re-run on
        // every call.
        let site_id = self.begin_site_id(body);
        let idx = self.code.emit(OpCode::BeginOnceExpr {
            body_end: 0,
            site_id,
        });
        self.compile_block_inline(body);
        self.emit_begin_tail_container(body);
        self.code.patch_body_end(idx);
    }

    /// A unit-mainline `BEGIN` whose value is one of the mainline's scalars
    /// hands out that scalar's container, as rakudo's static lexpad does: the
    /// capture boxes the slot into a shared cell, which the scalar's
    /// declaration then adopts when the mainline runs (ADR-19885).
    // Cost: O(1).
    pub(super) fn emit_begin_tail_container(&mut self, body: &[Stmt]) {
        if !self.is_mainline {
            return;
        }
        if let Some(Stmt::Expr(Expr::Var(name))) = body.last()
            && Self::is_plain_lexical_name(name)
            && self.local_map.contains_key(name.as_str())
        {
            self.emit_wrap_var_ref(name);
            self.code.emit(OpCode::CaptureVarCell);
        }
    }

    /// Whether a bare block must run as a real phaser block scope
    /// (`BlockScope`): it has `ENTER`/`LEAVE`/... phasers and no `CATCH` or
    /// `CONTROL`. A block with both is an implicit `try` region whose body is
    /// the phaser scope (`compile_try_region`), so it takes that path instead.
    // Cost: O(s), s = the block's statements.
    pub(super) fn needs_phaser_block_scope(stmts: &[Stmt]) -> bool {
        Self::has_inline_scope_phasers(stmts) && !Self::has_catch_or_control(stmts)
    }

    /// Whether `stmt` is an `if`, `with`, `given` or bare block with neither
    /// handlers nor phasers of its own, whose value a loop body's `KEEP` and
    /// `UNDO` judge.
    // Cost: O(s), s = the statements of its blocks.
    fn is_plain_block_stmt(stmt: &Stmt) -> bool {
        let plain = |body: &[Stmt]| !Self::has_catch_or_control(body) && !Self::has_phasers(body);
        match stmt {
            Stmt::If {
                then_branch,
                else_branch,
                ..
            } => plain(then_branch) && plain(else_branch),
            Stmt::Given { body, .. } | Stmt::Block(body) => plain(body),
            _ => false,
        }
    }

    /// Whether a block inlined into its enclosing code (a bare block, an
    /// `if`/`when`/`try` body) must run as a real phaser block scope: it has
    /// `ENTER`/`LEAVE`/... phasers, or a `FIRST`. Such a block is a fresh
    /// clone on every entry, so its `FIRST` runs on every entry, from the
    /// block scope's prologue (`emit_first_phasers`, #17992). A callable's
    /// own body and a loop body handle `FIRST` themselves and keep
    /// [`Self::has_block_enter_leave_phasers`].
    // Cost: O(s), s = the block's statements.
    pub(super) fn has_inline_scope_phasers(stmts: &[Stmt]) -> bool {
        Self::has_block_enter_leave_phasers(stmts)
            || stmts.iter().any(|s| {
                matches!(
                    s,
                    Stmt::Phaser {
                        kind: PhaserKind::First,
                        ..
                    }
                )
            })
    }

    pub(super) fn has_block_enter_leave_phasers(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(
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
    }

    /// Like [`Self::has_block_enter_leave_phasers`], but restricted to the
    /// phaser kinds that actually need `compile_phaser_block_scope`'s
    /// LEAVE-on-any-exit machinery: ENTER/LEAVE/KEEP/UNDO. PRE/POST are
    /// excluded on purpose — they are plain inline truthiness checks (see
    /// `compile_pre_phasers`/`compile_post_phasers`) with no unwind-safety
    /// need, and the loop-phaser lowering in this module synthesizes
    /// `given $topic { POST { ... } }`/`given $topic { PRE { ... } }`
    /// wrappers whose body is *solely* a re-wrapped `Stmt::Phaser` node (see
    /// `post_ph`/`pre_ph` below, which — unlike `enter_ph`/`leave_ph` — keep
    /// the wrapper because `PhaserKind::Pre`/`Post`'s own compile arm needs
    /// it). Routing that phaser-only body through `compile_phaser_block_scope`
    /// left its "value-producing statements" section empty, so the block's
    /// own topic binding was never threaded to the POST-phase run of
    /// `compile_post_phasers` — the pushed value read back as `Nil` instead
    /// of the loop's per-iteration topic.
    pub fn has_block_leave_worthy_phasers(stmts: &[Stmt]) -> bool {
        stmts.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Enter
                        | PhaserKind::Leave
                        | PhaserKind::Keep
                        | PhaserKind::Undo,
                    ..
                }
            )
        })
    }

    /// Whether the body of a `given` or `with` runs as a phaser block scope:
    /// it has a phaser of [`Self::has_block_leave_worthy_phasers`], a `FIRST`,
    /// which runs in that scope's prologue (`emit_first_phasers`), or a
    /// `POST`, whose `$_` is the value of the body. A body of nothing but
    /// phasers has no such value (the wrappers of a loop's `POST`).
    // Cost: O(s), s = statements.
    pub(super) fn given_body_needs_phaser_scope(body: &[Stmt]) -> bool {
        let has_first = body.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::First,
                    ..
                }
            )
        });
        has_first
            || Self::has_block_leave_worthy_phasers(body)
            || (Self::has_inline_scope_phasers(body)
                && crate::ast::last_value_stmt_index(body, crate::ast::TailSkip::Markers)
                    .is_some_and(|i| !matches!(body[i], Stmt::Phaser { .. })))
    }

    /// The body of a FIRST/NEXT/LAST phaser as a single statement. A
    /// statement-form (`bare`) phaser shares the
    /// enclosing block's lexical scope, so it is spliced in scope-less; a
    /// block-form phaser gets its own `Stmt::Block` scope.
    /// Emit the block's `FIRST` phasers as its entry prologue, before ENTER;
    /// their values are sunk. `FIRST` belongs to the code object (rakudo's
    /// `p6takefirstflag`): the first call of each closure clone runs it,
    /// whoever makes the call -- a `.map`, a routine, or a direct `$c()`
    /// (#17945). For a callable's body (`per_clone`) the bodies sit behind
    /// [`OpCode::FirstPhaser`], which takes that clone's flag. A block
    /// inlined into its enclosing code (a bare block, an `if` or `do` body)
    /// is a fresh clone each time it is entered, so its `FIRST` runs on every
    /// entry. A loop body's own `FIRST`s were lifted out by
    /// [`Self::expand_loop_phasers`] before this sees the body.
    pub(super) fn emit_first_phasers(&mut self, stmts: &[Stmt], per_clone: bool) {
        let mut bodies = Vec::new();
        for s in stmts {
            if let Stmt::Phaser {
                kind: PhaserKind::First,
                body,
                ..
            } = s
            {
                if self.emit_block_placeholder_die(body) {
                    continue;
                }
                bodies.push(body);
            }
        }
        if bodies.is_empty() {
            return;
        }
        self.declare_ahead_of_first(stmts);
        let first_idx = per_clone.then(|| self.code.emit(OpCode::FirstPhaser { body_end: 0 }));
        for body in bodies {
            self.compile_block_inline(body);
            self.code.emit(OpCode::Pop);
        }
        if let Some(idx) = first_idx {
            self.code.patch_body_end(idx);
        }
    }

    /// Compile the plain declarations of a body (`my $x;`) ahead of its `FIRST`
    /// phasers, which may assign them. The declaration does nothing where it
    /// is written, as in Raku.
    // Cost: O(n), n = the statements of the body.
    fn declare_ahead_of_first(&mut self, stmts: &[Stmt]) {
        if !stmts.iter().any(Self::is_enter_hoistable_decl) {
            return;
        }
        // The types those declarations name exist from compile time on.
        self.emit_enter_type_shells(stmts);
        for stmt in stmts.iter().filter(|s| Self::is_enter_hoistable_decl(s)) {
            if let Stmt::VarDecl { name, marks, .. } = stmt
                && marks.declared_at.is_some()
            {
                self.compile_stmt(stmt);
                self.declared_ahead
                    .push((name.clone(), marks.declared_at.at));
            }
        }
    }

    /// Whether `stmt` is a declaration [`Self::declare_ahead_of_first`] made.
    // Cost: O(d), d = the declarations it made in this body.
    pub(super) fn is_declared_ahead(&self, stmt: &Stmt) -> bool {
        !self.declared_ahead.is_empty()
            && matches!(stmt, Stmt::VarDecl { name, marks, has_initializer: false, .. }
            if self.declared_ahead.iter().any(|(own, at)| {
                *at == marks.declared_at.at && own == name
            }))
    }

    fn loop_phaser_body(body: &[Stmt], bare: bool) -> Stmt {
        if Self::phaser_shares_scope(body, bare) {
            Stmt::SyntheticBlock(body.to_vec())
        } else {
            Stmt::Block(body.to_vec())
        }
    }

    /// `runs`, the bodies of a loop's `NEXT` (`exit` is a `next`) or `LAST`
    /// phasers in the order they run, so that an `exit` written in one ends
    /// it and skips the ones after it: the loop is already doing what it asks
    /// for. They become the body of a loop that runs once; when one of them
    /// holds another loop exit as well, each is taken by itself, and that one
    /// is left alone.
    // Cost: O(n), n = size of the phasers' bodies.
    fn phasers_ended_by(exit: &ControlFlowKind, runs: Vec<Stmt>) -> Vec<Stmt> {
        let once = |body: Vec<Stmt>| Stmt::Loop {
            init: None,
            cond: Some(Expr::Literal(crate::ast::Literal::FALSE)),
            step: None,
            body,
            repeat: true,
            label: None,
            is_until: false,
            is_bare_term: false,
        };
        if super::body_scans::only_exits_by(&runs, exit) {
            return vec![once(runs)];
        }
        runs.into_iter()
            .map(|run| {
                if super::body_scans::only_exits_by(std::slice::from_ref(&run), exit) {
                    once(vec![run])
                } else {
                    run
                }
            })
            .collect()
    }

    /// `wants_value` is set by a caller that COLLECTS the body's trailing value
    /// (`ForParts::collect` — the expression form `do for ... { ... }`), and clear
    /// for the statement forms, which sink it.
    ///
    /// It matters because the phaser lowering appends `NEXT`/`LEAVE` bodies to the
    /// end of the loop body. In statement position that is invisible; in expression
    /// position it made the phaser body's value the iteration's result, so
    /// `do for 1,2,3 { NEXT { @seen.push: 'next' }; $_ * 2 }` collected the pushes
    /// instead of `2, 4, 6`. The capture-into-a-temp mechanism this needs already
    /// existed for KEEP/UNDO/POST; it was just keyed off which phasers were present
    /// rather than off whether anyone wanted the value.
    pub(super) fn expand_loop_phasers(
        &mut self,
        body: &[Stmt],
        label: Option<&str>,
        wants_value: bool,
        loop_params: &[String],
        kind: PhasedLoop,
    ) -> (Vec<Stmt>, Vec<Stmt>, Vec<Stmt>) {
        let has_first_exprs = super::enter_phaser_exprs::stmts_have_first_expr(body);
        if !Self::has_phasers(body) && !Self::stmts_have_enter_phaser_expr(body) && !has_first_exprs
        {
            return (Vec::new(), body.to_vec(), Vec::new());
        }
        // A `FIRST` written as a term runs once, with the loop's other
        // `FIRST`s, and the term reads its value on every iteration (#22971).
        let first_body;
        let mut first_exprs = Vec::new();
        let body = if has_first_exprs {
            let mut rewritten = body.to_vec();
            let prefix = format!("__mutsu_first_expr_{}_", self.tmp_counter);
            self.tmp_counter += 1;
            first_exprs = super::enter_phaser_exprs::extract_first_exprs(&mut rewritten, &prefix);
            first_body = rewritten;
            first_body.as_slice()
        } else {
            body
        };

        let mut enter_ph = Vec::new();
        // LEAVE, KEEP and UNDO bodies with their kind, in source order.
        let mut exit_ph: Vec<(PhaserKind, Stmt)> = Vec::new();
        let mut first_ph = Vec::new();
        let mut next_ph = Vec::new();
        let mut last_ph = Vec::new();
        let mut pre_ph = Vec::new();
        let mut post_ph = Vec::new();
        let mut body_main = Vec::new();
        // A plain `my $x;` of the body comes into existence before the FIRST
        // and ENTER phasers run, so a phaser may assign it (`is_enter_hoistable_decl`).
        let body_has_entry = body.iter().any(|s| {
            matches!(
                s,
                Stmt::Phaser {
                    kind: PhaserKind::Enter | PhaserKind::First,
                    ..
                }
            )
        });
        let is_for = matches!(kind, PhasedLoop::For { .. });
        let mut hoisted_decls = Vec::new();
        // The types those declarations name exist from compile time on.
        if body_has_entry {
            hoisted_decls.extend(Self::enter_type_shells(body));
        }
        for stmt in body {
            if body_has_entry && Self::is_enter_hoistable_decl(stmt) {
                hoisted_decls.push(stmt.clone());
                continue;
            }
            if let Stmt::Phaser {
                kind,
                body,
                bare,
                spans,
                ..
            } = stmt
            {
                match kind {
                    PhaserKind::Enter => {
                        let at = Self::phaser_block_start(spans.as_deref());
                        let body = self.mark_phaser_state(body, *bare, false, at);
                        enter_ph.push(Self::loop_phaser_body(&body, *bare))
                    }
                    PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo => {
                        exit_ph.push((kind.clone(), Self::loop_phaser_body(body, *bare)))
                    }
                    PhaserKind::First => first_ph.push(Self::loop_phaser_body(body, *bare)),
                    PhaserKind::Next => {
                        let at = Self::phaser_block_start(spans.as_deref());
                        let body = self.mark_phaser_state(body, *bare, true, at);
                        let run = Self::loop_phaser_body(&body, *bare);
                        next_ph.push(run)
                    }
                    PhaserKind::Last => last_ph.push(Self::loop_phaser_body(body, *bare)),
                    PhaserKind::Pre => pre_ph.push(stmt.clone()),
                    PhaserKind::Post => post_ph.push(stmt.clone()),
                    _ => body_main.push(stmt.clone()),
                }
            } else {
                body_main.push(stmt.clone());
            }
        }

        if is_for {
            last_ph = Self::phasers_ended_by(&ControlFlowKind::Last, last_ph);
        }

        let mut first_expr_vars: Vec<String> = Vec::new();
        for (var_name, phaser_body) in first_exprs {
            first_expr_vars.push(var_name.clone());
            first_ph.push(Stmt::Assign {
                name: var_name,
                expr: super::enter_phaser_exprs::first_body_value(&phaser_body),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            });
        }

        let first_var = self.next_tmp_name("__mutsu_loop_first_");
        let ran_var = self.next_tmp_name("__mutsu_loop_ran_");
        let result_var = if exit_ph.iter().all(|(kind, _)| *kind == PhaserKind::Leave) {
            None
        } else {
            Some(self.next_tmp_name("__mutsu_loop_result_"))
        };
        // Save $_ from each iteration so LAST phasers can see it. A block with
        // no `$_` of its own sees the enclosing one there too (#24094).
        let last_topic_var =
            if last_ph.is_empty() || !matches!(kind, PhasedLoop::For { owns_topic: true }) {
                None
            } else {
                Some(self.next_tmp_name("__mutsu_loop_last_topic_"))
            };
        // Capture block return value for POST phasers (POST sees $_ as block result)
        let post_topic_var = if post_ph.is_empty() {
            None
        } else {
            Some(self.next_tmp_name("__mutsu_loop_post_topic_"))
        };
        // A value-collecting caller needs the user's trailing expression held
        // somewhere across the appended phaser bodies even when no KEEP/UNDO/POST
        // phaser supplies a temp of its own.
        let value_var = if wants_value && result_var.is_none() && post_topic_var.is_none() {
            Some(self.next_tmp_name("__mutsu_loop_value_"))
        } else {
            None
        };

        let mut pre = vec![
            Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: first_var.clone(),
                expr: Expr::Literal(crate::ast::Literal::TRUE),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            },
            Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: ran_var.clone(),
                expr: Expr::Literal(crate::ast::Literal::FALSE),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            },
        ];
        if let Some(result_var) = result_var.clone() {
            pre.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: result_var,
                expr: Expr::Literal(crate::ast::Literal::NIL),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            });
        }
        // The multi-parameter loop parameters (`-> $k, $v`) are lexicals of the
        // body, gone when the LAST phaser runs after the loop. Each iteration
        // copies them into a temp the LAST body re-declares them from.
        let last_param_copies: Vec<(String, String)> = if last_ph.is_empty() {
            Vec::new()
        } else {
            loop_params
                .iter()
                .filter(|p| !p.is_empty() && !p.starts_with(['\\', '&', '|', ':']))
                .map(|p| (p.clone(), self.next_tmp_name("__mutsu_loop_last_param_")))
                .collect()
        };
        for (_, tmp) in &last_param_copies {
            pre.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: tmp.clone(),
                expr: Expr::Literal(crate::ast::Literal::NIL),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            });
        }
        if let Some(last_topic_var) = last_topic_var.clone() {
            pre.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: last_topic_var,
                expr: Expr::Literal(crate::ast::Literal::NIL),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            });
        }
        if let Some(value_var) = value_var.clone() {
            pre.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: value_var,
                expr: Expr::Literal(crate::ast::Literal::NIL),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            });
        }
        if let Some(post_topic_var) = post_topic_var.clone() {
            pre.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: post_topic_var,
                expr: Expr::Literal(crate::ast::Literal::NIL),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            });
        }

        let mut loop_body = hoisted_decls;
        loop_body.push(Stmt::Assign {
            name: ran_var.clone(),
            expr: Expr::Literal(crate::ast::Literal::TRUE),
            op: AssignOp::Assign,
            target_is_sigilless: false,
        });
        // Save $_ at the start of each iteration so LAST phasers can see it
        // even when `last` exits the loop early (before the end of the body)
        if let Some(last_topic_var) = last_topic_var.clone() {
            loop_body.push(Stmt::Assign {
                name: last_topic_var,
                expr: Expr::Var("_".to_string()),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            });
        }
        for (param, tmp) in &last_param_copies {
            loop_body.push(Stmt::Assign {
                name: tmp.clone(),
                expr: Expr::Var(param.clone()),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            });
        }
        // NEXT phasers run in LIFO (reverse declaration) order per Raku spec
        next_ph.reverse();
        next_ph = Self::phasers_ended_by(&ControlFlowKind::Next, next_ph);
        // LEAVE, KEEP and UNDO phasers share one queue, run in reverse
        // declaration order.
        exit_ph.reverse();
        let early_exit_ph: Vec<Stmt> = exit_ph
            .iter()
            .filter(|(kind, _)| *kind != PhaserKind::Keep)
            .map(|(_, body)| body.clone())
            .collect();
        // An iteration that exits early -- `next`/`last`/`redo`/`return`, raised
        // in the body or by a closure it calls -- runs NEXT (for a `next` aimed
        // at this loop), then the UNDO and LEAVE bodies, before the signal
        // reaches the loop: verified against real `raku`
        // (`todo/tickets/loop-body-keep-undo-not-run-on-last-next.md`). An
        // interrupted iteration's value is undefined, which per the definedness
        // rule (see `should_run_success_queue`) always routes to UNDO, never KEEP.
        // The VM queues them when the signal unwinds out of the guarded region
        // (`OpCode::LoopExitGuard`), because only then is it known whether a
        // `next` written in a closure leaves this loop (#10566).
        let exit_guard =
            (!next_ph.is_empty() || !early_exit_ph.is_empty()).then(|| Stmt::LoopExitGuard {
                label: label.map(str::to_string),
                body_handles: Self::has_catch_or_control(&body_main),
                leave_first: matches!(kind, PhasedLoop::Conditional)
                    && !exit_ph.iter().any(|(kind, _)| *kind == PhaserKind::Undo),
                next_ph: next_ph.clone(),
                exit_ph: early_exit_ph,
            });

        // FIRST runs before ENTER on the first iteration (per Raku spec).
        // The "already ran" flag is cleared BEFORE the phaser body, not after:
        // a `next`/`last`/`return` thrown out of the FIRST body would otherwise
        // skip the trailing assignment and leave the flag set, so FIRST fired
        // again on EVERY later iteration. `for 1..3 { FIRST next; say $_ }`
        // then printed nothing at all instead of `2`,`3`, and
        // `gather for <a b c> { FIRST .take, next; take slip ":", .item }`
        // re-ran the FIRST `.take` each time, yielding `(a b c)` instead of
        // `(a : b : c)`.
        if !first_ph.is_empty() {
            let mut then_branch = vec![Stmt::Assign {
                name: first_var.clone(),
                expr: Expr::Literal(crate::ast::Literal::FALSE),
                op: AssignOp::Assign,
                target_is_sigilless: false,
            }];
            then_branch.extend(first_ph);
            loop_body.push(Stmt::If {
                cond: Expr::Var(first_var),
                then_branch,
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: false,
                is_unless: false,
                with_kind: None,
            });
        }
        // Declare temp variables for extracted ENTER and FIRST phaser
        // expressions.
        for var_name in &first_expr_vars {
            pre.push(Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: var_name.clone(),
                expr: Expr::Literal(crate::ast::Literal::NIL),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            });
        }
        loop_body.extend(enter_ph);
        // PRE phasers run after ENTER, in forward source order
        loop_body.extend(pre_ph);
        // When we have both result_var (KEEP/UNDO) and post_topic_var (POST),
        // we need to capture the body's last expression into both.
        let capture_var = result_var.clone().or(post_topic_var.clone()).or(value_var);
        let guarded = exit_guard.is_some();
        loop_body.extend(exit_guard);
        // A body that ends in a variable answers its container, which is read
        // where it stands.
        let tail_var = match body_main.last() {
            Some(Stmt::Expr(Expr::Var(name))) => Some(name.clone()),
            Some(Stmt::Assign { name, .. }) if !name.starts_with(['@', '%']) => Some(name.clone()),
            Some(Stmt::VarDecl {
                name,
                marks,
                constant: None,
                ..
            }) if crate::ast::bind_decl::is_scalar_bind_name(name)
                && marks.term == crate::ast::var_marks::TermMark::No =>
            {
                Some(name.clone())
            }
            _ => None,
        };
        let body_taken = matches!(
            body_main.last(),
            Some(Stmt::Take(_, TakeKind::Take | TakeKind::LoopValue)) if capture_var.is_some()
        );
        // The temp is bound to the value, not assigned it: the loop collects
        // what the body answered, a list unitemized and a variable's container.
        if let Some(cap_var) = capture_var.clone() {
            if let Some((last, prefix)) = body_main.split_last() {
                loop_body.extend(prefix.iter().cloned());
                match last {
                    Stmt::Expr(expr) => loop_body.push(Stmt::Assign {
                        name: cap_var,
                        expr: expr.clone(),
                        op: AssignOp::Bind,
                        target_is_sigilless: false,
                    }),
                    // A trailing `take <expr>` (the gather-lowered loop
                    // expression form) carries the iteration value: capture it
                    // for KEEP/UNDO/POST, then take the captured value so the
                    // gather still collects it.
                    Stmt::Take(expr, kind @ (TakeKind::Take | TakeKind::LoopValue)) => {
                        loop_body.push(Stmt::Assign {
                            name: cap_var.clone(),
                            expr: expr.clone(),
                            op: AssignOp::Bind,
                            target_is_sigilless: false,
                        });
                        loop_body.push(Stmt::Take(Expr::Var(cap_var), *kind));
                    }
                    // `say`/`print`/`put`/`note` return True, so a loop body
                    // ending in one of them has a defined value (KEEP, not UNDO).
                    Stmt::Say(_) | Stmt::Print(_) | Stmt::Put(_) | Stmt::Note(_) => {
                        loop_body.push(last.clone());
                        loop_body.push(Stmt::Assign {
                            name: cap_var,
                            expr: Expr::Literal(crate::ast::Literal::TRUE),
                            op: AssignOp::Bind,
                            target_is_sigilless: false,
                        });
                    }
                    // A trailing assignment (`$n += 1`, `$x = 5`) evaluates to the
                    // assigned container, so the body's value is the variable's
                    // post-assignment value, not an undefined `Nil`.
                    Stmt::Assign { name, .. } | Stmt::VarDecl { name, .. } => {
                        loop_body.push(last.clone());
                        let value = match (name.strip_prefix('@'), name.strip_prefix('%')) {
                            (Some(array), _) => Expr::ArrayVar(array.to_string()),
                            (_, Some(hash)) => Expr::HashVar(hash.to_string()),
                            _ => Expr::Var(name.clone()),
                        };
                        loop_body.push(Stmt::Assign {
                            name: cap_var,
                            expr: value,
                            op: AssignOp::Bind,
                            target_is_sigilless: false,
                        });
                    }
                    // A trailing `if`, `with`, `given` or bare block has the
                    // value of the block that ran, a `when` that does not
                    // match its false match.
                    block
                        if Self::is_plain_block_stmt(block)
                            || matches!(
                                block,
                                Stmt::When {
                                    is_statement_modifier: false,
                                    ..
                                }
                            ) =>
                    {
                        loop_body.push(Stmt::Assign {
                            name: cap_var,
                            expr: Expr::DoStmt(Box::new(block.clone())),
                            op: AssignOp::Bind,
                            target_is_sigilless: false,
                        })
                    }
                    other => {
                        loop_body.push(other.clone());
                        loop_body.push(Stmt::Assign {
                            name: cap_var,
                            expr: Expr::Literal(crate::ast::Literal::NIL),
                            op: AssignOp::Bind,
                            target_is_sigilless: false,
                        });
                    }
                }
            } else {
                loop_body.push(Stmt::Assign {
                    name: cap_var,
                    expr: Expr::Literal(crate::ast::Literal::NIL),
                    op: AssignOp::Bind,
                    target_is_sigilless: false,
                });
            }
            // If we have both result_var and post_topic_var, sync them
            if result_var.is_some() && post_topic_var.is_some() {
                let rv = result_var.clone().unwrap();
                let pv = post_topic_var.clone().unwrap();
                if rv != pv {
                    loop_body.push(Stmt::Assign {
                        name: pv,
                        expr: Expr::Var(rv),
                        op: AssignOp::Bind,
                        target_is_sigilless: false,
                    });
                }
            }
        } else {
            loop_body.extend(body_main);
        }
        if guarded {
            loop_body.push(Stmt::LoopExitGuardEnd);
        }
        // POST phasers run after the body, in reverse source order
        // POST sees the block's return value as $_
        if !post_ph.is_empty() {
            let post_topic = post_topic_var
                .map(Expr::Var)
                .unwrap_or(Expr::Literal(crate::ast::Literal::NIL));
            let mut post_body = Vec::new();
            for s in post_ph.iter().rev() {
                post_body.push(s.clone());
            }
            loop_body.push(Stmt::Given {
                topic: post_topic,
                body: post_body,
                // No block of its own: the `state` variables of a statement
                // `POST` belong to the loop body.
                is_statement_modifier: true,
                with_kind: None,
            });
        }
        // On normal completion the same queue runs, each KEEP and UNDO by
        // whether the iteration's value is defined.
        for (kind, body) in exit_ph {
            let (then_branch, else_branch) = match (kind, &result_var) {
                (PhaserKind::Keep, Some(_)) => (vec![body], Vec::new()),
                (PhaserKind::Undo, Some(_)) => (Vec::new(), vec![body]),
                _ => {
                    loop_body.push(body);
                    continue;
                }
            };
            let Some(result_var) = result_var.clone() else {
                continue;
            };
            loop_body.push(Stmt::If {
                // KEEP vs UNDO is decided by definedness, not truthiness: a
                // falsy-but-defined value (`0`, `""`) still runs KEEP.
                cond: Expr::MethodCall {
                    target: Box::new(Expr::Var(result_var)),
                    name: crate::symbol::Symbol::intern("defined"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                },
                then_branch,
                else_branch,
                binding_var: None,
                is_statement_modifier: false,
                is_unless: false,
                with_kind: None,
            });
        }
        // NEXT runs after KEEP/UNDO, before the next iteration begins.
        // next_ph was already reversed above for LIFO order.
        loop_body.extend(next_ph);
        // Re-emit the captured trailing value LAST, after every appended phaser
        // body. This has to come after the exit and NEXT phasers, not before them: those
        // are spliced onto the end of the body, so a value emitted first is no
        // longer the body's last statement and a collecting caller takes the
        // phaser's value instead (`do for 1,2,3 { NEXT {...}; $_ * 2 }`).
        //
        // Not emitted (and harmful — sinking a taken Failure would throw) when the
        // body's value was already `take`n into the enclosing gather.
        if let Some(capture_var) = capture_var
            && !body_taken
            && wants_value
        {
            loop_body.push(Stmt::Expr(Expr::Var(tail_var.unwrap_or(capture_var))));
        }

        // Leave the original declarations visible to the tail-value lowering
        // above. The capture does not change the value a loop collects.
        let mut last_state_bindings = Vec::new();
        if !last_ph.is_empty() {
            self.capture_loop_last_state(&mut loop_body, &mut pre, &mut last_state_bindings);
        }

        if !last_param_copies.is_empty() {
            let mut scoped = Vec::new();
            for (param, tmp) in &last_param_copies {
                scoped.push(Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: param.clone(),
                    expr: Expr::Var(tmp.clone()),
                    type_constraint: None,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: true,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                });
            }
            scoped.append(&mut last_ph);
            last_ph = vec![Stmt::Block(scoped)];
        }
        let post = if last_ph.is_empty() {
            Vec::new()
        } else if let Some(last_topic_var) = last_topic_var {
            // Wrap LAST phasers in `given $last_topic` so $_ is restored
            // from the last loop iteration
            let given_stmt = Stmt::Given {
                topic: Expr::Var(last_topic_var),
                body: last_ph,
                is_statement_modifier: false,
                with_kind: None,
            };
            // The branch owns the state aliases; the given only supplies the
            // last topic. A bound aggregate at the head of a given body would
            // be interpreted as its pointy parameter.
            last_state_bindings.push(given_stmt);
            vec![Stmt::If {
                cond: Expr::Var(ran_var),
                then_branch: last_state_bindings,
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: false,
                is_unless: false,
                with_kind: None,
            }]
        } else {
            last_state_bindings.append(&mut last_ph);
            vec![Stmt::If {
                cond: Expr::Var(ran_var),
                then_branch: last_state_bindings,
                else_branch: Vec::new(),
                binding_var: None,
                is_statement_modifier: false,
                is_unless: false,
                with_kind: None,
            }]
        };

        (pre, loop_body, post)
    }

    pub(super) fn stmts_have_enter_phaser_expr(stmts: &[Stmt]) -> bool {
        super::enter_phaser_exprs::stmts_have_enter_expr(stmts)
    }
}
