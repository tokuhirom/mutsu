use super::*;
use crate::ast::var_marks::TermMark;

impl Compiler {
    /// Compile a `given`/`when`/`default` body's final statement in value
    /// position, leaving its value on the stack (the value the block — and via
    /// `succeed`, the enclosing `given` — evaluates to). Returns `false` when
    /// `stmt` is not one of the value-producing forms handled here, so the
    /// caller falls back to plain statement compilation.
    ///
    /// Without this, a `when`/`given` block whose final statement is an `if`
    /// (or a bare block) compiled in statement mode discards its value, so
    /// `given $t { if ... { "x" } }` wrongly evaluated to `Nil`. `Stmt::Expr`
    /// in tail position already keeps its value (and tags a bare-variable topic
    /// for container writeback), so that case is preserved here too.
    pub(super) fn compile_when_tail_stmt(&mut self, stmt: &Stmt) -> bool {
        // Set only for the tail of a `when`/`default`/`given` that is itself
        // the tail of an `is rw` routine (#9060). A statement this helper does
        // not handle (a `when`/`default` clause ending a `given` body) gets it
        // back for the caller's own `compile_stmt`.
        let rw_branch = std::mem::take(&mut self.rw_tail_branch);
        let handled = self.compile_when_tail_stmt_inner(stmt, rw_branch);
        if !handled {
            self.rw_tail_branch = rw_branch;
        }
        handled
    }

    fn compile_when_tail_stmt_inner(&mut self, stmt: &Stmt, rw_branch: bool) -> bool {
        match stmt {
            Stmt::Expr(expr)
                if rw_branch && (!self.rw_tail_block || self.branch_names_container(expr)) =>
            {
                self.compile_return_rw_arg(expr);
                true
            }
            Stmt::Expr(expr) => {
                self.with_stmt_root(|c| c.compile_expr(expr));
                if let Expr::Var(name) = expr {
                    let source_slot = self.local_map.get(name.as_str()).copied();
                    let name_idx = self.variable_name_constant(name);
                    self.code
                        .emit(OpCode::TagContainerRef(name_idx, source_slot));
                }
                true
            }
            Stmt::VarDecl { name, .. } if rw_branch => {
                self.compile_stmt(stmt);
                self.rw_tail_branch = true;
                self.emit_tail_var_stmt_value(stmt, name, false);
                true
            }
            // The tail `if` of a `when`/`default`/`given` body that is itself
            // an `is rw` routine's tail: the taken branch's tail is the
            // routine's lvalue return, exactly as for a routine's own tail
            // `if` (`compile_routine_tail_if`). `with $p { if .. { } else {
            // %!h{$p} } }` lowers to `if { given }`, so it reaches here (#10811).
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                is_statement_modifier,
                ..
            } if rw_branch => {
                self.rw_tail_branch = true;
                self.compile_routine_tail_if(
                    cond,
                    then_branch,
                    else_branch,
                    binding_var,
                    *is_statement_modifier,
                );
                true
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                is_statement_modifier,
                ..
            } if Self::do_if_branch_supported(then_branch)
                && Self::do_if_branch_supported(else_branch) =>
            {
                self.compile_do_if_expr_bound(
                    cond,
                    then_branch,
                    else_branch,
                    binding_var,
                    *is_statement_modifier,
                );
                true
            }
            Stmt::Block(inner) | crate::ast::sequence!(inner) => {
                if matches!(stmt, Stmt::Block(_)) && self.tail_block_wants_argument(inner) {
                    return true;
                }
                // A tail block with ENTER/LEAVE/... phasers must run them through a
                // real `BlockScope` rather than being inlined (which drops them).
                // A genuine `{ ... }` is re-cloned on every run of the enclosing
                // block, so its `state` restarts.
                let state_reset = matches!(stmt, Stmt::Block(_))
                    .then(|| self.emit_nested_block_state_reset(inner))
                    .flatten();
                if Self::needs_phaser_block_scope(inner) {
                    // Only a genuine `{ ... }` is a lexical scope for the
                    // `X::Dynamic::Postdeclaration` bookkeeping.
                    let saved =
                        matches!(stmt, Stmt::Block(_)).then(|| self.push_dynamic_scope_lexical());
                    self.with_import_scope_region(inner, |c| {
                        c.compile_unhoisted_phaser_block(inner, PhaserBlockResult::Push)
                    });
                    if let Some(saved) = saved {
                        self.pop_dynamic_scope_lexical(saved);
                    }
                } else if matches!(stmt, crate::ast::sequence!(_)) {
                    // A parser wrapper (e.g. a tail `my $*x := ...` bind used
                    // as a `given`/`when` body's last statement), not a real
                    // lexical scope -- see `compile_synthetic_block_inline`.
                    // A genuine `Stmt::Block` is a real scope and keeps
                    // resetting normally (the `else` branch below).
                    self.compile_sequence_value(stmt);
                } else {
                    self.in_block_local_scope(inner, |c| c.compile_block_inline(inner));
                }
                self.patch_nested_block_state_reset(state_reset);
                true
            }
            // `BEGIN` runs at compile time but is still an ordinary
            // value-producing statement, so at the tail of a `given`/`when`
            // block it is that block's value. Cro's
            // `with … { } else { BEGIN Cro::MediaType.new(…) }` default reaches
            // here, since `with` lowers to an `if` whose branches are `given`s.
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Begin,
                body,
                ..
            } => {
                self.compile_check_phaser_value(body);
                true
            }
            // `$x = expr` / `$x := expr` at the tail of a `given`/`when` block is
            // the block's value (`given 3 { $y = 5 }` yields 5), mirroring the
            // block-final assignment handling in `compile_block_inline`. Without
            // this the fallback compiles the assignment as a sink and the block
            // yields Nil (surfaced by a two-phase `pull-one { with $!k {...} else
            // { $!k := ... } }` iterator whose `else` value was dropped).
            // A sigil-less target (`x = 5`) is a term: the full statement
            // compiler resolves its key and its aggregate-store semantics.
            Stmt::Assign {
                name,
                target_is_sigilless: true,
                ..
            } => {
                self.compile_stmt(stmt);
                self.rw_tail_branch = rw_branch;
                self.emit_tail_var_stmt_value(stmt, name, true);
                true
            }
            Stmt::Assign { name, op, .. } => {
                // Keep the full statement compiler for `:=`.  A binding is not
                // an assignment with a different spelling: it needs the
                // scalar/container bind markers and the lvalue-preserving
                // index path that makes `$v := %h<key>` share the element's
                // cell.  The old tail fast path emitted only `SetLocal`, so a
                // binding used as the last statement of a `when` body was
                // silently downgraded to a value copy.  That is observable
                // when a later loop iteration mutates the bound value (the
                // HTTP::Tiny header-continuation parser is one example).
                if matches!(op, AssignOp::Bind) {
                    self.compile_stmt(stmt);
                    let effective_name = name;
                    if let Some(&slot) = self.local_map.get(effective_name) {
                        self.code.emit(OpCode::GetLocal(slot));
                    } else {
                        self.emit_variable_read_by_name(effective_name);
                    }
                    return true;
                }
                // The block's value is what the variable now holds, read back
                // as a routine's tail `$x = ...` is (`emit_tail_var_stmt_value`):
                // rakudo yields the container, so a `$`-held `Seq` keeps its
                // item view and a sink of the block does not pull it
                // (ADR-21448). The full statement compile keeps the readonly
                // check a non-tail assignment enforces.
                self.compile_stmt(stmt);
                self.rw_tail_branch = rw_branch;
                self.emit_tail_var_stmt_value(stmt, name, true);
                true
            }
            // `my $x = expr` at the tail of a `given`/`when` block is the
            // block's value (`given 2 { when 2 { my $x = 5 } }` yields 5), the
            // declaration twin of the `Stmt::Assign` arm above and of
            // `compile_block_inline`'s own block-final `VarDecl` handling.
            // Until ADR-0052 this shape looked correct only by accident: the
            // clause left nothing on the stack and `exec_when_op` peeked the
            // ENCLOSING frame's stack top instead.
            Stmt::VarDecl { .. } => {
                let var_name = crate::term_names::stmt_decl_storage_name(stmt).unwrap_or_default();
                self.compile_stmt(stmt);
                let slot = self.alloc_local(&var_name);
                self.code.emit(OpCode::GetLocal(slot));
                true
            }
            // A bare call the parser resolved to a *statement* call (chosen when
            // the name is a known routine — e.g. a sub imported by an
            // already-parsed `use`) must still yield its return value: it is the
            // block's value. Without this arm it fell to statement compilation
            // and the block yielded Nil (`with ptr { blob-from-pointer(...) }`
            // inside a module — the NativeHelpers::Blob shape — returned Nil).
            Stmt::Call { name, args, .. } => {
                self.compile_tail_stmt_call_value(*name, args);
                true
            }
            _ => false,
        }
    }

    /// Compile a genuine source bare block `{ ... }` inline, bracketed by
    /// `PushBlockFrame`/`PopBlockFrame` so it appears as an anonymous callframe
    /// in a backtrace captured inside it (Raku semantics). Used for tail-position
    /// bare blocks, which are inlined and so have no `BlockScope`/`TryCatch`
    /// boundary to carry the `is_bare_block` flag. Synthesized blocks
    /// (`Stmt::SyntheticBlock`) and non-block inline bodies (do/sub/if-branch)
    /// must keep using [`Self::compile_block_inline`] directly — they are not frames.
    /// [`Compiler::compile_bare_block_inline`] for a unit's tail block that
    /// declares named routines: the block's `DoBlockExpr` restores the routine
    /// registry on exit (`scope_routines`), so a `multi infix:<->` declared in a
    /// module's last `{ ... }` does not stay visible to the module's other
    /// routines (#15981). Otherwise it is the inline form: same env, value on
    /// the stack, no extra scope.
    pub(super) fn compile_unit_tail_bare_block(&mut self, stmts: &[Stmt]) {
        if !stmts.iter().any(|s| matches!(s, Stmt::SubDecl { .. }))
            || Self::has_catch_or_control(stmts)
        {
            self.compile_bare_block_inline(stmts);
            return;
        }
        let state_reset = self.emit_nested_block_state_reset(stmts);
        self.code.emit(OpCode::PushBlockFrame);
        self.compile_do_block_expr(stmts, &None, crate::ast::DoBlockOrigin::Desugar);
        self.code.emit(OpCode::PopBlockFrame);
        self.patch_nested_block_state_reset(state_reset);
    }

    pub(super) fn compile_bare_block_inline(&mut self, stmts: &[Stmt]) {
        self.code.emit(OpCode::PushBlockFrame);
        let top = self.enter_inner_block_if(true);
        self.in_block_local_scope(stmts, |c| c.compile_tail_block_inline(stmts));
        self.routine_top_stmt = top;
        self.code.emit(OpCode::PopBlockFrame);
    }

    /// Run `compile`, which compiles the block `stmts` inline, in a scope that
    /// takes back the variables the block declares. The code after the block runs
    /// in the same frame: without it, a `my $s` in `given 5 { { my $s = 1 } }`
    /// stayed the `$s` that is found by name, which a later block's own `my $s`
    /// restored into the outer variable.
    // Cost: O(n), n = size of the part of `stmts` in the block's own scope.
    fn in_block_local_scope(&mut self, stmts: &[Stmt], compile: impl FnOnce(&mut Self)) {
        let takes_back = self.branch_takes_names_back(stmts);
        self.in_block_local_scope_if(takes_back, compile);
    }

    /// Run `compile`, which compiles the block `stmts` with a scope for its
    /// slots, in one that also takes back a constant that hides a variable of
    /// a scope around this chunk: a constant is stored under its name.
    // Cost: O(n), n = size of the part of `stmts` in the block's own scope.
    pub(super) fn in_constant_scope(&mut self, stmts: &[Stmt], compile: impl FnOnce(&mut Self)) {
        let hides = super::body_scans::own_constant_names(stmts)
            .iter()
            .any(|name| self.enclosing_scope_may_declare(name));
        self.in_block_local_scope_if(hides, compile);
    }

    // Cost: O(1) plus `compile`.
    fn in_block_local_scope_if(&mut self, scoped: bool, compile: impl FnOnce(&mut Self)) {
        let scope = scoped.then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        compile(self);
        if let Some(idx) = scope {
            self.code.patch_block_local_body_end(idx);
        }
    }

    /// Whether the block `stmts` declares a variable under the name of one that
    /// a scope around this chunk may declare. Such a block runs as a
    /// scope: an edit of the variable by name then knows that it is open.
    // Cost: O(n), n = size of the part of `stmts` in the block's own scope.
    fn declares_outer_name(&self, stmts: &[Stmt]) -> bool {
        super::body_scans::own_level_names(stmts)
            .iter()
            .any(|name| {
                !name.starts_with('&')
                    && !self.local_map.contains_key(name.as_str())
                    && self.enclosing_scope_may_declare(name)
            })
    }

    /// Compile the body of a tail-position bare block inline, leaving its value
    /// on the stack. A body that reaches a `when`/`default` goes through
    /// `DoBlockExpr` instead: the plain inlined form has no `SucceedBarrier`, so
    /// the matched clause's succeed would unwind out of the enclosing routine (or
    /// the mainline, as "succeed without when clause") rather than end this block
    /// with the clause's value -- `{ when True { say 1 }; say 2 }` as the last
    /// statement.
    ///
    /// A body that declares a routine goes through `DoBlockExpr` too: the
    /// routine is lexical to this block (`scope_routines`), where inlining it
    /// would register it for the rest of the enclosing closure's caller --
    /// `st { { multi infix:<+>(A, Int) {...} } }` left the candidate behind,
    /// and a sibling block's same-signature `multi` was then ambiguous. So does
    /// one that declares a lexical type, whose name ends with the block.
    ///
    /// The block is a literal its enclosing block re-clones on every run, so its
    /// own `state` restarts per execution, as the statement-position
    /// `Stmt::Block` arm does it (`sub f { { state $c = 0; say $c++ } }` says
    /// `0` on every call): see `OpCode::ResetStateLocals`.
    // Cost: O(n), n = size of the block body.
    pub(super) fn compile_tail_block_inline(&mut self, stmts: &[Stmt]) {
        let state_reset = self.emit_nested_block_state_reset(stmts);
        let scoped =
            super::body_scans::declares_lexical_type(stmts) || self.declares_outer_name(stmts);
        if (scoped || Self::body_has_toplevel_when(stmts) || Self::stmts_declare_routines(stmts))
            && !Self::has_catch_or_control(stmts)
        {
            let origin = if scoped {
                crate::ast::DoBlockOrigin::SourceBlock
            } else {
                crate::ast::DoBlockOrigin::Desugar
            };
            self.compile_do_block_expr(stmts, &None, origin);
        } else {
            self.compile_block_inline(stmts);
        }
        self.patch_nested_block_state_reset(state_reset);
    }

    /// [`Self::compile_tail_block_inline`] for the last block of a routine. One
    /// that hides a variable of a scope around the routine is a scope when it
    /// runs too: what looks the name up then (an `EVAL`) asks which blocks are
    /// open.
    // Cost: O(n), n = size of the block body.
    pub(super) fn compile_routine_tail_block(&mut self, stmts: &[Stmt]) {
        let hides = self.body_hides_enclosing_variable(stmts);
        self.in_block_local_scope_if(hides, |c| c.compile_tail_block_inline(stmts));
    }

    /// [`Compiler::compile_bare_block_inline`]'s twin for a tail block that
    /// carries an ENTER/LEAVE/KEEP/UNDO phaser: those must run through a real
    /// `BlockScope` (inlining would silently drop them), but the block is still
    /// a genuine source `{ … }` its enclosing block re-clones on every run, so
    /// its own `state` restarts per execution just the same.
    ///
    /// The `ResetStateLocals` bracket lives in
    /// [`Self::compile_real_phaser_block_scope`] rather than inside [`Compiler::compile_phaser_block_scope`]: that function is
    /// shared with `if`/`unless` branches, and a postfix statement modifier
    /// introduces no block at all, so its `state` must NOT restart — the
    /// distinction [`Compiler::emit_branch_state_reset`] exists to make.
    /// Bracketing unconditionally would break those callers.
    pub(super) fn compile_phaser_block_literal_inline(&mut self, stmts: &[Stmt]) {
        let top = self.enter_inner_block_if(true);
        self.compile_real_phaser_block_scope(stmts);
        self.routine_top_stmt = top;
    }

    /// [`Compiler::compile_phaser_block_scope`] for a genuine source `{ ... }`
    /// in tail position: a lexical scope, so a `my $*x` inside it must not
    /// see an earlier read of `$*x` in the enclosing block as a
    /// postdeclaration (`X::Dynamic::Postdeclaration`). Its own `state`
    /// restarts per execution, as for [`Self::compile_tail_block_inline`].
    // Cost: O(n), n = size of the block body.
    pub(super) fn compile_real_phaser_block_scope(&mut self, stmts: &[Stmt]) {
        let state_reset = self.emit_nested_block_state_reset(stmts);
        let mut saved = self.push_dynamic_scope_lexical();
        self.open_own_match_var(&mut saved, stmts);
        self.compile_unhoisted_phaser_block(stmts, PhaserBlockResult::Push);
        self.pop_dynamic_scope_lexical(saved);
        self.patch_nested_block_state_reset(state_reset);
    }

    /// Compile a block inline (for blocks without placeholders).
    pub(super) fn compile_block_inline(&mut self, stmts: &[Stmt]) {
        // An inlined block still owns the imports (and the LEAVE phasers a
        // module attaches through `$*R`) of a `use` written directly in it.
        self.with_import_scope_region(stmts, |c| c.compile_block_inline_body(stmts));
    }

    /// The value of a statement modifier's body (`(EXPR if COND)`,
    /// `(EXPR given X)`) used as a term. A modifier is no block: an expression
    /// body is compiled in the enclosing scope, so `OUTER::` from it is the
    /// enclosing scope's `OUTER::` (#17902). Any other body keeps the inline
    /// block path.
    // Cost: as compiling the body.
    pub(super) fn compile_modifier_body_value(&mut self, stmts: &[Stmt]) {
        if let [Stmt::Expr(expr)] = stmts {
            if std::mem::take(&mut self.rw_tail_branch) && self.branch_names_container(expr) {
                self.compile_return_rw_arg(expr);
                return;
            }
            self.compile_expr(expr);
            self.keep_returned_slice(expr);
        } else if let [stmt @ Stmt::Assign { .. }] = stmts {
            self.compile_last_stmt_as_value(stmt);
        } else if let [stmt] = stmts
            && Self::is_simple_modifier_stmt(stmt)
        {
            self.compile_modifier_stmt_value(stmt);
        } else {
            self.next_body_wraps_construct = true;
            self.compile_block_inline(stmts);
        }
    }

    /// The value of `stmt`, the simple statement of a modifier: a written block
    /// brings its own scope, with its `state` and phasers.
    // Cost: as compiling `stmt`.
    pub(super) fn compile_modifier_stmt_value(&mut self, stmt: &Stmt) {
        if !(matches!(stmt, Stmt::Block(_)) && self.compile_when_tail_stmt(stmt)) {
            self.compile_tail_stmt_value(stmt);
        }
    }

    /// [`Compiler::compile_block_inline`] for a caller that has already
    /// opened the block's import scope itself.
    pub(super) fn compile_block_inline_body(&mut self, stmts: &[Stmt]) {
        // The block is a `:=` source: only its own tail hands out a container.
        let rw_branch = std::mem::take(&mut self.rw_tail_branch);
        let saved = self.push_body_scope(stmts);
        if stmts.is_empty() {
            self.code.emit(OpCode::LoadNil);
            self.pop_dynamic_scope_lexical(saved);
            return;
        }
        // If the block contains CATCH/CONTROL, wrap in implicit try
        if Self::has_catch_or_control(stmts) {
            self.next_try_is_block = true;
            self.compile_implicit_try(stmts);
            self.pop_dynamic_scope_lexical(saved);
            return;
        }
        // Names marked readonly by a preceding `MarkReadonly` statement. A `:=`
        // scalar bind to a readonly RHS (`my $x := 42`) is lowered to
        // `[MarkReadonly(x), VarDecl{__scalar_bind}]`; when that VarDecl is in
        // block-final (value) position, its store must use the declaration path
        // (SetLocal + MarkVarDeclContext) rather than the assignment path, which
        // would wrongly trip the readonly check just set by MarkReadonly.
        let readonly_marked_names: Vec<&str> = stmts
            .iter()
            .filter_map(|s| match s {
                Stmt::MarkReadonly(n, _) => Some(n.as_str()),
                _ => None,
            })
            .collect();
        // Hoist sub declarations
        self.hoist_sub_decls(stmts, true);
        self.note_block_lexsubs(stmts);
        // Hoist `my TYPE $var;` type constraints (see `hoist_typed_var_decls`).
        self.hoist_typed_var_decls(stmts);
        for (i, stmt) in stmts.iter().enumerate() {
            let is_last = i == stmts.len() - 1;
            if is_last {
                let stmt = self.strip_tail_labels(stmt);
                match stmt {
                    // `$x := do { my $q = 5; $q }` binds `$q`'s own container.
                    Stmt::Expr(expr) if rw_branch && self.branch_names_container(expr) => {
                        self.compile_return_rw_arg(expr);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::VarDecl {
                        name,
                        is_state: false,
                        is_our: false,
                        constant: None,
                        bind: None,
                        marks,
                        ..
                    } if rw_branch && Self::is_plain_lexical_name(name) => {
                        self.compile_stmt(stmt);
                        // `my \a = my \b = 3`: `b` is a term, not `$b` (#23368).
                        self.compile_return_rw_arg(&if marks.sigilless_decl {
                            Expr::BareWord(name.clone())
                        } else {
                            Expr::Var(name.clone())
                        });
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Expr(expr) => {
                        self.with_stmt_root(|c| c.compile_expr(expr));
                        self.keep_block_slice(expr);
                        // Don't emit Pop — leave value on stack as block's return value
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Block(inner) if self.tail_block_wants_argument(inner) => {
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Block(inner) | crate::ast::sequence!(inner) => {
                        // Nested bare blocks in final position should keep flowing
                        // their final value outward. A block carrying
                        // ENTER/LEAVE/KEEP/UNDO/PRE/POST phasers must run them via a
                        // real `BlockScope` (inlining would silently drop them);
                        // `result_on_stack` keeps its value on the stack, matching
                        // the inline path.
                        self.rw_tail_branch = rw_branch;
                        if Self::needs_phaser_block_scope(inner) {
                            if matches!(stmt, Stmt::Block(_)) {
                                self.compile_phaser_block_literal_inline(inner);
                            } else {
                                self.compile_unhoisted_phaser_block(inner, PhaserBlockResult::Push);
                            }
                        } else if matches!(stmt, Stmt::Block(_)) {
                            // Genuine source `{ ... }` is a callframe.
                            self.compile_bare_block_inline(inner);
                        } else {
                            // `stmt` is a `SyntheticBlock` here (the other arm
                            // of this match) — see
                            // `compile_synthetic_block_inline`.
                            self.compile_sequence_value(stmt);
                        }
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    s if Self::stmt_nets_a_stack_value(s) => {
                        // A `given`/`when`/`default` statement leaves its value
                        // on the stack (ADR-0052) — that IS the block's value,
                        // so return before the trailing `LoadNil` buries it.
                        self.rw_tail_branch = rw_branch;
                        self.compile_stmt(stmt);
                        self.rw_tail_branch = false;
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    s if self.compile_type_decl_value(s) => {
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // A block-final `if` yields its taken branch's value.
                    // Use the bound form so pointy topics also flow through.
                    Stmt::If {
                        cond,
                        then_branch,
                        else_branch,
                        binding_var,
                        is_statement_modifier,
                        ..
                    } => {
                        self.rw_tail_branch = rw_branch;
                        self.compile_do_if_expr_bound(
                            cond,
                            then_branch,
                            else_branch,
                            binding_var,
                            *is_statement_modifier,
                        );
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Whenever { .. } => {
                        // A block-final `whenever` is the value of `do { ... }`.
                        // Let the opcode put its Tap on the ordinary value stack.
                        let saved_yields_value = self.do_stmt_yields_value;
                        self.do_stmt_yields_value = true;
                        self.compile_stmt(stmt);
                        self.do_stmt_yields_value = saved_yields_value;
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::SubDecl { name, .. }
                    | Stmt::ProtoDecl {
                        name,
                        is_method: false,
                        ..
                    } => {
                        self.compile_stmt(stmt);
                        self.compile_expr(&Expr::CodeVar(name.resolve()));
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Call { name, args, .. } => {
                        // Tail statement call is the block's value — including
                        // named/slip args (compile_tail_stmt_call_value).
                        self.compile_tail_stmt_call_value(*name, args);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // A block-final declaration carrying a variable TRAIT is
                    // the one shape this hand-inlined arm cannot serve. A
                    // CONTAINER trait (`is SetHash`, `is BagHash`, `is Buf`)
                    // replaces the declared container and `is default(...)`
                    // embeds a default in it, so both have to be applied AFTER
                    // the store and the container read back -- while this arm
                    // yields the value from a `Dup` taken BEFORE it. It emitted
                    // no `ApplyVarTrait` at all, so `my $z = do { my %u is
                    // SetHash }` was a plain `Hash` (GH #7583). The
                    // expression-position path already applies the traits and
                    // reads the container back, so route the declaration
                    // through it rather than growing a second copy of the rule.
                    // A sigilless term declaration (`my \x = 42` as a value) is the
                    // value of the term it declares.
                    Stmt::VarDecl { name, marks, .. } if marks.term != TermMark::No => {
                        self.compile_stmt(stmt);
                        self.compile_expr(&Expr::BareWord(name.clone()));
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::VarDecl {
                        name,
                        custom_traits,
                        constant,
                        ..
                    } if custom_traits.iter().any(|(t, _)| !t.starts_with("__"))
                        // A sigil-less constant's term-namespace storage
                        // (#9962) is likewise set up by that path only.
                        || crate::term_names::is_term_constant_decl(
                            name,
                            *constant,
                        ) =>
                    {
                        self.compile_expr_do_stmt(stmt);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // A block-final scalar `:=` declaration (`my $w := $z`)
                    // must alias the RHS container exactly like the statement
                    // form: the hand-inlined arm below only stores a copy of the
                    // RHS value, so the binding silently became a snapshot. A
                    // class body compiles every statement as its own chunk, so
                    // each of its `my $w := $z` is block-final here and the
                    // class's methods then read a stale value (#10682). Route
                    // the declaration through the statement compile (which
                    // emits the `WrapVarRef` + `MarkBindContext` bind) and read
                    // the bound variable back as the block's value.
                    Stmt::VarDecl {
                        name, marks, bind, ..
                    } if (marks.bound || bind.is_some()) && !name.starts_with(['@', '%']) => {
                        self.compile_stmt(stmt);
                        self.emit_get_named_var(name);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // A block-final `my $*x = ...` is the statement form's
                    // declaration too: the hand-inlined arm below stores into
                    // the ENCLOSING scope's slot for the name (no slot of its
                    // own), so the block's exit had nothing to take back and
                    // the declaration outlived its block (#16199).
                    Stmt::VarDecl {
                        name,
                        is_state: false,
                        is_our: false,
                        constant: None,
                        is_dynamic: true,
                        ..
                    } if !name.starts_with(['@', '%']) => {
                        self.compile_stmt(stmt);
                        self.emit_get_named_var(name);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // An Array or a Hash is the variable's value, not its
                    // initializer: `do { my @z = 7, 8 }` answers `[7, 8]`.
                    Stmt::VarDecl {
                        name,
                        constant: None,
                        marks,
                        ..
                    } if !marks.bound && name.starts_with(['@', '%']) => {
                        self.compile_stmt(stmt);
                        self.emit_get_named_var(name);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // So is a `my`/`state` that hides an enclosing variable: the
                    // arm below stores a slot-less one by name, which wrote
                    // that variable's container (`sub f { { my $x = 3 } }`
                    // changed the outer `$x`, #23440).
                    Stmt::VarDecl {
                        name,
                        is_our: false,
                        constant: None,
                        ..
                    } if Self::is_plain_lexical_name(name.trim_start_matches(['@', '%', '&']))
                        && (self.enclosing_scope_may_declare(name)
                            || self.local_map.contains_key(name)) =>
                    {
                        self.compile_stmt(stmt);
                        self.emit_get_named_var(name);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::VarDecl {
                        name,
                        expr,
                        is_state,
                        is_our,
                        is_dynamic: ast_is_dynamic,
                        type_constraint,
                        custom_traits,
                        has_initializer,
                        constant,
                        bind,
                        marks,
                        where_constraint,
                        ..
                    } => {
                        // my $x = expr in block-final position: declare and return value
                        // A dynamic ($*x) declaration here still needs the same
                        // X::Dynamic::Package / X::Dynamic::Postdeclaration checks
                        // as the ordinary (non-tail) `Stmt::VarDecl` compile arm —
                        // this is a separate, hand-inlined compile path (needed so
                        // a block-final declaration yields its value), not a
                        // reason to silently skip them.
                        if self.check_dynamic_var_decl_errors(name) {
                            self.pop_dynamic_scope_lexical(saved);
                            return;
                        }
                        // `use variables :D/:U`'s implicit smiley (#9990).
                        let pragma_type_constraint = self
                            .variables_pragma_constraint(
                                name,
                                *is_our,
                                type_constraint.as_deref(),
                                *constant,
                            )
                            .map(Some);
                        let type_constraint =
                            pragma_type_constraint.as_ref().unwrap_or(type_constraint);
                        let named_coercion = Self::named_coercion_constraint(type_constraint);
                        let type_constraint = named_coercion.as_ref().unwrap_or(type_constraint);
                        let where_type = self
                            .where_constraint_subset(
                                name,
                                where_constraint.as_deref(),
                                type_constraint,
                            )
                            .map(Some);
                        let type_constraint = where_type.as_ref().unwrap_or(type_constraint);
                        // Record for an enclosing scope-isolating do-block.
                        self.record_block_decl(name);
                        let is_dynamic = *ast_is_dynamic || self.var_is_dynamic(name);
                        let name_idx = self.code.add_constant(Value::str(name.clone()));
                        self.code.emit(OpCode::SetVarDynamic {
                            name_idx,
                            dynamic: is_dynamic,
                            local_slot: None,
                            reset: if !*is_state
                                && !*is_our
                                && !constant.is_some()
                                && !name.starts_with('@')
                                && !name.starts_with('%')
                            {
                                DeclReset::Fresh
                            } else {
                                DeclReset::Keep
                            },
                            type_follows: false,
                            bind_declaration: false,
                            shadows_by_name: false,
                        });
                        // Register the declared type constraint (e.g. `my Int %h`)
                        // so element type-checks and `:=` bind type-checks see it,
                        // mirroring the non-final VarDecl path. Without this a
                        // block-final typed declaration silently loses its type.
                        if let Some(tc) = type_constraint {
                            let tc_idx = self.code.add_constant(Value::str(tc.clone()));
                            let tc_idx = self.written_type_constant(tc_idx);
                            self.code.emit(OpCode::SetVarType { name_idx, tc_idx });
                            self.local_types.insert(name.clone(), tc.clone());
                        } else if !*is_our {
                            // As for a non-final declaration (#21120).
                            self.local_types.remove(name.as_str());
                        }
                        self.note_native_view(name, marks.sigilless_decl, None);
                        if marks.bound && (name.starts_with('@') || name.starts_with('%')) {
                            // Bind context for @/% variables (e.g. `my %h := :{ }`):
                            // use SetLocal with MarkBindContext and MarkVarDeclContext
                            // to avoid the readonly check that SetGlobal performs.
                            self.compile_expr(expr);
                            self.code.emit(OpCode::Dup);
                            self.code.emit(OpCode::MarkBindContext);
                            self.code.emit(OpCode::MarkVarDeclContext);
                            let slot = self.declare_local(name);
                            self.code.emit(OpCode::SetLocal(slot));
                        } else {
                            if Self::uninit_untyped_scalar_defaults_to_any(
                                name,
                                expr,
                                type_constraint.as_deref(),
                                custom_traits,
                                *bind,
                                *has_initializer,
                            ) {
                                // Block-final uninitialized untyped scalar:
                                // seed and yield the Any type object
                                // (PLAN 8.5 step 3).
                                self.compile_expr(&Self::any_type_object_expr());
                            } else {
                                self.compile_expr(expr);
                            }
                            // Enforce a scalar type constraint here too, so a
                            // block-final `my Str $x := 3` raises
                            // X::TypeCheck::Binding instead of silently storing
                            // (or hitting the readonly check). Skip @/% and
                            // uninitialized typed decls (`my Str $x` -> Nil).
                            if let Some(tc) = type_constraint
                                && !name.starts_with('@')
                                && !name.starts_with('%')
                                && !matches!(expr, Expr::Literal(lit) if lit.is_nil())
                            {
                                let tc_idx = self.checked_type_constant(tc);
                                let display_name = format!("${}", name);
                                let var_name_idx = self.code.add_constant(Value::str(display_name));
                                let is_bind =
                                    *bind == Some(crate::ast::bind_decl::BindKind::Scalar);
                                if is_bind {
                                    self.code
                                        .emit(OpCode::TypeCheckBind(tc_idx, Some(var_name_idx)));
                                } else {
                                    // The guard above already excludes a Nil-literal
                                    // `expr`, so this is always a genuine explicit
                                    // initializer expression.
                                    self.code.emit(OpCode::TypeCheck(
                                        tc_idx,
                                        Some(var_name_idx),
                                        true,
                                        false,
                                    ));
                                }
                            }
                            if type_constraint.is_none()
                                && (*has_initializer
                                    || bind.is_some()
                                    || !Self::is_synthesized_decl_default(expr))
                            {
                                let store = if constant.is_some() {
                                    CodeVarStore::Constant
                                } else if bind.is_some() {
                                    CodeVarStore::Bind
                                } else {
                                    CodeVarStore::Assign
                                };
                                self.emit_code_var_check(name, expr, store);
                            }
                            self.code.emit(OpCode::Dup);
                            if readonly_marked_names.contains(&name.as_str()) {
                                // The var was just marked readonly (a `:=` scalar
                                // bind to a readonly RHS). Store via the
                                // declaration path so the readonly check is
                                // bypassed for this declaration's own initializer,
                                // mirroring the @/% bind path above.
                                if *bind == Some(crate::ast::bind_decl::BindKind::Scalar) {
                                    self.code.emit(OpCode::MarkScalarBindContext);
                                }
                                self.code.emit(OpCode::MarkVarDeclContext);
                                let slot = self.declare_local(name);
                                self.code.emit(OpCode::SetLocal(slot));
                            } else if !*is_our
                                && !*is_state
                                && !name.starts_with(['@', '%', '&', '*'])
                                && self.enclosing_scope_may_declare(name)
                            {
                                // The name is a variable of a scope around this
                                // code: a store by name could reach that one.
                                self.code.emit(OpCode::MarkVarDeclContext);
                                let slot = self.declare_marked_local(name, marks);
                                self.code.emit(OpCode::SetLocalDecl {
                                    slot,
                                    explicit_init: *has_initializer,
                                    typechecked: type_constraint.is_some(),
                                });
                            } else if !*is_our && !self.local_map.contains_key(name.as_str()) {
                                // A slot-less `my` stores env-only under its
                                // BARE name, exactly like an expression-position
                                // declaration (`expr_block.rs`): the
                                // `SetVarDynamic` above declared that name.
                                // `emit_set_named_var` would package-qualify it
                                // inside a class body (`A8::p`), and the free-var
                                // analysis then read the store as a write to the
                                // enclosing scope's same-named lexical, clobbering
                                // it through the caller-var writeback (#10751).
                                self.code
                                    .expr_declared_syms
                                    .insert(crate::symbol::Symbol::intern(name));
                                let idx = self.code.add_constant(Value::str(name.clone()));
                                self.emit_slotless_declaration_store(idx);
                            } else {
                                self.emit_set_named_var(name);
                            }
                        }
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // A sigil-less target: see `compile_when_tail_stmt_inner`.
                    Stmt::Assign {
                        name,
                        target_is_sigilless: true,
                        ..
                    } => {
                        self.compile_stmt(stmt);
                        self.rw_tail_branch = rw_branch;
                        self.emit_tail_var_stmt_value(stmt, name, true);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Assign { name, op, .. } => {
                        // As in `compile_when_tail_stmt_inner`, retain the
                        // complete bind lowering for a tail `:=`.  In
                        // particular, the two branches of an `if` inside a
                        // `when` commonly end in `$value := %hash<key>`; the
                        // bind markers must survive this value-position
                        // inlining or the alias becomes a detached snapshot.
                        if matches!(op, AssignOp::Bind) {
                            self.compile_stmt(stmt);
                            let effective_name = name;
                            if let Some(&slot) = self.local_map.get(effective_name) {
                                self.code.emit(OpCode::GetLocal(slot));
                            } else {
                                self.emit_variable_read_by_name(effective_name);
                            }
                            self.pop_dynamic_scope_lexical(saved);
                            return;
                        }
                        // $x = expr in block-final position: assign, then read
                        // the variable back, as `compile_when_tail_stmt_inner` does.
                        self.compile_stmt(stmt);
                        self.rw_tail_branch = rw_branch;
                        self.emit_tail_var_stmt_value(stmt, name, true);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    // `let $x = 42` in block-final position is an assignment
                    // too, so the block's value is the assigned one — and that
                    // is exactly what `OpCode::LetBlock` reads to decide whether
                    // the block succeeded (#7646).
                    Stmt::Let { .. } | Stmt::TempMethodAssign { .. } => {
                        self.compile_let_stmt_as_value(stmt);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Phaser {
                        kind: PhaserKind::Begin | PhaserKind::Check | PhaserKind::Init,
                        body,
                        ..
                    } => {
                        // Phasers in block-final position should leave their
                        // last expression value on the stack (e.g. when used
                        // inside string interpolation blocks).
                        if self.emit_block_placeholder_die(body) {
                            self.pop_dynamic_scope_lexical(saved);
                            return;
                        }
                        self.compile_block_inline(body);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    Stmt::Say(_)
                    | Stmt::Put(_)
                    | Stmt::Print(_)
                    | Stmt::Note(_)
                    | Stmt::Take(..) => {
                        self.compile_tail_builtin_value(stmt);
                        self.pop_dynamic_scope_lexical(saved);
                        return;
                    }
                    _ => {}
                }
            }
            // ADR-0052: a `given`/`when`/`default` statement nets one stack
            // value. A non-last one must be popped, or it would shadow the
            // block's real tail value (the stack top wins). The last one is
            // handled by the `stmt_nets_a_stack_value` arm above, which returns
            // before the trailing `LoadNil`.
            if is_last {
                self.unsunk_tail = true;
                self.compile_stmt(stmt);
            } else {
                self.compile_stmt_discarding_value(stmt);
            }
        }
        // If last statement wasn't an expression, push Nil
        self.code.emit(OpCode::LoadNil);
        self.pop_dynamic_scope_lexical(saved);
    }
}
