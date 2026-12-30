//! One `if`/`elsif`/`else` chain lowering, shared by both source positions.
//!
//! Like `for` (see `control_for.rs`), an `if` chain can be written as a
//! statement or as an expression that produces the taken branch's value. The
//! two used to be compiled by two independent implementations — the `Stmt::If`
//! arm of [`Compiler::compile_stmt`] and `compile_do_if_expr_bound` in
//! `helpers_do_expr.rs` — whose shared skeleton (condition, the duplicated
//! condition value that feeds `@_`/placeholder binding, the jump/patch
//! structure, the pointy-topic scope, the `elsif` recursion) was written out
//! twice and drifted: the statement copy was the one that grew the
//! statement-modifier placeholder guard, and only later did the value copy catch
//! up.
//!
//! This module is the single lowering. [`IfPosition`] selects the two things
//! that genuinely differ: how a branch body is emitted, and whether the chain
//! leaves a value behind.

use super::*;

/// The source position an `if` chain is being compiled for.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum IfPosition {
    /// `if EXPR { ... }` as a statement: the chain leaves nothing on the stack,
    /// and a branch body may be any statement shape (phasers, topic mutation,
    /// block-local declarations).
    Statement,
    /// `do if EXPR { ... }` / a routine's tail `if`: the chain leaves exactly
    /// one value on the stack. Callers gate this on
    /// [`Compiler::do_if_branch_supported`], which rejects the branch shapes the
    /// statement-only emitters above handle.
    Value,
}

impl Compiler {
    /// Compile an `if`/`elsif`/`else` chain, honouring an optional per-branch
    /// topic binding (`if EXPR -> $v { ... }`).
    ///
    /// When `binding_var` is `Some`, the condition value is bound to `$v` for
    /// the `then` branch — desugared exactly like `{ my $v = EXPR; if $v { ... }
    /// }` — so the branch does not leave `$v` (or `$_`) reading the enclosing
    /// topic. Inner `elsif`s thread their own binding through the recursion.
    ///
    /// Statement callers run the statement-level pre-checks (heredoc scope
    /// errors, constant-condition branch resolution) before calling this; both
    /// rewrite or replace the whole chain, so they are not part of the lowering.
    pub(super) fn compile_if_construct(
        &mut self,
        cond: &Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        binding_var: &Option<String>,
        is_statement_modifier: bool,
        position: IfPosition,
    ) {
        let rewritten;
        let then_branch =
            if is_statement_modifier && let Some(body) = self.hoist_feed_body(then_branch) {
                rewritten = body;
                &rewritten[..]
            } else {
                then_branch
            };
        // A branch's own `my $*x` shadows the enclosing dynamic binding for the
        // branch only. The shadow-only restore of a branch scope does not take
        // an env-mirrored dynamic back, so such a branch runs as a real block.
        let (then_block, else_block);
        let (then_branch, else_branch) = if is_statement_modifier {
            (then_branch, else_branch)
        } else {
            // In value position a plain block-local `my` runs as a real block
            // too: the statement-position scope (`BlockLocalScope`) is a nested
            // run a suspended `gather` cannot re-enter, and a value branch that
            // is not one leaves its env mirror behind (#14801).
            let plain_my = position == IfPosition::Value;
            then_block = super::body_scans::scope_dynamic_branch(then_branch, plain_my);
            else_block = super::body_scans::scope_dynamic_branch(else_branch, plain_my);
            (
                then_block.as_deref().unwrap_or(then_branch),
                else_block.as_deref().unwrap_or(else_branch),
            )
        };
        let own_param = self.if_param_in_branch(binding_var, then_branch, else_branch);
        let (binding_var, then_branch) = match &own_param {
            Some((hidden, branch)) => (hidden, &branch[..]),
            None => (binding_var, then_branch),
        };
        self.compile_if_construct_inner(
            cond,
            then_branch,
            else_branch,
            binding_var,
            is_statement_modifier,
            position,
        );
    }

    fn compile_if_construct_inner(
        &mut self,
        cond: &Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        binding_var: &Option<String>,
        is_statement_modifier: bool,
        position: IfPosition,
    ) {
        let value_mode = position == IfPosition::Value;
        // For the branches' tails only, never the condition (#23236).
        let rw_branch = std::mem::take(&mut self.rw_tail_branch);
        // A pointy `if EXPR -> $_ { }` binds a FRESH lexical `$_` (like `for ->
        // $_`), so its topic must NOT flow back to an enclosing `given $x`'s
        // source variable. `EnterPointyTopic` saves + clears `topic_source_var`
        // for the branch; `ExitPointyTopic` (at the end) restores it and the
        // outer `$_`. Only the topic var `$_` needs it — a named pointy (`->
        // $v`) declares its own lexical.
        let pointy_topic_scope = binding_var
            .as_deref()
            .is_some_and(|v| v.trim_start_matches('$') == "_");
        if pointy_topic_scope {
            self.code.emit(OpCode::EnterPointyTopic);
        }
        // A bare `if EXPR { ... }` block receives the condition value as `@_` in
        // Raku, and a scalar placeholder in it receives that same value (like
        // `if EXPR -> $a { ... }`), so `if 42 { $^a.say }` prints 42. The bind
        // itself (and the arity failure when the branch declares more
        // placeholders than the single condition value satisfies) is ADR-0048
        // D3's shared `emit_inlined_body_placeholder_binds`.
        //
        // An `if`/`unless`/`with`/`without` STATEMENT MODIFIER (including the
        // synthetic `If` that `with`/`without` desugar to) introduces no block of
        // its own — the oracle classifies it `Transparent` — so its "body"
        // placeholders are the enclosing routine's own parameters: `sub f { say
        // "$^a" if 1; 0 }; f(7)` must print 7, not the condition.
        // A statement modifier has no block, so its `@_` is the routine's own.
        let needs_at_underscore = binding_var.is_none()
            && !is_statement_modifier
            && self.branch_takes_own_args(cond, then_branch);
        let bind_cond_placeholders = binding_var.is_none() && !is_statement_modifier;
        let binds_cond_placeholder =
            bind_cond_placeholders && Self::inlined_body_binds_supplied_value(then_branch);
        let needs_cond_value = needs_at_underscore || binds_cond_placeholder;

        let binding_scope = binding_var
            .as_deref()
            .map(|param| self.open_if_param_scope(param));
        let mut deferred_container_decl = None;
        let mut has_element_source_capture = false;
        if let Some(var_name) = binding_var {
            // Desugar `if EXPR -> $var { BODY }` into `{ my $var = EXPR; if $var
            // { BODY } }`. A binding never coexists with `needs_cond_value`
            // (both placeholder paths require `binding_var.is_none()`).
            let (desugared_cond, deferred) = self.compile_if_binding_decl(var_name, cond);
            deferred_container_decl = deferred;
            self.compile_condition_expr(&desugared_cond);
        } else {
            self.exempt_condition(cond);
            has_element_source_capture =
                self.with_element_capture(then_branch, else_branch, cond, |c| {
                    if needs_cond_value || !else_branch.is_empty() {
                        c.compile_condition_expr(cond)
                    } else {
                        c.compile_tested_condition(cond)
                    }
                });
        }
        if needs_cond_value {
            // Duplicate the condition value: one copy for `JumpIfFalse`'s
            // truthiness test, one for `@_` / the placeholder in the then branch.
            self.code.emit(OpCode::Dup);
        }
        let else_args = self.keep_condition_for_else(else_branch, is_statement_modifier);
        let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_if_binding_container_decl(&deferred_container_decl);
        let mut saved_args = None;
        if needs_at_underscore {
            // Flatten the duplicated condition into the branch's own `@_`.
            saved_args = Some(self.emit_if_args_bind(cond));
        } else if bind_cond_placeholders {
            // ADR-0048 D3's shared bind: binds every placeholder the branch
            // declares that the single condition value can satisfy, and raises
            // raku's "Too few positionals passed" for the rest. Emitted inside
            // the taken branch so a never-taken `if 0 { "$^a $^b" }` raises
            // nothing, matching raku.
            self.emit_inlined_body_placeholder_binds(then_branch, ArgSupply::Condition);
        }
        // A branch is a block literal the enclosing block re-clones on every
        // execution, so its own `state` restarts each time — see
        // `OpCode::ResetStateLocals`.
        let then_state_reset = self.emit_branch_state_reset(then_branch, is_statement_modifier);
        self.with_element_tag_pending = has_element_source_capture;
        self.rw_tail_branch = rw_branch;
        self.compile_if_branch(then_branch, position, is_statement_modifier);
        self.with_element_tag_pending = false;
        self.patch_nested_block_state_reset(then_state_reset);
        if let Some(saved) = saved_args {
            self.emit_if_args_restore(saved);
        }

        // A statement-position chain with no `else` simply falls through; a
        // value-position one still has to leave something behind.
        if else_branch.is_empty() && !value_mode {
            if has_element_source_capture || needs_cond_value {
                // The false branch only: the taken branch's topicalizing
                // `given` already consumed the element-source tag, so it is
                // the untaken `with %h<k> { }` that must drop it -- left
                // pending, the next `given` (`$_ = v without $x`, even in
                // another routine) aliased that element instead of its own
                // topic and lost its writeback (PDF::Font::Loader::CSS).
                // Likewise pop the leftover duplicated condition value here
                // (JumpIfFalse consumed one copy; the taken branch consumed
                // the other binding `@_` / the placeholder). Falling through
                // into the Pop would eat the caller's stack slot.
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_else);
                if has_element_source_capture {
                    self.code.emit(OpCode::ClearElementSource);
                }
                if needs_cond_value {
                    self.code.emit(OpCode::Pop);
                }
                self.code.patch_jump(jump_end);
            } else {
                self.code.patch_jump(jump_else);
            }
        } else {
            let jump_end = self.code.emit(OpCode::Jump(0));
            self.code.patch_jump(jump_else);
            // A `with X { } else { }` else-block topicalizes the same element
            // (`$_ = v` stores into `%h<k>`), so its `given` consumes the tag;
            // any other else shape must not inherit it.
            let else_topicalizes = matches!(else_branch, [Stmt::Given { .. }]);
            if has_element_source_capture && !else_topicalizes {
                self.code.emit(OpCode::ClearElementSource);
            }
            if needs_cond_value {
                self.code.emit(OpCode::Pop);
            }
            if else_branch.is_empty() {
                // Value position: an untaken `if` yields an empty Slip, so it
                // vanishes in list context.
                let empty_idx = self.code.add_constant(Value::slip(vec![]));
                self.code.emit(OpCode::LoadConst(empty_idx));
            } else if else_branch.len() == 1
                && let Stmt::If {
                    cond: inner_cond,
                    then_branch: inner_then,
                    else_branch: inner_else,
                    binding_var: inner_binding,
                    is_statement_modifier: inner_is_modifier,
                    ..
                } = &else_branch[0]
            {
                match position {
                    // Statement position re-enters `compile_stmt` so the `elsif`
                    // gets the statement-level pre-checks (heredoc scope,
                    // constant-condition folding) too, inside the same branch
                    // state-reset bracket the non-`elsif` else gets.
                    IfPosition::Statement => {
                        let else_state_reset =
                            self.emit_branch_state_reset(else_branch, is_statement_modifier);
                        self.compile_stmt(&else_branch[0]);
                        self.patch_nested_block_state_reset(else_state_reset);
                    }
                    // Value position recurses directly: `compile_stmt` would
                    // compile the `elsif` for effect and leave no value.
                    IfPosition::Value => {
                        self.rw_tail_branch = rw_branch;
                        self.compile_if_construct(
                            inner_cond,
                            inner_then,
                            inner_else,
                            inner_binding,
                            *inner_is_modifier,
                            position,
                        );
                    }
                }
            } else {
                let saved_args = else_args.map(|value| self.emit_else_args_bind(value, cond));
                let else_state_reset =
                    self.emit_branch_state_reset(else_branch, is_statement_modifier);
                self.with_element_tag_pending = has_element_source_capture && else_topicalizes;
                self.rw_tail_branch = rw_branch;
                self.compile_if_branch(else_branch, position, is_statement_modifier);
                self.with_element_tag_pending = false;
                self.patch_nested_block_state_reset(else_state_reset);
                if let Some(saved) = saved_args {
                    self.emit_if_args_restore(saved);
                }
            }
            self.code.patch_jump(jump_end);
        }
        if let Some(scope) = binding_scope {
            self.close_if_param_scope(scope);
        }
        if pointy_topic_scope {
            self.code.emit(OpCode::ExitPointyTopic);
        }
    }

    /// Open the scope of an `if EXPR -> $x { }`: the parameter is the branch
    /// block's own lexical, not a declaration in the enclosing scope, so a
    /// same-named outer variable gets a distinct slot back when the `if` ends
    /// (`my $c = 7; if 8 -> $c { }; say $c` is 7). One that hides an outer
    /// variable also needs the run-time scope, for whatever reads that variable
    /// by name afterwards (#23436); the answer is the op
    /// [`Self::close_if_param_scope`] ends.
    // Cost: O(d + f), as `EnclosingNames::contains`.
    pub(super) fn open_if_param_scope(&mut self, param: &str) -> Option<usize> {
        let hides_outer = self.if_param_hides_outer(param);
        self.push_local_scope();
        self.mark_scope_no_block();
        hides_outer.then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        })
    }

    /// The hidden parameter and the `then` branch of an `if` that has an
    /// `else` (or `elsif`) and whose own parameter hides an enclosing
    /// variable: the branch declares the parameter, so that the `else` sees
    /// the enclosing one (#23436). `None` for any other `if`.
    // Cost: O(1) for an `if` without such a parameter; else O(n), n = AST
    // nodes of the branch.
    pub(super) fn if_param_in_branch(
        &self,
        binding_var: &Option<String>,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
    ) -> Option<(Option<String>, Vec<Stmt>)> {
        let param = binding_var.as_deref()?;
        if else_branch.is_empty() || !self.if_param_hides_outer(param) {
            return None;
        }
        let mut branch = then_branch.to_vec();
        let hidden = crate::rakuast::if_branch::hide_if_param(param, &mut branch)?;
        Some((Some(hidden), branch))
    }

    /// Whether an `if` parameter has the name of a variable visible around
    /// the `if`.
    // Cost: O(d + f), as `EnclosingNames::contains`.
    fn if_param_hides_outer(&self, param: &str) -> bool {
        // A sigilless name is kept under its `\\name` spelling.
        let name = param.trim_start_matches('$');
        name != "_" && (self.local_map.contains_key(name) || self.enclosing_scope_may_declare(name))
    }

    /// End what [`Self::open_if_param_scope`] opened.
    pub(super) fn close_if_param_scope(&mut self, scope: Option<usize>) {
        if let Some(idx) = scope {
            self.code.patch_block_local_body_end(idx);
        }
        self.pop_local_scope();
    }

    /// Compile the condition of an `if` with `compile`. When the `if` is the
    /// desugaring of a `with`/`without` on an element, the condition's own read
    /// of the element tags it as the source of the branch's topic; the answer
    /// tells whether it did.
    // Cost: O(b) plus the condition, b = statements of the branch.
    pub(super) fn with_element_capture(
        &mut self,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        cond: &Expr,
        compile: impl FnOnce(&mut Self),
    ) -> bool {
        let saved = self.with_element_source_capture.take();
        // Only the topicalizing `given` of a plain `with` consumes the tag.
        // A pointy `with X -> \v { }` has none; tagging it left the element
        // pending for the first `given`/`with` of any routine its body
        // called, which then wrote its own topic back into `X`.
        // The element itself is the container a writable parameter is bound
        // to, so the condition leaves that in the temp and tags nothing. An
        // element of anything but a variable (`with $o.list[0]`, `with f()[0]`)
        // has no name to be tagged by, and is left there for the topic too.
        let source = crate::with_desugar::condition_element_source(cond);
        let topic_writes = source.is_none()
            && then_branch.iter().any(|stmt| {
                matches!(stmt, Stmt::Given { body, .. }
                    if !topic_container::attribute_topic_unobservable(body))
            });
        let bound_to_param = topic_writes || then_branch.iter().any(
            |stmt| matches!(stmt, Stmt::Given { body, .. } if Self::has_writable_pointy_param(body)),
        ) || else_branch.iter().any(|stmt| {
            // The `else` topic is an element that may not exist yet.
            matches!(stmt, Stmt::Given { body, .. }
                if !topic_container::attribute_topic_unobservable(body))
        });
        let saved_reference = std::mem::replace(&mut self.with_temp_holds_element, bound_to_param);
        let capture = then_branch
            .iter()
            .any(|stmt| matches!(stmt, Stmt::Given { .. }) && !bound_to_param)
            .then_some(source)
            .flatten()
            .map(|(container, positionals)| {
                let observed = then_branch.iter().any(|stmt| {
                    matches!(stmt, Stmt::Given { body, .. }
                        if !topic_container::attribute_topic_unobservable(body))
                });
                (container, positionals, observed)
            });
        let captured = capture.is_some();
        self.with_element_source_capture = capture;
        compile(self);
        self.with_element_source_capture = saved;
        self.with_temp_holds_element = saved_reference;
        captured
    }

    /// Emit one branch body of an `if` chain for the position it is compiled in.
    fn compile_if_branch(
        &mut self,
        branch: &[Stmt],
        position: IfPosition,
        is_statement_modifier: bool,
    ) {
        match position {
            // The branch must leave exactly one value. `do_if_branch_supported`
            // (checked by every value-position caller) has already rejected a
            // phaser branch that also holds a CATCH/CONTROL; one with only
            // ENTER/LEAVE/... runs as a value-pushing phaser block scope.
            IfPosition::Value => {
                self.compile_if_value_branch_scoped(branch, is_statement_modifier, |c| {
                    if is_statement_modifier {
                        c.compile_modifier_body_value(branch)
                    } else if Self::has_inline_scope_phasers(branch) {
                        // A branch with ENTER/LEAVE/... phasers is a real block
                        // scope, as in statement position, and pushes its
                        // value (#20847).
                        c.compile_phaser_branch(branch, PhaserBlockResult::Push)
                    } else {
                        let own_topic = super::body_scans::rebinds_topic(branch);
                        c.in_topic_scope_if(own_topic, |c| c.compile_block_inline(branch))
                    }
                })
            }
            IfPosition::Statement => {
                self.compile_if_statement_branch_scoped(branch, is_statement_modifier)
            }
        }
    }

    /// Compile a statement-position branch, including the branch's own
    /// `let`/`temp` save frame. This is shared with constant-condition folding,
    /// which bypasses the ordinary `compile_if_construct` path.
    /// Told whether the branch is a STATEMENT MODIFIER's body rather than a
    /// block.
    ///
    /// A statement modifier is not a block, so it opens no `let`/`temp` scope:
    /// `temp $x = 2 with $c; say $x` must still see `2`, because the save is
    /// restored when the enclosing ROUTINE exits, not at the modifier. Emitting
    /// the `OpCode::LetBlock` frame for one restored it immediately, which was
    /// invisible for as long as the restore wrote only the frame's mirror slot
    /// and `env` -- nothing read those back for an attribute -- and became a
    /// destroyed attribute once the restore started writing `self`'s cell too
    /// (Template::Mustache's `temp $!logger.level = $_ with $log-level`).
    pub(super) fn compile_if_statement_branch_scoped(
        &mut self,
        branch: &[Stmt],
        is_statement_modifier: bool,
    ) {
        self.compile_if_statement_branch_body(branch, is_statement_modifier);
    }

    fn compile_if_statement_branch_body(&mut self, branch: &[Stmt], is_statement_modifier: bool) {
        if Self::has_inline_scope_phasers(branch) {
            // A branch with ENTER/LEAVE/KEEP/UNDO phasers is a real block
            // scope: its LEAVE must fire when the branch exits (OO::Monitors
            // unlocks its monitor lock this way).
            let needs_value = Self::has_real_let_deep(branch);
            let let_frame = Self::has_let_deep(branch).then(|| {
                self.code.emit(OpCode::LetBlock {
                    body_end: 0,
                    value_on_stack: needs_value,
                })
            });
            self.compile_phaser_branch(
                branch,
                if needs_value {
                    PhaserBlockResult::Push
                } else {
                    PhaserBlockResult::Discard
                },
            );
            if let Some(idx) = let_frame {
                self.code.patch_let_block_end(idx);
            }
            if needs_value {
                self.code.emit(OpCode::Pop);
            }
        } else if Self::body_mutates_topic(branch) {
            self.synthetic_block_body = true;
            self.next_body_wraps_construct = is_statement_modifier;
            self.compile_stmt(&Stmt::Block(branch.to_vec()));
        } else if !is_statement_modifier
            && (self.branch_takes_names_back(branch) || Self::branch_declares_routine(branch))
        {
            if Self::has_let_deep(branch) {
                self.compile_block_local_branch_with_let(branch);
            } else {
                self.compile_block_local_branch(branch);
            }
        } else if Self::has_let_deep(branch) && !is_statement_modifier {
            let needs_value = Self::has_real_let_deep(branch);
            let idx = self.code.emit(OpCode::LetBlock {
                body_end: 0,
                value_on_stack: needs_value,
            });
            self.with_branch_import_region(branch, is_statement_modifier, |c| {
                if needs_value {
                    c.compile_body_with_implicit_try_value(branch);
                } else {
                    c.compile_body_with_implicit_try(branch);
                }
            });
            self.code.patch_let_block_end(idx);
            if needs_value {
                // The frame peeks the body value to decide a real `let`, so
                // discard it after the branch has resolved its saves.
                self.code.emit(OpCode::Pop);
            }
        } else if is_statement_modifier {
            self.compile_modifier_body(branch);
        } else {
            self.with_branch_import_region(branch, is_statement_modifier, |c| {
                c.compile_body_with_implicit_try(branch)
            });
        }
    }

    /// Bracket an `if` branch body in an import region (#15698): a branch is a
    /// block, so its imports are lexical to it. A statement modifier is no block.
    /// The region sits inside the branch's other scope opcodes
    /// (`BlockLocalScope`, `LetBlock`), which restore the env wholesale on exit
    /// and so must close after the region's layer.
    pub(super) fn with_branch_import_region(
        &mut self,
        branch: &[Stmt],
        is_statement_modifier: bool,
        body: impl FnOnce(&mut Self),
    ) {
        if is_statement_modifier {
            body(self);
        } else {
            self.with_import_scope_region(branch, body);
        }
    }
}
