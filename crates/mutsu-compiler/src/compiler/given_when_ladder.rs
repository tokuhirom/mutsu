//! A `given` whose body is a `when`/`default` ladder, flattened into jumps
//! (ADR-22515).
//!
//! The ladder compiles like ADR-19875's when-free `given`: `GivenEnter`, the
//! body inline, `GivenLeave`. Each `when` becomes its matcher, a `WhenTest`
//! against the topic slot and a `JumpIfFalse` to the next clause; a matched
//! clause body leaves its value and jumps to the end of the ladder, where
//! `GivenLeave` turns it into the `given`'s value. No succeed signal, no
//! nested range per clause, no `$_` in the env.
//!
//! A ladder flattens when:
//!
//! - every `when` and the `default` sit at the body's top level, the last
//!   statement is a `default` or a `when` (whose failed test then is the
//!   `given`'s value, `WhenTest::keep_falsy`), and no `when` is a statement modifier;
//! - every matcher is a literal or passes ADR-19613's slot-closed scan;
//! - every clause body passes the slot-closed scan (which refuses `succeed`,
//!   `proceed` and a nested `when`) and has no phaser, no `CATCH`/`CONTROL`
//!   and no placeholder;
//! - the other top-level statements pass the slot-closed scan.
//!
//! A ladder whose matchers are all literals and whose other statements call no
//! user code (the alias scan of `for_topic_alias`) cannot meet a `succeed` or
//! `proceed` from a callee: its `GivenEnter` carries nothing, and it may run
//! natively (D3). Any other ladder's `GivenEnter` carries a [`LadderCatch`]:
//! the interpreter loop running it resumes a callee's `succeed` at the
//! `GivenLeave` and a callee's `proceed` at the next clause's test
//! (`Interpreter::ladder_catch`, D4). Such a ladder stays interpreted.
//! `MUTSU_GIVEN_FLATTEN=off` keeps every ladder on `Given`.

use crate::ast::{Expr, Stmt};
use crate::opcode::{LadderCatch, LadderClause, OpCode, WhenMatcherKind};

/// Whether ladders may be flattened (`MUTSU_GIVEN_FLATTEN=off` says no). Part
/// of the compile cache key (`compile_inputs::environment_fingerprint`).
fn flatten_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_GIVEN_FLATTEN").as_deref() != Ok("off"))
}

impl super::Compiler {
    /// How `body`, a `given` body, flattens (see the module doc): `None`
    /// keeps the compound `Given`; `Some(false)` is a ladder no user code can
    /// leave by `succeed`/`proceed` (R1); `Some(true)` one whose clause bodies
    /// or matchers may call user code, so its `GivenEnter` carries a
    /// [`LadderCatch`] (D4).
    // Cost: O(n), n = AST nodes of the body.
    pub(super) fn given_ladder_shape(body: &[Stmt], topic_readonly: bool) -> Option<bool> {
        if !flatten_enabled() || !matches!(body.last(), Some(Stmt::Default(_) | Stmt::When { .. }))
        {
            return None;
        }
        let slot_closed = |cb: &[Stmt]| {
            super::given_topic_slot::topic_slot_closed(cb, topic_readonly)
                && !Self::has_inline_scope_phasers(cb)
                && !Self::has_catch_or_control(cb)
                && Self::import_region_start(cb).is_none()
                && Self::inlined_body_caret_placeholders(cb).is_empty()
        };
        // Whether a clause body or matcher runs no user code at all.
        let call_free = |cb: &[Stmt]| super::for_topic_alias::topic_alias_unobservable(cb);
        let mut whens = 0usize;
        let mut catching = false;
        for (i, s) in body.iter().enumerate() {
            let ok = match s {
                Stmt::When {
                    cond,
                    body: cb,
                    is_statement_modifier: false,
                } => {
                    whens += 1;
                    let literal = Self::when_matcher_kind(cond) == WhenMatcherKind::Literal;
                    catching |= !literal || !call_free(cb);
                    slot_closed(cb)
                        && (literal
                            || super::given_topic_slot::topic_slot_closed(
                                &[Stmt::Expr(cond.clone())],
                                topic_readonly,
                            ))
                }
                Stmt::Default(cb) => {
                    catching |= !call_free(cb);
                    i + 1 == body.len() && slot_closed(cb)
                }
                other => {
                    let stmt = std::slice::from_ref(other);
                    // A `succeed` in a call ahead of the clauses ends the ladder.
                    catching |= !call_free(stmt);
                    super::given_topic_slot::topic_slot_closed(stmt, topic_readonly)
                }
            };
            if !ok {
                return None;
            }
        }
        (whens > 0).then_some(catching)
    }

    /// Compile a ladder [`Self::given_ladder_shape`] accepted, between its
    /// `GivenEnter` at `enter_idx` and `GivenLeave`, with the topic in `slot`.
    /// A `catching` ladder gets its [`LadderCatch`] table (ADR-22515 D4).
    pub(super) fn compile_given_ladder(
        &mut self,
        body: &[Stmt],
        slot: u32,
        enter_idx: usize,
        catching: bool,
    ) {
        let mut ends = Vec::new();
        // Each clause body's range and the jump to patch to the next test.
        let mut clauses: Vec<(u32, u32, Option<usize>)> = Vec::new();
        for (i, s) in body.iter().enumerate() {
            match s {
                Stmt::When { cond, body: cb, .. } => {
                    self.compile_expr(cond);
                    self.code.emit(OpCode::WhenTest {
                        slot,
                        matcher_kind: Self::when_matcher_kind(cond),
                        keep_falsy: i + 1 == body.len(),
                    });
                    let next = self.code.emit(OpCode::JumpIfFalse(0));
                    let body_start = self.code.current_pos() as u32;
                    self.compile_ladder_clause_body(cb);
                    clauses.push((body_start, self.code.current_pos() as u32, Some(next)));
                    ends.push(self.code.emit(OpCode::Jump(0)));
                    self.code.patch_jump(next);
                }
                Stmt::Default(cb) => {
                    let body_start = self.code.current_pos() as u32;
                    self.compile_ladder_clause_body(cb);
                    clauses.push((body_start, self.code.current_pos() as u32, None));
                }
                other => self.compile_stmt(other),
            }
        }
        for end in ends {
            self.code.patch_jump(end);
        }
        if !catching {
            return;
        }
        // `GivenLeave` comes right after the ladder; a `proceed` past the
        // last clause resumes there with no clause value, as `Given` ends.
        let end = self.code.current_pos() as u32;
        let clauses = clauses
            .into_iter()
            .map(|(body_start, body_end, next)| LadderClause {
                body_start,
                body_end,
                next: next.map_or(end, |j| match self.code.ops[j] {
                    OpCode::JumpIfFalse(t) => t as u32,
                    _ => end,
                }),
            })
            .collect();
        if let OpCode::GivenEnter { catch, .. } = &mut self.code.ops[enter_idx] {
            *catch = Some(Box::new(LadderCatch { end, clauses }));
        }
    }

    /// A `do given` (or a `given` whose value is used) over the topic on the
    /// stack, flattened as the statement `given` is. `false`, with nothing
    /// emitted, when `body` is no such ladder or needs a scope the jumps do
    /// not give it.
    // Cost: O(n), n = AST nodes of the body.
    pub(super) fn compile_value_given_ladder(
        &mut self,
        topic: &Expr,
        body: &[Stmt],
        topic_readonly: bool,
        tagged_source: bool,
    ) -> bool {
        if body.first().is_some_and(|first| {
            crate::ast::var_marks::restores_pointy_given_topic(first)
                || crate::ast::var_marks::binds_plain_pointy_topic(first)
        }) || body.iter().any(Self::declares_pointy_param)
            || self.branch_takes_names_back(body)
            || Self::has_let_deep(body)
            || Self::given_body_needs_phaser_scope(body)
            || Self::has_catch_or_control(body)
            || super::body_scans::declares_dynamic_local(body)
        {
            return false;
        }
        let Some(catching) = Self::given_ladder_shape(body, topic_readonly) else {
            return false;
        };
        let slot = self.alloc_fresh_local(crate::symbol::wk::given_topic().as_str());
        let enter_idx = self.code.emit(OpCode::GivenEnter {
            slot,
            topic_readonly,
            tagged_source,
            catch: None,
        });
        let topic_native = self.native_item_type(topic);
        let topic_scope = self.enter_topic_slot_scope(
            Some(slot),
            topic_readonly,
            matches!(super::topic_choice::peel_grouped(topic), Expr::Literal(_)),
        );
        let outer_native = self.enter_native_topic(topic_native);
        let outer_when = self.enter_when_block(body, true);
        let mut saved_scope = self.push_dynamic_scope_lexical();
        self.open_own_match_var(&mut saved_scope, body);
        let state_reset = self.emit_branch_state_reset(body, false);
        self.begin_block_lexical_routines(body);
        self.compile_given_ladder(body, slot, enter_idx, catching);
        self.patch_nested_block_state_reset(state_reset);
        self.pop_dynamic_scope_lexical(saved_scope);
        self.in_when_block = outer_when;
        self.leave_native_topic(outer_native);
        self.leave_topic_slot_scope(topic_scope);
        self.code.emit(OpCode::GivenLeave);
        true
    }

    /// A clause body, compiled as the `When` arm compiles it (a block-local
    /// scope when it declares one, a fresh `state`), leaving its value.
    fn compile_ladder_clause_body(&mut self, body: &[Stmt]) {
        let block_local_idx = self.branch_takes_names_back(body).then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        let mut saved_scope = self.push_dynamic_scope_lexical();
        self.open_own_match_var(&mut saved_scope, body);
        self.hoist_sub_decls(body, true);
        let state_reset = self.emit_branch_state_reset(body, false);
        for (i, s) in body.iter().enumerate() {
            if i + 1 == body.len() {
                if !self.compile_when_tail_stmt(s) {
                    self.compile_stmt(s);
                }
            } else {
                self.compile_stmt_before_value(s);
            }
        }
        self.patch_nested_block_state_reset(state_reset);
        self.pop_dynamic_scope_lexical(saved_scope);
        if let Some(idx) = block_local_idx {
            self.code.patch_block_local_body_end(idx);
        }
    }
}
