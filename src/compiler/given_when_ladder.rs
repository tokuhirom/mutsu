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
//! This first stage (R1) takes only ladders that cannot meet a `succeed` or
//! `proceed` from anywhere but their own source, which this scan refuses:
//!
//! - every `when` and the `default` sit at the body's top level, the last
//!   statement is a `default`, and no `when` is a statement modifier;
//! - every matcher is a literal (`when 0`, `when "x"`): its smartmatch runs no
//!   user code;
//! - every clause body passes ADR-19613's slot-closed scan and the alias scan
//!   of `for_topic_alias`, which calls no user code, and has no phaser, no
//!   `CATCH`/`CONTROL` and no placeholder;
//! - the other top-level statements pass the slot-closed scan.
//!
//! A ladder whose clauses call user code keeps the compound `Given` until
//! ADR-22515 D4 (catching a callee's `succeed`/`proceed` at the range boundary)
//! lands. `MUTSU_GIVEN_FLATTEN=off` keeps every ladder on `Given`.

use crate::ast::Stmt;
use crate::opcode::{OpCode, WhenMatcherKind};

/// Whether ladders may be flattened (`MUTSU_GIVEN_FLATTEN=off` says no). Part
/// of the compile cache key (`compile_inputs::environment_fingerprint`).
fn flatten_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_GIVEN_FLATTEN").as_deref() != Ok("off"))
}

impl super::Compiler {
    /// Whether `body`, a `given` body, is a ladder R1 flattens (see the module
    /// doc).
    // Cost: O(n), n = AST nodes of the body.
    pub(super) fn given_ladder_shape(body: &[Stmt], topic_readonly: bool) -> bool {
        if !flatten_enabled() || !matches!(body.last(), Some(Stmt::Default(_))) {
            return false;
        }
        let clause_ok = |cb: &[Stmt]| {
            super::given_topic_slot::topic_slot_closed(cb, topic_readonly)
                && super::for_topic_alias::topic_alias_unobservable(cb)
                && !Self::has_inline_scope_phasers(cb)
                && !Self::has_catch_or_control(cb)
                && Self::inlined_body_caret_placeholders(cb).is_empty()
        };
        let mut whens = 0usize;
        for (i, s) in body.iter().enumerate() {
            let ok = match s {
                Stmt::When {
                    cond,
                    body: cb,
                    is_statement_modifier: false,
                } => {
                    whens += 1;
                    Self::when_matcher_kind(cond) == WhenMatcherKind::Literal && clause_ok(cb)
                }
                Stmt::Default(cb) => i + 1 == body.len() && clause_ok(cb),
                other => super::given_topic_slot::topic_slot_closed(
                    std::slice::from_ref(other),
                    topic_readonly,
                ),
            };
            if !ok {
                return false;
            }
        }
        whens > 0
    }

    /// Compile a ladder [`Self::given_ladder_shape`] accepted, between its
    /// `GivenEnter` and `GivenLeave`, with the topic in `slot`.
    pub(super) fn compile_given_ladder(&mut self, body: &[Stmt], slot: u32) {
        let mut ends = Vec::new();
        for s in body {
            match s {
                Stmt::When { cond, body: cb, .. } => {
                    self.compile_expr(cond);
                    self.code.emit(OpCode::WhenTest {
                        slot,
                        matcher_kind: Self::when_matcher_kind(cond),
                    });
                    let next = self.code.emit(OpCode::JumpIfFalse(0));
                    self.compile_ladder_clause_body(cb);
                    ends.push(self.code.emit(OpCode::Jump(0)));
                    self.code.patch_jump(next);
                }
                Stmt::Default(cb) => self.compile_ladder_clause_body(cb),
                other => self.compile_stmt(other),
            }
        }
        for end in ends {
            self.code.patch_jump(end);
        }
    }

    /// A clause body, compiled as the `When` arm compiles it (a block-local
    /// scope when it declares one, a fresh `state`), leaving its value.
    fn compile_ladder_clause_body(&mut self, body: &[Stmt]) {
        let block_local_idx = Self::branch_declares_block_local(body).then(|| {
            self.code.emit(OpCode::BlockLocalScope {
                body_end: 0,
                succeed_boundary: false,
            })
        });
        let saved_scope = self.push_dynamic_scope_lexical();
        let state_reset = self.emit_branch_state_reset(body, false);
        for (i, s) in body.iter().enumerate() {
            if i + 1 == body.len() {
                if !self.compile_when_tail_stmt(s) {
                    self.compile_stmt(s);
                }
            } else {
                self.compile_stmt(s);
            }
        }
        self.patch_nested_block_state_reset(state_reset);
        self.pop_dynamic_scope_lexical(saved_scope);
        if let Some(idx) = block_local_idx {
            self.code.patch_block_local_body_end(idx);
        }
    }
}
