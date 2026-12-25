//! A `{ ... $_ ... }` block's body with its implicit topic in a local slot
//! (ADR-23196 C3).
//!
//! The block's own code reads `$_` by name, which the light closure call
//! cannot supply. A `.map` loop that hands the block one element at a time
//! runs this twin instead: the same ops at the same places, with every read of
//! `$_` turned into a read of slot 0. Captured variables keep their upvalue
//! indices, so the twin runs on the closure's own captures.

use crate::opcode::{CompiledCode, OpCode};
use std::sync::{Arc, OnceLock};

impl CompiledCode {
    /// The topic-in-a-slot twin of this block body, or `None` when it does
    /// more with its topic than read it, or has slots of its own.
    // Cost: O(n), n = the size of the chunk.
    pub fn derive_topic_param_code(&self) -> Option<Arc<CompiledCode>> {
        if self.is_routine || self.is_whatever_code || self.writes_topic || !self.locals.is_empty()
        {
            return None;
        }
        let topic = crate::symbol::wk::topic();
        let mut reads = false;
        let ops: Vec<OpCode> = self
            .ops
            .iter()
            .map(|op| match op {
                OpCode::GetGlobal(name, _) if self.const_sym(*name) == topic => {
                    reads = true;
                    OpCode::GetLocal(0)
                }
                op => op.clone(),
            })
            .collect();
        if !reads || !self.truth_tests_ignore_topic() {
            return None;
        }
        let mut twin = self.clone();
        twin.ops = ops;
        twin.is_pointy_block = true;
        twin.locals = vec![crate::symbol::wk::loop_topic().as_str().to_string()];
        // The memos that describe the ops or the slots start over.
        twin.light_closure_shape = OnceLock::new();
        twin.topic_param_code = OnceLock::new();
        twin.topic_element_code = OnceLock::new();
        twin.topic_call_code = OnceLock::new();
        twin.local_read_plain = OnceLock::new();
        twin.local_attr_keys = OnceLock::new();
        twin.method_site_static = OnceLock::new();
        twin.native_int_step_slots = OnceLock::new();
        twin.env_free_decl_slots = OnceLock::new();
        twin.local_sym_set = OnceLock::new();
        twin.mentioned_name_set = OnceLock::new();
        twin.capture_free_closure_memo = OnceLock::new();
        twin.upvalue_only_closure_memo = OnceLock::new();
        twin.capture_probe_keys = OnceLock::new();
        twin.local_slot_index = OnceLock::new();
        twin.op_scan_index = OnceLock::new();
        twin.borrow_call_sites = OnceLock::new();
        twin.compute_locals_sym();
        twin.needs_env_sync = vec![false];
        Some(Arc::new(twin))
    }

    /// Whether every truth test of this body asks a value that cannot be a
    /// regex. A regex in boolean context matches against `$_`, which the twin
    /// keeps where the match does not look. Tested values are comparison
    /// results, literals and the topic itself (the loop hands the twin no
    /// regex element).
    // Cost: O(n), n = the size of the chunk.
    fn truth_tests_ignore_topic(&self) -> bool {
        let is_test = |op: &OpCode| {
            matches!(
                op,
                OpCode::JumpIfFalse(_) | OpCode::JumpIfTrue(_) | OpCode::Not | OpCode::BoolCoerce
            )
        };
        self.ops.iter().enumerate().all(|(ip, op)| match op {
            // A jump that brings its own value to a test brings an untested
            // one (`a || b` brings one that was tested here).
            OpCode::Jump(target) | OpCode::JumpIfNotNil(target) => {
                !self.ops.get(*target as usize).is_some_and(is_test)
            }
            op if is_test(op) => self.ops[..ip]
                .iter()
                .rev()
                .find(|op| !matches!(op, OpCode::Dup))
                .is_some_and(|op| match op {
                    OpCode::GetGlobal(name, _) => {
                        self.const_sym(*name) == crate::symbol::wk::topic()
                    }
                    op => matches!(
                        op,
                        OpCode::NumEq
                            | OpCode::NumNe
                            | OpCode::NumLt
                            | OpCode::NumLe
                            | OpCode::NumGt
                            | OpCode::NumGe
                            | OpCode::StrEq
                            | OpCode::StrNe
                            | OpCode::StrLt
                            | OpCode::StrGt
                            | OpCode::StrLe
                            | OpCode::StrGe
                            | OpCode::StrictEq
                            | OpCode::StrictNe
                            | OpCode::Not
                            | OpCode::BoolCoerce
                            | OpCode::LoadTrue
                            | OpCode::LoadFalse
                    ),
                }),
            _ => true,
        })
    }

    /// Whether this is a [`Self::derive_topic_param_code`] twin.
    // Cost: O(1).
    pub fn is_topic_param_code(&self) -> bool {
        matches!(self.locals_sym.as_slice(), [only] if *only == crate::symbol::wk::loop_topic())
            && self.is_pointy_block
    }
}
