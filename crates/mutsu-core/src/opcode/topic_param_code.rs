//! A `{ ... $_ ... }` block's body with its implicit topic in a local slot
//! (ADR-23196 C3).
//!
//! The block's own code reads `$_` by name, which the light closure call
//! cannot supply. A `.map` loop that hands the block one element at a time
//! runs this twin instead: the same ops at the same places, with every read of
//! `$_` turned into a read of a slot after the body's own. Captured variables
//! keep their upvalue indices, so the twin runs on the closure's own captures.

use crate::opcode::{CompiledCode, OpCode};
use std::sync::{Arc, OnceLock};

impl CompiledCode {
    /// The topic-in-a-slot twin of this block body, or `None` when it does
    /// more with its topic than read it, or has slots of its own.
    // Cost: O(n), n = the size of the chunk.
    pub fn derive_topic_param_code(&self) -> Option<Arc<CompiledCode>> {
        self.locals
            .is_empty()
            .then(|| self.derive_topic_code(false, false))
            .flatten()
    }

    /// [`Self::derive_topic_param_code`] for a body that ends in a subscript of
    /// its topic (`{ $_[0] }`), which reads the topic raw. The caller hands the
    /// twin only a topic that is a list or a hash, and raw is as good as read.
    // Cost: O(n), n = the size of the chunk.
    pub fn derive_topic_element_code(&self) -> Option<Arc<CompiledCode>> {
        self.locals
            .is_empty()
            .then(|| self.derive_topic_code(true, false))
            .flatten()
    }

    /// [`Self::derive_topic_param_code`] for a caller that hands the twin only
    /// plain scalars and copies its result: a body that hands out its topic
    /// (`{ $_ > 1 ?? $_ !! 0 }`, `{ 'k' => $_ }`) hands out what the topic
    /// holds, not its container.
    // Cost: O(n), n = the size of the chunk.
    pub fn derive_copied_topic_code(&self) -> Option<Arc<CompiledCode>> {
        let topic = crate::symbol::wk::topic();
        let wraps = |op: Option<&OpCode>| matches!(op, Some(OpCode::WrapVarRef { name_idx, .. }) if self.const_sym(*name_idx) == topic);
        if !self.ops.iter().any(|op| wraps(Some(op))) {
            return self.derive_topic_param_code();
        }
        let mut copied = self.clone();
        for (ip, op) in copied.ops.iter_mut().enumerate() {
            let captures = matches!(op, OpCode::CaptureVarCell)
                && wraps(ip.checked_sub(1).and_then(|p| self.ops.get(p)));
            if captures || wraps(Some(op)) {
                // An op that leaves a plain scalar as it is, for one that makes
                // or takes a container of it.
                *op = OpCode::ContainerizePair;
            }
        }
        copied.derive_topic_param_code()
    }

    /// [`Self::derive_topic_param_code`] for a body that may declare variables
    /// of its own (`{ my $y = $_ * 2; $y + 1 }`): the topic's slot is the one
    /// after theirs. A body that does not mention the topic (`{ $n++ }`) has
    /// one all the same, for the argument it is called with.
    // Cost: O(n), n = the size of the chunk.
    pub fn derive_topic_call_code(&self) -> Option<Arc<CompiledCode>> {
        self.derive_topic_code(false, true)
    }

    /// `raw_reads`: a raw read of the topic is one of its value. `unread`: a
    /// body that does not read its topic has a twin too.
    // Cost: O(n), n = the size of the chunk.
    fn derive_topic_code(&self, raw_reads: bool, unread: bool) -> Option<Arc<CompiledCode>> {
        // A loop's topic slot has the name the twin gives its own.
        if self.is_routine
            || self.is_whatever_code
            || self.writes_topic
            || self.locals_sym.contains(&crate::symbol::wk::loop_topic())
        {
            return None;
        }
        let slot = self.locals.len() as u32;
        let topic = crate::symbol::wk::topic();
        let mut reads = false;
        let ops: Vec<OpCode> = self
            .ops
            .iter()
            .map(|op| match op {
                OpCode::GetGlobal(name, _) if self.const_sym(*name) == topic => {
                    reads = true;
                    OpCode::GetLocal(slot)
                }
                OpCode::GetGlobalDeferred(name, _)
                    if raw_reads && self.const_sym(*name) == topic =>
                {
                    reads = true;
                    OpCode::GetLocal(slot)
                }
                op => op.clone(),
            })
            .collect();
        if !(reads || unread) || !self.truth_tests_ignore_topic() {
            return None;
        }
        let mut twin = self.clone();
        twin.ops = ops;
        twin.is_pointy_block = true;
        twin.topic_in_last_slot = true;
        twin.locals
            .push(crate::symbol::wk::loop_topic().as_str().to_string());
        twin.restart_memos();
        twin.needs_env_sync.resize(slot as usize, false);
        twin.needs_env_sync.push(false);
        Some(Arc::new(twin))
    }

    /// Start the memos over that describe the ops or the slots, after a change
    /// to either.
    // Cost: O(l), l = locals.
    pub(super) fn restart_memos(&mut self) {
        self.light_closure_shape = OnceLock::new();
        self.topic_param_code = OnceLock::new();
        self.topic_element_code = OnceLock::new();
        self.topic_call_code = OnceLock::new();
        self.topic_list_code = OnceLock::new();
        self.local_read_plain = OnceLock::new();
        self.local_attr_keys = OnceLock::new();
        self.method_site_static = OnceLock::new();
        self.native_int_step_slots = OnceLock::new();
        self.env_free_decl_slots = OnceLock::new();
        self.local_sym_set = OnceLock::new();
        self.mentioned_name_set = OnceLock::new();
        self.capture_free_closure_memo = OnceLock::new();
        self.upvalue_only_closure_memo = OnceLock::new();
        self.capture_probe_keys = OnceLock::new();
        self.local_slot_index = OnceLock::new();
        self.op_scan_index = OnceLock::new();
        self.borrow_call_sites = OnceLock::new();
        self.compute_locals_sym();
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
                            | OpCode::DivisibleBy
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
                            | OpCode::ExistsIndexAdv(_)
                            | OpCode::LoadTrue
                            | OpCode::LoadFalse
                    ),
                }),
            _ => true,
        })
    }

    /// Whether this is a [`Self::derive_topic_call_code`] twin.
    // Cost: O(1).
    pub fn is_topic_param_code(&self) -> bool {
        self.topic_in_last_slot
    }
}
