//! A block whose value is a captured variable the block itself stores into.

use super::*;

impl CompiledCode {
    /// Whether what is on the stack before op `at` is the body's value: `at`
    /// is the end, or the jump there of a branch (`$c ?? $x !! 0`).
    // Cost: O(1).
    pub(crate) fn ends_body_at(&self, at: usize) -> bool {
        let end = self.ops.len();
        at == end
            || matches!(self.ops.get(at), Some(OpCode::Jump(target)) if *target as usize == end)
    }

    /// Whether the body, or a branch that ends it, hands out the container of a
    /// captured scalar (`WrapVarRef; CaptureVarCell`) that the body also stores
    /// into, as `{ $k = $_ }` and `{ $sum += $_ }` do. A loop that runs such a
    /// block for all its elements before anything reads the results (`.map`, a
    /// `.sort` key) has to take each result's value: every call answers the same
    /// container, which holds the last element's value by then. So does a body
    /// that ends in a `state` variable of its own.
    // Cost: O(k), k = the body's opcodes, once more per variable that ends a
    // branch.
    pub fn answers_stored_capture(&self) -> bool {
        self.ops.windows(2).enumerate().any(|(ip, pair)| {
            matches!(
                pair,
                [
                    OpCode::WrapVarRef {
                        slot: u32::MAX,
                        name_idx,
                        ..
                    },
                    OpCode::CaptureVarCell,
                ] if self.ends_body_at(ip + 2) && self.stores_capture(self.const_sym(*name_idx))
            ) || matches!(
                pair,
                [OpCode::WrapVarRef { slot, .. }, OpCode::CaptureVarCell]
                    if self.ends_body_at(ip + 2)
                        && self.state_locals.iter().any(|(s, _)| *s == *slot as usize)
            )
        })
    }

    /// Whether the body stores into the captured scalar `name`.
    // Cost: O(k), k = the body's opcodes.
    fn stores_capture(&self, name: Symbol) -> bool {
        self.ops.iter().any(|op| match op {
            OpCode::SetUpvalue { name_idx, .. }
            | OpCode::SetGlobal(name_idx, _)
            | OpCode::AtomicCompoundVar { name_idx, .. }
            | OpCode::PostIncrement(name_idx, _)
            | OpCode::PreIncrement(name_idx, _)
            | OpCode::PostDecrement(name_idx, _)
            | OpCode::PreDecrement(name_idx, _) => self.const_sym(*name_idx) == name,
            _ => false,
        })
    }

    /// Whether the body only computes a value and may hand out the container of
    /// a captured scalar, which it does not write: `{ $k }`,
    /// `{ $_ == 1 ?? $a !! 0 }`, but not its own `$_`. Nothing it runs can change the variable
    /// between two calls, so a loop may collect the containers.
    // Cost: O(k), k = the body's opcodes.
    pub fn answers_read_capture(&self) -> bool {
        let topic = crate::symbol::Symbol::intern("_");
        self.ops.windows(2).any(|pair| match pair {
            [
                OpCode::WrapVarRef {
                    slot: u32::MAX,
                    name_idx,
                    ..
                },
                OpCode::CaptureVarCell,
            ] => self.const_sym(*name_idx) != topic,
            _ => false,
        }) && self.ops.iter().all(|op| {
            crate::light_closure_shape::LightClosureShape::op_is_pure(op)
                || matches!(
                    op,
                    OpCode::GetUpvalue { .. }
                        | OpCode::GetLocal(_)
                        | OpCode::GetGlobal(..)
                        | OpCode::WrapVarRef { .. }
                        | OpCode::CaptureVarCell
                        | OpCode::Jump(_)
                        | OpCode::JumpIfFalse(_)
                        | OpCode::JumpIfTrue(_)
                        | OpCode::SetVarDynamic { .. }
                        | OpCode::MarkArrayShareSource(_)
                        | OpCode::SetLocalDecl { .. }
                )
        })
    }
}
