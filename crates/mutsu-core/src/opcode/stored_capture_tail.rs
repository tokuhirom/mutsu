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
    /// container, which holds the last element's value by then.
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
}
