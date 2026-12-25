//! A block whose value is a captured variable the block itself stores into.

use super::*;

impl CompiledCode {
    /// Whether the body ends by handing out the container of a captured scalar
    /// (`WrapVarRef; CaptureVarCell`) that it also stores into, as
    /// `{ $k = $_ }` and `{ $sum += $_ }` do. A loop that runs such a block for
    /// all its elements before anything reads the results (`.map`, a `.sort`
    /// key) has to take each result's value: every call answers the same
    /// container, which holds the last element's value by then.
    // Cost: O(1) unless the body ends so; O(k) then, k = the body's opcodes.
    pub fn answers_stored_capture(&self) -> bool {
        let [
            body @ ..,
            OpCode::WrapVarRef {
                slot: u32::MAX,
                name_idx,
                ..
            },
            OpCode::CaptureVarCell,
        ] = self.ops.as_slice()
        else {
            return false;
        };
        let name = self.const_sym(*name_idx);
        body.iter().any(|op| match op {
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
