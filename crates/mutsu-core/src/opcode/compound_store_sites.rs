//! The read-modify-write store sites of a chunk (#23158).
//!
//! An element without a container (`@a.BIND-POS(0, 3)`, a `*@x` filled from
//! `f(3)`) refuses every write, but rakudo words the refusal by what wrote:
//! `@a[0] = 1` is `infix:<=>` on a bare value ("Cannot assign to an immutable
//! value"), while `@a[0] += 1`, `@a[0] .= succ` and `@a >>+=>> 1` name the
//! value they were to modify ("Cannot modify an immutable Int (3)"). Both
//! compile to the same store, so this table lists the stores of the second
//! kind.

use super::*;

impl CompiledCode {
    /// Whether the op at `op` is one of the element stores
    /// [`Self::mark_compound_store`] looks for.
    // Cost: O(1).
    fn is_element_store(op: &OpCode) -> bool {
        matches!(
            op,
            OpCode::IndexAssignExprNamed { .. }
                | OpCode::IndexAssignLocal { .. }
                | OpCode::IndexAssignExprNested { .. }
                | OpCode::IndexAssignDeepNested { .. }
                | OpCode::IndexAssignGeneric { .. }
        )
    }

    /// Mark the last element store emitted since op `start` as the store of a
    /// read-modify-write. The stores of the operands come before it.
    // Cost: O(k), k = ops emitted since `start`.
    pub fn mark_compound_store(&mut self, start: usize) {
        let ops = self.ops.get(start..).unwrap_or(&[]);
        if let Some(at) = ops.iter().rposition(Self::is_element_store) {
            self.note_compound_op(start + at);
        }
    }

    /// Mark the last hyper method call emitted since op `start`, `@a>>.=succ`'s,
    /// as writing its invocant's elements.
    // Cost: O(k), k = ops emitted since `start`.
    pub fn mark_hyper_method_store(&mut self, start: usize) {
        let ops = self.ops.get(start..).unwrap_or(&[]);
        if let Some(at) = ops
            .iter()
            .rposition(|op| matches!(op, OpCode::HyperMethodCall { .. }))
        {
            self.note_compound_op(start + at);
        }
    }

    /// Mark the op at `ip` as writing the value it was given to modify.
    // Cost: O(1) amortized when sites are marked in op order.
    pub fn note_compound_op(&mut self, ip: usize) {
        let ip = ip as u32;
        if let Err(at) = self.compound_store_sites.binary_search(&ip) {
            self.compound_store_sites.insert(at, ip);
        }
    }

    /// Whether the op at `ip` is a marked read-modify-write.
    // Cost: O(log s), s = marked sites in the chunk.
    pub fn is_compound_store(&self, ip: usize) -> bool {
        self.compound_store_sites
            .binary_search(&(ip as u32))
            .is_ok()
    }
}
