//! The read-modify-write store sites of a chunk (#23158).
//!
//! An element without a container (`@a.BIND-POS(0, 3)`, a `*@x` filled from
//! `f(3)`) refuses every write, but rakudo words the refusal by what wrote:
//! `@a[0] = 1` is `infix:<=>` on a bare value ("Cannot assign to an immutable
//! value"), while `@a[0] += 1`, `@a[0] .= succ` and `@a >>+=>> 1` name the
//! value they were to modify ("Cannot modify an immutable Int (3)"). Both
//! compile to the same store, so this table lists the stores of the second
//! kind. A step of a nested element (`@a[0][1]++`) stores the same way, and
//! refuses as the `++` routine does: no candidate takes the bare value.

use super::*;

/// What a marked op does with an element (three low bits of a
/// `compound_store_sites` entry; the op index is above them).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(u32)]
pub enum CompoundStore {
    /// A hyper assignment, a list assignment's element, `(@a[0]) = 1`: the
    /// store asks for the element's container itself.
    Modify,
    PreIncrement,
    PreDecrement,
    PostIncrement,
    PostDecrement,
    /// The compiler's own store of an element a method call has just written
    /// (`$o[0].name = v`): no assignment to the subscript in the program.
    WriteBack,
    /// The read of an [`Self::Update`], which is no store: the container it
    /// finds is the one the store writes.
    Read,
    /// `OP=`, `.=`: writes the container that the [`Self::Read`] of the same
    /// element found.
    Update,
}

impl CompoundStore {
    const BITS: u32 = 3;

    /// The step (`++`/`--`) written before or after its operand.
    // Cost: O(1).
    pub fn step(postfix: bool, increment: bool) -> Self {
        match (postfix, increment) {
            (false, true) => Self::PreIncrement,
            (false, false) => Self::PreDecrement,
            (true, true) => Self::PostIncrement,
            (true, false) => Self::PostDecrement,
        }
    }

    /// The routine a step calls, `None` for a modification.
    // Cost: O(1).
    pub fn step_routine(self) -> Option<&'static str> {
        match self {
            Self::Modify | Self::WriteBack | Self::Read | Self::Update => None,
            Self::PreIncrement => Some("prefix:<++>"),
            Self::PreDecrement => Some("prefix:<-->"),
            Self::PostIncrement => Some("postfix:<++>"),
            Self::PostDecrement => Some("postfix:<-->"),
        }
    }

    // Cost: O(1).
    fn from_bits(bits: u32) -> Self {
        match bits {
            1 => Self::PreIncrement,
            2 => Self::PreDecrement,
            3 => Self::PostIncrement,
            4 => Self::PostDecrement,
            5 => Self::WriteBack,
            6 => Self::Read,
            7 => Self::Update,
            _ => Self::Modify,
        }
    }
}

impl CompiledCode {
    /// Whether the op at `op` is one of the element stores
    /// [`Self::mark_compound_store`] looks for.
    // Cost: O(1).
    fn is_element_store(&self, op: &OpCode) -> bool {
        if let OpCode::CallFunc { name_idx, .. } = op {
            // The store through a method's result (`$o.list[0] += 1`).
            return self.constants[*name_idx as usize]
                .as_str()
                .is_some_and(|name| {
                    use mutsu_syntax::lvalue_call::{INDEX_ASSIGN_METHOD, INDEX_ASSIGN_METHOD_POS};
                    matches!(name, INDEX_ASSIGN_METHOD | INDEX_ASSIGN_METHOD_POS)
                });
        }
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
        self.mark_store(start, CompoundStore::Modify);
    }

    /// [`Self::mark_compound_store`] for a store that does `kind`.
    // Cost: O(k), k = ops emitted since `start`.
    pub fn mark_store(&mut self, start: usize, kind: CompoundStore) {
        let ops = self.ops.get(start..).unwrap_or(&[]);
        if let Some(at) = ops.iter().rposition(|op| self.is_element_store(op)) {
            self.note_store(start + at, kind);
        }
    }

    /// Mark the last element read emitted since `start` as the read of a
    /// read-modify-write.
    // Cost: O(k), k = ops emitted since `start`.
    pub fn mark_element_read(&mut self, start: usize) {
        let ops = self.ops.get(start..).unwrap_or(&[]);
        if let Some(at) = ops
            .iter()
            .rposition(|op| matches!(op, OpCode::Index { .. }))
        {
            self.note_store(start + at, CompoundStore::Read);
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
        self.note_store(ip, CompoundStore::Modify);
    }

    // Cost: O(1) amortized when sites are marked in op order.
    fn note_store(&mut self, ip: usize, kind: CompoundStore) {
        let ip = ip as u32;
        if let Err(at) = self.compound_store_index(ip) {
            self.compound_store_sites
                .insert(at, ip << CompoundStore::BITS | kind as u32);
        }
    }

    // Cost: O(log s), s = marked sites in the chunk.
    fn compound_store_index(&self, ip: u32) -> Result<usize, usize> {
        self.compound_store_sites
            .binary_search_by_key(&ip, |site| site >> CompoundStore::BITS)
    }

    /// What the op at `ip` does with the value it modifies, when it is marked.
    // Cost: O(log s), s = marked sites in the chunk.
    pub fn compound_store_at(&self, ip: usize) -> Option<CompoundStore> {
        let at = self.compound_store_index(ip as u32).ok()?;
        let bits = self.compound_store_sites[at] & ((1 << CompoundStore::BITS) - 1);
        Some(CompoundStore::from_bits(bits))
    }
}
