//! The places where the block of a `.map` answers one container.
//!
//! The compiler turns the value of such a block (`{ $_ }`, `{ $_[0] }`,
//! `{ $_ if $_ > 5 }`) into `|(VALUE,)`, because a list literal keeps the
//! container of its item and a Slip carries it out of the block
//! (`list_item_cells`). The loop that runs the block takes the item out of the
//! Slip again at once, so for the usual item it needs neither.

use super::*;

impl CompiledCode {
    /// Fill [`Self::tail_items`], for a body whose value a `.map` loop appends
    /// to its result.
    // Cost: O(k), k = the body's opcodes.
    pub fn note_tail_items(&mut self) {
        let topic = crate::symbol::wk::topic();
        let found = (0..self.ops.len()).filter(|&at| match &self.ops[at..] {
            [OpCode::MakeArray(1), OpCode::MakeListSlip(0), ..] => self.ends_body_at(at + 2),
            [
                OpCode::GetGlobal(read, _),
                OpCode::WrapVarRef {
                    name_idx,
                    slot: u32::MAX,
                    ..
                },
                OpCode::MakeArray(1),
                OpCode::MakeListSlip(0),
                ..,
            ] => {
                self.ends_body_at(at + 4)
                    && self.const_sym(*read) == topic
                    && self.const_sym(*name_idx) == topic
            }
            _ => false,
        });
        self.tail_items = found.map(|at| at as u32).collect();
    }

    /// Whether [`Self::tail_items`] holds the op `at`.
    // Cost: O(t), t = branches that end the body; O(1) for any code but the
    // body of a `.map` loop.
    #[inline]
    pub fn is_tail_item(&self, at: usize) -> bool {
        self.tail_items.iter().any(|&ip| ip as usize == at)
    }
}
