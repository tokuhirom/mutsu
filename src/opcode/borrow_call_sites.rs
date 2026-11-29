//! The borrowable method-call shapes of a chunk (ADR-19599 D1), memoized per
//! chunk.
//!
//! A method call whose receiver and positional arguments are plain local
//! variables compiles to
//!
//! ```text
//! GetLocal(r)                       ; CallMethodMut's target_slot is r
//! GetLocal(a1) [ContainerizePair]
//! ...
//! CallMethodMut { arity: n, .. }
//! ```
//!
//! Between the receiver's read and the call there is nothing but the reads of
//! the other operands, so the interpreter may run the call on the slots
//! themselves at the receiver's `GetLocal` (`vm_borrowed_call`), when the
//! site's answer is one that only reads its operands. This memo marks the
//! `GetLocal`s that start such a shape; it changes no op, so no analysis or
//! native compiler has to know about it.

use super::{CompiledCode, OpCode};

/// The most operands (the receiver and its arguments) a borrowed call moves.
pub(crate) const MAX_BORROWED_OPERANDS: usize = 5;

/// A borrowable call shape: the operand slots in stack order (the receiver
/// first) and the index of its `CallMethodMut`.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BorrowCallShape {
    pub(crate) slots: [u32; MAX_BORROWED_OPERANDS],
    pub(crate) len: usize,
    pub(crate) call_ip: usize,
}

impl BorrowCallShape {
    /// The operand slots, the receiver's first.
    // Cost: O(1).
    pub(crate) fn slots(&self) -> &[u32] {
        &self.slots[..self.len]
    }
}

impl CompiledCode {
    /// Whether the `GetLocal` at `ip` starts a [`BorrowCallShape`].
    // Cost: O(1) after the first call per chunk; O(n) once, n = ops.
    #[inline]
    pub(crate) fn borrow_call_site(&self, ip: usize) -> bool {
        let bits = self.borrow_call_sites.get_or_init(|| {
            let mut bits = vec![0u64; self.ops.len().div_ceil(64)];
            for i in 0..self.ops.len() {
                if self.borrow_call_shape(i).is_some() {
                    bits[i >> 6] |= 1 << (i & 63);
                }
            }
            bits.into()
        });
        bits.get(ip >> 6).is_some_and(|w| (w >> (ip & 63)) & 1 != 0)
    }

    /// The borrowable call shape starting at the `GetLocal` at `ip`, if any:
    /// only operand reads between it and a `CallMethodMut` on its slot whose
    /// arity is the number of those reads, with no modifier, no quoted name
    /// and no out-of-band named arguments.
    // Cost: O(a), a = operands (at most `MAX_BORROWED_OPERANDS`).
    pub(crate) fn borrow_call_shape(&self, ip: usize) -> Option<BorrowCallShape> {
        let OpCode::GetLocal(receiver) = *self.ops.get(ip)? else {
            return None;
        };
        let mut shape = BorrowCallShape {
            slots: [0; MAX_BORROWED_OPERANDS],
            len: 1,
            call_ip: 0,
        };
        shape.slots[0] = receiver;
        let mut j = ip + 1;
        loop {
            match *self.ops.get(j)? {
                OpCode::GetLocal(arg) => {
                    if shape.len == MAX_BORROWED_OPERANDS {
                        return None;
                    }
                    shape.slots[shape.len] = arg;
                    shape.len += 1;
                    j += 1;
                    // `ContainerizePair` is the identity on a non-Pair, and
                    // every borrowing lane takes instance arguments only.
                    if matches!(self.ops.get(j), Some(OpCode::ContainerizePair)) {
                        j += 1;
                    }
                }
                OpCode::CallMethodMut {
                    arity,
                    target_slot: Some(target),
                    modifier_idx: None,
                    quoted: false,
                    named_spec_idx: None,
                    ..
                } if target == receiver && arity as usize + 1 == shape.len => {
                    shape.call_ip = j;
                    return Some(shape);
                }
                _ => return None,
            }
        }
    }
}
