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
use crate::symbol::Symbol;

/// The most operands (the receiver and its arguments) a borrowed call moves.
pub(crate) const MAX_BORROWED_OPERANDS: usize = 5;

/// A borrowable call shape: where it starts, the operand slots in stack order
/// (the receiver first), its `CallMethodMut` and the method that op calls.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BorrowCallShape {
    /// The receiver's `GetLocal`.
    pub(crate) ip: u32,
    /// The `CallMethodMut`.
    pub(crate) call_ip: u32,
    /// The called method's name (`CallMethodMut::name_idx`).
    pub(crate) method: Symbol,
    slots: [u32; MAX_BORROWED_OPERANDS],
    len: u8,
}

impl BorrowCallShape {
    /// The operand slots, the receiver's first.
    // Cost: O(1).
    #[inline]
    pub(crate) fn slots(&self) -> &[u32] {
        &self.slots[..self.len as usize]
    }

    /// The call's arity (the operands after the receiver).
    // Cost: O(1).
    #[inline]
    pub(crate) fn arity(&self) -> usize {
        self.len as usize - 1
    }
}

impl CompiledCode {
    /// The [`BorrowCallShape`] starting at the `GetLocal` at `ip`, if any:
    /// only operand reads between it and a `CallMethodMut` on its slot whose
    /// arity is the number of those reads, with no modifier, no quoted name,
    /// no out-of-band named arguments and a receiver slot that is not an
    /// attribute (the site cache's own `site_shape` conditions).
    // Cost: O(log s), s = the chunk's shapes, after the first call per chunk;
    // O(n) once, n = ops.
    #[inline]
    pub(crate) fn borrow_call_site(&self, ip: usize) -> Option<&BorrowCallShape> {
        let shapes = self.borrow_call_sites.get_or_init(|| {
            (0..self.ops.len())
                .filter_map(|i| self.scan_borrow_call_shape(i))
                .collect()
        });
        let i = shapes.binary_search_by_key(&(ip as u32), |s| s.ip).ok()?;
        shapes.get(i)
    }

    // Cost: O(a), a = operands (at most `MAX_BORROWED_OPERANDS`).
    fn scan_borrow_call_shape(&self, ip: usize) -> Option<BorrowCallShape> {
        let OpCode::GetLocal(receiver) = *self.ops.get(ip)? else {
            return None;
        };
        let mut slots = [0; MAX_BORROWED_OPERANDS];
        slots[0] = receiver;
        let mut len = 1usize;
        let mut j = ip + 1;
        loop {
            match *self.ops.get(j)? {
                OpCode::GetLocal(arg) => {
                    if len == MAX_BORROWED_OPERANDS {
                        return None;
                    }
                    slots[len] = arg;
                    len += 1;
                    j += 1;
                    // `ContainerizePair` is the identity on a non-Pair, and
                    // every borrowing lane takes instance arguments only.
                    if matches!(self.ops.get(j), Some(OpCode::ContainerizePair)) {
                        j += 1;
                    }
                }
                OpCode::CallMethodMut {
                    name_idx,
                    arity,
                    target_slot: Some(target),
                    modifier_idx: None,
                    quoted: false,
                    named_spec_idx: None,
                    ..
                } if target == receiver
                    && arity as usize + 1 == len
                    && self.local_attr_key(receiver as usize).is_none() =>
                {
                    return Some(BorrowCallShape {
                        ip: u32::try_from(ip).ok()?,
                        call_ip: u32::try_from(j).ok()?,
                        method: self.const_sym(name_idx),
                        slots,
                        len: len as u8,
                    });
                }
                _ => return None,
            }
        }
    }
}
