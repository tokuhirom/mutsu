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
//!
//! Most `GetLocal`s start no shape, and an interpreted `GetLocal` that reads
//! an instance asks first: [`BorrowCallSites::starts_at`] answers that with
//! one bit test, so a miss costs no search and no call.

use super::{CompiledCode, OpCode};
use crate::symbol::Symbol;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

/// The most operands (the receiver and its arguments) a borrowed call moves.
pub(crate) const MAX_BORROWED_OPERANDS: usize = 5;

/// The borrowable call shapes of one chunk.
#[derive(Debug, Default, Clone)]
pub(crate) struct BorrowCallSites {
    /// The shapes, sorted by [`BorrowCallShape::ip`].
    shapes: Box<[BorrowCallShape]>,
    /// One bit per op, set at each shape's receiver `GetLocal`.
    starts: Box<[u64]>,
}

impl BorrowCallSites {
    /// Whether a shape starts at the `GetLocal` at `ip`.
    // Cost: O(1).
    #[inline(always)]
    pub(crate) fn starts_at(&self, ip: usize) -> bool {
        self.starts
            .get(ip / 64)
            .is_some_and(|word| word & (1 << (ip % 64)) != 0)
    }

    /// The shape starting at the `GetLocal` at `ip`, if any.
    // Cost: O(log s), s = the chunk's shapes.
    #[inline]
    pub(crate) fn shape(&self, ip: usize) -> Option<&BorrowCallShape> {
        if !self.starts_at(ip) {
            return None;
        }
        let i = self
            .shapes
            .binary_search_by_key(&(ip as u32), |s| s.ip)
            .ok()?;
        self.shapes.get(i)
    }
}

/// [`BorrowCallShape::declined`]'s empty value: no verdict recorded.
const NO_VERDICT: u64 = u64::MAX;

/// A borrowable call shape: where it starts, the operand slots in stack order
/// (the receiver first), its `CallMethodMut` and the method that op calls.
#[derive(Debug)]
pub(crate) struct BorrowCallShape {
    /// The receiver's `GetLocal`.
    pub(crate) ip: u32,
    /// The `CallMethodMut`.
    pub(crate) call_ip: u32,
    /// The called method's name (`CallMethodMut::name_idx`).
    pub(crate) method: Symbol,
    slots: [u32; MAX_BORROWED_OPERANDS],
    len: u8,
    /// The receiver class and method generation under which the site's
    /// inline cache entry was last seen answering in a way that does not
    /// borrow (`Interpreter::borrowed_call`), packed by
    /// [`BorrowCallShape::verdict_key`]; [`NO_VERDICT`] when none was.
    ///
    /// It is a hint, never a correctness condition: a call it turns away
    /// runs as the plain sequence, which is always right, and a stale or
    /// torn value only costs a probe or a borrow. So it is shared by every
    /// thread running the chunk with relaxed loads and stores.
    declined: AtomicU64,
}

impl Clone for BorrowCallShape {
    // Cost: O(1).
    fn clone(&self) -> Self {
        BorrowCallShape {
            ip: self.ip,
            call_ip: self.call_ip,
            method: self.method,
            slots: self.slots,
            len: self.len,
            declined: AtomicU64::new(self.declined.load(Relaxed)),
        }
    }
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

    /// The key [`Self::declined`] compares: the receiver class and the low
    /// half of the registry's method generation (a wrapped generation can
    /// only revive a stale verdict, which costs a borrow, never an answer).
    // Cost: O(1).
    #[inline]
    fn verdict_key(class: Symbol, method_generation: u64) -> u64 {
        u64::from(class.raw()) | (method_generation << 32)
    }

    /// Whether the site was last seen not borrowing for a receiver of class
    /// `class` under method generation `method_generation`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn declined_for(&self, class: Symbol, method_generation: u64) -> bool {
        self.declined.load(Relaxed) == Self::verdict_key(class, method_generation)
    }

    /// Record that the site's entry for a receiver of class `class` under
    /// method generation `method_generation` answers in a way that does not
    /// borrow.
    // Cost: O(1).
    #[inline]
    pub(crate) fn note_declined(&self, class: Symbol, method_generation: u64) {
        self.declined
            .store(Self::verdict_key(class, method_generation), Relaxed);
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
        self.borrow_call_sites().shape(ip)
    }

    /// The chunk's [`BorrowCallSites`], built on first use.
    // Cost: O(1) after the first call per chunk; O(n) once, n = ops.
    #[inline]
    pub(crate) fn borrow_call_sites(&self) -> &BorrowCallSites {
        self.borrow_call_sites.get_or_init(|| {
            let shapes: Box<[BorrowCallShape]> = (0..self.ops.len())
                .filter_map(|i| self.scan_borrow_call_shape(i))
                .collect();
            let mut starts = vec![
                0u64;
                if shapes.is_empty() {
                    0
                } else {
                    self.ops.len().div_ceil(64)
                }
            ];
            for shape in &shapes {
                starts[shape.ip as usize / 64] |= 1 << (shape.ip % 64);
            }
            BorrowCallSites {
                shapes,
                starts: starts.into_boxed_slice(),
            }
        })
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
                        declined: AtomicU64::new(NO_VERDICT),
                    });
                }
                _ => return None,
            }
        }
    }
}
