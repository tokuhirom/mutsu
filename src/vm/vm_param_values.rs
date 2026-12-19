//! The bound parameters of one fast method call, kept inline.
//!
//! `call_compiled_method_fast_in_unit` collects `(name, symbol, value)` for each bound
//! parameter before it builds the callee's env. A `Vec` of them allocates on the first push,
//! so every method call with an argument paid a malloc/free pair (~250 Ir of the 1.2x gap
//! between `$o.m($x)` and `$o.m()`, #10959). Almost every method binds one or two parameters,
//! so those live in the struct and only a longer list spills to the heap.

use crate::symbol::Symbol;
use crate::value::Value;

/// A bound parameter: the name (matched against the body's locals), its interned symbol (the
/// env key) and the bound value.
pub(super) type ParamValue<'a> = (&'a str, Symbol, Value);

const INLINE: usize = 2;

pub(super) struct ParamValues<'a> {
    inline: [Option<ParamValue<'a>>; INLINE],
    len: usize,
    spill: Vec<ParamValue<'a>>,
    /// Bit `i` set: parameter `i` pushed its value through [`Self::push_at`].
    bound: u64,
    /// A parameter past the 64th, or one pushed twice, so
    /// [`Self::position_of`] cannot answer.
    untracked: bool,
}

impl<'a> ParamValues<'a> {
    pub(super) fn new() -> Self {
        ParamValues {
            inline: [None, None],
            len: 0,
            spill: Vec::new(),
            bound: 0,
            untracked: false,
        }
    }

    /// Push parameter `idx`'s value, recording which parameter it is.
    // Cost: O(1) amortized.
    pub(super) fn push_at(&mut self, idx: usize, entry: ParamValue<'a>) {
        match u32::try_from(idx).ok().and_then(|i| 1u64.checked_shl(i)) {
            // A second value for one parameter: positions are ambiguous.
            Some(bit) if self.bound & bit != 0 => self.untracked = true,
            Some(bit) => self.bound |= bit,
            None => self.untracked = true,
        }
        self.push_entry(entry);
    }

    /// Where parameter `idx`'s value sits: `Some(None)` when it pushed none
    /// (a skipped slurpy, an optional positional with no argument), `None`
    /// when that can't be told. Entries can't be told
    /// apart by name: a named alias's outer key may spell a positional's
    /// name (`$d = '', :d(:$dir)`, #22825).
    // Cost: O(1).
    pub(super) fn position_of(&self, idx: usize) -> Option<Option<usize>> {
        if self.untracked {
            return None;
        }
        let bit = u32::try_from(idx).ok().and_then(|i| 1u64.checked_shl(i))?;
        Some((self.bound & bit != 0).then(|| (self.bound & (bit - 1)).count_ones() as usize))
    }

    // Cost: O(1) amortized; allocates only past `INLINE` entries.
    fn push_entry(&mut self, entry: ParamValue<'a>) {
        if self.len < INLINE {
            self.inline[self.len] = Some(entry);
        } else {
            self.spill.push(entry);
        }
        self.len += 1;
    }

    /// Move entry `i`'s value out, leaving `Nil` in its place.
    // Cost: O(1).
    pub(super) fn take_value(&mut self, i: usize) -> Value {
        assert!(
            i < self.len,
            "ParamValues index {i} out of range {}",
            self.len
        );
        let entry = match i.checked_sub(INLINE) {
            None => self.inline[i].as_mut(),
            Some(rest) => self.spill.get_mut(rest),
        };
        // An index below `len` is always filled; an empty one reads as Nil.
        entry.map_or(Value::NIL, |entry| {
            std::mem::replace(&mut entry.2, Value::NIL)
        })
    }

    pub(super) fn len(&self) -> usize {
        self.len
    }

    // Cost: O(n), n = bound parameters.
    pub(super) fn iter(&self) -> impl Iterator<Item = &ParamValue<'a>> {
        self.inline.iter().flatten().chain(self.spill.iter())
    }
}

impl<'a> std::ops::Index<usize> for ParamValues<'a> {
    type Output = ParamValue<'a>;

    fn index(&self, i: usize) -> &ParamValue<'a> {
        assert!(
            i < self.len,
            "ParamValues index {i} out of range {}",
            self.len
        );
        match i.checked_sub(INLINE) {
            None => self.inline[i]
                .as_ref()
                .expect("an index below `len` and `INLINE` is filled"),
            Some(rest) => &self.spill[rest],
        }
    }
}
