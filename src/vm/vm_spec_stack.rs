//! The operand stack of a specializing-tier run (`vm_spec_exec`,
//! ADR-22739).

use super::vm_spec_body::{MAX_SPEC_LOCALS, MAX_SPEC_STACK, SpecBody};
use super::*;

/// The operand stack of one run: a fixed array, as a body's depth is
/// bounded at compile time (`MAX_SPEC_STACK`), so a run allocates nothing.
/// Slots past `len` hold `Nil`, which owns nothing: only the live prefix is
/// dropped (`Drop`), not the whole array.
#[repr(C)]
pub(super) struct SpecStack {
    pub(super) len: usize,
    items: std::mem::ManuallyDrop<[Value; MAX_SPEC_STACK]>,
}

/// The body's `my` variables in one run. Slots past `len` hold `Nil`, which
/// owns nothing, so a run pays for the variables its body declares and not
/// for the array's capacity.
pub(super) struct SpecLocals {
    len: usize,
    items: std::mem::ManuallyDrop<[Value; MAX_SPEC_LOCALS]>,
}

impl SpecLocals {
    /// As a fresh `my` finds them: an empty Array or Hash, or `Any`; and `$/`
    /// as a routine finds it, `Nil`.
    // Cost: O(k), k = the body's variables.
    #[inline]
    pub(super) fn new(spec: &SpecBody) -> Self {
        let mut items = std::mem::ManuallyDrop::new([const { Value::NIL }; MAX_SPEC_LOCALS]);
        let len = usize::from(spec.locals).min(MAX_SPEC_LOCALS);
        for (i, v) in items.iter_mut().enumerate().take(len) {
            *v = if spec.array_locals & (1 << i) != 0 {
                Value::real_array(Vec::new())
            } else if spec.hash_locals & (1 << i) != 0 {
                Value::hash(crate::value::HashData::default())
            } else if spec.local_slots.get(i) == Some(&super::vm_spec_match_truth::MATCH_SLOT) {
                // `$/` before the routine's first match.
                Value::NIL
            } else {
                Value::package(crate::symbol::wk::any())
            };
        }
        Self { len, items }
    }
}

impl std::ops::Deref for SpecLocals {
    type Target = [Value; MAX_SPEC_LOCALS];
    // Cost: O(1).
    #[inline]
    fn deref(&self) -> &Self::Target {
        &self.items
    }
}

impl std::ops::DerefMut for SpecLocals {
    // Cost: O(1).
    #[inline]
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.items
    }
}

impl Drop for SpecLocals {
    // Cost: O(k), k = the body's variables.
    #[inline]
    fn drop(&mut self) {
        let len = self.len;
        for v in self.items.iter_mut().take(len) {
            *v = Value::NIL;
        }
    }
}

/// Whether `OpCode::ReplaceBelow` leaves `entry`, a container, where it is.
// Cost: O(1).
pub(super) fn keeps_its_place(entry: &Value) -> bool {
    entry.is_container_ref() || entry.is_hash_entry_ref_value() || entry.is_proxy_value()
}

impl Drop for SpecStack {
    // Cost: O(len).
    fn drop(&mut self) {
        let len = self.len;
        for v in self.items.iter_mut().take(len) {
            *v = Value::NIL;
        }
    }
}

impl SpecStack {
    /// Field offsets the native body (`vm_spec_native`) reads and writes.
    #[cfg(feature = "jit")]
    pub(super) const LEN_OFFSET: i32 = std::mem::offset_of!(SpecStack, len) as i32;
    #[cfg(feature = "jit")]
    pub(super) const ITEMS_OFFSET: i32 = std::mem::offset_of!(SpecStack, items) as i32;

    // Cost: O(1).
    pub(super) fn new() -> Self {
        Self {
            len: 0,
            items: std::mem::ManuallyDrop::new(std::array::from_fn(|_| Value::NIL)),
        }
    }

    // Cost: O(1).
    pub(super) fn push(&mut self, v: Value) -> Option<()> {
        *self.items.get_mut(self.len)? = v;
        self.len += 1;
        Some(())
    }

    // Cost: O(1).
    pub(super) fn pop(&mut self) -> Option<Value> {
        self.len = self.len.checked_sub(1)?;
        Some(std::mem::replace(&mut self.items[self.len], Value::NIL))
    }

    /// The value `n` below the top (0: the top).
    // Cost: O(1).
    pub(super) fn peek(&self, n: usize) -> Option<&Value> {
        self.items.get(self.len.checked_sub(n + 1)?)
    }

    /// The top `n` values, bottom first.
    // Cost: O(1).
    pub(super) fn top(&self, n: usize) -> Option<&[Value]> {
        self.items.get(self.len.checked_sub(n)?..self.len)
    }

    /// Replace the top value.
    // Cost: O(1).
    pub(super) fn set_top(&mut self, v: Value) -> Option<()> {
        *self.items.get_mut(self.len.checked_sub(1)?)? = v;
        Some(())
    }

    /// Replace the entry `n` below the top by the value its container holds
    /// (`OpCode::DecontBelow`).
    // Cost: O(1).
    pub(super) fn decont_below(&mut self, n: usize) -> Option<()> {
        let entry = self.items.get_mut(self.len.checked_sub(n + 1)?)?;
        if entry.is_container_ref() {
            *entry = std::mem::replace(entry, Value::NIL).into_deref();
        }
        Some(())
    }

    /// Pop the top value into the place of the `n`th entry from the top of
    /// what is left, unless a container is there (`OpCode::ReplaceBelow`).
    // Cost: O(1).
    pub(super) fn replace_below(&mut self, n: usize) -> Option<()> {
        self.peek(n)?;
        let value = self.pop()?;
        let at = self.len.checked_sub(n)?;
        let entry = self.items.get_mut(at)?;
        if !keeps_its_place(entry) {
            *entry = value;
        }
        Some(())
    }

    /// Pop the top `n` values, bottom first.
    // Cost: O(n).
    pub(super) fn pop_n(&mut self, n: usize) -> Option<Vec<Value>> {
        let from = self.len.checked_sub(n)?;
        let out = self.items[from..self.len]
            .iter_mut()
            .map(|v| std::mem::replace(v, Value::NIL))
            .collect();
        self.len = from;
        Some(out)
    }

    /// The live values, bottom first, for a frame that continues the body.
    // Cost: O(len).
    /// Drop the values above depth `n`.
    // Cost: O(k), k = values dropped.
    pub(super) fn truncate(&mut self, n: usize) {
        while self.len > n {
            self.len -= 1;
            self.items[self.len] = Value::NIL;
        }
    }

    pub(super) fn take_all(&mut self) -> Vec<Value> {
        self.pop_n(self.len).unwrap_or_default()
    }
}
