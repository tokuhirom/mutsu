//! `$obj.attr<k> = v` and `$obj.attr[i] = v` at their call site: the in-place lane before the
//! general dispatch of the write-through builtin.

use super::*;

/// The interned name of `$obj.attr<k> = v`'s write-through builtin.
// Cost: O(1) after the first call.
pub(super) fn index_assign_method_sym() -> crate::symbol::Symbol {
    static SYM: std::sync::OnceLock<crate::symbol::Symbol> = std::sync::OnceLock::new();
    *SYM.get_or_init(|| crate::symbol::Symbol::intern(crate::lvalue_call::INDEX_ASSIGN_METHOD))
}

/// The interned name of `$obj.attr[i] = v`'s write-through builtin.
// Cost: O(1) after the first call.
pub(super) fn index_assign_method_pos_sym() -> crate::symbol::Symbol {
    static SYM: std::sync::OnceLock<crate::symbol::Symbol> = std::sync::OnceLock::new();
    *SYM.get_or_init(|| crate::symbol::Symbol::intern(crate::lvalue_call::INDEX_ASSIGN_METHOD_POS))
}

/// Whether `name` is one of the two builtins, and if so whether it is the
/// `[ ]` one.
// Cost: O(1).
pub(super) fn index_assign_method_form(name: crate::symbol::Symbol) -> Option<bool> {
    if name == index_assign_method_sym() {
        Some(false)
    } else {
        (name == index_assign_method_pos_sym()).then_some(true)
    }
}

impl Interpreter {
    /// The in-place lane of `$obj.attr<k> = v`
    /// (`try_accessor_hash_elem_store_lane`) or, with `positional`, of
    /// `$obj.attr[i] = v` (`try_accessor_array_elem_store_lane`) on the
    /// call's arguments, still on the stack; `None` leaves them there for the general call.
    // Cost: O(a), a = arity (the argument copies), plus the lane's O(1).
    pub(super) fn try_index_assign_method_site(
        &mut self,
        arity: u32,
        positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let arity = arity as usize;
        let start = self.stack.len().checked_sub(arity)?;
        let args: Vec<Value> = self.stack[start..].to_vec();
        let stored = if positional {
            self.try_accessor_array_elem_store_lane(&args)?
        } else {
            self.try_accessor_hash_elem_store_lane(&args)?
        };
        match stored {
            Ok(value) => {
                self.stack.truncate(start);
                self.stack.push(value);
                Some(Ok(()))
            }
            Err(e) => Some(Err(e)),
        }
    }
}
