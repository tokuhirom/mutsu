//! The `Buf` mutator a row selected (ADR-11276 §9.218).
//!
//! Each `Buf` row (`builtins/method_table/mutating/buf.rs`) passes its
//! [`BufOp`] to the shared implementations (`Interpreter::buf_mutate_method`,
//! `buf_pop_shift_splice` and the by-value path), so none of them reads the
//! method name again. The name is kept only for the messages that quote it.

use crate::value::value_buf::BufEnd;

/// One of `Buf`'s mutators.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BufOp {
    Push,
    Append,
    Unshift,
    Prepend,
    Pop,
    Shift,
    Splice,
    Reallocate,
}

impl BufOp {
    /// The method's name, for the messages that quote it.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Push => "push",
            Self::Append => "append",
            Self::Unshift => "unshift",
            Self::Prepend => "prepend",
            Self::Pop => "pop",
            Self::Shift => "shift",
            Self::Splice => "splice",
            Self::Reallocate => "reallocate",
        }
    }

    /// The end a growing mutator adds its elements at; `None` for the others.
    // Cost: O(1).
    pub(crate) fn growing_end(self) -> Option<BufEnd> {
        match self {
            Self::Push | Self::Append => Some(BufEnd::Back),
            Self::Unshift | Self::Prepend => Some(BufEnd::Front),
            Self::Pop | Self::Shift | Self::Splice | Self::Reallocate => None,
        }
    }
}
