//! The `Routine`/`Code` row a call selected (ADR-11276 §9.219).
//!
//! A code object is a `&name` handle, a `Sub`, a method object or a regex
//! value, and each of `Routine`'s and `Code`'s rows has one body per kind
//! (`builtins/method_table/instances/code_methods.rs`). The row passes its
//! [`CodeOp`] to that body, so no body reads the method name again; the name
//! is kept for the messages that quote it and for a method object, which
//! forwards the call to the callable it wraps.

use super::PrecQuery;

/// One of the `Routine`/`Code` rows whose bodies are shared by kind.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CodeOp {
    Wrap,
    Unwrap,
    IsWrapped,
    AddDispatchee,
    Candidates,
    Dispatchees,
    Rw,
    Assuming,
    Cando,
    SetName,
    Yada,
    Multi,
    IsDispatcher,
    Dispatcher,
    Package,
    Onlystar,
    Soft,
    /// `prec`/`precedence`/`associative`/`is-implementation-detail`.
    Prec(PrecQuery),
}

impl CodeOp {
    /// The method's name.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Wrap => "wrap",
            Self::Unwrap => "unwrap",
            Self::IsWrapped => "is-wrapped",
            Self::AddDispatchee => "add_dispatchee",
            Self::Candidates => "candidates",
            Self::Dispatchees => "dispatchees",
            Self::Rw => "rw",
            Self::Assuming => "assuming",
            Self::Cando => "cando",
            Self::SetName => "set_name",
            Self::Yada => "yada",
            Self::Multi => "multi",
            Self::IsDispatcher => "is_dispatcher",
            Self::Dispatcher => "dispatcher",
            Self::Package => "package",
            Self::Onlystar => "onlystar",
            Self::Soft => "soft",
            Self::Prec(query) => query.name(),
        }
    }

    /// `candidates` or `dispatchees`: the two rows that answer the candidate
    /// list.
    // Cost: O(1).
    pub(crate) fn lists_candidates(self) -> bool {
        matches!(self, Self::Candidates | Self::Dispatchees)
    }
}
