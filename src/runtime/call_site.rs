//! The facts a call site hands to the callee's dispatch and binder
//! (ADR-21711 E1).
//!
//! The call op builds a [`CallSite`] and passes it by reference down the
//! dispatch path. A nested call builds its own, so a fact can never reach a
//! call it was not meant for, which the `Interpreter` fields it replaces had
//! to guard against by hand (take-at-entry, publish-and-restore).

use super::StaticCallSite;
use crate::vm::CallArgKinds;

/// One call's call-site facts. A call made by the runtime itself (a
/// built-in invoking a closure, a re-dispatch) has none: [`CallSite::none`].
#[derive(Clone, Default)]
pub(crate) struct CallSite {
    /// The call op's `static_arg_types` (`OpCode::CallFunc`), which decide
    /// whether a binding failure is the compile-time `X::TypeCheck::Argument`
    /// (#10640) and whether the result is read only for its value.
    pub(crate) static_args: StaticCallSite,
    /// The call op's argument-source descriptor (its `arg_sources_idx`
    /// operand), indexing the calling chunk's constants.
    pub(crate) arg_sources_idx: Option<u32>,
    /// The call's argument shape as its descriptor states it.
    pub(crate) arg_kinds: CallArgKinds,
}

impl CallSite {
    /// A call with no call-site facts.
    #[inline]
    pub(crate) fn none() -> Self {
        Self::default()
    }

    /// A call with only static-argument facts (a TRIR call site's fallback).
    #[inline]
    pub(crate) fn with_static(static_args: StaticCallSite) -> Self {
        Self {
            static_args,
            ..Self::default()
        }
    }

    /// The call site of a `CallFunc`-family op.
    #[inline]
    pub(crate) fn of_op(
        static_args: StaticCallSite,
        arg_sources_idx: Option<u32>,
        arg_kinds: CallArgKinds,
    ) -> Self {
        Self {
            static_args,
            arg_sources_idx,
            arg_kinds,
        }
    }
}
