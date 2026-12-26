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
    /// The call op's `literal_native_args` mask (`OpCode::CallFunc`): bit `i`
    /// (`i < 16`) marks argument `i` as a declared native variable, bit
    /// `16 + i` ([`LITERAL_MASK_SHIFT`](super::LITERAL_MASK_SHIFT)) as written
    /// as a literal; both bits mark an unsigned native value. Multi dispatch and its cache key read it to rank a native
    /// candidate against a boxed one (`multi d(int)` / `multi d(Int)`).
    pub(crate) literal_native_args: u32,
    /// The dispatch already matched the callee against these arguments,
    /// `where` clauses and subset predicates included (a multi winner, a
    /// `nextsame` deferral's matched candidate): its bind trusts that verdict
    /// instead of running each predicate again (#8697, #10986, #20064).
    /// Set by the dispatch that ran the match, never by a call op.
    pub(crate) skip_constraint_recheck: bool,
    /// The caller's argument-source names for this call (the variable each
    /// argument came from), decoded from the call op's descriptor. `None`
    /// while the call path still publishes them on the interpreter
    /// (`set_pending_call_arg_sources`): the bind then takes those.
    /// `Some(None)` when the call has none.
    pub(crate) arg_sources: Option<Option<std::sync::Arc<crate::opcode::ArgSourceNames>>>,
    /// The callee is a type object, so the call is that type's `CALL-ME` or a
    /// coercion to it: a routine sharing the type's name is not the callee.
    pub(crate) invokes_type: bool,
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
        literal_native_args: u32,
    ) -> Self {
        Self {
            static_args,
            arg_sources_idx,
            arg_kinds,
            literal_native_args,
            skip_constraint_recheck: false,
            arg_sources: None,
            invokes_type: false,
        }
    }

    /// The call of a type object ([`Self::invokes_type`]).
    #[inline]
    pub(crate) fn of_type() -> Self {
        Self {
            invokes_type: true,
            ..Self::default()
        }
    }

    /// This call site, carrying the call's own argument-source names
    /// ([`Self::arg_sources`]).
    #[inline]
    pub(crate) fn with_arg_sources(
        &self,
        sources: Option<std::sync::Arc<crate::opcode::ArgSourceNames>>,
    ) -> Self {
        Self {
            arg_sources: Some(sources),
            ..self.clone()
        }
    }

    /// Where the callee's bind reads the argument-source names from.
    #[inline]
    pub(crate) fn arg_sources_for_bind(&self) -> crate::runtime::types::ArgSourcesFrom {
        match &self.arg_sources {
            Some(sources) => crate::runtime::types::ArgSourcesFrom::Site(sources.clone()),
            None => crate::runtime::types::ArgSourcesFrom::Pending,
        }
    }

    /// This call site, with the dispatch's verdict on whether the callee's
    /// constraint predicates already ran ([`Self::skip_constraint_recheck`]).
    #[inline]
    pub(crate) fn trusting_constraints(&self, trusted: bool) -> Self {
        Self {
            skip_constraint_recheck: trusted,
            ..self.clone()
        }
    }
}

/// The [`CallSite::literal_native_args`] mask of a call whose native arguments
/// are noted with its argument sources.
// Cost: O(n), n = native arguments of the call.
pub(crate) fn native_sources_mask(sources: &crate::opcode::ArgSourceNames) -> u32 {
    sources
        .natives()
        .iter()
        .filter(|(at, _)| *at < super::LITERAL_MASK_SHIFT)
        .map(|&(at, native)| {
            if native.with_str(super::native_types::native_family) == Some("uint") {
                crate::opcode::unsigned_native_bits(at as usize)
            } else {
                1 << at
            }
        })
        .fold(0, |mask, bits| mask | bits)
}
