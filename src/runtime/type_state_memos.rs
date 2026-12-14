//! Memo and side-table record types held by the `types` subsystem
//! ([`super::type_state::TypeState`]).

use super::*;

/// See [`super::type_state::TypeState::nominal_bind_memo`].
#[derive(Default)]
pub(crate) struct NominalBindMemo {
    pub(crate) generation: Option<u64>,
    pub(crate) answers: rustc_hash::FxHashMap<crate::symbol::Symbol, bool>,
}

/// See [`super::type_state::TypeState::class_does_role_memo`].
#[derive(Default)]
pub(crate) struct ClassDoesRoleMemo {
    pub(crate) generation: Option<u64>,
    pub(crate) answers: rustc_hash::FxHashMap<(crate::symbol::Symbol, crate::symbol::Symbol), bool>,
}

/// The `PredictiveIterator` a `Seq.new($iterator)` was built from (see
/// `TypeState::predictive_seq_iters`).
#[derive(Clone)]
pub(crate) struct PredictiveSeqIter {
    pub(crate) life: crate::value::seq_body::SeqLife,
    pub(crate) iterator: Value,
}

/// The candidate resolutions made while one parametric role is mixed into a
/// value (see `TypeState::role_mixin_resolutions`): base role name, the
/// argument values (compared by identity) and what they resolved to.
pub(crate) type RoleMixinResolutions =
    Vec<(String, Vec<Value>, super::registration_class::ResolvedRoleCandidate)>;
