//! The compiled bodies of one routine (ADR-22739, ADR-22989): at most one for
//! each of the first few sets of argument kinds it is called with.
//!
//! A body is compiled for the kinds of its arguments. A program that calls a
//! method with `Rat`s once and with `Num`s from then on needs both; a routine
//! called with yet another set runs it on its frame. A block mapped over a mix
//! of `Int`, `Rat` and `Num` needs one for each. A closure has room for that
//! many; a method or sub, whose body is longer and so costs more memory, has
//! room for one more.

use super::vm_spec_body::SpecBody;
use crate::opcode::spec_profile::observed_kind;
use crate::value::Value;
use std::sync::OnceLock;

/// A body for a later set of argument kinds: unset until one shows up, `None`
/// when it could not be compiled.
type OtherBody = OnceLock<Option<Box<SpecBody>>>;

/// How many sets of argument kinds a closure is compiled for after the first.
const CLOSURE_OTHERS: usize = 3;

/// The same for a method or sub.
const ROUTINE_OTHERS: usize = 1;

/// The specialization slot of one method-call plan, sub or closure: compiled
/// when the routine's feedback has settled.
#[derive(Debug, Default)]
pub(crate) struct SpecCell {
    /// The routine is a closure.
    closure: bool,
    body: OnceLock<Option<SpecBody>>,
    /// The bodies for further sets of argument kinds, filled in order, when
    /// the first refused some call.
    others: OnceLock<Box<[OtherBody]>>,
}

impl SpecCell {
    /// The empty slot of a closure.
    // Cost: O(1).
    pub(super) fn of_closure() -> Self {
        Self {
            closure: true,
            ..Self::default()
        }
    }

    /// A light body has been compiled and is not disabled: a call site may
    /// run it off its operands (`try_method_site_ic_kernel`).
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(crate) fn leaf_ready(&self) -> bool {
        self.get().flatten().is_some_and(|b| {
            b.light_ready() && !b.disabled.load(std::sync::atomic::Ordering::Relaxed)
        })
    }

    /// The body may still be a ready leaf: compilation was not tried yet
    /// (the method's feedback has not settled), or it gave a ready leaf. A
    /// JIT site arm built before the feedback settles keeps such a plan.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(crate) fn may_become_leaf(&self) -> bool {
        super::vm_spec_tier::spec_tier_enabled() && (self.get().is_none() || self.leaf_ready())
    }

    /// The first compiled body, once compilation was tried: `Some(None)` when
    /// it was declined.
    // Cost: O(1).
    #[inline]
    pub(super) fn get(&self) -> Option<Option<&SpecBody>> {
        self.body.get().map(Option::as_ref)
    }

    /// The body for arguments of `kinds`: `None` when it is still to be
    /// compiled, `Some(None)` when these arguments have none.
    // Cost: O(p), p = parameters (of a few tuples).
    pub(super) fn tried_for(
        &self,
        kinds: impl ExactSizeIterator<Item = u32> + Clone,
    ) -> Option<Option<&SpecBody>> {
        let Some(first) = self.get()? else {
            return Some(None);
        };
        if first.takes_kinds(kinds.clone()) {
            return Some(Some(first));
        }
        for other in self.others.get()?.iter() {
            if let Some(body) = other.get()?
                && body.takes_kinds(kinds.clone())
            {
                return Some(Some(body));
            }
        }
        Some(None)
    }

    /// The body for `args`, compiled with `compile` when there is none for
    /// their kinds and room for one more.
    // Cost: O(p), p = parameters; the first call for a set of kinds adds a run
    // of `compile`.
    pub(super) fn body_for(
        &self,
        args: &[Value],
        compile: impl Fn() -> Option<SpecBody>,
    ) -> Option<&SpecBody> {
        let kinds = args.iter().map(observed_kind);
        let first = self.body.get_or_init(&compile).as_ref()?;
        if first.takes_kinds(kinds.clone()) {
            return Some(first);
        }
        let other = self
            .others
            .get_or_init(|| {
                let room = match self.closure {
                    true => CLOSURE_OTHERS,
                    false => ROUTINE_OTHERS,
                };
                (0..room).map(|_| OnceLock::new()).collect()
            })
            .iter()
            .find_map(|other| {
                other
                    .get_or_init(|| compile().map(Box::new))
                    .as_deref()
                    .filter(|body| body.takes_kinds(kinds.clone()))
            });
        if other.is_none() {
            super::vm_spec_tier::record_tuple_miss();
        }
        other
    }
}

impl SpecBody {
    /// Whether the body was compiled for arguments of `kinds`.
    // Cost: O(p), p = parameters.
    fn takes_kinds(&self, kinds: impl ExactSizeIterator<Item = u32>) -> bool {
        self.entry_tuple.len() == kinds.len()
            && self
                .entry_tuple
                .iter()
                .zip(kinds)
                .all(|(k, kind)| *k == kind)
    }
}
