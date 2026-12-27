//! The per-class order of a construction's phases.
//!
//! Rakudo's BUILDALL works class by class, base first: a class's `BUILD`, its
//! attribute initializers, its `TWEAK`, and only then the next class. The
//! constructors here run the BUILD steps of the whole hierarchy, then the
//! postponed initializers, then the TWEAK steps, which gives the same result
//! unless a class after one with a `TWEAK` has a `BUILD` or an initializer
//! that computes something. For such a hierarchy the plan lists the TWEAK
//! steps of the ancestors as *early*: [`Interpreter::run_build_and_early_tweaks`]
//! runs them inside the BUILD phase, and `run_tweak_phase` leaves them out.

use super::attr_build_defaults::StagedUpTo;
use super::ctor_phase_plan::{ConstructionPhase, PhaseResult};
use super::*;

/// A TWEAK step of an ancestor that runs inside the BUILD phase.
#[derive(Clone, Copy)]
pub(crate) struct EarlyTweak {
    /// The class of the MRO the step belongs to.
    owner: Symbol,
    /// How many BUILD steps run before it: those of `owner` and of the
    /// classes before it.
    builds_before: usize,
}

impl ConstructionPhaseStep {
    /// The class of the MRO this step runs for.
    // Cost: O(1).
    pub(crate) fn owner(&self) -> Symbol {
        match self {
            Self::Role { owner, .. } => *owner,
            Self::Class { mro_sym, .. } => *mro_sym,
        }
    }
}

impl NativeCtorPlan {
    /// Whether attribute initializers wait for a BUILD phase: some class has a
    /// `BUILD`, or an ancestor's `TWEAK` runs before the initializers of the
    /// classes after it.
    // Cost: O(1).
    pub(crate) fn defers_initializers(&self) -> bool {
        self.has_build || !self.early_tweaks.is_empty()
    }
}

/// The early TWEAK steps of a class with `mro` (most derived first): the
/// leading `tweak_steps` that belong to an ancestor, when a class after the
/// first of them has a BUILD step, an initializer to compute or an attribute
/// that `is required`; else none. `owner_of` is the class that has an attribute
/// a class or a role declares.
// Cost: O((b + t + a) * m), b, t = steps, a = attributes, m = MRO length; run
// once per class shape, at plan build.
pub(crate) fn early_tweaks(
    mro: &[Symbol],
    build_steps: &[ConstructionPhaseStep],
    tweak_steps: &[ConstructionPhaseStep],
    class_attrs: &[ClassAttributeDef],
    owner_of: impl Fn(Symbol) -> Symbol,
    has_build_overrides: bool,
) -> Vec<EarlyTweak> {
    let Some(class) = mro.first() else {
        return Vec::new();
    };
    let Some(first) = tweak_steps.first().map(ConstructionPhaseStep::owner).filter(|o| o != class)
    else {
        return Vec::new();
    };
    // A smaller position is a more derived class, which is built later. An
    // unknown owner counts as the class itself.
    let position = |c: Symbol| mro.iter().position(|m| *m == c).unwrap_or(0);
    let first_position = position(first);
    let builds_later = build_steps.iter().any(|s| position(s.owner()) < first_position);
    let computes_later = has_build_overrides
        || class_attrs.iter().any(|a| {
            // The check of an `is required` attribute is a step of its class.
            let computed = !a.default_is_seed
                && !a.default_is_trait
                && a.default.as_ref().is_some_and(|d| d.literal().is_none());
            (computed || a.is_required.is_some())
                && a.declaring_package.map_or(0, |p| position(owner_of(p))) < first_position
        });
    if !builds_later && !computes_later {
        return Vec::new();
    }
    tweak_steps
        .iter()
        .map(ConstructionPhaseStep::owner)
        .take_while(|owner| owner != class)
        .map(|owner| EarlyTweak {
            owner,
            builds_before: build_steps
                .iter()
                .take_while(|s| position(s.owner()) >= position(owner))
                .count(),
        })
        .collect()
}

impl Interpreter {
    /// Run every BUILD step of `class_name` as `phase` (`Build` or
    /// `BlessBuild`), and each early TWEAK step at its place between them,
    /// after the initializers of its own class and the ones before it. The
    /// result is that of `run_construction_phase_steps`: `Ok(Err(failure))`
    /// for a `fail` the constructor returns.
    // Cost: the steps', plus O(t) for t early TWEAK steps.
    pub(super) fn run_build_and_early_tweaks(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        args: &[Value],
        phase: ConstructionPhase,
    ) -> PhaseResult {
        let plan = self.native_ctor_plan(class_name);
        let mut built = 0;
        for (i, tweak) in plan.early_tweaks.iter().enumerate() {
            let builds = built..tweak.builds_before;
            built = tweak.builds_before;
            if let Err(failure) =
                self.run_construction_phase_steps(class_name, inv, args, phase, builds)?
            {
                return Ok(Err(failure));
            }
            let writes = self.types.build_writes_so_far();
            self.enforce_required_attributes_through(
                class_name,
                inv,
                args,
                &writes,
                Some(tweak.owner),
            )?;
            if let Some(cell) = Self::self_instance_attrs(inv) {
                self.apply_staged_ancestor_attr_defaults(
                    inv,
                    &cell,
                    StagedUpTo::Through(tweak.owner),
                )?;
            }
            if let Err(failure) = self.run_construction_phase_steps(
                class_name,
                inv,
                args,
                ConstructionPhase::Tweak,
                i..i + 1,
            )? {
                return Ok(Err(failure));
            }
        }
        let rest = built..plan.build_steps.len();
        self.run_construction_phase_steps(class_name, inv, args, phase, rest)
    }
}
