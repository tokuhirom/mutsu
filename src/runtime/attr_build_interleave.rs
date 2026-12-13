//! The BUILD phase with each class's deferred attribute initializers
//! interleaved, in rakudo's `BUILDALL` order.
//!
//! `BUILDALL` walks the MRO least-derived first. At each class it runs that
//! class's `BUILD` (or binds its attributes from the named arguments) and then
//! applies the initializers of that class's own attributes -- role attributes
//! composed into it included -- that are still unset. A subclass's `BUILD`
//! therefore already sees every parent attribute's default (#21955):
//!
//! ```raku
//! class P { has $.a = 5 }
//! class C is P { submethod BUILD() { say self.a } }   # 5
//! ```
//!
//! The deferral itself (seed now, initialize after BUILD, skip what BUILD
//! set) lives in `attr_build_defaults`. This module only decides *when*: the
//! initializers of the attributes owned by MRO levels below a BUILD step's
//! level are applied right before that step, and the rest after the last
//! step.

use std::collections::HashSet;

use super::attr_build_defaults::DeferredAttrDefault;
use super::ctor_phase_plan::PhaseFail;
use super::{ConstructionPhaseStep, Interpreter, NativeCtorPlan, RuntimeError};
use crate::symbol::Symbol;
use crate::value::Value;

/// The MRO level (base-first index) of every BUILD step and every attribute
/// of one class's `NativeCtorPlan`. Pure class shape, built with the plan.
#[derive(Default)]
pub(crate) struct BuildLevels {
    /// Parallel to `NativeCtorPlan::build_steps`.
    steps: Vec<u32>,
    /// Parallel to `NativeCtorPlan::class_attrs`: the most-derived class
    /// that declares (or composes) the attribute.
    attrs: Vec<u32>,
}

/// The deferred initializers of one construction and where they belong.
pub(crate) struct DeferredDefaults<'a> {
    /// The constructing class's registry key.
    pub(crate) class_key: &'a str,
    pub(crate) list: &'a [DeferredAttrDefault],
    /// The plan `apply_post_build_attr_defaults` reads seed memos from.
    pub(crate) plan: Option<&'a NativeCtorPlan>,
}

impl Interpreter {
    /// The levels of `cn`'s BUILD steps and attributes (see [`BuildLevels`]).
    // Cost: O(MRO attributes + steps), once per plan build.
    pub(super) fn build_levels(
        &mut self,
        cn: &str,
        class_attrs: &[crate::runtime::ClassAttributeDef],
        steps: &[ConstructionPhaseStep],
    ) -> BuildLevels {
        if steps.is_empty() {
            return BuildLevels::default();
        }
        let mro = self.class_mro(cn);
        let level_of = |class: Symbol| {
            mro.iter()
                .rev()
                .position(|c| *c == class)
                .map_or(u32::MAX, |i| i as u32)
        };
        let steps = steps
            .iter()
            .map(|step| match step {
                ConstructionPhaseStep::Role { class_sym, .. } => level_of(*class_sym),
                ConstructionPhaseStep::Class { mro_sym, .. } => level_of(*mro_sym),
            })
            .collect();
        let registry = self.registry();
        let attrs = class_attrs
            .iter()
            .map(|attr| {
                mro.iter()
                    .rev()
                    .enumerate()
                    .filter(|(_, c)| {
                        registry.classes.get(c.as_str()).is_some_and(|def| {
                            def.attributes
                                .iter()
                                .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                        })
                    })
                    .last()
                    .map_or(u32::MAX, |(i, _)| i as u32)
            })
            .collect();
        BuildLevels { steps, attrs }
    }

    /// Run `class_name`'s BUILD phase against `inv` and apply the deferred
    /// initializers, each class's right after that class's BUILD step (see
    /// the module docs). `fails` are the runner's role/class `fail` modes.
    /// The result is the runner's: `Ok(Err(failure))` when a BUILD failed.
    pub(crate) fn run_build_phase_with_defaults(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        args: &[Value],
        fails: (PhaseFail, PhaseFail),
        deferred: DeferredDefaults<'_>,
    ) -> Result<Result<(), Value>, RuntimeError> {
        if deferred.list.is_empty() {
            return self.run_construction_phase_steps(class_name, inv, args, "BUILD", fails, None);
        }
        let plan = self.native_ctor_plan(class_name);
        let levels: Vec<u32> = deferred
            .list
            .iter()
            .map(|d| {
                d.plan_index
                    .or_else(|| {
                        plan.class_attrs
                            .iter()
                            .position(|a| a.name == d.name && a.sigil == d.sigil)
                    })
                    .and_then(|i| plan.build_levels.attrs.get(i).copied())
                    .unwrap_or(u32::MAX)
            })
            .collect();
        let mut applied = vec![false; deferred.list.len()];
        let mut step_index = 0usize;
        let class_key = deferred.class_key;
        let list = deferred.list;
        let ctor_plan = deferred.plan;
        self.push_build_write_frame(inv);
        let mut before_step = |interp: &mut Interpreter| -> Result<(), RuntimeError> {
            let level = plan.build_levels.steps.get(step_index).copied().unwrap_or(0);
            step_index += 1;
            let due: Vec<&DeferredAttrDefault> = list
                .iter()
                .zip(&levels)
                .zip(applied.iter_mut())
                .filter(|((_, l), done)| !**done && **l < level)
                .map(|((d, _), done)| {
                    *done = true;
                    d
                })
                .collect();
            if due.is_empty() {
                return Ok(());
            }
            let written = interp.build_write_frame_snapshot();
            interp.apply_post_build_attr_defaults(
                class_key, class_name, inv, due, &written, ctor_plan,
            )
        };
        let result = self.run_construction_phase_steps(
            class_name,
            inv,
            args,
            "BUILD",
            fails,
            Some(&mut before_step),
        );
        let written = self.pop_build_write_frame();
        match result {
            Ok(Ok(())) => {}
            other => return other,
        }
        let rest: Vec<&DeferredAttrDefault> = list
            .iter()
            .zip(&applied)
            .filter(|(_, done)| !**done)
            .map(|(d, _)| d)
            .collect();
        self.apply_post_build_attr_defaults(class_key, class_name, inv, rest, &written, ctor_plan)?;
        Ok(Ok(()))
    }

    /// Apply every deferred initializer when the BUILD phase is skipped
    /// altogether (a `new` that skips the phases): nothing was written.
    pub(crate) fn apply_deferred_defaults_without_build(
        &mut self,
        class_name: Symbol,
        inv: &Value,
        deferred: DeferredDefaults<'_>,
    ) -> Result<(), RuntimeError> {
        self.apply_post_build_attr_defaults(
            deferred.class_key,
            class_name,
            inv,
            deferred.list,
            &HashSet::new(),
            deferred.plan,
        )
    }

    /// The attribute keys the innermost BUILD write frame has recorded so far.
    fn build_write_frame_snapshot(&self) -> HashSet<Symbol> {
        self.types
            .build_attr_writes
            .borrow()
            .last()
            .map(|f| f.written.clone())
            .unwrap_or_default()
    }
}
