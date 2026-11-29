//! One pass over the arguments of `Class.new(named...)` for the early
//! constructor lanes (`vm_ctor_early_lane`, `vm_user_new_lane`).
//!
//! Both lanes refuse a call whose arguments the `CallMethodMut` argument
//! stretch would change, and both key on the ctor lane's call shape. They
//! asked the per-argument questions in five separate scans (the shape key,
//! the `VarRef`/hllize probe, the gather/consumed-`Seq` probe, the user-`new`
//! gate's `Any` reading and the deferred-`Seq` probe), each viewing every
//! argument again. [`Interpreter::ctor_early_args_scan`] answers all of them
//! from one view per argument.
//!
//! Every answer is the one the separate scans gave:
//!
//! - the shape key (`ctor_lane_key`): every argument is a string-keyed
//!   `Pair` whose value is not a `Junction`;
//! - a `Pair` is neither a `VarRef` nor a value `hllize_for_binding`
//!   rewrites (a raw VM collection or a BOOT scalar box / type object), so
//!   that probe has nothing left to ask once the shape holds;
//! - `has_builtin_seq_read`: of its two arms only `is_gather_arg`'s Pair arm
//!   can match a `Pair` (a consumed `Seq` is never one), so it is a gather
//!   `Seq` as the Pair's value;
//! - `ctor_arg_may_hold_lazy` is reported, not refused, since the lanes
//!   reify such an argument themselves;
//! - the user-`new` gate's two per-argument readings (no internal
//!   `__mutsu_` key, and every value an `Any`) are asked only when
//!   `user_new` is set; the `Any` reading needs a type lookup only for the
//!   shapes [`Interpreter::light_arg_any_needs_lookup`] names, which the scan
//!   reports instead of answering (the lookup needs `&mut self`).

use super::*;

/// What [`Interpreter::ctor_early_args_scan`] found besides "admissible".
pub(super) struct CtorEarlyArgs {
    /// Some argument may carry a `Seq` or a lazy list
    /// (`ctor_arg_may_hold_lazy`): the lane reifies before constructing.
    pub(super) may_hold_lazy: bool,
    /// Some value needs [`Interpreter::light_arg_is_any`]'s type lookup
    /// (only reported when `user_new` was asked).
    pub(super) needs_any_lookup: bool,
}

impl Interpreter {
    /// The early constructor lanes' per-argument gate in one pass (see the
    /// module doc). `None` when some argument puts the call outside the lane.
    // Cost: O(a), a = arguments: one view and a few tag probes per argument.
    pub(super) fn ctor_early_args_scan(args: &[Value], user_new: bool) -> Option<CtorEarlyArgs> {
        let mut found = CtorEarlyArgs {
            may_hold_lazy: false,
            needs_any_lookup: false,
        };
        for arg in args {
            if !arg.is_string_pair_value() {
                return None;
            }
            let ValueView::Pair(key, value) = arg.view() else {
                return None;
            };
            if value.is_junction_value() || Self::is_gather_seq(value) {
                return None;
            }
            if user_new {
                if key.starts_with("__mutsu_") {
                    return None;
                }
                found.needs_any_lookup |= Self::light_arg_any_needs_lookup(value);
            }
            found.may_hold_lazy = found.may_hold_lazy || Self::ctor_value_may_hold_lazy(value);
        }
        Some(found)
    }
}
