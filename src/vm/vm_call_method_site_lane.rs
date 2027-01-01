//! ADR-11276 §2.4/§2.5: the method-table lane in front of the plain
//! `CallMethod`, whose receiver is an inline expression (`$<a>.ast`,
//! `$s.substr(0, 2).lc`, `.words.join(' ')`).
//!
//! `vm_method_site_lane` answers a `CallMethodMut` (a call on a variable) from
//! its method-table row before the opcode's probe chain runs. An inline
//! receiver took the whole chain on every call: the `.perl` rename, the
//! parametric-role pun, the raw-invocant arrival channel, then
//! `exec_call_method_op_impl`'s pseudo-method, attribute, `take` and
//! meta-method lanes, its Seq, Slip and gather handling, the `message`,
//! `raku`, `VAR`, `of` and stash arms, the Failure explosion of `use fatal`
//! and the native probe's own gauntlet. For a plain receiver of a
//! [`DispatchShape`](crate::value::DispatchShape) whose method has a row,
//! none of those claims the call.
//!
//! The lane shares the `CallMethodMut` lane's guard and memo
//! (`Interpreter::site_lane_answer`), so everything its module docs say
//! holds here too, and adds what the plain opcode's full path does by name
//! or by site before its native probe:
//!
//! - a modified (`.?m`, `.^m`) or quoted call never takes the lane, nor does
//!   `.perl` (renamed to `.raku`), `.throw` (a resumable throw site), or a
//!   method whose answer the full path retypes to a native array receiver's
//!   type (`retype_receiver`);
//! - the names the plain path inspects before its native probe that the
//!   `CallMethodMut` lists do not already cover (`of`, `package_at_key`,
//!   `ASSIGN-KEY`, which the shared resolve leaves to the full path anyway);
//! - `map`, `grep` and `first` are also answered on a finite integer Range
//!   (`(^3).map({ ... })`, `callback_range_admitted`);
//! - a receiver with no shape is never answered here (the shapeless lane keys
//!   on the receiver variable's name); an immutable scalar, a `Match`, or a
//!   plain `Hash`, `Array` or `List` is admitted (`inline_receiver_admitted`).
//!   A deferred `Seq`, a lazy list and a shaped array have no such shape, so
//!   the plain path still streams or reifies them before its native probe.
//!   A type object or a class instance (`$!p.defined` on an unset attribute)
//!   is admitted for the shapeless lane's zero-argument `Mu` methods only
//!   (`shapeless_receiver_admitted`, `vm_shapeless_site_lane`).
//!
//! In debug builds the full path still runs for a pure row and must agree
//! (`check_method_site_lane`), so CI's `debug-tap` job checks every hit over
//! the whole TAP suite.

use super::vm_method_site_lane::SiteLaneAnswer;
use super::*;

impl Interpreter {
    /// The answer the method table gives the `CallMethod` at `code.ops[ip]`,
    /// or `None` to run the full path. Leaves the stack untouched.
    // Cost: O(1) on a memo hit plus the row's handler, as
    // `try_method_site_lane`.
    pub(super) fn try_call_method_site_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<SiteLaneAnswer> {
        let OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        // The names this lane leaves to the full path are part of the site's
        // static verdict (`vm_method_site_static`).
        if !crate::vm::vm_method_site_static::method_site_static_ok(code, ip) {
            return None;
        }
        let base = self.stack.len().checked_sub(arity as usize + 1)?;
        if Self::retype_needed(code, name_idx, arity, &self.stack[base]) {
            return None;
        }
        if !inline_receiver_admitted(&self.stack[base])
            && !callback_range_admitted(code, name_idx, &self.stack[base])
            && !(arity == 1 && callback_seq_admitted(code, name_idx, &self.stack[base]))
            && !(arity == 0 && shapeless_receiver_admitted(code, name_idx, &self.stack[base]))
        {
            return None;
        }
        let of_match = self.stack[base].is_lazy_match_value();
        let answer = self.site_lane_answer(code, ip, name_idx, arity, None)?;
        if of_match {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "match-lane");
        }
        Some(answer)
    }

    /// Whether the full path may retype the call's answer to a native array
    /// receiver's type (`my int @a; (@a).sort`). A `Match` is no array.
    // Cost: O(|name|).
    fn retype_needed(code: &CompiledCode, name_idx: u32, arity: u32, receiver: &Value) -> bool {
        crate::builtins::method_table::native_array_result::retypes_call(
            crate::vm::vm_value_helpers::const_str(code, name_idx),
            arity as usize,
        ) && !receiver.is_match_instance()
    }

    /// Complete the `CallMethod` at `code.ops[ip]` with the lane's answer:
    /// the bookkeeping the full path performs for a native answer, then the
    /// result in place of the receiver and its arguments.
    // Cost: O(1).
    pub(super) fn finish_call_method_site_lane(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        answer: SiteLaneAnswer,
    ) -> Result<(), RuntimeError> {
        crate::vm::vm_stats::record_method_dispatch();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        // An inert scalar receiver answered under an accessor-ref request
        // (`f(.key.Str)` into a sigilless parameter) consumes it, as the full
        // path does: left set, it would reach the next call made anywhere.
        self.accessor_ref().set(false);
        self.caches.ctor_lane_candidate = None;
        self.dispatch.method_dispatch_pure = true;
        match self.settle_native_warning(answer.result) {
            Ok(value) => {
                let base = self.stack.len() - answer.arity - 1;
                self.stack.truncate(base);
                self.stack.push(value);
                // What a CONTROL handler settling a warning wrote to the
                // caller's lexicals reaches their slots as after the full
                // path (`exec_call_method_site_full`); both are no-ops when
                // nothing is pending, which the lane's guard required.
                self.apply_pending_rw_writeback(code);
                self.drain_pending_local_updates_after_call(code);
                Ok(())
            }
            Err(e) => {
                self.sync_source_line(code, ip);
                self.record_call_resume_point(code, ip, &e);
                Err(e)
            }
        }
    }
}

/// Whether the lane answers a call on this inline receiver: an immutable
/// scalar, a `Match` (eager, lazy, or a grammar cursor the cursor-match lane
/// decides), or a plain `Hash`, `Array` or `List`. Those collection shapes
/// are never lazy or shaped (`DispatchShape`), so the full path's Seq,
/// shaped-leaf and prefix steps leave them as they are (#22596). A `Seq`, a
/// lazy list or anything wrapped in a `Scalar` has no such shape and keeps
/// the full path.
// Cost: O(1), a tag probe.
fn inline_receiver_admitted(receiver: &Value) -> bool {
    use crate::value::DispatchShape as S;
    receiver.is_lazy_match_value()
        || matches!(
            receiver.dispatch_shape(),
            Some(
                S::Str
                    | S::Int
                    | S::Num
                    | S::Rat
                    | S::FatRat
                    | S::Complex
                    | S::Bool
                    | S::Match
                    | S::Hash
                    | S::Array
                    | S::List
            )
        )
}

/// Whether the call is a `.map`, `.grep` or `.first` on a Range of integers
/// with an end: the full path hands it to the same row. A Range that never
/// ends is left to the full path, which streams it.
// Cost: O(1), a tag probe and a short name compare.
fn callback_range_admitted(code: &CompiledCode, name_idx: u32, receiver: &Value) -> bool {
    let end = match receiver.view() {
        ValueView::Range(_, end)
        | ValueView::RangeExcl(_, end)
        | ValueView::RangeExclStart(_, end)
        | ValueView::RangeExclBoth(_, end) => end,
        _ => return false,
    };
    end != i64::MAX
        && matches!(
            crate::vm::vm_value_helpers::const_str(code, name_idx),
            "map" | "grep" | "first"
        )
}

/// Whether the one-argument call is a `.first` or `.sort` on a `Seq`, whose
/// row asks the rest (`vm_callback_row_lane`).
// Cost: O(1), a tag probe and a short name compare.
fn callback_seq_admitted(code: &CompiledCode, name_idx: u32, receiver: &Value) -> bool {
    receiver.dispatch_shape() == Some(crate::value::DispatchShape::Seq)
        && matches!(
            crate::vm::vm_value_helpers::const_str(code, name_idx),
            "first" | "sort"
        )
}

/// Whether the zero-argument call of the method at `name_idx` on `receiver`
/// may ask the shapeless lane (`vm_shapeless_site_lane`): a type object, a
/// class instance or a code object, and one of the `Mu` methods that lane answers. The lane
/// itself applies the rest of its guard.
// Cost: O(1), a tag probe and a short name scan.
fn shapeless_receiver_admitted(code: &CompiledCode, name_idx: u32, receiver: &Value) -> bool {
    matches!(
        receiver.view(),
        ValueView::Package(_) | ValueView::Instance { .. } | ValueView::Sub(_)
    ) && super::vm_shapeless_site_lane::SHAPELESS_LANE_METHODS
        .contains(&crate::vm::vm_value_helpers::const_str(code, name_idx))
}

/// Whether the full call path ignores an accessor-ref request for a call of
/// `method` on `receiver` (`for $o.kids.keys`, #22596): a plain `Hash`,
/// `Array` or `List` is no accessor and no `Pair`, and a method outside the
/// element producers (`.reverse`, `.sort`, `.values`, ... hand out element
/// containers to an aliasing loop) and the methods that answer one element's
/// container gives the same answer either way. The
/// full path only consumes the flag for such a call, as the lane does.
// Cost: O(1), a tag probe and a short name compare.
pub(super) fn ignores_accessor_ref(receiver: &Value, method: &str) -> bool {
    use crate::value::DispatchShape as S;
    matches!(
        receiver.dispatch_shape(),
        Some(S::Hash | S::Array | S::List)
    ) && !super::vm_element_producers::ELEMENT_PRODUCERS.contains(&method)
        && !matches!(method, "AT-POS" | "AT-KEY" | "ASSIGN-POS" | "ASSIGN-KEY")
}
