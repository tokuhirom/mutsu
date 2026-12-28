//! `.key` / `.value` on a plain Pair at a `CallMethodMut` site go straight to
//! the Pair's built-in row (#8673).
//!
//! JSON::Fast's encoder calls `jsonify(.value)` and `.key.Str` on every pair
//! it writes. The topic is a variable, so the call compiles to
//! `CallMethodMut`, and each one walked the mutable dispatch chain's thirty
//! odd receiver probes before the tail asked the native method table: about
//! 10k instructions for a field read.
//!
//! # Why the lane answers what the chain would
//!
//! It answers from the built-in `Pair` row itself (the row the chain's tail,
//! `try_native_method`, would resolve), and takes only a call no probe in
//! front of that tail would have answered differently:
//!
//! * `.key` or `.value`, no arguments, no modifier, unquoted;
//! * the receiver is a plain `Pair` value: not a mixin, a container, a
//!   `Failure`, a junction, an instance or a lazy list, which are what the
//!   probes look for;
//! * not a QuantHash weight carrier (a Pair from a mutable Bag's `.pairs`,
//!   whose `.value` reads the live weight, `quanthash_weight_pair_value`);
//! * nothing replaces the built-in row: no augment of `Pair`
//!   (`native_lever_a_user_override_sym`, which is all `user_shadows_builtin`
//!   asks of a plain built-in receiver), no wrap chain, no user
//!   `^find_method`, no accessor-ref request, and the variable is not a
//!   binding several threads share.
//!
//! A row that declines (`None`) leaves everything as it was and the chain
//! runs.

use super::*;

// Cost: O(1).
pub(super) fn pair_value_ref(target: &Value) -> Option<Value> {
    match target.view() {
        ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => Some(value.clone()),
        _ => None,
    }
}

impl Interpreter {
    /// [`Self::try_pair_accessor_lane`] in front of a `CallMethodMut` site,
    /// before the full path's receiver writeback (`call_method_mut_site_around`)
    /// and its probes. The lane only reads the Pair it pops, so nothing that
    /// wrapper does applies: the method rebinds no variable (no writeback), a
    /// row runs no callee (no pending argument sources or local updates to
    /// drain; the guard below wants none pending, as the method-site lane
    /// does), and an `@!`/`%!` attribute receiver, which the wrapper refreshes
    /// from `self`, is ruled out by the site's static verdict. Pushes the
    /// answer and returns `Some` when the lane answered, `None` (nothing
    /// changed) otherwise.
    ///
    /// It runs first at the site, in front of every other layer, so a
    /// `.key`/`.value` pays for none of their probes. None of them answers
    /// such a call differently: the out-of-band named and lazy named layers
    /// need arguments (`named_spec_idx` is `None` and the arity 0 here), the
    /// site cache and the constructor front take only an instance receiver or
    /// `.new`, the `.VAR` check only `.VAR`, and the scalar-row and site lanes
    /// answer from the same built-in `Pair` row when they answer at all.
    // Cost: O(1).
    pub(super) fn try_pair_accessor_site_front(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        // Every other method leaves here, before any state is read.
        if !crate::sym_in!(code.const_sym(name_idx), "key" | "value") {
            return None;
        }
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || !crate::vm::vm_method_site_static::method_site_static_ok(code, ip)
        {
            return None;
        }
        let result = self.try_pair_accessor_lane(
            code,
            code.const_sym(name_idx),
            0,
            target_name_idx,
            None,
            false,
        )?;
        self.sync_source_line(code, ip);
        crate::vm::vm_stats::record_method_dispatch();
        self.caches.ctor_lane_candidate = None;
        // The site cache arms each site it sees for the dispatch to record;
        // this call never reached it, so no earlier site's arm may stay set.
        self.caches.method_site_ic_site = None;
        Some(match result {
            Ok(value) => {
                self.stack.push(value);
                Ok(())
            }
            Err(e) => {
                self.record_call_resume_point(code, ip, &e);
                Err(e)
            }
        })
    }

    /// Preserve a Pair's stored value reference for a `CallMethod` that feeds
    /// a writable argument. Ordinary `.value` reads use the built-in row.
    // Cost: O(1) until a user override exists; then method lookup follows its MRO.
    pub(super) fn try_pair_value_ref_call(
        &mut self,
        target: &Value,
        method: Symbol,
        want_ref: bool,
        arity: usize,
        modifier: Option<&str>,
        quoted: bool,
    ) -> Option<Value> {
        if !want_ref
            || method != crate::sym!("value")
            || arity != 0
            || modifier.is_some()
            || quoted
            || self.native_lever_a_user_override_sym(target, method)
            || !matches!(self.user_shadows_builtin(target, method, &[]), Ok(false))
        {
            return None;
        }
        quanthash_weight_cell(target).or_else(|| pair_value_ref(target))
    }

    /// `.key` / `.value` with no arguments on a plain Pair VALUE, from the
    /// built-in row, under the guards [`Self::try_pair_accessor_lane`] applies
    /// that do not concern a call site: no wrap chain, no user `^find_method`,
    /// no augment of `Pair`. TRIR's `MethodGen` asks this for a receiver it
    /// holds by value (ADR-20992). `None`: the general dispatch answers.
    // Cost: O(1).
    pub(crate) fn pair_accessor_by_value(
        &mut self,
        target: &Value,
        name: Symbol,
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::sym_in!(name, "key" | "value")
            || !is_plain_pair_receiver(target)
            || self.types.registry().method_sym_ever_wrapped(name)
            || self.pair_accessor_overridden(name)
        {
            return None;
        }
        let value = if name == crate::sym!("key") {
            crate::builtins::method_table::pair_key_row(target, &[])
        } else {
            crate::builtins::method_table::pair_value_row(target, &[])
        }?;
        self.dispatch.method_dispatch_pure = true;
        Some(value)
    }

    /// Answer `$p.key` / `$p.value` on a plain Pair from its built-in row,
    /// popping the receiver. `None`: the call keeps the dispatch chain, and
    /// nothing was changed.
    // Cost: O(1).
    pub(super) fn try_pair_accessor_lane(
        &mut self,
        code: &CompiledCode,
        name: Symbol,
        arity: u32,
        target_name_idx: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0
            || modifier_idx.is_some()
            || quoted
            || !crate::sym_in!(name, "key" | "value")
            || self.types.registry().method_sym_ever_wrapped(name)
            || self
                .stack
                .last()
                .is_some_and(|target| self.types.find_method_for(target))
        {
            return None;
        }
        let target = self.stack.last()?;
        // The weight as a container, for `f(.value)` and `my $r := .value`.
        let weight = (name == crate::sym!("value") && self.accessor_ref().get())
            .then(|| quanthash_weight_cell(target))
            .flatten();
        if weight.is_none() && !is_plain_pair_receiver(target) {
            return None;
        }
        let target_name = crate::vm::vm_value_helpers::const_str(code, target_name_idx);
        // For a plain built-in receiver such as a Pair, `user_shadows_builtin`
        // is exactly this `augment` probe (its `_` arm; `key`/`value` are no
        // MOP pseudo-method, and its deferral early-out only answers `false`),
        // so it is not asked a second time.
        if self.shared_array_lane_applies(target_name, target)
            || self.pair_accessor_overridden(name)
        {
            return None;
        }
        // The checks above leave only the built-in `Pair` row to answer, so
        // call it directly: the generic method-table walk that would find it
        // cost ~3,000 instructions a call. The row reads the receiver where it
        // sits; it is popped once the row has answered.
        let target = self.stack.last()?;
        let value = if name == crate::sym!("key") {
            // A key is a value, also where a container is asked for.
            let key = crate::builtins::method_table::pair_key_row(target, &[])?;
            if self.accessor_ref().get() && key.as_ref().is_ok_and(Value::is_container_ref) {
                return None;
            }
            Some(key)
        } else if let Some(weight) = weight {
            Some(Ok(weight))
        } else if self.accessor_ref().get() {
            pair_value_ref(target).map(Ok)
        } else {
            crate::builtins::method_table::pair_value_row(target, &[])
        }?;
        self.stack.pop();
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "pair-accessor-lane");
        Some(value)
    }

    /// Whether a user `augment` takes `.key` (`name`) or `.value` from the
    /// built-in `Pair` row: [`Self::native_lever_a_user_override_sym`] for the
    /// Pair on top of the stack, memoized per registry method generation.
    ///
    /// For a plain Pair the probe's answer is its `(Pair, name)` cache entry
    /// unless a native-base bypass is active, which can only turn it into
    /// `false`. So an answer probed with no bypass active is remembered, and a
    /// remembered `false` stands for every later call of the generation; a
    /// remembered `true`, or no answer yet, probes again.
    // Cost: O(1) on a remembered `false`; else the probe, O(1) amortized.
    fn pair_accessor_overridden(&mut self, name: Symbol) -> bool {
        let generation = self.types.registry().method_generation;
        let idx = usize::from(name == crate::sym!("value"));
        let (memo_generation, answers) = self.caches.pair_accessor_override;
        if memo_generation == generation && answers[idx] == Some(false) {
            return false;
        }
        let Some(target) = self.stack.last().cloned() else {
            return true;
        };
        let answer = self.native_lever_a_user_override_sym(&target, name);
        if self.dispatch.native_base_bypass.is_none() {
            let memo = &mut self.caches.pair_accessor_override;
            if memo.0 != generation {
                *memo = (generation, [None, None]);
            }
            memo.1[idx] = Some(answer);
        }
        answer
    }
}

/// A receiver only the built-in `Pair` row answers `.key` / `.value` on:
/// a plain Pair that is not a QuantHash weight carrier.
// Cost: O(1).
fn is_plain_pair_receiver(target: &Value) -> bool {
    target.is_any_pair_value() && target.quanthash_weight_source().is_none()
}

/// The weight a pair of a mutable QuantHash's `.pairs` stands for, as a
/// container whose store changes that QuantHash; `None` for any other value.
// Cost: O(1) expected (one weight-map probe).
fn quanthash_weight_cell(pair: &Value) -> Option<Value> {
    let source = pair.quanthash_weight_source()?;
    let key = match pair.view() {
        ValueView::Pair(key, _) => Value::str(key.clone()),
        ValueView::ValuePair(key, _) => key.clone(),
        _ => return None,
    };
    let weight = Interpreter::quanthash_weight_pair_value(pair)?;
    let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(weight));
    crate::value::register_quanthash_weight_ref(&cell, source, key);
    Some(Value::container_ref(cell))
}
