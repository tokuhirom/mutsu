//! String comparison and ordering ops (`cmp`/`leg`/`<=>`/`eqv`/before/after).
use super::vm_comparison_ops::{
    cmp_values, expand_range_to_list, extract_range_parts, get_list_elements, is_nan_value,
    is_neg_inf, is_pos_inf, is_range_value, is_rationalish, range_cmp, range_cmp_parts,
    value_to_f64,
};
use super::vm_mu_operands::of_one_class;
use super::vm_small_real_order::small_real_order;
use super::vm_undefined_operands::version_operands;
use super::*;
use crate::builtins::native_base::pair_of as carried_pair;
use crate::value::SeqTaken;
use std::sync::Arc;

/// The key and the value of a `Pair`.
// Cost: O(k), k = length of a string key.
pub(super) fn pair_parts(value: &Value) -> Option<(Value, Value)> {
    match value.view() {
        ValueView::Pair(key, value) => Some((Value::str(key.to_string()), value.clone())),
        ValueView::ValuePair(key, value) => Some((key.clone(), value.clone())),
        _ => None,
    }
}

/// Whether the container `value`, or `value` itself, holds a type object.
// Cost: O(1).
fn holds_undefined(value: &Value) -> bool {
    crate::vm::vm_undefined_operands::is_undefined_operand(&value.deref_container())
}

// Cost: O(1).
pub(super) fn is_allomorph(value: &Value) -> bool {
    matches!(value.view(), ValueView::Mixin(inner, mixins)
        if crate::value::types::allomorph_type_name(inner, mixins).is_some())
}

impl Interpreter {
    /// Coerce both operands of a string comparator (`eq`/`ne`/`lt`/`gt`/`le`/
    /// `ge`) through a user-defined `Str`/`Stringy` method when present, so an
    /// instance compares by its string value (Raku's `infix:<eq>` is `.Str`
    /// coercion). Junctions and plain values pass through unchanged, preserving
    /// autothreading. This is an internal redispatch with no surrounding
    /// CallMethod op, so drain any captured-outer writeback into the caller.
    pub(crate) fn coerce_str_compare_operands(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        self.coerce_str_compare_sources(left, right, None)
    }

    pub(super) fn coerce_str_compare_sources(
        &mut self,
        left: Value,
        right: Value,
        sources: Option<[&Value; 2]>,
    ) -> Result<(Value, Value), RuntimeError> {
        let caller_code = self.current_code;
        // The `$` container an operand came in (`$(Buf.new(1))`, `.item`, an
        // attribute stored through `(my $ = $value)`) is no part of its
        // value: `$(Buf.new(1)) eq Buf.new(1)` compares the Blobs (#20924).
        let mut left = left.into_deref().into_descalarized();
        let mut right = right.into_deref().into_descalarized();
        // Their strings read every element, which another thread may be
        // restructuring.
        for side in [&mut left, &mut right] {
            if let Some(copy) = crate::value::container_tree::rendered_copy(side, false) {
                *side = copy;
            }
        }
        // `eq` and its siblings compare the operands' Str values. A lazy
        // Seq's Str is `...` even when its elements are finite; converting it
        // before the shared binary/junction evaluator keeps that evaluator
        // from pulling the sequence merely to compare two strings.
        let [left_name, right_name] = if left.is_package_value() || right.is_package_value() {
            match sources {
                Some(items) => {
                    items.map(|v| super::vm_element_operand_name::list_element_name(v, v, 0))
                }
                None => self.numeric_operand_var_names(),
            }
        } else {
            [None, None]
        };
        let left = if lazy_compare_placeholder(&left) {
            Value::str_from("...")
        } else {
            self.coerce_stringy_operand_named(left, left_name.as_deref())?
        };
        let right = if lazy_compare_placeholder(&right) {
            Value::str_from("...")
        } else {
            self.coerce_stringy_operand_named(right, right_name.as_deref())?
        };
        // The utf8 decode is a property of the PAIR, not of either operand on
        // its own. Rakudo's comparators have a `(Blob:D, Blob:D)` candidate that
        // compares BYTES whatever the two Blob types are -- measured:
        // `"hi".encode eq Buf[uint8].new(104, 105)` is True, as is the same
        // comparison against a `Blob[uint8]` or with the operands swapped. Only
        // when the other side is NOT a Blob does the `.Str` coercion apply, and
        // there `utf8` is the one Blob type that decodes
        // (`"hi".encode eq "hi"` is True). Decoding per-operand made a mixed
        // pair stop being a Blob pair before the byte branch below was ever
        // consulted, so it compared the decoded text against the other Blob's
        // *gist* (`Blob[uint8]:0x<68 69>`) and always answered False.
        let (left, right) = if Self::is_buf_value(&left) && Self::is_buf_value(&right) {
            (left, right)
        } else {
            (
                decode_utf8_compare_operand(left),
                decode_utf8_compare_operand(right),
            )
        };
        self.reconcile_caller_after_internal_dispatch(caller_code);
        if Self::is_buf_value(&left) && !Self::is_buf_value(&right) {
            return Err(Self::buf_as_str_error(&left, "Stringy"));
        }
        if Self::is_buf_value(&right) && !Self::is_buf_value(&left) {
            return Err(Self::buf_as_str_error(&right, "Stringy"));
        }
        Ok((left, right))
    }

    // Cost: O(1) for a plain Str (borrowed); O(n) otherwise, n = chars of the
    // rendered string.
    pub(crate) fn stringify_compare_operand(
        v: &Value,
    ) -> Result<std::borrow::Cow<'_, str>, RuntimeError> {
        if let Some(s) = v.as_str() {
            return Ok(std::borrow::Cow::Borrowed(s));
        }
        if Self::buf_class_name(v).is_some() {
            if let Some(Ok(decoded)) = crate::builtins::decode_encoded_string(v) {
                return Ok(std::borrow::Cow::Owned(decoded.to_string_value()));
            }
            return Err(Self::buf_as_str_error(v, "Stringy"));
        }
        Self::unhandled_failure_error(v)?;
        Ok(std::borrow::Cow::Owned(v.to_string_value()))
    }

    pub(crate) fn blob_ordering(
        left: &Value,
        right: &Value,
    ) -> Result<Option<std::cmp::Ordering>, RuntimeError> {
        let (Some(left_class), Some(right_class)) =
            (Self::buf_class_name(left), Self::buf_class_name(right))
        else {
            return Ok(None);
        };
        // `utf8` and `utf16` are classes of their own, no other names of a
        // `Blob[uint8]`.
        let own_name = |class: &str| {
            if class.starts_with("utf") {
                class.to_string()
            } else {
                crate::runtime::utils::normalize_buf_type_name(class)
            }
        };
        if own_name(&left_class) != own_name(&right_class) {
            let shown = match crate::builtins::method_table::blob::render(right, true) {
                Some(Ok(text)) => text.to_string_value(),
                _ => String::new(),
            };
            return Err(
                crate::runtime::utils::typecheck_binding_parameter_with_hint(
                    "other",
                    &left_class,
                    right,
                    &crate::runtime::utils::short_repr_of_raku(&shown),
                    None,
                ),
            );
        }
        Ok(Some(Interpreter::buf_order(left, right)))
    }

    /// The six string-comparison opcodes: pop the operands and run the shared
    /// body ([`Interpreter::str_cmp_values`]).
    // Cost: as `str_cmp_values`.
    pub(super) fn exec_str_cmp_op(&mut self, kind: StrCmp) -> Result<(), RuntimeError> {
        // Two plain `Str` operands and no user candidate of the operator in
        // scope (ADR-18357 stage 2): compare them in place, through the same
        // `str_prim` routines as the general path, without moving them off
        // the stack or asking the coercion, junction and Blob questions that
        // cannot apply to a plain `Str`.
        if let Some(holds) = self.plain_str_cmp_on_stack(kind) {
            let len = self.stack.len();
            self.stack.truncate(len - 2);
            self.stack.push(Value::truth(holds));
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.str_cmp_values(kind, left, right)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: as `str_cmp_values`.
    pub(super) fn exec_str_eq_op(&mut self) -> Result<(), RuntimeError> {
        self.exec_str_cmp_op(StrCmp::Eq)
    }

    // Cost: as `str_cmp_values`.
    pub(super) fn exec_str_ne_op(&mut self) -> Result<(), RuntimeError> {
        self.exec_str_cmp_op(StrCmp::Ne)
    }

    /// The full `infix:<<=>>>` semantics, shared so the routine form
    /// (`&infix:<<=>>>($a, $b)`, reached by the real `Test.rakumod`'s
    /// `cmp-ok`) behaves identically to the `$a <=> $b` operator form — see
    /// the doc comment on [`Interpreter::num_eq_values`] for why that matters.
    pub(crate) fn spaceship_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let plain = match (left.view(), right.view()) {
            (ValueView::Int(l), ValueView::Int(r)) => Some(Some(l.cmp(&r))),
            (ValueView::Num(l), ValueView::Num(r)) => Some(l.partial_cmp(&r)),
            _ => small_real_order(&left, &right),
        };
        if let Some(order) = plain {
            // A `NaN` is unordered.
            return Ok(order.map_or(Value::NIL, runtime::make_order));
        }
        if !self.plain_infix_override("infix:<<=>>>")
            && let Some(order) = self.core_moment_order(&left, &right)
        {
            return Ok(order.map_or(Value::NIL, runtime::make_order));
        }
        self.eval_counting_with_junctions(left, right, |vm, l, r| {
            // `<=>` is numeric (unlike generic `cmp`): a bare numeric type object
            // operand throws X::Numeric::Uninitialized, matching rakudo.
            let (l, r) = version_operands(l, r);
            vm.refuse_outside_any("<=>", &l, &r)?;
            vm.check_numeric_operand_pair(&l, &r, "Real")?;
            if let Some(failure) = crate::runtime::utils::lazy_operand_failure(&l)
                .or_else(|| crate::runtime::utils::lazy_operand_failure(&r))
            {
                return Ok(failure);
            }
            let l = vm.warn_uninitialized_numeric_operand(l, 0)?;
            let r = vm.warn_uninitialized_numeric_operand(r, 1)?;
            let (l, r) = vm.coerce_ordering_real_methods_pair(l, r)?;
            if let Some(failure) = crate::vm::vm_comparison_ops::failure_operand(&l, &r) {
                return Ok(failure);
            }
            // NaN <=> anything produces Nil (unordered)
            if is_nan_value(&l) || is_nan_value(&r) {
                if let Some(failure) = crate::runtime::utils::operand_pair_failure(&l, &r) {
                    return Ok(failure);
                }
                return Ok(Value::NIL);
            }
            // Complex <=> Real: check $*TOLERANCE for imaginary part
            let (Some(l), Some(r)) = (vm.tolerated_as_real(&l), vm.tolerated_as_real(&r)) else {
                return Ok(crate::runtime::complex_real::not_orderable_failure());
            };
            if temporal_beside_another(&l, &r)
                && let Some(failure) = crate::runtime::utils::operand_pair_failure(&l, &r)
            {
                return Ok(failure);
            }
            let (l, r) = moments_as_numbers(l, r);
            let count = |v: Value| match v.descalarize().view() {
                ValueView::Hash(_) => crate::runtime::coerce_to_numeric(v),
                _ => v,
            };
            let (l, r) = (count(l), count(r));
            let ord = crate::vm::vm_comparison_ops::numeric_spaceship_ordering(&l, &r)?;
            Ok(runtime::make_order(ord))
        })
    }

    pub(super) fn exec_spaceship_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.spaceship_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// If a Complex value has an imaginary part within `$*TOLERANCE` (relative),
    /// coerce it to its real part. `None` for a Complex with a significant
    /// imaginary component.
    // Cost: O(d) for the `$*TOLERANCE` lookup, d = caller-stack depth.
    fn tolerated_as_real(&mut self, val: &Value) -> Option<Value> {
        if let ValueView::Complex(re, im) = val.view() {
            if im == 0.0 {
                return Some(Value::num(re));
            }
            let tolerance = loan_env!(self, get_dynamic_var("$*TOLERANCE"))
                .ok()
                .and_then(|v| runtime::to_float_value(&v))
                .unwrap_or(crate::runtime::DEFAULT_TOLERANCE);
            let re_abs = re.abs();
            if re_abs != 0.0 && im.abs() / re_abs <= tolerance {
                Some(Value::num(re))
            } else {
                None
            }
        } else {
            Some(val.clone())
        }
    }

    pub(super) fn exec_before_after_op(&mut self, is_before: bool) -> Result<(), RuntimeError> {
        let threaded = if is_before {
            self.thread_infix("infix:<before>", |vm| vm.exec_before_after_op(true))?
        } else {
            self.thread_infix("infix:<after>", |vm| vm.exec_before_after_op(false))?
        };
        if threaded {
            return Ok(());
        }
        let (left, right) = self.pop_fetched_operands()?;
        let result = self.before_after_values(is_before, left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `(min, max, excludes-min, excludes-max)` for a range-like value: a
    /// native `Range` variant is read directly (no dispatch); an `is Range`
    /// instance is read via `min`/`max`/`excludes-min`/`excludes-max` method
    /// calls, so a delegated (`has Range $!r handles <min max ...>`) or
    /// inherited accessor participates the same way a native Range's own
    /// fields do. `Ok(None)` when `v` is not range-like at all.
    pub(crate) fn range_parts_via_dispatch(
        &mut self,
        v: &Value,
    ) -> Result<Option<(Value, Value, bool, bool)>, RuntimeError> {
        let v = v.descalarize();
        if let Some(parts) = extract_range_parts(v) {
            return Ok(Some(parts));
        }
        let ValueView::Instance { class_name, .. } = v.view() else {
            return Ok(None);
        };
        if !self
            .types
            .class_mro(class_name.as_str())
            .iter()
            .any(|s| *s == crate::sym!("Range"))
        {
            return Ok(None);
        }
        let min = self.try_compiled_method_or_interpret(v.clone(), "min", vec![])?;
        let max = self.try_compiled_method_or_interpret(v.clone(), "max", vec![])?;
        let excl_min = self
            .try_compiled_method_or_interpret(v.clone(), "excludes-min", vec![])?
            .truthy();
        let excl_max = self
            .try_compiled_method_or_interpret(v.clone(), "excludes-max", vec![])?
            .truthy();
        Ok(Some((min, max, excl_min, excl_max)))
    }

    /// `cmp` between two range-like values, extended to cover an `is Range`
    /// instance on either side. A native `Range` vs `Range` already goes
    /// through the pure-value `range_cmp` path below; this is only reached
    /// when at least one side needs method dispatch to read its structural
    /// fields (tokuhirom/mutsu#8814 — an `Interval is Range` compared
    /// against a plain `Range` fell back to identity/type-based ordering
    /// instead of Range's own min/max/excludes-* comparison). `Ok(None)`
    /// unless both sides turn out to be range-like; the caller then falls
    /// through to the existing scalar/list handling.
    fn instance_range_cmp(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<std::cmp::Ordering>, RuntimeError> {
        if !self.types.is_range_mro_instance(left) && !self.types.is_range_mro_instance(right) {
            return Ok(None);
        }
        let l = self.range_parts_via_dispatch(left)?;
        let r = self.range_parts_via_dispatch(right)?;
        let (Some(l), Some(r)) = (l, r) else {
            return Ok(None);
        };
        Ok(Some(range_cmp_parts(&l, &r)))
    }

    /// Evaluate the native `cmp` candidate after user-defined infix candidates
    /// have declined. The routine form (`&infix:<cmp>(...)`) reaches this same
    /// implementation, just as the numeric comparison family does, so custom
    /// operator families do not accidentally fall through to the reduction
    /// bridge.
    // Cost: O(1) for two `Int`s; otherwise O(n) in the compared payloads (string
    // or element count).
    pub(crate) fn cmp_value(&mut self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        // Two machine `Int`s: none of the probes below (blob, NaN, range,
        // list, infinity, user stringifier, numeric bridge) applies, and the
        // final `spaceship_ordering` is their integer order.
        if let (ValueView::Int(a), ValueView::Int(b)) = (left.view(), right.view()) {
            return Ok(runtime::make_order(a.cmp(&b)));
        }
        if left.is_container_ref() || right.is_container_ref() {
            return self.cmp_value(left.into_deref(), right.into_deref());
        }
        // Lists nested without an end, or inside themselves, are a catchable
        // "Too deep recursion".
        crate::guard_native_stack!(self, self.cmp_value(left, right));
        // A Range in a `$` variable is the Range.
        if matches!(left.view(), ValueView::Scalar(_))
            || matches!(right.view(), ValueView::Scalar(_))
        {
            return self.cmp_value(left.descalarize().clone(), right.descalarize().clone());
        }
        if crate::vm::vm_undefined_operands::is_undefined_operand(&left)
            || crate::vm::vm_undefined_operands::is_undefined_operand(&right)
        {
            return self.cmp_undefined(left, right, None);
        }
        self.refuse_outside_any("cmp", &left, &right)?;
        Self::unhandled_failure_error(&left)?;
        Self::unhandled_failure_error(&right)?;
        // Two pairs, objects of an `is Pair` class among them, compare by key
        // and value, whatever `Str` the class declares.
        let (left, right) = match (carried_pair(&left), carried_pair(&right)) {
            (None, None) => (left, right),
            (l, r)
                if (l.is_some() || pair_parts(&left).is_some())
                    && (r.is_some() || pair_parts(&right).is_some()) =>
            {
                (l.unwrap_or(left), r.unwrap_or(right))
            }
            _ => (left, right),
        };
        // A `Match` compares by the string it matched.
        if left.is_match_instance() || right.is_match_instance() {
            let matched = |v: Value| {
                if v.is_match_instance() {
                    Value::str(v.to_string_value())
                } else {
                    v
                }
            };
            return self.cmp_value(matched(left), matched(right));
        }
        // A `Real` against a `Code` object ties two of rakudo's candidates.
        if let Some(err) = crate::runtime::cmp_candidate_tie::cmp_candidate_tie(&left, &right) {
            return Err(err);
        }
        if let Some(ord) = Self::blob_ordering(&left, &right)? {
            return Ok(runtime::make_order(ord));
        }
        // Beside anything else but an infinity a Blob compares as its string,
        // which only an encoded one has.
        if (Self::is_buf_value(&left) || Self::is_buf_value(&right))
            && ![&left, &right]
                .into_iter()
                .any(|v| is_pos_inf(v) || is_neg_inf(v))
        {
            let ord = Self::stringify_compare_operand(&left)?
                .cmp(&Self::stringify_compare_operand(&right)?);
            return Ok(runtime::make_order(ord));
        }
        // NaN in cmp context: compare as string "NaN"
        if is_nan_value(&left) || is_nan_value(&right) {
            // A Bool is its number here, not its name.
            let text = |v: &Value| match v.as_bool() {
                Some(flag) => i64::from(flag).to_string(),
                None => v.to_string_value(),
            };
            let ord = text(&left).cmp(&text(&right));
            return Ok(runtime::make_order(ord));
        }
        if let Some(ord) = self.instance_range_cmp(&left, &right)? {
            return Ok(runtime::make_order(ord));
        }
        // Two Pairs compare their keys, then their values, with `cmp`.
        if let (Some((a_key, a_value)), Some((b_key, b_value))) =
            (pair_parts(&left), pair_parts(&right))
        {
            let by_key = self.cmp_value(a_key, b_key)?;
            if runtime::methods_collection_ops::sort::sort_result_to_ordering(&by_key)
                != std::cmp::Ordering::Equal
            {
                return Ok(by_key);
            }
            return self.cmp_value(a_value.deref_container(), b_value.deref_container());
        }
        if let Some((left, right)) = crate::value::compare::as_pair_lists(&left, &right) {
            return self.cmp_value(left, right);
        }
        if let Some((left, right)) = self.iterable_object_items(&left, &right)? {
            return self.cmp_value(left, right);
        }
        // An object of a list class is compared as the list it holds.
        let left = left.list_subclass_storage().unwrap_or(left);
        let right = right.list_subclass_storage().unwrap_or(right);
        self.reify_map_grep_seq(&left)?;
        self.reify_map_grep_seq(&right)?;
        if let Some(order) = self.cmp_lazy_lists(&left, &right)? {
            return Ok(order);
        }
        if left.is_str_value() || right.is_str_value() {
            self.reify_for_pure_text(&left)?;
            self.reify_for_pure_text(&right)?;
        }
        if let Some(order) = crate::value::compare::compare_as_text(&left, &right) {
            return Ok(runtime::make_order(order));
        }
        // Two lists compare element by element with `cmp`, which warns about an
        // undefined element; the pure order below cannot.
        if let (Some(a), Some(b)) = (get_list_elements(&left), get_list_elements(&right))
            && a.iter().chain(b).any(|item| {
                let item = item.deref_container();
                crate::vm::vm_undefined_operands::is_undefined_operand(&item)
                    || pair_parts(&item).is_some_and(|(_, value)| holds_undefined(&value))
                    || self.needs_dispatched_order(&item)
            })
        {
            for (a, b) in a.iter().zip(b) {
                let order = self.cmp_value(a.deref_container(), b.deref_container())?;
                if runtime::methods_collection_ops::sort::sort_result_to_ordering(&order)
                    != std::cmp::Ordering::Equal
                {
                    return Ok(order);
                }
            }
            return Ok(runtime::make_order(a.len().cmp(&b.len())));
        }
        // For lists, ranges, and mixed-type comparisons (e.g. Pair cmp Inf),
        // use cmp_values which handles these cases correctly.
        if get_list_elements(&left).is_some() || get_list_elements(&right).is_some() {
            for side in [&left, &right] {
                self.reify_unread_lists(side)?;
                // The pure order below finds a gather in a list unread.
                self.reify_nested_map_grep_for_read(side)?;
            }
        }
        if get_list_elements(&left).is_some()
            || get_list_elements(&right).is_some()
            || is_range_value(&left)
            || is_range_value(&right)
            || is_pos_inf(&left)
            || is_neg_inf(&left)
            || is_pos_inf(&right)
            || is_neg_inf(&right)
        {
            let ord = cmp_values(&left, &right);
            return crate::value::render_guard::check_render(Ok(runtime::make_order(ord)));
        }
        // Rakudo's `infix:<cmp>(\a, \b)` falls back to `a.Stringy cmp
        // b.Stringy` once no Real/structural candidate applies, so an object
        // with its own `Str`/`Stringy` compares by that string, not its gist
        // (`S.new cmp "a"` with `method Str { "b" }` is More).
        if self.has_user_stringifier_operand(&left)
            || self.has_user_stringifier_operand(&right)
            || self.is_unreal_with_number(&left)
            || self.is_unreal_with_number(&right)
        {
            let (left, right) = self.coerce_str_compare_operands(left, right)?;
            let ord = Self::stringify_compare_operand(&left)?
                .cmp(&Self::stringify_compare_operand(&right)?);
            return Ok(runtime::make_order(ord));
        }
        // `cmp` has a candidate for two `Date`s and one for two `DateTime`s;
        // beside anything else one is no `Real`, so its string is compared.
        if temporal_beside_another(&left, &right) {
            let (left, right) = self.coerce_str_compare_operands(left, right)?;
            let ord = Self::stringify_compare_operand(&left)?
                .cmp(&Self::stringify_compare_operand(&right)?);
            return Ok(runtime::make_order(ord));
        }
        let fallback_left = left.clone();
        let fallback_right = right.clone();
        let (left, right) = self
            .coerce_numeric_bridge_pair(left, right)
            .unwrap_or((fallback_left, fallback_right));
        let mut ord = spaceship_ordering(&left, &right);
        // Two allomorphs of one number are ordered by their strings.
        if ord.is_eq() && is_allomorph(&left) && is_allomorph(&right) {
            ord = left.string_value_cow().cmp(&right.string_value_cow());
        }
        crate::value::render_guard::check_render(Ok(runtime::make_order(ord)))
    }

    /// The two operands of `cmp` as lists, when both are `Iterable` and at
    /// least one is an object of a class that declares its own `iterator`:
    /// rakudo compares what the iterators give.
    // Cost: O(1) to decline (memoized probes); else O(n), n = items of the
    // objects' iterators.
    fn iterable_object_items(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<(Value, Value)>, RuntimeError> {
        if !self.is_own_iterable_object(left) && !self.is_own_iterable_object(right) {
            return Ok(None);
        }
        if !self.type_matches_value("Iterable", left) || !self.type_matches_value("Iterable", right)
        {
            return Ok(None);
        }
        // One object beside itself is not read at all.
        if crate::value::identity::values_same_object(left, right) {
            let empty = || Value::array(Vec::new());
            return Ok(Some((empty(), empty())));
        }
        let mut items = |side: &Value| -> Result<Value, RuntimeError> {
            if self.is_own_iterable_object(side) {
                return self.drive_user_iterator_items(side).map(Value::array);
            }
            if matches!(side.view(), ValueView::Hash(_)) {
                return self.try_compiled_method_or_interpret(side.clone(), "sort", Vec::new());
            }
            Ok(side.clone())
        };
        Ok(Some((items(left)?, items(right)?)))
    }

    /// Whether `value` is an object of a user class that does `Iterable` with
    /// an `iterator` of its own.
    // Cost: O(1), two memoized probes.
    fn is_own_iterable_object(&mut self, value: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return false;
        };
        self.has_user_method(class_name.as_str(), "iterator")
            && self.class_does_role(class_name.as_str(), "Iterable")
    }

    /// Whether `value` is an object with a `Numeric` or an `elems` of its own whose class is no
    /// number: `cmp` asks a `Real` for its number, and no other object.
    // Cost: one method lookup and one memoized role lookup.
    fn is_unreal_with_number(&mut self, value: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return false;
        };
        (self.has_user_method(class_name.as_str(), "Numeric")
            || self.has_user_method(class_name.as_str(), "elems"))
            && !crate::builtins::method_table::is_user_real_instance(self, value)
            && crate::value::numeric_payload::numeric_subclass_payload(value).is_none()
    }

    /// `cmp` of two lists of which at least one is still lazy: both are read
    /// one element at a time, up to the first that differs or to the end of
    /// the shorter one. `None` when neither is lazy or one is no list.
    // Cost: O(k), k = elements up to the first that differs, plus what
    // producing them costs.
    fn cmp_lazy_lists(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let is_lazy = |v: &Value| match v.view() {
            ValueView::LazyList(list) => list.is_lazy_now(),
            ValueView::Seq(body) => body.is_gather_source(),
            ValueView::Array(data, _) => data.is_lazy(),
            _ => false,
        };
        if !is_lazy(left) && !is_lazy(right) {
            return Ok(None);
        }
        // Comparing leaves a gather readable, as Rakudo's `cmp` caches it.
        let stream = |v: &Value| {
            if let ValueView::Seq(body) = v.view()
                && body.is_gather_source()
            {
                body.mark_cache_requested();
            }
            self.gather_stream(v.clone())
        };
        let (left, right) = (&stream(left), &stream(right));
        // An array with the list as its tail pulls it an element at a time.
        let readable = |v: &Value| match v.view() {
            ValueView::LazyList(_) => Some(Value::lazy_tailed_array(v.clone())),
            // `gather {...} cmp 1`: a list of one.
            _ if v.is_scalar_leaf() => Some(Value::array(vec![v.clone()])),
            _ => get_list_elements(v).is_some().then(|| v.clone()),
        };
        let (Some(left), Some(right)) = (readable(left), readable(right)) else {
            return Ok(None);
        };
        self.reify_unread_lists(&left)?;
        self.reify_unread_lists(&right)?;
        let element = |array: &Value, i: usize| {
            get_list_elements(array)
                .and_then(|items| items.get(i))
                .map(Value::deref_container)
        };
        for i in 0.. {
            self.reify_array_to(&left, i + 1)?;
            self.reify_array_to(&right, i + 1)?;
            let order = match (element(&left, i), element(&right, i)) {
                (Some(a), Some(b)) => self.cmp_value(a, b)?,
                (a, b) => runtime::make_order(a.is_some().cmp(&b.is_some())),
            };
            if element(&left, i).is_none()
                || element(&right, i).is_none()
                || runtime::methods_collection_ops::sort::sort_result_to_ordering(&order)
                    != std::cmp::Ordering::Equal
            {
                return Ok(Some(order));
            }
        }
        Ok(None)
    }

    /// The refusal of a string-ordering operator (`coll`, `unicmp`) whose
    /// candidates want two defined `Cool` operands or two `Pair`s.
    // Cost: O(m), m = the MRO of an operand's class.
    pub(crate) fn refuse_unordered_strings(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        use crate::vm::vm_undefined_operands::is_undefined_operand;
        let is_pair =
            |v: &Value| matches!(v.view(), ValueView::Pair(..) | ValueView::ValuePair(..));
        let fits = !is_undefined_operand(left)
            && !is_undefined_operand(right)
            && ((is_pair(left) && is_pair(right))
                || (self.type_matches_value("Cool", left)
                    && self.type_matches_value("Cool", right)));
        if fits {
            return Ok(());
        }
        Err(crate::runtime::undefined_numeric::routine_no_match(
            &format!("infix:<{op}>"),
            &[left.clone(), right.clone()],
        ))
    }

    /// A concrete, non-`Real` user object whose class defines `Str` or
    /// `Stringy` -- the operand `cmp` must compare through that method.
    pub(crate) fn has_user_stringifier_operand(&mut self, v: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = v.view() else {
            return false;
        };
        if Self::is_buf_value(v) || self.is_real_role_object(v) {
            return false;
        }
        let cn = class_name.resolve();
        self.has_user_method(&cn, "Stringy")
            || self.has_user_method(&cn, "Str")
            || self.types.value_is_exception_instance(v)
            || self.is_iterator_sequence_instance(v)
    }

    pub(super) fn exec_cmp_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<cmp>", Self::exec_cmp_op)? {
            return Ok(());
        }
        let (left, right) = self.pop_fetched_operands()?;
        let (left, right) = (left.hllize_operand(), right.hllize_operand());
        // `cmp` also has user multi candidates. An exported first-class
        // operator value (for example Version::Semverish's custom family)
        // must take precedence over the structural/numeric fallback below.
        let result = if let Some(value) = self.try_user_infix("infix:<cmp>", &left, &right)? {
            value
        } else {
            self.cmp_value(left, right)?
        };
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_coll_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<coll>", Self::exec_coll_op)? {
            return Ok(());
        }
        let (left, right) = self.pop_fetched_operands()?;
        // A declared `multi infix:<coll>` is a candidate of the core operator.
        if let Some(value) = self.try_user_infix("infix:<coll>", &left, &right)? {
            self.stack.push(value);
            return Ok(());
        }
        let (left, right) = (left.into_deref(), right.into_deref());
        self.refuse_unordered_strings("coll", &left, &right)?;
        self.reify_for_pure_text(&left)?;
        self.reify_for_pure_text(&right)?;
        let left_s = Self::stringify_compare_operand(&left)?;
        let right_s = Self::stringify_compare_operand(&right)?;

        // Get $*COLLATION settings
        let settings = self.get_collation_settings();
        let result = crate::builtins::collation::coll_compare(&left_s, &right_s, &settings);
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_unicmp_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<unicmp>", Self::exec_unicmp_op)? {
            return Ok(());
        }
        let (left, right) = self.pop_fetched_operands()?;
        // A declared `multi infix:<unicmp>` is a candidate of the core operator.
        if let Some(value) = self.try_user_infix("infix:<unicmp>", &left, &right)? {
            self.stack.push(value);
            return Ok(());
        }
        let (left, right) = (left.into_deref(), right.into_deref());
        self.refuse_unordered_strings("unicmp", &left, &right)?;
        self.reify_for_pure_text(&left)?;
        self.reify_for_pure_text(&right)?;
        let left_s = Self::stringify_compare_operand(&left)?;
        let right_s = Self::stringify_compare_operand(&right)?;

        // Unlike `coll`, `unicmp` always uses the default Unicode collation and
        // is not influenced by the `$*COLLATION` dynamic variable.
        let settings = crate::builtins::collation::CollationSettings::default();
        let result = crate::builtins::collation::coll_compare(&left_s, &right_s, &settings);
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(p), p = common prefix (plain Str operands are borrowed, any other
    // is stringified first).
    pub(super) fn exec_leg_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.str_leg(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `infix:<leg>`: the operands' `.Stringy` compared, with the same
    /// coercion (a user `Str` method, a `utf8` decode, a `Proxy` FETCH) and
    /// junction autothreading as `eq` / `lt`. Rakudo has no Blob candidate
    /// for `leg`, so a Blob operand dies (`X::Buf::AsStr`, method `Stringy`)
    /// even against another Blob. The opcode, `&infix:<leg>` and the metaop
    /// forms all come here (the latter two through
    /// [`Interpreter::comparison_family_values`]).
    pub(crate) fn str_leg(&mut self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        if let Some(value) = self.try_user_str_infix("infix:<leg>", &left, &right)? {
            return Ok(value);
        }
        self.str_leg_core(left, right)
    }

    /// [`Self::str_leg`] without the user-candidate probe: the CORE operator
    /// (`&CORE::infix:<leg>`, #15922).
    // Cost: as `str_leg`.
    pub(crate) fn str_leg_core(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.refuse_outside_any("leg", &left, &right)?;
        let (left, right) = self.coerce_str_compare_operands(left, right)?;
        self.eval_binary_with_junctions(left, right, |_, l, r| {
            Ok(runtime::make_order(crate::builtins::str_prim::str_order(
                &Self::stringify_compare_operand(&l)?,
                &Self::stringify_compare_operand(&r)?,
            )))
        })
    }

    // Cost: as `identical_values`.
    pub(super) fn exec_strict_eq_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.identical_values(false, left, right)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: as `identical_values`.
    pub(super) fn exec_strict_ne_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.identical_values(true, left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `Value::eqv` is a pure, interpreter-free comparison (see the
    /// `resolve_proxies_in_value` comment below for the general shape of
    /// this problem): it reads a `ValueView::Seq` body's elements directly
    /// via `Deref`, which sees an EMPTY vec for a not-yet-touched deferred
    /// body (`IO::Handle.lines`/`.words`, `Seq.new($iterator)`) — even one
    /// `.cache`d moments earlier, since `.cache` itself is lazy and does not
    /// pull (`SeqBody::mark_cache_requested`'s doc comment). Without this,
    /// `$deferred_seq eqv $other` silently compares against zero elements
    /// instead of throwing OR comparing correctly (surfaced by
    /// `roast/S16-io/words.t`'s `is-eqv words(), <...>.Seq` after
    /// `Test::Util`'s `is-eqv` explicitly `.cache`s both sides first). `eqv`
    /// consumes a Seq operand in raku (measured: `$s eqv $s2; $s.List`
    /// throws `X::Seq::Consumed`), so route through `take_seq_body` — which
    /// correctly SERVES instead of stealing when `.cache` was requested or
    /// the body was already `retained`.
    fn reify_or_consume_eqv_operand(&mut self, value: Value) -> Result<Value, RuntimeError> {
        // Same problem, other representation: a `gather`/`IO::CatHandle.lines`
        // result is a `ValueView::LazyList`, and `Value::eqv` has no
        // LazyList-vs-anything arm at all (`value/types_eqv.rs` only pairs a
        // LazyList with another LazyList, by identity), so
        // `(gather { take 1; take 2 }).List eqv (1, 2)` answered False without
        // ever running the body. Force it here, into the SAME view its own
        // method dispatch would produce (`vm_call_method_ops.rs`'s
        // `in_list_context` branch), so the comparison sees a real List/Array.
        // A list that `.is-lazy` is left alone: the caller
        // has already decided those cases without iterating.
        if value.is_lazy_list_value()
            && let ValueView::LazyList(ll) = value.view()
            && !ll.is_lazy_now()
        {
            let items = self.force_lazy_list_vm(&ll)?;
            return Ok(if ll.in_list_context() {
                Value::array(items)
            } else {
                Value::seq(items)
            });
        }
        // It stays a HyperSeq, which is not `eqv` a Seq of the same elements.
        self.read_hyper_seq(&value, crate::value::HyperRead::Iterator)?;
        let ValueView::Seq(body) = value.view() else {
            return Ok(value);
        };
        if !body.needs_touch() {
            return Ok(value);
        }
        let body = Arc::clone(&body);
        let (items, outcome) = self.take_seq_body(&body)?;
        Ok(if matches!(outcome, SeqTaken::Taken) {
            // Keep the handle's Raku type: a `SeqView::List` handle (from
            // `.cache` on a not-yet-reified Seq, ADR-0038 S2) is a
            // `List`, and `eqv` is type-strict — rebuilding it as a plain
            // `Seq` here would make `$seq.cache eqv (1, 2, 3)` answer False.
            match body.view() {
                crate::value::SeqView::List => Value::array(items),
                crate::value::SeqView::ItemList => Value::array(items).item(),
                // `.sort` hands back a fresh `Seq`; the ITEMIZATION of the
                // receiver's handle belongs to the container it was read from,
                // not to the new sequence, so `ItemSeq` degrades to `Seq`.
                crate::value::SeqView::Seq | crate::value::SeqView::ItemSeq => Value::seq(items),
            }
        } else {
            value
        })
    }

    /// Two Seqs, or lists kept lazy, inside the operands of an `eqv`, run and
    /// used up; `None` when only one of them is lazy.
    // Cost: the run of both.
    pub(super) fn eqv_seq_operands(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<(Value, Value)>, RuntimeError> {
        match (lazy_eqv_type(left), lazy_eqv_type(right)) {
            (None, None) => {}
            (Some(a), Some(b)) if a == b => return Err(RuntimeError::cannot_lazy_action("eqv")),
            _ => return Ok(None),
        }
        let left = self.reify_or_consume_eqv_operand(left.clone())?;
        let right = self.reify_or_consume_eqv_operand(right.clone())?;
        Ok(Some((
            self.resolve_proxies_in_value(&left)?,
            self.resolve_proxies_in_value(&right)?,
        )))
    }

    pub(super) fn exec_eqv_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.eqv_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// The full `infix:<eqv>` semantics: the lazy-iterable rules, `Proxy`
    /// element resolution, the same-Seq identity fast path, and the Seq
    /// reify/consume protocol (which is what raises `X::Seq::Consumed`), on top
    /// of the pure [`Value::eqv`] comparison.
    ///
    /// Shared so that calling the operator as a routine — `&infix:<eqv>($a,
    /// $b)`, which is exactly what the real `Test.rakumod`'s `cmp-ok` does via
    /// `&CALLER::LEXICAL::("infix:<eqv>")` — behaves identically to the `a eqv
    /// b` operator form. The routine path used to land on the pure
    /// `apply_reduction_op` fold instead, so `cmp-ok $consumed1, 'eqv',
    /// $consumed2` silently answered `False` where the operator throws.
    /// Cost: O(1) on a kind/length mismatch of two Array/List operands, else O(i)
    /// to the first differing element pair (Proxy elements are resolved pair by
    /// pair, not in a pre-scan); O(e_l + e_r), e = total nodes of each operand,
    /// for any other operand shape (the Proxy pre-scan walks both in full).
    pub(crate) fn eqv_values(&mut self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        // A user `multi sub infix:<eqv>` is part of the operator's candidate
        // set. It must get first refusal for object operands (for example,
        // Version::Semverish exports an eqv candidate that delegates to its
        // semantic `.eqv` method); structural `Value::eqv` is only the core
        // implementation after user candidates decline.
        if let Some(value) = self.try_user_infix("infix:<eqv>", &left, &right)? {
            return Ok(value);
        }
        self.core_eqv_values(left, right)
    }

    /// The core `infix:<eqv>` alone (`&CORE::infix:<eqv>`): [`Self::eqv_values`]
    /// without the first refusal it gives a user candidate.
    // Cost: as `eqv_values`.
    pub(crate) fn core_eqv_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        // `eqv` on two lazy iterables of the SAME type cannot be answered without
        // iterating them, so it throws X::Cannot::Lazy (action `eqv`). Two lazy
        // iterables of DIFFERENT type are trivially not-eqv (no iteration needed),
        // and so is a lazy operand against a non-lazy one: Rakudo's `eqv`
        // compares `.is-lazy` before any element, and an infinite list cannot
        // be forced to compare its elements anyway (#10846).
        // One and the same lazy list is `eqv` itself without a look inside.
        if let (ValueView::LazyList(l), ValueView::LazyList(r)) = (left.view(), right.view())
            && crate::gc::Gc::ptr_eq(&l, &r)
        {
            return Ok(Value::TRUE);
        }
        if let (ValueView::Array(l, l_kind), ValueView::Array(r, r_kind)) =
            (left.view(), right.view())
            && l_kind.is_lazy()
            && r_kind.is_lazy()
            && crate::gc::Gc::ptr_eq(&l, &r)
        {
            return Ok(Value::TRUE);
        }
        match (lazy_eqv_type(&left), lazy_eqv_type(&right)) {
            (Some(a), Some(b)) if a == b => return Err(RuntimeError::cannot_lazy_action("eqv")),
            (Some(_), Some(_)) => return Ok(Value::FALSE),
            (Some(_), None) | (None, Some(_)) => return Ok(Value::FALSE),
            (None, None) => {}
        }
        // `$seq eqv (1, 2)`: the types differ, so neither side is read and the
        // Seq stays usable, a used-up one included.
        if let (Some(l), Some(r)) = (iterable_eqv_type(&left), iterable_eqv_type(&right))
            && l != r
        {
            return Ok(Value::FALSE);
        }
        // A type object operand (`$seq eqv Any`) is answered by the `:U`
        // candidate without iterating the other side: the Seq stays usable.
        // So is a plain scalar one, whose type differs (`$seq eqv 5`).
        let answered_by_type =
            |value: &Value| matches!(value.view(), ValueView::Package(_)) || value.is_scalar_leaf();
        if answered_by_type(&left) && Self::is_unread_seq(&right)
            || answered_by_type(&right) && Self::is_unread_seq(&left)
        {
            return Ok(Value::FALSE);
        }
        // Both walks below run user code (a Proxy FETCH, an element's `eqv`)
        // over the operands, so a shared Array/Hash is compared as a snapshot
        // (ADR-0068 §20).
        let (left, right) = crate::value::container_read::read_operands(left, right);
        if let Some(answer) = self.eqv_arrays_lockstep(&left, &right)? {
            return Ok(Value::truth(answer));
        }
        // `Value::eqv` is a pure, interpreter-free comparison, so it cannot call
        // a `Proxy` element's FETCH callback itself. `eval_binary_with_junctions`
        // already auto-FETCHes a top-level Proxy; resolve any Proxy elements
        // nested inside an Array/List/Hash/... here too, matching raku (`(1,
        // 2).map({ Proxy.new(...) }).List eqv (1, 2)` reads each element).
        let left = self.resolve_proxies_in_value(&left)?;
        let right = self.resolve_proxies_in_value(&right)?;
        // `$a eqv $a` (the SAME Seq value, e.g. `my $b = $a; $a eqv $b`) is
        // trivially True without touching the iterator at all — measured
        // directly against raku: it neither throws NOR leaves `$a`
        // consumed afterward (`roast/S03-operators/eqv.t`'s "Seq eqv Seq"
        // subtest pins both). Comparing two DIFFERENT Seq values still
        // consumes each independently below (measured: `$s eqv $s2; $s.List`
        // throws) — this is narrowly an identity fast path, not a general
        // eqv-skips-consumption rule.
        if let (ValueView::Seq(lb), ValueView::Seq(rb))
        | (ValueView::HyperSeq(lb), ValueView::HyperSeq(rb))
        | (ValueView::RaceSeq(lb), ValueView::RaceSeq(rb)) = (left.view(), right.view())
            && Arc::ptr_eq(&lb, &rb)
        {
            return Ok(Value::TRUE);
        }
        let (left, right) = if answered_by_type(&left) || answered_by_type(&right) {
            (left, right)
        } else {
            (
                self.reify_or_consume_eqv_operand(left)?,
                self.reify_or_consume_eqv_operand(right)?,
            )
        };
        // A deferred Seq (`.map` over `CArray` element references) has no
        // elements to scan until it is reified just above, so its Proxy
        // elements are resolved now (#16535).
        let (left, right) = (
            self.resolve_proxies_in_value(&left)?,
            self.resolve_proxies_in_value(&right)?,
        );
        self.eval_binary_with_junctions(left, right, |interp, l, r| {
            // The comparison itself asks two objects of one class.
            if !of_one_class(&l, &r) {
                interp.refuse_unlikenable(&l, &r)?;
            }
            interp.eqv_rakudo(&l, &r).map(Value::truth)
        })
    }

    /// `eqv` of two Array/List operands without the whole-operand Proxy
    /// pre-scan: the kind and length are compared first, then the element
    /// pairs in order, each resolved through any `Proxy` just before its
    /// pure [`Value::eqv`], stopping at the first difference -- so a length
    /// mismatch is O(1) and an early difference O(i), as in Rakudo. `None`
    /// for any other operand shape.
    // Cost: O(1) on a kind/length mismatch, else O(i) to the first differing
    // element pair (recursing into it), O(e) when equal.
    fn eqv_arrays_lockstep(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<bool>, RuntimeError> {
        let len = match (left.view(), right.view()) {
            (ValueView::Array(a, a_kind), ValueView::Array(b, b_kind)) => {
                if a_kind.is_real_array() != b_kind.is_real_array()
                    || a.len() != b.len()
                    || !crate::value::eqv_container_type::same_container_parameterization(
                        left, right,
                    )
                {
                    return Ok(Some(false));
                }
                a.len()
            }
            _ => return Ok(None),
        };
        let element = |v: &Value, i: usize| match v.view() {
            ValueView::Array(items, _) => items.as_slice().get(i).cloned(),
            _ => None,
        };
        for i in 0..len {
            // A Proxy FETCH may run arbitrary code, so the pair is re-read by
            // index each step; a side that shrank underneath is a difference.
            let (Some(x), Some(y)) = (element(left, i), element(right, i)) else {
                return Ok(Some(false));
            };
            let x = self.resolve_proxies_in_value(&x)?;
            let y = self.resolve_proxies_in_value(&y)?;
            if !of_one_class(&x, &y) {
                self.refuse_unlikenable(&x, &y)?;
            }
            if !self.eqv_rakudo(&x, &y)? {
                return Ok(Some(false));
            }
        }
        Ok(Some(true))
    }
}

// Cost: O(1), one laziness flag read for a Seq or lazy list.
fn lazy_compare_placeholder(value: &Value) -> bool {
    match value.view() {
        ValueView::LazyList(list) => list.is_genuinely_lazy(),
        ValueView::Seq(body) => body.is_lazy(),
        _ => false,
    }
}

/// `utf8` and `utf16` are the Blob types with a working `.Str` (they
/// decode), so a string comparison against one compares the decoded text
/// in rakudo:
/// `"bumble".encode eq "bumble"` is True. Undecodable bytes fall through to
/// the byte-wise Buf comparison rather than erroring. Only the comparators
/// do this — infix `~` concatenates two Blobs into a Blob, so
/// `coerce_stringy_operand` itself must leave a utf8 alone.
fn decode_utf8_compare_operand(v: Value) -> Value {
    if let Some(Ok(decoded)) = crate::builtins::decode_encoded_string(&v) {
        return decoded;
    }
    v
}

/// Whether an object's reserved attributes make it a `Date` or a `DateTime`.
// Cost: O(1).
fn has_mark(v: &Value, is_kind: fn(&crate::value::AttrMap) -> bool) -> bool {
    matches!(v.descalarize().view(), ValueView::Instance { attributes, .. }
        if is_kind(&attributes.as_map()))
}

/// Whether `value` is a `Date`, not a `DateTime`.
// Cost: O(1).
pub(super) fn is_date_value(value: &Value) -> bool {
    has_mark(value, crate::value::temporal_core::is_date)
}

/// Whether one operand is a `Date` or a `DateTime` and the other is not of the
/// same kind, or one is an `Instant` and the other a string.
// Cost: O(1).
fn temporal_beside_another(left: &Value, right: &Value) -> bool {
    use crate::value::temporal_core::{is_date, is_datetime};
    let instant = |v: &Value| crate::builtins::arith::instance_instant_value(v).is_some();
    if instant(left) && right.is_str_value() || left.is_str_value() && instant(right) {
        return true;
    }
    has_mark(left, is_date) != has_mark(right, is_date)
        || has_mark(left, is_datetime) != has_mark(right, is_datetime)
}

/// The operands of a numeric comparison with a lone `DateTime` read as the
/// seconds of its `Instant`. Two `DateTime`s are compared as they are.
// Cost: O(l), l = leap seconds (a table of 28).
pub(super) fn moments_as_numbers(left: Value, right: Value) -> (Value, Value) {
    use crate::value::temporal_core::is_datetime;
    if has_mark(&left, is_datetime) == has_mark(&right, is_datetime) {
        return (left, right);
    }
    (
        runtime::coerce_to_numeric(left),
        runtime::coerce_to_numeric(right),
    )
}

/// The number of an enum value; any other value as it is.
// Cost: O(1).
fn enum_number(value: &Value) -> Value {
    match value.view() {
        ValueView::Enum { value: number, .. } => number.to_value(),
        _ => value.clone(),
    }
}

pub(super) fn spaceship_ordering(left: &Value, right: &Value) -> std::cmp::Ordering {
    // Unwrap Mixin for comparison
    // The Mixin and Bool probes read the tag only (ADR-22594).
    let left = match left.is_mixin_value().then(|| left.view()) {
        Some(ValueView::Mixin(inner, _)) => inner.as_ref(),
        _ => left,
    };
    let right = match right.is_mixin_value().then(|| right.view()) {
        Some(ValueView::Mixin(inner, _)) => inner.as_ref(),
        _ => right,
    };
    // A Bool numifies (False → 0, True → 1) in ordered comparison, so
    // `0 cmp False` / `0 <=> False` / `False before 0` all treat it as its
    // Int value, matching Rakudo. Without this it hits the string-comparison
    // fallback below ("0" vs "False") and mis-orders.
    let normalize_bool =
        |v: &Value| -> Option<Value> { v.as_bool().map(|flag| Value::int(i64::from(flag))) };
    let left_norm = normalize_bool(left);
    let right_norm = normalize_bool(right);
    let left = left_norm.as_ref().unwrap_or(left);
    let right = right_norm.as_ref().unwrap_or(right);
    match (left.view(), right.view()) {
        (ValueView::Int(a), ValueView::Int(b)) => a.cmp(&b),
        (_, _)
            if (is_rationalish(left) || is_rationalish(right))
                && matches!(
                    left.view(),
                    ValueView::Int(_)
                        | ValueView::BigInt(_)
                        | ValueView::Rat(_, _)
                        | ValueView::FatRat(_, _)
                        | ValueView::BigRat(_, _)
                )
                && matches!(
                    right.view(),
                    ValueView::Int(_)
                        | ValueView::BigInt(_)
                        | ValueView::Rat(_, _)
                        | ValueView::FatRat(_, _)
                        | ValueView::BigRat(_, _)
                ) =>
        {
            runtime::to_big_rat_parts(left)
                .zip(runtime::to_big_rat_parts(right))
                .and_then(|(a, b)| runtime::compare_big_rat_parts(a, b))
                .unwrap_or(std::cmp::Ordering::Equal)
        }
        (ValueView::Num(a), ValueView::Num(b)) => {
            a.partial_cmp(&b).unwrap_or(std::cmp::Ordering::Equal)
        }
        // Big integers compare exactly; the f64 fallback below would
        // collapse neighbours beyond 2**53 into `Same`.
        (ValueView::BigInt(a), ValueView::BigInt(b)) => a.as_ref().cmp(b.as_ref()),
        (ValueView::BigInt(a), ValueView::Int(b)) => a.as_ref().cmp(&num_bigint::BigInt::from(b)),
        (ValueView::Int(a), ValueView::BigInt(b)) => num_bigint::BigInt::from(a).cmp(b.as_ref()),
        (ValueView::Int(a), ValueView::Num(b)) => (a as f64)
            .partial_cmp(&b)
            .unwrap_or(std::cmp::Ordering::Equal),
        (ValueView::Num(a), ValueView::Int(b)) => a
            .partial_cmp(&(b as f64))
            .unwrap_or(std::cmp::Ordering::Equal),
        (
            ValueView::Instance {
                attributes: left_attrs,
                ..
            },
            ValueView::Instance {
                attributes: right_attrs,
                ..
            },
        ) if crate::value::temporal_core::is_datetime(&left_attrs.as_map())
            && crate::value::temporal_core::is_datetime(&right_attrs.as_map()) =>
        {
            let nanos = |attributes: &crate::gc::Gc<crate::value::InstanceAttrs>| {
                crate::builtins::methods_0arg::temporal::datetime_to_tai_nanos(
                    &crate::builtins::methods_0arg::temporal::datetime_attrs(&attributes.as_map()),
                )
            };
            nanos(&left_attrs).cmp(&nanos(&right_attrs))
        }
        (_, _)
            if matches!(
                left.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(_, _)
                    | ValueView::FatRat(_, _)
                    | ValueView::BigRat(_, _)
            ) && matches!(
                right.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(_, _)
                    | ValueView::FatRat(_, _)
                    | ValueView::BigRat(_, _)
            ) =>
        {
            value_to_f64(left)
                .partial_cmp(&value_to_f64(right))
                .unwrap_or(std::cmp::Ordering::Equal)
        }
        // Complex cmp: compare real parts first, then imaginary parts
        // NaN sorts as Greater (More) in Raku
        (ValueView::Complex(ar, ai), ValueView::Complex(br, bi)) => {
            if ar.is_nan() || ai.is_nan() {
                return std::cmp::Ordering::Greater;
            }
            match ar.partial_cmp(&br).unwrap_or(std::cmp::Ordering::Greater) {
                std::cmp::Ordering::Equal => {
                    ai.partial_cmp(&bi).unwrap_or(std::cmp::Ordering::Greater)
                }
                ord => ord,
            }
        }
        // Complex vs Real: treat Real as Complex with im=0. Anything else
        // (a Str, say) falls to the Stringy comparison below, like Rakudo's
        // `infix:<cmp>(\a, \b)` candidate: `"0+NaNi" cmp 0i` is More.
        (ValueView::Complex(ar, ai), _) if is_real_value(right) => {
            if ar.is_nan() || ai.is_nan() {
                return std::cmp::Ordering::Greater;
            }
            let br = value_to_f64(right);
            match ar.partial_cmp(&br).unwrap_or(std::cmp::Ordering::Greater) {
                std::cmp::Ordering::Equal => {
                    ai.partial_cmp(&0.0).unwrap_or(std::cmp::Ordering::Greater)
                }
                ord => ord,
            }
        }
        (_, ValueView::Complex(br, bi)) if is_real_value(left) => {
            if br.is_nan() || bi.is_nan() {
                return std::cmp::Ordering::Greater;
            }
            let ar = value_to_f64(left);
            match ar.partial_cmp(&br).unwrap_or(std::cmp::Ordering::Greater) {
                std::cmp::Ordering::Equal => 0.0f64
                    .partial_cmp(&bi)
                    .unwrap_or(std::cmp::Ordering::Greater),
                ord => ord,
            }
        }
        (
            ValueView::Version {
                parts: ap,
                plus: apl,
                minus: ami,
                ..
            },
            ValueView::Version {
                parts: bp,
                plus: bpl,
                minus: bmi,
                ..
            },
        ) => runtime::version_cmp(ap, apl, ami, bp, bpl, bmi),
        // Enum values: compare by their integer value
        (ValueView::Enum { value: av, .. }, ValueView::Enum { value: bv, .. }) => {
            av.as_i64().cmp(&bv.as_i64())
        }
        // Range cmp Range (both must be ranges; Range vs List handled below)
        (_, _) if is_range_value(left) && is_range_value(right) => range_cmp(left, right),
        // Real cmp Range (where Real is not a list/range)
        (_, _)
            if is_range_value(right)
                && !is_range_value(left)
                && get_list_elements(left).is_none() =>
        {
            let left = enum_number(left);
            let as_range = Value::generic_range(left.clone(), left, false, false);
            range_cmp(&as_range, right)
        }
        // Range cmp Real (where Real is not a list/range)
        (_, _)
            if is_range_value(left)
                && !is_range_value(right)
                && get_list_elements(right).is_none() =>
        {
            let right = enum_number(right);
            let as_range = Value::generic_range(right.clone(), right, false, false);
            range_cmp(left, &as_range)
        }
        // List/Array cmp (including Range vs List: expand range to list)
        (_, _)
            if get_list_elements(left).is_some()
                || get_list_elements(right).is_some()
                || is_range_value(left)
                || is_range_value(right) =>
        {
            // One value past the other list settles which one is longer, so an
            // endless range is read no further.
            let past = |v: &Value| get_list_elements(v).map_or(usize::MAX, |list| list.len() + 1);
            let l_vec;
            let l_elems: &[Value] = if let Some(elems) = get_list_elements(left) {
                elems
            } else if is_range_value(left) {
                l_vec = expand_range_to_list(left, past(right));
                &l_vec
            } else if left.is_quanthash() || left.is_hash_view_value() {
                l_vec = runtime::value_to_list(left);
                &l_vec
            } else {
                l_vec = vec![left.clone()];
                &l_vec
            };
            let r_vec;
            let r_elems: &[Value] = if let Some(elems) = get_list_elements(right) {
                elems
            } else if is_range_value(right) {
                r_vec = expand_range_to_list(right, past(left));
                &r_vec
            } else if right.is_quanthash() || right.is_hash_view_value() {
                r_vec = runtime::value_to_list(right);
                &r_vec
            } else {
                r_vec = vec![right.clone()];
                &r_vec
            };
            for (le, re) in l_elems.iter().zip(r_elems.iter()) {
                let ord = cmp_values(le, re);
                if ord != std::cmp::Ordering::Equal {
                    return ord;
                }
            }
            l_elems.len().cmp(&r_elems.len())
        }
        // Str cmp Str lands here.
        // Cost: O(p), p = common prefix (plain Str operands are borrowed).
        _ => left.string_value_cow().cmp(&right.string_value_cow()),
    }
}

/// The `.WHAT`-flavoured type tag of an iterable that `.is-lazy` (a finite one
/// marked `lazy` included), which `eqv` does not iterate, or `None` when the
/// value is not lazy. The tag follows `.WHAT`: a bare lazy `Seq` is `Seq`, a
/// `.List`-coerced one is `List`, a lazy-tailed `Array` is `Array`.
fn lazy_eqv_type(v: &Value) -> Option<&'static str> {
    match v.view() {
        ValueView::LazyList(ll) if ll.is_lazy_now() => {
            Some(if ll.in_list_context() { "List" } else { "Seq" })
        }
        ValueView::Array(_, kind) if kind.is_lazy() => Some("Array"),
        _ => None,
    }
}

/// Which of the core list types `v` is, itemized or not: a `.cache` or `.List`
/// handle on a Seq is a List. `None` for every other value.
// Cost: O(1).
fn iterable_eqv_type(v: &Value) -> Option<&'static str> {
    use crate::value::SeqView;
    match v.view() {
        ValueView::Scalar(inner) => iterable_eqv_type(inner),
        ValueView::LazyList(ll) => Some(if ll.in_list_context() { "List" } else { "Seq" }),
        ValueView::Seq(body) => Some(match body.view() {
            SeqView::List | SeqView::ItemList => "List",
            SeqView::Seq | SeqView::ItemSeq => "Seq",
        }),
        ValueView::Array(_, kind) => Some(if kind.is_real_array() {
            "Array"
        } else {
            "List"
        }),
        ValueView::Hash(..) => Some("Hash"),
        _ => None,
    }
}

/// Whether `v` is a `Real` numeric value (the operand kinds a `Complex`
/// compares against numerically).
fn is_real_value(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(_, _)
            | ValueView::FatRat(_, _)
            | ValueView::BigRat(_, _)
    )
}

impl crate::runtime::type_state::TypeState {
    /// Whether `v` is an `is Range` instance (not a native `Range` variant —
    /// callers check that separately). Used to decide whether `cmp` needs the
    /// dispatch-based structural path in [`crate::runtime::Interpreter::instance_range_cmp`] at all.
    /// `v` is descalarized first: a scalar-assigned range/instance
    /// (`my $r = 3..6`) is itemized into a `Scalar` container to survive list
    /// context, which is transparent to `cmp` the same way it is to method
    /// dispatch.
    fn is_range_mro_instance(&mut self, v: &Value) -> bool {
        let v = v.descalarize();
        matches!(v.view(), ValueView::Instance { class_name, .. }
            if self.class_mro(class_name.as_str()).iter().any(|s| *s == crate::sym!("Range")))
    }
}
