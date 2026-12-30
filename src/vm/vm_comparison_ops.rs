use super::vm_arith_ops::numeric_pair_through_cells;
use super::vm_comparison_order_ops::pair_parts;
use super::vm_small_real_order::small_real_order;
use super::vm_undefined_operands::version_operands;
use super::*;

impl Interpreter {
    /// Refuse the operands that the numeric infixes have no candidate for.
    /// `coercion` is what the operator asks of an operand: `.Numeric` (`+`, `==`)
    /// or `.Real` (`<`, `<=>`, `%`).
    ///
    /// A type object of a `Real` type (`Int`) beside another `Real` has no number:
    /// `X::Numeric::Uninitialized`, which `quietly` does not hide. Beside any other
    /// operand (`"12" + Int`, `Int == Any`) the generic candidate runs, which warns
    /// and counts it as 0, as it does with every other type object.
    // Cost: O(1); O(m) for the type object of a user class, m = its MRO.
    pub(crate) fn check_numeric_operand_pair(
        &mut self,
        left: &Value,
        right: &Value,
        coercion: &str,
    ) -> Result<(), RuntimeError> {
        let is_version = |v: &Value| matches!(v.view(), ValueView::Version { .. });
        if is_version(left) && is_version(right) {
            return Ok(());
        }
        // `Failure.Numeric` is of a value; what the left operand has against
        // being a number comes first.
        let is_failure = |v: &Value| v.package_symbol() == Some(crate::sym!("Failure"));
        if is_failure(left)
            || is_failure(right)
                && crate::runtime::utils::str_numeric_operand_failure(left).is_none()
                && crate::runtime::require_numeric_candidate(left).is_ok()
        {
            return Err(crate::runtime::undefined_numeric::wants_defined(
                "Failure", "Failure", "Numeric",
            ));
        }
        check_numberless_in_numeric_comparison(left, coercion)?;
        // The left operand fails first: `"abc" < v1.2` is about the string.
        if coercion == "Numeric"
            && crate::runtime::utils::str_numeric_operand_failure(left).is_none()
            || !super::vm_undefined_operands::fails_as_number(left)
        {
            check_numberless_in_numeric_comparison(right, coercion)?;
        }
        if !left.is_package_value() && !right.is_package_value() {
            return Ok(());
        }
        for operand in [left, right] {
            // `IO::Path` declares its `Numeric` for a path only (#9629).
            if let ValueView::Package(name) = operand.view()
                && let Some(err) =
                    crate::vm::vm_type_object_concreteness::io_path_numeric_concreteness_error(
                        name.as_str(),
                    )
            {
                return Err(err);
            }
        }
        let undefined = |v: &Value| match v.view() {
            ValueView::Package(name) if self.names_a_real_type(name) => Some(name),
            _ => None,
        };
        // A `Date` and a `DateTime` are no `Real`s: the general candidate takes
        // them, which asks the type object for its number.
        let is_number = |v: &Value| {
            is_number(v)
                && (!crate::builtins::arith::is_temporal_operand(v)
                    || crate::builtins::arith::is_duration(v)
                    || crate::builtins::arith::instance_instant_value(v).is_some())
        };
        let (of_left, of_right) = (undefined(left), undefined(right));
        let refused = match (of_left, of_right) {
            // An object of a user class that does `Real` is a number too.
            (Some(name), other)
                if other.is_some() || is_number(right) || self.is_real_role_object(right) =>
            {
                name
            }
            (None, Some(name)) if is_number(left) || self.is_real_role_object(left) => name,
            _ => return Ok(()),
        };
        Err(RuntimeError::numeric_uninitialized(refused.as_str()))
    }

    /// Whether `name` is a built-in `Real` type, a class that inherits from one,
    /// a subset of one or an enumeration with such values.
    // Cost: O(1) for a built-in type, else O(m), m = the MRO of the class or
    // the subsets below the built-in type.
    fn names_a_real_type(&self, name: Symbol) -> bool {
        use crate::runtime::undefined_numeric::is_real_type_name;
        let inherits = |mro: Option<&'static [&'static str]>| {
            mro.is_some_and(|mro| mro.iter().any(|class| is_real_type_name(class)))
        };
        is_real_type_name(name.as_str())
            || inherits(crate::builtin_types::catalog::builtin_type_mro_strs(
                name.as_str(),
            ))
            || inherits(self.enum_base_type_mro(name.as_str()))
            || {
                let base = self.types.resolve_subset_base_type(name.as_str());
                base != name.as_str() && self.names_a_real_type(Symbol::intern(&base))
            }
            || self.types.user_declared_classes.contains(name.as_str())
                && self.types.class_mro(name.as_str()).iter().any(|class| {
                    !crate::sym_in!(*class, "Real" | "Numeric") && is_real_type_name(class.as_str())
                })
    }
}

/// Whether `value` is a defined number: one of the built-in types, a moment, an
/// enum value, or an object of a class that is a number.
// Cost: O(1).
pub(crate) fn is_number(value: &Value) -> bool {
    match value.view() {
        ValueView::Whatever | ValueView::HyperWhatever => false,
        ValueView::Bool(_) | ValueView::Complex(..) => true,
        ValueView::Enum { .. } => super::vm_arith_ops::text_enum_failure(value).is_none(),
        ValueView::Mixin(inner, _) => is_number(inner),
        ValueView::Instance { class_name, .. } => {
            class_name == crate::sym!("Duration")
                || class_name == crate::sym!("Instant")
                || crate::builtins::native_base::numeric_subclass_payload(value).is_some()
        }
        _ => value.is_numeric(),
    }
}

/// A `Pair` or a `Sub`/`Block`/`Method` has no `.Numeric` (nor `.Real`) candidate, so a
/// numeric comparison with one fails the dispatch as rakudo's does (#9791 did
/// this for the arithmetic operators). Neither has a bare `Whatever` value
/// (`my $w = *; $w == 1`, #18766): a `*` written as an operand is curried at
/// parse time, so only a `Whatever` *value* gets here. A `WhateverCode` is
/// deliberately not caught: a chained comparison can reuse a compound
/// Whatever as a shared operand (see `coerce_numeric_bridge_pair_strict`).
// Cost: O(1)
fn check_numberless_in_numeric_comparison(v: &Value, method: &str) -> Result<(), RuntimeError> {
    if crate::runtime::utils::value_type_name(v) == "WhateverCode" {
        return Ok(());
    }
    if matches!(v.view(), ValueView::Version { .. }) {
        return Err(crate::runtime::mu_coercion_no_match_error(
            method, "Version",
        ));
    }
    crate::runtime::require_coercion_candidate(v, method)
}

/// Extract (real, imaginary) parts from a value, treating non-Complex as having im=0.
fn complex_parts(v: &Value) -> (f64, f64) {
    match v.view() {
        ValueView::Complex(re, im) => (re, im),
        ValueView::Mixin(inner, _) => complex_parts(inner),
        _ => (value_to_f64(v), 0.0),
    }
}

/// The operand whose own `.Numeric` came back a `Failure` (`"a".IO`, a `Cool`
/// that numifies its string): it is the operator's answer, as a non-numeric
/// `Str` operand's is.
// Cost: O(1) for operands that are not objects.
pub(super) fn failure_operand(l: &Value, r: &Value) -> Option<Value> {
    [l, r]
        .into_iter()
        .find(|v| {
            matches!(v.view(), ValueView::Instance { .. }) && Interpreter::is_failure_value(v)
        })
        .cloned()
}

pub(super) fn value_to_f64(v: &Value) -> f64 {
    runtime::to_float_value(v).unwrap_or(0.0)
}

pub(super) fn is_rationalish(v: &Value) -> bool {
    // The Rat/FatRat/BigRat kinds, from the tag (ADR-22594).
    v.is_rational_value()
}

/// Check if a value is NaN (for numeric comparison semantics).
/// In Raku, Rat(0,0) and FatRat(0,0) behave like NaN.
pub(super) fn is_nan_value(v: &Value) -> bool {
    if let Some(n) = v.as_num() {
        return n.is_nan();
    }
    // Only a rational can be NaN besides a Num: every other kind answers from
    // its tag (ADR-22594).
    if !v.is_rational_value() {
        return false;
    }
    match v.view() {
        ValueView::Num(n) => n.is_nan(),
        ValueView::Rat(0, 0) | ValueView::FatRat(0, 0) => true,
        ValueView::BigRat(n, d) => n.is_zero() && d.is_zero(),
        _ => false,
    }
}

/// Check if a value is Inf (positive infinity).
/// Includes Rat(n,0)/FatRat(n,0) where n > 0.
pub(super) fn is_pos_inf(v: &Value) -> bool {
    // A Num, and every non-rational kind, answers from the tag (ADR-22594).
    if let Some(n) = v.as_num() {
        return n.is_infinite() && n.is_sign_positive();
    }
    if !v.is_rational_value() {
        return false;
    }
    match v.view() {
        ValueView::Num(n) => n.is_infinite() && n.is_sign_positive(),
        ValueView::Rat(n, 0) | ValueView::FatRat(n, 0) => n > 0,
        ValueView::BigRat(n, d) => !n.is_zero() && d.is_zero() && n.is_positive(),
        _ => false,
    }
}

/// Check if a value is -Inf (negative infinity).
/// Includes Rat(n,0)/FatRat(n,0) where n < 0.
pub(super) fn is_neg_inf(v: &Value) -> bool {
    // As in `is_pos_inf`: from the tag unless a rational.
    if let Some(n) = v.as_num() {
        return n.is_infinite() && n.is_sign_negative();
    }
    if !v.is_rational_value() {
        return false;
    }
    match v.view() {
        ValueView::Num(n) => n.is_infinite() && n.is_sign_negative(),
        ValueView::Rat(n, 0) | ValueView::FatRat(n, 0) => n < 0,
        ValueView::BigRat(n, d) => !n.is_zero() && d.is_zero() && n.is_negative(),
        _ => false,
    }
}

pub(super) use crate::value::compare::extract_range_parts;

/// Compare two ranges using Raku cmp semantics:
/// min first, then excludes-min (False < True), then max, then excludes-max (True < False).
pub(super) fn range_cmp(left: &Value, right: &Value) -> std::cmp::Ordering {
    range_cmp_parts(
        &extract_range_parts(left).unwrap(),
        &extract_range_parts(right).unwrap(),
    )
}

/// The structural comparison [`range_cmp`] performs, factored out so a
/// caller that already has `(min, max, excludes-min, excludes-max)` from
/// somewhere other than a native `Range` variant — an `is Range` instance's
/// accessor methods, read via dispatch so a delegated/inherited one
/// participates just like a native Range's own fields (see
/// `Interpreter::instance_range_cmp`) — can reuse the same ordering rules.
pub(super) fn range_cmp_parts(
    left: &(Value, Value, bool, bool),
    right: &(Value, Value, bool, bool),
) -> std::cmp::Ordering {
    let (l_start, l_end, l_excl_start, l_excl_end) = left;
    let (r_start, r_end, r_excl_start, r_excl_end) = right;

    // Compare min values using cmp semantics
    let start_cmp = cmp_values(l_start, r_start);
    if start_cmp != std::cmp::Ordering::Equal {
        return start_cmp;
    }
    // Compare excludes-min: False < True (excluding min means higher effective start)
    let excl_start_cmp = l_excl_start.cmp(r_excl_start);
    if excl_start_cmp != std::cmp::Ordering::Equal {
        return excl_start_cmp;
    }
    // Compare max values
    let end_cmp = cmp_values(l_end, r_end);
    if end_cmp != std::cmp::Ordering::Equal {
        return end_cmp;
    }
    // Compare excludes-max: True < False (excluding max means lower effective end)
    // Note: we reverse the comparison here
    r_excl_end.cmp(l_excl_end)
}

/// Unwrap an allomorph / runtime mixin (`<5.0>` RatStr, `42 but Role`) to its
/// underlying numeric base for `==`/`!=`. Without this, comparing two mixins of
/// the same variant falls to structural `l == r`, which also compares the string
/// halves — so `<5.0> == <5>` was `False` instead of `5.0 == 5` (`True`). The
/// other comparison ops already unwrap via `cmp_values`.
fn deref_allomorph_numeric(v: Value) -> Value {
    match v.view() {
        ValueView::Mixin(inner, _) => deref_allomorph_numeric(inner.as_ref().clone()),
        _ => v,
    }
}

/// Recursively apply cmp semantics to two values (for use in list element comparison).
pub(super) fn cmp_values(left: &Value, right: &Value) -> std::cmp::Ordering {
    // A list element held in a scalar container (`($a, 1)`, `($!attr, 1)`) is
    // compared by its value, not stringified (#14170).
    if matches!(left.view(), ValueView::ContainerRef(_))
        || matches!(right.view(), ValueView::ContainerRef(_))
    {
        return cmp_values(&left.deref_container(), &right.deref_container());
    }
    // So is a Range held in a `$` variable (#23704).
    let (left, right) = (left.descalarize(), right.descalarize());
    if left.shares_elements_with(right) {
        return std::cmp::Ordering::Equal;
    }
    // Handle NaN
    if is_nan_value(left) || is_nan_value(right) {
        return left.string_value_cow().cmp(&right.string_value_cow());
    }

    if crate::value::compare::is_mixed_number_beside_text(left, right) {
        return left.string_value_cow().cmp(&right.string_value_cow());
    }

    // Unwrap Mixin
    let left = match left.view() {
        ValueView::Mixin(inner, _) => inner.as_ref(),
        _ => left,
    };
    let right = match right.view() {
        ValueView::Mixin(inner, _) => inner.as_ref(),
        _ => right,
    };

    // Inf/-Inf handling for non-numeric types
    if is_pos_inf(left) {
        return if is_pos_inf(right) {
            std::cmp::Ordering::Equal
        } else {
            std::cmp::Ordering::Greater
        };
    }
    if is_neg_inf(left) {
        return if is_neg_inf(right) {
            std::cmp::Ordering::Equal
        } else {
            std::cmp::Ordering::Less
        };
    }
    if is_pos_inf(right) {
        return std::cmp::Ordering::Less;
    }
    if is_neg_inf(right) {
        return std::cmp::Ordering::Greater;
    }

    // A value nested without an end: any order but `Equal` ends the walk, and
    // `cmp_value` raises the overflow.
    if let Some(order) = crate::value::render_guard::on_fresh_segment(
        || cmp_values(left, right),
        || std::cmp::Ordering::Less,
    ) {
        return order;
    }
    if let Some((left, right)) = crate::value::compare::as_pair_lists(left, right) {
        return cmp_values(&left, &right);
    }
    if let Some(order) = crate::value::compare::compare_as_text(left, right) {
        return order;
    }
    // Two Pairs compare their keys, then their values.
    if let (Some((a_key, a_value)), Some((b_key, b_value))) = (pair_parts(left), pair_parts(right))
    {
        return cmp_values(&a_key, &b_key).then_with(|| cmp_values(&a_value, &b_value));
    }
    crate::vm::vm_comparison_order_ops::spaceship_ordering(left, right)
}

/// Get list elements from a value (Array, Seq, List, Slip, etc.)
pub(super) fn get_list_elements(v: &Value) -> Option<&[Value]> {
    // Delegates to the value-wall accessor: the slice borrows from `v`
    // directly, which a `view()` guard cannot provide.
    v.as_list_items()
}

/// Check if a value is any range variant.
pub(super) fn is_range_value(v: &Value) -> bool {
    extract_range_parts(v).is_some()
}

/// Expand a range value into a list of its first `limit` integer values (for
/// list-based comparison).
// Cost: O(n), n = `limit` or the values of the range, if fewer.
pub(super) fn expand_range_to_list(v: &Value, limit: usize) -> Vec<Value> {
    let ints = |from: i64, to: i64| (from..to).take(limit).map(Value::int).collect();
    match v.view() {
        ValueView::Range(a, b) => (a..=b).take(limit).map(Value::int).collect(),
        ValueView::RangeExcl(a, b) => ints(a, b),
        ValueView::RangeExclStart(a, b) => (a.saturating_add(1)..=b)
            .take(limit)
            .map(Value::int)
            .collect(),
        ValueView::RangeExclBoth(a, b) => ints(a.saturating_add(1), b),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            // For GenericRange with integer endpoints, expand to list
            if let (Some(s), Some(e)) = (value_to_i64(start), value_to_i64(end)) {
                let s = if excl_start { s.saturating_add(1) } else { s };
                let e = if excl_end { e } else { e.saturating_add(1) };
                ints(s, e)
            } else {
                // For non-integer ranges, return as-is (shouldn't happen in practice for cmp)
                vec![v.clone()]
            }
        }
        _ => vec![v.clone()],
    }
}

/// Try to extract an i64 from a Value.
fn value_to_i64(v: &Value) -> Option<i64> {
    match v.view() {
        ValueView::Int(n) => Some(n),
        ValueView::Num(n) if n.fract() == 0.0 && n >= i64::MIN as f64 && n <= i64::MAX as f64 => {
            Some(n as i64)
        }
        ValueView::Rat(n, d) if d != 0 && n % d == 0 => Some(n / d),
        _ => None,
    }
}

/// The last step of `==`: whether two numbers (or numeric strings) that need
/// no further coercion are equal. An integer or a rational compares exactly,
/// anything else as a float.
// Cost: O(d), d = digits of the bigger operand.
pub(crate) fn numbers_equal(l: &Value, r: &Value) -> bool {
    // NaN is unordered: NaN == anything is always False
    if is_nan_value(l) || is_nan_value(r) {
        return false;
    }
    if let (Some(a), Some(b)) = (runtime::to_big_rat_parts(l), runtime::to_big_rat_parts(r))
        && (is_rationalish(l) || is_rationalish(r))
    {
        return runtime::big_rat_parts_equal(a, b);
    }
    // Handle Int/BigInt comparison with exact precision
    match (l.view(), r.view()) {
        (ValueView::BigInt(a), ValueView::Int(b)) | (ValueView::Int(b), ValueView::BigInt(a)) => {
            return **a == num_bigint::BigInt::from(b);
        }
        (ValueView::BigInt(a), ValueView::BigInt(b)) => return *a == *b,
        _ => {}
    }
    // Two numeric-looking Strs (`"1" == "1 "`, `"1.0" == "1"`) must
    // compare their NUMERIC value, not their literal bytes — Raku's
    // numeric-string coercion trims surrounding whitespace, so a
    // trailing/leading space made two otherwise-equal numbers
    // compare unequal under the `same_variant` raw-`l == r` shortcut
    // below. A non-numeric Str never gets this far: it made the
    // comparison a Failure in `num_eq_values`.
    let both_numeric_strs = matches!(l.view(), ValueView::Str(_))
        && matches!(r.view(), ValueView::Str(_))
        && runtime::to_float_value(l).is_some()
        && runtime::to_float_value(r).is_some();
    if !l.same_variant(r) || l.is_nil() || both_numeric_strs {
        runtime::to_float_value(l) == runtime::to_float_value(r)
    } else {
        l == r
    }
}

impl Interpreter {
    /// The full `infix:<==>` semantics, shared so that calling the operator as
    /// a routine — `&infix:<==>($a, $b)`, which is exactly what the real
    /// `Test.rakumod`'s `cmp-ok` does via `&CALLER::LEXICAL::("infix:<$op>")` —
    /// behaves identically to the `$a == $b` operator form. The routine path
    /// used to land on the pure `apply_reduction_op` fold (via a separate,
    /// incomplete numeric-coercion bridge) instead, so e.g. `&infix:<==>(Inf.Rat,
    /// Inf)` answered `False` where the operator answers `True`.
    pub(crate) fn num_eq_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        // Fast path, as in `num_lt_values`: two plain Int (or two plain Num)
        // operands need none of the junction, user-candidate, type-object,
        // numeric-bridge or BigRat machinery below, which cost ~1.7k
        // instructions per `==` on two `int` locals (#12151). `NaN == NaN` is
        // False under IEEE `==`, the same answer the generic path gives.
        if !self.plain_infix_override("infix:<==>") {
            // An operand handed over in its container (`&[==]` called with
            // what an `is raw` routine returned, as `squish(:&as, :&with)`
            // does) compares its value: a scalar container is looked through
            // for the fast path, which the generic path's numeric bridge
            // would do anyway.
            let peek = |v: &Value| v.is_container_ref().then(|| v.deref_clone());
            let (lc, rc) = (peek(&left), peek(&right));
            let (l, r) = (lc.as_ref().unwrap_or(&left), rc.as_ref().unwrap_or(&right));
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => return Ok(Value::truth(a == b)),
                (ValueView::Num(a), ValueView::Num(b)) => return Ok(Value::truth(a == b)),
                (ValueView::Num(a), ValueView::Int(b)) => return Ok(Value::truth(a == b as f64)),
                (ValueView::Int(a), ValueView::Num(b)) => return Ok(Value::truth(a as f64 == b)),
                _ => {}
            }
            if let Some(order) = small_real_order(l, r) {
                return Ok(Value::truth(order == Some(std::cmp::Ordering::Equal)));
            }
            if let Some(order) = self.core_moment_order(l, r) {
                return Ok(Value::truth(order == Some(std::cmp::Ordering::Equal)));
            }
            // `($a cmp $b) == Less`; an operator that takes the enum's keys
            // is not one `plain_infix_override` counts.
            if crate::vm::vm_spec_order::has_enum(l, r)
                && self.dispatch.user_declared_infix_ops.is_empty()
                && let Some(same) = crate::vm::vm_spec_order::enum_num_cmp(
                    crate::vm::vm_method_kernel_value::NumCmp::Eq,
                    l,
                    r,
                )
            {
                return Ok(Value::truth(same));
            }
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) reads through and takes the fast paths above.
        if left.is_container_ref() || right.is_container_ref() {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                return self.num_eq_values(l, r);
            }
        }
        self.eval_counting_with_junctions(left, right, |vm, l, r| {
            // Numeric comparison has a user-defined candidate set too. An
            // imported `multi infix:<==>` for an object type must get first
            // refusal before the core candidate tries `Numeric` (which is
            // precisely what Version::Semverish relies on).
            if let Some(value) = vm.try_user_infix("infix:<==>", &l, &r)? {
                return Ok(value);
            }
            vm.read_hyper_seq(&l, crate::value::HyperRead::Cache)?;
            vm.read_hyper_seq(&r, crate::value::HyperRead::Cache)?;
            let (l, r) = version_operands(l, r);
            vm.refuse_outside_any("==", &l, &r)?;
            vm.check_numeric_operand_pair(&l, &r, "Numeric")?;
            if let Some(failure) = vm.left_first_pair_failure(&l, &r, "Numeric")? {
                return Ok(failure);
            }
            // Numeric equality on two positional values compares their
            // numeric size, not their individual elements. Handle this before
            // the numeric bridge turns each positional value into its `.Int`
            // size, and normalize the cross-variant collection case as well.
            let is_numeric_collection = |value: &Value| match value.view() {
                ValueView::Array(_, kind) => !kind.is_itemized(),
                ValueView::Seq(..)
                | ValueView::Slip(..)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. } => true,
                _ => false,
            };
            vm.reify_map_grep_seq(&l)?;
            vm.reify_map_grep_seq(&r)?;
            // Cost: O(1) on an Array/List/Seq operand (its length is read in place);
            // O(e) on a Range, e = elements (expanded to count them).
            if is_numeric_collection(&l) && is_numeric_collection(&r) {
                return Ok(Value::truth(
                    crate::runtime::utils::list_items_len(&l)
                        == crate::runtime::utils::list_items_len(&r),
                ));
            }
            // A Range against a non-collection number: `Range.Numeric` is its
            // element count (the both-collections case was handled above).
            let l = range_numeric_len(&l).unwrap_or(l);
            let r = range_numeric_len(&r).unwrap_or(r);
            // `Map.Numeric` / `Setty.Numeric` are `.elems`, so two such
            // values are equal when they hold the same number of entries.
            // Cost: O(1), the entry count is read in place.
            if let (Some(a), Some(b)) = (unordered_elems_len(&l), unordered_elems_len(&r)) {
                return Ok(Value::truth(a == b));
            }
            // `Baggy.Numeric` / `Mix.Numeric` are the total weight.
            let l = baggy_total(l);
            let r = baggy_total(r);
            let l = vm.warn_uninitialized_numeric_operand(l, 0)?;
            let r = vm.warn_uninitialized_numeric_operand(r, 1)?;
            let (l, r) = vm.coerce_numeric_bridge_pair(l, r)?;
            if let Some(failure) = failure_operand(&l, &r) {
                return Ok(failure);
            }
            // rakudo's last-resort candidate is `multi infix:<==>(Any \a, Any
            // \b) { a.Numeric == b.Numeric }`, so two objects the bridge left
            // alone still compare by their `.Numeric`. The bridge only numifies
            // an object that does `Real`/`Numeric` or has a USER `Numeric`
            // method, which misses a native type that is neither -- `DateTime`
            // is neither in rakudo either, yet `$a == $b` compares fine there.
            // Structural equality answered False for two DateTimes naming the
            // same instant in different timezones (roast
            // S32-temporal/DateTime.t's leap-second subtest).
            //
            // Deliberately scoped to `==`/`!=` rather than the shared numeric
            // bridge: `-` and `<=>` have their own temporal candidates
            // (`DateTime - DateTime` is a `Duration`), and numifying there
            // destroys them.
            let (l, r) = match (l.view(), r.view()) {
                (ValueView::Instance { .. }, ValueView::Instance { .. }) => {
                    match (
                        vm.try_compiled_method_or_interpret(l.clone(), "Numeric", vec![]),
                        vm.try_compiled_method_or_interpret(r.clone(), "Numeric", vec![]),
                    ) {
                        // Only when BOTH numify to something that is no longer
                        // an object; otherwise keep the originals so an object
                        // with no `.Numeric` still reaches the structural path.
                        // `DateTime.Numeric` is an `Instant`, which does `Real`
                        // (so `Date.Numeric` is a day count): the bridge
                        // numifies that second object once more, as the
                        // `Real` candidate of `==` does in rakudo.
                        (Ok(ln), Ok(rn)) => {
                            let (ln, rn) = vm.coerce_numeric_bridge_pair(ln, rn)?;
                            if !matches!(ln.view(), ValueView::Instance { .. })
                                && !matches!(rn.view(), ValueView::Instance { .. })
                            {
                                (ln, rn)
                            } else {
                                (l, r)
                            }
                        }
                        _ => (l, r),
                    }
                }
                _ => (l, r),
            };
            let (l, r) = crate::vm::vm_comparison_order_ops::moments_as_numbers(l, r);
            let (l, r) = (deref_allomorph_numeric(l), deref_allomorph_numeric(r));
            // A digit string compares at its exact value, not as an f64.
            let l = numeric_comparison_operand(&l)?.unwrap_or(l);
            let r = numeric_comparison_operand(&r)?.unwrap_or(r);
            Ok(Value::truth(numbers_equal(&l, &r)))
        })
    }

    pub(super) fn exec_num_eq_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.num_eq_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `!=` is a negation meta-operator shortcut for `!==`: it evaluates `==`
    /// (autothreading through junctions via [`Self::num_eq_values`]) and then
    /// negates the boolean-collapsed result, always returning `Bool`. Sharing
    /// [`Self::num_eq_values`] is the same "one oracle" reasoning as that
    /// method's own doc comment — the routine form `&infix:<!=>($a, $b)` must
    /// answer identically to `$a != $b`.
    pub(crate) fn num_ne_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(value) = self.try_user_infix("infix:<!=>", &left, &right)? {
            return Ok(value);
        }
        self.num_ne_core_values(left, right)
    }

    /// `≠`, which a declared `infix:<!=>` does not replace.
    // Cost: as `num_eq_values`.
    pub(crate) fn num_ne_core_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let eq_result = self.num_eq_values(left, right)?;
        Ok(Value::truth(!eq_result.truthy()))
    }

    pub(super) fn exec_num_ne_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.num_ne_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// Native-int-aware `!=` for cross-signed native integer comparisons.
    /// Replicates Rakudo/MoarVM behaviour: when comparing a native unsigned
    /// variable with a native signed variable and the signed operand holds a
    /// negative value, the result is `False` (the values are considered
    /// incomparable rather than unequal).
    pub(super) fn exec_num_ne_native_op(&mut self, flags: u8) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let left_unsigned = flags & 1 != 0;
        let right_unsigned = flags & 2 != 0;
        // Cross-signed check: if the signed operand is negative, return False.
        if left_unsigned != right_unsigned {
            let signed_val = if left_unsigned { &right } else { &left };
            let is_negative = match signed_val.view() {
                ValueView::Int(n) => n < 0,
                ValueView::BigInt(n) => n.sign() == num_bigint::Sign::Minus,
                _ => false,
            };
            if is_negative {
                self.stack.push(Value::FALSE);
                return Ok(());
            }
        }
        // Fall through to the shared negated-equality path. In particular,
        // `!=` is `not ==`, so a junction must be collapsed after equality
        // autothreading rather than negated element by element.
        let result = self.num_ne_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// Shared body for `<`, used by both the stack-based `exec_num_lt_op`
    /// opcode and the routine form (`&infix:<<>($a, $b)`), so the two call
    /// shapes cannot drift — see the doc comment on [`Self::num_eq_values`]
    /// for why that matters.
    pub(crate) fn num_lt_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let has_override = self.plain_infix_override("infix:<<>");
        // Fast path: Int/Int or Num/Num, skipping the generic BigRat-capable
        // `compare` path (its conversions + allocation are wasted on the
        // overwhelmingly common case of two native-shaped operands).
        if !has_override
            && let ValueView::Int(a) = left.view()
            && let ValueView::Int(b) = right.view()
        {
            return Ok(Value::truth(a < b));
        }
        if !has_override
            && let ValueView::Num(a) = left.view()
            && let ValueView::Num(b) = right.view()
        {
            return Ok(Value::truth(a < b));
        }
        // A Num, Rat or Int pair the numeric bridge would only convert.
        if !has_override && let Some(order) = small_real_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_lt())));
        }
        if !has_override && let Some(order) = self.core_moment_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_lt())));
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) reads through and takes the fast paths above.
        if left.is_container_ref() || right.is_container_ref() {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                return self.num_lt_values(l, r);
            }
        }
        self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(value) = vm.try_user_infix("infix:<<>", &l, &r)? {
                return Ok(value);
            }
            let (l, r) = version_operands(l, r);
            vm.refuse_outside_any("<", &l, &r)?;
            vm.check_numeric_operand_pair(&l, &r, "Real")?;
            if let Some(failure) = vm.left_first_pair_failure(&l, &r, "Real")? {
                return Ok(failure);
            }
            let l = vm.warn_uninitialized_numeric_operand(l, 0)?;
            let r = vm.warn_uninitialized_numeric_operand(r, 1)?;
            let (l, r) = vm.coerce_ordering_real_methods_pair(l, r)?;
            if let Some(failure) = failure_operand(&l, &r) {
                return Ok(failure);
            }
            Interpreter::compare(l, r, |o| o < 0)
        })
    }

    /// Shared body for `<=` — see [`Self::num_lt_values`].
    pub(crate) fn num_le_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let has_override = self.plain_infix_override("infix:<<=>");
        if !has_override
            && let ValueView::Int(a) = left.view()
            && let ValueView::Int(b) = right.view()
        {
            return Ok(Value::truth(a <= b));
        }
        if !has_override
            && let ValueView::Num(a) = left.view()
            && let ValueView::Num(b) = right.view()
        {
            return Ok(Value::truth(a <= b));
        }
        // A Num, Rat or Int pair the numeric bridge would only convert.
        if !has_override && let Some(order) = small_real_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_le())));
        }
        if !has_override && let Some(order) = self.core_moment_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_le())));
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) reads through and takes the fast paths above.
        if left.is_container_ref() || right.is_container_ref() {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                return self.num_le_values(l, r);
            }
        }
        self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(value) = vm.try_user_infix("infix:<<=>", &l, &r)? {
                return Ok(value);
            }
            vm.num_le_leaf(l, r)
        })
    }

    /// `<=` of two values that are no Junction, as the core operator answers it.
    // Cost: O(1) besides the operands' own numeric coercions.
    fn num_le_leaf(&mut self, l: Value, r: Value) -> Result<Value, RuntimeError> {
        let (l, r) = version_operands(l, r);
        self.refuse_outside_any("<=", &l, &r)?;
        self.check_numeric_operand_pair(&l, &r, "Real")?;
        if let Some(failure) = self.left_first_pair_failure(&l, &r, "Real")? {
            return Ok(failure);
        }
        let l = self.warn_uninitialized_numeric_operand(l, 0)?;
        let r = self.warn_uninitialized_numeric_operand(r, 1)?;
        let (l, r) = self.coerce_ordering_real_methods_pair(l, r)?;
        if let Some(failure) = failure_operand(&l, &r) {
            return Ok(failure);
        }
        Interpreter::compare(l, r, |o| o <= 0)
    }

    /// `≤`, which a declared `infix:<<=>` does not replace.
    // Cost: O(l), l = eigenstates of the operands' Junctions.
    pub(crate) fn num_le_core_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.eval_counting_with_junctions(left, right, Self::num_le_leaf)
    }

    /// Shared body for `>` — see [`Self::num_lt_values`].
    pub(crate) fn num_gt_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let has_override = self.plain_infix_override("infix:<>>");
        if !has_override
            && let ValueView::Int(a) = left.view()
            && let ValueView::Int(b) = right.view()
        {
            return Ok(Value::truth(a > b));
        }
        if !has_override
            && let ValueView::Num(a) = left.view()
            && let ValueView::Num(b) = right.view()
        {
            return Ok(Value::truth(a > b));
        }
        // A Num, Rat or Int pair the numeric bridge would only convert.
        if !has_override && let Some(order) = small_real_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_gt())));
        }
        if !has_override && let Some(order) = self.core_moment_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_gt())));
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) reads through and takes the fast paths above.
        if left.is_container_ref() || right.is_container_ref() {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                return self.num_gt_values(l, r);
            }
        }
        self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(value) = vm.try_user_infix("infix:<>>", &l, &r)? {
                return Ok(value);
            }
            let (l, r) = version_operands(l, r);
            vm.refuse_outside_any(">", &l, &r)?;
            vm.check_numeric_operand_pair(&l, &r, "Real")?;
            if let Some(failure) = vm.left_first_pair_failure(&l, &r, "Real")? {
                return Ok(failure);
            }
            let l = vm.warn_uninitialized_numeric_operand(l, 0)?;
            let r = vm.warn_uninitialized_numeric_operand(r, 1)?;
            let (l, r) = vm.coerce_ordering_real_methods_pair(l, r)?;
            if let Some(failure) = failure_operand(&l, &r) {
                return Ok(failure);
            }
            Interpreter::compare(l, r, |o| o > 0)
        })
    }

    /// Shared body for `>=` — see [`Self::num_lt_values`].
    pub(crate) fn num_ge_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let has_override = self.plain_infix_override("infix:<>=>");
        if !has_override
            && let ValueView::Int(a) = left.view()
            && let ValueView::Int(b) = right.view()
        {
            return Ok(Value::truth(a >= b));
        }
        if !has_override
            && let ValueView::Num(a) = left.view()
            && let ValueView::Num(b) = right.view()
        {
            return Ok(Value::truth(a >= b));
        }
        // A Num, Rat or Int pair the numeric bridge would only convert.
        if !has_override && let Some(order) = small_real_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_ge())));
        }
        if !has_override && let Some(order) = self.core_moment_order(&left, &right) {
            return Ok(Value::truth(order.is_some_and(|o| o.is_ge())));
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) reads through and takes the fast paths above.
        if left.is_container_ref() || right.is_container_ref() {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                return self.num_ge_values(l, r);
            }
        }
        self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(value) = vm.try_user_infix("infix:<>=>", &l, &r)? {
                return Ok(value);
            }
            vm.num_ge_leaf(l, r)
        })
    }

    /// `>=` of two values that are no Junction, as the core operator answers it.
    // Cost: O(1) besides the operands' own numeric coercions.
    fn num_ge_leaf(&mut self, l: Value, r: Value) -> Result<Value, RuntimeError> {
        let (l, r) = version_operands(l, r);
        self.refuse_outside_any(">=", &l, &r)?;
        self.check_numeric_operand_pair(&l, &r, "Real")?;
        if let Some(failure) = self.left_first_pair_failure(&l, &r, "Real")? {
            return Ok(failure);
        }
        let l = self.warn_uninitialized_numeric_operand(l, 0)?;
        let r = self.warn_uninitialized_numeric_operand(r, 1)?;
        let (l, r) = self.coerce_ordering_real_methods_pair(l, r)?;
        if let Some(failure) = failure_operand(&l, &r) {
            return Ok(failure);
        }
        Interpreter::compare(l, r, |o| o >= 0)
    }

    /// `≥`, which a declared `infix:<>=>` does not replace.
    // Cost: O(l), l = eigenstates of the operands' Junctions.
    pub(crate) fn num_ge_core_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.eval_counting_with_junctions(left, right, Self::num_ge_leaf)
    }

    pub(super) fn exec_num_lt_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.num_lt_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_num_le_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.num_le_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_num_gt_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.num_gt_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_num_ge_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.num_ge_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_approx_eq_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<=~=>", Self::exec_approx_eq_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.approx_eq_values(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `=~=` on two values (shared by the ApproxEq opcode and the hyper/meta
    /// paths, e.g. `»=~=«`). Honors `$*TOLERANCE`.
    pub(crate) fn approx_eq_values(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.refuse_outside_any("=~=", &left, &right)?;
        crate::runtime::require_numeric_candidate(&left)?;
        crate::runtime::require_numeric_candidate(&right)?;
        for operand in [&left, &right] {
            refuse_tolerance_operand(operand)?;
            if let Some(failure) = crate::runtime::utils::str_numeric_operand_failure(operand) {
                crate::vm::vm_var_ops::throw_if_failure(&failure)?;
            }
        }
        let left = self.warn_of_cool_operand(left)?;
        let right = self.warn_of_cool_operand(right)?;
        let (left, right) = self.coerce_numeric_bridge_pair(left, right)?;
        let tolerance = loan_env!(self, current_tolerance());
        // Extract Complex components, treating Real as Complex with im=0
        let (lr, li) = complex_parts(&left);
        let (rr, ri) = complex_parts(&right);
        let approx_f64 = |a: f64, b: f64| crate::runtime::approx_eq_f64(a, b, tolerance);
        // For two pure reals the imaginary parts are both exactly 0 and must not be
        // subjected to the tolerance test (`$*TOLERANCE = 0` would otherwise make
        // `0 < 0` false and wrongly reject every real comparison); only compare the
        // imaginary parts when at least one operand is genuinely Complex.
        //
        // Two numbers with the same real part are also approximately equal when
        // both imaginary parts are negligible next to it, which is when `<=>`
        // orders complex numbers as `Same`: `41 =~= 41+1e-14i`.
        let zero = |re: f64, im: f64| re == 0.0 && im == 0.0;
        let scale = if zero(lr, li) || zero(rr, ri) {
            1.0
        } else {
            (lr.abs() + rr.abs()) / 2.0
        };
        let negligible = |im: f64| im.abs() <= tolerance * scale;
        let result = (approx_f64(lr, rr) && ((li == 0.0 && ri == 0.0) || approx_f64(li, ri)))
            || ((li != 0.0 || ri != 0.0) && lr == rr && negligible(li) && negligible(ri));
        Ok(Value::truth(result))
    }

    /// The type object `Cool` beside `=~=` counts as 0, with the warning.
    // Cost: O(1).
    fn warn_of_cool_operand(&mut self, operand: Value) -> Result<Value, RuntimeError> {
        match operand.view() {
            ValueView::Package(name) if name == crate::sym!("Cool") => {
                self.numify_undefined_operand(operand, "Numeric", None)
            }
            _ => Ok(operand),
        }
    }
}

/// `Err` for an operand of `=~=` that has no `.abs` or `.Num`: a type object,
/// a set, a buffer or a `Date`.
// Cost: O(1).
fn refuse_tolerance_operand(operand: &Value) -> Result<(), RuntimeError> {
    let missing = |method: &str| {
        crate::runtime::methods_signature_errors::make_method_not_found_error(
            method,
            &crate::value::types::what_type_name(operand),
            false,
        )
    };
    match operand.view() {
        ValueView::Package(name) => {
            let name = name.resolve();
            Err(match name.as_ref() {
                "Int" | "Num" | "Rat" | "FatRat" | "Complex" | "Bool" | "Str" => {
                    crate::runtime::undefined_numeric::wants_defined(&name, &name, "Num")
                }
                "Any" => missing("Num"),
                _ => return Ok(()),
            })
        }
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => Err(missing("abs")),
        ValueView::Instance { .. }
            if Interpreter::is_buf_value(operand)
                || super::vm_comparison_order_ops::is_date_value(operand) =>
        {
            Err(missing("abs"))
        }
        _ => Ok(()),
    }
}

/// A Str operand of a numeric comparison numifies exactly as `.Numeric`
/// does: `"0.1234567890123456789012345"` is the exact Rat, not an f64, so
/// `0.1234567890123456789012345 == "0.1234567890123456789012345"` holds
/// (Math::Root compares a 20 000-digit FatRat with a digit string). An
/// empty or blank string is 0. A Range is its number of elements, a Set, Bag
/// or Mix its total. `None` for any other operand.
///
// Cost: O(c), c = chars of the string; O(e), e = entries of a Bag or Mix.
pub(super) fn numeric_comparison_operand(v: &Value) -> Result<Option<Value>, RuntimeError> {
    if let Some(len) = range_numeric_len(v) {
        return Ok(Some(len));
    }
    if v.is_quanthash() {
        return Ok(Some(runtime::coerce_to_numeric(v.clone())));
    }
    let ValueView::Str(s) = v.view() else {
        return Ok(None);
    };
    let t = s.trim();
    if t.is_empty() {
        return Ok(Some(Value::int(0)));
    }
    crate::runtime::str_numeric::parse_raku_str_to_numeric(t)
        .map(Some)
        .ok_or_else(|| crate::builtins::methods_0arg::str_numeric_error(t))
}

pub(super) fn numeric_spaceship_ordering(
    left: &Value,
    right: &Value,
) -> Result<std::cmp::Ordering, RuntimeError> {
    let l = numeric_comparison_operand(left)?;
    let r = numeric_comparison_operand(right)?;
    Ok(crate::vm::vm_comparison_order_ops::spaceship_ordering(
        l.as_ref().unwrap_or(left),
        r.as_ref().unwrap_or(right),
    ))
}

/// A `Bag`/`Mix` replaced by its total weight (its `.Numeric`); any other
/// value is returned unchanged.
// Cost: O(e), e = entries of a Bag/Mix (one pass summing the weights); O(1) otherwise.
fn baggy_total(value: Value) -> Value {
    if matches!(value.view(), ValueView::Bag(..) | ValueView::Mix(..))
        && let Some(Ok(total)) = crate::builtins::method_table::quanthash::total(&value, &[])
    {
        return total;
    }
    value
}

/// Entry count of a `Hash` or `Set`, the operands whose `.Numeric` is `.elems`.
/// `None` for anything else (`Bag`/`Mix` numify to their total weight, see
/// [`baggy_total`]).
// Cost: O(1).
fn unordered_elems_len(value: &Value) -> Option<usize> {
    match value.view() {
        ValueView::Hash(data) => Some(data.map.len()),
        ValueView::Set(data, _) => Some(data.len()),
        _ => None,
    }
}

/// `Range.Numeric` is `.elems`: a Range meeting a number in a numeric
/// comparison (`5 == 3..7`, `5 <=> 3..7`) compares by its element count, and
/// so does a `Capture` by its positional one. `None` for any other value.
// Cost: O(1) for numeric endpoints, O(e) for a string range, e = elements.
fn range_numeric_len(v: &Value) -> Option<Value> {
    if let ValueView::Capture { positional, .. } = v.view() {
        return Some(Value::int(positional.len() as i64));
    }
    matches!(
        v.view(),
        ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
    )
    .then(|| Interpreter::range_as_number(v))
}
