use crate::value::numeric_coerce::to_float_value;
use crate::value::rat_parts::{compare_rat_parts, to_rat_parts};
use crate::value::to_list::value_to_list;
use crate::value::{ArrayKind, Value, ValueView};
use num_traits::{Signed, ToPrimitive};

pub fn to_complex_parts(val: &Value) -> Option<(f64, f64)> {
    match val.view() {
        ValueView::Complex(r, i) => Some((r, i)),
        _ => to_float_value(val).map(|v| (v, 0.0)),
    }
}

/// `a cmp b` where one side is a `Complex` and the other one a number too: by
/// the real parts, then the imaginary ones, each as `float_order` does. `None`
/// for every other pair: beside a string rakudo compares the texts.
// Cost: O(1); a big rational beside a Complex is divided once.
pub fn complex_order(a: &Value, b: &Value) -> Option<std::cmp::Ordering> {
    let parts = |v: &Value| match v.view() {
        ValueView::Complex(re, im) => Some((re, im)),
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..) => to_float_value(v).map(|re| (re, 0.0)),
        _ => None,
    };
    let is_complex = |v: &Value| matches!(v.view(), ValueView::Complex(..));
    if !is_complex(a) && !is_complex(b) {
        return None;
    }
    let ((ar, ai), (br, bi)) = (parts(a)?, parts(b)?);
    Some(float_order(ar, br).then_with(|| float_order(ai, bi)))
}

/// Whether a default-order sort over `items` must leave the pure
/// [`compare_values`] fast path: an object element may define its own
/// `Str`/`Stringy`, an element is a `Proxy` whose `FETCH` must run before
/// comparison, an undefined element compares with a warning (see
/// `sort_items_generic`), or an element is a List whose elements still have
/// to be pulled. Pure layers decline and let the
/// interpreter decide.
// Cost: O(e), e = elements, those of nested lists included (one tag probe
// each).
pub fn sort_needs_dispatched_cmp<'a>(items: impl IntoIterator<Item = &'a Value>) -> bool {
    items.into_iter().any(|v| {
        if v.as_int().is_some() || v.is_str_value() {
            return false;
        }
        let value = v.deref_container();
        value.is_proxy_value()
            || value.is_package_value()
            || value.is_nil()
            || may_hold_object(&value)
            || value.holds_unread_list()
    })
}

/// Whether `value` is an object, or a pair or a reified list that holds one.
/// A list nested deeper than the bound is taken to hold one.
// Cost: O(n), n = nested values up to the first object (one tag probe each).
pub fn may_hold_object(value: &Value) -> bool {
    fn within(value: &Value, depth: u8) -> bool {
        if depth == 0 {
            return true;
        }
        let holds = |value: &Value| within(value, depth - 1);
        match value.view() {
            ValueView::Instance { .. } => true,
            ValueView::Scalar(held) => holds(held),
            ValueView::ContainerRef(..) => holds(&value.deref_container()),
            ValueView::Pair(_, held) => holds(held),
            ValueView::ValuePair(key, held) => holds(key) || holds(held),
            _ => value
                .as_list_items()
                .is_some_and(|items| items.iter().any(holds)),
        }
    }
    within(value, 32)
}

/// The order `cmp` gives two floats: `NaN` comes after every other number,
/// `Inf` included, and equals itself. (The IEEE comparison leaves it unordered;
/// taking that for "equal" is no order a sort can use, #23280.)
// Cost: O(1).
pub fn float_order(a: f64, b: f64) -> std::cmp::Ordering {
    a.partial_cmp(&b)
        .unwrap_or_else(|| a.is_nan().cmp(&b.is_nan()))
}

/// `n` as a float, an infinity when it is out of range.
// Cost: O(w), w = words of `n`.
fn bigint_to_f64(n: &num_bigint::BigInt) -> f64 {
    n.to_f64().unwrap_or(if n.is_positive() {
        f64::INFINITY
    } else {
        f64::NEG_INFINITY
    })
}

/// `n/d` as a float, `NaN` for a zero denominator.
// Cost: O(1).
fn rat_parts_to_f64(n: i64, d: i64) -> f64 {
    if d != 0 {
        crate::value::rat_to_f64(n, d)
    } else {
        f64::NAN
    }
}

/// The order of two numbers of which one has something mixed in (an allomorph,
/// `5e0 but True`) and one is a float, or `None` for any other pair. The
/// rational path orders the others.
// Cost: O(c), c = chars compared to break a tie.
fn compare_num_mixin(a: &Value, b: &Value) -> Option<i32> {
    // The number, whether anything is mixed in, whether it is an allomorph.
    fn number(v: &Value) -> Option<(Value, bool, bool)> {
        match v.view() {
            ValueView::Mixin(inner, mixins) => inner.is_numeric().then(|| {
                let allomorph = crate::value::types::allomorph_type_name(inner, mixins).is_some();
                ((**inner).clone(), true, allomorph)
            }),
            _ => v.is_numeric().then(|| (v.clone(), false, false)),
        }
    }
    let ((an, a_mixed, a_allomorph), (bn, b_mixed, b_allomorph)) = (number(a)?, number(b)?);
    let float = |v: &Value| matches!(v.view(), ValueView::Num(_));
    if !(a_mixed || b_mixed) || !(float(&an) || float(&bn)) {
        return None;
    }
    let cmp = compare_values(&an, &bn);
    Some(if cmp == 0 && a_allomorph && b_allomorph {
        a.string_value_cow().cmp(&b.string_value_cow()) as i32
    } else {
        cmp
    })
}

/// The order of two values of which one is an `Instant`, a `Duration` or a
/// `DateTime` and the other one too or a number; `None` for any other pair.
// Cost: O(1) for native seconds; O(d) for big rationals, d = digits.
fn compare_temporal(a: &Value, b: &Value) -> Option<i32> {
    fn seconds(v: &Value) -> Option<Value> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = v.view()
        else {
            return None;
        };
        if class_name == crate::sym!("DateTime") {
            let parts = super::temporal_core::datetime_attrs(&attributes.as_map());
            let nanos = super::temporal_second::datetime_to_tai_nanos(&parts);
            return Some(super::temporal_second::seconds_of_nanos(nanos));
        }
        if class_name == crate::sym!("Instant") || class_name == crate::sym!("Duration") {
            return attributes.as_map().get("value").cloned();
        }
        None
    }
    // An instance is the only value that can be one of them: two tag probes.
    if a.as_instance().is_none() && b.as_instance().is_none() {
        return None;
    }
    match (seconds(a), seconds(b)) {
        (Some(a), Some(b)) => Some(compare_values(&a, &b)),
        (Some(a), None) if b.is_numeric() => Some(compare_values(&a, b)),
        (None, Some(b)) if a.is_numeric() => Some(compare_values(a, &b)),
        _ => None,
    }
}

/// Extract range components (start, end, excl_start, excl_end) from a range value.
// Cost: O(1).
pub fn extract_range_parts(v: &Value) -> Option<(Value, Value, bool, bool)> {
    if !v.is_range() {
        return None;
    }
    match v.view() {
        ValueView::Range(a, b) => Some((Value::int(a), Value::int(b), false, false)),
        ValueView::RangeExcl(a, b) => Some((Value::int(a), Value::int(b), false, true)),
        ValueView::RangeExclStart(a, b) => Some((Value::int(a), Value::int(b), true, false)),
        ValueView::RangeExclBoth(a, b) => Some((Value::int(a), Value::int(b), true, true)),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => Some((
            start.as_ref().clone(),
            end.as_ref().clone(),
            excl_start,
            excl_end,
        )),
        _ => None,
    }
}

/// The order of a Range and a Range or a number: by the first element, then by
/// the last one, a number being a range of itself, as `cmp` does. `None` for
/// any other pair.
// Cost: O(1) comparisons of ends.
fn compare_range(a: &Value, b: &Value) -> Option<i32> {
    if !a.is_range() && !b.is_range() {
        return None;
    }
    let ends = |v: &Value| match extract_range_parts(v) {
        None if v.is_numeric() => Some((v.clone(), v.clone(), false, false)),
        None => match v.view() {
            ValueView::Enum { value, .. } => {
                let number = value.to_value();
                Some((number.clone(), number, false, false))
            }
            _ => None,
        },
        ends => ends,
    };
    let (a_min, a_max, a_after, a_before) = ends(a)?;
    let (b_min, b_max, b_after, b_before) = ends(b)?;
    let order = |order: i32| (order != 0).then_some(order);
    order(compare_values(&a_min, &b_min))
        .or_else(|| order(a_after.cmp(&b_after) as i32))
        .or_else(|| order(compare_values(&a_max, &b_max)))
        .or(Some(b_before.cmp(&a_before) as i32))
}

/// The order of two values that `cmp` has no candidate of their types for, so
/// that rakudo compares their strings: a `Bool` or an enum value beside what is
/// no number (`True cmp "12"`), a list beside what is none (`5 cmp (3, 1)`), and
/// an `IO::Path`. `None` for every other pair, an infinity and an undefined
/// value included.
// Cost: O(1) to decline; else O(n), n = chars of the two strings.
pub fn compare_as_text(a: &Value, b: &Value) -> Option<std::cmp::Ordering> {
    let plain = |v: &Value| v.as_int().is_some() || v.as_num().is_some() || v.is_str_value();
    if plain(a) && plain(b) {
        return None;
    }
    fn is_number(v: &Value) -> bool {
        match v.view() {
            ValueView::Bool(_) | ValueView::Complex(..) => true,
            ValueView::Enum { value, .. } => value.to_value().is_numeric(),
            ValueView::Mixin(inner, _) => is_number(inner),
            _ => v.is_numeric(),
        }
    }
    fn is_named_number(v: &Value) -> bool {
        match v.view() {
            ValueView::Bool(_) | ValueView::Enum { .. } => true,
            ValueView::Mixin(inner, _) => is_named_number(inner),
            _ => false,
        }
    }
    let path = |v: &Value| match v.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("IO::Path") => attributes.as_map().get("path").cloned(),
        _ => None,
    };
    // What the caller orders by other means, or with an object's own methods.
    let undecided = |v: &Value| {
        v.is_package_value()
            || v.is_nil()
            || v.is_range()
            || matches!(
                v.view(),
                ValueView::LazyList(_) | ValueView::ContainerRef(_)
            )
            || matches!(v.view(), ValueView::Num(n) if n.is_infinite())
    };
    if undecided(a) || undecided(b) || is_pairs_beside(a, b) || is_pairs_beside(b, a) {
        return None;
    }
    let (a_path, b_path) = (path(a), path(b));
    let is_object = |v: &Value, path: &Option<Value>| v.as_instance().is_some() && path.is_none();
    if is_object(a, &a_path) || is_object(b, &b_path) {
        return None;
    }
    let by_name = |v: &Value, other: &Value| is_named_number(v) && !is_number(other);
    let as_text = is_mixed_number_beside_text(a, b)
        || a_path.is_some()
        || b_path.is_some()
        || by_name(a, b)
        || by_name(b, a)
        || a.as_list_items().is_some() != b.as_list_items().is_some();
    as_text.then(|| {
        let (a, b) = (a_path.as_ref().unwrap_or(a), b_path.as_ref().unwrap_or(b));
        a.string_value_cow().cmp(&b.string_value_cow())
    })
}

/// Whether one of the two is a string and the other a finite number with
/// something mixed in, which is compared as its own text: a role may have
/// changed that (`10 but "x"`).
// Cost: O(1).
pub fn is_mixed_number_beside_text(a: &Value, b: &Value) -> bool {
    let mixed = |v: &Value| match v.view() {
        ValueView::Mixin(inner, _) => {
            inner.is_numeric() && !matches!(inner.view(), ValueView::Num(n) if n.is_infinite())
        }
        _ => false,
    };
    (a.is_str_value() && mixed(b)) || (b.is_str_value() && mixed(a))
}

/// `a` and `b` as lists of pairs when `cmp` compares them pair by pair: two
/// hashes or two Sets, Bags or Mixes, or one of those beside a list. Beside
/// anything else they are their strings.
///
/// Two of them are listed in the order of their keys: equal ones may keep
/// their entries in different orders and are still the `Same`.
// Cost: O(1) when neither has pairs, else O(e log e), e = entries.
pub fn as_pair_lists(a: &Value, b: &Value) -> Option<(Value, Value)> {
    fn has_pairs(v: &Value) -> bool {
        v.is_hash_view_value() || v.is_quanthash()
    }
    // An itemized hash (`$({a => 1})`) would be listed as one item.
    fn pairs_of(v: &Value) -> Vec<Value> {
        match v.is_hash_view_value() && v.hash_is_itemized() {
            true => value_to_list(&v.clone().with_hash_itemized(false)),
            false => value_to_list(v),
        }
    }
    fn by_key(v: &Value) -> Value {
        let mut pairs = pairs_of(v);
        pairs.sort_by(|a, b| compare_values(a, b).cmp(&0));
        Value::array(pairs)
    }
    match (has_pairs(a), has_pairs(b)) {
        (true, true) => Some((by_key(a), by_key(b))),
        (true, false) if b.as_list_items().is_some() => {
            Some((Value::array(pairs_of(a)), b.clone()))
        }
        (false, true) if a.as_list_items().is_some() => {
            Some((a.clone(), Value::array(pairs_of(b))))
        }
        _ => None,
    }
}

/// Whether `v` is a Hash, Set, Bag or Mix beside a list, with which it is
/// compared as the list of its pairs.
// Cost: O(1).
fn is_pairs_beside(v: &Value, other: &Value) -> bool {
    (v.is_quanthash() || matches!(v.view(), ValueView::Hash(_))) && other.as_list_items().is_some()
}

/// The order of two Ints or of two Strs, which is that of their values.
// Cost: O(n), n = bytes of the shorter Str.
#[inline]
fn plain_order(a: &Value, b: &Value) -> Option<std::cmp::Ordering> {
    if let (Some(a), Some(b)) = (a.as_int(), b.as_int()) {
        return Some(a.cmp(&b));
    }
    (a.is_str_value() && b.is_str_value()).then(|| a.string_value_cow().cmp(&b.string_value_cow()))
}

/// The order of two Pairs whose keys differ (`%h.sort`), or of two plain lists
/// that differ, if at all, first in two values [`plain_order`] knows: the keys
/// `{ .name, .age }` gives a sort. `None` leaves the two to [`compare_values`].
// Cost: O(e), e = the elements before the first difference.
fn compare_plain_parts(a: &Value, b: &Value) -> Option<std::cmp::Ordering> {
    let plain = |kind: ArrayKind| matches!(kind, ArrayKind::List | ArrayKind::Array);
    match (a.view(), b.view()) {
        (ValueView::Array(xs, xk), ValueView::Array(ys, yk)) if plain(xk) && plain(yk) => {
            for (x, y) in xs.iter().zip(ys.iter()) {
                // `.value` of a Pair and `is rw` accessors list their container.
                let order = if x.is_container_ref() || y.is_container_ref() {
                    plain_order(&x.deref_container(), &y.deref_container())
                } else {
                    plain_order(x, y)
                }?;
                if order.is_ne() {
                    return Some(order);
                }
            }
            Some(xs.len().cmp(&ys.len()))
        }
        (ValueView::ValuePair(x, _), ValueView::ValuePair(y, _)) => {
            plain_order(x, y).filter(|order| order.is_ne())
        }
        (ValueView::Pair(x, _), ValueView::Pair(y, _)) => Some(x.cmp(y)).filter(|o| o.is_ne()),
        _ => None,
    }
}

/// Sort `items` stably in the default `cmp` order, for a caller that has ruled
/// out elements only a dispatched `cmp` orders ([`sort_needs_dispatched_cmp`]).
/// A list of nothing but Ints, or of nothing but Strs, is told apart once
/// rather than at every comparison.
// Cost: O(e log e) comparisons, e = elements; one buffer of e words.
pub fn sort_by_default_order(items: &mut [Value]) {
    let ints: Option<Vec<i64>> = items.iter().map(Value::as_int).collect();
    if let Some(mut ints) = ints {
        // Equal Ints are the same value, so stability has nothing to keep.
        ints.sort_unstable();
        for (item, int) in items.iter_mut().zip(ints) {
            *item = Value::int(int);
        }
    } else if items.iter().all(|v| v.as_str().is_some()) {
        items.sort_by(|a, b| a.as_str().cmp(&b.as_str()));
    } else {
        items.sort_by(|a, b| compare_values(a, b).cmp(&0));
    }
}

pub fn compare_values(a: &Value, b: &Value) -> i32 {
    // Two Ints or two Strs, which most sorts and extrema compare, reach their
    // arms below past tests that are all about other kinds.
    if let Some(order) = plain_order(a, b).or_else(|| compare_plain_parts(a, b)) {
        return order as i32;
    }
    fn compare_infinite_num_against_nonnumeric_str(num: f64, s: &str) -> Option<i32> {
        if !num.is_infinite() || s.trim().parse::<f64>().is_ok() {
            return None;
        }
        Some(if num.is_sign_positive() {
            std::cmp::Ordering::Greater
        } else {
            std::cmp::Ordering::Less
        } as i32)
    }

    // First-class element containers (`ContainerRef`, e.g. a `:=`-bound array
    // slot or a `.grep` rw alias) compare by their inner value — `.sort`/min/max
    // over a grepped/bound array must order the values, not the cells.
    // Tag probes (ADR-22594): neither test needs the general view.
    if a.is_container_ref() || b.is_container_ref() {
        return compare_values(&a.deref_container(), &b.deref_container());
    }
    if a.shares_elements_with(b) {
        return 0;
    }
    // A value nested without an end: any order but "same" ends the walk, and
    // the next call boundary raises the overflow.
    if !a.is_numeric()
        && let Some(order) =
            crate::value::render_guard::on_fresh_segment(|| compare_values(a, b), || -1)
    {
        return order;
    }
    // Moments and durations are ordered by their seconds, not by their text.
    if let Some(order) = compare_temporal(a, b) {
        return order;
    }
    if let Some((a, b)) = as_pair_lists(a, b) {
        return compare_values(&a, &b);
    }
    if let Some(order) = compare_as_text(a, b) {
        return order as i32;
    }
    // A Bool numifies (False → 0, True → 1) when compared against a number or
    // another Bool, so `0 cmp False` / `0 <=> False` is Same, matching Rakudo.
    // Without this, a Bool falls through to the string-comparison fallback below
    // ("0".cmp("False")), which mis-orders it and breaks `min`/`max` tie-breaking
    // (`min False, 0` must keep the first argument). Normalize a Bool operand to
    // its Int value; recursion terminates because neither operand is a Bool after
    // normalization.
    if a.as_bool().is_some() || b.as_bool().is_some() {
        let normalize = |v: &Value| match v.view() {
            ValueView::Bool(flag) => Value::int(if flag { 1 } else { 0 }),
            _ => v.clone(),
        };
        return compare_values(&normalize(a), &normalize(b));
    }
    // An enum value beside a number is its number, and beside a string its name.
    let enum_number = |v: &Value, other: &Value| match v.view() {
        ValueView::Enum { value, .. } if other.is_numeric() => {
            Some(value.to_value()).filter(Value::is_numeric)
        }
        _ => None,
    };
    if let Some(number) = enum_number(a, b) {
        return compare_values(&number, b);
    }
    if let Some(number) = enum_number(b, a) {
        return compare_values(a, &number);
    }
    if let Some(order) = complex_order(a, b) {
        return order as i32;
    }
    // A Hash or a Pair is on the finite side of an infinity.
    let hash_beside_infinity = |hash: &Value, other: &Value| match (hash.view(), other.view()) {
        (
            ValueView::Hash(_) | ValueView::Pair(..) | ValueView::ValuePair(..),
            ValueView::Num(n),
        ) if n.is_infinite() => Some(if n.is_sign_positive() { -1 } else { 1 }),
        _ => None,
    };
    if let Some(order) =
        hash_beside_infinity(a, b).or_else(|| hash_beside_infinity(b, a).map(|order| -order))
    {
        return order;
    }
    // List-like values (Array/Seq/Slip/List) compare element-wise, like Raku's
    // `cmp`/`<=>` on lists: the first differing element decides, and if one list
    // is a prefix of the other the shorter sorts Less. This drives multi-key
    // `.sort` where a 1-arity block returns a list of keys
    // (`.sort({ .Int, .comb.sum, .Str })`) — without it the list keys fall to the
    // string-gist fallback below and mis-order.
    if let (Some(al), Some(bl)) = (a.as_list_items(), b.as_list_items()) {
        for (ax, bx) in al.iter().zip(bl.iter()) {
            let c = compare_values(ax, bx);
            if c != 0 {
                return c;
            }
        }
        return al.len().cmp(&bl.len()) as i32;
    }
    // An object of a list class is ordered by its elements too.
    if a.is_iterable_instance() || b.is_iterable_instance() {
        let (al, bl) = (a.list_subclass_storage(), b.list_subclass_storage());
        if al.is_some() || bl.is_some() {
            return compare_values(al.as_ref().unwrap_or(a), bl.as_ref().unwrap_or(b));
        }
    }
    if let Some(order) = compare_range(a, b) {
        return order;
    }
    // An undefined value compares as `.Stringy`, which is `""`.
    let undefined = |v: &Value| v.is_package_value() || v.is_nil();
    if undefined(a) || undefined(b) {
        let normalize = |v: &Value| {
            if undefined(v) {
                Value::str(String::new())
            } else {
                v.clone()
            }
        };
        return compare_values(&normalize(a), &normalize(b));
    }
    match (a.view(), b.view()) {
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
        ) => crate::value::version_cmp::version_cmp(ap, apl, ami, bp, bpl, bmi) as i32,
        (ValueView::Int(a), ValueView::Int(b)) => a.cmp(&b) as i32,
        (ValueView::BigInt(a), ValueView::BigInt(b)) => a.as_ref().cmp(b.as_ref()) as i32,
        (ValueView::BigInt(a), ValueView::Int(b)) => {
            a.as_ref().cmp(&num_bigint::BigInt::from(b)) as i32
        }
        (ValueView::Int(a), ValueView::BigInt(b)) => {
            num_bigint::BigInt::from(a).cmp(b.as_ref()) as i32
        }
        (ValueView::Num(a), ValueView::Num(b)) => float_order(a, b) as i32,
        (ValueView::BigInt(a), ValueView::Num(b)) => {
            float_order(bigint_to_f64(a.as_ref()), b) as i32
        }
        (ValueView::Num(a), ValueView::BigInt(b)) => {
            float_order(a, bigint_to_f64(b.as_ref())) as i32
        }
        (ValueView::Int(a), ValueView::Num(b)) => float_order(a as f64, b) as i32,
        (ValueView::Num(a), ValueView::Int(b)) => float_order(a, b as f64) as i32,
        (ValueView::Num(a), ValueView::Rat(n, d)) => float_order(a, rat_parts_to_f64(n, d)) as i32,
        (ValueView::Rat(n, d), ValueView::Num(b)) => float_order(rat_parts_to_f64(n, d), b) as i32,
        (ValueView::Num(n), ValueView::Str(s)) => {
            if let Some(ord) = compare_infinite_num_against_nonnumeric_str(n, &s) {
                ord
            } else {
                a.string_value_cow().cmp(&b.string_value_cow()) as i32
            }
        }
        (ValueView::Str(s), ValueView::Num(n)) => {
            if let Some(ord) = compare_infinite_num_against_nonnumeric_str(n, &s) {
                -ord
            } else {
                a.string_value_cow().cmp(&b.string_value_cow()) as i32
            }
        }
        // Pair/ValuePair comparison: compare by key first, then by value
        (ValueView::Pair(ak, av), ValueView::Pair(bk, bv)) => {
            let key_cmp = compare_values(&Value::str(ak.clone()), &Value::str(bk.clone()));
            if key_cmp != 0 {
                key_cmp
            } else {
                compare_values(av, bv)
            }
        }
        (ValueView::ValuePair(ak, av), ValueView::ValuePair(bk, bv)) => {
            let key_cmp = compare_values(ak, bk);
            if key_cmp != 0 {
                key_cmp
            } else {
                compare_values(av, bv)
            }
        }
        (ValueView::Pair(ak, av), ValueView::ValuePair(bk, bv)) => {
            let key_cmp = compare_values(&Value::str(ak.clone()), bk);
            if key_cmp != 0 {
                key_cmp
            } else {
                compare_values(av, bv)
            }
        }
        (ValueView::ValuePair(ak, av), ValueView::Pair(bk, bv)) => {
            let key_cmp = compare_values(ak, &Value::str(bk.clone()));
            if key_cmp != 0 {
                key_cmp
            } else {
                compare_values(av, bv)
            }
        }
        // Enum values: compare by their integer value
        (ValueView::Enum { value: av, .. }, ValueView::Enum { value: bv, .. }) => {
            av.as_i64().cmp(&bv.as_i64()) as i32
        }
        _ => {
            // A `NumStr` orders as its number, then as its string; `5e0 but True`
            // as its number.
            if let Some(cmp) = compare_num_mixin(a, b) {
                return cmp;
            }
            if let (Some((an, ad)), Some((bn, bd))) = (to_rat_parts(a), to_rat_parts(b)) {
                let cmp = compare_rat_parts((an, ad), (bn, bd)) as i32;
                if cmp != 0 {
                    return cmp;
                }
                // Two allomorphs (IntStr, RatStr, etc.) of one number are
                // ordered by their strings.
                if matches!(a.view(), ValueView::Mixin(..))
                    && matches!(b.view(), ValueView::Mixin(..))
                {
                    return a.string_value_cow().cmp(&b.string_value_cow()) as i32;
                }
                return cmp;
            }
            // Big rationals (BigRat / big FatRat / BigInt vs Rat mixes) compare
            // numerically too — without this branch a `.sort` over values past
            // i64 falls to the string fallback and mis-orders them.
            if let (Some(ap), Some(bp)) = (
                crate::value::rat_parts::to_big_rat_parts(a),
                crate::value::rat_parts::to_big_rat_parts(b),
            ) {
                let cmp = crate::value::rat_parts::compare_big_rat_parts(ap, bp)
                    .unwrap_or(std::cmp::Ordering::Equal) as i32;
                if cmp != 0 {
                    return cmp;
                }
                if matches!(a.view(), ValueView::Mixin(..))
                    && matches!(b.view(), ValueView::Mixin(..))
                {
                    return a.string_value_cow().cmp(&b.string_value_cow()) as i32;
                }
                return cmp;
            }
            a.string_value_cow().cmp(&b.string_value_cow()) as i32
        }
    }
}

/// Whether a value has the boxed integer representation used by native
/// integer values.  `nqp::box_i` preserves an `Int` subclass as an instance,
/// so callers that accept an `Int` argument must recognize its reserved
/// payload just like the ordinary `Int` and `BigInt` variants.
pub fn is_integer_value(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => true,
        ValueView::Mixin(inner, _) => is_integer_value(inner),
        ValueView::Instance { attributes, .. } => attributes
            .as_map()
            .contains_key(crate::sym!("__mutsu_int_value")),
        _ => false,
    }
}
