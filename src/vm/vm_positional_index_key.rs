//! Normalizing a positional subscript before it is carried as a key string.
use super::*;

/// A positional subscript that is a `Bool`, a non-integer real or a
/// numeric enum value names the element its `Int` does (`@a[True]` is
/// `@a[1]`, `@a[1.7]` is `@a[1]`, `@a[B]` of `enum <A B>` is `@a[1]`), and so
/// does a string that is a number (`@a["1.7"]`).
/// The chained element stores carry their keys as strings, where `"False"`,
/// `"1.7"` or `"B"` would name no element; every other index passes
/// unchanged.
// Cost: O(1).
pub(crate) fn positional_index_as_int(index: Value) -> Value {
    match index.view() {
        ValueView::Bool(b) => Value::int(i64::from(b)),
        // `Inf` and `NaN` name no element and have no `Int`: they pass
        // unchanged, so the store's own check raises "Cannot convert Inf to
        // Int" instead of a wrapped `0` addressing a real slot.
        ValueView::Num(f) if !f.is_finite() => index,
        ValueView::Num(_) | ValueView::Rat(..) | ValueView::FatRat(..) => {
            Value::int(crate::runtime::to_int(&index))
        }
        ValueView::Enum { value, .. } => match value.as_index_i64() {
            Some(i) => Value::int(i),
            None => index,
        },
        ValueView::Str(s) => match crate::runtime::str_numeric::parse_raku_str_to_numeric(&s) {
            Some(n) => Value::int(crate::vm::vm_var_index_ops::numeric_index_to_int(&n)),
            None => index,
        },
        _ => index,
    }
}

/// Whether `index` is an `Int` that is spelled another way (`True`, a member of
/// an enum, `<3>`): a class's own `AT-POS` is handed it as it is, while any
/// other index reaches it as the `Int` it names.
// Cost: O(1).
pub(crate) fn is_int_as_written(index: &Value) -> bool {
    match index.view() {
        ValueView::Bool(_) => true,
        ValueView::Enum { value, .. } => value.as_index_i64().is_some(),
        ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Int(_)),
        _ => false,
    }
}

/// What an object's own `method` is handed for the subscript `key`: a `-POS`
/// one the `Int` it names, unless it is an `Int` as written.
// Cost: O(1).
pub(crate) fn protocol_method_key(method: &str, key: Value) -> Value {
    if !method.ends_with("-POS") || is_int_as_written(&key) {
        return key;
    }
    positional_index_as_int(key)
}

/// A range of strings or of dates used as a positional subscript selects by
/// what it iterates (`@a["1".."3"]` is `@a["1", "2", "3"]`); every other
/// subscript passes unchanged.
// Cost: O(1), or O(n) for a range of n strings or dates.
pub(crate) fn string_range_subscript(index: Value) -> Value {
    let is_stepped_range = matches!(
        index.view(),
        ValueView::GenericRange { start, end, .. }
            if is_str(start) && is_str(end) || is_date(start) && is_date(end)
    );
    if is_stepped_range {
        Value::array(crate::runtime::utils::value_to_list(&index))
    } else {
        index
    }
}

/// Whether `v` is a `Date`, whose number is its day count.
// Cost: O(1).
pub(crate) fn is_date(v: &Value) -> bool {
    matches!(v.view(), ValueView::Instance { attributes, .. }
        if crate::value::temporal_core::is_date(&attributes.as_map()))
}

fn is_str(v: &Value) -> bool {
    matches!(v.view(), ValueView::Str(_))
}

/// `index` with [`positional_index_as_int`] applied, to each element when it
/// is a slice (`@a[0, 1.7]`).
// Cost: O(n), n = elements of a list subscript.
pub(crate) fn positional_indices_as_int(index: Value) -> Value {
    match index.view() {
        ValueView::Array(items, kind) if !kind.is_itemized() => Value::array(
            items
                .iter()
                .map(|item| positional_index_as_int(item.deref_container()))
                .collect(),
        ),
        _ => positional_index_as_int(index),
    }
}

/// The subscript a write through `[ ]` addresses: a string, alone or in a
/// slice, as the `Int` it numifies to. A string that is no number raises
/// `X::Str::Numeric`, as it names no element and is never a key
/// (`%h["a"] = 1`, #23434). Every other subscript passes unchanged.
// Cost: O(n), n = elements of a list subscript, or length of a string one.
pub(crate) fn positional_store_index(index: Value) -> Result<Value, RuntimeError> {
    let to_int = |v: &Value| -> Result<Value, RuntimeError> {
        if !is_str(v) {
            return Ok(v.clone());
        }
        crate::runtime::utils::check_str_numeric(v)?;
        Ok(positional_index_as_int(v.clone()))
    };
    if is_str(&index) {
        return to_int(&index);
    }
    match index.view() {
        // An itemized list is one subscript, its element count.
        ValueView::Array(items, kind) if !kind.is_itemized() && items.iter().any(is_str) => {
            let ints: Result<Vec<_>, _> = items.iter().map(to_int).collect();
            Ok(Value::array(ints?))
        }
        _ => Ok(index),
    }
}

/// The indices `index` with each range among them, at any depth, as the List
/// of its positions (`@a[1..2, 4]`). `None` when there is none: a range that
/// is the whole subscript, an endless and an itemized one are not touched.
// Cost: O(n) to decline, n = indices at all depths; else plus the positions.
fn ranges_among_indices(index: &Value) -> Option<Value> {
    let ValueView::Array(items, kind) = index.view() else {
        return None;
    };
    if kind.is_itemized() || items.lazy_tail.is_some() {
        return None;
    }
    let positions = |item: &Value| {
        let item = item.deref_container();
        // A range in a `$` is one index: how many elements it has.
        if let ValueView::Scalar(inner) = item.view()
            && inner.is_range()
        {
            return Interpreter::itemized_range_index(inner).ok();
        }
        crate::vm::vm_var_assign_index_named::finite_int_range_as_list(&item)
            .or_else(|| ranges_among_indices(&item))
    };
    let mut changed: Option<Vec<Value>> = None;
    for (at, item) in items.iter().enumerate() {
        if let Some(list) = positions(item) {
            changed.get_or_insert_with(|| items.to_vec())[at] = list;
        }
    }
    changed.map(Value::array)
}

/// The indices `index` of a slice store with each endless range among them, at
/// any depth, as the List of the positions it has in an array of `elems`
/// elements (`@a[0, 2..*] = ...`). `None` when there is none.
// Cost: O(n) to decline, n = indices at all depths; else plus `elems`.
fn endless_ranges_within(index: &Value, elems: usize) -> Option<Value> {
    let ValueView::Array(items, kind) = index.view() else {
        return None;
    };
    if kind.is_itemized() || items.lazy_tail.is_some() {
        return None;
    }
    let mut changed: Option<Vec<Value>> = None;
    for (at, item) in items.iter().enumerate() {
        let item = item.deref_container();
        let positions = if item.is_range() && crate::builtins::is_infinite_range(&item) {
            endless_range_start(&item)
                .map(|start| Value::array((start..elems as i64).map(Value::int).collect()))
        } else {
            endless_ranges_within(&item, elems)
        };
        if let Some(positions) = positions {
            changed.get_or_insert_with(|| items.to_vec())[at] = positions;
        }
    }
    changed.map(Value::array)
}

/// The first position of the endless range `range`: `2` of `2..*`, `3` of
/// `2^..*`. `None` for one that starts below zero or at no whole number.
// Cost: O(1).
fn endless_range_start(range: &Value) -> Option<i64> {
    let start = match range.view() {
        ValueView::Range(start, _) | ValueView::RangeExcl(start, _) => start,
        ValueView::RangeExclStart(start, _) | ValueView::RangeExclBoth(start, _) => start + 1,
        ValueView::GenericRange {
            start, excl_start, ..
        } => start.as_int()? + i64::from(excl_start),
        _ => return None,
    };
    (start >= 0).then_some(start)
}

/// The indices of a slice one level down (`@a[0][1..2, 4]`) in one flat list;
/// a single index passes unchanged.
// Cost: O(n), n = positions named.
pub(super) fn flat_indices(index: Value) -> Value {
    let index = crate::vm::vm_var_assign_index_named::finite_int_range_as_list(&index)
        .or_else(|| ranges_among_indices(&index))
        .unwrap_or(index);
    let is_list = |v: &Value| matches!(v.view(), ValueView::Array(_, kind) if !kind.is_itemized());
    let ValueView::Array(items, kind) = index.view() else {
        return index;
    };
    if kind.is_itemized() || items.lazy_tail.is_some() || !items.iter().any(is_list) {
        return index;
    }
    let mut flat = Vec::with_capacity(items.len());
    for item in items.iter() {
        let item = flat_indices(item.clone());
        match item.view() {
            ValueView::Array(inner, kind) if !kind.is_itemized() => {
                flat.extend(inner.iter().cloned());
            }
            _ => flat.push(item),
        }
    }
    Value::array(flat)
}

/// `v` as the one `[ ]` subscript it is when it is an Array, a List or a Hash
/// in a `$`, or a Set, Bag or Mix: none of them is a list there, so each names
/// the element its number does (`@a[set(7)]` is `@a[1]`). `None` for any other
/// value.
// Cost: O(1) for all but a Bag or a Mix; O(k) for one of k keys.
fn counted_subscript(v: &Value) -> Option<Value> {
    let v = v.deref_container();
    let v = v.descalarize();
    let is_counted = match v.view() {
        ValueView::Array(items, kind) if kind.is_itemized() && items.lazy_tail.is_none() => {
            return Some(Value::int(items.len() as i64));
        }
        ValueView::Hash(_) => v.hash_is_itemized(),
        _ => v.is_quanthash(),
    };
    is_counted.then(|| {
        let count = crate::value::radix_numeric::coerce_to_numeric(v.clone());
        positional_index_as_int(count)
    })
}

/// Whether `value` is an object that names a position by its `.Int`; a
/// `Failure` is thrown where it is read.
// Cost: O(1).
fn is_object(value: &Value) -> bool {
    value.with_deref(|value| {
        matches!(value.view(), ValueView::Instance { .. })
            && !crate::value::failure_class::is_failure_value(value)
    })
}

/// A `Slip` subscript as the list of its elements (`@a[slip(0, 1)]:p`).
// Cost: O(1) unless `index` is a Slip of n elements; then O(n).
pub(crate) fn slip_subscript(index: Value) -> Value {
    match index.view() {
        ValueView::Slip(items) if !index.slip_is_itemized() => Value::array(items.to_vec()),
        _ => index,
    }
}

/// A bare Hash as a `{ }` subscript is the slice of its pairs, as any other
/// list is. One in a `$` is one key.
// Cost: O(1) unless `index` is such a Hash of n pairs; then O(n).
pub(crate) fn hash_key_slice(index: Value) -> Value {
    match index.view() {
        ValueView::Hash(_) if !index.hash_is_itemized() => {
            Value::array(crate::runtime::value_to_list(&index))
        }
        _ => index,
    }
}

/// [`flat_indices`] of a store into the element `path` (outermost first) names
/// below `root`, whose size its endless ranges need.
// Cost: as `flat_indices`, plus O(p), p = subscripts of `path`, for an endless range.
pub(crate) fn flat_store_indices<'a>(
    index: Value,
    root: Option<&Value>,
    path: impl Iterator<Item = &'a Value>,
) -> Value {
    if !names_endless_range(&index) {
        return flat_indices(index);
    }
    let target = path.fold(root.cloned(), |level, key| {
        let level = level?.deref_container();
        match level.descalarize().view() {
            ValueView::Array(items, _) => items.get(usize::try_from(key.as_int()?).ok()?).cloned(),
            ValueView::Hash(map) => map.get(&key.to_string_value()).cloned(),
            _ => None,
        }
    });
    // A missing element is an empty array.
    let target = target.unwrap_or_else(|| Value::array(Vec::new()));
    flat_indices(endless_ranges_of(&index, &target).unwrap_or(index))
}

/// Whether a range without an end is among the indices `index`, at any depth.
// Cost: O(1) for one index; O(n), n = indices at all depths.
pub(crate) fn names_endless_range(index: &Value) -> bool {
    let ValueView::Array(items, kind) = index.view() else {
        return false;
    };
    !kind.is_itemized()
        && items.iter().any(|item| {
            let item = item.deref_container();
            item.is_range() && crate::builtins::is_infinite_range(&item)
                || names_endless_range(&item)
        })
}

/// [`endless_ranges_within`] the array `target`.
// Cost: as there.
fn endless_ranges_of(index: &Value, target: &Value) -> Option<Value> {
    // One test for the single index nearly every store has.
    index.as_array()?;
    let target = target.deref_container();
    let target = target.descalarize();
    let (items, _) = target.as_array()?;
    endless_ranges_within(index, items.len())
}

impl Interpreter {
    /// [`Self::converted_subscript`], then [`positional_store_index`],
    /// unless a user `postcircumfix:<[ ]>` could take the subscript: it is
    /// handed the subscript as written.
    // Cost: O(n), n = elements of a list subscript, or length of a string one.
    pub(super) fn positional_index_to_store(
        &mut self,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        let index = self.converted_subscript(index)?;
        let names_by_string = match index.view() {
            ValueView::Str(_) => true,
            ValueView::Array(items, _) => items.iter().any(is_str),
            _ => false,
        };
        if !names_by_string || self.user_positional_subscript_possible() {
            return Ok(index);
        }
        positional_store_index(index)
    }

    // Cost: O(1) amortized, as `user_subscript_candidate_possible`.
    pub(super) fn user_positional_subscript_possible(&self) -> bool {
        self.user_subscript_candidate_possible(
            crate::lexical_builtin_op::postcircumfix_of_subscript(true),
            true,
        )
    }

    /// A `[ ]` subscript that is a Hash, a Set, a Bag, a Mix or a list in a `$`, or a slice
    /// that holds one, as the `Int` each of them is
    /// ([`counted_subscript`]). A bare Hash is the slice of its pairs, and a
    /// `Pair` has no `Int`. An object is what its `Int` method answers. Every
    /// other subscript passes unchanged.
    // Cost: O(n), n = elements of a list subscript, else O(1), plus the methods
    // called.
    pub(crate) fn aggregate_index_to_int(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let index = if self.user_positional_subscript_possible() {
            index
        } else {
            self.object_subscript(index)?
        };
        let holds_one = match index.view() {
            ValueView::Array(items, kind) => {
                kind.is_itemized() || items.iter().any(|item| counted_subscript(item).is_some())
            }
            ValueView::Hash(_) => true,
            ValueView::Scalar(_) => counted_subscript(&index).is_some(),
            _ => index.is_quanthash(),
        };
        if !holds_one || self.user_positional_subscript_possible() {
            return Ok(index);
        }
        if let Some(count) = counted_subscript(&index) {
            return Ok(count);
        }
        match index.view() {
            ValueView::Array(items, _) => Ok(Value::array(
                items
                    .iter()
                    .map(|item| counted_subscript(item).unwrap_or_else(|| item.clone()))
                    .collect(),
            )),
            ValueView::Hash(pairs) if pairs.is_empty() => Ok(Value::array(Vec::new())),
            _ => Err(
                crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                    "Int",
                    "Pair",
                    true,
                    "",
                    &[],
                ),
            ),
        }
    }

    /// A `[ ]` subscript with everything that is no index of its own replaced:
    /// a range of strings, a Complex, a Hash, Set, Bag or Mix, and an object.
    /// Every other subscript passes unchanged.
    // Cost: O(n), n = elements of a list or a range subscript, else O(1).
    pub(crate) fn converted_subscript(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let index = self.complex_subscript(string_range_subscript(index))?;
        let index = self.aggregate_index_to_int(index)?;
        self.object_index_as_int(index)
    }

    /// A `[ ]` subscript with every object in it as the `Int` its `.Int`
    /// answers (`@a[$obj]`, `@a[$obj, 0]`): a class's own `AT-POS` is handed
    /// the number too. An object that is `Iterable` is the slice of its
    /// elements. Every other subscript passes unchanged.
    // Cost: O(n), n = elements of a list subscript, plus the `.Int` calls.
    pub(super) fn object_index_as_int(&mut self, index: Value) -> Result<Value, RuntimeError> {
        if !matches!(
            index.view(),
            ValueView::Array(..) | ValueView::Instance { .. }
        ) || self.user_positional_subscript_possible()
        {
            return Ok(index);
        }
        let index = self.undefined_indices_as_int(index)?;
        let holds_object = match index.view() {
            ValueView::Instance { .. } => is_object(&index),
            ValueView::Array(items, kind) => {
                !kind.is_itemized() && items.lazy_tail.is_none() && items.iter().any(is_object)
            }
            _ => false,
        };
        if !holds_object {
            return Ok(index);
        }
        if let ValueView::Array(items, _) = index.view() {
            let mut ints = Vec::with_capacity(items.len());
            for item in items.iter() {
                ints.push(if is_object(item) {
                    self.object_position(item.deref_container())?
                } else {
                    item.clone()
                });
            }
            return Ok(Value::array(ints));
        }
        match self.try_iterable_instance_items(&index)? {
            Some(items) => Ok(Value::array(items)),
            None => self.object_position(index),
        }
    }

    /// Whether `target` is an object whose class or role has its own
    /// `accessor` (`AT-POS`, `EXISTS-POS`, ...).
    // Cost: O(1) amortized, memoized class probes.
    pub(crate) fn declares_element_accessor(&mut self, target: &Value, accessor: &str) -> bool {
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method_including_role(class_name.as_str(), accessor)
            }
            ValueView::Mixin(..) => self.types.mixin_composes_method(target, accessor),
            ValueView::ContainerRef(_) | ValueView::Scalar(_) => {
                let held = target.deref_container().descalarize().clone();
                !matches!(
                    held.view(),
                    ValueView::ContainerRef(_) | ValueView::Scalar(_)
                ) && self.declares_element_accessor(&held, accessor)
            }
            _ => false,
        }
    }

    /// The position the object `index` names: its `.Int`. The call has no
    /// `CallMethod` op around it, so what the method wrote to a captured
    /// variable is taken over here.
    // Cost: the `.Int` method.
    fn object_position(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let caller_code = self.current_code;
        let position = self.try_compiled_method_or_interpret(index, "Int", vec![]);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        position
    }

    /// The endless ranges among the indices on top of the stack become the
    /// positions they have in the array `target`.
    // Cost: as `endless_ranges_within`.
    pub(super) fn endless_ranges_on_top(&mut self, target: &Value) {
        if let Some(index) = self
            .stack
            .last()
            .and_then(|index| endless_ranges_of(index, target))
        {
            self.stack.pop();
            self.stack.push(index);
        }
    }

    /// Replaces the `[ ]` subscript on top of the stack with its
    /// [`Self::positional_index_to_store`].
    /// A type object names no element to store to; `spelled` is the variable
    /// the store names, else the aggregate is below the subscript.
    // Cost: as `positional_index_to_store`.
    pub(super) fn positional_store_index_on_top(
        &mut self,
        spelled: Option<&str>,
    ) -> Result<(), RuntimeError> {
        if let Some(index) = self.stack.pop() {
            let target = match spelled {
                None if crate::vm::vm_var_ops::is_type_object_index(&index) => {
                    self.stack.last().cloned()
                }
                _ => None,
            };
            self.refuse_undefined_index(&index, target.as_ref(), spelled)?;
            let index = self.positional_index_to_store(index)?;
            let index = match self.user_positional_subscript_possible() {
                true => index,
                false => ranges_among_indices(&index).unwrap_or(index),
            };
            let index = match spelled {
                None => self
                    .stack
                    .last()
                    .and_then(|target| endless_ranges_of(&index, target))
                    .unwrap_or(index),
                Some(_) => index,
            };
            self.stack.push(index);
        }
        Ok(())
    }
}
