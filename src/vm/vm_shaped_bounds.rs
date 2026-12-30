//! Subscripts outside a shaped array.
//!
//! `my @a[2;3]` has fixed dimensions, so an index outside one of them is an
//! error in every operation that names an element, where a plain Array grows or
//! answers its default. Rakudo looks at the last dimension first:
//! `@a[7;7]` names dimension 2.

use super::*;

/// The error for the index `i` of the 1-based dimension `dim` with `len` slots.
// Cost: O(1).
fn out_of_range(i: i64, dim: usize, len: usize) -> RuntimeError {
    RuntimeError::new(format!(
        "Index {i} for dimension {dim} out of range (must be 0..{})",
        len.saturating_sub(1)
    ))
}

/// The first index of the subscript `dim` that a dimension of `len` slots does
/// not have. A selector that stays inside by construction (`*`, `1..*`) has none.
// Cost: O(k), k = indices `dim` lists, at most `len` + 1 of a range.
fn first_outside(dim: &Value, len: usize) -> Option<i64> {
    let outside = |i: i64| (i < 0 || i as usize >= len).then_some(i);
    match dim.view() {
        ValueView::Int(i) => outside(i),
        ValueView::Num(f) if f.is_finite() => outside(f as i64),
        ValueView::Rat(n, d) if d != 0 => outside(n / d),
        ValueView::Str(s) => s.trim().parse().ok().and_then(outside),
        ValueView::Mixin(inner, _) => first_outside(inner, len),
        ValueView::ContainerRef(cell) => first_outside(&cell.load(), len),
        ValueView::Scalar(inner) => first_outside(inner, len),
        ValueView::Array(items, kind) if !kind.is_itemized() => {
            items.iter().find_map(|item| first_outside(item, len))
        }
        _ => None,
    }
}

/// Refuse `dims` when one of them leaves the array of `shape`.
// Cost: O(k), k = indices the subscript lists.
pub(crate) fn check_shaped_bounds(shape: &[usize], dims: &[Value]) -> Result<(), RuntimeError> {
    for (at, (dim, &len)) in dims.iter().zip(shape).enumerate().rev() {
        if let Some(i) = first_outside(dim, len) {
            return Err(out_of_range(i, at + 1, len));
        }
    }
    Ok(())
}

/// Whether `value` is a finite `List`: it holds what it was made of and no
/// other element.
// Cost: O(1).
fn is_finite_list(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(items, kind)
        if !kind.is_real_array() && !kind.is_shaped() && !items.is_lazy())
}

/// Whether the integer `index` leaves the `List` that `target` holds, where a
/// subscript reads `Nil` and nothing can be stored.
// Cost: O(1).
pub(crate) fn is_past_list(target: &Value, index: &Value) -> bool {
    let Some(at) = index.as_int() else {
        return false;
    };
    target.with_deref(|held| {
        let held = held.descalarize();
        is_finite_list(held)
            && matches!(held.view(), ValueView::Array(items, _)
                if usize::try_from(at).is_ok_and(|at| at >= items.len()))
    })
}

/// The error of a store at the integer `index` of `array`, a row of `dim` - 1
/// dimensions above it, when `array` has a set size and no such element.
// Cost: O(1) for an array without a shape, else O(d), d = its dimensions.
fn outside_fixed(array: &Value, index: &Value, dim: usize) -> Option<RuntimeError> {
    let at = index.as_int()?;
    let ValueView::Array(items, _) = array.view() else {
        return None;
    };
    let len = items.len();
    (usize::try_from(at).is_ok_and(|at| at >= len)
        && crate::value::shaped_array::has_fixed_size(array))
    .then(|| out_of_range(at, dim, len))
}

/// Refuse the chained store at `indices` (outermost container first) when one
/// of its steps, the last one aside, names an element that a `List` does not
/// have, or any of them one outside an array of a set size: nothing can be
/// created there.
// Cost: O(d), d = subscripts, one probe each.
pub(crate) fn refuse_store_past_list(
    root: &Value,
    indices: &[&Value],
    positional: &[bool],
) -> Result<(), RuntimeError> {
    let mut held = root.deref_container();
    let steps = indices.len().saturating_sub(1);
    let mut dim = 0;
    for (step, (index, positional)) in indices.iter().zip(positional).enumerate() {
        let is_row = dim > 0 && crate::value::shaped_array::is_row_view(held.descalarize());
        dim = if is_row { dim + 1 } else { 1 };
        if *positional && let Some(refusal) = outside_fixed(held.descalarize(), index, dim) {
            return Err(refusal);
        }
        if step == steps {
            break;
        }
        if *positional && is_past_list(&held, index) {
            return Err(RuntimeError::assignment_ro_value(Value::NIL));
        }
        let next = match held.descalarize().view() {
            ValueView::Array(items, _) if *positional => index
                .as_int()
                .and_then(|at| usize::try_from(at).ok())
                .and_then(|at| items.items().get(at).map(Value::deref_container)),
            ValueView::Hash(map) if !*positional => index
                .as_str()
                .and_then(|key| map.get(key).map(Value::deref_container)),
            _ => None,
        };
        let Some(next) = next else {
            return Ok(());
        };
        held = next;
    }
    Ok(())
}

/// The list below the root that a chained store at `indices` (outermost
/// container first) would step into by key: a list has no elements by key.
// Cost: O(d), d = subscripts, one probe each.
pub(crate) fn list_stepped_by_key(
    root: &Value,
    indices: &[&Value],
    positional: &[bool],
) -> Option<Value> {
    let mut held = root.deref_container();
    let steps = indices.len().saturating_sub(1);
    for (step, (index, positional)) in indices[..steps].iter().zip(positional).enumerate() {
        let next = match held.descalarize().view() {
            ValueView::Array(..) if !*positional => {
                return (step > 0).then(|| held.descalarize().clone());
            }
            ValueView::Array(items, _) => index
                .as_int()
                .and_then(|at| usize::try_from(at).ok())
                .and_then(|at| items.items().get(at).map(Value::deref_container)),
            ValueView::Hash(map) if !*positional => index
                .as_str()
                .and_then(|key| map.get(key).map(Value::deref_container)),
            _ => None,
        };
        held = next?;
    }
    None
}

/// The error of rakudo's class `class` that says `message`.
// Cost: O(|message|).
fn typed_error(class: &str, message: String) -> RuntimeError {
    let attrs = [("message".to_string(), Value::str(message))];
    RuntimeError::typed(class, attrs.into_iter().collect())
}

/// What a store, a bind or a removal says about `got` indices for an array of
/// the dimensions `shape`: `None` when the numbers agree. `operation` reads
/// "assign to", "bind to", "delete from" or "access".
// Cost: O(1).
pub(crate) fn dimension_refusal(
    operation: &str,
    shape: &[usize],
    native: bool,
    got: usize,
) -> Option<RuntimeError> {
    let dims = shape.len();
    if got < dims {
        return Some(crate::runtime::methods::make_not_enough_dimensions_error(
            operation, got, dims,
        ));
    }
    if got == dims {
        return None;
    }
    Some(if native {
        typed_error(
            "X::TooManyDimensions",
            format!("Cannot {operation} a {dims} dimension array with {got} dimensions"),
        )
    } else {
        RuntimeError::new(format!(
            "Cannot access {dims} dimension array with {got} indices"
        ))
    })
}

/// Whether the elements of `array` are native.
// Cost: O(1).
pub(crate) fn is_native_array(array: &Value) -> bool {
    matches!(array.view(), ValueView::Array(items, _) if items
        .value_type
        .as_deref()
        .is_some_and(crate::runtime::native_types::is_native_array_element_type))
}

/// Why `array` takes no `:=` of an element (`bind`), or lets none go, with
/// `got` indices: a native array has no containers and no empty slots, a
/// shaped one wants an index per dimension.
// Cost: O(d), d = dimensions.
pub(crate) fn slot_refusal(array: &Value, bind: bool, got: usize) -> Option<RuntimeError> {
    let shape = crate::runtime::utils::shaped_array_shape(array);
    let (class, operation) = if bind {
        ("X::Bind", "bind to")
    } else {
        ("X::Delete", "delete from")
    };
    if is_native_array(array) {
        let shaped = if shape.is_some() { "shaped " } else { "" };
        return Some(typed_error(
            class,
            format!("Cannot {operation} a natively typed {shaped}array"),
        ));
    }
    dimension_refusal(operation, &shape?, false, got)
}

/// The indices the integer range `dim` names, cut after the first one past a
/// dimension of `len` slots. `None` for anything else.
// Cost: O(len).
fn range_indices(dim: &Value, len: i64) -> Option<Vec<Value>> {
    let (from, to) = match dim.view() {
        ValueView::Range(a, b) => (a, b),
        ValueView::RangeExcl(a, b) => (a, b - 1),
        ValueView::RangeExclStart(a, b) => (a + 1, b),
        ValueView::RangeExclBoth(a, b) => (a + 1, b - 1),
        _ => return None,
    };
    let to = to.min(len.max(from));
    Some((from..=to).map(Value::int).collect())
}

/// Whether every dimension of the array `value` has a set length.
// Cost: O(1) for a value without a shape, else O(d), d = dimensions.
fn is_shaped(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(..)) && crate::runtime::utils::is_shaped_array(value)
}

impl Interpreter {
    /// `dims` with every index that is computed from the length (`*-1`)
    /// resolved against its dimension of the shaped array `target`, refused
    /// when one leaves the array. `None` when `target` is not shaped.
    // Cost: O(d + k), d = dimensions, k = indices listed, plus the calls of
    // the computed ones.
    pub(crate) fn shaped_subscript(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let Some(shape) = crate::runtime::utils::shaped_array_shape(target) else {
            return Ok(None);
        };
        if dims.len() > shape.len()
            && !dims[shape.len()..]
                .iter()
                .any(|dim| matches!(dim.view(), ValueView::Whatever))
            && is_native_array(target)
            && let Some(refusal) = dimension_refusal("access", &shape, true, dims.len())
        {
            return Err(refusal);
        }
        let mut resolved = Vec::with_capacity(dims.len());
        for (at, dim) in dims.iter().enumerate() {
            let len = shape.get(at).map_or(0, |len| *len as i64);
            let dim = match dim.view() {
                ValueView::Sub(_) => self.eval_whatever_code_index(dim, len),
                ValueView::Array(items, kind)
                    if !kind.is_itemized()
                        && items.iter().any(|i| matches!(i.view(), ValueView::Sub(_))) =>
                {
                    let items = items.iter().map(|item| match item.view() {
                        ValueView::Sub(_) => self
                            .eval_whatever_code_index(item, len)
                            .unwrap_or_else(|| item.clone()),
                        _ => item.clone(),
                    });
                    Some(Value::array(items.collect()))
                }
                _ => None,
            }
            .unwrap_or_else(|| dim.clone());
            // A range names the elements it lists; an endless one stops at the end.
            resolved.push(
                match crate::runtime::utils::expand_unbounded_range_dim(&dim, len.max(0) as usize) {
                    Some(items) => Value::array(items),
                    None => range_indices(&dim, len).map_or(dim, Value::array),
                },
            );
        }
        check_shaped_bounds(&shape, &resolved)?;
        Ok(Some(resolved))
    }

    /// Refuse the `++`/`--` of an element that the shaped array in the named
    /// variable does not have. The index is on top of the stack.
    // Cost: O(1) for an array without a shape, else as `shaped_subscript`.
    pub(super) fn refuse_step_outside_shape(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let Some(index) = self.stack.last().cloned() else {
            return Ok(());
        };
        self.refuse_outside_shape_of(code, name_idx, slot, &index)
    }

    /// Refuse the subscript `index` when it leaves the shaped array in the
    /// named variable.
    // Cost: as `refuse_step_outside_shape`.
    pub(super) fn refuse_outside_shape_of(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        index: &Value,
    ) -> Result<(), RuntimeError> {
        let root = match slot {
            Some(slot) => self.locals.get(slot as usize),
            None => self
                .env()
                .get(super::vm_value_helpers::const_str(code, name_idx)),
        };
        let Some(array) = root
            .filter(|root| root.with_deref(is_shaped))
            .map(Value::deref_container)
        else {
            return Ok(());
        };
        self.shaped_subscript(&array, std::slice::from_ref(index))?;
        Ok(())
    }

    /// Refuse a subscript that is about to hand out the element's container
    /// when the shaped array below it on the stack has no such element.
    // Cost: as `refuse_step_outside_shape`.
    pub(super) fn refuse_container_outside_shape(&mut self) -> Result<(), RuntimeError> {
        let Some(at) = self.stack.len().checked_sub(2) else {
            return Ok(());
        };
        let refusal = self.stack[at]
            .with_deref(|array| outside_fixed(array.descalarize(), &self.stack[at + 1], 1));
        if let Some(refusal) = refusal {
            return Err(refusal);
        }
        if !self.stack[at].with_deref(|array| is_shaped(array.descalarize())) {
            return Ok(());
        }
        let array = self.stack[at].deref_container().descalarize().clone();
        let index = self.stack[at + 1].clone();
        self.shaped_subscript(&array, &[index])?;
        Ok(())
    }

    /// What the variable `var_name` of a multi-index store holds: its entry in
    /// the env, or the slot of a frame that has it there only (a variable a
    /// closure captured). `Nil` when there is neither.
    // Cost: O(1) amortized.
    pub(super) fn subscripted_variable(
        &self,
        code: &CompiledCode,
        var_name: &str,
        target_slot: Option<u32>,
    ) -> Value {
        self.env()
            .get(var_name)
            .cloned()
            .or_else(|| self.resolved_local(code, target_slot, var_name))
            .unwrap_or(Value::NIL)
    }
}
