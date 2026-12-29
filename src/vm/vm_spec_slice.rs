//! `@a[0, 1]`, `@a[1 .. 3]` and `@a[1 .. *]` in a compiled body (ADR-22989),
//! where the next op uses the slice up: a `my @b`, a `my ($x, $y)`, a `[+]`, or
//! a method that only reads it.
//!
//! The slice the frame makes holds the elements' containers. Those next ops
//! read them, so the List made here holds the values.

use super::vm_spec_body::SOp;
use super::vm_spec_loop_source::plain_array_source;
use super::vm_spec_stack::SpecStack;
use super::*;

/// The most elements one slice copies: a longer one runs in the frame, which
/// polls.
const MAX_SLICE: usize = 4096;

/// The `Slice` for the subscript at body op `at`, if what follows only reads
/// its value.
// Cost: O(k), k = the body's variables.
pub(super) fn slice_op(body: &CompiledCode, at: usize, arrays: &[u32]) -> Option<SOp> {
    let recv = match body.ops.get(at)? {
        OpCode::Index {
            is_positional: true,
        } => false,
        OpCode::IndexInvocantRef {
            is_positional: true,
            vivify: false,
            cell: false,
            ..
        } => true,
        _ => return None,
    };
    let reads = match body.ops.get(at + 1)? {
        OpCode::SetLocalDecl {
            slot,
            typechecked: false,
            ..
        } => arrays.contains(slot),
        OpCode::ContainerizePair => list_assign_rhs_call(body, at + 2),
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            ..
        } => {
            let name = body.const_sym(*name_idx);
            [
                crate::sym!("sum"),
                crate::sym!("elems"),
                crate::sym!("max"),
                crate::sym!("min"),
                crate::sym!("join"),
            ]
            .contains(&name)
        }
        _ => super::vm_spec_reduce::reduce_shape(body, at + 1).is_some(),
    };
    reads.then_some(SOp::Slice { recv })
}

/// Whether body op `at` is the call that hands the one list of a
/// `my ($a, $b) = LIST` on (`OpCode::ListAssignRhs` as a call).
// Cost: O(1).
pub(super) fn list_assign_rhs_call(body: &CompiledCode, at: usize) -> bool {
    matches!(
        body.ops.get(at),
        Some(OpCode::CallFunc { name_idx, arity: 1, .. })
            if body.const_sym(*name_idx) == crate::sym!("__mutsu_list_assign_rhs")
    )
}

/// The positions `index` selects from `len` elements, when all of them are
/// there and in order from a first one.
// Cost: O(1).
fn span(index: &Value, len: usize) -> Option<std::ops::Range<usize>> {
    let (from, to) = match index.view() {
        ValueView::Range(a, b) if b != i64::MAX => (a, usize::try_from(b.checked_add(1)?).ok()?),
        ValueView::Range(a, _) => (a, len),
        ValueView::RangeExcl(a, b) if b != i64::MAX => (a, usize::try_from(b).ok()?),
        ValueView::GenericRange {
            start,
            end,
            excl_start: false,
            ..
        } if matches!(end.view(), ValueView::Whatever)
            || end.as_num().is_some_and(|f| f == f64::INFINITY) =>
        {
            (start.as_int()?, len)
        }
        _ => return None,
    };
    let from = usize::try_from(from).ok()?;
    (from <= to && to <= len && to - from <= MAX_SLICE).then_some(from..to)
}

/// The value of an element that every reader of the slice takes as it is.
// Cost: O(1).
fn element(item: &Value) -> Option<Value> {
    let v = item.deref_container();
    (super::vm_spec_exec_nested::plain_element(&v) && v.plain_instance_class().is_none())
        .then_some(v)
}

impl Interpreter {
    /// `SOp::Slice`: the list below and the positions on top of `stack`
    /// replaced by the elements. One position is an ordinary subscript.
    // Cost: O(k), k = the positions.
    #[inline(never)]
    pub(super) fn spec_slice(&self, recv: bool, stack: &mut SpecStack) -> Option<()> {
        if recv && crate::runtime::raw_invocant::any_raw_invocant_method_possible() {
            return None;
        }
        let [target, index] = stack.top(2)? else {
            return None;
        };
        let v = match self.spec_index(target, index, true) {
            Some(v) => v,
            None => self.spec_slice_of(target, index)?,
        };
        stack.pop()?;
        stack.set_top(v)
    }

    // Cost: O(k), k = the positions.
    fn spec_slice_of(&self, target: &Value, index: &Value) -> Option<Value> {
        if self.dispatch.skip_postcircumfix_overload
            || self.user_subscript_routine_may_answer(true)
            || !plain_array_source(target)
        {
            return None;
        }
        let snapshot = crate::value::container_read::shared_snapshot(target);
        let ValueView::Array(items, _) = snapshot.as_ref().unwrap_or(target).view() else {
            return None;
        };
        let out: Vec<Value> = if let ValueView::Array(at, ArrayKind::List) = index.view() {
            if at.is_lazy() || at.composition.is_composed() || at.len() > MAX_SLICE {
                return None;
            }
            at.iter()
                .map(|i| element(items.get(usize::try_from(i.as_int()?).ok()?)?))
                .collect::<Option<_>>()?
        } else {
            let span = span(index, items.len())?;
            items
                .get(span)?
                .iter()
                .map(element)
                .collect::<Option<_>>()?
        };
        Some(Value::array(out))
    }
}
