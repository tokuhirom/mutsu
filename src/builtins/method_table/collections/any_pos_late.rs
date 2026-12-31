//! Late rows of `Any`'s positional protocol (ADR-11276 §9.138): `AT-POS`,
//! `EXISTS-POS`, `ASSIGN-POS`, `BIND-POS` and `DELETE-POS` with several
//! indices (Rakudo's `**@indices` candidates), a shaped array's bounds and a
//! native array's refusals.
//!
//! Each is `OWNER_ONLY`, reached only by `call_method_with_values`' walk of a
//! list's or array's MRO for a late row, after the subscript rows declined.
//! A named argument the method does not declare was stripped before; one that
//! is left counts as an index, as it always did. `EXISTS-POS` also answers a
//! `Match`'s positional capture, from `dispatch_method_by_name_3`'s walk
//! (§9.139).

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::runtime::element_nil_reset::StoredLeaf;
use crate::runtime::methods_array_pos_rows::ArrayPosMethod;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

const LATE: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::ANY_NAMED)
    .or(RowFlags::JUNCTION_ARGS);

/// `AT-POS` and `EXISTS-POS` declare no named argument: one the call passes
/// is swallowed by the implicit `*%_`, never counted as an index
/// (`(1, 2, 3).AT-POS("a", :zzz)` dies on the "a" index, as in Rakudo).
const LATE_READ: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::JUNCTION_ARGS);

macro_rules! late {
    ($name:literal, $arity:literal, $handler:ident) => {
        late!($name, $arity, LATE, $handler)
    };
    ($name:literal, $arity:literal, $flags:expr, $handler:ident) => {
        MethodRow {
            owner: "Any",
            name: $name,
            arity: $arity,
            handler: Handler::Interp($handler),
            flags: $flags,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    late!("AT-POS", 1, LATE_READ, at_pos),
    late!("EXISTS-POS", 1, LATE_READ, exists_pos),
    late!("ASSIGN-POS", 2, assign_pos),
    late!("BIND-POS", 2, bind_pos),
    late!("DELETE-POS", 0, delete_pos),
];

/// The call's arguments, a named one left over counted as an index.
// Cost: O(a), a = arguments of the call.
fn indices(args: &[Value], named: Named<'_>) -> Vec<Value> {
    let mut all = Vec::with_capacity(args.len() + named.pairs().len());
    all.extend(args.iter().cloned());
    all.extend(named.pairs().iter().cloned());
    all
}

macro_rules! handler {
    ($fn:ident, $method:expr) => {
        // Cost: O(d), d = indices of the call or dimensions of a shaped invocant.
        fn $fn(_: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
            crate::runtime::methods_array_pos_rows::array_pos_late(
                t,
                $method,
                &indices(args, named),
            )
        }
    };
}

// Cost: O(d), d = indices of the call or dimensions of a shaped invocant.
fn at_pos(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    let all = indices(args, named);
    if let Some(answer) = asked_of_an_object_below(i, t, "AT-POS", &all) {
        return Some(answer);
    }
    crate::runtime::methods_array_pos_rows::array_pos_late(t, ArrayPosMethod::At, &all)
}

/// `@a.AT-POS(0, 1)` where row 0 is an object or a `Seq`: that row's own
/// method answers for the indices that are left. `None` when every row on
/// the way is a plain list.
// Cost: O(d), d = indices of the call, and the row's own method.
fn asked_of_an_object_below(
    i: &mut Interpreter,
    target: &Value,
    method: &str,
    indices: &[Value],
) -> Answer {
    let mut row = target.clone();
    for (depth, index) in indices.iter().enumerate() {
        if depth > 0 && matches!(row.view(), ValueView::Instance { .. } | ValueView::Seq(_)) {
            return Some(i.call_method_with_values(row, method, indices[depth..].to_vec()));
        }
        let ValueView::Array(items, _) = row.view() else {
            return None;
        };
        let below = items.get(crate::runtime::methods::pos_index(index)?)?;
        let below = below.deref_container().descalarize().clone();
        row = below;
    }
    None
}
// Cost: O(d), d = indices of the call or dimensions of a shaped invocant.
fn exists_pos(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    let all = indices(args, named);
    if let Some(answer) = asked_of_an_object_below(i, t, "EXISTS-POS", &all) {
        return Some(answer);
    }
    crate::runtime::methods_array_pos_rows::array_pos_late(t, ArrayPosMethod::Exists, &all).or_else(
        || match all.as_slice() {
            // A `Match`'s positional capture (`dispatch_method_by_name_3`, §9.139).
            [_] => i.dispatch_match_exists_pos(t, &all),
            _ => None,
        },
    )
}
// Cost: O(d), d = indices of the call or dimensions of a shaped invocant.
fn assign_pos(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    let mut all = indices(args, named);
    // A `Nil` for one element of a nested array: what its row resets it to.
    if all.len() >= 3 && all.last().is_some_and(Value::is_nil) {
        let value = all.pop().unwrap_or(Value::NIL);
        let shaped = crate::runtime::utils::is_shaped_array(t);
        let stored = match all.split_last() {
            Some((key, path)) if !shaped => {
                let row = crate::runtime::methods::multidim_at_pos(t, path);
                let row = row.deref_container().descalarize().clone();
                if row.is_nil() || matches!(row.view(), ValueView::Package(_)) {
                    Ok(Value::package(crate::symbol::wk::any()))
                } else {
                    i.leaf_store_value(&row, StoredLeaf::At(key), value)
                }
            }
            _ => i.leaf_store_value(t, StoredLeaf::Shaped, value),
        };
        match stored {
            Ok(value) => all.push(value),
            Err(err) => return Some(Err(err)),
        }
    }
    crate::runtime::methods_array_pos_rows::array_pos_late(t, ArrayPosMethod::Assign, &all)
}
// Cost: O(d), d = indices of the call or dimensions of a shaped invocant, plus
// a type check for a typed array.
fn bind_pos(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    // An element type refuses the bind, as it does `@a[0] := "x"`.
    if let [_, value] = args
        && !crate::builtins::method_table::is_native_array(t)
        && let Err(refusal) = i.check_bound_element(t, value)
    {
        return Some(Err(refusal));
    }
    let all = indices(args, named);
    let bound =
        crate::runtime::methods_array_pos_rows::array_pos_late(t, ArrayPosMethod::Bind, &all);
    if let Some(Ok(value)) = &bound
        && let Err(error) = i.settle_self_bound_element(value)
    {
        return Some(Err(error));
    }
    bound
}
handler!(delete_pos, ArrayPosMethod::Delete);
