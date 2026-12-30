//! Pure zero-argument calls on receivers resolved through an owner chain.

use super::{RowFlags, RowId, admits, invoke, owner_row, row};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Invoke the nearest registered zero-argument row through the common pure
/// entry. Selecting the row precedes invocation: an interpreter-only method
/// must decline rather than accidentally invoke a pure ancestor's method.
// Cost: O(o * k), o = owners, k = rows named method, plus the handler's own cost.
pub(crate) fn invoke_owner_pure(
    owners: &[&'static str],
    target: &Value,
    method: Symbol,
) -> Option<Result<Value, RuntimeError>> {
    invoke_selected(resolve_owner_row(owners, method)?, target)
}

/// Select the nearest row before invoking it; an interpreter row remains a
/// barrier even for a pure caller. The builtin table and owners are immutable.
// Cost: O(o * k), o = owners, k = rows named method.
pub(crate) fn resolve_owner_row(owners: &[&'static str], method: Symbol) -> Option<RowId> {
    // Owner chains are static tables: the address-keyed intern hashes no text.
    owners
        .iter()
        .find_map(|owner| owner_row(Symbol::intern_static(owner), method, 0))
}

/// Invoke a selected pure row with the same admission as an uncached lookup.
// Cost: O(1) plus the handler's own cost.
pub(crate) fn invoke_selected(id: RowId, target: &Value) -> Option<Result<Value, RuntimeError>> {
    let selected = row(id);
    if !selected.flags.contains(RowFlags::TYPE_OBJECT_OK)
        && let ValueView::Package(name) = target.view()
    {
        return selected.type_object_refusal(name.as_str()).map(Err);
    }
    if !admits(id, &[]) {
        return None;
    }
    invoke(id, target, &[])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_interpreter_row_does_not_fall_through_to_a_pure_ancestor() {
        let regex = Value::regex("a".to_owned());
        let owners = ["Regex", "Method", "Routine", "Block", "Code", "Any", "Mu"];
        assert!(invoke_owner_pure(&owners, &regex, crate::sym!("Str")).is_none());
    }

    #[test]
    fn code_rows_answer_the_pure_entry() {
        let regex = Value::regex("a".to_owned());
        assert!(matches!(
            super::super::code::pure_answer(&regex, crate::sym!("clone")),
            Some(Ok(value)) if value == regex
        ));
        // Its refusal shows the `.gist`, which is the interpreter's.
        assert!(super::super::code::pure_answer(&regex, crate::sym!("Capture")).is_none());
        assert!(super::super::code::pure_answer(&regex, crate::sym!("name")).is_none());
        assert!(super::super::code::pure_answer(&Value::int(3), crate::sym!("clone")).is_none());
    }

    #[test]
    fn a_definite_invocant_row_refuses_a_type_object() {
        let target = Value::package(crate::sym!("Int"));
        assert!(matches!(
            invoke_owner_pure(&["Int", "Cool"], &target, crate::sym!("lsb")),
            Some(Err(_))
        ));
    }
}
