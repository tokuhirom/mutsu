//! The `-M` `use` statements a program's `$*CU` leaves out (#21119).

use super::{UNITS, Value, active_index};
use crate::value::ItemValueExt;

/// The innermost unit (the program) begins with `count` `use` statements
/// the command line wrote for `-M` (#21119).
// Cost: O(1).
pub(crate) fn set_cli_uses(count: usize) {
    UNITS.with(|units| {
        if let Some(unit) = units.borrow_mut().last_mut() {
            unit.cli_uses = count;
        }
    });
}

/// `full`, the active unit's freshly built `$*CU`, without the `use`
/// statements the command line wrote for `-M`, which the unit keeps aside.
// Cost: O(s), s = the unit's top-level statements; O(1) without `-M`.
pub(crate) fn strip_cli_uses(full: Value) -> Value {
    let count = UNITS.with(|units| {
        let units = units.borrow();
        active_index(&units)
            .and_then(|i| units.get(i))
            .map_or(0, |unit| unit.cli_uses)
    });
    let Some((stripped, uses)) = crate::rakuast::cli_uses::split_leading_uses(
        &crate::rakuast::Item::from_value(&full),
        count,
    ) else {
        return full;
    };
    UNITS.with(|units| {
        let mut units = units.borrow_mut();
        if let Some(unit) = active_index(&units).and_then(|i| units.get_mut(i)) {
            unit.cli_use_statements = crate::rakuast::Item::to_values(&uses);
        }
    });
    stripped.to_value()
}
