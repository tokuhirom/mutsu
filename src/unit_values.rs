//! The runtime's view of the units `unit_source_text` keeps (ADR-21905
//! slice 8): the syntax side holds `$*CU` trees as items and check code as
//! host objects; the runtime reads and writes them as values here.

use crate::ast::HostValue;
use crate::rakuast::Item;
use crate::unit_source_text as units;
use crate::value::{HostValueExt, ItemValueExt, Value, ValueView};

/// [`units::add_check_code`] for runtime values.
// Cost: O(1) amortized.
pub(crate) fn add_check_code(cu: Value, code: Value) {
    units::add_check_code(Item::from_value(cu), HostValue::new(code));
}

/// [`units::check_phasers_list`] as a runtime list.
// Cost: O(1) amortized.
pub(crate) fn check_phasers_list() -> Option<Value> {
    units::check_phasers_list(|| HostValue::new(Value::vm_array(Vec::new())))
        .map(HostValue::into_value)
}

/// The innermost unit's check code, each closure with the `CompUnit` it was
/// queued for: the `add-check-code` closures (last queued first), then the
/// closures pushed onto `$!check-phasers` (last pushed first).
// Cost: O(c), c = queued closures.
pub(crate) fn take_check_code() -> Vec<(Value, Value)> {
    let queues = units::take_check_code();
    let mut out: Vec<(Value, Value)> = queues
        .queued
        .into_iter()
        .map(|(code, cu)| (code.into_value(), cu.to_value()))
        .collect();
    if let Some((list, cu)) = queues.phasers
        && let ValueView::Array(data, _) = list.value().view()
    {
        let cu = cu.to_value();
        out.extend(
            data.as_slice()
                .iter()
                .rev()
                .map(|closure| (closure.clone(), cu.clone())),
        );
    }
    out
}

/// [`units::with_active_cu`] handed the `$*CU` value.
// Cost: O(1) plus `f`.
pub(crate) fn with_active_cu<T>(f: impl FnOnce(&Value) -> Option<T>) -> Option<T> {
    units::with_active_cu(|cu| f(&cu.to_value()))
}

/// [`units::set_unit_tree`] for a runtime tree.
// Cost: O(1).
pub(crate) fn set_unit_tree(tree: Value) {
    units::set_unit_tree(Item::from_value(tree));
}

/// [`units::parse_time_cu`] as a value.
// Cost: O(1).
pub(crate) fn parse_time_cu() -> Option<Value> {
    units::parse_time_cu().map(|cu| cu.to_value())
}

/// [`units::compile_time_cu`] as a value.
// Cost: as [`units::compile_time_cu`].
pub(crate) fn compile_time_cu(
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
) -> Option<Value> {
    units::compile_time_cu(imported, imported_type).map(|cu| cu.to_value())
}

/// [`units::rewritten_cu`] as a value.
// Cost: as [`units::rewritten_cu`].
pub(crate) fn rewritten_cu() -> Option<Value> {
    units::rewritten_cu().map(|cu| cu.to_value())
}

/// [`units::take_module_restart`] as a value.
// Cost: O(1).
pub(crate) fn take_module_restart() -> Option<Value> {
    units::take_module_restart().map(|tree| tree.to_value())
}

/// [`units::publish_late_imports`] for the `CompUnit` values the queued check
/// code was handed.
// Cost: as [`units::publish_late_imports`].
pub(crate) fn publish_late_imports<'a>(
    cus: impl Iterator<Item = &'a Value>,
    imported: &dyn Fn(&str) -> bool,
) {
    let cus: Vec<Item> = cus.map(Item::from_value).collect();
    units::publish_late_imports(cus.iter(), imported);
}
