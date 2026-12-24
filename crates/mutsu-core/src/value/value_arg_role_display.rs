//! Display names of roles parameterized with values.
//!
//! `R[4]` and `R[5]` are different types, so each registers under a name that
//! spells its value. rakudo names both after the argument's type (`R[Int]`).
//! This table maps the registered name to that one for the display layer
//! ([`super::user_facing_type_name`]), which sees the name alone and cannot
//! tell the value `a` of `R["a"]` from a type `a`. It is process-global for
//! the reason `enum_display.rs` is.

use super::{Value, ValueView, types};
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{OnceLock, RwLock};

/// Set once the first entry is recorded, so a program with no such role pays
/// one load per rendered type name.
static ANY_ENTRY: AtomicBool = AtomicBool::new(false);

fn table() -> &'static RwLock<HashMap<String, String>> {
    static TABLE: OnceLock<RwLock<HashMap<String, String>>> = OnceLock::new();
    TABLE.get_or_init(|| RwLock::new(HashMap::new()))
}

/// Whether `arg` is named by its own spelling: a type, or a named argument,
/// which the display leaves out.
// Cost: O(a), a = the nested role arguments of `arg`.
fn names_itself(arg: &Value) -> bool {
    match arg.view() {
        ValueView::Package(_) | ValueView::Pair(..) | ValueView::ValuePair(..) => true,
        ValueView::ParametricRole { type_args, .. } => type_args.iter().all(names_itself),
        _ => false,
    }
}

/// Record how the role `base[args]`, registered as `registered`, displays.
// Cost: O(a), a = arguments; a hash insert when one of them is a value.
pub fn note_value_arg_role(registered: &str, base: &str, args: &[Value]) {
    if args.iter().all(names_itself) {
        return;
    }
    let shown = types::parametric_role_display_name(base, args);
    if shown == registered {
        return;
    }
    if let Ok(mut names) = table().write() {
        names.insert(registered.to_string(), shown);
        ANY_ENTRY.store(true, Ordering::Release);
    }
}

/// The display name of the role registered as `registered`, when it was
/// parameterized with a value.
// Cost: O(n), n = length of the name, once any such role exists; else O(1).
pub fn value_arg_role_display_name(registered: &str) -> Option<String> {
    if !ANY_ENTRY.load(Ordering::Acquire) || !registered.contains('[') {
        return None;
    }
    table().read().ok()?.get(registered).cloned()
}
