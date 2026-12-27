//! The methods of `Date`, `DateTime`, `Instant` and `Duration` on their type
//! objects (#23634, #23740).
//!
//! Rakudo reads an attribute there (`Date.year`), refuses the invocant of a
//! `:D` method (`Date.day-of-week`) or finds no `multi` candidate
//! (`Date.later`), and each dies in its own words. Measured against rakudo
//! v2026.11.

use crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// The methods that read an attribute of either type.
const READERS: &[&str] = &[
    "year",
    "month",
    "day",
    "week",
    "week-year",
    "week-number",
    "day-of-month",
    "day-of-year",
    "weekday-of-month",
    "yyyy-mm-dd",
    "dd-mm-yyyy",
    "mm-dd-yyyy",
    "daycount",
    "formatter",
];

/// Those of `DateTime` alone.
const DATETIME_READERS: &[&str] = &["hour", "minute", "second", "timezone"];

/// [`refusal`] for `Instant` and `Duration`.
// Cost: O(1).
fn moment_refusal(core: &str, type_name: &str, method: &str) -> Option<RuntimeError> {
    match (core, method) {
        (_, "to-nanos") | ("Instant", "tai" | "to-posix") => {
            Some(crate::runtime::undefined_numeric::no_attributes(type_name))
        }
        ("Instant", "Date") | ("Duration", "tai") => Some(
            crate::runtime::undefined_numeric::wants_defined(core, type_name, method),
        ),
        _ => None,
    }
}

/// What `method` dies with on the type object `type_name`, a `Date` or a
/// `DateTime` whose class is `core`. `None` for a method that answers, or
/// that the type does not have.
// Cost: O(1), a scan of constant lists.
pub(crate) fn refusal(
    core: &str,
    type_name: &str,
    method: &str,
    arity: usize,
) -> Option<RuntimeError> {
    let is_datetime = match core {
        "DateTime" => true,
        "Date" => false,
        "Instant" | "Duration" => return moment_refusal(core, type_name, method),
        _ => return None,
    };
    // The one that takes a year instead.
    if method == "days-in-year" && arity > 0 {
        return None;
    }
    if READERS.contains(&method) || (is_datetime && DATETIME_READERS.contains(&method)) {
        return Some(crate::runtime::undefined_numeric::no_attributes(type_name));
    }
    let owner = match method {
        "days-in-month" | "later" | "earlier" => {
            return Some(make_multi_no_match_error_detailed(
                method, type_name, false, "", &[],
            ));
        }
        "day-of-week" | "is-leap-year" => "Dateish",
        "truncated-to" if arity > 0 => core,
        "in-timezone" if is_datetime && arity > 0 => core,
        "local" if is_datetime => core,
        _ => return None,
    };
    Some(crate::runtime::undefined_numeric::wants_defined(
        owner, type_name, method,
    ))
}

impl Interpreter {
    /// What a method of `Date` or `DateTime` dies with on the type object of
    /// a user class that inherits it. `None` for any other call, or when the
    /// class declares the method itself.
    // Cost: O(1) unless `target` is a type object and `method` one of these
    // names; then O(d), d = the class's MRO depth.
    pub(crate) fn inherited_temporal_refusal(
        &mut self,
        target: &Value,
        method: &str,
        arity: usize,
    ) -> Option<RuntimeError> {
        let ValueView::Package(name) = target.view() else {
            return None;
        };
        refusal("DateTime", "", method, arity)?;
        let name = name.resolve();
        if !self.types.registry().classes.contains_key(name.as_str())
            || self.has_user_method_including_role(&name, method)
        {
            return None;
        }
        let shown = crate::value::user_facing_type_name(&name).to_string();
        self.types
            .class_mro(&name)
            .iter()
            .find_map(|class| refusal(class.as_str(), &shown, method, arity))
    }
}
