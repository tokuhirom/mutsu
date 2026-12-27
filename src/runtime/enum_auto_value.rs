//! How an enum declaration numbers its values: an explicit value is the
//! variant's own, and a variant without one takes the successor of the value
//! before it (`.succ`: `1`, `2`; `"az"`, `"ba"`; `1.5`, `2.5`), the first
//! one 0. Shared by the run-time registration (`register_enum_decl`)
//! and the parse-time one of a `my enum` (`register_parse_lexical_enum`),
//! so both give an enum the same values (ADR-20414).

use crate::value::{EnumValue, RuntimeError, Value, ValueView};

/// The running state of an enum's value numbering.
#[derive(Default)]
pub(crate) struct EnumAutoValues {
    /// The value of the variant before, once there is one.
    last: Option<Value>,
    /// The type of the first value, which the others have too.
    first_type: Option<String>,
}

impl EnumAutoValues {
    /// The value of a variant that gives no value of its own. `Err` with the
    /// value before it when that is of a type whose `.succ` is a method to
    /// call (a `Date`), or that has none: the caller calls it and passes the
    /// answer to [`Self::given`].
    // Cost: O(|s|) after a string value, s = that value; O(1) otherwise.
    pub(crate) fn auto(&mut self) -> Result<EnumValue, Value> {
        let value = match &self.last {
            None => Value::int(0),
            Some(last) => crate::builtins::arith::value_succ(last).ok_or_else(|| last.clone())?,
        };
        Ok(self.given(value))
    }

    /// The value of a variant that gives `value` (evaluated already).
    // Cost: O(|s|) for a string `s`; O(1) otherwise.
    pub(crate) fn given(&mut self, value: Value) -> EnumValue {
        let stored = match value.view() {
            ValueView::Int(i) => EnumValue::Int(i),
            ValueView::Str(s) => EnumValue::Str(s.to_string()),
            _ => EnumValue::Generic(Box::new(value.clone())),
        };
        self.last = Some(value);
        stored
    }

    /// Refuse the value given last, that of `variant` of the enum `name`, when
    /// it is not of the first value's type.
    // Cost: O(1); a refused value is rendered.
    pub(crate) fn check_type(&mut self, name: &str, variant: &str) -> Result<(), RuntimeError> {
        let Some(last) = &self.last else {
            return Ok(());
        };
        let got = match last.view() {
            ValueView::Array(_, kind) if !kind.is_real_array() => "List".to_string(),
            _ => crate::value::what_type_name(last),
        };
        let Some(first) = &self.first_type else {
            self.first_type = Some(got);
            return Ok(());
        };
        if got == *first {
            return Ok(());
        }
        // A `Bool` is an `Int`, but cannot be made one of the enum's values.
        if first == "Int" && got == "Bool" {
            return Err(RuntimeError::new(format!(
                "Incompatible MROs in P6opaque rebless for types Bool and {name}"
            )));
        }
        Err(RuntimeError::new(format!(
            "Type check failed in enum {name}::{variant} definition; expected {first} but got {got} ({})",
            crate::value::raku_repr::raku_value(last)
        )))
    }
}
