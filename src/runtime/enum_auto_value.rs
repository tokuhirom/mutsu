//! How an enum declaration numbers its values: an explicit value is the
//! variant's own, and a variant without one takes the `.succ` of the value
//! before it (0 for the first). Shared by the run-time registration
//! (`register_enum_decl`) and the parse-time one of a `my enum`
//! (`register_parse_lexical_enum`), so both give an enum the same values
//! (ADR-20414).

use crate::value::{EnumValue, Value, ValueView};

/// The running state of an enum's value numbering.
#[derive(Default)]
pub(crate) struct EnumAutoValues {
    last: Option<Value>,
}

impl EnumAutoValues {
    /// The value of a variant that gives no value of its own. `succ` answers
    /// for a value without a native successor (a `Date`, a user's object).
    // Cost: O(|s|) after a string value, s = that value; O(1) otherwise, plus
    // one `succ` call for an object.
    pub(crate) fn auto<E>(
        &mut self,
        succ: impl FnOnce(&Value) -> Result<Value, E>,
    ) -> Result<EnumValue, E> {
        let value = match &self.last {
            None => Value::int(0),
            Some(last) => match crate::builtins::value_succ(last) {
                Some(next) => next,
                None => succ(last)?,
            },
        };
        self.last = Some(value.clone());
        Ok(Self::plain(&value).unwrap_or_else(|| EnumValue::Generic(Box::new(value))))
    }

    /// The value of a variant that gives `value` (evaluated already), when it
    /// is an integer, a `Bool` or a string; `None` for any other value, which
    /// the caller keeps as a generic one.
    // Cost: O(|s|) for a string `s`; O(1) otherwise.
    pub(crate) fn given(&mut self, value: &Value) -> Option<EnumValue> {
        let plain = Self::plain(value);
        self.last = Some(match &plain {
            Some(EnumValue::Int(i)) => Value::int(*i),
            _ => value.clone(),
        });
        plain
    }

    // Cost: O(|s|) for a string `s`; O(1) otherwise.
    fn plain(value: &Value) -> Option<EnumValue> {
        match value.view() {
            ValueView::Int(i) => Some(EnumValue::Int(i)),
            ValueView::Bool(b) => Some(EnumValue::Int(i64::from(b))),
            ValueView::Str(s) => Some(EnumValue::Str(s.to_string())),
            _ => None,
        }
    }
}
