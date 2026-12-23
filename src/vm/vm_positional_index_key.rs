//! Normalizing a positional subscript before it is carried as a key string.
use super::*;

/// A positional subscript that is a `Bool`, a non-integer real or a
/// numeric enum value names the element its `Int` does (`@a[True]` is
/// `@a[1]`, `@a[1.7]` is `@a[1]`, `@a[B]` of `enum <A B>` is `@a[1]`).
/// The chained element stores carry their keys as strings, where `"False"`,
/// `"1.7"` or `"B"` would name no element; every other index passes
/// unchanged.
// Cost: O(1).
pub(super) fn positional_index_as_int(index: Value) -> Value {
    match index.view() {
        ValueView::Bool(b) => Value::int(i64::from(b)),
        // `Inf` and `NaN` name no element and have no `Int`: they pass
        // unchanged, so the store's own check raises "Cannot convert Inf to
        // Int" instead of a wrapped `0` addressing a real slot.
        ValueView::Num(f) if !f.is_finite() => index,
        ValueView::Num(_) | ValueView::Rat(..) | ValueView::FatRat(..) => {
            Value::int(crate::runtime::to_int(&index))
        }
        ValueView::Enum { value, .. } => match value.as_index_i64() {
            Some(i) => Value::int(i),
            None => index,
        },
        _ => index,
    }
}

impl Interpreter {
    /// The positional subscript on top of the stack addresses an element of
    /// the variable `name_idx`: a string that is no number is refused before
    /// anything is stored (`$x["a"] = 1`, #23397). Only for a variable that
    /// holds an Array or List, or nothing yet; a user type's `AT-POS` takes the
    /// string as it is.
    // Cost: O(1) for any other subscript; else O(l), l = its length.
    pub(super) fn refuse_word_subscript_on_top(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let Some(ValueView::Str(word)) = self.stack.last().map(Value::view) else {
            return Ok(());
        };
        if crate::runtime::str_numeric::parse_raku_str_to_numeric(&word).is_some() {
            return Ok(());
        }
        let takes_int = |held: &Value| {
            held.with_deref(|held| match held.view() {
                ValueView::Array(..) | ValueView::Nil => true,
                ValueView::Package(name) => name == crate::sym!("Any"),
                _ => false,
            })
        };
        let refused = match slot.and_then(|slot| self.locals.get(slot as usize)) {
            Some(held) => takes_int(held),
            None => self
                .env()
                .get_sym(code.const_sym(name_idx))
                .is_none_or(takes_int),
        };
        if refused {
            return Err(crate::builtins::methods_0arg::str_numeric_error(&word));
        }
        Ok(())
    }
}
