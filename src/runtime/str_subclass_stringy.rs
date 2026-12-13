//! `.Stringy` of an instance of a user subclass of `Str` (#11026).
//!
//! `class MyStr is Str {}; MyStr.new(value => "q")` is an ordinary instance
//! whose string lives in the reserved `__mutsu_str_value` attribute
//! (`runtime::seed_native_subclass_payloads`). Rakudo's `Str.Stringy` returns
//! `self` — the instance already *is* a `Str` — so a subclass that declares
//! its own `Str` but no `Stringy` still renders its *payload* wherever a
//! string context asks for `.Stringy`: interpolation and an explicit
//! `.Stringy`. The native `Str` operators (infix `~`, `eq`, `join`) read the
//! payload even past a user `Stringy`, and only paths that call `.Str` itself
//! (prefix `~`, `.Str`) reach a user `Str`. This is the mirror image of an `Int`/`Num`
//! subclass, whose `Numeric.Stringy` is `self.Str` (#10992).

use crate::value::RuntimeError;
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

/// The string payload of a `Str`-subclass instance, `None` for any other
/// value. The native `Str` operators (infix `~`, `eq`, `join`) read it
/// directly, whatever `Str`/`Stringy` the subclass declares.
// Cost: O(1) — one attribute lookup.
pub(crate) fn str_subclass_payload(value: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return None;
    };
    // Symbol-keyed: a string key re-interns the name per call (#19520).
    attributes
        .as_map()
        .get(crate::sym!("__mutsu_str_value"))
        .cloned()
}

/// The `Str` a role mixed into a string (`"foo" but R`) wraps. Such a value
/// already is a `Str`, so the native string operators (`~`, `eq`, ...) read
/// this payload past any `Str`/`Stringy` the role declares, as they do for a
/// `Str` subclass; interpolation honours only a declared `Stringy`.
// Cost: O(1).
pub(crate) fn str_mixin_payload(value: &Value) -> Option<Value> {
    let ValueView::Mixin(inner, _) = value.view() else {
        return None;
    };
    matches!(inner.view(), ValueView::Str(_)).then(|| Value::clone(inner))
}

/// What a user `Str`/`Stringy` answered, unboxed to the native string a string
/// context (`~`, interpolation inside text, `join`, `print`, `IO.add`) needs.
/// Rakudo unboxes the answer with `nqp::unbox_s`, so an answer that is an
/// object with no string payload (`method Str { self }`) dies instead of
/// stringifying silently (#15117). A `Str`, a `Str` subclass or mixin and every
/// value that is not a plain object unbox as before.
// Cost: O(n) in the length of the string, O(1) for the refusal.
pub(crate) fn unbox_str_answer(answer: &Value) -> Result<String, RuntimeError> {
    if let ValueView::Instance { class_name, .. } = answer.view()
        && str_subclass_payload(answer).is_none()
        && !answer.is_match_instance()
    {
        return Err(RuntimeError::new(format!(
            "This type cannot unbox to a native string: P6opaque, {}",
            class_name.resolve()
        )));
    }
    Ok(answer.to_string_value())
}

impl Interpreter {
    /// The string payload a `Str`-subclass instance answers `.Stringy` with,
    /// when its class does not declare its own `Stringy`; `None` for any
    /// other value.
    // Cost: O(1) — one attribute lookup and one user-method probe.
    pub(crate) fn str_subclass_stringy_payload(&mut self, value: &Value) -> Option<Value> {
        let payload = str_subclass_payload(value)?;
        let ValueView::Instance { class_name, .. } = value.view() else {
            return None;
        };
        if self.has_user_method(&class_name.resolve(), "Stringy") {
            return None;
        }
        Some(payload)
    }
}
