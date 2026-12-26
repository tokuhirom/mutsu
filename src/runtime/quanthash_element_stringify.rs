//! Stringifying a `Set`/`Bag`/`Mix` whose elements define their own `Str`/`gist`.
//!
//! The pure renderers (`Value::to_string_value`, `setbagmix_gist_named`)
//! cannot call a method, so an `Instance` element printed as `F<16>`.
//! Rakudo's `Setty.Str` calls each element's `Str`, and `Baggy.Str`,
//! `Mixy.Str` and every `.gist` call each element's `gist`.
//!
//! The object elements are rendered by what their class dispatches, and the
//! layout is the pure renderers' own (`value::quanthash_render`), handed those
//! texts per element. The quant hash is not rebuilt around the strings: two
//! distinct elements that render alike would merge into one weighted entry.

use crate::value::{RuntimeError, Value, ValueView};

/// Whether a store key's element object has a user-definable stringifier: an
/// object, or a `Pair` holding one (`mix(E.new => 0.5)` keeps the pair as its
/// element, and `Pair.gist` renders the key and value through their own;
/// `Pair.Str` calls its key's and value's own `Str`, #21221, which also
/// reaches an object inside a list value or further down a Pair chain).
fn is_object_element(v: &Value) -> bool {
    match v.view() {
        ValueView::Instance { .. }
        | ValueView::Mixin(..)
        | ValueView::Sub(_)
        | ValueView::Routine { .. } => true,
        ValueView::Pair(_, value) => {
            is_object_element(value) || crate::Interpreter::list_str_needs_interpreter(v)
        }
        ValueView::ValuePair(key, value) => {
            is_object_element(key)
                || is_object_element(value)
                || crate::Interpreter::list_str_needs_interpreter(v)
        }
        _ => false,
    }
}

impl crate::Interpreter {
    /// Whether this value is a quant hash holding an `Instance`/`Mixin` element.
    // Cost: O(n), n = elements; allocation-free after the tag probe.
    pub(crate) fn quanthash_needs_element_dispatch(value: &Value) -> bool {
        match value.view() {
            ValueView::Set(s, _) => {
                s.original_keys.is_some() && s.iter().any(|k| is_object_element(&s.typed_key(k)))
            }
            ValueView::Bag(b, _) => {
                b.original_keys.is_some() && b.keys().any(|k| is_object_element(&b.typed_key(k)))
            }
            ValueView::Mix(m, _) => {
                m.original_keys.is_some() && m.keys().any(|k| is_object_element(&m.typed_key(k)))
            }
            _ => false,
        }
    }

    /// The method Rakudo calls on each element when `method` (`Str`/`Stringy`
    /// or `gist`) renders this quant hash: `Setty.Str` uses `Str`, the rest `gist`.
    fn quanthash_element_method(value: &Value, method: &str) -> &'static str {
        if matches!(value.view(), ValueView::Set(..)) && method != "gist" {
            "Str"
        } else {
            "gist"
        }
    }

    /// The `Str`/`Stringy` or `gist` text of a quant hash, each object element
    /// rendered by what its class's `Str`/`gist` dispatches and every other
    /// element by its own text. A value that needs no dispatch is returned
    /// unchanged. The layout is the pure renderers' (`value::quanthash_render`),
    /// so two distinct elements that render alike stay two entries.
    // Cost: O(n log n), n = elements, plus one method call per object element.
    pub(crate) fn resolve_quanthash_element_stringifiers(
        &mut self,
        value: &Value,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        self.resolve_quanthash_element_stringifiers_named(value, method, None)
    }

    /// [`Self::resolve_quanthash_element_stringifiers`] with the `gist` naming
    /// `type_override` instead of the quant hash's own type: a `but`-mixed one
    /// names its composed type (`Set+{R}(e-gist)`).
    // Cost: as `resolve_quanthash_element_stringifiers`.
    pub(crate) fn resolve_quanthash_element_stringifiers_named(
        &mut self,
        value: &Value,
        method: &str,
        type_override: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        if !Self::quanthash_needs_element_dispatch(value) {
            return Ok(value.clone());
        }
        let call = Self::quanthash_element_method(value, method);
        let mut rendered: std::collections::HashMap<String, String> =
            std::collections::HashMap::new();
        let elements: Vec<(String, Value)> = match value.view() {
            ValueView::Set(s, _) => s.iter().map(|k| (k.clone(), s.typed_key(k))).collect(),
            ValueView::Bag(b, _) => b.keys().map(|k| (k.clone(), b.typed_key(k))).collect(),
            ValueView::Mix(m, _) => m.keys().map(|k| (k.clone(), m.typed_key(k))).collect(),
            _ => Vec::new(),
        };
        for (key, typed) in elements {
            if is_object_element(&typed) {
                let s = self.call_method_with_values_unviewed(typed, call, vec![])?;
                rendered.insert(key, s.to_string_value());
            }
        }
        let text = if method == "gist" {
            crate::value::quanthash_render::quanthash_gist_with(value, type_override, &mut |k, v| {
                rendered
                    .get(k)
                    .cloned()
                    .unwrap_or_else(|| crate::value::gist::gist_value(v))
            })
        } else {
            let default = crate::value::quanthash_render::default_str_elem(value);
            crate::value::quanthash_render::quanthash_str_with(value, &mut |k, v| {
                rendered.get(k).cloned().unwrap_or_else(|| default(k, v))
            })
        };
        Ok(text.map_or_else(|| value.clone(), Value::str))
    }
}
