//! The `Str` and `gist` text of a `Set`/`Bag`/`Mix` (and their mutable
//! `*Hash` forms), with the rendering of each element supplied by the caller.
//!
//! The pure renderers (`Value::to_string_value`, `gist::setbagmix_gist_named`)
//! render an element by its value's own text; the interpreter renders an
//! object element through the element class's `Str`/`gist`
//! (`runtime/quanthash_element_stringify.rs`). Both go through these
//! functions, so the layout (order, weights, the type wrapper) has one
//! implementation and two distinct elements stay two entries even when they
//! render alike (`bag(E.new, E.new).Str` is `e e`, not `e(2)`).

use super::{Value, ValueView};
use crate::value::with_quanthash_render_guard;
use num_bigint::BigInt;
use std::borrow::Cow;

/// The type name a quant hash shows: its own (`SetHash`), or the parameterized
/// type it was made as (`Set[Int]`). `None` for any other value.
// Cost: O(1), or O(t) for a parameterized one, t = chars of its type name.
pub fn quanthash_type_name(value: &Value) -> Option<Cow<'static, str>> {
    let (declared, plain) = match value.view() {
        ValueView::Set(s, mutable) => (
            s.declared_type.clone(),
            if mutable { "SetHash" } else { "Set" },
        ),
        ValueView::Bag(b, mutable) => (
            b.declared_type.clone(),
            if mutable { "BagHash" } else { "Bag" },
        ),
        ValueView::Mix(m, mutable) => (
            m.declared_type.clone(),
            if mutable { "MixHash" } else { "Mix" },
        ),
        _ => return None,
    };
    Some(match declared {
        Some(name) if names_parameterized(&name, plain) => {
            Cow::Owned(super::display::user_facing_type_name(&name).into_owned())
        }
        _ => Cow::Borrowed(plain),
    })
}

/// Whether `declared` is a parameterization of the type `plain` (`Set[Int]` of
/// `Set`).
// Cost: O(t), t = chars of `plain`.
pub fn names_parameterized(declared: &str, plain: &str) -> bool {
    declared
        .strip_prefix(plain)
        .is_some_and(|rest| rest.starts_with('['))
}

/// Renders one element: its store key and its typed value.
pub type ElemRender<'a> = &'a mut dyn FnMut(&str, &Value) -> String;

/// `Set.Str` / `Bag.Str` / `Mix.Str`: the rendered elements sorted by their
/// text and joined by spaces, a `Bag`'s or `Mix`'s with its weight when that
/// is not 1 (`a(2) b`). `None` for any other value.
// Cost: O(n log n), n = elements, plus the element renders.
pub fn quanthash_str_with(value: &Value, elem: ElemRender<'_>) -> Option<String> {
    let text = match value.view() {
        ValueView::Set(s, _) => {
            with_quanthash_render_guard(crate::gc::Gc::as_ptr(&s) as usize, || {
                let mut keys: Vec<String> = s.iter().map(|k| elem(k, &s.typed_key(k))).collect();
                keys.sort();
                keys.join(" ")
            })
        }
        ValueView::Bag(b, _) => {
            with_quanthash_render_guard(crate::gc::Gc::as_ptr(&b) as usize, || {
                let mut keys: Vec<(String, &BigInt)> = b
                    .iter()
                    .map(|(k, v)| (elem(k, &b.typed_key(k)), v))
                    .collect();
                keys.sort_by(|a, b| a.0.cmp(&b.0));
                join_weighted(keys.into_iter().map(|(k, v)| {
                    let weight = (*v != BigInt::from(1)).then(|| v.to_string());
                    (k, weight)
                }))
            })
        }
        ValueView::Mix(m, _) => {
            with_quanthash_render_guard(crate::gc::Gc::as_ptr(&m) as usize, || {
                let mut keys: Vec<(String, &crate::value::MixWeight)> = m
                    .iter()
                    .map(|(k, v)| (elem(k, &m.typed_key(k)), v))
                    .collect();
                keys.sort_by(|a, b| a.0.cmp(&b.0));
                join_weighted(
                    keys.into_iter()
                        .map(|(k, v)| (k, crate::value::mix_weight_render(v.clone()))),
                )
            })
        }
        _ => return None,
    };
    Some(text.unwrap_or_else(|| "...".to_string()))
}

/// `Set.gist` / `Bag.gist` / `Mix.gist`: `Set(a b)`, `Bag(a b(2))`,
/// `Mix(a(1.5) b)`, the elements in store-key order. `type_override` names a
/// `but`-mixed quant hash (`Set+{R}(a)`). `None` for any other value.
// Cost: O(n log n), n = elements, plus the element renders.
pub fn quanthash_gist_with(
    value: &Value,
    type_override: Option<&str>,
    elem: ElemRender<'_>,
) -> Option<String> {
    let inner = match value.view() {
        ValueView::Set(s, _) => {
            with_quanthash_render_guard(crate::gc::Gc::as_ptr(&s) as usize, || {
                let mut keys: Vec<&String> = s.iter().collect();
                keys.sort();
                keys.iter()
                    .map(|k| elem(k, &s.typed_key(k)))
                    .collect::<Vec<_>>()
                    .join(" ")
            })
        }
        ValueView::Bag(b, _) => {
            with_quanthash_render_guard(crate::gc::Gc::as_ptr(&b) as usize, || {
                let mut keys: Vec<(&String, &BigInt)> = b.iter().collect();
                keys.sort_by(|a, b| a.0.cmp(b.0));
                join_weighted(keys.into_iter().map(|(k, v)| {
                    let weight = (*v != BigInt::from(1)).then(|| v.to_string());
                    (elem(k, &b.typed_key(k)), weight)
                }))
            })
        }
        ValueView::Mix(m, _) => {
            with_quanthash_render_guard(crate::gc::Gc::as_ptr(&m) as usize, || {
                let mut keys: Vec<(&String, &crate::value::MixWeight)> = m.iter().collect();
                keys.sort_by(|a, b| a.0.cmp(b.0));
                join_weighted(keys.into_iter().map(|(k, v)| {
                    (
                        elem(k, &m.typed_key(k)),
                        crate::value::mix_weight_render(v.clone()),
                    )
                }))
            })
        }
        _ => return None,
    };
    let inner = inner.unwrap_or_else(|| "...".to_string());
    let type_name = match type_override {
        Some(name) => Cow::Borrowed(name),
        None => quanthash_type_name(value)?,
    };
    Some(format!("{type_name}({inner})"))
}

/// The pure render of an element in a quant hash's `Str`: a `Set`'s element by
/// its `Str`, a `Bag`'s or `Mix`'s by its `gist` (Rakudo's `Setty.Str` and
/// `Baggy.Str`).
// Cost: O(1) to choose, plus the element's own rendering.
pub fn default_str_elem(value: &Value) -> fn(&str, &Value) -> String {
    if matches!(value.view(), ValueView::Set(..)) {
        |_, v| v.to_string_value()
    } else {
        |_, v| super::gist::gist_value(v)
    }
}

// Cost: O(n), n = total chars.
fn join_weighted(items: impl Iterator<Item = (String, Option<String>)>) -> String {
    items
        .map(|(key, weight)| match weight {
            Some(w) => format!("{key}({w})"),
            None => key,
        })
        .collect::<Vec<_>>()
        .join(" ")
}
