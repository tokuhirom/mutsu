//! `bless` of a built-in value type and of a class derived from one:
//! `Rat.bless(numerator => 3, denominator => 2)`. The attributes are not
//! stored one by one, as in Rakudo: the value itself is their storage.

use super::*;
use crate::value::numeric_payload::numeric_subclass_payload;
use num_bigint::BigInt;

/// What the named arguments of a `bless` say about the value the object is.
pub(super) struct BlessedValue {
    /// The value the components make.
    value: Value,
    /// The components an integer alone cannot stand for: a mixin, or an object
    /// of a class derived from `Int`.
    kept: Vec<(&'static str, Value)>,
}

impl BlessedValue {
    /// The object itself, when the class is the built-in one and the value says
    /// everything.
    // Cost: O(1).
    pub(super) fn bare(&self, class: Symbol) -> Option<Value> {
        (self.kept.is_empty()
            && matches!(class.as_str(), "Rat" | "FatRat" | "Complex" | "Pair"))
        .then(|| self.value.clone())
    }

    /// Give a blessed `instance` its value.
    // Cost: O(1).
    pub(super) fn store_in(self, instance: &Value) {
        let ValueView::Instance { attributes, .. } = instance.view() else {
            return;
        };
        // An instance takes the named arguments of its `bless`; these two are
        // the value.
        attributes.write_keys(vec![
            (crate::sym!("numerator"), None),
            (crate::sym!("denominator"), None),
        ]);
        for (name, component) in self.kept {
            attributes.insert(name, component);
        }
        crate::runtime::types::box_native_backing(instance, self.value);
    }
}

impl Interpreter {
    /// The value that `class.bless(|args)` builds, when `class` is a `Rat`, a
    /// `FatRat`, a `Complex` or a `Pair`, or derives from one of the numbers,
    /// and `args` name its components.
    // Cost: O(a), a = arguments; O(d) more when one names a component, d = the
    // class's ancestors.
    pub(super) fn blessed_value(&mut self, class: Symbol, args: &[Value]) -> Option<BlessedValue> {
        let named = |wanted: &str| {
            args.iter().rev().find_map(|arg| match arg.view() {
                ValueView::Pair(key, value) if key.as_str() == wanted => {
                    Some(value.hash_entry_read())
                }
                _ => None,
            })
        };
        if class.as_str() == "Pair" {
            return Some(BlessedValue {
                value: Value::value_pair(named("key")?, named("value")?),
                kept: Vec::new(),
            });
        }
        let (first, second) = (
            named("numerator").or_else(|| named("re"))?,
            named("denominator").or_else(|| named("im"))?,
        );
        let base = match class.as_str() {
            own @ ("Rat" | "FatRat" | "Complex") => own,
            derived => self.types.native_scalar_backing_parent(derived)?,
        };
        if base == "Complex" {
            let (ValueView::Num(re), ValueView::Num(im)) = (first.view(), second.view()) else {
                return None;
            };
            return Some(BlessedValue {
                value: Value::complex(re, im),
                kept: Vec::new(),
            });
        }
        let (n, d) = (integer_of(&first)?, integer_of(&second)?);
        // The components stay as they are given: `bless` does not reduce them.
        let value = match (base, i64::try_from(&n), i64::try_from(&d)) {
            ("Rat", Ok(n), Ok(d)) => Value::rat_raw(n, d),
            ("FatRat", Ok(n), Ok(d)) => Value::fat_rat_raw(n, d),
            ("Rat", ..) => crate::value::make_big_rat(n, d),
            ("FatRat", ..) => crate::value::make_big_fat_rat(n, d),
            _ => return None,
        };
        let kept = [("numerator", first), ("denominator", second)]
            .into_iter()
            .filter(|(_, part)| !matches!(part.view(), ValueView::Int(_) | ValueView::BigInt(_)))
            .collect();
        Some(BlessedValue { value, kept })
    }
}

/// The integer `value` is, also below mixed-in roles and as the payload of an
/// object of a class derived from `Int`.
// Cost: O(m + b), m = nested mixins, b = the integer's size.
fn integer_of(value: &Value) -> Option<BigInt> {
    match value.view() {
        ValueView::Int(n) => Some(BigInt::from(n)),
        ValueView::BigInt(n) => Some((**n).clone()),
        ValueView::Mixin(inner, _) => integer_of(inner),
        ValueView::Instance { .. } => integer_of(&numeric_subclass_payload(value)?),
        _ => None,
    }
}
