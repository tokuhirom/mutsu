//! The values of the core enums of [`crate::builtin_enum_consts`]: the
//! syntax side names them, the runtime builds their values (#19197).

use std::sync::OnceLock;

use crate::builtin_enum_consts::{
    BuiltinEnum, CONSTANT_OF, Constant, ENUMS, SLOTS_PER_ENUM, all, constant, variant_named,
};
use crate::symbol::Symbol;
use crate::value::{EnumValue, Value};

/// The value side of a [`BuiltinEnum`].
pub(crate) trait BuiltinEnumValueExt {
    fn variants_owned(&self) -> Vec<(String, EnumValue)>;
    fn variant_value(&self, index: usize) -> Value;
    fn type_value(&self) -> Value;
}

impl BuiltinEnumValueExt for BuiltinEnum {
    /// The variants as the `(name, value)` list the registry's enum types and
    /// the type-constraint tables hold.
    // Cost: O(v), v = the enum's variants.
    fn variants_owned(&self) -> Vec<(String, EnumValue)> {
        self.variants
            .iter()
            .map(|(name, value)| ((*name).to_string(), EnumValue::Int(*value)))
            .collect()
    }

    /// Variant `index`'s value.
    // Cost: O(1).
    fn variant_value(&self, index: usize) -> Value {
        let (name, value) = self.variants[index];
        Value::enum_parts(
            Symbol::intern(self.name),
            Symbol::intern(name),
            EnumValue::Int(value),
            index,
        )
    }

    // Cost: O(1).
    fn type_value(&self) -> Value {
        Value::package(Symbol::intern(self.name))
    }
}

/// The value of the core enum variant spelled `name` (`Same` is
/// `Order::Same`), or `None` when no core enum has such a variant.
// Cost: as `variant_named`, plus the value's construction.
pub(crate) fn variant_value(name: &str) -> Option<Value> {
    variant_named(name).map(|(e, v)| ENUMS[e].variant_value(v))
}

/// Each constant's value, built on its first lookup.
static VALUES: [[OnceLock<Value>; SLOTS_PER_ENUM]; ENUMS.len()] =
    [const { [const { OnceLock::new() }; SLOTS_PER_ENUM] }; ENUMS.len()];

// Cost: O(1) after the constant's first lookup.
fn value_of(c: Constant) -> &'static Value {
    VALUES[c.enum_index][c.slot].get_or_init(|| {
        let e = ENUMS[c.enum_index];
        match c.slot {
            0 => e.type_value(),
            slot => e.variant_value(slot - 1),
        }
    })
}

/// The value of the constant `key`, if it is one: what a base tier answers
/// for a name its map does not hold.
// Cost: O(1), one flag load, for a symbol that is not a constant; for one that
// is, O(1) after its first lookup in the process.
#[inline]
pub(crate) fn get(key: Symbol) -> Option<&'static Value> {
    if key.flags() & crate::symbol::flags::BUILTIN_ENUM_CONST == 0 {
        return None;
    }
    lookup(key)
}

// Cost: O(1) after the symbol's first lookup.
#[cold]
fn lookup(key: Symbol) -> Option<&'static Value> {
    let code = CONSTANT_OF.get(key, |name| constant(name).map_or(0, Constant::encode));
    Constant::decode(code).map(value_of)
}

/// Every constant and its value, building them all.
// Cost: O(1) to create; walking it is O(C), plus each first build.
pub(crate) fn iter() -> impl Iterator<Item = (&'static Symbol, &'static Value)> {
    all().iter().map(|(sym, c)| (sym, value_of(*c)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builtin_enum_consts::contains;

    #[test]
    fn a_constant_is_flagged_and_built_on_lookup() {
        let less = Symbol::intern("Order::Less");
        assert!(contains(less));
        assert!(crate::symbol::maybe_env_key(less));
        let v = get(less).expect("constant");
        assert_eq!(v.to_string_value(), "Less");
        assert!(std::ptr::eq(v, get(Symbol::intern("Less")).unwrap()));
        assert!(get(Symbol::intern("Ordinary")).is_none());
        assert_eq!(
            get(Symbol::intern("ProtocolFamily")).map(|v| v.to_string_value()),
            Some(Value::package(Symbol::intern("ProtocolFamily")).to_string_value())
        );
    }
}
