//! The interpreter's side of an AST [`HostValue`]: a host value holds a
//! runtime [`Value`], which the interpreter wraps, reads back and serializes
//! (ADR-21905 D2/D6). The syntax side sees only the opaque object.

use crate::ast::host_factory::{HostFactory, ScalarCell};
use crate::ast::host_value::{HostName, HostObject, HostValueCodec, install_host_value_codec};
use crate::ast::{HostValue, LitView, Literal};
use crate::value::LiteralValueExt;
use crate::value::{Value, ValueView};
use std::any::Any;
use std::sync::Arc;

impl HostObject for Value {
    // Cost: O(size of the value's hashed parts).
    fn host_hash(&self) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::hash::DefaultHasher::new();
        self.hash(&mut hasher);
        hasher.finish()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    // Cost: O(1), or the value's own truthiness check.
    fn truthy(&self) -> bool {
        Value::truthy(self)
    }

    // Cost: the value equality's.
    fn host_eq(&self, other: &dyn HostObject) -> bool {
        other
            .as_any()
            .downcast_ref::<Value>()
            .is_some_and(|other| self == other)
    }

    // Cost: O(1).
    fn lit_view(&self) -> LitView<'_> {
        lit_view_of(self)
    }

    // Cost: O(1).
    fn pair_value(&self) -> Option<Literal> {
        host_pair_value(self)
    }

    // Cost: O(1).
    fn regex_declared_source(&self) -> Option<&str> {
        Value::regex_declared_source(self)
    }

    // Cost: O(1).
    fn as_str(&self) -> Option<&str> {
        Value::as_str(self)
    }

    // Cost: O(1).
    fn as_int(&self) -> Option<i64> {
        Value::as_int(self)
    }

    // Cost: O(1).
    fn is_container(&self) -> bool {
        self.0.is_container_ref()
    }

    // Cost: O(1).
    fn container_content(&self) -> Option<Literal> {
        self.is_container()
            .then(|| Literal::from(self.deref_container()))
    }

    // Cost: O(n), n = items.
    fn list_slip(&self) -> Option<Literal> {
        self.as_list_items()
            .map(|items| Literal::hosted(Value::slip(items.to_vec())))
    }

    // Cost: O(1).
    fn routine_name(&self) -> Option<crate::symbol::Symbol> {
        match self.view() {
            ValueView::Routine { name, .. } => Some(name),
            ValueView::Sub(data) => Some(data.name),
            _ => None,
        }
    }

    // Cost: O(len) of the value's text.
    fn name_text(&self) -> Option<String> {
        match self.view() {
            ValueView::Str(s) => Some(s.to_string()),
            ValueView::Int(i) => Some(i.to_string()),
            ValueView::BigInt(i) => Some(i.to_string()),
            ValueView::Bool(b) => Some(if b { "True" } else { "False" }.to_string()),
            // An enum value's `Str`: the value of a `Str` enum, else the key.
            ValueView::Enum { key, value, .. } => match value {
                crate::value::EnumValue::Str(s) => Some(s.clone()),
                crate::value::EnumValue::Int(_) => Some(key.to_string()),
                value if value.marker_role() == Some("NumericEnumeration") => Some(key.to_string()),
                crate::value::EnumValue::Generic(_) => None,
            },
            _ => None,
        }
    }

    // Cost: O(1).
    fn is_nil(&self) -> bool {
        Value::is_nil(self)
    }

    // Cost: O(1).
    fn host_name(&self) -> Option<HostName> {
        match self.view() {
            ValueView::Package(name) => Some(HostName::Type(name)),
            ValueView::Routine { name, .. } => Some(HostName::Routine(name)),
            _ => None,
        }
    }
}

/// What a host value reads as when it holds no `Value`, which only a foreign
/// host could have placed.
static NOT_A_VALUE: Value = Value::NIL;

/// A host value's bytes: the value in the precompilation encoding.
// Cost: O(n), n = size of the value.
fn encode(object: &dyn HostObject) -> Result<Vec<u8>, String> {
    let value = object
        .as_any()
        .downcast_ref::<Value>()
        .ok_or_else(|| "host value holds no Value".to_string())?;
    bincode::serde::encode_to_vec(value, bincode::config::standard()).map_err(|e| e.to_string())
}

/// A host value rebuilt from [`encode`]'s bytes.
// Cost: O(n), n = number of bytes.
fn decode(bytes: &[u8]) -> Result<Arc<dyn HostObject>, String> {
    let (value, _): (Value, usize) =
        bincode::serde::decode_from_slice(bytes, bincode::config::standard())
            .map_err(|e| e.to_string())?;
    Ok(Arc::new(value))
}

static CODEC: HostValueCodec = HostValueCodec { encode, decode };

/// Make host values serialize as the values they hold. Installed whenever a
/// host value is made and at the precompilation codec's entry points.
// Cost: O(1).
#[inline]
pub fn install_codec() {
    install_host_value_codec(&CODEC);
    super::rakuast_item_value::install_item_host();
    crate::syntax_host::install();
    super::literal_value::install_literal_host();
}

/// A Scalar container as `cell` describes it. One of a native type starts at
/// that type's zero, which is what a `BEGIN` reads (#23445).
// Cost: O(t), t = length of the constraint's name.
pub fn make_scalar_cell(cell: &ScalarCell<'_>) -> Value {
    let start = cell
        .constraint
        .and_then(crate::native_values::native_zero_value)
        .unwrap_or_else(|| cell.value.to_value());
    let container = crate::gc::Gc::new(crate::value::ContainerCell::new(start));
    if let Some(ty) = cell.constraint {
        crate::value::register_container_constraint_named(&container, ty, cell.shown_name);
    }
    if let Some(default) = &cell.default {
        container.set_default(default.to_value());
    }
    Value::container_ref(container)
}

fn host_scalar_cell(cell: &ScalarCell<'_>) -> HostValue {
    HostValue::new(make_scalar_cell(cell))
}

static FACTORY: HostFactory = HostFactory {
    scalar_cell: host_scalar_cell,
    comp_lang: super::slang_lang_value::comp_lang_object,
    itemized_pair: |key, value| {
        HostValue::new(Value::scalar(Value::pair(
            key.to_string(),
            value.into_value(),
        )))
    },
};

/// Install what the parser asks the host to make (`ast::host_factory`), and
/// the host value codec. Called before a compiling parse.
// Cost: O(1).
pub fn install_host_factory() {
    install_codec();
    crate::ast::host_factory::install_host_factory(&FACTORY);
}

/// The runtime side of [`HostValue`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub trait HostValueExt: Sized {
    /// Wraps a runtime value.
    fn new(value: Value) -> Self;
    /// The runtime value the host placed.
    fn value(&self) -> &Value;
    /// The runtime value, owned.
    fn into_value(self) -> Value;
}

impl HostValueExt for HostValue {
    /// Wraps a runtime value.
    #[inline]
    fn new(value: Value) -> Self {
        install_codec();
        HostValue::from_host(Arc::new(value))
    }

    /// The runtime value the host placed.
    #[inline]
    fn value(&self) -> &Value {
        self.object()
            .as_any()
            .downcast_ref::<Value>()
            .unwrap_or(&NOT_A_VALUE)
    }

    /// The runtime value, owned.
    #[inline]
    fn into_value(self) -> Value {
        self.value().clone()
    }
}

/// The [`LitView`] of a runtime value.
// Cost: O(1).
#[inline]
fn lit_view_of(value: &Value) -> LitView<'_> {
    match value.view() {
        ValueView::Nil => LitView::Nil,
        ValueView::Whatever => LitView::Whatever,
        ValueView::Bool(b) => LitView::Bool(b),
        ValueView::Int(n) => LitView::Int(n),
        ValueView::BigInt(n) => LitView::BigInt(std::sync::Arc::clone(&n)),
        ValueView::Num(f) => LitView::Num(f),
        ValueView::Str(_) => value.as_str().map_or(LitView::Other, LitView::Str),
        ValueView::Rat(n, d) => LitView::Rat(n, d),
        ValueView::FatRat(..) => LitView::FatRat,
        ValueView::BigRat(..) => LitView::BigRat,
        ValueView::Complex(re, im) => LitView::Complex(re, im),
        ValueView::Package(name) => LitView::Package(name),
        ValueView::Pair(key, _) => LitView::Pair(key.as_str()),
        ValueView::Regex(_) => LitView::Regex { adverbs: false },
        ValueView::RegexWithAdverbs(_) => LitView::Regex { adverbs: true },
        ValueView::Array(items, _) => LitView::Array {
            empty: items.is_empty(),
        },
        ValueView::Hash(map) => LitView::Hash {
            empty: map.is_empty(),
        },
        ValueView::Slip(items) => LitView::Slip {
            empty: items.is_empty(),
        },
        ValueView::Mixin(inner, mixins)
            if crate::value::types::allomorph_type_name(inner, mixins).is_some() =>
        {
            mixins
                .get("Str")
                .and_then(Value::as_str)
                .map_or(LitView::Other, |text| LitView::Allomorph { text })
        }
        _ => LitView::Other,
    }
}

/// The value of a pair literal held as a runtime value.
#[inline]
fn host_pair_value(value: &Value) -> Option<Literal> {
    match value.view() {
        ValueView::Pair(_, value) => Some(Literal::from(value.clone())),
        _ => None,
    }
}
