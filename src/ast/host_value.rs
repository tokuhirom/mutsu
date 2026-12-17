//! The value an [`Expr::Host`](super::Expr::Host) carries.
//!
//! ADR-21905 D2 separates two kinds of constant in the AST: a
//! [`Literal`](super::Literal) is what source text can spell, and a host value
//! is a runtime object the interpreter put into a tree it built or rewrote (a
//! closure, an instance, a method object, a value computed at run time).
//!
//! The syntax side never looks inside one (slice 6): a host value is an
//! opaque, shared [`HostObject`]. The interpreter makes and reads them
//! (`value/host_value_ext.rs`), and serializes them through the
//! [`HostValueCodec`] it installs, so a precompiled tree keeps them.

use std::any::Any;
use std::fmt;
use std::sync::{Arc, OnceLock};

/// What a host value holds: any shareable host object that can say what it
/// is and hash itself.
pub(crate) trait HostObject: Any + Send + Sync + fmt::Debug {
    /// A hash of the object, for the AST's structural fingerprints.
    fn host_hash(&self) -> u64;

    /// The object as `Any`, for the host to downcast.
    fn as_any(&self) -> &dyn Any;

    /// The name the object carries, for an AST walk: a type object's or a
    /// routine's.
    fn host_name(&self) -> Option<HostName> {
        None
    }

    /// The object's [`LitView`](super::LitView), when a literal holds it.
    fn lit_view(&self) -> super::LitView<'_> {
        super::LitView::Other
    }

    /// The value of a pair object, as a literal.
    fn pair_value(&self) -> Option<super::Literal> {
        None
    }

    /// The source text of an anonymous `regex`/`token`/`rule` declarator's
    /// regex object.
    fn regex_declared_source(&self) -> Option<&str> {
        None
    }

    /// The object's text, if it is a string.
    fn as_str(&self) -> Option<&str> {
        None
    }

    /// The object's integer, if it is one that fits in 64 bits.
    fn as_int(&self) -> Option<i64> {
        None
    }

    /// Whether the object is a container (a Scalar).
    fn is_container(&self) -> bool {
        false
    }

    /// What a container holds; `None` for an object that is not one.
    fn container_content(&self) -> Option<super::Literal> {
        None
    }

    /// The object's list items as a `Slip`, if it is a list or an array.
    fn list_slip(&self) -> Option<super::Literal> {
        None
    }

    /// The name of a routine object (a `Routine` or a `Sub`).
    fn routine_name(&self) -> Option<crate::symbol::Symbol> {
        None
    }

    /// The `Str` of the object as a colon-pair name: a string's, an
    /// integer's, a boolean's or an enum value's.
    fn name_text(&self) -> Option<String> {
        None
    }

    /// Whether the object is `Nil`.
    fn is_nil(&self) -> bool {
        false
    }

    /// The object's truthiness (`so`).
    fn truthy(&self) -> bool {
        true
    }

    /// Whether the object equals `other`, as the host's value equality
    /// answers it. The default is identity.
    fn host_eq(&self, other: &dyn HostObject) -> bool {
        std::ptr::addr_eq(self as *const Self, other as *const dyn HostObject)
    }
}

/// A name a [`HostObject`] carries (see [`HostObject::host_name`]).
pub(crate) enum HostName {
    /// A type object's name.
    Type(crate::symbol::Symbol),
    /// A routine's name.
    Routine(crate::symbol::Symbol),
}

/// A runtime value the host placed in an AST. See the module documentation.
#[derive(Clone)]
pub(crate) struct HostValue(Arc<dyn HostObject>);

impl HostValue {
    /// Wraps a host object.
    #[inline]
    pub(crate) fn from_host(object: Arc<dyn HostObject>) -> Self {
        HostValue(object)
    }

    /// The host object.
    #[inline]
    pub(crate) fn object(&self) -> &dyn HostObject {
        &*self.0
    }
}

impl fmt::Debug for HostValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl std::hash::Hash for HostValue {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.host_hash().hash(state);
    }
}

/// A shared host object.
pub(crate) type SharedHostObject = Arc<dyn HostObject>;

/// How the host encodes a [`HostValue`] inside a serialized AST.
pub(crate) struct HostValueCodec {
    /// The object as bytes, or an error message when it cannot be stored.
    pub(crate) encode: fn(&dyn HostObject) -> Result<Vec<u8>, String>,
    /// The object rebuilt from bytes `encode` wrote.
    pub(crate) decode: fn(&[u8]) -> Result<SharedHostObject, String>,
}

static HOST_VALUE_CODEC: OnceLock<&'static HostValueCodec> = OnceLock::new();

/// Install the host's codec. The first install wins; there is one host.
// Cost: O(1).
pub(crate) fn install_host_value_codec(codec: &'static HostValueCodec) {
    let _ = HOST_VALUE_CODEC.set(codec);
}

impl serde::Serialize for HostValue {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let codec = HOST_VALUE_CODEC
            .get()
            .ok_or_else(|| serde::ser::Error::custom("no host value codec installed"))?;
        let bytes = (codec.encode)(&*self.0).map_err(serde::ser::Error::custom)?;
        serializer.serialize_bytes(&bytes)
    }
}

impl<'de> serde::Deserialize<'de> for HostValue {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let bytes: serde_bytes_buf::Bytes = serde::Deserialize::deserialize(deserializer)?;
        let codec = HOST_VALUE_CODEC
            .get()
            .ok_or_else(|| serde::de::Error::custom("no host value codec installed"))?;
        (codec.decode)(&bytes.0)
            .map(HostValue)
            .map_err(serde::de::Error::custom)
    }
}

/// A byte buffer that deserializes from serde bytes or a sequence of `u8`
/// (what a self-describing format such as JSON writes for bytes).
mod serde_bytes_buf {
    pub(super) struct Bytes(pub(super) Vec<u8>);

    impl<'de> serde::Deserialize<'de> for Bytes {
        fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
            struct Visitor;
            impl<'de> serde::de::Visitor<'de> for Visitor {
                type Value = Bytes;
                fn expecting(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                    f.write_str("host value bytes")
                }
                fn visit_bytes<E: serde::de::Error>(self, v: &[u8]) -> Result<Bytes, E> {
                    Ok(Bytes(v.to_vec()))
                }
                fn visit_byte_buf<E: serde::de::Error>(self, v: Vec<u8>) -> Result<Bytes, E> {
                    Ok(Bytes(v))
                }
                fn visit_seq<A: serde::de::SeqAccess<'de>>(
                    self,
                    mut seq: A,
                ) -> Result<Bytes, A::Error> {
                    let mut out = Vec::with_capacity(seq.size_hint().unwrap_or(0));
                    while let Some(byte) = seq.next_element::<u8>()? {
                        out.push(byte);
                    }
                    Ok(Bytes(out))
                }
            }
            deserializer.deserialize_byte_buf(Visitor)
        }
    }
}
