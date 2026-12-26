//! Custom serde serialization for Value.
//!
//! Only a subset of Value variants can appear in AST literals. Non-serializable
//! variants (Sub, WeakSub, Promise, Channel, LazyList, Proxy, CustomType, etc.)
//! are rejected at serialization time with an error.

use super::{ArrayKind, EnumValue, JunctionKind, Value, ValueRepr, ValueView, VersionPart};
use crate::symbol::Symbol;
use crate::value::ValueMap;
use num_bigint::BigInt as NumBigInt;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

mod typed_containers;

/// A serializable representation of Value.
/// Only includes variants that can appear in parsed AST literals.
#[derive(Serialize, Deserialize)]
enum SerValue {
    Int(i64),
    BigInt(NumBigInt),
    Num(f64),
    Str(String),
    Bool(bool),
    Range(i64, i64),
    RangeExcl(i64, i64),
    RangeExclStart(i64, i64),
    RangeExclBoth(i64, i64),
    GenericRange {
        start: Box<SerValue>,
        end: Box<SerValue>,
        written: Option<Box<(SerValue, SerValue)>>,
        excl_start: bool,
        excl_end: bool,
    },
    Array(Vec<SerValue>, ArrayKind),
    /// `Buf`/`Blob` element storage: the bytes plus the element type, so a
    /// precompiled `constant $CRLF = Buf.new(13, 10)` round-trips.
    BufStorage(Vec<u8>, u8, crate::value::ElemKind),
    Hash(#[serde(serialize_with = "ser_sorted_map")] HashMap<String, SerValue>),
    Rat(i64, i64),
    FatRat(i64, i64),
    BigRat(NumBigInt, NumBigInt, bool),
    Complex(f64, f64),
    // `.WHICH`-keyed element stores + the recorded element objects
    // (`original_keys`) so a non-Str element survives the roundtrip.
    Set(
        #[serde(serialize_with = "ser_sorted_set")] HashSet<String>,
        #[serde(serialize_with = "ser_sorted_map")] HashMap<String, Box<SerValue>>,
    ),
    Bag(
        #[serde(serialize_with = "ser_sorted_map")] HashMap<String, NumBigInt>,
        #[serde(serialize_with = "ser_sorted_map")] HashMap<String, Box<SerValue>>,
    ),
    Mix(
        #[serde(serialize_with = "ser_sorted_map")] HashMap<String, crate::value::MixWeight>,
        #[serde(serialize_with = "ser_sorted_map")] HashMap<String, Box<SerValue>>,
    ),
    Package(Symbol),
    Routine {
        package: Symbol,
        name: Symbol,
        is_regex: bool,
    },
    Pair(String, Box<SerValue>),
    ValuePair(Box<SerValue>, Box<SerValue>),
    Enum {
        enum_type: Symbol,
        key: Symbol,
        value: EnumValue,
        index: usize,
    },
    Regex(String),
    /// A regex literal with the source tree the parser gave it (#18003).
    /// Dropping the tree made every match of a regex from a precompiled
    /// module take the string path, so a warm load matched differently (and
    /// ~13k instructions per match slower) than a cold one.
    RegexSourced {
        pattern: String,
        source_tree: Box<crate::regex_tree::RegexTree>,
    },
    /// A grammar `token`/`rule`/`regex` value keeping its verbatim declaration
    /// text (`Regex.gist`) and source tree across the module AST cache.
    RegexDeclared {
        pattern: String,
        /// `None` for an anonymous declarator term (`regex { ... }`), which
        /// keeps its code-object payload but has no declaration text.
        declared_source: Option<String>,
        source_tree: Option<Box<crate::regex_tree::RegexTree>>,
        signature: Option<Vec<crate::ast::ParamDef>>,
    },
    RegexWithAdverbs {
        pattern: String,
        global: bool,
        exhaustive: bool,
        overlap: bool,
        pos: bool,
        #[serde(default)]
        pos_value: Option<usize>,
        continue_: bool,
        #[serde(default)]
        continue_value: Option<usize>,
        ignore_case: bool,
        sigspace: bool,
        samecase: bool,
        samespace: bool,
        #[serde(default)]
        source_adverbs: Option<Vec<(String, Option<String>)>>,
        #[serde(default)]
        display_pattern: Option<String>,
        #[serde(default)]
        source_tree: Option<Box<crate::regex_tree::RegexTree>>,
    },
    Junction {
        kind: SerJunctionKind,
        values: Vec<SerValue>,
    },
    Seq(Vec<SerValue>),
    Slip(Vec<SerValue>),
    Version {
        parts: Vec<VersionPart>,
        plus: bool,
        minus: bool,
        #[serde(default)]
        text: Option<Box<str>>,
    },
    Instance {
        class_name: Symbol,
        #[serde(serialize_with = "ser_sorted_map")]
        attributes: HashMap<String, SerValue>,
        id: crate::ast::stable_hash::ProcessLocalId,
        /// A `Signature`'s structured parameter data. It normally lives in a
        /// process-global side table keyed by the instance id, which nothing in
        /// a serialized value can reach: a `Signature` literal restored from
        /// the precompilation cache came back with an id that no longer names
        /// anything, and `extract_sig_info` fell through to its empty-params
        /// legacy shape -- so `.signature ~~ :(Routine, :$native!)` was True on
        /// a cold run and False on a warm one. Carrying the info alongside lets
        /// the value be rebuilt whole, under a fresh id.
        ///
        /// Always serialized, even when `None`: bincode's positional encoding
        /// cannot decode a field the encoder skipped.
        #[serde(default)]
        sig_info: Option<crate::value::signature::SigInfo>,
    },
    Mixin(
        Box<SerValue>,
        #[serde(serialize_with = "ser_sorted_map")] HashMap<String, SerValue>,
    ),
    /// Current role-cell state for a Mixin. The two-field `Mixin` variant is
    /// retained so pre-cell serialized values continue to decode as seed-only
    /// compositions.
    MixinWithAttributes {
        inner: Box<SerValue>,
        #[serde(serialize_with = "ser_sorted_map")]
        overrides: HashMap<String, SerValue>,
        #[serde(serialize_with = "ser_sorted_map")]
        attributes: HashMap<String, SerValue>,
    },
    Capture {
        positional: Vec<SerValue>,
        #[serde(serialize_with = "ser_sorted_map")]
        named: HashMap<String, SerValue>,
    },
    Uni {
        form: String,
        text: String,
    },
    ParametricRole {
        base_name: Symbol,
        type_args: Vec<SerValue>,
    },
    Scalar(Box<SerValue>),
    ContainerRef(Box<SerValue>),
    ContainerView(Box<SerValue>),
    Nil,
    Whatever,
    HyperWhatever,
    /// An `Array` that carries container metadata ([`typed_containers`]).
    /// Appended last so every earlier variant keeps its encoding.
    TypedArray {
        items: Vec<SerValue>,
        kind: ArrayKind,
        meta: Box<typed_containers::ContainerMeta>,
    },
    /// A `Hash` (or `Map`) that carries container metadata.
    TypedHash {
        #[serde(serialize_with = "ser_sorted_map")]
        map: HashMap<String, SerValue>,
        meta: Box<typed_containers::ContainerMeta>,
    },
}

/// `HashMap` fields serialize sorted by key: a std map iterates in a
/// per-process random order, and a precompiled entry holding the value must
/// encode to the same bytes as a fresh compile (`MUTSU_PRECOMP_VERIFY`,
/// #21347). The wire format is the map's own, so decoding is unchanged.
// Cost: O(k log k), k = entries.
fn ser_sorted_map<K: Ord + Serialize, V: Serialize, S: Serializer>(
    map: &HashMap<K, V>,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    let mut entries: Vec<(&K, &V)> = map.iter().collect();
    entries.sort_unstable_by(|a, b| a.0.cmp(b.0));
    serializer.collect_map(entries)
}

/// [`ser_sorted_map`] for a `HashSet`.
// Cost: O(k log k), k = elements.
fn ser_sorted_set<T: Ord + Serialize, S: Serializer>(
    set: &HashSet<T>,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    let mut items: Vec<&T> = set.iter().collect();
    items.sort_unstable();
    serializer.collect_seq(items)
}

#[derive(Serialize, Deserialize)]
enum SerJunctionKind {
    Any,
    All,
    One,
    None,
}

fn ser_original_keys(orig: &Option<ValueMap>) -> Result<HashMap<String, Box<SerValue>>, String> {
    let Some(orig) = orig else {
        return Ok(HashMap::new());
    };
    orig.iter()
        .map(|(k, v)| Ok((k.clone(), Box::new(value_to_ser(v)?))))
        .collect()
}

fn de_original_keys(orig: HashMap<String, Box<SerValue>>) -> ValueMap {
    orig.into_iter()
        .map(|(k, v)| (k, ser_to_value(*v)))
        .collect()
}

fn value_to_ser(v: &Value) -> Result<SerValue, String> {
    match v.view() {
        // A `VarRef` is a transient binder wrapper that never reaches a
        // long-lived value (a thread payload, a phaser capture): if one somehow
        // does, serialize the variable's value.
        ValueView::VarRef { value, .. } => value_to_ser(value),
        ValueView::RakuAst(_) => Err("cannot serialize a RakuAST node".to_string()),
        ValueView::BufStorage(b) => Ok(SerValue::BufStorage(b.bytes.to_vec(), b.width, b.kind)),
        ValueView::Int(n) => Ok(SerValue::Int(n)),
        ValueView::BigInt(n) => Ok(SerValue::BigInt((**n).clone())),
        ValueView::Num(n) => Ok(SerValue::Num(n)),
        ValueView::Str(s) => Ok(SerValue::Str(s.to_string())),
        ValueView::Bool(b) => Ok(SerValue::Bool(b)),
        ValueView::Range(a, b) => Ok(SerValue::Range(a, b)),
        ValueView::RangeExcl(a, b) => Ok(SerValue::RangeExcl(a, b)),
        ValueView::RangeExclStart(a, b) => Ok(SerValue::RangeExclStart(a, b)),
        ValueView::RangeExclBoth(a, b) => Ok(SerValue::RangeExclBoth(a, b)),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => Ok(SerValue::GenericRange {
            start: Box::new(value_to_ser(start)?),
            end: Box::new(value_to_ser(end)?),
            written: match v.range_written_ends() {
                Some((start, end)) => Some(Box::new((value_to_ser(start)?, value_to_ser(end)?))),
                None => None,
            },
            excl_start,
            excl_end,
        }),
        ValueView::Array(items, kind) => typed_containers::ser_array(&items, kind),
        ValueView::Hash(map) => typed_containers::ser_hash(&map),
        ValueView::Rat(n, d) => Ok(SerValue::Rat(n, d)),
        ValueView::FatRat(n, d) => Ok(SerValue::FatRat(n, d)),
        ValueView::BigRat(n, d) => Ok(SerValue::BigRat(n.clone(), d.clone(), v.is_bigfatrat())),
        ValueView::Complex(r, i) => Ok(SerValue::Complex(r, i)),
        ValueView::Set(s, _) => Ok(SerValue::Set(
            s.elements.clone(),
            ser_original_keys(&s.original_keys)?,
        )),
        ValueView::Bag(b, _) => Ok(SerValue::Bag(
            b.counts.clone(),
            ser_original_keys(&b.original_keys)?,
        )),
        ValueView::Mix(m, _) => Ok(SerValue::Mix(
            m.weights.clone(),
            ser_original_keys(&m.original_keys)?,
        )),
        ValueView::Package(s) => Ok(SerValue::Package(s)),
        ValueView::Routine {
            package,
            name,
            is_regex,
            ..
        } => Ok(SerValue::Routine {
            package,
            name,
            is_regex,
        }),
        ValueView::Pair(k, v) => Ok(SerValue::Pair(k.clone(), Box::new(value_to_ser(v)?))),
        ValueView::ValuePair(k, v) => Ok(SerValue::ValuePair(
            Box::new(value_to_ser(k)?),
            Box::new(value_to_ser(v)?),
        )),
        ValueView::Enum {
            enum_type,
            key,
            value,
            index,
        } => Ok(SerValue::Enum {
            enum_type,
            key,
            value: value.clone(),
            index,
        }),
        ValueView::Regex(s) if v.is_regex_code_payload() => Ok(SerValue::RegexDeclared {
            pattern: (**s).clone(),
            declared_source: v.regex_declared_source().map(str::to_string),
            source_tree: v.regex_source_tree().cloned().map(Box::new),
            signature: v.regex_signature().map(|sig| (*sig).clone()),
        }),
        ValueView::Regex(s) => Ok(match v.regex_source_tree() {
            Some(tree) => SerValue::RegexSourced {
                pattern: (**s).clone(),
                source_tree: Box::new(tree.clone()),
            },
            None => SerValue::Regex((**s).clone()),
        }),
        ValueView::RegexWithAdverbs(a) => Ok(SerValue::RegexWithAdverbs {
            pattern: (*a.pattern).clone(),
            global: a.global,
            exhaustive: a.exhaustive,
            overlap: a.overlap,
            pos: a.pos,
            pos_value: a.pos_value,
            continue_: a.continue_,
            continue_value: a.continue_value,
            ignore_case: a.ignore_case,
            sigspace: a.sigspace,
            samecase: a.samecase,
            samespace: a.samespace,
            source_adverbs: a.source_adverbs.as_ref().map(|v| (**v).clone()),
            display_pattern: a.display_pattern.as_deref().map(str::to_string),
            source_tree: a.source_tree.as_deref().cloned().map(Box::new),
        }),
        ValueView::Junction { kind, values } => {
            let ser_kind = match kind {
                JunctionKind::Any => SerJunctionKind::Any,
                JunctionKind::All => SerJunctionKind::All,
                JunctionKind::One => SerJunctionKind::One,
                JunctionKind::None => SerJunctionKind::None,
            };
            let ser_values: Result<Vec<_>, _> = values.iter().map(value_to_ser).collect();
            Ok(SerValue::Junction {
                kind: ser_kind,
                values: ser_values?,
            })
        }
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            let ser_items: Result<Vec<_>, _> = items.iter().map(value_to_ser).collect();
            Ok(SerValue::Seq(ser_items?))
        }
        ValueView::Slip(items) => {
            let ser_items: Result<Vec<_>, _> = items.iter().map(value_to_ser).collect();
            Ok(SerValue::Slip(ser_items?))
        }
        ValueView::Version {
            parts,
            plus,
            minus,
            text,
        } => Ok(SerValue::Version {
            parts: parts.clone(),
            plus,
            minus,
            text: text.map(Box::from),
        }),
        ValueView::Instance {
            class_name,
            attributes,
            id,
        } => {
            let ser_attrs: Result<HashMap<_, _>, _> = attributes
                .as_map()
                .iter()
                .map(|(k, v)| value_to_ser(v).map(|sv| (k.resolve(), sv)))
                .collect();
            let sig_info = (class_name == crate::sym!("Signature"))
                .then(|| crate::value::signature::lookup_sig_info(id))
                .flatten();
            // A sig-info `Signature` is rebuilt under a fresh id on decode, so
            // its recorded id is meaningless; zeroing it keeps the encoding
            // reproducible across compiles (the precomp verify mode compares
            // bytes).
            // The attributes are likewise derived from `sig_info` on decode,
            // and a `HashMap`'s iteration order would make the bytes vary.
            let (rec_id, ser_attrs) = if sig_info.is_some() {
                (0, HashMap::new())
            } else {
                (id, ser_attrs?)
            };
            Ok(SerValue::Instance {
                class_name,
                attributes: ser_attrs,
                id: crate::ast::stable_hash::ProcessLocalId(rec_id),
                sig_info,
            })
        }
        ValueView::Mixin(inner, overrides) => {
            let ser_overrides: Result<HashMap<_, _>, _> = overrides
                .iter()
                .map(|(k, v)| value_to_ser(v).map(|sv| (k.clone(), sv)))
                .collect();
            let ser_attributes: Result<HashMap<_, _>, _> = overrides
                .attributes()
                .as_map()
                .iter()
                .map(|(k, v)| value_to_ser(v).map(|sv| (k.resolve(), sv)))
                .collect();
            Ok(SerValue::MixinWithAttributes {
                inner: Box::new(value_to_ser(inner)?),
                overrides: ser_overrides?,
                attributes: ser_attributes?,
            })
        }
        ValueView::Capture { positional, named } => {
            let ser_pos: Result<Vec<_>, _> = positional.iter().map(value_to_ser).collect();
            let ser_named: Result<HashMap<_, _>, _> = named
                .iter()
                .map(|(k, v)| value_to_ser(v).map(|sv| (k.clone(), sv)))
                .collect();
            Ok(SerValue::Capture {
                positional: ser_pos?,
                named: ser_named?,
            })
        }
        ValueView::Uni(u) => Ok(SerValue::Uni {
            form: u.form.to_string(),
            text: u.text(),
        }),
        ValueView::ParametricRole {
            base_name,
            type_args,
        } => {
            let ser_args: Result<Vec<_>, _> = type_args.iter().map(value_to_ser).collect();
            Ok(SerValue::ParametricRole {
                base_name,
                type_args: ser_args?,
            })
        }
        ValueView::Scalar(inner) => Ok(SerValue::Scalar(Box::new(value_to_ser(inner)?))),
        ValueView::ContainerRef(cell) => {
            let value = cell
                .lock()
                .map_err(|_| "cannot lock ContainerRef for serialization".to_string())?;
            Ok(SerValue::ContainerRef(Box::new(value_to_ser(&value)?)))
        }
        ValueView::ContainerView(cell) => {
            let value = cell
                .lock()
                .map_err(|_| "cannot lock ContainerView for serialization".to_string())?;
            Ok(SerValue::ContainerView(Box::new(value_to_ser(&value)?)))
        }
        ValueView::Nil => Ok(SerValue::Nil),
        ValueView::Whatever => Ok(SerValue::Whatever),
        ValueView::HyperWhatever => Ok(SerValue::HyperWhatever),
        // Non-serializable variants
        ValueView::Sub(_)
        | ValueView::WeakSub(_)
        | ValueView::LazyList(_)
        | ValueView::Promise(_)
        | ValueView::Channel(_)
        | ValueView::Proxy { .. }
        | ValueView::CustomType { .. }
        | ValueView::CustomTypeInstance(_)
        | ValueView::LazyThunk(_)
        | ValueView::HashEntryRef { .. } => Err(format!(
            "cannot serialize Value variant: {}",
            super::what_type_name(v)
        )),
    }
}

fn ser_to_value(sv: SerValue) -> Value {
    match sv {
        SerValue::Int(n) => Value::Int(n),
        SerValue::BufStorage(bytes, width, kind) => Value::from_repr(ValueRepr::BufStorage(
            crate::gc::Gc::new(crate::value::BufData::new(bytes, width, kind)),
        )),
        SerValue::BigInt(n) => Value::BigInt(Arc::new(n)),
        SerValue::Num(n) => Value::Num(n),
        SerValue::Str(s) => Value::str(s),
        SerValue::Bool(b) => Value::Bool(b),
        SerValue::Range(a, b) => Value::Range(a, b),
        SerValue::RangeExcl(a, b) => Value::RangeExcl(a, b),
        SerValue::RangeExclStart(a, b) => Value::RangeExclStart(a, b),
        SerValue::RangeExclBoth(a, b) => Value::RangeExclBoth(a, b),
        SerValue::GenericRange {
            start,
            end,
            written,
            excl_start,
            excl_end,
        } => Value::from_repr(ValueRepr::GenericRange {
            start: Arc::new(ser_to_value(*start)),
            end: Arc::new(ser_to_value(*end)),
            written: written.map(|ends| Box::new((ser_to_value(ends.0), ser_to_value(ends.1)))),
            excl_start,
            excl_end,
        }),
        SerValue::Array(items, kind) => Value::Array(
            crate::gc::Gc::new(items.into_iter().map(ser_to_value).collect()),
            kind,
        ),
        SerValue::Hash(map) => Value::hash(
            map.into_iter()
                .map(|(k, v)| (k, ser_to_value(v)))
                .collect::<ValueMap>(),
        ),
        SerValue::Rat(n, d) => Value::Rat(n, d),
        SerValue::FatRat(n, d) => Value::FatRat(n, d),
        SerValue::BigRat(n, d, is_fat) => {
            if is_fat {
                Value::bigfatrat(n, d)
            } else {
                Value::bigrat(n, d)
            }
        }
        SerValue::Complex(r, i) => Value::Complex(r, i),
        SerValue::Set(s, orig) => Value::set_typed(s, de_original_keys(orig)),
        SerValue::Bag(b, orig) => Value::bag_typed_big(b, de_original_keys(orig)),
        SerValue::Mix(m, orig) => Value::mix_with_original_keys(m, de_original_keys(orig)),
        SerValue::Package(s) => Value::Package(s),
        SerValue::Routine {
            package,
            name,
            is_regex,
        } => Value::from_repr(ValueRepr::Routine {
            package,
            name,
            is_regex,
            captured_regex: None,
        }),
        SerValue::Pair(k, v) => Value::Pair(k, ser_to_value(*v)),
        SerValue::ValuePair(k, v) => Value::ValuePair(ser_to_value(*k), ser_to_value(*v)),
        SerValue::Enum {
            enum_type,
            key,
            value,
            index,
        } => Value::from_repr(ValueRepr::Enum {
            enum_type,
            key,
            value,
            index,
        }),
        SerValue::Regex(s) => Value::regex(s),
        SerValue::RegexSourced {
            pattern,
            source_tree,
        } => Value::regex(pattern).with_regex_source_tree(*source_tree),
        SerValue::RegexDeclared {
            pattern,
            declared_source,
            source_tree,
            signature,
        } => Value::RegexCaptured(Arc::new(crate::value::RegexClosure {
            pattern: Arc::new(pattern),
            scope: None,
            source_tree: source_tree.map(Arc::from),
            signature: signature.map(Arc::new),
            topic: None,
            declared_source: declared_source.map(Arc::from),
            name: Default::default(),
            id: Default::default(),
        })),
        SerValue::RegexWithAdverbs {
            pattern,
            global,
            exhaustive,
            overlap,
            pos,
            pos_value,
            continue_,
            continue_value,
            ignore_case,
            sigspace,
            samecase,
            samespace,
            source_adverbs,
            display_pattern,
            source_tree,
        } => Value::RegexWithAdverbs(Box::new(crate::value::RegexAdverbs {
            pattern: Arc::new(pattern),
            global,
            exhaustive,
            overlap,
            // `:x`/`:nth` values are patched in where an `m//` runs; a
            // compiled constant never carries them.
            repeat: None,
            nth: None,
            pos,
            pos_value,
            continue_,
            continue_value,
            ignore_case,
            sigspace,
            samecase,
            samespace,
            source_adverbs: source_adverbs.map(Arc::new),
            display_pattern: display_pattern.map(Arc::from),
            // A captured defining scope holds live `Value`s; it cannot survive
            // a serialization round-trip and is not part of the wire format.
            captured: None,
            topic: None,
            source_tree: source_tree.map(Arc::from),
            id: Default::default(),
            name: Default::default(),
        })),
        SerValue::Junction { kind, values } => {
            let jk = match kind {
                SerJunctionKind::Any => JunctionKind::Any,
                SerJunctionKind::All => JunctionKind::All,
                SerJunctionKind::One => JunctionKind::One,
                SerJunctionKind::None => JunctionKind::None,
            };
            Value::from_repr(ValueRepr::Junction {
                kind: jk,
                values: Arc::new(values.into_iter().map(ser_to_value).collect()),
            })
        }
        SerValue::Seq(items) => Value::Seq(crate::value::SeqBody::reified(
            items.into_iter().map(ser_to_value).collect(),
        )),
        // Like `SerValue::Hash`, the itemization flag is not carried: an AST
        // literal is never `$`-itemized (itemization happens at store time),
        // so the serialized shape stays as it was.
        SerValue::Slip(items) => Value::Slip(
            Arc::new(items.into_iter().map(ser_to_value).collect()),
            false,
        ),
        SerValue::Version {
            parts,
            plus,
            minus,
            text,
        } => Value::from_repr(ValueRepr::Version {
            parts,
            plus,
            minus,
            text,
        }),
        // A `Signature` that carried its structured info is rebuilt from that
        // info rather than from the serialized attributes: `make_signature_value`
        // derives every attribute from it and registers it under a *fresh* id,
        // so the restored value is self-consistent and cannot collide with an
        // unrelated instance that happens to hold the recorded id in this
        // process.
        SerValue::Instance {
            sig_info: Some(info),
            ..
        } => crate::value::signature::make_signature_value(info, None),
        SerValue::Instance {
            class_name,
            attributes,
            id: crate::ast::stable_hash::ProcessLocalId(id),
            ..
        } => Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes: crate::gc::Gc::new(crate::value::InstanceAttrs::new_with_stable_id(
                class_name,
                attributes
                    .into_iter()
                    .map(|(k, v)| (k, ser_to_value(v)))
                    .collect(),
                id,
                true,
            )),
            id,
        }),
        SerValue::Mixin(inner, overrides) => Value::Mixin(
            Arc::new(ser_to_value(*inner)),
            crate::gc::Gc::new(crate::value::MixinOverrides::from(
                overrides
                    .into_iter()
                    .map(|(k, v)| (k, ser_to_value(v)))
                    .collect::<ValueMap>(),
            )),
        ),
        SerValue::MixinWithAttributes {
            inner,
            overrides,
            attributes,
        } => {
            let overrides = overrides
                .into_iter()
                .map(|(k, v)| (k, ser_to_value(v)))
                .collect::<ValueMap>();
            let attributes = attributes
                .into_iter()
                .map(|(k, v)| (Symbol::intern(&k), ser_to_value(v)))
                .collect();
            Value::mixin_with_state(
                ser_to_value(*inner),
                crate::value::MixinOverrides::with_attributes(overrides, attributes),
            )
        }
        SerValue::Capture { positional, named } => Value::capture(
            positional.into_iter().map(ser_to_value).collect(),
            named
                .into_iter()
                .map(|(k, v)| (k, ser_to_value(v)))
                .collect(),
        ),
        SerValue::Uni { form, text } => Value::uni(form, text),
        SerValue::ParametricRole {
            base_name,
            type_args,
        } => Value::from_repr(ValueRepr::ParametricRole {
            base_name,
            type_args: type_args.into_iter().map(ser_to_value).collect(),
        }),
        SerValue::Scalar(inner) => Value::Scalar(Box::new(ser_to_value(*inner))),
        SerValue::ContainerRef(inner) => Value::container_ref(crate::gc::Gc::new(
            crate::value::ContainerCell::new(ser_to_value(*inner)),
        )),
        SerValue::ContainerView(inner) => Value::container_view(crate::gc::Gc::new(
            crate::value::ContainerCell::new(ser_to_value(*inner)),
        )),
        SerValue::Nil => Value::Nil,
        SerValue::Whatever => Value::Whatever,
        SerValue::HyperWhatever => Value::HyperWhatever,
        SerValue::TypedArray { items, kind, meta } => {
            typed_containers::de_array(items, kind, *meta)
        }
        SerValue::TypedHash { map, meta } => typed_containers::de_hash(map, *meta),
    }
}

/// A value carrying no process-local identity, in its serializable form: what
/// the compiled-bytecode cache may store in a constant pool (ADR-11756 §2.3).
///
/// A restored [`SerValue::Instance`] keeps its recorded id, which in another
/// process can name an unrelated live object, so a value holding an instance
/// (directly, or through a mixin) is refused rather than stored. Containers and
/// buffers are rebuilt fresh on decode, which is what a fresh compile does too.
#[derive(Serialize, Deserialize)]
pub struct PortableValue(SerValue);

impl PortableValue {
    // Cost: O(n), n = size of the value.
    pub fn from_value(v: &Value) -> Result<Self, String> {
        let sv = value_to_ser(v)?;
        if sv.has_identity() {
            return Err(format!(
                "value carries an object identity: {}",
                super::what_type_name(v)
            ));
        }
        Ok(PortableValue(sv))
    }

    // Cost: O(n), n = size of the value.
    pub fn into_value(self) -> Value {
        ser_to_value(self.0)
    }
}

impl SerValue {
    /// Whether this value, or anything inside it, records an object id.
    // Cost: O(n), n = size of the value.
    fn has_identity(&self) -> bool {
        let any = |vs: &[SerValue]| vs.iter().any(SerValue::has_identity);
        match self {
            // Rebuilt under a fresh id on decode, so it carries no identity.
            SerValue::Instance {
                sig_info: Some(_), ..
            } => false,
            SerValue::Instance { .. }
            | SerValue::Mixin(..)
            | SerValue::MixinWithAttributes { .. } => true,
            SerValue::GenericRange { start, end, .. } => start.has_identity() || end.has_identity(),
            SerValue::Array(vs, _)
            | SerValue::Seq(vs)
            | SerValue::Slip(vs)
            | SerValue::Junction { values: vs, .. }
            | SerValue::ParametricRole { type_args: vs, .. } => any(vs),
            SerValue::Hash(map) => map.values().any(SerValue::has_identity),
            SerValue::TypedArray { items, meta, .. } => any(items) || meta.has_identity(),
            SerValue::TypedHash { map, meta } => {
                map.values().any(SerValue::has_identity) || meta.has_identity()
            }
            SerValue::Set(_, objs) => objs.values().any(|v| v.has_identity()),
            SerValue::Bag(_, objs) => objs.values().any(|v| v.has_identity()),
            SerValue::Mix(_, objs) => objs.values().any(|v| v.has_identity()),
            SerValue::Pair(_, v)
            | SerValue::Scalar(v)
            | SerValue::ContainerRef(v)
            | SerValue::ContainerView(v) => v.has_identity(),
            SerValue::ValuePair(k, v) => k.has_identity() || v.has_identity(),
            SerValue::Capture { positional, named } => {
                any(positional) || named.values().any(SerValue::has_identity)
            }
            SerValue::Int(_)
            | SerValue::BigInt(_)
            | SerValue::Num(_)
            | SerValue::Str(_)
            | SerValue::Bool(_)
            | SerValue::Range(..)
            | SerValue::RangeExcl(..)
            | SerValue::RangeExclStart(..)
            | SerValue::RangeExclBoth(..)
            | SerValue::BufStorage(..)
            | SerValue::Rat(..)
            | SerValue::FatRat(..)
            | SerValue::BigRat(..)
            | SerValue::Complex(..)
            | SerValue::Package(_)
            | SerValue::Routine { .. }
            | SerValue::Enum { .. }
            | SerValue::Regex(_)
            | SerValue::RegexSourced { .. }
            | SerValue::RegexDeclared { .. }
            | SerValue::RegexWithAdverbs { .. }
            | SerValue::Version { .. }
            | SerValue::Uni { .. }
            | SerValue::Nil
            | SerValue::Whatever
            | SerValue::HyperWhatever => false,
        }
    }
}

impl Serialize for Value {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let sv = value_to_ser(self).map_err(serde::ser::Error::custom)?;
        sv.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for Value {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let sv = SerValue::deserialize(deserializer)?;
        Ok(ser_to_value(sv))
    }
}

#[cfg(test)]
mod regex_tree_round_trip;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mixin_serialization_preserves_live_role_cell_and_promoted_value() {
        let mut overrides = ValueMap::default();
        overrides.insert("__mutsu_role__R".to_string(), Value::TRUE);
        overrides.insert("__mutsu_attr__n".to_string(), Value::int(1));
        let value = Value::mixin(Value::int(0), overrides);
        let ValueView::Mixin(_, state) = value.view() else {
            panic!("expected a mixin");
        };
        let key = state.role_attribute_key("R", "n");
        state
            .attributes()
            .store_through_container(key, Value::int(2));
        let promoted = state.attributes().promote_attr_to_container(key);
        if let ValueView::ContainerRef(cell) = promoted.view() {
            *cell.lock().unwrap() = Value::int(3);
        } else {
            panic!("expected a promoted role attribute");
        }

        let encoded = serde_json::to_string(&value).expect("serialize mixin");
        let restored: Value = serde_json::from_str(&encoded).expect("deserialize mixin");
        let ValueView::Mixin(_, restored_state) = restored.view() else {
            panic!("expected a restored mixin");
        };
        let restored_value = restored_state
            .role_attribute("R", "n")
            .expect("restored role attribute");
        assert_eq!(restored_value.deref_container(), Value::int(3));
        assert!(matches!(restored_value.view(), ValueView::ContainerRef(_)));
    }

    #[test]
    fn legacy_seed_only_mixin_serialization_still_decodes() {
        let mut overrides = HashMap::new();
        overrides.insert("__mutsu_role__R".to_string(), SerValue::Bool(true));
        overrides.insert("__mutsu_attr__n".to_string(), SerValue::Int(7));
        let restored = ser_to_value(SerValue::Mixin(Box::new(SerValue::Int(0)), overrides));
        let ValueView::Mixin(_, state) = restored.view() else {
            panic!("expected a restored legacy mixin");
        };
        assert_eq!(state.role_attribute("R", "n"), Some(Value::int(7)));
    }
}
