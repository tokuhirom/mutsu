//! `.WHICH` identity keys (object-hash keys, QuantHash element keys). A pure
//! function of the value, so it lives in `value` (#10779); `runtime::utils`
//! re-exports it.

use crate::value::numeric_payload::identity_payload_of;
use crate::value::type_name::value_type_name;
use crate::value::{Value, ValueView};

/// The identity of a `Blob`, an immutable value: the SHA-1 of its storage read
/// as Latin-1 text, as in Rakudo. `None` for an instance without storage.
// Cost: O(n), n = bytes of the blob.
pub fn blob_digest(attributes: &crate::value::InstanceAttrs) -> Option<String> {
    let bytes = crate::value::value_buf::buf_raw_bytes(attributes)?;
    let text: String = bytes.iter().map(|&b| char::from(b)).collect();
    Some(crate::value::sha1::sha1_hex_uppercase(text.as_bytes()))
}

/// One element of a QuantHash's identity text: its key and its weight.
// Cost: O(k), k = length of the key.
fn element_text(key: &str, weight: &str) -> String {
    format!("{}:{key}={weight}", key.len())
}

/// The element texts of a QuantHash in an order of their own.
// Cost: O(n log n), n = elements.
fn sorted_texts(elements: impl Iterator<Item = String>) -> String {
    let mut elements: Vec<String> = elements.collect();
    elements.sort_unstable();
    elements.join(",")
}

/// Compute the `.WHICH` string for a value, used as the internal key
/// in object hashes (`my %h{Any}`).
pub fn value_which_key(value: &Value) -> String {
    if let Some(id) = crate::value::which_id::reflected_element_cell_id(value) {
        return format!("Scalar|{}", crate::value::which_id::shown(id));
    }
    match value.view() {
        // An itemized key (`%h{$array}`) reaches the subscript paths wrapped in
        // a `Scalar` -- the transport that keeps the slice machinery from
        // reading it as a list. The wrapper is not part of the key's identity:
        // the store, `:exists`, `:delete` and the read must all file the same
        // object under the same string, or a later `ensure_object_hash_which_keys`
        // re-keys the entry and the lookups miss.
        ValueView::Scalar(inner) => value_which_key(inner),
        // What a sub answers for its own parameter (`%h{same($x)}`) is still in
        // the parameter's container.
        ValueView::ContainerRef(cell) => {
            let held = cell.lock().unwrap_or_else(|e| e.into_inner()).clone();
            value_which_key(&held)
        }
        ValueView::ContainerView(cell) => format!(
            "Scalar|{}",
            crate::value::which_id::shown(cell.identity_id())
        ),
        // The commonest keys, without the formatting machinery.
        ValueView::Int(n) => ["Int|", &n.to_string()].concat(),
        ValueView::BigInt(n) => format!("Int|{}", *n),
        ValueView::Num(n) => format!("Num|{}", crate::value::format_num(n)),
        ValueView::Str(s) => ["Str|", s.as_str()].concat(),
        ValueView::Bool(b) => (if b { "Bool|1" } else { "Bool|0" }).to_string(),
        ValueView::Rat(n, d) => format!("Rat|{}/{}", n, d),
        ValueView::FatRat(n, d) => format!("FatRat|{}/{}", n, d),
        ValueView::BigRat(n, d) => {
            let flavour = if value.is_bigfatrat() {
                "FatRat"
            } else {
                "Rat"
            };
            format!("{}|{}/{}", flavour, n, d)
        }
        ValueView::Complex(r, i) => {
            use crate::value::format_num;
            format!("Complex|{}|{}", format_num(r), format_num(i))
        }
        ValueView::Nil => format!(
            "Nil|U{}",
            crate::value::which_id::shown(crate::sym!("Nil").id() as u64)
        ),
        ValueView::Package(name) => format!(
            "{}|U{}",
            name.resolve(),
            crate::value::which_id::shown(name.id() as u64)
        ),
        ValueView::CustomType(c) => format!(
            "{}|U{}",
            c.name.resolve(),
            crate::value::which_id::shown(c.id)
        ),
        // A class may override `WHICH` to give its instances value semantics
        // (`Set(A.new(a=>5)) eqv Set(A.new(a=>5))`). Running that user method
        // needs the interpreter, so it deposits the answer on the instance and
        // we read it here; without an override the identity is the object's own
        // id. See `InstanceAttrs::which_memo`.
        ValueView::Instance {
            class_name,
            attributes,
            id,
        } => match value.user_which_memo() {
            Some(which) => which.to_string(),
            None => match class_name.as_str() {
                "Date" => {
                    let (year, month, day) =
                        crate::value::temporal_core::date_attrs(&attributes.as_map());
                    format!(
                        "Date|{}",
                        crate::value::temporal_core::daycount(year, month, day)
                    )
                }
                "DateTime" => {
                    let parts = crate::value::temporal_core::datetime_attrs(&attributes.as_map());
                    format!(
                        "DateTime|{}",
                        crate::value::temporal_core::format_datetime(&parts)
                    )
                }
                // An ObjAt is keyed by the identity it carries -- the same
                // string its `.WHICH` reports -- so every `$o.WHICH` of one
                // object is one Set/Bag element.
                cn @ ("ObjAt" | "ValueObjAt") => format!(
                    "{}|{}",
                    cn,
                    attributes.as_map().objat_which().unwrap_or_default()
                ),
                cn if crate::value::buf_class_names::is_blob_like_class(cn)
                    && let Some(digest) = blob_digest(&attributes) =>
                {
                    format!("{}|{digest}", crate::value::user_facing_type_name(cn))
                }
                // A user subclass of Version keeps its built Version in
                // `__mutsu_version_value`; like Version itself (`Version|1.0`)
                // its identity is the class plus the canonical string.
                _ if attributes
                    .as_map()
                    .contains_key(crate::sym!("__mutsu_version_value")) =>
                {
                    format!(
                        "{}|{}",
                        class_name.resolve(),
                        attributes
                            .as_map()
                            .get(crate::sym!("__mutsu_version_value"))
                            .map(Value::to_string_value)
                            .unwrap_or_default()
                    )
                }
                // A subclass of a value type (`Int`, `Str`, `Set`, ...) is one
                // too: its class plus the value (`A|3`, as rakudo's).
                _ if let Some(held) = identity_payload_of(&attributes) => {
                    let which = value_which_key(&held);
                    let text = which
                        .split_once('|')
                        .map_or(which.as_str(), |(_, text)| text);
                    format!("{}|{text}", class_name.resolve())
                }
                _ => format!(
                    "{}|{}",
                    value_type_name(value),
                    crate::value::which_id::shown(id)
                ),
            },
        },
        // Same never-reused id as the `.WHICH` twin in
        // `builtins::methods_0arg::dispatch_core_coerce` -- an address is
        // unique only among LIVE objects, and this string outlives them.
        ValueView::Array(items, ..) => format!(
            "Array|{}",
            crate::value::which_id::shown(items.which_id.get())
        ),
        ValueView::Hash(map) => {
            format!("Hash|{}", crate::value::which_id::shown(map.which_id.get()))
        }
        // A mutable QuantHash is an object; an immutable one is its elements.
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            if value.mutable_quanthash_which_id().is_some() =>
        {
            format!(
                "{}|{}",
                value_type_name(value),
                crate::value::which_id::shown(
                    value.mutable_quanthash_which_id().unwrap_or_default()
                )
            )
        }
        // Its elements are stored under their own `.WHICH`, so `set(1)` and
        // `set("1")` are two values. Each key is written with its length, or
        // a text that reads like two keys would be equal to those two.
        ValueView::Set(set, _) => {
            let elements = set.iter().map(|key| element_text(key, "1"));
            format!("{}|{}", value_type_name(value), sorted_texts(elements))
        }
        ValueView::Bag(bag, _) => {
            let elements = bag
                .iter()
                .map(|(key, count)| element_text(key, &count.to_string()));
            format!("{}|{}", value_type_name(value), sorted_texts(elements))
        }
        ValueView::Mix(mix, _) => {
            let elements = mix
                .iter()
                .map(|(key, weight)| element_text(key, &weight.to_f64().to_string()));
            format!("{}|{}", value_type_name(value), sorted_texts(elements))
        }
        // A code object is a reference type: its identity is its id, exactly
        // as its `.WHICH` (`Block|16`) reports. The text fallback below renders
        // every Block alike, so two different closures collided as one
        // object-hash key and as one curried-role argument.
        ValueView::Sub(sub_data) => format!(
            "{}|{}",
            value_type_name(value),
            crate::value::which_id::shown(sub_data.id)
        ),
        // A by-name handle holds no payload: its declaration is its identity.
        ValueView::Routine {
            package,
            name,
            is_regex,
            ..
        } => format!(
            "{}|{}",
            value_type_name(value),
            crate::value::which_id::shown(crate::value::which_id::routine_id(
                package, name, is_regex
            ))
        ),
        // A regex is a code object too; its payload is shared by every alias
        // and minted afresh by every evaluation of its literal.
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
            format!(
                "Regex|{}",
                crate::value::which_id::shown(value.regex_which_id().unwrap_or_default())
            )
        }
        // A Pair with a plain string key and a ValuePair holding a Str key are
        // the same identity (`("x" => 1) === (:x(1))`), so both render the key
        // through its own `.WHICH` (`Pair|Str|x|Int|1`, raku's format).
        ValueView::Pair(k, v) => format!("Pair|Str|{}|{}", k, value_which_key(v)),
        ValueView::ValuePair(k, v) => format!("Pair|{}|{}", value_which_key(k), value_which_key(v)),
        ValueView::Enum { enum_type, key, .. } => {
            format!(
                "{}|{}",
                crate::value::enum_which_name(enum_type),
                key.resolve()
            )
        }
        // A `but`-mixed value (e.g. `"quux" but $role`) keeps the identity of
        // its base value but is a DISTINCT object per mixed-in role set — raku's
        // `.WHICH` is `Str+{<role>}|quux`. Fold the (sorted) mixin type/role
        // names into the key so two different roles over the same base value are
        // distinct object-hash keys, while the same value+role collides.
        //
        // An allomorph (IntStr/NumStr/RatStr/ComplexStr — a numeric inner with a
        // preserved `Str` part) keys by BOTH halves, matching raku's
        // `IntStr|Int|1|Str|1`: `IntStr.new(1, "one")` and `IntStr.new(1, "1")`
        // are distinct identities, which the role-name fold alone would collapse.
        ValueView::Mixin(inner, mixins) => {
            if crate::value::types::allomorph_type_name(inner, mixins).is_some() {
                let allo_name = crate::value::types::what_type_name(value);
                let str_part = crate::value::types::allomorph_text(mixins)
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                return format!("{}|{}|Str|{}", allo_name, value_which_key(inner), str_part);
            }
            let mut roles: Vec<&str> = mixins.keys().map(|s| s.as_str()).collect();
            roles.sort_unstable();
            format!(
                "{}+{{{}}}|{}",
                value_type_name(inner),
                roles.join(","),
                value_which_key(inner)
            )
        }
        _ => {
            format!("{}|{}", value_type_name(value), value.to_string_value())
        }
    }
}
