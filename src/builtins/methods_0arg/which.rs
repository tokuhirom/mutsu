//! `.WHICH`: the object-identity string of a value (`Int|5`, `Str|a`,
//! `Array|12`, ...), as a `ValueObjAt` or an `ObjAt`.
//!
//! One implementation for every layer: the cascade's `WHICH` arm and the
//! `WHICH` rows of the method table (ADR-11276) both call [`which_of`].

use crate::runtime;
use crate::symbol::Symbol;
use crate::value::identity::type_identity_name;
use crate::value::{Value, ValueView};

/// Whether `v`'s own identity is VALUE-based (`ValueObjAt`, a content digest)
/// rather than object-based (`ObjAt`, the allocation).
///
/// For a `Pair` this is not a property of the Pair but of what it holds, and
/// rakudo is explicit about it: `(foo => 100).WHICH` is a `ValueObjAt` digest,
/// while `(foo => [1, 2]).WHICH` and `(foo => $v).WHICH` (a container-held
/// value) are the object's address. The reason is that a reference type or a
/// container can change under the pair, so a content digest would be a lie --
/// which is exactly what roast's "Clone of Pair does not share .WHICH"
/// (rakudo 5031dab3ac) pins: `$p.clone.WHICH !=== $p.WHICH` when the value is a
/// container, both before and after the container is written to.
///
/// Measured against raku v2026.07: `Int`/`Str`/`Rat`/`Set`/`Pair`/a type object
/// answer `ValueObjAt`; `Array`/`List`/`Hash`/a `Scalar`-held value answer
/// `ObjAt`.
pub(crate) fn has_value_identity(v: &Value) -> bool {
    match v.view() {
        // Only the value decides, whatever the key is: rakudo's
        // `([1] => 1).WHICH` is a `ValueObjAt` too.
        ValueView::Pair(_, val) => has_value_identity(val),
        ValueView::ValuePair(_, val) => has_value_identity(val),
        _ => {
            matches!(
                v.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::Rat(_, _)
                    | ValueView::BigRat(_, _)
                    | ValueView::FatRat(_, _)
                    | ValueView::Complex(_, _)
                    | ValueView::Set(_, false)
                    | ValueView::Bag(_, false)
                    | ValueView::Mix(_, false)
                    | ValueView::Junction { .. }
                    | ValueView::Capture { .. }
                    | ValueView::Nil
                    | ValueView::Enum { .. }
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::Version { .. }
                    | ValueView::Package(_)
                    | ValueView::CustomType(_)
            ) || is_blob(v)
                || holds_identity_payload(v)
        }
    }
}

/// Whether `v` is a `Blob`, which is identified by its content (a `Buf` is an
/// object).
// Cost: O(1).
fn is_blob(v: &Value) -> bool {
    matches!(v.view(), ValueView::Instance { class_name, attributes, .. }
        if crate::value::buf_class_names::is_blob_like_class(class_name.as_str())
            && crate::value::value_buf::buf_len(&attributes).is_some())
}

/// Whether `v` is an instance of a subclass of a value type (`Int`,
/// `Str`, `Set`, ...), which is identified by its value as they are.
// Cost: O(1).
fn holds_identity_payload(v: &Value) -> bool {
    matches!(v.view(), ValueView::Instance { attributes, .. }
        if crate::value::numeric_payload::identity_payload_of(&attributes).is_some())
}

/// Appends the identity text of a plain `Int`, `Num`, `Str`, `Bool`, `Rat` or
/// `FatRat`; `false`, with nothing appended, for any other value.
// Cost: O(n), n = chars of the text.
pub(crate) fn push_scalar_which(v: &Value, out: &mut String) -> bool {
    use std::fmt::Write;
    // (Writing to a `String` cannot fail.)
    let wrote = match v.view() {
        ValueView::Int(n) => write!(out, "Int|{n}"),
        ValueView::BigInt(n) => write!(out, "Int|{}", *n),
        ValueView::Num(n) => write!(out, "Num|{}", crate::value::format_num(n)),
        ValueView::Str(s) => {
            out.push_str("Str|");
            out.push_str(&s);
            Ok(())
        }
        ValueView::Bool(b) => write!(out, "Bool|{}", u8::from(b)),
        ValueView::Rat(n, d) => write!(out, "Rat|{n}/{d}"),
        ValueView::FatRat(n, d) => write!(out, "FatRat|{n}/{d}"),
        _ => return false,
    };
    wrote.is_ok()
}

/// The identity of `target`: `ValueObjAt` for a value type (content-keyed),
/// `ObjAt` for a reference type.
// Cost: O(1) for a scalar or a container (a per-container id); O(n) for a
// `Set`/`Bag`/`Mix` (n = elements, hashed) and for a `Range`/`Version`
// (n = chars of the rendering).
pub(crate) fn which_of(target: &Value) -> Value {
    // A scalar container (`my $m = Post` captured by a `|c` parameter) has the
    // identity of its content, as a method call on the variable does; without
    // this it fell to the counter fallback and every call minted a new one.
    if target.is_container_ref() {
        return which_of(&target.deref_container());
    }
    // Every `.VAR` element read builds a distinct Scalar descriptor, while
    // `.WHICH` names the cell that all of those descriptors reflect.
    if let Some(id) = crate::value::which_id::reflected_element_cell_id(target) {
        return objat_instance(
            Value::str(format!("Scalar|{}", crate::value::which_id::shown(id))),
            false,
        );
    }
    // A plain Str's identity is `Str|<text>`. The ValueObjAt keeps the
    // invocant itself (shared) and renders that text only when it is
    // read -- see `AttrMap::objat_which`.
    // Cost: O(1) for a plain Str.
    if target.is_str_value() {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(crate::value::OBJAT_STR_PAYLOAD.to_string(), target.clone());
        return Value::make_instance(crate::sym!("ValueObjAt"), attrs);
    }
    // An ObjAt is identified by the identity it carries, not by the
    // object that happens to hold it: `$o.WHICH.WHICH` is
    // `ObjAt|<$o.WHICH>` on every call (and `ValueObjAt|Str|a` for
    // `"a".WHICH.WHICH`), so two ObjAts of one object are the same
    // Set/Bag key. The class is kept, as in Rakudo.
    // Cost: O(n), n = length of the carried identity string.
    if let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
        && attributes.as_map().is_objat_instance(class_name.as_str())
    {
        let inner = attributes.as_map().objat_which().unwrap_or_default();
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(
            "WHICH".to_string(),
            Value::str(format!("{}|{}", class_name.resolve(), inner)),
        );
        if attributes
            .as_map()
            .get(crate::value::OBJAT_SUBCLASS_MARKER)
            .is_some()
        {
            attrs.insert(crate::value::OBJAT_SUBCLASS_MARKER.to_string(), Value::TRUE);
        }
        return Value::make_instance(class_name, attrs);
    }
    // Determine if this is a value type (ValueObjAt) or reference type (ObjAt)
    let is_value_type = has_value_identity(target);
    // A type object's identity text is a function of its name alone, so it
    // is rendered once per name and thread (#17331: Monad builds a cache key
    // from two or three `.WHICH`es of type objects per operation).
    if let ValueView::Package(name) = target.view() {
        let text = package_which_text(name);
        return objat_instance(text, is_value_type);
    }
    let mut scalar = String::new();
    let which_str = match target.view() {
        ValueView::CustomType(c) => {
            format!(
                "{}|U{}",
                crate::value::user_facing_type_name(c.name.as_str()),
                crate::value::which_id::shown(c.id)
            )
        }
        // A parameterized role type object (`R[Str, Int]`) is one type per
        // distinct argument list: its identity is the rendered `Name[Args]`,
        // interned (one id per parameterization). (It used to fall to the
        // counter fallback, so `Monad::Either`'s `.WHICH`-keyed type cache
        // could hand back the entry of another parameterization.)
        ValueView::ParametricRole {
            base_name,
            type_args,
        } => {
            let args: Vec<String> = type_args
                .iter()
                .map(|a| match a.view() {
                    ValueView::Package(p) => p.resolve().to_string(),
                    _ if has_value_identity(a) => a.to_string_value(),
                    _ => which_of(a).to_string_value(), // itself, not its text (#20289)
                })
                .collect();
            let rendered = format!("{}[{}]", base_name.resolve(), args.join(","));
            format!(
                "{}|U{}",
                rendered,
                crate::value::which_id::shown(Symbol::intern(&rendered).id() as u64)
            )
        }
        // A Str subclass/mixin that reaches here took no shared-payload branch
        // above.
        _ if push_scalar_which(target, &mut scalar) => scalar,
        ValueView::BigRat(n, d) => {
            let flavour = if target.is_bigfatrat() {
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
        // An enum value's identity is `{EnumType}|{ordinal}` (raku:
        // `Bob.WHICH` is `Names|0`, using the position in the enum, not
        // the underlying value). Without this arm an enum fell to the
        // global-counter fallback, giving a non-deterministic `Int|N`
        // that broke `Bob.WHICH eqv Bob.WHICH`.
        ValueView::Enum {
            enum_type, index, ..
        } => format!("{}|{}", crate::value::enum_which_name(enum_type), index),
        ValueView::Nil => format!(
            "Nil|U{}",
            crate::value::which_id::shown(crate::sym!("Nil").id() as u64)
        ),
        // A Version's identity is its canonical string (raku:
        // `v1.02.3.WHICH` is `Version|1.02.3`), so two versions
        // spelled differently are NOT `===` even when they `==`.
        ValueView::Version { .. } => format!("Version|{}", target.to_string_value()),
        // `SetHash|<id>`: a mutable QuantHash is identified as an object.
        ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true) => {
            crate::value::which_key::value_which_key(target)
        }
        ValueView::Set(set, _) => {
            let mut keys: Vec<&String> = set.iter().collect();
            keys.sort();
            use std::hash::{Hash, Hasher};
            let mut hasher = std::collections::hash_map::DefaultHasher::new();
            for k in &keys {
                k.hash(&mut hasher);
            }
            format!("{}|{:016X}", quanthash_type(target), hasher.finish())
        }
        ValueView::Bag(bag, _) => {
            let mut pairs: Vec<(&String, &num_bigint::BigInt)> = bag.iter().collect();
            pairs.sort_by(|a, b| a.0.cmp(b.0));
            use std::hash::{Hash, Hasher};
            let mut hasher = std::collections::hash_map::DefaultHasher::new();
            for (k, v) in &pairs {
                k.hash(&mut hasher);
                v.hash(&mut hasher);
            }
            format!("{}|{:016X}", quanthash_type(target), hasher.finish())
        }
        ValueView::Mix(mix, _) => {
            let mut pairs: Vec<(&String, &crate::value::MixWeight)> = mix.iter().collect();
            pairs.sort_by(|a, b| a.0.cmp(b.0));
            use std::hash::{Hash, Hasher};
            let mut hasher = std::collections::hash_map::DefaultHasher::new();
            for (k, v) in &pairs {
                k.hash(&mut hasher);
                v.to_f64().to_bits().hash(&mut hasher);
            }
            format!("{}|{:016X}", quanthash_type(target), hasher.finish())
        }
        // A Capture is a value type whose identity is its parts': the positionals
        // as `(WHICH)` concatenated, then the named arguments sorted by key as
        // `key(WHICH)` concatenated, the two blocks joined by `|`
        // (`\(1, 2, :a(3)).WHICH` is `Capture|(Int|1)(Int|2)|a(Int|3)`; an
        // empty Capture is `Capture`).
        // Cost: O(p + n log n), p = positionals, n = named arguments.
        ValueView::Capture { positional, named } => {
            let which_text = |v: &Value| which_of(v).to_string_value();
            let positional: String = positional
                .iter()
                .map(|v| format!("({})", which_text(v)))
                .collect();
            let mut keys: Vec<&String> = named.keys().collect();
            keys.sort();
            let named: String = keys
                .into_iter()
                .map(|k| format!("{k}({})", which_text(&named[k])))
                .collect();
            let blocks: Vec<&str> = [positional.as_str(), named.as_str()]
                .into_iter()
                .filter(|b| !b.is_empty())
                .collect();
            if blocks.is_empty() {
                "Capture".to_string()
            } else {
                format!("Capture|{}", blocks.join("|"))
            }
        }
        ValueView::Sub(sub_data) => {
            format!(
                "{}|{}",
                runtime::utils::value_type_name(target),
                crate::value::which_id::shown(sub_data.id)
            )
        }
        // One identity with the object-hash key (`value_which_key`):
        // the code object's payload id, not the pattern text's address
        // (which every evaluation of a literal shares).
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) | ValueView::Routine { .. } => {
            runtime::utils::value_which_key(target)
        }
        ValueView::Instance { class_name, .. } if holds_identity_payload(target) => {
            // The key names a lexical class by its storage name.
            let key = runtime::utils::value_which_key(target);
            let held = key.split_once('|').map_or("", |(_, held)| held);
            format!(
                "{}|{held}",
                crate::value::user_facing_type_name(class_name.as_str())
            )
        }
        ValueView::Instance { .. } if is_blob(target) => runtime::utils::value_which_key(target),
        ValueView::Instance { class_name, id, .. } => {
            // Anonymous classes display as `<anon|N>` (the instance id
            // keeps the identity unique).
            format!(
                "{}|{}",
                crate::value::user_facing_type_name(class_name.as_str()),
                crate::value::which_id::shown(id)
            )
        }
        ValueView::Junction { kind, values } => {
            use std::hash::{Hash, Hasher};
            let mut hasher = std::collections::hash_map::DefaultHasher::new();
            // Hash the kind
            match kind {
                crate::value::JunctionKind::Any => 0u8.hash(&mut hasher),
                crate::value::JunctionKind::All => 1u8.hash(&mut hasher),
                crate::value::JunctionKind::One => 2u8.hash(&mut hasher),
                crate::value::JunctionKind::None => 3u8.hash(&mut hasher),
            }
            // Hash each eigenstate's string representation
            for v in values.iter() {
                v.to_string_value().hash(&mut hasher);
            }
            format!("Junction|{:016X}", hasher.finish())
        }
        // Never-reused id, like the Array/Hash arms below.
        ValueView::Seq(items) => {
            // The List `.cache` answers is an object beside the Seq it caches.
            let kind = match items.view() {
                crate::value::SeqView::List | crate::value::SeqView::ItemList => "List",
                crate::value::SeqView::Seq | crate::value::SeqView::ItemSeq => "Seq",
            };
            format!("{kind}|{}", crate::value::which_id::shown(items.which_id()))
        }
        // A lazy Seq is a reference type: its identity is the one list object,
        // stable across reads while it is alive (#12972).
        ValueView::LazyList(list) => {
            format!("Seq|{}", crate::gc::Gc::as_ptr(&list) as usize)
        }
        // A `Slip`'s payload is a bare `Arc<Vec<Value>>` with nowhere
        // to embed the id the other containers carry, so its
        // never-reused id comes from the weak-checked side table.
        ValueView::Slip(items) => {
            format!(
                "Slip|{}",
                crate::value::which_id::shown(match items.owned_arc() {
                    Some(arc) => crate::value::which_id::slip_which_id(arc),
                    // A shared Slip is its node (ADR-17658).
                    None => match &items {
                        crate::value::SlipItems::Shared(node) => node.which_id.get(),
                        crate::value::SlipItems::Owned(_) => 0,
                    },
                })
            )
        }
        ValueView::RakuAst(node) => {
            // RakuAST nodes are reference-like model objects. The
            // Arc allocation is stable across Value clones, so its
            // address supplies the node identity used by `.WHICH`.
            format!(
                "{}|{}",
                node.class.printed_name(),
                node as *const _ as usize
            )
        }
        // A lazily minted, never-reused id rather than the container's
        // ADDRESS: a `.WHICH` string always outlives its object, and an
        // address is unique only among LIVE objects, so two dead
        // temporaries collided whenever the allocator handed the second
        // one the block the first had just freed
        // (`[1,2].WHICH eq [3,4,5].WHICH` was True). See
        // `crate::value::which_id`.
        // Cost: O(1) (a per-container id, no element walk).
        // A List is its own type (`(1, 2).WHICH` is `List|N`).
        // A typed one names its parameterized type, its `.^name`
        // (`my Int @a` is `Array[Int]|N`, `array[int]|N` for a native one,
        // #20161).
        ValueView::Array(items, kind) => {
            let name = if matches!(
                kind,
                crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
            ) {
                "List".to_string()
            } else {
                runtime::embedded_container_type_name(target).unwrap_or_else(|| "Array".to_string())
            };
            format!(
                "{}|{}",
                name,
                crate::value::which_id::shown(items.which_id.get())
            )
        }
        // `my Int %h` is `Hash[Int]|N`, `my %h{Int}` is `Hash[Any,Int]|N`.
        ValueView::Hash(map) => format!(
            "{}|{}",
            runtime::embedded_container_type_name(target).unwrap_or_else(|| "Hash".to_string()),
            crate::value::which_id::shown(map.which_id.get())
        ),
        // A reflected element is the same Scalar cell seen through every
        // alias, including a scalar variable bound to that element.
        ValueView::ContainerView(cell) => format!(
            "Scalar|{}",
            crate::value::which_id::shown(cell.identity_id())
        ),
        // A `but`-mixed object keeps the identity of the object it wraps under
        // the mixin's own type name (`G+{R}|<id>`, rakudo's format).
        // A mixed-in TYPE OBJECT is keyed like the composed class its
        // instances carry (`Box+{Marker}|U<id of that name>`), so
        // `T.WHICH eq T.make(1).WHAT.WHICH` (#17206).
        ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Package(_)) => {
            let composed = crate::value::types::what_type_name(target);
            let key = type_identity_name(&composed);
            format!(
                "{}|U{}",
                composed,
                crate::value::which_id::shown(Symbol::intern(&key).id() as u64)
            )
        }
        ValueView::Mixin(inner, _) => {
            let inner_which = which_of(inner).to_string_value();
            let id = inner_which
                .split_once('|')
                .map_or(inner_which.as_str(), |(_, id)| id);
            format!("{}|{}", crate::value::types::what_type_name(target), id)
        }
        // A Pair whose contents are themselves value-identified is
        // value-identified too, from the key's and value's own `.WHICH`
        // (raku: `(a => 1).WHICH eq (a => 1).WHICH`). Without this the
        // Pair fell to the global-counter tail below and every read
        // minted a fresh, unstable id -- so two structurally identical
        // pairs never matched, and the string was not even stable across
        // two reads of the SAME pair.
        //
        // `value_which_key` already carries the correct encoding (it is
        // what Set/Bag/Mix element keying uses, and it recurses through
        // the key and value), so delegate rather than invent a second
        // one.
        //
        // A pair holding a CONTAINER or a reference type keeps object
        // identity and falls through to the tail -- see
        // `has_value_identity`.
        ValueView::Pair(_, _) | ValueView::ValuePair(_, _) if is_value_type => {
            runtime::utils::value_which_key(target)
        }
        // A Pair holding a container (or a reference type) is identified by
        // the Pair object itself, as rakudo's `ObjAt`: stable across reads
        // and across `.freeze`, distinct for a `.clone`.
        ValueView::Pair(_, _) | ValueView::ValuePair(_, _) => format!(
            "Pair|{}",
            crate::value::which_id::shown(target.pair_which_id().unwrap_or_default())
        ),
        // Never-reused ids, for the same reason as the Array/Hash arms
        // above: `Promise.new.WHICH eq Promise.new.WHICH` was `True`
        // whenever the second temporary landed on the first's freed
        // block.
        ValueView::Promise(p) => {
            format!("Promise|{}", crate::value::which_id::shown(p.which_id()))
        }
        ValueView::Channel(c) => {
            format!("Channel|{}", crate::value::which_id::shown(c.which_id()))
        }
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => {
            // A Range is a value type: its identity is its notation
            // (`Range|1..2`, `Range|1^..^5`, `Range|"a".."z"`), which is
            // exactly the range's `.raku` representation.
            format!("Range|{}", super::raku_repr::raku_value(target))
        }
        ValueView::Whatever => {
            use std::sync::atomic::{AtomicU64, Ordering};
            static WHATEVER_ID: AtomicU64 = AtomicU64::new(0);
            // Whatever is a type object singleton
            let id = WHATEVER_ID.load(Ordering::Relaxed);
            if id == 0 {
                WHATEVER_ID.store(1, Ordering::Relaxed);
            }
            format!("Whatever|U{}", WHATEVER_ID.load(Ordering::Relaxed))
        }
        _ => {
            // Fallback: use a global counter to ensure uniqueness
            // This is not ideal since the same value will get different IDs
            // on repeated calls, but it prevents false identity collisions.
            use std::sync::atomic::{AtomicU64, Ordering};
            static COUNTER: AtomicU64 = AtomicU64::new(1);
            format!(
                "{}|{}",
                runtime::utils::value_type_name(target),
                COUNTER.fetch_add(1, Ordering::Relaxed)
            )
        }
    };
    objat_instance(Value::str(which_str), is_value_type)
}

/// An `ObjAt` (or `ValueObjAt`) carrying the identity text `text`.
// Cost: O(1) (one instance allocation).
fn objat_instance(text: Value, is_value_type: bool) -> Value {
    // Keyed by the interned name directly: a `String`-keyed map would
    // allocate the key and a hash table, then intern it again.
    let mut attrs = crate::value::AttrMap::with_capacity(1);
    attrs.insert(crate::sym!("WHICH"), text);
    let objat_class = if is_value_type {
        crate::sym!("ValueObjAt")
    } else {
        crate::sym!("ObjAt")
    };
    Value::make_instance(objat_class, attrs)
}

thread_local! {
    /// [`package_which_text`]'s memo, per thread: the rendered identity text
    /// of each type object asked for, keyed by its name.
    static PACKAGE_WHICH_TEXT: std::cell::RefCell<rustc_hash::FxHashMap<Symbol, Value>> =
        std::cell::RefCell::new(rustc_hash::FxHashMap::default());
}

/// The identity text of the type object `name` (`Int|U3168000000123`): its
/// user-facing name and the id of its identity name, which strips the
/// default-parameterization mark so a pun and its role share one.
// Cost: O(1) expected on a hit; O(n) on the first ask, n = the name's length.
fn package_which_text(name: Symbol) -> Value {
    if let Some(text) = PACKAGE_WHICH_TEXT.with(|memo| memo.borrow().get(&name).cloned()) {
        return text;
    }
    let resolved = name.resolve();
    let key = type_identity_name(&resolved);
    let id = if key.len() == resolved.len() {
        name.id()
    } else {
        Symbol::intern(&key).id()
    };
    let text = Value::str(format!(
        "{}|U{}",
        crate::value::user_facing_type_name(&resolved),
        crate::value::which_id::shown(id as u64)
    ));
    PACKAGE_WHICH_TEXT.with(|memo| memo.borrow_mut().insert(name, text.clone()));
    text
}

/// The type name in a QuantHash's identity, `Set[Int]` for a parameterized one.
// Cost: O(n), n = chars of the name.
fn quanthash_type(target: &Value) -> std::borrow::Cow<'static, str> {
    crate::value::quanthash_render::quanthash_type_name(target).unwrap_or_default()
}
