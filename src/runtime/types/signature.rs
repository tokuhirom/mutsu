use super::*;
use crate::value::ValueMap;

pub(in crate::runtime) fn positional_values_from_unpack_target(value: &Value) -> Vec<Value> {
    // A variable passed by reference (e.g. `f(@a)` / `f($items)`) arrives as a
    // varref Capture wrapping the real value; unwrap before destructuring.
    if let Some((_, inner)) = varref_from_value(value) {
        return positional_values_from_unpack_target(&inner);
    }
    // `grep` promotes each matched source slot to a shared `ContainerRef` cell so a
    // writeback loop can mutate through it. A later destructuring bind of that element
    // (`@a.grep(...); @a.map(-> [$x, $y] {...})`) has to look through the cell, or it
    // sees one opaque value and reports "Too few positional arguments".
    if let ValueView::ContainerRef(cell) = value.view() {
        let inner = cell.load();
        return positional_values_from_unpack_target(&inner);
    }
    // An array/hash ELEMENT read wraps a non-itemized-by-kind value (a `Seq`
    // has no `ArrayKind`-style itemized flag of its own) in `Value::Scalar` to
    // mark it as itemized for ordinary consumers. Sub-signature destructuring
    // must still see through it: `@a[0] = "x y z".split(/\s+/); -> [$a,$b,$c]
    // {...}(@a[0])` binds `$a`/`$b`/`$c` in real Raku exactly as it would for
    // the un-itemized Seq (mirrors the itemized-`Array`/"`$(3, 4)`" case
    // already handled by the arms below via `ArrayKind::is_itemized()`).
    let value = value.descalarize();
    match value.view() {
        ValueView::Capture { positional, .. } => (*positional).clone(),
        // For sub-signature destructuring, a list is always taken apart
        // element-wise even when itemized — e.g. `$(3, 4)` or an array variable
        // bound to a single destructuring positional via the single-argument
        // rule. `value_to_list` would otherwise return an itemized list as a
        // single opaque element, which fails the destructuring arity check.
        ValueView::Array(data, _) => data.items().to_vec(),
        ValueView::Seq(items) => items.to_vec(),
        ValueView::Slip(items) => items.to_vec(),
        // `Hash.Capture` is purely named: no positional part.
        ValueView::Hash(..) => Vec::new(),
        // A `Match` destructures through its `.Capture`: the positional
        // captures are its positional part (`-> ($a, $b) {...}($/)`).
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Match") => match attributes.as_map().get(crate::sym!("list")).map(Value::view) {
            Some(ValueView::Array(data, _)) => data.items().to_vec(),
            _ => Vec::new(),
        },
        // A plain scalar has no positional part: its `.Capture` is empty, so
        // `sub f($x ($a)) {}; f('abc')` fails to bind in Rakudo rather than
        // unpacking the value as a one-element list.
        ValueView::Str(..)
        | ValueView::Int(..)
        | ValueView::BigInt(..)
        | ValueView::Num(..)
        | ValueView::Bool(..)
        | ValueView::Rat(..)
        | ValueView::FatRat(..) => Vec::new(),
        // An object's default `.Capture` (`Mu.Capture`) is its public
        // attributes as NAMED parts, with no positional part: `-> C (:$a) {}`
        // takes `C.new` apart by name and leaves nothing positional over.
        // (A class with its own `.Capture` was already converted by
        // `coerce_via_user_capture` before this point.)
        ValueView::Instance { .. } => Vec::new(),
        _ => crate::runtime::value_to_list(value),
    }
}

/// Whether a sub-signature destructures a `Pair` purely by its named parts, as
/// `Pair (:key($k), :value($v))` does.
///
/// A `Pair`'s capture is `\(:key(…), :value(…))` — two named parts and no
/// positional one (`(2 => 'x').Capture.list` is `()` in rakudo) — but
/// `positional_values_from_unpack_target` reports the pair itself as a
/// one-element positional list, which the positional-destructure forms rely on.
/// So such a sub-signature leaves that element unconsumed by construction, and
/// the leftover-positional check has to sit this one out.
fn destructures_pair_by_name(value: &Value, sub_params: &[ParamDef]) -> bool {
    matches!(
        value.unwrap_varref().deref_container().descalarize().view(),
        ValueView::Pair(..) | ValueView::ValuePair(..)
    ) && !sub_params.is_empty()
        && sub_params.iter().all(|p| p.named)
}

/// Whether an all-named sub-signature is destructuring a `Hash`/`Map`, as
/// `%patch (:$op, :@path)` does.
///
/// The `Pair` story above, one level out: an `Associative`'s capture has no
/// POSITIONAL part either (rakudo's `{:x(1), :y(2)}.Capture.list` is `()`,
/// and its `.hash` holds the entries), but
/// `positional_values_from_unpack_target` reports one element per entry —
/// the shape the positional-destructure forms read. So an all-named
/// sub-signature leaves every entry unconsumed by construction and the
/// leftover-positional check has to sit this one out too. A slurpy counts as
/// "named" here only in the sense that it does not make the sub-signature
/// positional; which slurpy it is decides the entry check below.
fn destructures_associative_by_name(value: &Value, sub_params: &[ParamDef]) -> bool {
    matches!(
        value.unwrap_varref().deref_container().descalarize().view(),
        ValueView::Hash(_)
    ) && !sub_params.is_empty()
        && sub_params.iter().all(|p| p.named || p.slurpy)
}

/// Every entry of an `Associative` unpack target is a NAMED part of its
/// capture, so one the sub-signature does not name is an unaccounted named
/// argument and the candidate does not match — rakudo rejects
/// `%h (:$x!)` against `{:x(1), :y(2)}` exactly as it rejects a surplus named
/// argument at a call. A named slurpy (`*%rest`) accepts the remainder; a
/// POSITIONAL slurpy (`*@rest`) does not, since there are no positional parts
/// for it to take.
fn associative_entries_all_named(value: &Value, sub_params: &[ParamDef]) -> bool {
    if sub_params
        .iter()
        .any(|p| p.slurpy && (p.named || p.name.starts_with('%')))
    {
        return true;
    }
    let entries = named_values_from_unpack_target(value);
    entries.keys().all(|key| {
        sub_params
            .iter()
            .any(|pd| named_param_addresses_key(pd, key))
    })
}

/// Whether `pd` — a sub-signature parameter — is the one that consumes the
/// entry `key`. `:$op` spells the name in `pd.name` with its sigil; the rename
/// form `:op($o)` puts the SOURCE name there instead, with the target in its
/// sub-signature (see [`is_named_rename_sub_signature`]). Either way `pd.name`
/// is what the entry has to match, sigil-stripped.
fn named_param_addresses_key(pd: &ParamDef, key: &str) -> bool {
    if !pd.named {
        return false;
    }
    let stripped = pd
        .name
        .strip_prefix(['$', '@', '%', '&'])
        .unwrap_or(&pd.name);
    stripped == key || pd.name == key
}

pub(in crate::runtime) fn varref_from_value(value: &Value) -> Option<(String, Value)> {
    indexed_varref_from_value(value).map(|(name, inner, _)| (name, inner))
}

pub(in crate::runtime) fn indexed_varref_from_value(
    value: &Value,
) -> Option<(String, Value, Option<usize>)> {
    let (name, inner, index) = value.as_varref()?;
    Some((name.resolve(), inner.clone(), index.map(|i| i as usize)))
}

/// Wrap an integer value to fit within a native integer type's range
/// for function parameter binding. A declared native type uses the core type
/// with the same REPR width and signedness, resolved through its `NativeDecl`.
/// For full-width native types (int/int64/uint/uint64), out-of-range values
/// cause an error (cannot unbox too-wide bigint into native integer).
///
/// `pub(crate)`, not `pub(in crate::runtime)`: the light-call fast paths
/// (`crate::vm::vm_call_light`, `vm_call_light_typed`) reuse this exact
/// coercion for a `int`-typed parameter (#8686 Phase 0) instead of
/// re-deriving the Bool-unbox/range-check/wrap logic.
pub(crate) fn wrap_native_int_for_binding(
    interpreter: &Interpreter,
    constraint: &str,
    val: Value,
) -> Result<Value, crate::value::RuntimeError> {
    use crate::runtime::native_types;
    use num_bigint::BigInt as NumBigInt;
    use num_traits::ToPrimitive;

    let (base, _) = strip_type_smiley(constraint);
    let Some(native_type) = interpreter.types.native_int_binding_type(constraint) else {
        return Ok(val);
    };
    // A native parameter binds the bare value, never an item: an anonymous
    // `my $ = 200` argument arrives itemized. (A container cell passes
    // through untouched below -- an `int $pos is rw` parameter binds it.)
    // An Int-valued enum (Bool included) unboxes to its integer before
    // native-int wrapping, so `sub f(int $x); f(True)` binds 1 and
    // `f(E::B)` binds B's value, like raku (#9533).
    let val = crate::native_values::unbox_enum_to_native_int(val.into_descalarized());
    // Type objects cannot be unboxed to native types
    if let ValueView::Package(pkg_name) = val.view() {
        return Err(crate::value::RuntimeError::new(format!(
            "Cannot unbox a type object ({}) to {}.",
            pkg_name.resolve(),
            base
        )));
    }
    let big_val = match val.view() {
        // The common case, machine arithmetic and no allocation. An `Int` is
        // always in range for the full-width types (the overflow errors below
        // are about `BigInt`s), and the narrower ones wrap.
        ValueView::Int(n) => {
            return Ok(crate::native_values::wrap_native_int_value(native_type, n).unwrap_or(val));
        }
        ValueView::BigInt(n) => (**n).clone(),
        _ => return Ok(val),
    };
    if native_types::is_in_native_range(native_type, &big_val) {
        return Ok(val);
    }
    // Full-width signed native types don't wrap — they should throw on overflow.
    if matches!(native_type, "int" | "int64") {
        return Err(crate::value::RuntimeError::cannot_unbox_bigint(
            big_val.bits(),
        ));
    }
    // Full-width unsigned types: positive overflow throws, negative values wrap.
    if matches!(native_type, "uint" | "uint64") && big_val > NumBigInt::from(0u64) {
        return Err(crate::value::RuntimeError::cannot_unbox_bigint(
            big_val.bits(),
        ));
    }
    let wrapped = native_types::wrap_native_int(native_type, &big_val);
    Ok(wrapped
        .to_i64()
        .map(Value::int)
        .unwrap_or_else(|| Value::bigint(wrapped)))
}

/// Strip the [`Value::varref`] wrapper the caller tagged an lvalue argument
/// with, once the binder has taken the source name it needs. On the light-call
/// path this runs once per parameter, so it must not materialize the name.
#[inline]
pub(crate) fn unwrap_varref_value(value: Value) -> Value {
    match value.as_varref() {
        Some((_, inner, _)) => inner.clone(),
        None => value,
    }
}

/// Flatten a list of RAW caller arguments for `*@` (flattening slurpy)
/// parameter binding / a slurpy-taking builtin (`sprintf`, `catdir`, ...).
/// Every caller of this function passes un-pre-processed values (an
/// argument list, or a single argument wrapped in a one-element slice) --
/// preserve that contract when adding a new call site.
///
/// A **real Array** (the `[...]` constructor or an `@`-var) contributes its
/// OWN elements to `out`, one level, and no further: every element of a
/// real Array lives in an implicit Scalar container in Raku, so a nested
/// Array element is never itself decomposed (`f [[1,2],[3,4]]` is 2
/// elements, not 4; `f [1,[2,3]]` is `1, $[2,3]`, not `1, 2, 3`;
/// `sprintf("%d %d %d", @a)` where `@a = 1,2,3` still sees 3 elements).
/// A **List** (uncontainerized -- `(1,(2,3))`, Seq, Slip, Range) flattens
/// fully, recursively. An itemized container (`$(...)`, `$[...]`) is
/// preserved as a single element.
/// Collect one `*@` argument that is genuinely lazy into `items`, noting its
/// index in `lazy_slots`, and answer whether it was one. A Slip contributes
/// its elements, each checked the same way (`g(0, |(1 ... *))`); a lazy
/// list or an unbounded Range is kept whole as a lazy part. Anything else is
/// left to [`flatten_into_slurpy`].
///
/// Cost: O(k), k = elements of a Slip argument; O(1) otherwise.
pub(crate) fn collect_lazy_slurpy_arg(
    arg: &Value,
    items: &mut Vec<Value>,
    lazy_slots: &mut Vec<usize>,
) -> bool {
    let lazy_part = |v: &Value| -> Option<Value> {
        match v.view() {
            ValueView::LazyList(ll) if ll.renders_lazy_placeholder() => Some(v.clone()),
            _ => crate::runtime::unbounded_range::lazy_list(v)
                .map(|ll| Value::lazy_list(crate::gc::Gc::new(ll))),
        }
    };
    if let ValueView::Slip(elems) = arg.view() {
        if !elems.iter().any(|e| lazy_part(e).is_some()) {
            return false;
        }
        for elem in elems.iter() {
            if let Some(part) = lazy_part(elem) {
                lazy_slots.push(items.len());
                items.push(part);
            } else {
                flatten_into_slurpy(std::slice::from_ref(elem), items);
            }
        }
        return true;
    }
    match lazy_part(arg) {
        Some(part) => {
            lazy_slots.push(items.len());
            items.push(part);
            true
        }
        None => false,
    }
}

pub(crate) fn flatten_into_slurpy(values: &[Value], out: &mut Vec<Value>) {
    for val in values {
        match val.view() {
            ValueView::Array(_, kind) if kind.is_itemized() => {
                out.push(val.clone());
            }
            ValueView::Array(arr, kind) if kind.is_real_array() => {
                out.extend(arr.iter().cloned());
            }
            ValueView::Array(arr, _kind) => {
                flatten_into_slurpy(&arr, out);
            }
            // A Hash/Map that is not itemized (a `{...}`/`%h` argument, not a
            // `$h` scalar) flattens into its Pairs, like any other Iterable.
            ValueView::Hash(map) if !val.hash_is_itemized() => {
                out.extend(
                    map.map
                        .iter()
                        .map(|(k, v)| Value::pair(k.to_string(), v.clone())),
                );
            }
            // A `$`-held Seq (`$s.item`) is one item (ADR-21448 D3).
            ValueView::Seq(_) if val.is_item_seq() => out.push(val.clone()),
            ValueView::Seq(items) => {
                flatten_into_slurpy(&items, out);
            }
            ValueView::Slip(items) => {
                flatten_into_slurpy(&items, out);
            }
            ValueView::Range(a, b) => {
                let end = if b == i64::MAX {
                    b.min(a.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
                } else {
                    b
                };
                if end >= a {
                    for i in a..=end {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::RangeExcl(a, b) => {
                let end = if b == i64::MAX {
                    b.min(a.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
                } else {
                    b
                };
                if end > a {
                    for i in a..end {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::RangeExclStart(a, b) => {
                let start = a.saturating_add(1);
                let end = if b == i64::MAX {
                    b.min(start.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
                } else {
                    b
                };
                if end >= start {
                    for i in start..=end {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::RangeExclBoth(a, b) => {
                let start = a.saturating_add(1);
                let end = if b == i64::MAX {
                    b.min(start.saturating_add(crate::runtime::utils::MAX_LAZY_RANGE_PREFIX))
                } else {
                    b
                };
                if end > start {
                    for i in start..end {
                        out.push(Value::int(i));
                    }
                }
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                // Only integer-endpoint ranges expand via the fast Int path. A
                // string range (`"a".."z"`) must expand as its character/string
                // sequence, so delegate to `value_to_list` which knows how (a
                // plain `to_int` would collapse both endpoints to 0).
                if matches!(
                    (start.as_ref().view(), end.as_ref().view()),
                    (ValueView::Int(_), ValueView::Int(_))
                ) {
                    // Both endpoints are `Int` (i64), which cannot represent
                    // an infinite range (that would be a `Num` Inf/Whatever
                    // endpoint, handled by the `value_to_list` fallback
                    // below) — so this range is always finite and expands
                    // in full, uncapped.
                    let a = crate::runtime::to_int(start);
                    let b = crate::runtime::to_int(end);
                    let s = if excl_start { a + 1 } else { a };
                    let e = if excl_end { b } else { b + 1 };
                    for i in s..e {
                        out.push(Value::int(i));
                    }
                } else {
                    out.extend(crate::runtime::utils::value_to_list(val));
                }
            }
            _ => {
                out.push(val.clone());
            }
        }
    }
}

pub(crate) fn make_varref_value(name: String, value: Value, source_index: Option<usize>) -> Value {
    Value::varref(Symbol::intern(&name), value, source_index.map(|i| i as u32))
}

/// Sentinel prefix marking a `*@v is rw`/`is raw` slurpy element writeback entry
/// inside the `rw_bindings` list. A slurpy `is raw`/`is rw` param aliases each
/// caller argument: when the body mutates `@v[i]` (or `for @v { $_++ }`), the
/// new value must flow back to the i-th caller source. A plain `(param, source)`
/// rw-binding can't express this (the whole slurpy array maps to many distinct
/// sources, possibly at distinct indices), so each element gets its own entry
/// whose `param_name` encodes the slurpy env key, the element index in the
/// slurpy array, and the index within the source (for an array source). The
/// `source_name` stays clean (`"a"`, `"@arr"`) so the call-site
/// `pending_rw_writeback_sources` collection refreshes the right caller slot.
const SLURPY_RW_MARKER: &str = "\u{1}S\u{1}";

/// Encode a slurpy element writeback into an `rw_bindings` param-name slot.
/// `slurpy_key` is the callee env key (`"@v"`), `elem_idx` the element's position
/// in the slurpy array, `src_idx` the index within an array source (`None` for a
/// scalar source).
pub(in crate::runtime) fn encode_slurpy_rw_param(
    slurpy_key: &str,
    elem_idx: usize,
    src_idx: Option<usize>,
) -> String {
    let src = match src_idx {
        Some(i) => i as i64,
        None => -1,
    };
    format!("{SLURPY_RW_MARKER}{slurpy_key}\u{1}{elem_idx}\u{1}{src}")
}

const CAPTURE_NAMED_RW_MARKER: &str = "\u{1}N\u{1}";

/// Encode the writeback of a NAMED argument a `|c` capture keeps as the
/// caller's container (`capture_named_container`): `capture_key` is the
/// callee env key of the capture, `name` the named argument's key.
pub(in crate::runtime) fn encode_capture_named_rw_param(capture_key: &str, name: &str) -> String {
    format!("{CAPTURE_NAMED_RW_MARKER}{capture_key}\u{1}{name}")
}

/// Decode [`encode_capture_named_rw_param`]: `(capture_key, name)`, or `None`
/// for any other `rw_bindings` param-name.
pub(crate) fn decode_capture_named_rw_param(param: &str) -> Option<(&str, &str)> {
    param
        .strip_prefix(CAPTURE_NAMED_RW_MARKER)?
        .split_once('\u{1}')
}

/// Decode a slurpy element writeback param-name. Returns
/// `(slurpy_key, elem_idx, src_idx)` or `None` if `param` is an ordinary
/// rw-binding param name.
pub(crate) fn decode_slurpy_rw_param(param: &str) -> Option<(&str, usize, Option<usize>)> {
    let rest = param.strip_prefix(SLURPY_RW_MARKER)?;
    // From the right: src, elem, key. The key (`"@v"`) never contains \u{1}.
    let mut parts = rest.rsplitn(3, '\u{1}');
    let src = parts.next()?;
    let elem = parts.next()?;
    let key = parts.next()?;
    let elem_idx: usize = elem.parse().ok()?;
    let src_idx = match src.parse::<i64>().ok()? {
        i if i >= 0 => Some(i as usize),
        _ => None,
    };
    Some((key, elem_idx, src_idx))
}

// The sigilless alias/readonly keys have one definition, in `runtime::utils`,
// built through `MetaNs` so the key symbol is memoized rather than formatted
// per use (#8087). Re-exported here because this module's neighbours reach for
// them unqualified through `use super::*`.
pub(in crate::runtime) use crate::runtime::utils::sigilless_readonly_key;

/// What a list element holds, through the container a variable put it in.
/// `List.Capture` takes a Pair the list holds in a container (`('?', $p)`)
/// as a named argument, like a literal one, so destructuring a list looks
/// through the container on both the positional and the named side.
// Cost: O(1).
fn list_item_content(item: &Value) -> Value {
    item.unwrap_varref().deref_container().into_descalarized()
}

/// Collect the `Pair`/`ValuePair` elements of a list into a named map. Used
/// when a list of pairs is destructured by named sub-signature params.
fn pairs_in_list_to_named(items: &[Value]) -> ValueMap {
    let mut out = ValueMap::default();
    for item in items {
        let item = list_item_content(item);
        match item.view() {
            ValueView::Pair(key, val) => {
                out.insert(key.clone(), val.clone());
            }
            ValueView::ValuePair(key, val) => {
                out.insert(key.to_string_value(), val.clone());
            }
            _ => {}
        }
    }
    out
}

pub(in crate::runtime) fn named_values_from_unpack_target(value: &Value) -> ValueMap {
    // Unwrap a varref Capture (a by-reference variable argument) to the real
    // value before extracting named entries.
    if let Some((_, inner)) = varref_from_value(value) {
        return named_values_from_unpack_target(&inner);
    }
    // An itemized aggregate (a Pair's value `:o([...])`, an element read) is
    // taken apart by its content, as `positional_values_from_unpack_target`
    // does: `:o(@)! (',', *%term)` nested in a sub-signature.
    // A value held in a shared Scalar cell (a Pair built from `k => $v`
    // aliases `$v`'s container, so `$pair.Hash<k>` is that cell) is taken
    // apart by its content, as `positional_values_from_unpack_target` does.
    // Without this, multi dispatch saw no named parts in `% (:%k! (:$x!))`
    // while the binder (which deconts) bound the same value fine (#19776).
    if let ValueView::ContainerRef(cell) = value.view() {
        return named_values_from_unpack_target(&cell.load());
    }
    let value = value.descalarize();
    match value.view() {
        ValueView::Capture { named, .. } => (*named).clone(),
        ValueView::Hash(map) => map.map.clone(),
        ValueView::Pair(key, val) => {
            let mut out = ValueMap::default();
            out.insert(key.clone(), val.clone());
            out.insert("key".to_string(), Value::str(key.clone()));
            out.insert("value".to_string(), val.clone());
            out
        }
        // A `ValuePair` destructures exactly like a `Pair` — the two differ only
        // in whether the *call site* meant the pair as a named argument, which is
        // nothing to do with `Pair.Capture`. A hash entry (`%h.map(-> (:$k) {...})`)
        // arrives as a ValuePair, so without this arm it bound nothing.
        ValueView::ValuePair(key, val) => {
            let mut out = ValueMap::default();
            out.insert(key.to_string_value(), (*val).clone());
            out.insert("key".to_string(), (*key).clone());
            out.insert("value".to_string(), (*val).clone());
            out
        }
        // A list of Pairs (e.g. `(a => 1, b => 2)`) destructured by named
        // params `(:$a, :$b)` binds each pair's key to its value.
        ValueView::Array(data, _) => pairs_in_list_to_named(data.items()),
        ValueView::Seq(items) => pairs_in_list_to_named(&items),
        ValueView::Slip(items) => pairs_in_list_to_named(&items),
        // A `Match`'s named part is its named captures (`-> (:$key) {...}`
        // as an `.subst` replacement, Lumberjack's formatter), not its
        // object attributes.
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Match") => match attributes.as_map().get(crate::sym!("named")).map(Value::view) {
            Some(ValueView::Hash(map)) => map.map.clone(),
            _ => ValueMap::default(),
        },
        ValueView::Instance { attributes, .. } => HashMap::from(&*attributes.as_map()),
        _ => ValueMap::default(),
    }
}

pub(in crate::runtime) fn extract_named_from_unpack_target(
    interpreter: &mut Interpreter,
    value: &Value,
    name: &str,
) -> Option<Value> {
    let named = named_values_from_unpack_target(value);
    let lookup_name = name
        .strip_prefix('$')
        .or_else(|| name.strip_prefix('@'))
        .or_else(|| name.strip_prefix('%'))
        .or_else(|| name.strip_prefix('&'))
        .unwrap_or(name);
    if let Some(v) = named.get(name) {
        return Some(v.clone());
    }
    if let Some(v) = named.get(lookup_name) {
        return Some(v.clone());
    }
    // A Capture or a Hash carries its named entries in its map: a name it does
    // not hold is absent, not a method of the container (`Bool :$cache` must
    // not read `Capture.cache`).
    if matches!(
        value.view(),
        ValueView::Capture { .. } | ValueView::Hash(..)
    ) {
        return None;
    }
    interpreter
        .call_method_with_values(value.clone(), name, Vec::new())
        .ok()
}

/// Evaluate a subsignature parameter's `where` constraint against a candidate
/// value during multi dispatch.  Mirrors the top-level positional `where`
/// handling in `args_match_param_types`.
fn where_constraint_matches(
    interpreter: &mut Interpreter,
    where_expr: &Expr,
    pd: &ParamDef,
    candidate: &Value,
) -> Result<bool, RuntimeError> {
    let saved = interpreter.env.clone();
    interpreter.env.insert("_".to_string(), candidate.clone());
    // The key of a rename (`left` of `:left($ll)`) is no variable, so it must not
    // shadow an unrelated `$left` an earlier parameter bound.
    if !pd.name.is_empty() && !is_named_rename_sub_signature(pd) {
        interpreter.env.insert(pd.storage_name().into_owned(), candidate.clone());
    }
    let ok = match where_expr {
        Expr::AnonSub { body, .. } => {
            // A `where { ... }` block may reference placeholder parameters
            // (e.g. `$^n`).  In a where clause there is a single value under
            // test, so bind every placeholder referenced in the block to the
            // candidate value (sigil-stripped to the raw `^name` env key). The
            // placeholder is read-only, so `where { $^x = ... }` dies.
            let mut ph_keys: Vec<String> = Vec::new();
            for ph in crate::ast::collect_placeholders(body)
                .iter()
                .chain(crate::ast::collect_where_assign_placeholders(body).iter())
            {
                let key = ph
                    .trim_start_matches(|c: char| "$@%&".contains(c))
                    .to_string();
                if !ph_keys.contains(&key) {
                    ph_keys.push(key);
                }
            }
            for key in &ph_keys {
                interpreter.env.insert(key.clone(), candidate.clone());
                interpreter.lexicals.mark_readonly(key);
            }
            let r = {
                let ev = interpreter.eval_param_where_value(pd, false);
                interpreter.where_truthy(ev)
            };
            for key in &ph_keys {
                interpreter.lexicals.unmark_readonly(key);
            }
            r
        }
        Expr::MethodCall { target, .. } if matches!(target.as_ref(), Expr::Var(name) if name == "_") =>
        {
            let ev = interpreter.eval_param_where_value(pd, false);
            interpreter.where_truthy(ev)
        }
        _ => {
            let ev = interpreter.eval_param_where_value(pd, false);
            interpreter.where_smartmatch(candidate, ev)
        }
    };
    interpreter.env = saved;
    ok
}

pub(in crate::runtime) fn sub_signature_matches_value(
    interpreter: &mut Interpreter,
    sub_params: &[ParamDef],
    value: &Value,
) -> Result<bool, RuntimeError> {
    // A `where` of one sub-parameter may name the sub-parameters bound before
    // it (`:left($rl) where { compare $ll, $rl }`), so each candidate is bound
    // by name while the match runs; the env is put back afterwards.
    if !sub_params.iter().any(|pd| pd.where_constraint.is_some()) {
        return sub_signature_matches_value_unbound(interpreter, sub_params, value);
    }
    let saved = interpreter.env.clone();
    let matched = sub_signature_matches_value_unbound(interpreter, sub_params, value);
    interpreter.env = saved;
    matched
}

/// Bind the variables a destructuring sub-signature introduces to the parts of
/// `value` they take, so a LATER parameter's `where` can name them during
/// multi dispatch (`GeGt $r (:left($rl) where { compare $ll, $rl }, |)` after
/// `GeGt $l (:left($ll), |)`). Names only: no readonly marks, no checks (the
/// caller has just matched `value` against `sub_params`).
// Cost: O(p), p = the sub-signature's parameters.
pub(in crate::runtime) fn bind_sub_signature_names_for_dispatch(
    interpreter: &mut Interpreter,
    sub_params: &[ParamDef],
    value: &Value,
) {
    let value = &interpreter.coerce_via_user_capture(&value.deref_container());
    let positional = drop_pairs_captured_as_named(value, positional_values_from_unpack_target(value));
    let mut positional_idx = 0usize;
    for pd in sub_params {
        if pd.slurpy {
            continue;
        }
        let candidate = if pd.named {
            extract_named_from_unpack_target(interpreter, value, &pd.name)
        } else {
            let v = positional.get(positional_idx).cloned();
            positional_idx += 1;
            v
        };
        if let Some(candidate) = candidate {
            bind_sub_param_candidate_names(interpreter, pd, &candidate);
        }
    }
}

/// Bind the variables a sub-parameter introduces (its own name, or the
/// `:key($var)` rename targets) to its candidate for later `where` checks.
fn bind_sub_param_candidate_names(interpreter: &mut Interpreter, pd: &ParamDef, candidate: &Value) {
    if is_named_rename_sub_signature(pd) {
        if let Some(sub) = &pd.sub_signature {
            for leaf in sub {
                bind_sub_param_candidate_names(interpreter, leaf, candidate);
            }
        }
    } else if !pd.name.is_empty() && !pd.name.starts_with("__") {
        interpreter
            .env
            .insert(pd.storage_name().into_owned(), candidate.clone());
    }
}

/// An object destructured by an all-named sub-signature (`Ge (:$left, |)`) is
/// unpacked through its `Capture`: the named parts are its PUBLIC attributes,
/// so one the sub-signature does not name is an unaccounted named argument
/// (rakudo: "Unexpected named argument 'right' passed in sub-signature"),
/// unless a `|`/`*%` slurpy takes it. Anything else keeps the value as is.
// Cost: O(a), a = the class's attributes; only for an Instance and an all-named sub-signature.
fn object_as_public_capture(
    interpreter: &mut Interpreter,
    sub_params: &[ParamDef],
    value: Value,
) -> Value {
    if sub_params.is_empty() || !sub_params.iter().all(|p| p.named || p.slurpy) {
        return value;
    }
    let unwrapped = value.unwrap_varref();
    if !matches!(unwrapped.view(), ValueView::Instance { .. }) {
        return value;
    }
    match interpreter.try_interpreter_capture(unwrapped) {
        Some(Ok(capture)) if matches!(capture.view(), ValueView::Capture { .. }) => capture,
        _ => value,
    }
}

fn sub_signature_matches_value_unbound(
    interpreter: &mut Interpreter,
    sub_params: &[ParamDef],
    value: &Value,
) -> Result<bool, RuntimeError> {
    let value = interpreter.coerce_via_user_capture(value);
    interpreter.reify_unread_lists(value.unwrap_varref())?;
    let value = &object_as_public_capture(interpreter, sub_params, value);
    let mut positional = positional_values_from_unpack_target(value);
    // A `Pair` element of a list is a named part of that list's Capture
    // (`('item', :over-ride)` is `\('item', :over-ride)`), so once the
    // sub-signature takes named parameters it is not a positional element.
    // This holds whether or not the sub-signature takes named parameters: the
    // binder (`drop_pairs_captured_as_named`) never offers a Pair positionally,
    // so dispatch has to agree or it selects a candidate whose bind then dies
    // (`*@rhs (%, *@)` over a flattened Hash, CSS::Module's calc `type`).
    if matches!(
        value.unwrap_varref().deref_container().descalarize().view(),
        ValueView::Array(..) | ValueView::Seq(..)
    ) {
        // The Pairs set aside are named parts of the Capture: a sub-signature
        // that neither names one nor slurps named arguments rejects the list
        // (rakudo: "unexpected named arguments passed (getter,setter) in
        // sub-signature"), which is what lets a later candidate take it.
        let has_named_slurpy = sub_params.iter().any(|p| {
            p.slurpy && (p.named || p.name.starts_with('%') || p.name == "_capture" || p.sigilless)
        });
        let mut surplus_named = false;
        // An element held in an item container is looked through, as the
        // binder's `drop_pairs_captured_as_named` does (`('?', $pair)`).
        positional.retain(|v| match v.deref_container().view() {
            ValueView::Pair(key, _) => {
                surplus_named |= !sub_params.iter().any(|p| {
                    p.named && p.name.trim_start_matches(|c: char| "$@%&".contains(c)) == *key
                });
                false
            }
            ValueView::ValuePair(key, _) => {
                let key = key.to_string_value();
                surplus_named |= !sub_params.iter().any(|p| {
                    p.named
                        && p.name.trim_start_matches(|c: char| "$@%&".contains(c)) == key.as_str()
                });
                false
            }
            _ => true,
        });
        if surplus_named && !has_named_slurpy {
            return Ok(false);
        }
    }
    let mut positional_idx = 0usize;
    for pd in sub_params {
        if pd.slurpy {
            continue;
        }
        let candidate = if pd.named {
            extract_named_from_unpack_target(interpreter, value, &pd.name)
        } else if positional_idx < positional.len() {
            let v = positional[positional_idx].clone();
            positional_idx += 1;
            Some(v)
        } else {
            None
        };
        // An omitted parameter with a default always matches: the default is
        // evaluated at bind time, in the scope of the parameters bound before
        // it (`Str :$require = $model`), and it is not type-checked while
        // dispatching. Evaluating it here would see `$model` unbound.
        if candidate.is_none() && pd.default.is_some() {
            continue;
        }
        let Some(candidate) = candidate else {
            // Optional params are OK without a value.  Named parameters are
            // optional unless explicitly marked required (`:$x!`), so a missing
            // optional named arg must not fail the match.
            if pd.optional_marker || pd.default.is_some() || (pd.named && !pd.required) {
                continue;
            }
            return Ok(false);
        };
        if let Some(constraint) = &pd.type_constraint
            && !interpreter.type_matches_value(constraint, &candidate)
        {
            return Ok(false);
        }
        // A literal parameter (`:@op ('in', $x, *@v)`) matches only that value.
        if let Some(literal) = &pd.literal_value
            && candidate.deref_container() != *literal
        {
            return Ok(false);
        }
        // Sigil-based type constraints: an `@`-param requires a Positional
        // argument and a `%`-param requires an Associative one.  Without this a
        // scalar would wrongly bind to `@x`/`%h` during multi dispatch.
        if !pd.slurpy {
            if pd.name.starts_with('@')
                && !candidate.is_nil()
                && !interpreter.binds_to_positional_param(&candidate)
            {
                return Ok(false);
            }
            if pd.name.starts_with('%')
                && !candidate.is_nil()
                && !interpreter.type_matches_value("Associative", &candidate)
            {
                return Ok(false);
            }
            if pd.sigil_carrying_name().starts_with('&')
                && !interpreter.type_matches_value("Callable", &candidate)
            {
                return Ok(false);
            }
        }
        // Implicit Any constraint: untyped $ parameters reject Junction type objects
        if pd.type_constraint.is_none()
            && !pd.name.starts_with('@')
            && !pd.name.starts_with('%')
            && !pd.name.starts_with('&')
            && !pd.slurpy
            && !interpreter.type_matches_value("Any", &candidate)
        {
            return Ok(false);
        }
        // A named parameter's parens are either a RENAME/alias target
        // (`:key($k)`, `:die(:$throw)`) or a genuine destructure
        // (`:$value (:key($d), ...)`). The parser records that source-level
        // distinction in `named_alias`; only the latter takes the candidate
        // apart. Treating a rename as a destructure asks the candidate for a
        // positional element it does not have, so a signature that binds fine
        // would be rejected during dispatch matching.
        if let Some(sub) = &pd.sub_signature
            && !named_param_parens_accept(interpreter, pd, sub, &candidate)?
        {
            return Ok(false);
        }
        // The trailing parens of a named part (`:o(@)! (',', *%term)`) unpack
        // its value as well; a value they do not fit rejects the candidate.
        if let Some(outer) = &pd.outer_sub_signature
            && !sub_signature_matches_value(interpreter, outer, &candidate)?
        {
            return Ok(false);
        }
        if sub_params.iter().any(|p| p.where_constraint.is_some()) {
            bind_sub_param_candidate_names(interpreter, pd, &candidate);
        }
        if let Some(where_expr) = &pd.where_constraint
            && !where_constraint_matches(interpreter, where_expr, pd, &candidate)?
        {
            return Ok(false);
        }
    }
    // An all-named destructure of an `Associative` consumes no positional
    // element by construction, so its entries are checked as NAMED arguments
    // instead — which is what rakudo does, and what makes
    // `multi sub p(%patch (:$op!, :@path!))` (every `Crane::Patch` operation
    // candidate) match a plain hash argument at all.
    if destructures_associative_by_name(value, sub_params) {
        return Ok(associative_entries_all_named(value, sub_params));
    }
    // If there are unconsumed positional elements and no slurpy param, the match
    // fails — unless this is an all-named destructure of a Pair, which consumes
    // no positional element by construction (see `destructures_pair_by_name`).
    let has_slurpy = sub_params.iter().any(|p| !p.named && p.slurpy);
    if !has_slurpy
        && positional_idx < positional.len()
        && !destructures_pair_by_name(value, sub_params)
    {
        return Ok(false);
    }
    // Reject unexpected named arguments (for the multi-dispatch case where the
    // value is a Capture).  A named slurpy (`*%h`) accepts any named argument.
    // Read through the `VarRef` wrapper a variable argument arrives in, as the
    // positional/named extraction above already does — this used to skip any
    // `__mutsu_`-prefixed key instead, because a varref *was* a `Capture` whose
    // named map held the wrapper's magic keys.
    if let ValueView::Capture { named, .. } = value.unwrap_varref().view() {
        let has_named_slurpy = sub_params.iter().any(|p| {
            p.slurpy && (p.named || p.name.starts_with('%') || p.name == "_capture" || p.sigilless)
        });
        if !has_named_slurpy {
            for key in named.keys() {
                let consumed = sub_params.iter().any(|p| {
                    p.named && p.name.trim_start_matches(|c: char| "$@%&".contains(c)) == key
                });
                if !consumed {
                    return Ok(false);
                }
            }
        }
    }
    // Same rule for the Pair unpack: its capture is exactly `\(:key(…),
    // :value(…))`, so a sub-signature that names only one of the two leaves the
    // other unconsumed and does not match (rakudo rejects
    // `Pair (:key($k))` against `2 => 'x'` for that reason).
    if matches!(
        value.unwrap_varref().descalarize().view(),
        ValueView::Pair(..) | ValueView::ValuePair(..)
    ) {
        let has_named_slurpy = sub_params
            .iter()
            .any(|p| p.slurpy && (p.named || p.name.starts_with('%')));
        if !has_named_slurpy && sub_params.iter().any(|p| p.named) {
            for key in ["key", "value"] {
                let consumed = sub_params.iter().any(|p| {
                    p.named && p.name.trim_start_matches(|c: char| "$@%&".contains(c)) == key
                });
                if !consumed {
                    return Ok(false);
                }
            }
        }
    }
    Ok(true)
}

/// Bind a named parameter's sub-signature for renaming (e.g., `:a(:$b)`).
/// Unlike destructuring, the value is bound directly to each inner param.
/// Collect every caller-facing named-alias key in a (possibly nested) named
/// alias chain. `:variety(:style(:sort($x)))` yields `["style", "sort"]` — the
/// outermost name (`variety`) is the param's own match key and is handled by the
/// caller; every nested `:name(...)` level adds another key the caller may use.
pub(in crate::runtime) fn collect_nested_named_alias_keys(sub_params: &[ParamDef]) -> Vec<String> {
    let mut keys = Vec::new();
    let mut worklist: Vec<&ParamDef> = sub_params.iter().collect();
    let mut idx = 0;
    while idx < worklist.len() {
        let sp = worklist[idx];
        idx += 1;
        if sp.named {
            // The sigil is part of the VARIABLE's spelling, never of the key:
            // `:h(:@hi)` answers to `hi`. Stripping only a leading `:` left
            // `@hi` here, so the caller's `hi` matched nothing and the argument
            // was rejected as unexpected — while `:h(:$hi)`, whose inner name
            // carries no sigil, worked.
            keys.push(crate::ast::named_param_external_key(&sp.name).to_string());
        }
        if let Some(nested) = &sp.sub_signature {
            worklist.extend(nested.iter());
        }
    }
    keys
}

/// Whether `key` is one of [`collect_nested_named_alias_keys`]`(sub_params)`,
/// without building the list.
// Cost: O(a), a = parameters in the nested alias chain.
pub(in crate::runtime) fn nested_named_alias_has_key(sub_params: &[ParamDef], key: &str) -> bool {
    sub_params.iter().any(|sp| {
        (sp.named && crate::ast::named_param_external_key(&sp.name) == key)
            || sp
                .sub_signature
                .as_deref()
                .is_some_and(|nested| nested_named_alias_has_key(nested, key))
    })
}

/// Whether a named parameter uses the direct rename form (`:name($value)` or
/// `:name(:$value)`). An alias may also wrap a positional sub-signature, such
/// as `:value((:key($k), :value($v)))`; that outer value is an alias, but its
/// contents still require ordinary destructuring.
/// Whether a named parameter's parenthesised part accepts `candidate`.
///
/// A rename (`:key($k)`) always does. A rename onto a destructuring target
/// (`:value([$b, $c])`, parsed as a `named_alias` whose one positional target
/// carries its own sub-signature) hands the value to that target, so the
/// value must unpack to the TARGET's sub-signature; asking the value itself
/// for a positional element per target took `[5, 6]` apart one level too
/// deep. Anything else destructures the value directly (`:$x (Str $a)`).
pub(in crate::runtime) fn named_param_parens_accept(
    interpreter: &mut Interpreter,
    pd: &ParamDef,
    sub_params: &[ParamDef],
    candidate: &Value,
) -> Result<bool, RuntimeError> {
    if is_named_rename_sub_signature(pd) {
        return Ok(true);
    }
    if pd.named_alias && sub_params.len() == 1 && !sub_params[0].named {
        // `:value((:key($k), :value($v)))`: the single positional is itself an
        // anonymous destructure of the value. Matching it through a one-element
        // Array would drop a Pair value (a Pair in a list is a named part of the
        // list's Capture), so match the inner signature against the value itself.
        let only = &sub_params[0];
        if only.is_parens()
            && only.type_constraint.is_none()
            && let Some(inner) = &only.sub_signature
        {
            return sub_signature_matches_value(interpreter, inner, candidate);
        }
        return sub_signature_matches_value(
            interpreter,
            sub_params,
            &Value::array(vec![candidate.clone()]),
        );
    }
    sub_signature_matches_value(interpreter, sub_params, candidate)
}

pub(in crate::runtime) fn is_named_rename_sub_signature(pd: &ParamDef) -> bool {
    pd.named_alias
        && pd.sub_signature.as_ref().is_some_and(|sub| {
            // A chained alias (`:m(:matrix(:$c))`) nests one more rename
            // under the alias; only a positional destructure disqualifies.
            sub.iter()
                .all(|p| p.sub_signature.is_none() || (p.named && is_named_rename_sub_signature(p)))
        })
}

pub(in crate::runtime) fn bind_named_rename_sub_signature(
    interpreter: &mut Interpreter,
    sub_params: &[ParamDef],
    value: &Value,
    wrapper_traits: &[String],
) -> Result<(), RuntimeError> {
    // `is copy`/`is rw`/`is raw` on a renamed named param (`:target(:$actions)
    // is copy`) parses onto the *wrapper* `ParamDef` (name `target`) the
    // caller-facing key belongs to, never onto the leaf (`sub_pd`, name
    // `actions`) bound below — the leaf's own `.traits` is always empty. The
    // main per-candidate binder's readonly-marking loop walks only the
    // top-level `param_defs`, so for a renamed param it marks/unmarks
    // `target`, a symbol nothing ever reads or assigns; `actions` is left
    // exactly as the shared readonly table already had it — still marked
    // from an unrelated caller frame's own same-named readonly binding (or
    // any other frame on the stack), so an explicit `is copy` could still
    // fail "Cannot assign to a readonly variable" (tokuhirom/mutsu#8526,
    // FunctionalParsers). Mark/unmark the actual leaf here instead, from the
    // wrapper's traits threaded down through the recursion (a chained alias
    // like `:mil(:milli(:$millis)) is copy` only carries traits on the
    // outermost wrapper too).
    let leaf_has_mutable_trait = wrapper_traits
        .iter()
        .any(|t| t == "rw" || t == "copy" || t == "raw");
    let mark_leaf_readonly = |interpreter: &mut Interpreter, bind_name: &str| {
        if bind_name.starts_with(['@', '%', '!', '.']) {
            return;
        }
        if leaf_has_mutable_trait {
            interpreter.lexicals.unmark_readonly(bind_name);
        } else {
            interpreter.lexicals.mark_readonly(bind_name);
        }
    };
    for sub_pd in sub_params {
        if sub_pd.slurpy {
            continue;
        }
        let bind_name = &sub_pd.name;
        if bind_name.is_empty() {
            continue;
        }
        // A `@`/`%` leaf takes the aggregate itself, not the cell of the scalar
        // variable that held it: `np(33, :$k)` reaches `:offset(:@k)!` through
        // an exported proto's capture as a `ContainerRef` (Math::NumberTheory).
        let deref_leaf;
        let value = if bind_name.starts_with(['@', '%'])
            && matches!(value.view(), ValueView::ContainerRef(_))
        {
            deref_leaf = value.deref_container();
            &deref_leaf
        } else {
            value
        };
        // An `@` leaf binds a Seq through `.cache` exactly like a plain `:@x`
        // (`check_and_coerce_param_type`): the wrapper `ParamDef` carries the
        // caller-facing key, so its sigil never triggers that coercion.
        let seq_view;
        let mut seq_cached = false;
        let value = if bind_name.starts_with('@')
            && let ValueView::Seq(body) = value.view()
        {
            let body = std::sync::Arc::clone(&body);
            body.mark_cache_requested();
            seq_view = Value::seq_list_view(&body);
            seq_cached = true;
            &seq_view
        } else {
            value
        };
        // `:value((:key($k), :value($v)))` is an alias whose value is wrapped
        // in an anonymous positional sub-signature. The wrapper itself is not
        // a rename target; unpack it with the ordinary destructuring binder.
        // `:out([$a?, :pass($p) = True])` wraps the pattern in an anonymous `@`
        // (or `%`) parameter instead; it destructures the same way.
        if (sub_pd.is_parens()
            || sub_pd.target == crate::ast::ParamTarget::Brackets
            || sub_pd.name == "%")
            && let Some(nested) = &sub_pd.sub_signature
        {
            bind_sub_signature_from_value(interpreter, nested, value)?;
            continue;
        }
        // An UNSUPPLIED renamed named param arrives here with the outer
        // param's default (a type object — the outer alias name has no
        // sigil, so `missing_optional_param_value` cannot see the leaf's).
        // A sigiled leaf must instead bind its sigil's empty container,
        // exactly like a plain `:%tls`: `:ssl(:tls(%tls-in))` unsupplied
        // binds `%tls-in = {}` (Cro::HTTP::Server.new), not an Associative
        // type error.
        if matches!(value.view(), ValueView::Package(_)) {
            if bind_name.starts_with('%') {
                let empty = Value::hash(ValueMap::default());
                if let Some(nested) = &sub_pd.sub_signature {
                    bind_named_rename_sub_signature(interpreter, nested, &empty, wrapper_traits)?;
                } else {
                    mark_leaf_readonly(interpreter, bind_name);
                    interpreter.bind_param_value(bind_name, empty);
                    interpreter.set_var_type_constraint(bind_name, sub_pd.type_constraint.clone());
                }
                continue;
            }
            if bind_name.starts_with('@') {
                let empty = Value::real_array(Vec::new());
                if let Some(nested) = &sub_pd.sub_signature {
                    bind_named_rename_sub_signature(interpreter, nested, &empty, wrapper_traits)?;
                } else {
                    mark_leaf_readonly(interpreter, bind_name);
                    interpreter.bind_param_value(bind_name, empty);
                    interpreter.set_var_type_constraint(bind_name, sub_pd.type_constraint.clone());
                }
                continue;
            }
        }
        if let Some(tc) = &sub_pd.type_constraint
            && !interpreter.type_matches_value(tc, value)
        {
            return Err(RuntimeError::typecheck_binding_parameter(
                bind_name,
                tc,
                crate::runtime::value_type_name(value),
                None,
            ));
        }
        // Sigil-based type check: %param requires Associative, @param requires Positional
        if bind_name.starts_with('%') && !matches!(value.view(), ValueView::Hash(..)) {
            return Err(RuntimeError::typecheck_binding_parameter(
                bind_name,
                "Associative",
                crate::runtime::value_type_name(value),
                None,
            ));
        }
        if bind_name.starts_with('@')
            && !matches!(value.view(), ValueView::Array(..) | ValueView::Nil)
            && !(seq_cached && interpreter.type_matches_value("Positional", value))
        {
            return Err(RuntimeError::typecheck_binding_parameter(
                bind_name,
                "Positional",
                crate::runtime::value_type_name(value),
                None,
            ));
        }
        // A named alias can chain: `:type(:class($kind))` nests a further
        // rename under this alias. Only the LEAF of the chain (`$kind`, the one
        // with no further sub-signature) names a body variable; the intermediate
        // alias names (`type`, `class`) are caller-facing keys only and must NOT
        // be bound as body variables, else they shadow a same-named outer
        // constant/lexical (e.g. `:mil(:milli(:$millis))` with an outer
        // `constant milli`). Recurse to reach the leaf.
        if let Some(nested) = &sub_pd.sub_signature {
            bind_named_rename_sub_signature(interpreter, nested, value, wrapper_traits)?;
        } else {
            mark_leaf_readonly(interpreter, bind_name);
            // `:f(:$format) is copy` owns a fresh container: a forwarded
            // read-only cell (`:$format` from a caller's plain param, reaching
            // here through a `|%args` slip) must not be bound as is, or the
            // body's `$format = ...` hits the caller's read-only cell (WWW::Ollama).
            let copy_only = wrapper_traits.iter().any(|t| t == "copy")
                && !wrapper_traits.iter().any(|t| t == "rw" || t == "raw");
            let bound = if copy_only && !bind_name.starts_with(['@', '%']) {
                value.deref_container()
            } else {
                value.clone()
            };
            interpreter.bind_param_value(bind_name, bound);
            interpreter.set_var_type_constraint(bind_name, sub_pd.type_constraint.clone());
        }
    }
    Ok(())
}

/// A shallow copy of `value` for an `is copy` `@`/`%` sub-parameter: the
/// elements of an array (or list), the pairs of a hash. Anything else is
/// returned as is.
// Cost: O(n), n = elements copied.
fn copy_aggregate_for_sigil(name: &str, value: &Value) -> Value {
    let value = value.deref_container();
    let value = value.descalarize();
    match (name.chars().next(), value.view()) {
        (Some('@'), ValueView::Array(data, _)) => Value::real_array(data.items().to_vec()),
        (Some('%'), ValueView::Hash(map)) => Value::hash(map.map.clone()),
        _ => value.clone(),
    }
}

/// Bind one destructured sub-parameter into the environment.
fn bind_sub_param_name(interpreter: &mut Interpreter, name: &str, value: Value) {
    // A sub-parameter spelled `$self` is the reserved lexical, never the
    // invocant (ADR-0061).
    let name = if name == "self" { crate::env::LEX_SELF } else { name };
    // An `@`/`%` sub-parameter binds the aggregate itself, not the item
    // container it arrived in (a hash element `%h<args>` holds `$[...]`):
    // left itemized, `for @args` saw one element (CSS::Specification::
    // Compiler's `:%signature! (:@args! is copy)`).
    let value = if name.starts_with('@') {
        let value = value.into_descalarized();
        match value.view() {
            ValueView::Array(data, kind) if kind.is_itemized() => {
                Value::array_with_kind(data.clone(), kind.decontainerize())
            }
            _ => value,
        }
    } else if name.starts_with('%') {
        let value = value.into_descalarized();
        if value.hash_is_itemized() {
            value.with_hash_itemized(false)
        } else {
            value
        }
    } else {
        value
    };
    interpreter.env.insert(name.to_string(), value);
}

/// Drop the `Pair` elements of a *list* destructure target: binding a
/// sub-signature against a list goes through that list's `Capture`, and
/// `List.Capture` files every `Pair` element under the named lane, whatever
/// flavour it is (rakudo: `(1, x => 2).Capture` is `\(1, :x(2))`, and so is
/// `(1, $p).Capture` for a variable-held pair). So `sub bar(\p(Int $y, Str $s?,
/// *%h))` called as `bar((42, life => 40))` binds 42 to `$y`, leaves `$s`
/// undefined and hands `life` to `*%h` — it does NOT bind the pair to `$s`.
///
/// `named_values_from_unpack_target` already surfaces those pairs by name, so
/// this is only about not *also* offering them positionally. A target that IS
/// itself a pair keeps its single positional slot: it destructures by its own
/// key/value parts (`-> (:$key, :$value)`), which is a different rule.
fn drop_pairs_captured_as_named(value: &Value, positional: Vec<Value>) -> Vec<Value> {
    let unwrapped = value.unwrap_varref().descalarize();
    if !matches!(
        unwrapped.view(),
        ValueView::Array(..) | ValueView::Seq(..) | ValueView::Slip(..)
    ) {
        return positional;
    }
    positional
        .into_iter()
        .filter(|v| {
            !matches!(
                list_item_content(v).view(),
                ValueView::Pair(..) | ValueView::ValuePair(..)
            )
        })
        .collect()
}

pub(in crate::runtime) fn bind_sub_signature_from_value(
    interpreter: &mut Interpreter,
    sub_params: &[ParamDef],
    value: &Value,
) -> Result<(), RuntimeError> {
    // ADR-0058: a destructured argument can be a not-yet-run `.map`/`.grep`
    // Seq (`fsort([$p?, *@r])` called as `fsort(@r.grep({...}))`, the recursive
    // quicksort in `roast/S06-signature/unpack-array.t`), and
    // `positional_values_from_unpack_target` reads its elements through pure
    // code, which cannot pull -- so every recursion level unpacked the empty
    // seed. Tag-probed, so every other argument shape pays one relaxed check.
    interpreter.reify_map_grep_seq(value)?;
    // An element that sits in an item container (an Array element a `grep`
    // already visited) is destructured by its content, not by the container.
    let value = &value.deref_container();
    // A value whose `.Capture` throws cannot be unpacked: `-> ($x) {}(21)`
    // dies with X::Cannot::Capture, as on rakudo (#18397).
    if matches!(
        value.view(),
        ValueView::Bool(_)
            | ValueView::Str(_)
            | ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Whatever
            | ValueView::HyperWhatever
    ) {
        return Err(crate::builtins::methods_0arg::coercion::cannot_capture_value(value));
    }
    let value = interpreter.coerce_via_user_capture(value);
    let value = &object_as_public_capture(interpreter, sub_params, value);
    let positional =
        drop_pairs_captured_as_named(value, positional_values_from_unpack_target(value));
    let mut nested_positional_idx = 0usize;
    // Keys consumed by the non-slurpy named sub-params (outer name plus any
    // `:outer(:$inner)` alias names): a named slurpy (`*%rest`) receives only
    // the named arguments NOT bound to a named parameter.
    let consumed_named_keys: std::collections::HashSet<String> = sub_params
        .iter()
        .filter(|p| p.named && !p.slurpy)
        .flat_map(|p| {
            let strip = |n: &str| {
                n.trim_start_matches(|c: char| "$@%&:".contains(c))
                    .to_string()
            };
            let mut keys = vec![strip(&p.name)];
            if let Some(alias_params) = &p.sub_signature {
                keys.extend(
                    alias_params
                        .iter()
                        .filter(|a| a.named && !a.slurpy)
                        .map(|a| strip(&a.name)),
                );
            }
            keys
        })
        .collect();
    for sub_pd in sub_params {
        if sub_pd.slurpy {
            if sub_pd.name.starts_with('%') {
                let mut named = named_values_from_unpack_target(value);
                named.retain(|k, _| !consumed_named_keys.contains(k));
                if !sub_pd.name.is_empty() {
                    bind_sub_param_name(interpreter, &sub_pd.storage_name(), Value::hash(named));
                }
            } else if sub_pd.name.starts_with('@')
                || sub_pd.name.starts_with('$')
                || !sub_pd.name.is_empty()
                || sub_pd.sub_signature.is_some()
            {
                // Slurpy *@rest or *$rest: collect remaining positional values
                let remaining: Vec<Value> = positional[nested_positional_idx..].to_vec();
                nested_positional_idx = positional.len();
                // A bare `|c` destructures into a Capture of the leftover
                // positionals and the named arguments no named sub-param took
                // (`-> % (:$m!, |c)`), not an Array.
                if sub_pd.is_plain_capture() {
                    let mut named = named_values_from_unpack_target(value);
                    named.retain(|k, _| !consumed_named_keys.contains(k));
                    if !sub_pd.name.is_empty() {
                        bind_sub_param_name(
                            interpreter,
                            &sub_pd.storage_name(),
                            Value::capture(remaining, named),
                        );
                    }
                    continue;
                }
                // A destructured slurpy is an Array in Raku, not the List
                // representation used for ordinary listified values.
                let remaining_value = Value::real_array(remaining);
                if !sub_pd.name.is_empty() {
                    bind_sub_param_name(interpreter, &sub_pd.storage_name(), remaining_value.clone());
                }
                // A slurpy param may itself destructure the list it collects,
                // e.g. `*@ ($a, $b, $y, *@)`. Bind those inner params against the
                // collected list so nested slurpy destructuring reaches them.
                if let Some(nested) = &sub_pd.sub_signature {
                    bind_sub_signature_from_value(interpreter, nested, &remaining_value)?;
                }
            }
            continue;
        }
        let mut candidate = if sub_pd.named {
            let mut c = extract_named_from_unpack_target(interpreter, value, &sub_pd.name);
            // `:outer(:$inner)` alias: also accept the argument under an inner
            // name. Plain map lookup only — the method-call fallback in
            // `extract_named_from_unpack_target` must not fire for alias names
            // like `throw` or `warn`.
            if c.is_none()
                && let Some(alias_params) = &sub_pd.sub_signature
            {
                let named = named_values_from_unpack_target(value);
                for apd in alias_params.iter().filter(|a| a.named && !a.slurpy) {
                    let key = apd.name.trim_start_matches(|ch: char| "$@%&:".contains(ch));
                    if let Some(v) = named.get(key) {
                        c = Some(v.clone());
                        break;
                    }
                }
            }
            c
        } else if nested_positional_idx < positional.len() {
            let v = positional[nested_positional_idx].clone();
            nested_positional_idx += 1;
            Some(v)
        } else {
            None
        };
        if candidate.is_none()
            && let Some(default_expr) = &sub_pd.default
        {
            candidate = Some(interpreter.eval_param_default_expr(sub_pd, default_expr)?);
        }
        let Some(mut candidate) = candidate else {
            // A required named leaf (`:at-keyw($type)!`) fails the bind, as at
            // a top-level parameter (#14325).
            if sub_pd.named && sub_pd.required && sub_pd.default.is_none() {
                return Err(RuntimeError::typed_msg(
                    "X::AdHoc",
                    format!(
                        "Required named argument '{}' not passed in sub-signature",
                        sub_pd.name
                    ),
                ));
            }
            // If the param is required (not optional, no default), error
            if !sub_pd.optional_marker && sub_pd.default.is_none() && !sub_pd.named {
                return Err(RuntimeError::new(
                    "Too few positional arguments in sub-signature binding".to_string(),
                ));
            }
            // Explicitly bind optional params to their type object (Any/Mu,
            // or the constrained type) so that values from an outer scope
            // don't leak into recursive calls.
            if !sub_pd.name.is_empty() {
                let default_val = interpreter.omitted_optional_param_value(sub_pd);
                bind_sub_param_name(interpreter, &sub_pd.storage_name(), default_val.clone());
                // An unsupplied `:outer(:$inner)` alias must still declare the
                // inner names the body actually reads.
                if sub_pd.named
                    && let Some(alias_params) = &sub_pd.sub_signature
                {
                    for apd in alias_params.iter().filter(|a| a.named && !a.slurpy) {
                        if !apd.name.is_empty() {
                            bind_sub_param_name(interpreter, &apd.name, default_val.clone());
                        }
                    }
                }
            }
            continue;
        };
        let unwrapped_pair_value = if let ValueView::Pair(key, inner) = candidate.view() {
            let bind_name = sub_pd
                .name
                .strip_prefix('$')
                .or_else(|| sub_pd.name.strip_prefix('@'))
                .or_else(|| sub_pd.name.strip_prefix('%'))
                .unwrap_or(sub_pd.name.as_str());
            // Only unwrap a positional `key => val` pair whose key matches this
            // positional parameter's name. A NAMED sub-param's candidate already
            // came from `extract_named_from_unpack_target` (the source pair's
            // `.value`), so unwrapping it again would wrongly strip a value that
            // is itself a `Pair` — e.g. `Pair :value((...))` nested
            // destructuring or `:value($v)` where the value is a Pair (the
            // `ValuePair` form already skips this unwrap; this aligns the
            // string-key `Pair` form with it).
            if !sub_pd.named && bind_name == key {
                Some(inner.clone())
            } else {
                None
            }
        } else {
            None
        };
        if let Some(unwrapped) = unwrapped_pair_value {
            candidate = unwrapped;
        }
        // A named `@`/`%` part binds the value a Hash's container holds, not
        // the container: once `.pairs` has handed out a Hash's value
        // containers, `%h<props>` reads as one, and `:@props` bound to it
        // iterated as a single item (#22180).
        if sub_pd.named && (sub_pd.name.starts_with('@') || sub_pd.name.starts_with('%')) {
            candidate = candidate.deref_container();
        }
        // Sigil-based type check for a non-slurpy positional sub-param: a `@`
        // parameter requires a Positional, a `%` parameter an Associative. In a
        // destructure like `@a ($first, @rest)`, `@rest` is NOT slurpy, so it
        // binds the element at its position; a scalar there is a binding error
        // (e.g. `foo <1 2 3>` -> `@rest` gets the IntStr `2`).
        if !sub_pd.named {
            // ADR-0040 slices 1-2: an `Array`/`Hash` element that holds an
            // aggregate is itemized at the store, and a destructuring
            // sub-signature reads elements out of its argument. Binding one to
            // an `@`/`%` sub-parameter reads the element's VALUE, not its
            // container, so it decontainerizes -- the same rule as
            // `my @a := @c[0]`, which yields `[1, 2]` and not `[[1, 2],]`.
            // Without this, `-> [@a, $b]` given `[(1,2).Seq, 9]` sees a
            // `Scalar(Seq)` and fails the Positional check below
            // (`Digest::RIPEMD`'s `-> [&f, $r, @K, $s]` is the real-world
            // case; `t/sub-signature-array-param-iterable.t` is the pin).
            if sub_pd.name.starts_with('@') || sub_pd.name.starts_with('%') {
                candidate = candidate.deitemize_element();
            }
            if sub_pd.name.starts_with('@')
                && !matches!(
                    candidate.view(),
                    ValueView::Array(..) | ValueView::Nil | ValueView::Slip(_) | ValueView::Seq(_)
                )
                && !candidate.is_range()
            {
                return Err(RuntimeError::typecheck_binding_parameter_value(
                    &sub_pd.name,
                    "Positional",
                    candidate,
                ));
            }
            // A `@` parameter listifies an Iterable that is not already
            // Positional, so a destructured `Seq` element binds as a `List` —
            // `-> [@a, $b] {...}` given `[(1,2).Seq, 9]` sees `@a.^name` as
            // `List` in Rakudo, and `@a` must stay usable after the Seq is
            // consumed. A `Range` is Positional already and binds unchanged.
            if sub_pd.name.starts_with('@')
                && let ValueView::Seq(items) = candidate.view()
            {
                candidate = Value::array(items.to_vec());
            }
            if sub_pd.name.starts_with('%')
                && !matches!(candidate.view(), ValueView::Hash(..) | ValueView::Nil)
            {
                return Err(RuntimeError::typecheck_binding_parameter_value(
                    &sub_pd.name,
                    "Associative",
                    candidate,
                ));
            }
        }
        if let Some(constraint) = &sub_pd.type_constraint {
            if let Some((target, source)) = parse_coercion_type(constraint) {
                // A `T(S)` parameter accepts a value already of type `T` as well as
                // an `S` (coerced via `.T`); only reject one that matches neither.
                if let Some(src) = source
                    && !interpreter.type_matches_value(src, &candidate)
                    && !interpreter.type_matches_value(target, &candidate)
                {
                    return Err(RuntimeError::new(format!(
                        "X::TypeCheck::Argument: Type check failed for {}: expected {}, got {}",
                        sub_pd.name,
                        constraint,
                        crate::runtime::value_type_name(&candidate)
                    )));
                }
                candidate = interpreter.try_coerce_value_for_constraint(constraint, candidate)?;
            } else if !interpreter.type_matches_value(constraint, &candidate) {
                return Err(RuntimeError::new(format!(
                    "X::TypeCheck::Argument: Type check failed for {}: expected {}, got {}",
                    sub_pd.name,
                    constraint,
                    crate::runtime::value_type_name(&candidate)
                )));
            }
        }
        // A `where` clause on a destructured leaf (`*@ ($x where { ... })`)
        // rejects the value like a top-level parameter's does (#10989).
        if sub_pd.where_constraint.is_some() && !sub_pd.name.is_empty() {
            // `:left($ll) where { $ll == 5 }`: the `where` names the rename
            // target, which is bound only after the checks below.
            if is_named_rename_sub_signature(sub_pd) {
                bind_sub_param_candidate_names(interpreter, sub_pd, &candidate);
            }
            let name_sym = Symbol::intern(&sub_pd.name);
            if is_named_rename_sub_signature(sub_pd) {
                // The key of a rename (`left` of `:left($ll)`) is no variable:
                // binding it for the check would shadow an unrelated `$left`
                // an earlier parameter bound, which the clause may read.
                let mut keyless = sub_pd.clone();
                keyless.name = String::new();
                interpreter.check_positional_param_where_constraint(
                    &keyless, "", name_sym, &candidate, false, true, false,
                )?;
            } else {
                interpreter.check_positional_param_where_constraint(
                    sub_pd,
                    &sub_pd.name,
                    name_sym,
                    &candidate,
                    false,
                    true,
                    false,
                )?;
            }
        }
        let bind_alias_name = !is_named_rename_sub_signature(sub_pd);
        if !sub_pd.name.is_empty() && bind_alias_name {
            // `is copy` on an `@`/`%` part (`:%signature! (:@args! is copy)`)
            // owns a fresh aggregate: a `.pop` in the body must not reach the
            // caller's array.
            let bound = if sub_pd.traits.iter().any(|t| t == "copy") {
                copy_aggregate_for_sigil(&sub_pd.name, &candidate)
            } else {
                candidate.clone()
            };
            bind_sub_param_name(interpreter, &sub_pd.storage_name(), bound);
            // Neither shape of a destructured leaf ever got marked readonly:
            // a sigilless leaf (`sub f($ (\a, \b)) { a = 1 }`) is a TERM
            // binding like a top-level `sub f(\a) { a = 1 }` param, and a
            // `$`-sigiled leaf (`sub f($ ($x, $y)) { $x = 1 }`) is a readonly
            // ALIAS like any other non-`is rw` parameter. Both are marked at
            // the ordinary top-level binding site -- `TermMark::Readonly`
            // (`Compiler::mark_sigilless_subsig_params`)
            // for the former, `mark_readonly` (`binding_signature.rs`'s
            // "correct" branch) for the latter -- but a destructure leaf is
            // bound purely at RUNTIME, here, and neither mechanism reaches
            // it, so an assignment silently succeeded where Raku throws.
            if sub_pd.sigilless {
                // Mirror the exact env-key marker `TermMark::Readonly`
                // compiles to, so `CheckReadOnly` treats this identically to a
                // top-level sigilless param or a `my \x = 5` bind (X::Assignment::RO,
                // "Cannot modify an immutable TYPE (VALUE)").
                interpreter
                    .env
                    .insert_sym_noting(sigilless_readonly_key(&sub_pd.storage_name()), Value::TRUE);
            } else if !sub_pd.name.starts_with('@')
                && !sub_pd.name.starts_with('%')
                && !sub_pd.name.starts_with('!')
                && !sub_pd.name.starts_with('.')
            {
                // `@`/`%` destructure leaves bind a writable container (same
                // exemption as top-level `@`/`%` params); `!`/`.` are
                // attribute-binding leaves, always writable. A plain `$`
                // leaf is readonly (X::AdHoc, "Cannot assign to a readonly
                // variable or a value") unless explicitly `is rw`/`is copy`/
                // `is raw`.
                let has_mutable_trait = sub_pd
                    .traits
                    .iter()
                    .any(|t| t == "rw" || t == "copy" || t == "raw");
                if has_mutable_trait {
                    interpreter.lexicals.unmark_readonly(&sub_pd.name);
                } else {
                    interpreter.lexicals.mark_readonly(&sub_pd.name);
                }
            }
        }
        if let Some(nested) = &sub_pd.sub_signature {
            // A named sub-param's parens are either a RENAME/alias target
            // (`:key($k)`, `:die(:$throw)` — plain inner params, no nested
            // signature) or a genuine destructure (`:value((:key($d), ...))` —
            // the inner param carries its own sub_signature). Rename binds the
            // whole candidate to each inner name; destructure recurses into it.
            let is_rename = is_named_rename_sub_signature(sub_pd);
            if is_rename {
                bind_named_rename_sub_signature(interpreter, nested, &candidate, &sub_pd.traits)?;
            } else if sub_pd.named_alias {
                // The parens after a named key hold ONE parameter that
                // receives the whole value: `:value(($c, $d))` given
                // `value => (3, 4)` unpacks `(3, 4)` itself, not its first
                // element.
                for inner in nested {
                    match &inner.sub_signature {
                        Some(inner_sig) => {
                            if !inner.name.is_empty() && !inner.is_parens() {
                                bind_sub_param_name(interpreter, &inner.name, candidate.clone());
                            }
                            bind_sub_signature_from_value(interpreter, inner_sig, &candidate)?;
                        }
                        None if !inner.name.is_empty() => {
                            bind_sub_param_name(interpreter, &inner.name, candidate.clone());
                        }
                        None => {}
                    }
                }
            } else {
                bind_sub_signature_from_value(interpreter, nested, &candidate)?;
            }
        }
        // `:o(@)! (',', *%term)` nested in a sub-signature: the trailing
        // parens destructure the named part's value too, as they do at the
        // top level (`bind_function_args_values`).
        if let Some(outer) = &sub_pd.outer_sub_signature {
            bind_sub_signature_from_value(interpreter, outer, &candidate)?;
        }
    }
    // Reject unexpected named arguments the sub-signature does not name.
    // `sub_signature_matches_value` (above) already applies this rule when a
    // MULTI candidate is being matched; a plain (non-multi) call reaches this
    // binder directly, without ever consulting the matcher, so the same rule
    // has to be applied here too or a surplus named part binds silently
    // (#8357) -- `if (a => 1) -> (:key($k)) { ... }` names only one of the
    // Pair's two named capture parts ("key"/"value"), and rakudo rejects the
    // unaccounted "value" the same way it rejects a surplus named argument at
    // an ordinary call.
    // A bare `|` slurpy (`_capture`/sigilless) swallows everything, named
    // arguments included -- unlike a typed `*@rest` (positional-only, does
    // NOT exempt a named surplus: verified against `raku`) or `*%rest`
    // (named-only). `consumed_named_keys` (computed above) already accounts
    // for every OTHER named param's own name and, for a `:outer(:$inner)`
    // alias, its inner name too -- reusing it here (rather than re-deriving
    // "does some param address this key" from scratch) keeps the alias case
    // correct for free.
    let has_named_slurpy = sub_params.iter().any(|p| {
        p.slurpy && (p.named || p.name.starts_with('%') || p.name == "_capture" || p.sigilless)
    });
    if !has_named_slurpy {
        let unwrapped = value.unwrap_varref();
        let unaccounted: Vec<String> = if matches!(
            unwrapped.view(),
            ValueView::Pair(..) | ValueView::ValuePair(..)
        ) {
            // Mirrors the matcher's Pair rule: its capture is exactly
            // `\(:key(…), :value(…))`, so naming only one of the two leaves
            // the other unconsumed. Only checked once the sub-signature
            // destructures BY NAME at all -- an all-positional signature
            // takes the Pair as a single positional value instead (a
            // different, unrelated shape).
            if sub_params.iter().any(|p| p.named) {
                ["key", "value"]
                    .into_iter()
                    .filter(|key| !consumed_named_keys.contains(*key))
                    .map(String::from)
                    .collect()
            } else {
                Vec::new()
            }
        } else if let ValueView::Capture { named, .. } = unwrapped.view() {
            // Mirrors the matcher's Capture rule.
            named
                .keys()
                .filter(|key| !consumed_named_keys.contains(key.as_str()))
                .cloned()
                .collect()
        } else if destructures_associative_by_name(value, sub_params) {
            // Mirrors `associative_entries_all_named`: every entry of an
            // all-named Associative destructure (`%patch (:$op)` against a
            // `Hash`/`Map`) is a named capture part with no positional part
            // at all, so an entry the sub-signature does not name is
            // unaccounted the same way.
            named_values_from_unpack_target(value)
                .keys()
                .filter(|key| !consumed_named_keys.contains(key.as_str()))
                .cloned()
                .collect()
        } else {
            Vec::new()
        };
        match unaccounted.len() {
            0 => {}
            1 => {
                return Err(RuntimeError::new(format!(
                    "Unexpected named argument '{}' passed in sub-signature",
                    unaccounted[0]
                )));
            }
            n => {
                // Raku's own wording for the plural case, key order
                // unspecified (rakudo's own is hash-iteration-order
                // dependent too).
                return Err(RuntimeError::new(format!(
                    "{n}  unexpected named arguments passed ({}) in sub-signature",
                    unaccounted.join(",")
                )));
            }
        }
    }
    // If there are unconsumed positional elements and no slurpy param, error
    let has_slurpy = sub_params.iter().any(|p| p.slurpy);
    let has_positional_params = sub_params.iter().any(|p| !p.named && !p.slurpy);
    if has_positional_params && !has_slurpy && nested_positional_idx < positional.len() {
        return Err(RuntimeError::new(
            "Too many positional arguments in sub-signature binding".to_string(),
        ));
    }
    Ok(())
}

pub(in crate::runtime) fn sub_signature_target_from_remaining_args(args: &[Value]) -> Value {
    // A single argument unpacks directly (e.g. `|(Int $x)` matching one value,
    // or `|(Pair $p (:$key, :$value))` matching one Pair whose `.key`/`.value`
    // accessors must remain reachable).  Only when multiple arguments remain do
    // we build a Capture, separating named (Pair) arguments into the named slot
    // so that subsignature named parameters can find them.
    if args.len() == 1 {
        return args[0].clone();
    }
    let mut positional = Vec::new();
    let mut named = ValueMap::default();
    for arg in args {
        match arg.view() {
            ValueView::Pair(key, val) => {
                named.insert(key.clone(), val.clone());
            }
            ValueView::ValuePair(key, val) => {
                named.insert(key.to_string_value(), val.clone());
            }
            _ => positional.push(arg.clone()),
        }
    }
    Value::capture(positional, named)
}

pub(in crate::runtime) fn callable_signature_info(
    interpreter: &mut Interpreter,
    value: &Value,
) -> Option<crate::value::signature::SigInfo> {
    use crate::value::signature::param_defs_to_sig_info;

    let callable = match value.view() {
        ValueView::WeakSub(weak) => weak.upgrade().map(Value::sub_value)?,
        _ => value.clone(),
    };
    if !interpreter.type_matches_value("Callable", &callable) {
        return None;
    }

    match callable.view() {
        ValueView::Sub(data) => {
            // A plain pointy block keeps its one positional parameter in
            // `params` while `param_defs` is empty. Its `.signature` path
            // already reconstructs that parameter; use the same result for
            // Callable constraints. Bare blocks have different implicit-topic
            // semantics and retain the direct `param_defs` path.
            if data.param_defs.is_empty()
                && data
                    .compiled_code
                    .as_ref()
                    .is_some_and(|code| code.is_pointy_block)
            {
                crate::value::signature::extract_sig_info(&interpreter.sub_signature_value(&data))
            } else {
                let return_type = interpreter
                    .callable_return_type(&callable)
                    .or_else(|| interpreter.routine_return_spec_by_name(data.name.as_str()));
                Some(param_defs_to_sig_info(&data.param_defs, return_type))
            }
        }
        ValueView::Routine { name, .. } => {
            let (params, param_defs) = interpreter.callable_signature(&callable);
            let defs = if !param_defs.is_empty() {
                param_defs
            } else {
                params
                    .into_iter()
                    .map(|name| ParamDef { spans: Default::default(), trait_host: Default::default(),
                        implicit_invocant: Default::default(),
                        does_target: Default::default(),
                        elems_exposed: Default::default(),
                        target: Default::default(),
                        type_capture: None,
                        type_capture_smiley: None,
                        name,
                        default: None,
                        multi_invocant: true,
                        required: true,
                        named: false,
                        named_alias: false,
                        slurpy: false,
                        double_slurpy: false,
                        onearg: false,
                        sigilless: false,
                        type_constraint: None,
                        literal_value: None,
                        sub_signature: None,
                        where_constraint: None,
                        traits: Vec::new(),
                        optional_marker: false,
                        outer_sub_signature: None,
                        code_signature: None,
                        is_invocant: false,
                        shape_constraints: None,
                        block_param: false,
                        code: Default::default(),
                        trait_args: Vec::new(),
                    })
                    .collect::<Vec<_>>()
            };
            let return_type = interpreter.routine_return_spec_by_name(name.as_str());
            Some(param_defs_to_sig_info(&defs, return_type))
        }
        _ => {
            let (params, param_defs) = interpreter.callable_signature(&callable);
            let defs = if !param_defs.is_empty() {
                param_defs
            } else {
                params
                    .into_iter()
                    .map(|name| ParamDef { spans: Default::default(), trait_host: Default::default(),
                        implicit_invocant: Default::default(),
                        does_target: Default::default(),
                        elems_exposed: Default::default(),
                        target: Default::default(),
                        type_capture: None,
                        type_capture_smiley: None,
                        name,
                        default: None,
                        multi_invocant: true,
                        required: true,
                        named: false,
                        named_alias: false,
                        slurpy: false,
                        double_slurpy: false,
                        onearg: false,
                        sigilless: false,
                        type_constraint: None,
                        literal_value: None,
                        sub_signature: None,
                        where_constraint: None,
                        traits: Vec::new(),
                        optional_marker: false,
                        outer_sub_signature: None,
                        code_signature: None,
                        is_invocant: false,
                        shape_constraints: None,
                        block_param: false,
                        code: Default::default(),
                        trait_args: Vec::new(),
                    })
                    .collect::<Vec<_>>()
            };
            Some(param_defs_to_sig_info(
                &defs,
                interpreter.callable_return_type(&callable),
            ))
        }
    }
}

pub(in crate::runtime) fn code_signature_matches_value(
    interpreter: &mut Interpreter,
    expected_params: &[ParamDef],
    expected_return_type: &Option<String>,
    value: &Value,
) -> bool {
    use crate::value::signature::{param_defs_to_sig_info, signature_smartmatch};

    fn resolve_captured_constraint(interpreter: &Interpreter, constraint: &str) -> String {
        if let Some(captured) = crate::qualified::type_capture_name(constraint)
            && let Some(ValueView::Package(name)) = interpreter.env.get(captured).map(Value::view)
        {
            return name.resolve();
        }
        if let Some(ValueView::Package(name)) = interpreter
            .type_name_binding(constraint)
            .as_ref()
            .map(Value::view)
        {
            return name.resolve();
        }
        constraint.to_string()
    }

    fn specialize_code_signature_params(
        interpreter: &Interpreter,
        params: &[ParamDef],
    ) -> Vec<ParamDef> {
        params
            .iter()
            .map(|p| {
                let mut next = p.clone();
                if let Some(tc) = &next.type_constraint {
                    next.type_constraint = Some(resolve_captured_constraint(interpreter, tc));
                }
                next
            })
            .collect()
    }

    // Demangle a `SigInfo`'s type-constraint strings the same way
    // `specialize_code_signature_params` does for `ParamDef`s — needed because
    // `callable_signature_info` (the ACTUAL callable's signature, e.g. the
    // `sub (Dog $x --> Bool) {...}` passed as an argument) returns `SigInfo`
    // directly, with its `Dog` type constraint still the bare name as written.
    // Without this, only the EXPECTED side (below) got remapped through a
    // lexical class's mangled storage name (ADR-0047 P1: `Foo\u{0}<decl-id>`),
    // so `Dog` (expected, remapped to `Dog\u{0}<id>`) could never string-equal
    // `Dog` (actual, left bare) even though they name the very same `my class
    // Dog` — every `Callable:(Dog --> ...)` signature constraint against a
    // lexical class failed to bind (`roast/S06-signature/closure-parameters.t`).
    fn specialize_sig_info(
        interpreter: &Interpreter,
        mut info: crate::value::signature::SigInfo,
    ) -> crate::value::signature::SigInfo {
        for p in &mut info.params {
            if let Some(tc) = &p.type_constraint {
                p.type_constraint = Some(resolve_captured_constraint(interpreter, tc));
            }
        }
        if let Some(rt) = &info.return_type {
            info.return_type = Some(resolve_captured_constraint(interpreter, rt));
        }
        info
    }

    let Some(actual_info) = callable_signature_info(interpreter, value) else {
        return false;
    };
    let actual_info = specialize_sig_info(interpreter, actual_info);
    let specialized_expected = specialize_code_signature_params(interpreter, expected_params);
    let specialized_return = expected_return_type
        .as_ref()
        .map(|rt| resolve_captured_constraint(interpreter, rt));
    let expected_info = param_defs_to_sig_info(&specialized_expected, specialized_return);
    // Rakudo binds `&c:(Int $x)` with `expected ~~ actual` direction on parameter
    // types: each parameter type of the expected signature must accept the
    // candidate's (`-> Int:D $y` and `-> Int:U $y` bind, `-> Any $y` does not).
    signature_smartmatch(&expected_info, &actual_info)
}
