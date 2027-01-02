//! `%h{$k}:p` (`:k`, `:v`, `:kv`) of one `Str` key on a plain Hash: the entry
//! read at once, without the general adverb's copies of its arguments.

use super::*;
use crate::value::ValueView;

/// The key of one of the adverbs that answer for a present entry only.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Part {
    Pair,
    KeyValue,
    Key,
    Value,
}

// Cost: O(1).
fn part_of(mode: &Value) -> Option<Part> {
    let ValueView::Str(mode) = mode.view() else {
        return None;
    };
    Some(match &***mode {
        "p" => Part::Pair,
        "kv" => Part::KeyValue,
        "k" => Part::Key,
        "v" => Part::Value,
        _ => return None,
    })
}

/// The Hash in `target`, which may come as a variable's VarRef, when it has
/// neither a key type nor a declared type (a Map, a shaped hash).
// Cost: O(1).
fn plain_target(target: &Value) -> Option<&Value> {
    let hash = match target.as_varref() {
        Some((_, held, _)) => held,
        None => target,
    };
    match hash.view() {
        ValueView::Hash(data)
            if data.key_type.is_none()
                && !data.has_typed_keys()
                && data.declared_type.is_none()
                && !data.pseudo_stash_6e =>
        {
            Some(hash)
        }
        _ => None,
    }
}

/// The answer of `__mutsu_subscript_adverb(args)` for a plain Hash, one `Str`
/// key and a read-only adverb that leaves a missing entry out. `None`: the
/// general path decides. The caller knows that no user `postcircumfix:<{ }>`
/// can take the subscript.
// Cost: O(k) expected, k = length of the key (two hash probes).
pub(crate) fn plain_hash_adverb(args: &[Value]) -> Option<Value> {
    let (target, key, mode, marker) = match args {
        [target, key, mode, _, marker] => (target, key, mode, marker),
        [target, key, mode, _, marker, chain]
            if matches!(chain.view(), ValueView::Str(s)
                if s.starts_with(crate::ast::SUBSCRIPT_LEXICAL_CHAIN_MARKER)) =>
        {
            (target, key, mode, marker)
        }
        _ => return None,
    };
    let ValueView::Str(text) = key.view() else {
        return None;
    };
    if !matches!(marker.view(), ValueView::Str(s) if ***s == *crate::ast::SUBSCRIPT_ASSOCIATIVE_MARKER)
        // Another thread can rehash the table between the two probes.
        || crate::value::container_lock::multi_mutator_threads_live()
    {
        return None;
    }
    let part = part_of(mode)?;
    let hash = plain_target(target)?;
    let ValueView::Hash(data) = hash.view() else {
        return None;
    };
    let Some(entry) = data.map.get(text.as_str()) else {
        return Some(Value::array(Vec::new()));
    };
    Some(match part {
        Part::Key => key.clone(),
        Part::Value => entry.clone().deitemize_for_sigil_bind(),
        Part::Pair => Value::value_pair(key.clone(), hash.hash_slot_ref(&text, true)?),
        Part::KeyValue => {
            Value::array(vec![key.clone(), hash.hash_slot_ref(&text, true)?])
        }
    })
}
