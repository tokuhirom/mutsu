//! The value of a colonpair in the configuration of a Pod block.

use super::*;
use crate::value::LiteralValueExt;

/// The value of the colonpair `text`; `None` when it is not known at compile
/// time, which leaves the block without a configuration in rakudo.
// Cost: O(n) for `:key`, `:!key`, `:3key` and `:key<words>`, n = length of the
// text; the parse and evaluation of its value otherwise.
pub(crate) fn config_pair_value(interp: &mut Interpreter, text: &str) -> Option<Value> {
    let rest = text.strip_prefix(':')?;
    if rest.starts_with('!') {
        return Some(Value::FALSE);
    }
    let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
    if digits > 0 {
        let number: num_bigint::BigInt = rest[..digits].parse().ok()?;
        return Some(Value::from_bigint(number));
    }
    if rest.starts_with(['$', '@', '%', '&']) {
        return None;
    }
    let Some(open) = rest.find(['<', '«', '(', '[', '{']) else {
        return Some(Value::TRUE);
    };
    let source = &rest[open..];
    for (open, close) in [("<<", ">>"), ("<", ">"), ("«", "»")] {
        if let Some(words) = source.strip_prefix(open).and_then(|v| v.strip_suffix(close)) {
            return quoted_words(words);
        }
    }
    let is_hash = source.starts_with('{');
    if source.get(1..source.len() - 1)?.trim().is_empty() {
        return Some(if is_hash {
            Value::hash(ValueMap::default())
        } else {
            Value::array(Vec::new())
        });
    }
    let node = crate::rakuast::pod_unit::pair_value(text)?;
    let value = interp
        .call_method_with_values(Value::rakuast(Box::new(node)), "literalize", Vec::new())
        .ok()?;
    match value.view() {
        ValueView::Package(name) if name.as_str() == "RakuAST::Node::CannotLiteralize" => None,
        ValueView::Hash(map) if is_hash => Some(Value::hash(
            map.iter()
                .map(|(k, v)| (k.to_string(), v.clone()))
                .collect::<ValueMap>(),
        )),
        // `:key[1]` is `:key(1)`.
        _ if source.starts_with('[') => match value.as_list_items() {
            Some(items) if items.len() == 1 => items.first().cloned(),
            _ => Some(value),
        },
        _ => Some(value),
    }
}

/// Quote-words semantics, as `:key<...>` has in code: one word is that word,
/// several are a `List`; each is an allomorph when it looks numeric.
// Cost: O(n), n = length of the text.
fn quoted_words(text: &str) -> Option<Value> {
    let mut words: Vec<Value> = text
        .split_whitespace()
        .map(|word| crate::parser::angle_word_literal(word).into_value())
        .collect();
    match words.len() {
        // `:key< >` is an empty list, `:key<>` no configuration at all.
        0 => (!text.is_empty()).then(|| Value::array(Vec::new())),
        1 => words.pop(),
        _ => Some(Value::array(words)),
    }
}
