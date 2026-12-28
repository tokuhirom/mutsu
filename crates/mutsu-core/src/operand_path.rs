//! The source path of an element operand (`@a[$i]`, `%h<k>[2]`), recorded in a
//! chunk's operand-name table so that a "Use of uninitialized value" warning
//! can name the element as its container descriptor does (#23062). The table
//! holds [`Symbol`](crate::symbol::Symbol)s, so a path is one encoded string.

/// Starts an encoded path; no variable's spelling does.
const PATH: char = '\u{2}';
/// Starts each subscript of an encoded path.
const STEP: char = '\u{1}';
/// Ends the variable of a key with an offset.
const OFFSET: char = '\u{3}';

/// Starts an encoded topic (`$_` held in a local slot).
const TOPIC: char = '\u{4}';

/// The key of one subscript.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OperandKey<'a> {
    /// A key written out (`[3]`, `<k>`).
    Literal(&'a str),
    /// A variable by its storage name, plus a constant (`[$i + 1]`).
    Variable(&'a str, i64),
    /// A positional subscript such as `[*-2]`.
    OffsetFromEnd(usize),
    /// An element that exists, whichever it is.
    FromEnd,
}

/// One subscript: whether it is positional, and its key.
pub type OperandStep<'a> = (bool, OperandKey<'a>);

/// The encoded path of the element `steps` lead to from the variable with the
/// storage name `root` (`@a`, `%h`, `r` for `$r`).
// Cost: O(n), n = length of the encoding.
pub fn encode(root: &str, steps: &[OperandStep<'_>]) -> String {
    let mut path = format!("{PATH}{root}");
    for (positional, key) in steps {
        path.push(STEP);
        path.push(if *positional { '[' } else { '{' });
        match key {
            OperandKey::Literal(text) => {
                path.push('=');
                path.push_str(text);
            }
            OperandKey::Variable(name, offset) => {
                path.push('$');
                path.push_str(name);
                path.push(OFFSET);
                path.push_str(&offset.to_string());
            }
            OperandKey::OffsetFromEnd(n) => path.push_str(&format!("*-{n}")),
            OperandKey::FromEnd => path.push('*'),
        }
    }
    path
}

/// The name of a topic held in local slot `slot`.
// Cost: O(1).
pub fn encode_topic(slot: u32) -> String {
    format!("{TOPIC}{slot}")
}

/// The local slot of an encoded topic, `None` for another name.
// Cost: O(1).
pub fn decode_topic(name: &str) -> Option<usize> {
    name.strip_prefix(TOPIC)?.parse().ok()
}

/// Whether `text` can be a literal key of an encoded path.
// Cost: O(n), n = `text` length.
pub fn encodes(text: &str) -> bool {
    !text.contains([PATH, STEP, OFFSET])
}

/// The root and the subscripts of an encoded path, `None` for a plain name.
// Cost: O(n), n = length of the encoding.
pub fn decode(path: &str) -> Option<(&str, Vec<OperandStep<'_>>)> {
    let mut parts = path.strip_prefix(PATH)?.split(STEP);
    let root = parts.next()?;
    let steps = parts
        .map(|step| {
            let positional = step.starts_with('[');
            let key = step.get(1..)?;
            let key = if let Some(text) = key.strip_prefix('=') {
                OperandKey::Literal(text)
            } else if let Some(variable) = key.strip_prefix('$') {
                let (name, offset) = variable.split_once(OFFSET)?;
                OperandKey::Variable(name, offset.parse().ok()?)
            } else if let Some(n) = key.strip_prefix("*-") {
                OperandKey::OffsetFromEnd(n.parse().ok()?)
            } else {
                OperandKey::FromEnd
            };
            Some((positional, key))
        })
        .collect::<Option<Vec<_>>>()?;
    Some((root, steps))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_path_decodes_to_what_was_encoded() {
        let steps = vec![
            (true, OperandKey::Variable("i", -1)),
            (false, OperandKey::Literal("a b")),
            (true, OperandKey::FromEnd),
            (true, OperandKey::OffsetFromEnd(2)),
        ];
        assert_eq!(decode(&encode("@a", &steps)), Some(("@a", steps)));
        assert_eq!(decode("$x"), None);
    }
}
