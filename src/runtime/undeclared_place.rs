//! Where rakudo shows an undeclared variable. Its parser gives up on the term
//! where it starts to look for one: behind the operator, bracket or keyword in
//! front of it (`say 1 +⏏ $x`), but at the variable behind the name of a
//! routine (`say ⏏$x`), and at the prefix operators applied to it
//! (`say 1, ⏏-$x`).

/// The words a term follows that are no routine's name: rakudo reads the white
/// space behind them with the term.
const TERM_FOLLOWS: &[&str] = &[
    // statement keywords
    "if", "unless", "elsif", "with", "without", "orwith", "while", "until", "for", "given", "when",
    // statement prefixes
    "do", "try", "quietly", "gather", "eager", "lazy", "hyper", "race", "sink", "react", "supply",
    "start", "once", "BEGIN", "CHECK", "INIT", "END", "ENTER", "LEAVE", "KEEP", "UNDO", "FIRST",
    "NEXT", "LAST", "PRE", "POST", // infixes
    "and", "or", "xor", "andthen", "orelse", "notandthen", "eq", "ne", "lt", "gt", "le", "ge", "leg",
    "cmp", "coll", "unicmp", "eqv", "before", "after", "min", "max", "minmax", "x", "xx", "X", "Z",
    "div", "mod", "gcd", "lcm", "but", "does", "ff", "fff", "o",
];

/// The place rakudo shows for the variable at byte `at` of `source`.
// Cost: O(l + g), l = length of the line, g = the white space and the comments
// in front of the variable.
pub(super) fn shown(source: &str, at: usize) -> usize {
    let at = contextualizer(source, at);
    let line = source[..at].rfind('\n').map_or(0, |nl| nl + 1);
    if in_quotes(&source[line..at]) {
        return at;
    }
    let prefix = prefixes(source, at);
    if prefix < at {
        return prefix;
    }
    let end = crate::parser::end_of_text_before(source, at);
    let before = &source[..end];
    let word = last_word(before);
    // `/ $x /`: the space belongs to the regex.
    let in_regex = before
        .strip_suffix('/')
        .is_some_and(|head| !ends_with_term(head) && !head.ends_with('/'));
    // `[+] $x`: a routine's name too.
    let reduces = before.strip_suffix(']').is_some_and(|head| {
        head.rfind('[').is_some_and(|open| {
            let operator = &head[open + 1..];
            !operator.is_empty() && !operator.contains(|c: char| c.is_alphanumeric() || c == ' ')
        })
    });
    if in_regex || reduces || !word.is_empty() && !is_term_follows(before, word) {
        at
    } else {
        end
    }
}

/// The start of `@$x`, a variable read in another context, for its `$x` at `at`.
// Cost: O(1).
fn contextualizer(source: &str, at: usize) -> usize {
    if !source[at..].starts_with('$') {
        return at;
    }
    let before = &source[..at];
    match before.strip_suffix(['@', '%', '&', '$']) {
        // `$a %$x` is a modulo.
        Some(head) if !ends_with_term(head) => head.len(),
        _ => at,
    }
}

/// The start of the prefix operators applied to the term at `at`, or `at`.
// Cost: O(p), p = length of the operators.
fn prefixes(source: &str, mut at: usize) -> usize {
    loop {
        let before = source[..at].trim_end_matches([' ', '\t']);
        let spaced = before.len() < at;
        let symbols = before.trim_end_matches(['-', '+', '~', '!', '?', '^', '|']);
        let word = last_word(before);
        let start = if symbols.len() < before.len() {
            // Behind a term it is an infix: `$a - $x`; so it is on its own
            // behind a name (`f - $x`), but not in `say -$x`.
            let ahead = symbols.trim_end();
            let only_prefix = before.ends_with(['!', '?']);
            let infix = ends_with_term(ahead)
                || spaced && !only_prefix && !last_word(ahead).is_empty() && !is_term_follows(ahead, last_word(ahead));
            if infix {
                return at;
            }
            symbols.len()
        } else if matches!(word, "so" | "not" | "let" | "temp") && spaced {
            before.len() - word.len()
        } else {
            return at;
        };
        at = start;
    }
}

/// The name `before` ends with, empty for anything else.
// Cost: O(w), w = length of the word.
fn last_word(before: &str) -> &str {
    // No name ends with one of these: `$y -`.
    if before.ends_with(['-', '\'']) {
        return "";
    }
    let start = before
        .char_indices()
        .rev()
        .take_while(|(_, c)| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        .last()
        .map_or(before.len(), |(at, _)| at);
    &before[start..]
}

/// Whether `word`, which ends `before`, is a word a term follows.
// Cost: O(1).
fn is_term_follows(before: &str, word: &str) -> bool {
    let head = &before[..before.len() - word.len()];
    TERM_FOLLOWS.contains(&word)
        && !head.ends_with(|c: char| c.is_alphanumeric() || "_-.$@%&:!".contains(c))
}

/// Whether `before` ends with a variable, a number, a quote or a closing bracket.
// Cost: O(w), w = length of the last word.
fn ends_with_term(before: &str) -> bool {
    let before = before.trim_end();
    if before.ends_with([')', ']', '}', '"', '\'', '>', '*']) {
        return true;
    }
    let word = last_word(before);
    let head = &before[..before.len() - word.len()];
    word.starts_with(|c: char| c.is_ascii_digit())
        || !word.is_empty() && head.ends_with(['$', '@', '%', '&', '!', '.'])
}

/// Whether the end of `line` is inside a `"..."` string, and not in the code of
/// a `{ }` in it.
// Cost: O(l), l = length of the line.
fn in_quotes(line: &str) -> bool {
    // For each open string, the number of `{` open in it.
    let mut strings: Vec<usize> = Vec::new();
    let mut escaped = false;
    for c in line.chars() {
        if std::mem::take(&mut escaped) {
            continue;
        }
        match (c, strings.last_mut()) {
            ('\\', _) => escaped = true,
            ('"', Some(0)) => {
                strings.pop();
            }
            ('"', _) => strings.push(0),
            ('{', Some(depth)) => *depth += 1,
            ('}', Some(depth)) => *depth = depth.saturating_sub(1),
            _ => {}
        }
    }
    strings.last() == Some(&0)
}
