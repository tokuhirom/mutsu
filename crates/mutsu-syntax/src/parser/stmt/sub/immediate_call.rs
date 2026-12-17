//! A statement-start routine declaration called on the spot
//! (`sub g() { ... }(args)`).

/// Whether `rest`, the source after an immediate call's argument list, goes
/// on with the statement: more expression (`~= "b"`, `.say`, `+ 1`) or a
/// statement modifier (`if $c`). The declaration is then a term of an
/// expression statement, which parses the rest; on its own the declaration
/// ends at the closing `}` of its block, before the call (#20493).
// Cost: O(w), w = horizontal whitespace before the next token.
pub(super) fn continues_expression(rest: &str) -> bool {
    let next = rest.trim_start_matches([' ', '\t']);
    next.chars()
        .next()
        .is_some_and(|first| !matches!(first, ';' | '}' | '\n' | '\r' | '#' | ')' | ']'))
}
