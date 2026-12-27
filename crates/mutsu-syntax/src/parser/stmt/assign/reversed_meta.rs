//! `X` / `Z` over a reversed assignment (`XR-=`, `ZR[+]=`, `XR=`).
//!
//! `R` swaps the operands of the assignment under it, so the whole is no
//! assignment to its left side: rakudo parses it as the list infix `X` / `Z`
//! over an operator that stores into its right operands (#23296).

use super::*;

/// The `=` of an assignment metaoperator at the start of `rest`, not `==`,
/// `=>` or `=:=`.
// Cost: O(1).
pub fn assign_sign_len(rest: &str) -> Option<usize> {
    (rest.starts_with('=')
        && !["==", "=>", "=:=", "=~="]
            .iter()
            .any(|op| rest.starts_with(op)))
    .then_some(1)
}

/// `[OP]=` at the start of `input`: the length of the bracketed infix. An
/// infix looser than assignment takes the assignment metaoperator directly
/// under `X` / `Z` only (`loose`), and `,` never does.
// Cost: O(n), n = length of the bracketed infix.
pub(super) fn bracketed_assign_base(input: &str, loose: bool) -> Option<usize> {
    let end = super::bracket::find_matching_bracket(input)?;
    let inner = input[1..end].trim();
    if inner.is_empty()
        || (!loose || inner == ",")
            && crate::parser::expr::precedence_meta_ops::is_looser_than_assignment(inner)
        || crate::parser::expr::precedence_meta_ops::bracket_infix_at(input).is_none()
    {
        return None;
    }
    assign_sign_len(&input[end + 1..])?;
    Some(end + 1)
}

/// `r` at the `=` of the assignment it starts with under metaoperators that
/// change nothing (`$x S= 2`, `$x RR= 2`); any other text as it is.
// Cost: O(1), plus O(s) for `s` enclosing parser scopes at such a spelling.
pub fn plain_assign_at(r: &str) -> &str {
    let Some(inner) = r.strip_prefix("RR").or_else(|| r.strip_prefix('S')) else {
        return r;
    };
    let at = plain_assign_at(inner);
    let own_word = &r[..r.len() - at.len()];
    if assign_sign_len(at).is_some()
        && !crate::parser::stmt::simple::is_user_defined_infix(own_word)
    {
        at
    } else {
        r
    }
}

/// What follows an `=` that assigns to one item, whatever its target: under a
/// metaoperator that changes nothing (`@a S= 1, 2`) or in brackets
/// (`@a [=] 1, 2`). `None` for a plain `=`.
// Cost: that of `plain_assign_at`.
pub fn after_item_assign(r: &str) -> Option<&str> {
    if let Some(after) = r.strip_prefix("[=]") {
        return Some(after);
    }
    let at = plain_assign_at(r);
    (at.len() != r.len()).then(|| &at[1..])
}

/// `XR-=` at the start of `input`: `X` or `Z`, the operator under it with its
/// `R`s and its `=` (`R-=`), and the length of the whole.
// Cost: O(n), n = length of the operator.
pub fn parse_reversed_assign_meta(input: &str) -> Option<(&'static str, String, usize)> {
    let meta = match input.as_bytes().first()? {
        b'X' => "X",
        b'Z' => "Z",
        _ => return None,
    };
    let reversed = &input[1..];
    let base = reversed.trim_start_matches('R');
    if base.len() == reversed.len() {
        return None;
    }
    let base_len = if let Some(len) = assign_sign_len(base) {
        len
    } else if base.starts_with('[') {
        bracketed_assign_base(base, false)? + 1
    } else if let Some((rest, _)) = parse_compound_assign_op(base) {
        base.len() - rest.len()
    } else if let Some((rest, _)) = super::parse_set_compound_assign_op(base) {
        base.len() - rest.len()
    } else {
        let (rest, _) = parse_custom_compound_assign_op(base)?;
        base.len() - rest.len()
    };
    let len = 1 + reversed.len() - base.len() + base_len;
    let word_len = input
        .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
        .unwrap_or(input.len());
    // A declared infix spelled that way is the longer token.
    if crate::parser::stmt::simple::is_user_defined_infix(&input[..word_len])
        || crate::parser::stmt::simple::is_user_defined_infix(&input[1..word_len.max(1)])
    {
        return None;
    }
    Some((meta, input[1..len].to_string(), len))
}

/// `X=` or `Z=` when `input` starts with `R` over it.
// Cost: O(1).
pub fn reversed_plain_list_assign(input: &str) -> Option<&str> {
    let list = input.strip_prefix('R')?;
    (list.starts_with(['X', 'Z']) && assign_sign_len(&list[1..]).is_some()).then(|| &list[..2])
}

/// Whether `input` starts with `R` over a list assignment (`RX-=`), which
/// rakudo refuses to compose. The plain `RX=` / `RZ=` reverse `X=` / `Z=`.
// Cost: O(n), n = length of the operator.
pub fn is_reversed_list_assign(input: &str) -> bool {
    input.strip_prefix('R').is_some_and(|list| {
        list.starts_with(['X', 'Z'])
            && assign_sign_len(&list[1..]).is_none()
            && (parse_meta_compound_assign_op(list).is_some()
                || parse_reversed_assign_meta(list).is_some())
    })
}
