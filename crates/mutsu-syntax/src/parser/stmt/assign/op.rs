use super::*;
use crate::rakuast::compound::op::COMPOUND_ASSIGN_OPS;

// Cost: O(k), k = number of compound operators; O(1) when no `=` is near.
pub fn parse_compound_assign_op(input: &str) -> Option<(&str, CompoundAssignOp)> {
    // `[&&=]`: the bracketed spelling of a compound assignment operator.
    if let Some(inner) = input.strip_prefix('[') {
        let (after, op) = parse_compound_assign_op(inner)?;
        return after.strip_prefix(']').map(|after| (after, op));
    }
    // Every spelling below ends with `=` and is at most `notandthen=` long
    // (the Unicode aliases are three bytes): an input with no `=` in its first
    // bytes starts none of them. This is asked after nearly every term.
    const LONGEST: usize = "notandthen=".len();
    if !input.as_bytes().iter().take(LONGEST).any(|&b| b == b'=') {
        return None;
    }
    // Unicode arithmetic-operator aliases whose compound-assignment forms mirror
    // the ASCII ops: `×=` (U+00D7) == `*=`, `÷=` (U+00F7) == `/=`. Raku accepts
    // these; the multiplicative parser leaves `×`/`÷` before `=` alone so the
    // lvalue reaches here (mirroring the `*=` guard).
    //
    // A user-declared `infix:<×>`/`infix:<÷>` takes the alias back, exactly as
    // it does for the bare operator in `parse_multiplicative_op`: rakudo makes
    // `×=` the assignment metaop over `infix:<×>` *as spelled*, so it reaches
    // the user's candidate while `*=` (a different name) does not. Declining
    // here hands the spelling to `parse_custom_compound_assign_op`, which
    // already builds that metaop for any user symbol infix (`⋅=`).
    for (sym, op, bare) in [
        ("\u{00D7}=", CompoundAssignOp::Mul, "\u{00D7}"),
        ("\u{00F7}=", CompoundAssignOp::Div, "\u{00F7}"),
        // `−=` (U+2212 MINUS SIGN) == `-=` (#22962).
        ("\u{2212}=", CompoundAssignOp::Sub, "\u{2212}"),
    ] {
        if let Some(stripped) = input.strip_prefix(sym)
            && !crate::parser::stmt::simple::is_user_defined_infix(bare)
        {
            return Some((stripped, op));
        }
    }
    // `$a RR+= 2`: reversed twice is not reversed.
    if let Some(rest) = input.strip_prefix("RR") {
        return parse_compound_assign_op(rest);
    }
    for op in COMPOUND_ASSIGN_OPS {
        if let Some(stripped) = input.strip_prefix(op.symbol()) {
            return Some((stripped, *op));
        }
    }
    // Z-prefixed compound assignments (Z+=, Z//=, ...) are handled by
    // parse_meta_compound_assign_op, not here.
    None
}

pub fn parse_custom_compound_assign_op(input: &str) -> Option<(&str, String)> {
    // `$a %%= 2`: the assignment metaoperator over the divisibility infix
    // (rakudo: `$a` becomes `True`). It is no arithmetic compound, so it
    // takes the generic `OP=` route.
    if let Some(rest) = input.strip_prefix("%%=")
        && !rest.starts_with('=')
    {
        return Some((rest, "%%".to_string()));
    }
    // `$a ...= 3`: the assignment metaoperator over the sequence infix.
    for sequence in ["...^", "...", "\u{2026}^", "\u{2026}"] {
        if let Some(rest) = input.strip_prefix(sequence)
            && let Some(rest) = rest.strip_prefix('=')
            && !rest.starts_with(['=', '>'])
        {
            return Some((rest, sequence.to_string()));
        }
    }
    // `&f ∘= &g`: the assignment metaoperator over composition (#22962).
    if let Some(rest) = input.strip_prefix("\u{2218}=")
        && !rest.starts_with(['=', '>'])
    {
        return Some((rest, "o".to_string()));
    }
    // Try word-like custom operators (alphabetic/underscore start)
    let mut chars = input.char_indices();
    let (_, first) = chars.next()?;
    if first.is_alphabetic() || first == '_' {
        let mut end = first.len_utf8();
        for (idx, ch) in chars {
            if ch.is_alphanumeric() || ch == '_' || ch == '-' {
                end = idx + ch.len_utf8();
            } else {
                break;
            }
        }
        let name = &input[..end];
        if !matches!(
            name,
            "if" | "unless"
                | "for"
                | "while"
                | "until"
                | "given"
                | "when"
                | "with"
                | "without"
                | "not"
                // `Z=` / `X=` are metaoperators over `=`, not an `OP=`.
                | "Z"
                | "X"
        ) {
            let rest = &input[end..];
            if let Some(rest) = rest.strip_prefix('=') {
                // `@a.values Zmax= 9`, `Xdiv=`: a metaoperator over an
                // assignment, unless the whole word is a declared infix.
                if !crate::parser::stmt::simple::is_user_defined_infix(name)
                    && parse_meta_compound_assign_op(input).is_some()
                {
                    return None;
                }
                return Some((rest, name.to_string()));
            }
        }
    }

    // Try user-declared symbol infix operators (e.g. ⋅= for infix:<⋅>)
    if let Some((symbol, len)) =
        crate::parser::stmt::simple::match_user_declared_infix_symbol_op(input)
    {
        let rest = &input[len..];
        if let Some(rest) = rest.strip_prefix('=') {
            return Some((rest, symbol));
        }
    }

    None
}

/// `[OP]=` at the start of `input`: the rest and the infix, for an infix that
/// a metaoperator can assign with. `[,]=` is refused by the caller's
/// diagnostic, and `[+=]=` is no operator.
// Cost: O(n), n = length of the bracketed text.
fn parse_bracketed_assign_base(input: &str) -> Option<(&str, String)> {
    let inner = input.strip_prefix('[')?;
    let end = super::bracket::find_matching_bracket(input)?;
    let rest = input[end + 1..].strip_prefix('=')?;
    if rest.starts_with(['=', '>']) {
        return None;
    }
    let op = super::bracket::flatten_bracket_op(&inner[..end - 1]);
    let assigns = COMPOUND_ASSIGN_OPS.iter().any(|known| known.symbol() == op);
    (!assigns && !op.is_empty() && op != "," && op != "=").then_some((rest, op))
}

pub fn parse_meta_compound_assign_op(input: &str) -> Option<(&str, String, String)> {
    let (meta, after_meta) = if let Some(rest) = input.strip_prefix('R') {
        ("R", rest)
    } else if let Some(rest) = input.strip_prefix('X') {
        ("X", rest)
    } else {
        let rest = input.strip_prefix('Z')?;
        ("Z", rest)
    };
    if after_meta.starts_with('=')
        && !after_meta.starts_with("==")
        && !after_meta.starts_with("=>")
        && !after_meta.starts_with("=:=")
        // `Z=~=` zips with `=~=`, a longer infix than `=` (#22962).
        && crate::core_infix_names::longest_core_symbolic_infix(after_meta)
            .is_none_or(|op| op.len() <= 1)
    {
        return Some((&after_meta[1..], meta.to_string(), "=".to_string()));
    }
    if meta != "R" {
        // `(5, 6) ZR-= @a`: the reversed assignment writes the right operand.
        // The spelling keeps the `R` (`ZR=` is the bare `R`).
        if let Some(reversed) = after_meta.strip_prefix('R') {
            if let Some((rest, op)) = parse_bracketed_assign_base(reversed) {
                return Some((rest, meta.to_string(), format!("R{op}")));
            }
            if let Some((rest, inner, op)) = parse_meta_compound_assign_op(after_meta)
                && inner == "R"
            {
                let op = if op == "=" { "" } else { op.as_str() };
                return Some((rest, meta.to_string(), format!("R{op}")));
            }
        }
        // `@a X[+]= 1`, `@a Z[and]= 1, 2`. An operator reversed inside the
        // brackets keeps them: `Z[R-]=` writes the left operand.
        if let Some((rest, op)) = parse_bracketed_assign_base(after_meta) {
            let op = if op.starts_with('R') {
                format!("[{op}]")
            } else {
                op
            };
            return Some((rest, meta.to_string(), op));
        }
    }
    // `$x R♥= 2`: a user-declared symbol infix under the meta (#22962).
    if let Some((symbol, len)) =
        crate::parser::stmt::simple::match_user_declared_infix_symbol_op(after_meta)
        && let Some(rest) = after_meta[len..].strip_prefix('=')
        && !rest.starts_with(['=', '>'])
    {
        return Some((rest, meta.to_string(), symbol));
    }
    // `@a X∪= 1`, `$a R(+)= 1`: a set operator under the meta (#23182).
    if let Some((rest, spelling)) = super::parse_set_compound_assign_op(after_meta) {
        return Some((rest, meta.to_string(), spelling.to_string()));
    }
    let (rest, op) = parse_compound_assign_op(after_meta)?;
    let op_name = op
        .symbol()
        .strip_suffix('=')
        .unwrap_or(op.symbol())
        .to_string();
    Some((rest, meta.to_string(), op_name))
}
