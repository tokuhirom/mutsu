use crate::ast::Expr;
use crate::parser::helpers::is_ident_char;
use crate::parser::stmt::simple::match_user_declared_infix_symbol_op;
use crate::token_kind::TokenKind;

/// Raku's "statement-ending block" rule: a closing brace `}` followed by a
/// newline terminates the current statement, so an infix operator on the next
/// line must NOT be consumed as part of the same expression.
///
/// `input` is the string that was passed to the current precedence function.
/// `rest` is the remaining input right after the left-hand expression.
/// `after_ws` is the remaining input after consuming whitespace from `rest`.
///
/// Returns `true` when the infix loop should break.
pub fn block_newline_terminates(input: &str, rest: &str, after_ws: &str, left: &Expr) -> bool {
    // `consumed_span` rather than an `input.len() - rest.len()` subtraction: a
    // heredoc left-hand side with trailing code on its marker line resumes the
    // parse on a freshly built buffer, so `rest` is not a tail slice of `input`
    // and the subtraction names an unrelated byte (#7954). No consumed span means
    // no `}` to find, and no statement for this rule to end.
    let Some(consumed) = crate::parser::expr::postfix::consumed_span(input, rest) else {
        return false;
    };
    // The `}` belongs to the LAST operand parsed, not to the whole left side:
    // in `$a ~ q{>}\n~ $b` the loop's `left` is already `$a ~ q{>}`, and the
    // brace that ends it is the quote's.
    let mut left = left;
    while let Expr::Binary { right, .. } = left {
        left = right;
    }
    // A `q{...}`/`qq{...}` quote also leaves a literal expression whose source
    // ends in `}`.  Its delimiter is not a block boundary: `qq{head}\n~ $x`
    // continues the expression in Rakudo.  The AST is the reliable
    // distinction here; a code block is represented by a block expression,
    // while a quote is a literal or string interpolation.  An anonymous
    // `regex`/`token`/`rule { ... }` declarator is a literal too, but its
    // `}` is a block's: it carries its declared source, a quote does not.
    let is_regex_declarator = match left {
        Expr::Literal(v) | Expr::LiteralSrc(v, ..) => v.regex_declared_source().is_some(),
        _ => false,
    };
    if !is_regex_declarator
        && matches!(
            left,
            Expr::Literal(_) | Expr::LiteralSrc(..) | Expr::StringInterpolation(_)
        )
    {
        return false;
    }
    // Nor is the `}` closing a hash subscript: `%h{"a"}\n~ $x` continues the
    // expression in rakudo (#9330).
    if crate::parser::expr::postfix::is_subscript_expr(left) {
        return false;
    }
    // Check if the character just before `rest` is `}`
    if !consumed.ends_with('}') {
        return false;
    }
    // Check if the whitespace gap between rest and after_ws contains a newline
    let gap = &rest[..rest.len() - after_ws.len()];
    gap.contains('\n')
}

/// Convert an operator string to its TokenKind for bracket infix notation.
pub fn op_str_to_token_kind(op: &str) -> Option<TokenKind> {
    match op {
        "..." | "…" => Some(TokenKind::DotDotDot),
        "...^" | "…^" => Some(TokenKind::DotDotDotCaret),
        "+" => Some(TokenKind::Plus),
        "-" => Some(TokenKind::Minus),
        "*" => Some(TokenKind::Star),
        "/" => Some(TokenKind::Slash),
        "%" => Some(TokenKind::Percent),
        "**" => Some(TokenKind::StarStar),
        "~" => Some(TokenKind::Tilde),
        "==" => Some(TokenKind::EqEq),
        "!=" => Some(TokenKind::BangEq),
        "=:=" => Some(TokenKind::Ident("=:=".to_string())),
        "!=:=" => Some(TokenKind::Ident("!=:=".to_string())),
        "<" => Some(TokenKind::Lt),
        ">" => Some(TokenKind::Gt),
        "<=" => Some(TokenKind::Lte),
        ">=" => Some(TokenKind::Gte),
        "<=>" => Some(TokenKind::LtEqGt),
        "===" => Some(TokenKind::EqEqEq),
        "~~" => Some(TokenKind::SmartMatch),
        "&&" => Some(TokenKind::AndAnd),
        "||" => Some(TokenKind::OrOr),
        "^^" => Some(TokenKind::XorXor),
        "//" => Some(TokenKind::SlashSlash),
        "%%" => Some(TokenKind::PercentPercent),
        "+&" => Some(TokenKind::BitAnd),
        "+|" => Some(TokenKind::BitOr),
        "+^" => Some(TokenKind::BitXor),
        "~&" => Some(TokenKind::Ident("~&".to_string())),
        "~|" => Some(TokenKind::Ident("~|".to_string())),
        "~^" => Some(TokenKind::Ident("~^".to_string())),
        "(|)" => Some(TokenKind::SetUnion),
        "∪" => Some(TokenKind::Ident(op.to_string())),
        "(+)" => Some(TokenKind::SetAddition),
        "⊎" => Some(TokenKind::Ident(op.to_string())),
        "(&)" => Some(TokenKind::SetIntersect),
        "∩" => Some(TokenKind::Ident(op.to_string())),
        "(.)" => Some(TokenKind::SetMultiply),
        "⊍" => Some(TokenKind::Ident(op.to_string())),
        "(^)" => Some(TokenKind::SetSymDiff),
        "⊖" => Some(TokenKind::Ident(op.to_string())),
        "(elem)" | "∈" => Some(TokenKind::SetElem),
        "(cont)" | "∋" => Some(TokenKind::SetCont),
        // Word operators are represented as Ident tokens
        "eq" | "ne" | "lt" | "gt" | "le" | "ge" | "leg" | "cmp" | "coll" | "unicmp" | "min"
        | "max" | "gcd" | "lcm" | "and" | "or" | "not" | "after" | "before" => {
            Some(TokenKind::Ident(op.to_string()))
        }
        _ => None,
    }
}

/// `left [op] right`: the operator itself, or a call of `infix:<op>` when the
/// parser has no token for it (`[?^]`).
// Cost: O(k), k = length of `op`.
pub fn bracketed_infix(op: String, left: Expr, right: Expr) -> Expr {
    match op_str_to_token_kind(&op) {
        Some(token) => Expr::Binary {
            left: Box::new(left),
            op: token,
            right: Box::new(right),
            form: Default::default(),
        },
        None => Expr::InfixFunc {
            name: op,
            left: Box::new(left),
            right: vec![right],
            modifier: None,
        },
    }
}

/// Find the index of the closing `]` that matches the opening `[` at position 0.
/// Returns the index of the matching `]`, or None if not found.
pub(super) fn find_matching_bracket(input: &str) -> Option<usize> {
    let mut depth = 0;
    for (i, c) in input.char_indices() {
        match c {
            '[' => depth += 1,
            ']' => {
                depth -= 1;
                if depth == 0 {
                    return Some(i);
                }
            }
            _ => {}
        }
    }
    None
}

/// Flatten nested bracket operator notation into a simple string.
/// e.g., "+" → "+", "R-" → "R-", "R[R-]" → "RR-", "[+]" → "+", "R[R[R-]]" → "RRR-"
fn flatten_bracket_op(s: &str) -> String {
    if s.is_empty() {
        return String::new();
    }
    let first = s.as_bytes()[0];
    // Handle plain bracket: [op] → flatten(op)
    if first == b'['
        && let Some(end) = find_matching_bracket(s)
    {
        let inner = &s[1..end];
        return flatten_bracket_op(inner);
    }
    // Handle meta + bracket: R[op] → R + flatten(op)
    if (first == b'R' || first == b'Z' || first == b'X')
        && s.len() > 1
        && s.as_bytes()[1] == b'['
        && let Some(end) = find_matching_bracket(&s[1..])
    {
        let inner = &s[2..1 + end];
        let flattened_inner = flatten_bracket_op(inner);
        let rest = &s[1 + end + 1..];
        return format!("{}{}{}", first as char, flattened_inner, rest);
    }
    s.to_string()
}

/// Known operators for bracket infix and meta-op bracket notation.
const KNOWN_OPS: &[&str] = &[
    "...^", "...", "…^", "…", "**", "==", "!=", "=:=", "!=:=", "<=", ">=", "<=>", "===", "~~",
    "%%", "//", "||", "&&", "~&", "~|", "~^", "~", "+", "-", "*", "/", "%", "<", ">", "+&", "+|",
    "+^", "?&", "?|", "?^", "cmp", "coll", "unicmp", "min", "max", "eq", "ne", "lt", "gt", "le",
    "ge", "leg", "and", "or", "not", "after", "before", "gcd", "lcm", ",", "(|)", "(&)", "(.)",
    "(+)", "(^)", "(elem)", "(cont)", "∪", "∩", "⊍", "⊎", "⊖", "∈", "∋",
];

fn parse_meta_set_op(input: &str) -> Option<(String, usize)> {
    const META_SET_OPS: &[(&str, &str)] = &[
        ("(|)", "(|)"),
        ("(&)", "(&)"),
        ("(.)", "(.)"),
        ("(+)", "(+)"),
        ("(-)", "(-)"),
        ("(^)", "(^)"),
        ("(elem)", "(elem)"),
        ("(cont)", "(cont)"),
        ("∪", "∪"),
        ("∩", "∩"),
        ("⊍", "(.)"),
        ("⊎", "(+)"),
        ("∖", "(-)"),
        ("⊖", "⊖"),
        ("∈", "∈"),
        ("∋", "∋"),
    ];
    for (prefix, normalized) in META_SET_OPS {
        if input.starts_with(prefix) {
            return Some(((*normalized).to_string(), prefix.len()));
        }
    }
    None
}

/// Detect `Z??`, `X??`, `R??`, `S??` -- a meta-op letter immediately (no
/// space) adjacent to the ternary's opening `??`. rakudo refuses to
/// distribute the ternary conditional pairwise like an ordinary infix and
/// diagnoses this by name: `X::Syntax::CannotMeta`, e.g. "Cannot zip with ??
/// 2 !! because ternary operators are too fiddly"
/// (`roast/S03-operators/ternary.t` "fiddly meta error indicates what
/// operator is used").
///
/// A *spaced* `Z ??`/`R ??`/... does NOT hit this path: `Z` there is either a
/// complete bare zip (`Z`/`X`) or an incomplete `R`/`S` with its own separate
/// diagnosis, and the `??` that follows starts its own term (raising
/// `X::Syntax::DuplicatedPrefix` via `duplicated_prefix_run` once that lands).
/// Adjacency is exactly how rakudo tells the two apart, mirroring `Z^^`
/// (`news/2026-08/metaop-doubled-infix-base.md`).
///
/// Returns `None` when `input` doesn't start with one of the four adjacent
/// spellings, so callers fall through to their normal parse attempts.
pub fn cannot_meta_ternary_error(input: &str) -> Option<crate::parser::parse_result::PError> {
    let meta_word = if input.starts_with("Z??") {
        "zip with"
    } else if input.starts_with("X??") {
        "cross with"
    } else if input.starts_with("R??") {
        "reverse the args of"
    } else if input.starts_with("S??") {
        "sequence the args of"
    } else {
        return None;
    };
    let after_letter = &input[1..];
    // The `operator` attribute is the ternary's `?? … !!` span -- up to and
    // including the first `!!`, matching rakudo's own text. A malformed
    // ternary with no `!!` at all falls back to the whole remainder; this
    // only affects the diagnostic's cosmetic operand text.
    let operand_text = match after_letter.find("!!") {
        Some(idx) => &after_letter[..idx + 2],
        None => after_letter,
    };
    Some(cannot_meta_error(
        meta_word,
        operand_text,
        "ternary",
        input.len(),
    ))
}

/// rakudo's own phrase for what each metaop letter does, as it appears in an
/// `X::Syntax::CannotMeta` message and in the exception's `.meta` attribute.
fn meta_letter_phrase(letter: char) -> Option<&'static str> {
    Some(match letter {
        'R' => "reverse the args of",
        'Z' => "zip with",
        'X' => "cross with",
        'S' => "sequence the args of",
        _ => return None,
    })
}

/// Infix operators looser than assignment. `[OP]=` only composes into an
/// assignment metaop when `OP` is *tighter* than assignment, so for these the
/// `=` stays a plain assignment operator — and a metaop letter in front then
/// has nothing but that `=` left to meta, which rakudo refuses.
const LOOSER_THAN_ASSIGNMENT: &[&str] =
    &["and", "andthen", "notandthen", "or", "orelse", "xor", ","];

/// Whether the infix `op` is looser than assignment, which has no
/// assignment metaoperator over it.
// Cost: O(1).
pub fn is_looser_than_assignment(op: &str) -> bool {
    LOOSER_THAN_ASSIGNMENT.contains(&op)
}

/// Detect `R[and]= 42` and friends — a metaop letter over a bracketed infix
/// that is looser than assignment, followed by `=`. rakudo names the leftover
/// `=` itself: "Cannot reverse the args of = because assignment operator
/// operators are too fiddly" (`roast/S03-metaops/reverse.t`, which matches
/// `.meta` / `.operator` / `.reason`). Verified against
/// `raku -e 'my $a; $a R[and]= 42'` and its `S` and `or`/`xor`/`orelse`/`,`
/// variants (`Z` and `X` do compose); the tighter `R[+]= 42` really does
/// compose and must keep parsing.
///
/// `RX-=` / `RZ=` name the `=` too, as a list assignment.
///
/// What follows the `=` does not matter — rakudo raises this for `R[and]== 42`
/// and `R[and]=> 42` alike.
pub fn cannot_meta_loose_bracket_assign_error(
    input: &str,
) -> Option<crate::parser::parse_result::PError> {
    let phrase = meta_letter_phrase(input.chars().next()?)?;
    let sequenced_list_assign = || {
        input.strip_prefix('S').is_some_and(|inner| {
            inner.starts_with(",=")
                || crate::parser::stmt::assign::parse_meta_compound_assign_op(inner)
                    .is_some_and(|(_, meta, _)| meta != "R")
        })
    };
    if crate::parser::stmt::assign::is_reversed_list_assign(input) || sequenced_list_assign() {
        return Some(cannot_meta_error(
            phrase,
            "=",
            "list assignment",
            input.len(),
        ));
    }
    let r = &input[1..];
    if !r.starts_with('[') {
        return None;
    }
    let end = find_matching_bracket(r)?;
    let base = r[1..end].trim();
    if !LOOSER_THAN_ASSIGNMENT.contains(&base) {
        return None;
    }
    // `@a X[and]= 42` crosses with the assignment `and=`.
    if input.starts_with(['X', 'Z']) && base != "," {
        return None;
    }
    if !r[end + 1..].starts_with('=') {
        return None;
    }
    Some(cannot_meta_error(
        phrase,
        "=",
        "assignment operator",
        input.len(),
    ))
}

/// Build the `X::Syntax::CannotMeta` rakudo raises for a metaop it refuses to
/// compose. `operand_text` is the operator spelling that both the message and
/// the `.operator` attribute name; `dba` is rakudo's own category word for it
/// ("conditional", "assignment operator", ...), which the message repeats as
/// "{dba} operators are too fiddly".
pub fn cannot_meta_error(
    meta_word: &str,
    operand_text: &str,
    dba: &str,
    remaining_len: usize,
) -> crate::parser::parse_result::PError {
    cannot_meta_because(meta_word, operand_text, dba, "too fiddly", remaining_len)
}

/// [`cannot_meta_error`] with the reason the metaoperator is refused for.
pub fn cannot_meta_because(
    meta_word: &str,
    operand_text: &str,
    dba: &str,
    reason: &str,
    remaining_len: usize,
) -> crate::parser::parse_result::PError {
    let message = format!("Cannot {meta_word} {operand_text} because {dba} operators are {reason}");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "meta",
        crate::ast::compile_error::ErrAttr::str(meta_word.to_string()),
    );
    attrs.insert(
        "operator",
        crate::ast::compile_error::ErrAttr::str(operand_text.to_string()),
    );
    attrs.insert(
        "reason",
        crate::ast::compile_error::ErrAttr::str(reason.to_string()),
    );
    attrs.insert(
        "dba",
        crate::ast::compile_error::ErrAttr::str(dba.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::CannotMeta"),
        attrs,
    );
    let mut err = crate::parser::parse_result::PError::raw(
        format!("X::Syntax::CannotMeta: {message}"),
        Some(remaining_len),
    );
    err.exception = Some(Box::new(exception));
    err
}

/// The iffy infixes a metaoperator may negate (`X!~~`, `Z!eq`, `X!and`).
const NEGATABLE_META_BASES: &[&str] = &[
    "~~", "==", "===", "=:=", "<", ">", "<=", ">=", "eq", "ne", "lt", "gt", "le", "ge", "eqv",
    "%%", "before", "after", "(elem)", "(cont)", "∈", "∋", "(<)", "(>)", "(<=)", "(>=)", "(==)",
    "⊂", "⊃", "⊆", "⊇", "≡", "&&", "||", "^^", "and", "or", "xor",
];

/// Whether `op` names an infix: a core one, a declared one, or either under
/// metaoperator letters or brackets.
// Cost: O(k), k = known infixes.
pub fn is_known_infix(op: &str) -> bool {
    let bare = op.trim_start_matches(['R', 'X', 'Z', 'S', '!', '[']);
    let bare = bare.trim_end_matches(']');
    // `X` and `Z` are infixes of their own.
    if bare.is_empty() {
        return op.trim_end_matches(']').ends_with(['X', 'Z']);
    }
    !bare.starts_with(char::is_alphabetic)
        || KNOWN_OPS.contains(&bare)
        || crate::core_infix_names::rakudo_declares_infix(bare)
        || crate::parser::stmt::simple::is_user_defined_infix(bare)
}

/// Whether the whole word `input` starts with is a declared infix (`Sx` in
/// `1 Sx 2`), which is a longer token than a metaoperator letter.
// Cost: O(w + s), w = length of the word, s = enclosing parser scopes.
pub fn declared_infix_word_at(input: &str) -> bool {
    let word = input
        .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
        .unwrap_or(input.len());
    crate::parser::stmt::simple::is_user_defined_infix(&input[..word])
}

/// The infix `op` without the `S` metaoperators in front, when there is one
/// over a known infix.
// Cost: O(k), k = known infixes.
pub(super) fn without_leading_sequential(op: &str) -> Option<&str> {
    let inner = op.strip_prefix('S')?.trim_start_matches('S');
    (!crate::parser::stmt::simple::is_user_defined_infix(op) && is_known_infix(inner))
        .then_some(inner)
}

/// Parse meta operator: R-, X+, Zcmp, R[+], Z[~], R[R[R-]], RR[R-], etc.
pub fn parse_meta_op(input: &str) -> Option<(String, String, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    // `1 SR- 2`, `@a SZ+ @b`, `1 S[+] 2`: `S` over a metaoperator.
    if let Some(inner) = input.strip_prefix('S') {
        if declared_infix_word_at(input) {
            return None;
        }
        // `S[+]` is `RR[+]`: a metaoperator over brackets, which changes
        // nothing.
        if inner.starts_with('[') {
            let end = find_matching_bracket(inner)?;
            let op = flatten_bracket_op(&inner[1..end]);
            return is_known_infix(&op).then(|| ("R".to_string(), format!("R{op}"), end + 2));
        }
        return parse_meta_op(inner)
            .filter(|(_, op, _)| op.is_empty() || is_known_infix(op))
            .map(|(meta, op, len)| (meta, op, len + 1));
    }
    if let Some((meta, op, len)) = crate::parser::stmt::assign::parse_reversed_assign_meta(input) {
        return Some((meta.to_string(), op, len));
    }
    // `RX=` / `RZ=`: the list assignment with its operands swapped.
    if let Some(list) = crate::parser::stmt::assign::reversed_plain_list_assign(input) {
        return Some(("R".to_string(), list.to_string(), 1 + list.len()));
    }
    // `RX-=` composes to nothing (`cannot_meta_loose_bracket_assign_error`).
    if crate::parser::stmt::assign::is_reversed_list_assign(input) {
        return None;
    }
    let meta = if input.starts_with('R') {
        "R"
    } else if input.starts_with('X') {
        "X"
    } else if input.starts_with('Z') {
        "Z"
    } else if input.starts_with("!R") {
        // `1 !R== 2`: the negation of a reversed iffy infix (#23182).
        let (meta, op, len) = parse_meta_op(&input[1..])?;
        let base = op.trim_start_matches('R');
        return NEGATABLE_META_BASES
            .contains(&base)
            .then(|| ("!".to_string(), format!("{meta}{op}"), 1 + len));
    } else {
        return None;
    };
    parse_meta_base(meta, &input[1..])
}

/// The infix `r` starts with under the metaoperator `meta` (`R`, `X` or `Z`):
/// the metaoperator, the infix and the length of both.
// Cost: O(k), k = known infixes.
fn parse_meta_base(meta: &str, r: &str) -> Option<(String, String, usize)> {
    // `1 RS- 2`, `@a ZSmax @b`: `S` under the metaoperator changes nothing.
    if let Some(inner) = r.strip_prefix('S')
        && !declared_infix_word_at(r)
        && let Some((meta, op, len)) = parse_meta_base(meta, inner)
        && is_known_infix(&op)
    {
        return Some((meta, op, len + 1));
    }

    // Try bracket notation: R[op], Z[op], X[op]
    if r.starts_with('[')
        && let Some(end) = find_matching_bracket(r)
    {
        let inner = &r[1..end];
        let op = flatten_bracket_op(inner);
        return Some((meta.to_string(), op, 1 + end + 1));
    }

    // Try chained meta with brackets: RR[op], RZ[op], etc.
    if let Some((inner_meta, inner_op, inner_len)) = parse_meta_op(r) {
        let op = format!("{}{}", inner_meta, inner_op);
        return Some((meta.to_string(), op, 1 + inner_len));
    }

    // Set operators in parenthesized and unicode form used by meta ops:
    // Z(&), Z∩, X(|), X∪, etc.
    if let Some((op, len)) = parse_meta_set_op(r) {
        return Some((meta.to_string(), op, 1 + len));
    }

    // A hyper infix under the meta: `R»+«`, `Z»+«` (#22962).
    if let Some((_, _, _, len)) = super::hyper_spelling::parse_hyper_op(r)
        && !r[len..].starts_with('=')
    {
        return Some((meta.to_string(), r[..len].to_string(), 1 + len));
    }

    // A declared symbolic infix may extend a built-in prefix (`+%`, `+++`,
    // `<>`). Let it win when it is the longer token. Equal-length spellings
    // stay with the built-in operator, matching the ordinary infix parser.
    let user_sym = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r);

    // Try symbolic operators first (multi-char then single-char)
    let ops: &[&str] = &[
        // Sequence (`...`/`...^`) and range (`..`/`..^`/`^..`/`^..^`) operators must
        // precede the shorter forms: `...` before `..`, `^..^` before `^..`, `..^`
        // before `..`. This lets `R..`/`R^..^`/etc. (reversed range) parse as a
        // meta-op over the range base op.
        // `===` must precede `==`, and `^^` must precede the bare `^` at the
        // end — a metaop base is matched by longest spelling, and a shorter
        // prefix winning silently changes the program: `1 Z^^ 2` used to parse
        // as bare `Z` over `^(^2)` and die with `X::Range::InvalidArg` instead
        // of zipping two booleans. The range/sequence forms above are ordered
        // for the same reason.
        "...^", "...", "…^", "…", "^..^", "^..", "..^", "..", "**", "=>", "===", "==", "!=:=",
        "=:=", "!=", "<=", ">=", "~~", "%%", "//", "&&", "||", "^^", "+&", "+|", "+^", "+<", "+>",
        "~&", "~|", "~^", "~", "+", "-", "*", "/", "%", "^", "<", ">", ",",
    ];
    // A negated base (`X!~~`, `Z!==`, `R!eq`): the `!` metaoperator over an
    // iffy infix, kept in the spelling as `!op`.
    if let Some(negated) = r.strip_prefix('!')
        && (!r.starts_with("!=") || r.starts_with("!=="))
        && let Some(op) = NEGATABLE_META_BASES
            .iter()
            .filter(|op| negated.starts_with(**op))
            .max_by_key(|op| op.len())
        && !negated[op.len()..].starts_with(|c: char| c.is_alphanumeric() || c == '_')
    {
        return Some((meta.to_string(), format!("!{op}"), 2 + op.len()));
    }
    let builtin_len = ops
        .iter()
        .filter(|op| r.starts_with(**op))
        .map(|op| op.len())
        .max()
        .unwrap_or(0);
    if let Some((op, len)) = user_sym.as_ref()
        && *len > builtin_len
    {
        return Some((meta.to_string(), op.clone(), 1 + len));
    }
    // Any other symbolic infix rakudo declares, when it is the longer
    // spelling: `Z<=>`, `Z=~=`, `Z?|`, `Z^...`, `Z&`, `Z≡`, `Z⊂` (#22962).
    if let Some(op) = crate::core_infix_names::longest_core_symbolic_infix(r)
        && op.len() > builtin_len
        && user_sym.as_ref().is_none_or(|(_, len)| *len < op.len())
    {
        return Some((meta.to_string(), op.to_string(), 1 + op.len()));
    }
    for op in ops {
        if r.starts_with(op) {
            return Some((meta.to_string(), op.to_string(), 1 + op.len()));
        }
    }
    // Unicode infix aliases (`×`, `÷`, `≤`, `−`, ...). The runtime already
    // folds these for exactly these meta forms — `canonical_infix` turns `Z×`
    // into a `Zip` layer over a `*` leaf — but the scan above is ASCII-only, so
    // the parser stopped at the non-ASCII byte and `@a Z× @b` never got that
    // far (#9034). They are matched after the ASCII table, not inside it, so an
    // alias can never shadow a longer ASCII spelling; no alias is a prefix of
    // an ASCII operator, so the order between the two is not otherwise
    // load-bearing. The alias is kept verbatim in the returned op: the fold to
    // ASCII belongs to `canonical_infix` at lowering time, and rewriting it
    // here would make `Z×` indistinguishable from `Z*` in the AST.
    for (alias, _) in crate::op_names::UNICODE_INFIX_ALIASES {
        if r.starts_with(alias) {
            return Some((meta.to_string(), (*alias).to_string(), 1 + alias.len()));
        }
    }
    // Try word operators: cmp, min, max, eq, ne, lt, gt, le, ge, leg
    let word_ops: &[&str] = &[
        "unicmp", "cmp", "coll", "min", "max", "eq", "ne", "lt", "gt", "le", "ge", "leg",
    ];
    for op in word_ops {
        if r.starts_with(op) && !is_ident_char(r.as_bytes().get(op.len()).copied()) {
            return Some((meta.to_string(), op.to_string(), 1 + op.len()));
        }
    }
    if let Some((op, len)) = parse_meta_set_op(r) {
        return Some((meta.to_string(), op, 1 + len));
    }
    // User-declared symbol infix operators: R⋅, Z⋅, X⋅, RT*, etc.
    // Try this before word ops since declared symbols may start with a letter
    // but extend with non-word chars (e.g. T* should match the declared infix,
    // not just the word portion "T").
    // Custom word operators: Xwtf, Zfoo-bar, Rcustom-op
    let word_op = parse_meta_word_op(r);
    // Prefer the longer match between user-declared symbol and word ops
    match (user_sym, word_op) {
        (Some((sym, sym_len)), Some((word, word_len))) => {
            if sym_len >= word_len {
                return Some((meta.to_string(), sym, 1 + sym_len));
            } else {
                return Some((meta.to_string(), word, 1 + word_len));
            }
        }
        (Some((sym, sym_len)), None) => {
            return Some((meta.to_string(), sym, 1 + sym_len));
        }
        (None, Some((word, word_len))) => {
            return Some((meta.to_string(), word, 1 + word_len));
        }
        (None, None) => {}
    }
    // Bare Z (zip with comma) or bare X (cross product) — followed by non-ident, non-operator char
    if (meta == "Z" || meta == "X") && !is_ident_char(r.as_bytes().first().copied()) {
        return Some((meta.to_string(), String::new(), 1));
    }
    None
}

fn parse_meta_word_op(input: &str) -> Option<(String, usize)> {
    let first = input.chars().next()?;
    if !first.is_alphabetic() && first != '_' {
        return None;
    }
    let mut end = first.len_utf8();
    for ch in input[end..].chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '-' {
            end += ch.len_utf8();
        } else {
            break;
        }
    }
    Some((input[..end].to_string(), end))
}

pub fn strip_sequence_op(input: &str) -> Option<(&str, TokenKind, &str)> {
    // The `S` (sequential) metaoperator over a sequence infix (`1 S... 2`)
    // is that infix: mutsu never runs an infix in parallel.
    if let Some(inner) = input.strip_prefix('S')
        && inner.starts_with(['.', '…', '^'])
    {
        return strip_sequence_op_plain(inner);
    }
    strip_sequence_op_plain(input)
}

fn strip_sequence_op_plain(input: &str) -> Option<(&str, TokenKind, &str)> {
    // Left-exclusive sequence operators (`^...`, `^...^`) generate the same
    // series as `...`/`...^` but drop the first element. The `op_str` keeps its
    // leading `^` so the caller can wrap the result in `.skip(1)`; the returned
    // `TokenKind` is the plain end-inclusive/exclusive sequence op.
    if let Some(rest) = input.strip_prefix("^...^") {
        Some((rest, TokenKind::DotDotDotCaret, "^...^"))
    } else if let Some(rest) = input.strip_prefix("^…^") {
        Some((rest, TokenKind::DotDotDotCaret, "^…^"))
    } else if let Some(rest) = input.strip_prefix("^…") {
        Some((rest, TokenKind::DotDotDot, "^…"))
    } else if input.starts_with("^...") && !input.starts_with("^....") {
        Some((&input[4..], TokenKind::DotDotDot, "^..."))
    } else if let Some(rest) = input.strip_prefix("...^") {
        Some((rest, TokenKind::DotDotDotCaret, "...^"))
    } else if let Some(rest) = input.strip_prefix("…^") {
        Some((rest, TokenKind::DotDotDotCaret, "…^"))
    } else if input.starts_with("...")
        // `1....chars` is `1 ... .chars` (#23182).
        && !input[3..]
            .strip_prefix('.')
            .is_some_and(|after| !after.starts_with(crate::parser::helpers::is_raku_identifier_start))
    {
        Some((&input[3..], TokenKind::DotDotDot, "..."))
    } else if let Some(rest) = input.strip_prefix("…") {
        Some((rest, TokenKind::DotDotDot, "…"))
    } else {
        None
    }
}

/// A bracketed hyper infix, `[»+«]`: its op, DWIM sides and total length.
pub fn parse_bracket_hyper_op(input: &str) -> Option<(String, bool, bool, usize)> {
    if !input.starts_with('[') {
        return None;
    }
    let end = find_matching_bracket(input)?;
    let inner = &input[1..end];
    let (op, dwim_left, dwim_right, len) = super::hyper_spelling::parse_hyper_op(inner)?;
    (len == inner.len() && op != "=").then_some((op, dwim_left, dwim_right, end + 1))
}

/// Parse bracket infix operator: `[+]`, `[R-]`, `[Z*]`, `[Z[cmp]]`, `[blue]`, etc.
/// Returns (kind, total_consumed_len) where kind is an enum describing
/// whether it's a plain op, meta op, or user-defined infix.
pub enum BracketInfix {
    /// A plain operator like `+`, `-`, `*`, `cmp`
    PlainOp(String, usize),
    /// A meta operator like `R-`, `Z*`, `Zcmp`
    MetaOp(String, String, usize),
    /// A user-defined infix like `blue`; an empty name for `[[]]`
    UserInfix(String, usize),
}

pub fn parse_bracket_infix_op(input: &str) -> Option<BracketInfix> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    if !input.starts_with('[') {
        return None;
    }
    // Don't match [&func] (handled by parse_infix_term_op); `[&]` and
    // `[&&]` are the junction and logical-and infixes.
    if input.starts_with("[&") && !input.starts_with("[&]") && !input.starts_with("[&&]") {
        return None;
    }
    let end = find_matching_bracket(input)?;
    let inner = &input[1..end];
    if inner.is_empty() {
        return None;
    }
    let total_len = end + 1;
    let mut flattened = flatten_bracket_op(inner);
    if let Some(op) = without_leading_sequential(&flattened) {
        flattened = op.to_string();
    }
    if inner.starts_with('[') && flattened.trim().is_empty() {
        // `[[ ]]`: brackets around nothing, which the caller refuses.
        flattened.clear();
    }

    // Check if it's a meta-prefixed op
    let first = flattened.as_bytes().first().copied().unwrap_or_default();
    // `!=` is an operator of its own, not a negated `=`.
    if matches!(first, b'R' | b'Z' | b'X' | b'!') && flattened != "!=" {
        let meta_ch = &flattened[..1];
        let op = &flattened[1..];
        // Make sure inner op is valid (known op or known meta pattern)
        if !op.is_empty() {
            return Some(BracketInfix::MetaOp(
                meta_ch.to_string(),
                op.to_string(),
                total_len,
            ));
        }
    }

    // Check if it's a known plain operator
    if KNOWN_OPS.contains(&flattened.as_str())
        || crate::core_infix_names::longest_core_symbolic_infix(&flattened)
            .is_some_and(|op| op.len() == flattened.len())
    {
        return Some(BracketInfix::PlainOp(flattened, total_len));
    }

    // Check if it's a user-defined infix name (identifier)
    if flattened
        .chars()
        .all(|c| c.is_alphanumeric() || c == '-' || c == '_')
    {
        return Some(BracketInfix::UserInfix(flattened, total_len));
    }

    // Check if it matches a user-declared infix symbol operator (e.g. [T+], [⋅])
    if let Some((symbol, len)) = match_user_declared_infix_symbol_op(inner)
        && len == inner.len()
    {
        return Some(BracketInfix::UserInfix(symbol, total_len));
    }

    None
}

#[cfg(test)]
mod tests {
    use super::parse_meta_op;

    #[test]
    fn parse_meta_op_accepts_set_union_variants() {
        assert_eq!(
            parse_meta_op("Z(|) 2..4"),
            Some(("Z".to_string(), "(|)".to_string(), 4))
        );
        assert_eq!(
            parse_meta_op("Z∪ 2..4"),
            Some(("Z".to_string(), "∪".to_string(), 1 + "∪".len()))
        );
    }

    #[test]
    fn parse_meta_op_accepts_not_container_identity() {
        assert_eq!(
            parse_meta_op("X!=:= $a, $b"),
            Some(("X".to_string(), "!=:=".to_string(), 5))
        );
    }

    #[test]
    fn parse_meta_op_accepts_container_identity() {
        assert_eq!(
            parse_meta_op("X=:= $a, $b"),
            Some(("X".to_string(), "=:=".to_string(), 4))
        );
    }
}
