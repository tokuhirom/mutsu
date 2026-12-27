use crate::ast::Expr;
use crate::parser::expr::operators::enrich_expected_error;
use crate::parser::helpers::ws;
use crate::parser::parse_result::PError;
use crate::parser::parse_result::PResult;
use crate::token_kind::{NOT_THREADED, TokenKind};

/// True if `input` begins with one of the `(...)`-delimited (or Unicode-glyph)
/// set/baggy infix operators, e.g. `(elem)`, `(cont)`, `(<=)`, `∈`. Used by the
/// method-call parsers to tell a spaced infix operator (`.value (elem) $set`)
/// apart from a spaced argument list (`.value (1,2,3)`, which Raku itself
/// rejects as "Two terms in a row").
pub fn starts_with_set_infix_op(input: &str) -> bool {
    parse_set_op(input).is_some()
}

// Cost: O(k), k = number of set operator spellings; O(1) on an ASCII byte other than `(`.
fn parse_set_op(input: &str) -> Option<(TokenKind, usize)> {
    parse_set_op_plain(input)
        .or_else(|| crate::parser::expr::operators::sequential_meta(input, parse_set_op_plain))
}

/// [`parse_set_op`] without the `S` metaoperator (`1 S(+) 2`).
// Cost: O(1).
fn parse_set_op_plain(input: &str) -> Option<(TokenKind, usize)> {
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(input) {
        match canonical.as_str() {
            "(elem)" => return Some((TokenKind::SetElem, len)),
            "(cont)" => return Some((TokenKind::SetCont, len)),
            _ => {}
        }
    }
    // Every spelling below starts with `(` or a non-ASCII glyph: any other
    // ASCII byte starts none of them. Asked after nearly every term, at three
    // precedence levels.
    if input
        .as_bytes()
        .first()
        .is_none_or(|&b| b.is_ascii() && b != b'(')
    {
        return None;
    }
    // Only 6.c has the "precedes" and "succeeds" operators; from 6.d on they
    // are routines that refuse (`runtime::removed_operators`).
    if let Some(removed) = ["(<+)", "≼", "(>+)", "≽"]
        .into_iter()
        .find(|name| input.starts_with(name))
        && !crate::parser::current_language_version_starts_with("6.c")
    {
        return Some((TokenKind::Ident(removed.to_string()), removed.len()));
    }
    if input.starts_with("(==)") {
        Some((TokenKind::Ident("(==)".to_string()), 4))
    } else if input.starts_with('≡') {
        Some((TokenKind::Ident("≡".to_string()), '≡'.len_utf8()))
    } else if input.starts_with('≢') {
        Some((TokenKind::Ident("≢".to_string()), '≢'.len_utf8()))
    } else if input.starts_with("(|)") {
        Some((TokenKind::SetUnion, 3))
    } else if input.starts_with('∪') {
        Some((TokenKind::Ident("∪".to_string()), '∪'.len_utf8()))
    } else if input.starts_with("(&)") {
        Some((TokenKind::SetIntersect, 3))
    } else if input.starts_with('∩') {
        Some((TokenKind::Ident("∩".to_string()), '∩'.len_utf8()))
    } else if input.starts_with("(.)") {
        Some((TokenKind::SetMultiply, 3))
    } else if input.starts_with('⊍') {
        Some((TokenKind::Ident("⊍".to_string()), '⊍'.len_utf8()))
    } else if input.starts_with("(+)") {
        Some((TokenKind::SetAddition, 3))
    } else if input.starts_with('⊎') {
        Some((TokenKind::Ident("⊎".to_string()), '⊎'.len_utf8()))
    } else if input.starts_with("(-)") {
        Some((TokenKind::SetDiff, 3))
    } else if input.starts_with('∖') {
        Some((TokenKind::Ident("∖".to_string()), '∖'.len_utf8()))
    } else if input.starts_with("(^)") {
        Some((TokenKind::SetSymDiff, 3))
    } else if input.starts_with('⊖') {
        Some((TokenKind::Ident("⊖".to_string()), '⊖'.len_utf8()))
    } else if input.starts_with("(<=)") {
        Some((TokenKind::SetSubset, 4))
    } else if input.starts_with('⊆') {
        Some((TokenKind::SetSubset, '⊆'.len_utf8()))
    // The 6.c "precedes" (baggy subset) operators `(<+)` / `≼` are deprecated
    // aliases of `(<=)` / `⊆`. mutsu's `SetSubset` already compares
    // Bag/Mix multiplicities, so they map to the same TokenKind.
    } else if input.starts_with("(<+)") {
        Some((TokenKind::SetSubset, 4))
    } else if input.starts_with('≼') {
        Some((TokenKind::SetSubset, '≼'.len_utf8()))
    } else if input.starts_with("(>=)") {
        Some((TokenKind::SetSuperset, 4))
    } else if input.starts_with('⊇') {
        Some((TokenKind::SetSuperset, '⊇'.len_utf8()))
    // 6.c "succeeds" (baggy superset) operators `(>+)` / `≽`.
    } else if input.starts_with("(>+)") {
        Some((TokenKind::SetSuperset, 4))
    } else if input.starts_with('≽') {
        Some((TokenKind::SetSuperset, '≽'.len_utf8()))
    } else if input.starts_with("!(<)") {
        Some((TokenKind::Ident("⊄".to_string()), 4))
    } else if input.starts_with("(<)") {
        Some((TokenKind::SetStrictSubset, 3))
    } else if input.starts_with('⊂') {
        Some((TokenKind::SetStrictSubset, '⊂'.len_utf8()))
    } else if input.starts_with("(>)") {
        Some((TokenKind::SetStrictSuperset, 3))
    } else if input.starts_with('⊃') {
        Some((TokenKind::SetStrictSuperset, '⊃'.len_utf8()))
    } else if input.starts_with('⊄') {
        Some((TokenKind::Ident("⊄".to_string()), '⊄'.len_utf8()))
    } else if input.starts_with('⊅') {
        Some((TokenKind::Ident("⊅".to_string()), '⊅'.len_utf8()))
    } else if input.starts_with("(elem)") {
        Some((TokenKind::SetElem, 6))
    } else if input.starts_with(['∈', '∊']) {
        Some((TokenKind::SetElem, '∈'.len_utf8()))
    } else if input.starts_with("(cont)") {
        Some((TokenKind::SetCont, 6))
    } else if input.starts_with(['∋', '∍']) {
        Some((TokenKind::SetCont, '∋'.len_utf8()))
    } else {
        None
    }
}

/// Parse a negated set-membership / set-relational operator that returns a Bool
/// and can therefore be negated with the `!` meta-prefix or written with a
/// precomposed Unicode "negated" glyph. Returns the *positive* `TokenKind`,
/// which the caller wraps in a `Bang` unary.
///
/// Handles the ASCII forms `!(elem)`, `!(cont)`, `!(<=)`, `!(>=)`, `!(<)`,
/// `!(>)`, `!(==)`, the same relations spelled with their Unicode glyph
/// (`!\u{2208}`, `!\u{2286}`, ...), and the precomposed negated glyphs `\u{2209}`,
/// `\u{220C}`, `\u{2288}`, `\u{2289}`.
///
/// The `!` meta-prefix applies to any Bool-returning infix, so rather than
/// listing the negatable spellings a second time this defers to `parse_set_op`
/// and keeps whatever it returns if the relation is iffy. That is what admits
/// `@vars .= grep: * !\u{2208} @$positional` (Math::Symbolic), which the ASCII-only
/// list used to reject. The non-Bool set operators (`\u{222a}`, `\u{2229}`, `\u{2216}`, ...) stay
/// out, so `!\u{222a}` is still not an operator.
///
/// The third element is `true` for the precomposed glyphs. Rakudo declares those
/// as routines of their own over `Any`, so a Junction operand autothreads and
/// the negation applies per eigenstate; the `!` meta-prefix instead negates the
/// collapsed Bool.
fn parse_negated_set_op(input: &str) -> Option<(TokenKind, usize, bool)> {
    if input.starts_with('[') {
        // `1 [∉] $s`, `1 [!(elem)] $s`.
        return crate::parser::expr::operators::bracketed_op(input, |inner| {
            parse_negated_set_op(inner).map(|(tok, len, threaded)| ((tok, threaded), len))
        })
        .map(|((tok, threaded), len)| (tok, len, threaded));
    }
    if let Some(rest) = input.strip_prefix('!') {
        let (tok, len) = parse_set_op(rest)?;
        if !is_iffy_set_op(&tok) {
            return None;
        }
        return Some((tok, 1 + len, false));
    }
    // Precomposed Unicode negated glyphs.
    let glyph = input.chars().next()?;
    let tok = negated_glyph_relation(glyph)?;
    Some((tok, glyph.len_utf8(), true))
}

/// The positive relation a precomposed negated set glyph negates (`∉` -> `(elem)`).
// Cost: O(1).
pub fn negated_glyph_relation(glyph: char) -> Option<TokenKind> {
    Some(match glyph {
        '\u{2209}' => TokenKind::SetElem,
        '\u{220C}' => TokenKind::SetCont,
        '\u{2288}' => TokenKind::SetSubset,
        '\u{2289}' => TokenKind::SetSuperset,
        '\u{2284}' => TokenKind::SetStrictSubset,
        '\u{2285}' => TokenKind::SetStrictSuperset,
        _ => return None,
    })
}

/// True for the set operators that return a Bool and can therefore carry the
/// `!` meta-negation. `(==)`/`\u{2261}` are set equality, also Bool-valued.
// Cost: O(1).
fn is_iffy_set_op(tok: &TokenKind) -> bool {
    crate::chain_compare::set_relations::is_set_relation(tok)
}

/// One application of an operator of `ops` that a declaration in scope
/// redefines, at the place of the core operator.
// Cost: O(n), n = the operand's length.
pub fn redeclared_infix<'a>(
    r: &'a str,
    left: &mut Expr,
    ops: &[&str],
    operand: &dyn Fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<&'a str>, PError> {
    use crate::parser::expr::precedence::{redeclared_core_infix, try_custom_infix_word};
    if !redeclared_core_infix(r, ops) {
        return Ok(None);
    }
    let Some(level) = ops
        .first()
        .and_then(|op| crate::parser::stmt::simple::builtin_infix_level(op))
    else {
        return Ok(None);
    };
    try_custom_infix_word(r, left, level - 1, level, operand)
}

/// One of the set operators that build a set, at the start of `r`, of the
/// junctive-and level (`(&)`, `(.)`) or of the junctive-or one (`(|)`, `(-)`,
/// `(^)`, `(+)`): its token and length. `None` for the compound assignments
/// (`∪=`, `(-)=`), which the assignment layers read.
// Cost: O(1).
pub fn set_algebra_at(r: &str, and_level: bool) -> Option<(TokenKind, usize)> {
    let (tok, len) = parse_set_op(r)?;
    let is_and = match &tok {
        TokenKind::SetIntersect | TokenKind::SetMultiply => true,
        TokenKind::Ident(name) => matches!(name.as_str(), "∩" | "⊍"),
        _ => false,
    };
    if is_iffy_set_op(&tok) || is_and != and_level {
        return None;
    }
    let after = &r[len..];
    let assigns = after.starts_with('=') && !after.starts_with("==") && !after.starts_with("=>");
    (!assigns).then_some((tok, len))
}

/// One application of a set operator of a junctive level that a declaration in
/// scope redefines.
// Cost: O(n), n = the operand's length.
pub fn redeclared_set_algebra<'a>(
    r: &'a str,
    left: &mut Expr,
    and_level: bool,
    operand: &dyn Fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<&'a str>, PError> {
    let ops: &[&str] = if and_level {
        &["(&)", "(.)"]
    } else {
        &["(|)", "(-)", "(^)", "(+)"]
    };
    redeclared_infix(r, left, ops, operand)
}

/// One set relation (`(elem)`, `(<=)`, `!(cont)`, `∌`, `≡`, ...) after `left`, at
/// the chaining level: `1..2 ∈ [1..2]` is `(1..2) ∈ [1..2]`. `rhs` parses the
/// right operand at the next-tighter level. `None` when `r` does not start one.
// Cost: O(len of the operator + the right operand).
pub fn set_relation_tail<'a>(
    r: &'a str,
    left: &mut Option<Expr>,
    rhs: &dyn Fn(&'a str) -> PResult<'a, Expr>,
) -> Result<Option<&'a str>, PError> {
    if let Some((tok, len, threaded)) = parse_negated_set_op(r) {
        let op_text = r;
        let r = &r[len..];
        let (r, _) = ws(r)?;
        let (r, right) = rhs(r).map_err(|err| {
            enrich_expected_error(
                err,
                "expected expression after negated set operator",
                r.len(),
            )
        })?;
        let written = op_text[..len].trim_start_matches('[').trim_end_matches(']');
        let l = left.take().expect("left operand");
        *left = Some(Expr::spelled(
            Expr::Unary {
                op: if threaded {
                    TokenKind::Ident(NOT_THREADED.to_string())
                } else {
                    TokenKind::Bang
                },
                expr: Box::new(Expr::Binary {
                    left: Box::new(l),
                    op: tok,
                    right: Box::new(right),
                    form: Default::default(),
                }),
                word: false,
            },
            || {
                if threaded {
                    crate::ast::spelled::Spelling::NegatedSetGlyph(written.into())
                } else {
                    crate::ast::spelled::Spelling::NegatedSetInfix(written[1..].into())
                }
            },
        ));
        return Ok(Some(r));
    }
    let Some((tok, len)) = parse_set_op(r) else {
        return Ok(None);
    };
    if !is_iffy_set_op(&tok) {
        return Ok(None);
    }
    let spelling = crate::parser::expr::precedence::undeclared_spelling(r, len)
        .or_else(|| crate::parser::expr::precedence::declared_membership_glyph(r, len));
    let r = &r[len..];
    let (r, _) = ws(r)?;
    let (r, right) = rhs(r).map_err(|err| {
        enrich_expected_error(err, "expected expression after set operator", r.len())
    })?;
    let l = left.take().expect("left operand");
    // `3 ∈ $s` with an `infix:<(elem)>` declared: the core operator, by name.
    // With an `infix:<∈>` declared, that one: its opcode is `(elem)`'s.
    if let Some(name) = spelling {
        *left = Some(Expr::InfixFunc {
            name: name.to_string(),
            left: Box::new(l),
            right: vec![right],
            modifier: None,
        });
        return Ok(Some(r));
    }
    *left = Some(Expr::Binary {
        left: Box::new(l),
        op: tok,
        right: Box::new(right),
        form: Default::default(),
    });
    Ok(Some(r))
}

/// The `:value(V)` adverb after the right operand of `does` / `but`
/// (`$obj does R :value($x)`, Trait::Traced's `Tracer::Default`): the value
/// the role's one attribute starts with, as in `R(V)`. The right operand
/// becomes `R => V` marked [`crate::ast::BinaryForm::MixinValue`] (#20550).
/// Any other adverb is left alone: rakudo's `infix:<does>` takes only
/// `:value`.
pub fn mixin_value_adverb(input: &str, role: Expr) -> PResult<'_, Expr> {
    let (r, _) = ws(input)?;
    if !r.starts_with(":value") {
        return Ok((input, role));
    }
    let Ok((rest, pair)) = crate::parser::primary::colonpair_expr(r) else {
        return Ok((input, role));
    };
    let Expr::Binary {
        left: key,
        op: TokenKind::FatArrow,
        right: value,
        ..
    } = pair
    else {
        return Ok((input, role));
    };
    if !matches!(key.as_ref(), Expr::Literal(v) if v.to_string_value() == "value") {
        return Ok((input, role));
    }
    Ok((
        rest,
        Expr::Binary {
            left: Box::new(role),
            op: TokenKind::FatArrow,
            right: value,
            form: crate::ast::BinaryForm::MixinValue,
        },
    ))
}
