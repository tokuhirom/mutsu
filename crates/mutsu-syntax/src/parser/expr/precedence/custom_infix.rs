use super::*;

pub fn parse_custom_infix_word(input: &str) -> Option<(String, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    // A declared infix in brackets (`1 [cat] 2`) is that infix, at its level.
    if input.starts_with('[') {
        if !crate::parser::expr::any_user_infix() {
            return None;
        }
        return crate::parser::expr::operators::bracketed_op(input, |inner| {
            parse_custom_infix_word(inner)
                .filter(|(name, _)| crate::parser::stmt::simple::is_user_defined_infix(name))
        });
    }
    // L10N infix entries are aliases of the canonical operator name. The
    // dedicated precedence parsers consume built-ins first; this fallback is
    // for list-level operators such as `minmax` and set-style names that do
    // not have a tighter hand-written parser.
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(input) {
        if crate::parser::primary::ident::is_infix_word_op(&canonical) {
            return None;
        }
        return Some((canonical, len));
    }
    let first = input.chars().next()?;
    let word_like = first.is_alphabetic() || first == '_';
    // Only a declared operator can be spelled with a symbol here.
    if !word_like && !crate::parser::expr::USER_INFIX_STARTS.may_start(input) {
        return None;
    }
    let mut word_match: Option<(String, usize)> = None;

    // Try word-like operators (alphabetic/underscore start)
    if word_like {
        let mut end = first.len_utf8();
        for ch in input[end..].chars() {
            if ch.is_alphanumeric() || ch == '_' || ch == '-' {
                end += ch.len_utf8();
            } else {
                break;
            }
        }
        let name = &input[..end];
        // A declared sigilless term symbol (e.g. `my \term = ...`) is a term, not
        // an infix operator. Without this guard, `uc term` would be misparsed as
        // `uc INFIX:<term> ...` instead of the listop call `uc(term)`.
        let is_declared_term = crate::parser::stmt::simple::match_user_declared_term_symbol(input)
            .is_some_and(|(_, consumed, _)| consumed == end);
        // A word immediately followed by `=` (but not `==`/`=>`) is a word
        // compound assignment (`div=`, `x=`, a user `op=`), not an infix use —
        // leave it for the assignment parser so `$n div= $p` parses, including
        // as the operand of a looser operator like `and`.
        let is_compound_assign = input[end..].starts_with('=')
            && !input[end..].starts_with("==")
            && !input[end..].starts_with("=>");
        // The closing delimiter of an in-scope `circumfix:<open close>` /
        // `postcircumfix:<open close>` is never an infix operator: in
        // `foo 5 bar` (or `α 5 ω`) the `bar` terminates the circumfix, and
        // claiming it as a speculative infix word leaves the circumfix
        // unclosed. Uppercase closers (`FOO 5 BAR`) were only ever safe by
        // accident, via `is_reserved_infix_word`'s uppercase rule.
        let is_circumfix_closer =
            crate::parser::stmt::simple::is_circumfix_close_delimiter_word(name);
        if !is_reserved_infix_word(name)
            && !is_declared_term
            && !is_compound_assign
            && !is_circumfix_closer
            && is_known_infix_word(name)
        {
            word_match = Some((name.to_string(), end));
        }
    }

    // Try user-declared symbol/mixed operators (e.g. ©, ×, _<_)
    let symbol_match = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(input)
        // `!!` closes a `??` then-branch, whatever user operator it also names.
        .filter(|(name, _)| !(name == "!!" && super::ternary::in_ternary_then_branch()))
        // `$x ♥= 2`: an `=` right after the symbol makes the compound
        // assignment, which the assignment level reads (#22962).
        .filter(|(_, len)| {
            let after = &input[*len..];
            !(after.starts_with('=') && !after.starts_with("==") && !after.starts_with("=>"))
        });

    // Prefer the longer match
    match (word_match, symbol_match) {
        (Some(w), Some(s)) => {
            if s.1 >= w.1 {
                Some(s)
            } else {
                Some(w)
            }
        }
        (Some(w), None) => Some(w),
        (None, Some(s)) => Some(s),
        (None, None) => None,
    }
}

pub fn parse_flipflop_infix(input: &str) -> Option<(String, usize)> {
    // A block's `}` ending the previous line ended the statement: an
    // operator spelled here starts a new one (`parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(input) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(input)
        && matches!(
            canonical.as_str(),
            "ff" | "ff^" | "fff" | "fff^" | "^ff" | "^ff^" | "^fff" | "^fff^"
        )
    {
        return Some((canonical, len));
    }
    if input.starts_with('[') {
        return crate::parser::expr::operators::bracketed_op(input, parse_flipflop_infix);
    }
    const OPS: &[&str] = &["^fff^", "^fff", "fff^", "fff", "^ff^", "^ff", "ff^", "ff"];
    for op in OPS {
        if let Some(rest) = input.strip_prefix(op)
            && !is_ident_char(rest.as_bytes().first().copied())
        {
            return Some(((*op).to_string(), op.len()));
        }
    }
    None
}

/// Whether a bare word is an infix operator the parser may take at all: one
/// declared in scope (`sub`/`multi`/`my &infix:<word>`, or imported), or one
/// rakudo's `CORE::` declares as `&infix:<word>`.
///
/// Anything else is a term following a term, and rakudo rejects it at compile
/// time with "Two terms in a row" (#9918). mutsu used to take every
/// non-reserved word here and resolve it at run time against a routine of the
/// same bare name, so `(1,2) cross (3,4)`, `(1,2) join (3,4)` and
/// `sub foo($a, $b) {...}; 1 foo 2` all ran, and even an unknown `1 foo 2`
/// failed only once execution reached it.
// Cost: O(s + log k), s = number of enclosing parser scopes, k = rakudo's core infix count.
fn is_known_infix_word(name: &str) -> bool {
    crate::parser::stmt::simple::is_user_defined_infix(name)
        || crate::parser::stmt::simple::lookup_custom_infix_precedence(name).is_some()
        || crate::core_infix_names::rakudo_declares_infix(name)
}

pub fn is_reserved_infix_word(name: &str) -> bool {
    // Under an L10N slang vocabulary the reserved words wear localized
    // spellings, and a word that spells `if` is as reserved as `if` itself —
    // otherwise `1 の場合 1` reads as a user-defined word infix named `の場合`
    // instead of as the `if` statement modifier.
    if let Some(canonical) = crate::parser::stmt::simple::l10n_canonical_keyword(name) {
        return is_reserved_infix_word(&canonical);
    }
    if name
        .chars()
        .next()
        .map(|c| c.is_ascii_uppercase())
        .unwrap_or(false)
    {
        return true;
    }
    if name.chars().all(|c| c.is_ascii_uppercase()) {
        return true;
    }
    matches!(
        name,
        "if" | "unless"
            | "for"
            | "while"
            | "until"
            | "given"
            | "when"
            | "with"
            | "without"
            | "my"
            | "our"
            | "state"
            | "has"
            | "sub"
            | "method"
            | "class"
            | "role"
            | "grammar"
            | "module"
            | "package"
            | "token"
            | "rule"
            | "regex"
            | "multi"
            | "proto"
            | "constant"
            | "enum"
            | "subset"
            | "unit"
            | "use"
            | "need"
            | "return"
            | "last"
            | "next"
            | "redo"
            | "die"
            | "fail"
            | "take"
            | "do"
            | "try"
            | "quietly"
            | "react"
            | "whenever"
            | "loop"
            | "repeat"
            | "let"
            | "temp"
            | "where"
            | "is"
            | "does"
            | "as"
            | "of"
            | "and"
            | "or"
            | "not"
            | "xor"
            | "andthen"
            | "orelse"
            | "notandthen"
            | "min"
            | "max"
            | "cmp"
            | "coll"
            | "unicmp"
            | "leg"
            | "eq"
            | "ne"
            | "lt"
            | "gt"
            | "le"
            | "ge"
            | "eqv"
            | "ff"
            | "fff"
            | "after"
            | "before"
            | "gcd"
            | "lcm"
            | "x"
            | "xx"
            | "o"
    )
}

/// True when `input` opens with a custom infix word the parser has actually
/// SEEN declared, as opposed to a CORE infix word [`parse_custom_infix_word`]
/// also matches.
///
/// This is what lets a custom infix continue an expression across a newline.
/// A CORE word may not: a bare identifier opening the next line is
/// normally a new statement, and claiming it as an operator would swallow it. A
/// *declared* operator carries no such ambiguity — it is in rakudo's operator
/// table by then, so the newline before it is ordinary whitespace and
/// `$a \n op $b` is one expression (Arithmetic::PaperAndPencil wraps a long
/// `☈+` expression exactly that way).
pub fn is_declared_custom_infix_word(input: &str) -> bool {
    let Some((name, _)) = parse_custom_infix_word(input) else {
        return false;
    };
    crate::parser::stmt::simple::lookup_custom_infix_precedence(&name).is_some()
        || crate::parser::stmt::simple::is_user_defined_infix(&name)
}

/// Core infix words whose dedicated parser level also dispatches to a declared
/// candidate, so a declaration of one (an overload) does not need the
/// custom-word path to be parsed. Other core words are not here: the comparison
/// words (`eq`, `lt`, `eqv`, `after`, ...) are reached only through that path,
/// and `unicmp` and `coll` run their core body without trying the declared
/// candidate (`t/routines/dispatch/core-infix-user-candidate-fallbacks.t`).
const CORE_PARSED_INFIX_WORDS: &[&str] = &[
    "cmp",
    "leg",
    "min",
    "max",
    "x",
    // The core symbol operators looser than the additive level: taken at the
    // trait-less additive level they would bind tighter than the core
    // operator does (`"b" x 3 ~ "a"` read as `"b" x (3 ~ "a")` once a module
    // declared a `multi infix:<~>`, Red).
    "~",
    "==",
    "!=",
    "<",
    ">",
    "<=",
    ">=",
    "&&",
    "||",
    "^^",
    "//",
    "...",
    "...^",
    "^...",
    "^...^",
    "\u{2026}",
    "\u{2026}^",
    "^\u{2026}",
    "^\u{2026}^",
    // The operators the compiler runs itself, whatever routine is declared.
    "and",
    "or",
    "xor",
];

/// The precedence a declared `multi infix:<word>` of a core word keeps when it
/// names no `is tighter`/`is looser`/`is equiv` trait: the declaration adds a
/// candidate to the core operator, so it stays at the core operator's level
/// (`2 + 1 eq 4 - 1` is `(2 + 1) eq (4 - 1)` with an `eq` candidate declared).
// Cost: O(1) over a fixed word list.
fn core_infix_word_level(name: &str) -> Option<i32> {
    match name {
        "div" | "mod" | "gcd" | "lcm" | "\u{d7}" | "\u{f7}" => {
            Some(crate::parser::stmt::simple::PREC_MULTIPLICATIVE)
        }
        "eq" | "ne" | "lt" | "gt" | "le" | "ge" | "eqv" | "after" | "before" | "unicmp"
        | "coll" | "(elem)" | "(cont)" | "(<)" | "(<=)" | "(>)" | "(>=)" | ".." | "..^" | "^.."
        | "^..^" | "but" | "does" | "(|)" | "(&)" | "(-)" | "(^)" | "(+)" | "(.)" | "o" | "∘"
        | "xx" | "X" | "Z" | "minmax" | "andthen" | "notandthen" | "orelse" => {
            crate::parser::stmt::simple::builtin_infix_level(name)
        }
        _ => None,
    }
}

/// Whether `r` opens with one of the core operators `ops` that a declaration
/// in scope redefines (`sub infix:<..>`, `my &infix:<X>`). The core parser of
/// such an operator leaves it to [`try_custom_infix_word`], which takes it at
/// the core operator's level.
// Cost: O(s) when `r` starts with one of `ops`, s = enclosing parser scopes;
// O(1) otherwise.
pub fn redeclared_core_infix(r: &str, ops: &[&str]) -> bool {
    ops.iter().any(|op| r.starts_with(op))
        && parse_custom_infix_word(r).is_some_and(|(name, _)| {
            ops.contains(&name.as_str())
                && crate::parser::stmt::simple::is_user_defined_infix(&name)
        })
}

/// The spelling of the core operator read at `r[..len]`, when another spelling
/// of it is declared and this one is not: `∈` and `(elem)` are routines of
/// their own, so a declaration of one leaves the other alone.
// Cost: O(1) unless some infix is declared; then O(k + s), k = operators with
// two spellings, s = enclosing parser scopes.
pub fn undeclared_spelling(r: &str, len: usize) -> Option<&str> {
    use crate::parser::stmt::simple::is_user_defined_infix;
    if !crate::parser::expr::any_user_infix() {
        return None;
    }
    let text = &r[..len];
    let (glyph, ascii) = crate::op_names::UNICODE_INFIX_ALIASES
        .iter()
        .chain(SET_SPELLINGS)
        .find(|(glyph, ascii)| text == *glyph || text == *ascii)?;
    let other = if text == *glyph { ascii } else { glyph };
    (is_user_defined_infix(other) && !is_user_defined_infix(text)).then_some(text)
}

/// The `∈` or `∋` of `len` bytes at the start of `r`, when the program declares
/// an infix of that spelling. Both compile to the opcode of the ASCII spelling,
/// which asks for a lexical declaration of that one only.
// Cost: O(1) unless some infix is declared; then O(s), s = enclosing parser
// scopes.
pub fn declared_membership_glyph(r: &str, len: usize) -> Option<&str> {
    let text = &r[..len];
    (matches!(text, "∈" | "∋")
        && crate::parser::expr::any_user_infix()
        && crate::parser::stmt::simple::is_user_defined_infix(text))
    .then_some(text)
}

/// The set relations with a Unicode and an ASCII spelling.
const SET_SPELLINGS: &[(&str, &str)] = &[
    ("∈", "(elem)"),
    ("∋", "(cont)"),
    ("⊆", "(<=)"),
    ("⊇", "(>=)"),
    ("⊂", "(<)"),
    ("⊃", "(>)"),
];

/// Refuse the declared infix `name`, whose `is equiv` names a routine that is
/// no operator: rakudo knows no level for it, nor for a metaoperator over it.
/// `after` is the source behind the operator as it is written.
// Cost: O(s), s = enclosing parser scopes.
pub fn refuse_missing_level(name: &str, after: &str) -> Result<(), PError> {
    use crate::parser::stmt::simple::{PREC_MISSING, lookup_custom_infix_precedence};
    if lookup_custom_infix_precedence(name) != Some(PREC_MISSING) {
        return Ok(());
    }
    Err(PError::comp_adhoc_at(
        "Missing infixish operator precedence".to_string(),
        after,
    ))
}

/// Parse one application of a user-declared `infix:<word>` operator, or of
/// the negate metaoperator over one (`1 !same-as 2`), folding it into `left`;
/// see [`try_custom_infix_word_plain`].
// Cost: O(n), n = length of the operand.
pub fn try_custom_infix_word<'a>(
    r: &'a str,
    left: &mut Expr,
    min_level: i32,
    max_level: i32,
    operand: &dyn Fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<&'a str>, PError> {
    // `1 !same-as 2`: the negate metaoperator over a declared infix (#22962).
    if let Some(negated) = r.strip_prefix('!')
        && !negated.starts_with(['!', '='])
        // `infix:<!≃>` is an operator of its own.
        && !parse_custom_infix_word(r)
            .is_some_and(|(name, _)| crate::parser::stmt::simple::is_user_defined_infix(&name))
        && parse_custom_infix_word(negated)
            .is_some_and(|(name, _)| crate::parser::stmt::simple::is_user_defined_infix(&name))
    {
        super::errors::refuse_negated_declared(r)?;
        let Some(rest) = try_custom_infix_word_plain(negated, left, min_level, max_level, operand)?
        else {
            return Ok(None);
        };
        *left = Expr::Unary {
            op: crate::token_kind::TokenKind::Bang,
            expr: Box::new(std::mem::replace(
                left,
                Expr::Literal(crate::ast::Literal::NIL),
            )),
            word: false,
        };
        return Ok(Some(rest));
    }
    // `1 Sfoo 2`: the sequential metaoperator over a declared infix is the
    // infix itself (mutsu never runs an infix in parallel).
    let user_infix = |s: &str| {
        parse_custom_infix_word(s)
            .filter(|(name, _)| crate::parser::stmt::simple::is_user_defined_infix(name))
    };
    if let Some(sequential) = r.strip_prefix('S')
        && user_infix(r).is_none()
        && user_infix(sequential).is_some()
    {
        return try_custom_infix_word_plain(sequential, left, min_level, max_level, operand);
    }
    try_custom_infix_word_plain(r, left, min_level, max_level, operand)
}

/// The associativity of the declared infix `name`: its trait's, or that of the
/// core operator it redefines.
// Cost: O(s), s = enclosing parser scopes.
pub(super) fn declared_assoc(name: &str) -> String {
    crate::parser::stmt::simple::lookup_user_infix_assoc(name).unwrap_or_else(|| {
        match name {
            "andthen" | "orelse" | "notandthen" | "&" | "|" | "^" | "X" | "Z" | "(|)" | "(&)"
            | "(-)" | "(^)" | "(+)" | "(.)" => "list",
            _ => "left",
        }
        .to_string()
    })
}

/// Parse one application of a user-declared `infix:<word>` operator, folding it
/// into `left`. Returns `Ok(None)` when `r` does not open with a custom infix
/// word whose precedence level falls in `(min_level, max_level]` — with `None`
/// (no precedence trait) counted as [`PREC_ADDITIVE`](crate::parser::stmt::simple::PREC_ADDITIVE), rakudo's default for a
/// trait-less operator.
///
/// The whole custom-infix application — its operand, its `is assoc` folding and
/// its trailing colonpair adverbs — is implemented once here so it behaves
/// identically wherever it is invoked. It is called from two precedence layers:
/// the additive layer (`additive_expr`, for the default level) and the
/// list-infix layer (for operators explicitly pushed down to or below
/// [`PREC_SEQUENCE`](crate::parser::stmt::simple::PREC_SEQUENCE) with `is looser`).
///
/// `operand` parses the right-hand operand at the calling layer's tighter level.
// Cost: O(n), n = length of the operand.
fn try_custom_infix_word_plain<'a>(
    r: &'a str,
    left: &mut Expr,
    min_level: i32,
    max_level: i32,
    operand: &dyn Fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<&'a str>, PError> {
    use crate::parser::stmt::simple::{PREC_ADDITIVE, PREC_SEQUENCE};
    let Some((name, len)) = parse_custom_infix_word(r).filter(|(name, _)| name != "=~") else {
        // `=~` is refused even where it is declared.
        return Ok(None);
    };
    // `parse_custom_infix_word` also matches CORE-declared infix words that
    // have no dedicated parser (`minmax`, ...). Those are taken only at the
    // loosest, last-resort list-infix level — claiming them at additive
    // precedence would swallow ordinary barewords that follow a term (`42 but
    // Str` would become `infix:<but>`). Only an operator the parser has SEEN
    // declared gets rakudo's real default precedence for a trait-less infix,
    // additive.
    // A declaration of a word the core grammar owns as an infix (`multi
    // infix:<cmp>`, `multi infix:<min>`) adds a candidate to the core operator
    // and keeps its precedence. Taking it here as a "new" word operator would
    // give it the trait-less additive level and read `$a + 1 cmp $b + 1` as
    // `$a + (1 cmp $b) + 1`. The core parser at the operator's own level takes
    // it and dispatches to the declared candidates.
    if crate::parser::stmt::simple::lookup_custom_infix_precedence(&name).is_none()
        && CORE_PARSED_INFIX_WORDS.contains(&name.as_str())
    {
        return Ok(None);
    }
    let level = crate::parser::stmt::simple::lookup_custom_infix_precedence(&name).unwrap_or({
        if crate::parser::stmt::simple::is_user_defined_infix(&name) {
            core_infix_word_level(&name).unwrap_or(PREC_ADDITIVE)
        } else {
            PREC_SEQUENCE
        }
    });
    refuse_missing_level(&name, &r[len..])?;
    if level <= min_level || level > max_level {
        return Ok(None);
    }
    let mut rest = &r[len..];
    let (r2, _) = ws(rest)?;
    let (r2, right) = operand(r2).map_err(|err| {
        enrich_expected_error(err, "expected expression after infix operator", rest.len())
    })?;
    // The junction operators and the cross / zip operators are
    // list-associative: an overloaded `infix:<&>` or `infix:<X>` with no
    // `is assoc` trait is one call over every operand (`1 & 2 & 3 :adv`,
    // `$a X $b X $c`), as with the core operator.
    let assoc = declared_assoc(&name);
    // A declared comparison word the core grammar chains (`eq ne lt gt le ge
    // eqv before after`) chains pairwise too, as the word does without a
    // declaration (#15659): `"a" eq "a" ne "b"` is `("a" eq "a") && ("a" ne
    // "b")`, each pair dispatching through the declared candidates and the
    // core body. An explicit `is assoc` keeps its own folding below.
    if crate::parser::stmt::simple::lookup_user_infix_assoc(&name).is_none()
        && let Some(chained) = chain_declared_comparison(&name, left, &right, r2, operand)?
    {
        *left = chained.0;
        return Ok(Some(chained.1));
    }
    // `1 xy 2 => 3`: an operand, not a named argument.
    let positional = |operand: Expr| match operand {
        pair @ Expr::Binary {
            op: crate::token_kind::TokenKind::FatArrow,
            ..
        } => Expr::PositionalPair(Box::new(pair)),
        other => other,
    };
    let mut args = vec![positional(left.clone()), positional(right)];
    rest = r2;
    // Only genuine associativity values collect the full operand run here:
    // `list` (pass all to the routine), `right` (right-fold), `non` (reject
    // >2), and `chain` (expanded pairwise downstream). The precedence-trait
    // placeholders `equiv`/`tighter`/`looser` are NOT associativity and must
    // fold left-associatively via the caller's loop like `left`: a user operator
    // never chains merely because `is equiv(&infix:<==>)` copied a built-in
    // chain op's precedence — rakudo keeps it non-chaining, so `6 op 4 op 2`
    // is `(6 op 4) op 2`, not one n-ary `op(6,4,2)` call.
    if matches!(assoc.as_str(), "list" | "right" | "non" | "chain") {
        loop {
            let (r_ws, _) = ws(rest)?;
            let ws_between = &rest[..rest.len() - r_ws.len()];
            if ws_between.contains('\n') {
                break;
            }
            let Some((next_name, next_len)) = parse_custom_infix_word(r_ws) else {
                break;
            };
            if next_name != name {
                break;
            }
            let r_after_op = &r_ws[next_len..];
            let (r_after_op, _) = ws(r_after_op)?;
            let (r_after_arg, arg) = operand(r_after_op).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after infix operator",
                    r_after_op.len(),
                )
            })?;
            args.push(arg);
            rest = r_after_arg;
        }
    }
    let (rest, adverbs) = infix_adverbs(rest)?;
    args.extend(adverbs);
    *left = match assoc.as_str() {
        "right" => {
            let mut iter = args.into_iter().rev();
            let mut acc = iter
                .next()
                .unwrap_or(Expr::Literal(crate::ast::Literal::NIL));
            for lhs in iter {
                acc = Expr::InfixFunc {
                    name: name.clone(),
                    left: Box::new(lhs),
                    right: vec![acc],
                    modifier: None,
                };
            }
            acc
        }
        "non" if args.len() > 2 => return Err(non_associative_pair_error(&name, &name)),
        _ => Expr::InfixFunc {
            name,
            left: Box::new(args[0].clone()),
            right: args[1..].to_vec(),
            modifier: None,
        },
    };
    Ok(Some(rest))
}

/// The colonpair adverbs at `rest`, behind the application of a declared infix
/// (`3 zin 4 :x(5)`).
// Cost: O(n), n = length of the adverbs.
pub fn infix_adverbs(mut rest: &str) -> PResult<'_, Vec<Expr>> {
    let mut adverbs = Vec::new();
    loop {
        let (r, _) = ws(rest)?;
        if !r.starts_with(':') || r.starts_with("::") {
            break;
        }
        let Ok((after, adverb)) = crate::parser::primary::colonpair_expr(r) else {
            break;
        };
        adverbs.push(adverb);
        rest = after;
    }
    Ok((rest, adverbs))
}

/// `operand`, with the declared infixes between the levels `looser` and
/// `tighter` (neither included) that follow it: no built-in operator is there,
/// so that no other layer reads them. `1 xy 2 && 3` is `1 xy (2 && 3)` when
/// `xy` is `is looser(&infix:<&&>)`.
// Cost: O(n), n = length of the expression.
pub fn with_declared_between<'a>(
    input: &'a str,
    looser: i32,
    tighter: i32,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> PResult<'a, Expr> {
    let (rest, left) = operand(input)?;
    declared_between_after(input, rest, left, (looser, tighter), Commas::Taken, operand)
}

/// The declared infixes between `=>` or `=` and the comma that follow `left`,
/// an item-level expression parsed from `input` up to `rest`: `1 xy 2 ?? 3 !! 4`
/// is `1 xy (2 ?? 3 !! 4)` when `xy` is `is looser(&infix:<=>)`. `operand`
/// parses an item with its assignment.
// Cost: O(n), n = length of the infixes and their operands.
pub fn item_infixes_after<'a>(
    input: &'a str,
    rest: &'a str,
    left: Expr,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> PResult<'a, Expr> {
    use crate::parser::stmt::simple::{PREC_COMMA, PREC_CONDITIONAL};
    declared_between_after(
        input,
        rest,
        left,
        (PREC_COMMA, PREC_CONDITIONAL),
        Commas::Taken,
        operand,
    )
}

/// The declared infixes that belong to the value `left` of a pair, which was
/// parsed from `input` up to `rest`. With a key that is an identifier the pair
/// is a term: its value has the infixes of the level of the `=` too, and ends
/// at a comma. Any other `=>` is an infix.
// Cost: O(n), n = length of the infixes and their operands.
pub(in crate::parser) fn pair_value_infixes_after<'a>(
    input: &'a str,
    rest: &'a str,
    left: Expr,
    quoted_key: bool,
) -> PResult<'a, Expr> {
    use crate::parser::stmt::simple::{PREC_CONDITIONAL, PREC_ITEM_ASSIGNMENT};
    let (looser, commas) = if quoted_key {
        (PREC_ITEM_ASSIGNMENT - 1, Commas::Left)
    } else {
        (PREC_ITEM_ASSIGNMENT, Commas::Taken)
    };
    declared_between_after(
        input,
        rest,
        left,
        (looser, PREC_CONDITIONAL),
        commas,
        &|s| super::list_infix_top::item_expr(s, ExprMode::Full),
    )
}

/// Whether an infix that [`takes_comma_list`] may take one.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Commas {
    Taken,
    Left,
}

/// Whether the declared infix `name` takes a comma list on its right, as the
/// `=` it was declared relative to does: rakudo's `sub` precedence.
// Cost: O(s + k), s = enclosing parser scopes, k = entries of its `prec` hash.
fn takes_comma_list(name: &str) -> bool {
    crate::parser::stmt::simple::lookup_op_prec(&["infix:<", name, ">"].concat())
        .is_some_and(|prec| prec.entries().any(|entry| entry == ("sub", "e=")))
}

/// [`with_declared_between`] after the first operand `left`, which was parsed
/// from `input` up to `rest`.
// Cost: O(n), n = length of the infixes and their operands.
fn declared_between_after<'a>(
    input: &'a str,
    mut rest: &'a str,
    mut left: Expr,
    (looser, tighter): (i32, i32),
    commas: Commas,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> PResult<'a, Expr> {
    use crate::parser::stmt::simple::PREC_ITEM_ASSIGNMENT;
    if !crate::parser::expr::any_user_infix() {
        return Ok((rest, left));
    }
    // The level of the application that `left` is, when this loop built it.
    let mut applied = None;
    loop {
        let (r, _) = ws(rest)?;
        if crate::parser::expr::no_tight_infix_at(r)
            || crate::parser::expr::precedence_meta_ops::block_newline_terminates(
                input, rest, r, &left,
            )
        {
            break;
        }
        let tighter_operand: &dyn for<'b> Fn(&'b str, i32) -> PResult<'b, Expr> = &|s, level| {
            let (rest, right) = operand(s)?;
            declared_between_after(s, rest, right, (level, tighter), commas, operand)
        };
        if let Some((after, level)) = crate::parser::expr::precedence_meta_ops::reversed_between(
            r,
            &mut left,
            applied,
            (looser, tighter),
            tighter_operand,
        )? {
            rest = after;
            applied = Some(level);
            continue;
        }
        // The operand of an infix has the tighter ones of its own space in it.
        let Some((name, level)) = declared_level_at(r).filter(|(_, level)| {
            *level < tighter
                && (looser < *level
                    || looser == PREC_ITEM_ASSIGNMENT && looser == *level && right_assoc_at(r))
        }) else {
            break;
        };
        let like_assignment = takes_comma_list(&name);
        // The right side of such an infix is an expression of its own, which
        // holds the further ones of the level: `1 xy 2 xy 3` is `1 xy (2 xy 3)`.
        let looser = if like_assignment { level - 1 } else { level };
        match try_custom_infix_word(r, &mut left, level - 1, level, &|s| {
            if like_assignment && commas == Commas::Taken {
                return crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(s);
            }
            tighter_operand(s, looser)
        })? {
            Some(after) => {
                rest = after;
                applied = Some(level);
            }
            None => break,
        }
    }
    Ok((rest, left))
}

/// Whether the infix at the start of `r` is declared `is assoc<right>`: one of
/// the level of the `=` is part of its right side (`$x = 1 xy 2`).
// Cost: O(s), s = enclosing parser scopes.
fn right_assoc_at(r: &str) -> bool {
    parse_custom_infix_word(r).is_some_and(|(name, _)| declared_assoc(&name) == "right")
}

/// The name and the level of the declared infix at the start of `r`, also behind the `!` or
/// the `S` that [`try_custom_infix_word`] takes.
// Cost: O(s), s = enclosing parser scopes.
fn declared_level_at(r: &str) -> Option<(String, i32)> {
    let level = |r: &str| {
        let (name, _) = parse_custom_infix_word(r)?;
        let level = crate::parser::stmt::simple::lookup_custom_infix_precedence(&name)?;
        Some((name, level))
    };
    level(r).or_else(|| level(r.strip_prefix(['!', 'S'])?))
}

/// Parse a comma-separated list of structural_expr, returning (rest, items).
pub fn parse_comma_list_of_range_raw<'a>(input: &'a str) -> PResult<'a, Vec<Expr>> {
    let (r, first) = structural_expr(input)
        .map_err(|err| enrich_expected_error(err, "expected expression", input.len()))?;
    super::term_adverb::refuse_behind_term(input, r, &first)?;
    let mut items = vec![first];
    let mut r = r;
    loop {
        let (r2, _) = ws(r)?;
        if !r2.starts_with(',') || r2.starts_with(",,") {
            break;
        }
        let r2 = &r2[1..];
        let (r2, _) = ws(r2)?;
        if r2.starts_with(';') || r2.is_empty() || r2.starts_with(['}', ')', ']']) {
            break;
        }
        if let Ok((r3, next)) = structural_expr(r2) {
            super::term_adverb::refuse_behind_term(r2, r3, &next)?;
            items.push(next);
            r = r3;
        } else {
            break;
        }
    }
    Ok((r, items))
}

/// Parse a comma-separated list of structural_expr, returning `(rest, Vec<Expr>)`.
/// The precedence level at which a list-infix operator (Z/X/meta/`...`) parses
/// its operands.
///
/// - `Range`: the historical tight level (`structural_expr`). Used for list-infix in
///   call-argument / feed contexts, where the loosest binding is handled by the
///   post-parse comma lift instead.
/// - `Item(mode)`: the correct "item" level (`item_expr` at `mode`), i.e.
///   everything tighter than the comma operator — comparison, `&&`, `||`, `min`,
///   item assignment, `so`/`not`, junctions. Used for the top-level list-infix
///   layer so that `1 == 1 Z 2 == 2` parses as `(1 == 1) Z (2 == 2)`.
#[derive(Clone, Copy)]
pub enum ListInfixOperand {
    Range,
    Item(crate::parser::expr::operators::ExprMode),
}

impl ListInfixOperand {
    /// Parse a single list-infix operand at this level.
    pub fn parse_single<'a>(self, input: &'a str) -> PResult<'a, Expr> {
        match self {
            ListInfixOperand::Range => structural_expr(input),
            ListInfixOperand::Item(mode) => super::assign::list_infix_operand(input, mode),
        }
    }

    /// Parse a comma-separated list of operands at this level. The comma-absorbing
    /// behaviour (which the paren/arg comma-lift later re-associates) is preserved
    /// for both levels.
    pub fn parse_comma_list<'a>(self, input: &'a str) -> PResult<'a, Vec<Expr>> {
        match self {
            ListInfixOperand::Range => parse_comma_list_of_range_raw(input),
            ListInfixOperand::Item(mode) => parse_comma_list_of_item_raw(input, mode),
        }
    }
}

/// Like [`parse_comma_list_of_range_raw`], but each element is parsed at the
/// "item" level (`item_expr`) so a list-infix operand may contain comparison /
/// logic operators (`2 == 2`, `3 && 4`).
pub fn parse_comma_list_of_item_raw<'a>(
    input: &'a str,
    mode: crate::parser::expr::operators::ExprMode,
) -> PResult<'a, Vec<Expr>> {
    let (r, first) = super::assign::list_infix_operand(input, mode)
        .map_err(|err| enrich_expected_error(err, "expected expression", input.len()))?;
    let mut items = vec![first];
    let mut r = r;
    loop {
        let (r2, _) = ws(r)?;
        if !r2.starts_with(',') || r2.starts_with(",,") {
            break;
        }
        let r2 = &r2[1..];
        let (r2, _) = ws(r2)?;
        if r2.starts_with(';') || r2.is_empty() || r2.starts_with(['}', ')', ']']) {
            break;
        }
        if let Ok((r3, next)) = super::assign::list_infix_operand(r2, mode) {
            items.push(next);
            r = r3;
        } else {
            break;
        }
    }
    Ok((r, items))
}

/// Continue a declared comparison word into a pairwise chain: `left NAME right`
/// followed by further chaining comparison words at the same level. `None`
/// when `name` is not a chaining comparison or nothing chains after it, so the
/// caller keeps the plain `InfixFunc`.
// Cost: O(k) in the chain length k.
fn chain_declared_comparison<'a>(
    name: &str,
    left: &Expr,
    right: &Expr,
    after_right: &'a str,
    operand: &dyn Fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<(Expr, &'a str)>, PError> {
    use crate::token_kind::TokenKind;
    let chain_kind = |word: &str| TokenKind::Ident(word.to_string());
    if !crate::chain_compare::is_chain_op(&chain_kind(name)) {
        return Ok(None);
    }
    let mut operands = vec![left.clone(), right.clone()];
    let mut ops = vec![(chain_kind(name), false)];
    let mut rest = after_right;
    loop {
        let (r_ws, _) = ws(rest)?;
        if rest[..rest.len() - r_ws.len()].contains('\n') {
            break;
        }
        let Some((next_name, next_len)) = parse_custom_infix_word(r_ws) else {
            break;
        };
        if !crate::chain_compare::is_chain_op(&chain_kind(&next_name)) {
            break;
        }
        let (r_after_op, _) = ws(&r_ws[next_len..])?;
        let (r_after_arg, arg) = operand(r_after_op).map_err(|err| {
            enrich_expected_error(
                err,
                "expected expression after infix operator",
                r_after_op.len(),
            )
        })?;
        ops.push((chain_kind(&next_name), false));
        operands.push(arg);
        rest = r_after_arg;
    }
    if ops.len() < 2 {
        return Ok(None);
    }
    Ok(Some((Expr::ChainedCompare { operands, ops }, rest)))
}
