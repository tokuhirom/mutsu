use crate::ast::Literal;
use crate::ast::{Expr, Stmt, spelled::Spelling};
use crate::parser::expr::expression;
use crate::parser::fat_arrow::FatArrow;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char, parse_tag};
use crate::parser::primary::container::refuse_adverb_of_term;
use crate::parser::primary::current_line_number;
use crate::parser::primary::misc::parse_prefix_block;
use crate::parser::primary::number::is_superscript_digit;
use crate::symbol::Symbol;

/// Whether an identifier ending at `rest` is the key of a fat-arrow pair:
/// Raku's `<?before \h* '=>'>` lookahead, which makes `ident => v` a Pair
/// with the literal key `ident` even when `ident` names a declared term
/// (`sub term:<data-home>` / `my \x` / `pi`). Horizontal whitespace only: a
/// newline before the `=>` leaves the term a term.
pub(super) fn is_fat_arrow_key(rest: &str) -> bool {
    rest.trim_start_matches([' ', '\t']).starts_with_fat_arrow()
}

/// Whether `name` is an ordinary identifier (the fat-arrow autoquote only
/// applies to those, not to a symbolic term such as `term:<∅>`).
pub(super) fn is_identifier_name(name: &str) -> bool {
    !name.is_empty()
        && name
            .bytes()
            .all(|b| crate::parser::helpers::is_ident_char(Some(b)) || b == b'-' || b == b'\'')
}

/// Parse `::Foo` class literal (type object reference) or `::($expr)` indirect type lookup.
pub fn class_literal(input: &str) -> PResult<'_, Expr> {
    if !input.starts_with("::") {
        return Err(PError::expected("class literal"));
    }
    let rest = &input[2..];
    if rest.is_empty()
        || rest.starts_with('.')
        || rest.starts_with(';')
        || rest.starts_with(')')
        || rest.starts_with(',')
        || rest.starts_with(' ')
        || rest.starts_with('\n')
        || rest.starts_with('\r')
        || rest.starts_with('\t')
        || rest.starts_with('}')
    {
        return Ok((rest, Expr::PseudoStash("::".to_string())));
    }
    if let Some(after_bracket) = rest.strip_prefix('<')
        && let Some(end) = super::identifier_call::find_angle_subscript_end(after_bracket)
    {
        let symbol = &after_bracket[..end];
        if !symbol.is_empty() {
            return Ok((
                &after_bracket[end + 1..],
                Expr::Index {
                    target: Box::new(Expr::PseudoStash("::".to_string())),
                    index: Box::new(super::identifier_call::stash_angle_index(symbol)),
                    is_positional: false,
                    spelling: Default::default(),
                },
            ));
        }
    }
    // `::{KEY}` is the root stash with an ordinary subscript.
    if rest.starts_with('{') {
        return Ok((rest, Expr::PseudoStash("::".to_string())));
    }
    // Handle ::?PACKAGE and ::?MODULE — compile-time pseudo-packages
    if let Some(after) = rest.strip_prefix("?PACKAGE")
        && after
            .chars()
            .next()
            .is_none_or(|c| !c.is_alphanumeric() && c != '_' && c != '-')
    {
        refuse_adverb_of_term("::?PACKAGE", after)?;
        return Ok((after, pseudo_package("?PACKAGE")));
    }
    if let Some(after) = rest.strip_prefix("?MODULE")
        && after
            .chars()
            .next()
            .is_none_or(|c| !c.is_alphanumeric() && c != '_' && c != '-')
    {
        refuse_adverb_of_term("::?MODULE", after)?;
        return Ok((after, pseudo_package("?MODULE")));
    }
    // Handle ::?CLASS — compile-time class pseudo-package
    if let Some(after) = rest.strip_prefix("?CLASS")
        && after
            .chars()
            .next()
            .is_none_or(|c| !c.is_alphanumeric() && c != '_' && c != '-')
    {
        refuse_adverb_of_term("::?CLASS", after)?;
        return Ok((after, pseudo_package("?CLASS")));
    }
    // Handle ::?ROLE — compile-time role pseudo-package
    if let Some(after) = rest.strip_prefix("?ROLE")
        && after
            .chars()
            .next()
            .is_none_or(|c| !c.is_alphanumeric() && c != '_' && c != '-')
    {
        refuse_adverb_of_term("::?ROLE", after)?;
        return Ok((after, pseudo_package("?ROLE")));
    }
    // No other `::?NAME` exists.
    if let Some(name) = rest.strip_prefix('?')
        && let Ok((after, name)) = crate::parser::stmt::ident_pub(name)
        && !after.starts_with("::")
        && !matches!(name.as_str(), "PACKAGE" | "MODULE" | "CLASS" | "ROLE")
    {
        let symbol = format!("::?{name}");
        return Err(crate::parser::stmt::decl::refusal(
            "X::NoSuchSymbol",
            &format!("No such symbol '{symbol}'"),
            &[("symbol", &symbol)],
            input,
        ));
    }
    // Handle ::($expr) — indirect name lookup, optionally followed by static
    // segments (`::($n)::Bar`) and/or a trailing `::` (`::($n)::`, also before
    // a subscript: `::($n)::<$v>` subscripts the package, as in Rakudo). A
    // following dynamic segment `::(...)` is left to the postfix stash road.
    if let Some(after_paren) = rest.strip_prefix('(') {
        let (r, _) = ws(after_paren)?;
        let (r, inner) = expression(r)?;
        let (r, _) = ws(r)?;
        let (mut r, _) = parse_char(r, ')')?;
        // `::($a)::($b)`: one symbolic name of dynamic parts (rakudo's
        // `Term::Name(EmptyEdge, Expression($a), Expression($b))`).
        if r.starts_with("::(") {
            return indirect_parts(r, inner);
        }
        let mut tail = String::new();
        let mut trailing = false;
        while let Some(after) = r.strip_prefix("::") {
            if let Ok((after_seg, seg)) = crate::parser::stmt::ident_pub(after) {
                tail.push_str("::");
                tail.push_str(&seg);
                r = after_seg;
                continue;
            }
            if !after.starts_with('(') {
                trailing = true;
                r = after;
            }
            break;
        }
        if tail.is_empty() && !trailing {
            return Ok((r, Expr::IndirectTypeLookup(Box::new(inner))));
        }
        return Ok((
            r,
            Expr::IndirectTypeLookupTail {
                head: Box::new(inner),
                tail: tail.into_boxed_str(),
                trailing,
            },
        ));
    }
    let (rest, name) = crate::parser::stmt::ident_pub(rest)?;
    // Handle qualified names: ::Foo::Bar, with optional dynamic segments ::($expr)
    let mut full_name = name;
    let mut r = rest;
    let mut dynamic_expr: Option<Expr> = None;
    while r.starts_with("::") {
        let r2 = &r[2..];
        if let Some(after_paren) = r2.strip_prefix('(') {
            // Dynamic segment: ::($expr)
            let (r3, _) = ws(after_paren)?;
            let (r3, seg_expr) = expression(r3)?;
            let (r3, _) = ws(r3)?;
            let (r3, _) = parse_char(r3, ')')?;
            let base = if let Some(prev) = dynamic_expr.take() {
                Expr::Binary {
                    left: Box::new(prev),
                    op: crate::token_kind::TokenKind::Tilde,
                    right: Box::new(Expr::Literal(crate::ast::Literal::str("::".to_string()))),
                    form: Default::default(),
                }
            } else {
                Expr::Literal(crate::ast::Literal::str(format!("{}::", full_name)))
            };
            dynamic_expr = Some(Expr::Binary {
                left: Box::new(base),
                op: crate::token_kind::TokenKind::Tilde,
                right: Box::new(seg_expr),
                form: Default::default(),
            });
            r = r3;
        } else if let Ok((r2, part)) = crate::parser::stmt::ident_pub(r2) {
            if let Some(ref mut dyn_expr) = dynamic_expr {
                // Append static segment to the dynamic expression
                let old = std::mem::replace(dyn_expr, Expr::Literal(crate::ast::Literal::NIL));
                *dyn_expr = Expr::Binary {
                    left: Box::new(old),
                    op: crate::token_kind::TokenKind::Tilde,
                    right: Box::new(Expr::Literal(crate::ast::Literal::str(format!(
                        "::{}",
                        part
                    )))),
                    form: Default::default(),
                };
            } else {
                full_name = format!("{}::{}", full_name, part);
            }
            r = r2;
        } else {
            break;
        }
    }
    if let Some(dyn_expr) = dynamic_expr {
        return Ok((r, Expr::IndirectTypeLookup(Box::new(dyn_expr))));
    }
    // A trailing `::` on a qualified name denotes the package Stash
    // (`::EXPORT::DEFAULT::`). The loop above stops at a `::` not followed by a
    // name segment or `::(...)`, leaving a stray `::` that breaks the enclosing
    // expression (e.g. `(|::EXPORT::DEFAULT::, ...)` inside parens). Consume it so
    // the name parses as a single term.
    if let Some(after) = r.strip_prefix("::") {
        r = after;
        // `::CALLERS::<$*x>` is the same pseudo-stash term as `CALLERS::<$*x>`,
        // so a pseudo-package stash keeps its `PseudoStash` form (the compiler
        // routes the keyed read on it to the caller-frame walk). Any other
        // `::Foo::` is the stash of `Foo` just like `Foo::` (`(::Int::).^name`
        // is `Stash`).
        return Ok((r, Expr::PseudoStash(format!("{full_name}::"))));
    }
    // Type smileys: ::Foo:U, ::Foo:D, ::Foo:_
    if (r.starts_with(":D") || r.starts_with(":U") || r.starts_with(":_"))
        && !r[2..].starts_with('<')
    {
        let smiley = &r[..2];
        full_name = format!("{}{}", full_name, smiley);
        r = &r[2..];
    }
    // A simple lowercase `::name` is a runtime symbol lookup, not a type
    // literal: `::a` must die with X::NoSuchSymbol (symbol => "a") when
    // nothing named `a` exists — exactly like `::('a')`
    // (integration/weird-errors.t 20). Uppercase names keep the BareWord
    // path (static type-literal semantics, forward references).
    if !full_name.contains("::")
        && full_name
            .chars()
            .next()
            .is_some_and(|c| c.is_lowercase() || c == '_')
    {
        return Ok((
            r,
            Expr::IndirectTypeLookup(Box::new(Expr::Literal(crate::ast::Literal::str(full_name)))),
        ));
    }
    // `::Array`, `::Int:D`: RakuAST keeps the leading `::` as the name's
    // empty edge.
    Ok((
        r,
        Expr::spelled(Expr::BareWord(full_name), || {
            crate::ast::spelled::Spelling::LeadingColons
        }),
    ))
}

pub fn whatever(input: &str) -> PResult<'_, Expr> {
    let (input, _) = parse_char(input, '*')?;
    // ** is HyperWhatever (but not **N which is power op)
    if let Some(after) = input.strip_prefix('*') {
        // Make sure it's not *** or **N (power op with operand)
        if after.starts_with('*') {
            return Err(PError::expected("whatever"));
        }
        // ASCII operands make this the infix power operator. Superscript powers,
        // however, are postfix operators and therefore follow a HyperWhatever
        // term just as they can follow a single Whatever term (`**²`, `**⁻¹`).
        let starts_superscript_power = after.chars().next().is_some_and(is_superscript_digit)
            || after
                .chars()
                .next()
                .is_some_and(|c| matches!(c, '\u{207A}' | '\u{207B}' | '\u{00AF}'))
                && after.chars().nth(1).is_some_and(is_superscript_digit);
        // **<digit> or **$ would be power op, but **) or **, a postfix
        // superscript, or end is HyperWhatever.
        if !after.is_empty()
            && !after.starts_with(')')
            && !after.starts_with(']')
            && !after.starts_with(',')
            && !after.starts_with(';')
            && !after.starts_with('}')
            && !after.starts_with(' ')
            && !after.starts_with('\n')
            && !after.starts_with('\t')
            && !after.starts_with('\r')
            // `**...`: a HyperWhatever endpoint of a sequence
            && !after.starts_with("...")
            && !starts_superscript_power
        {
            return Err(PError::expected("whatever (not **)"));
        }
        return Ok((after, Expr::HyperWhatever));
    }
    Ok((input, Expr::Whatever))
}

/// Does `rest` begin with a type smiley (`:D`, `:U`, `:_`) that terminates
/// there — i.e. is the immediately-preceding identifier a definiteness-
/// constrained type name rather than a bare term followed by an adverb?
pub(in crate::parser) fn starts_with_type_smiley(rest: &str) -> bool {
    let Some(after_colon) = rest.strip_prefix(':') else {
        return false;
    };
    let mut chars = after_colon.chars();
    if !matches!(chars.next(), Some('D' | 'U' | '_')) {
        return false;
    }
    // A smiley is exactly one character: `:Do` is an adverb named `Do`, and
    // `:D-x` one named `D-x`; the arrow of `Int:D--> Bool` is no part of it.
    match chars.next() {
        Some('-') => !chars.next().is_some_and(char::is_alphabetic),
        next => !next.is_some_and(|c| c.is_alphanumeric() || c == '_'),
    }
}

/// The adverb glued to the core type name `name` that is no definiteness
/// smiley (`Zz` for `Int:Zz`), with `rest` the text after the name. An adverb
/// with a value (`Foo:auth<x>`) is part of a long name, not a smiley.
// Cost: O(n), n = length of the adverb.
pub(super) fn invalid_smiley<'a>(name: &str, rest: &'a str) -> Option<&'a str> {
    let word = rest.strip_prefix(':')?;
    if !word.starts_with(|c: char| c.is_ascii_alphabetic()) || starts_with_type_smiley(rest) {
        return None;
    }
    let end = word
        .find(|c: char| !c.is_ascii_alphanumeric() && c != '_' && c != '-')
        .unwrap_or(word.len());
    (!word[end..].starts_with(['<', '(', '[', '{', '\u{ab}', ':'])
        && crate::known_types::is_known_type_constraint(name))
    .then_some(&word[..end])
}

/// The same name gate used by identifier parsing for `Type:D` and native
/// `int:D`: other lowercase terms keep their colonpair interpretation.
pub(super) fn can_name_type_smiley(name: &str) -> bool {
    name.chars().next().is_some_and(|c| c.is_ascii_uppercase())
        || crate::native_types::is_native_type_name(name)
        || crate::parser::stmt::simple::is_user_declared_type(name)
}

/// Hand a just-parsed CORE term keyword to the run-time resolver when the
/// compunit being parsed could have imported a shadowing binding for it
/// (#9047), and leave it folded to its constant otherwise.
///
/// `True`/`False`/`Nil`/`Empty`/`Any` are CORE-scope *lexicals* in Raku, so a
/// `use` that exports a same-named symbol shadows them for the rest of the
/// importing file — `Logic::Ternary` swaps all of `True`/`Unknown`/`False` for
/// three-valued-logic objects that way. mutsu runs a module's `sub EXPORT` at
/// module-load time, i.e. after the importing file has been parsed, so a value
/// the hook computes can never reach a literal the parse already baked in.
///
/// Only a `sub EXPORT` hook can produce an import the parse cannot see: every
/// other export shape (an `is export` trait, an exported `constant`, an enum)
/// is found by the module scan and registered as a term symbol, which
/// `declared_term_symbol` — tried *before* this function — already prefers over
/// the keyword. So the taint is scoped to a compunit that imported through such
/// a hook, and nowhere else does `True` stop being a compile-time constant.
///
/// `Inf`/`NaN` are excluded deliberately, for the same reason `try_kw` already
/// refuses to let a user-declared type shadow them: they are numeric literals
/// in Raku, not bindings.
fn shadowable_term(expr: Expr, kw: &'static str) -> Expr {
    match expr {
        Expr::Literal(value) if crate::parser::stmt::simple::term_keywords_shadowable() => {
            Expr::ShadowableTermKeyword {
                name: Symbol::intern(kw),
                value,
            }
        }
        other => other,
    }
}

/// The call form `now(...)` / `time(...)` of a CORE term keyword.
///
/// The keyword is a term, not a routine, so with nothing else in scope the
/// call form is rakudo's compile-time "Undeclared routine". A sub of the same
/// name declared in an enclosing scope or imported by `use` shadows the term,
/// though (#10369): the call is then an ordinary routine call, so decline and
/// let `identifier_or_call` parse `name(...)` as one call expression.
fn term_call_form<'a>(kw: &str, input: &'a str) -> PResult<'a, Expr> {
    if crate::parser::stmt::simple::is_user_declared_sub(kw)
        || crate::parser::stmt::simple::is_imported_function(kw)
    {
        return Err(PError::expected("call to a declared routine"));
    }
    Err(PError::fatal_at(
        format!(
            "X::Undeclared::Symbols: Undeclared routine:\n    {kw} used at line {}",
            current_line_number(input)
        ),
        input,
    ))
}

/// Parse keywords that are values: True, False, Nil, Any, Inf, NaN, etc.
pub fn keyword_literal(input: &str) -> PResult<'_, Expr> {
    // Try each keyword, ensuring it's not followed by alphanumeric (word boundary)
    // Also reject if followed by `(` to prevent treating e() as a constant
    let try_kw = |kw: &'static str, val: crate::ast::Literal| -> PResult<'_, Expr> {
        // An L10N slang vocabulary spells these term keywords in its own
        // language (`term-now` → `現在`, `enum-True` → `正`), and they are
        // recognized here rather than as barewords, so the vocabulary has to be
        // consulted at this tag match too.
        let rest = match crate::parser::stmt::simple::l10n_match_keyword(kw, input) {
            Some(Some(rest)) => rest,
            Some(None) => return Err(PError::expected("term replaced by the active slang")),
            None => parse_tag(input, kw)?.0,
        };
        // The shadowing checks below look the name up in the parser's scopes;
        // only a term that is spelled here needs them.
        // A user-declared type of the same name shadows the built-in term
        // constant (e.g. `class Empty {}` makes `Empty` refer to the class,
        // not the empty Slip); let it fall through to identifier parsing.
        // `Inf`/`NaN` are numeric literals in Raku and are NOT shadowable, so
        // they keep their constant value even when a like-named type exists.
        if !matches!(kw, "Inf" | "-Inf" | "NaN")
            && crate::parser::stmt::simple::is_user_declared_type(kw)
        {
            return Err(PError::expected("user-declared type shadows keyword"));
        }
        // Likewise a user-declared enum member (`enum Index <r w x e d>`)
        // shadows the math constants `e`, `pi` and `tau`.
        if matches!(kw, "e" | "\u{1D452}" | "pi" | "π" | "tau" | "τ")
            && crate::parser::stmt::simple::is_user_declared_enum_value(kw)
        {
            return Err(PError::expected("user-declared enum value shadows keyword"));
        }
        // Check word boundary (superscript digits are NOT word chars)
        if let Some(c) = rest.chars().next()
            && (c.is_alphanumeric() || c == '_'
                // Hyphen is a word-continuation only for kebab-case identifiers,
                // i.e. when followed by an alphabetic char. `pi-1` is `pi` minus `1`.
                || (c == '-' && rest.chars().nth(1).is_some_and(|c2| c2.is_alphabetic())))
            && !is_superscript_digit(c)
        {
            return Err(PError::expected("word boundary"));
        }
        if crate::parser::helpers::continues_with_apostrophe_ident(rest) {
            return Err(PError::expected("word boundary"));
        }
        // `Any::Grepper`: a package name whose first component is the
        // keyword, not the keyword followed by a stray `::Grepper` (#20459).
        if let Some(after) = rest.strip_prefix("::")
            && (after.starts_with(|c: char| c.is_alphabetic() || c == '_')
                || crate::parser::stmt::simple::is_user_declared_value_term(kw))
        {
            return Err(PError::expected("not a package name component"));
        }
        // Reject if followed by `(` - that's a function call, not a constant
        if rest.starts_with('(') {
            return Err(PError::expected("not a function call"));
        }
        // `Any` and `Nil` are the two term keywords that also name real types,
        // so they can carry a definiteness smiley (`Any:D`, `Nil:U`). A smiley
        // is not a word boundary, so without this the keyword matched and the
        // leftover `:D` was swallowed downstream as an adverb — `Any:D` became
        // the plain `Any` type object and `Nil:D` became a `Pair` (ADR-0069).
        // Falling through to identifier parsing produces the smiley-carrying
        // type object every other type name already gets.
        if matches!(kw, "Any" | "Nil") && starts_with_type_smiley(rest) {
            return Err(PError::expected("not a definiteness-constrained type"));
        }
        // Reject if followed by `=>` (pair key context)
        let trimmed = rest.trim_start();
        if trimmed.starts_with_fat_arrow() && !trimmed.starts_with("==>") {
            return Err(PError::expected("not a pair key"));
        }
        Ok((rest, Expr::Literal(val)))
    };

    // The five CORE term keywords are ordinary lexical bindings in Raku, not
    // syntax, so an import can shadow them — but only a compunit that `use`d a
    // module with a run-time `sub EXPORT` hook can have such an import that the
    // static scan could not already see, and only there does the fold below
    // have to be given up. See [`shadowable_term`].
    if let Ok((rest, expr)) = try_kw("True", Literal::TRUE) {
        return Ok((rest, shadowable_term(expr, "True")));
    }
    if let Ok((rest, expr)) = try_kw("False", Literal::FALSE) {
        return Ok((rest, shadowable_term(expr, "False")));
    }
    if let Ok((rest, expr)) = try_kw("Nil", Literal::NIL) {
        return Ok((rest, shadowable_term(expr, "Nil")));
    }
    if let Ok((rest, expr)) = try_kw("Empty", Literal::empty_slip()) {
        return Ok((rest, shadowable_term(expr, "Empty")));
    }
    if let Ok((rest, expr)) = try_kw("Any", Literal::package(crate::symbol::wk::any())) {
        return Ok((rest, shadowable_term(expr, "Any")));
    }
    // Unicode: ∅ (U+2205 EMPTY SET)
    if input.starts_with('\u{2205}') {
        return Ok((
            &input['\u{2205}'.len_utf8()..],
            Expr::Literal(crate::ast::Literal::empty_set()),
        ));
    }
    if let Ok(r) = try_kw("Inf", Literal::num(f64::INFINITY)) {
        return Ok(r);
    }
    // ∞ (U+221E INFINITY).
    if input.starts_with('\u{221E}') {
        return Ok((
            &input['\u{221E}'.len_utf8()..],
            Expr::Literal(crate::ast::Literal::num(f64::INFINITY)),
        ));
    }
    if let Ok(r) = try_kw("-Inf", Literal::num(f64::NEG_INFINITY)) {
        return Ok(r);
    }
    // Note: -∞ is handled by prefix negation + ∞ literal, not as a special case,
    // so that -∞² parses correctly as -(∞²) not (-∞)².
    if let Ok(r) = try_kw("NaN", Literal::num(f64::NAN)) {
        return Ok(r);
    }
    // CORE-SETTING-REV — a compile-time constant equal to the language revision
    // letter (c/d/e) of the current compilation unit, as set by `use v6.X`.
    // The parser knows the active version while parsing each compunit, so we
    // fold it to a string literal at parse time (matching Rakudo, where it is a
    // BEGIN-time constant).
    {
        let ver = crate::parser::current_language_version();
        let rev = ver.rsplit('.').next().unwrap_or("c").to_string();
        if let Ok(r) = try_kw("CORE-SETTING-REV", Literal::str(rev)) {
            return Ok(r);
        }
    }
    // rand — generates a random number (term). `term-rand` is a generated
    // L10N alias, but this term has a hand-rolled parser rather than going
    // through `keyword_literal`, so consult the vocabulary before the ASCII
    // fast path.
    if let Some(rest) = crate::parser::stmt::simple::l10n_match_keyword("rand", input).flatten() {
        let after = rest.trim_start();
        if let Some(error) = rand_with_argument(rest, after) {
            return Err(error);
        }
        return Ok((
            rest,
            Expr::Call {
                name: Symbol::intern("rand"),
                args: vec![],
                listop: false,
            },
        ));
    }
    if input.starts_with("rand")
        && !input[4..].starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-')
    {
        let after = input[4..].trim_start();
        // Don't treat as a call if followed by => (fat arrow creates a Pair)
        if after.starts_with_fat_arrow() && !after.starts_with("==>") {
            // Fall through to identifier_or_call which handles pair creation
        } else {
            if let Some(error) = rand_with_argument(&input[4..], after) {
                return Err(error);
            }
            return Ok((
                &input[4..],
                Expr::Call {
                    name: Symbol::intern("rand"),
                    args: vec![],
                    listop: false,
                },
            ));
        }
    }
    // A hyphen immediately after `now` is part of a possible identifier. If
    // the following character cannot continue that identifier, do not let the
    // additive parser reinterpret the text as `now - ...`: Raku diagnoses the
    // ambiguous spelling as an undeclared `now` routine, and doing so here also
    // keeps the main expression and string-interpolation parsers consistent.
    if input.starts_with("now-")
        && !input[4..]
            .chars()
            .next()
            .is_some_and(crate::parser::helpers::is_raku_identifier_start)
    {
        return Err(PError::fatal_at(
            format!(
                "X::Undeclared::Symbols: Undeclared routine:\n    now used at line {}",
                current_line_number(input)
            ),
            input,
        ));
    }

    // now — returns current time as Instant (term)
    if let Some(rest) = crate::parser::stmt::simple::l10n_match_keyword("now", input).flatten()
        && !crate::parser::helpers::continues_with_apostrophe_ident(rest)
    {
        let after = rest.trim_start();
        if after.starts_with('(') {
            return term_call_form("now", input);
        }
        if !after.starts_with_fat_arrow() || after.starts_with("==>") {
            return Ok((
                rest,
                Expr::Call {
                    name: Symbol::intern("now"),
                    args: vec![],
                    listop: false,
                },
            ));
        }
    }
    if input.starts_with("now")
        && !input[3..].starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-')
        && !crate::parser::helpers::continues_with_apostrophe_ident(&input[3..])
    {
        let after = input[3..].trim_start();
        // `now` is a term, not a routine: the call form `now(...)` is a
        // compile-time "Undeclared routine" in rakudo. Only an *adjacent* paren
        // is that call form — after whitespace the parenthesis belongs to the
        // operator position (`now (-) $set` is set-difference, `now (1)` is
        // rakudo's "two terms in a row"), so it must not be claimed here.
        if input[3..].starts_with('(') {
            return term_call_form("now", input);
        }
        // Don't treat as a call if followed by => (fat arrow creates a Pair)
        if !after.starts_with_fat_arrow() || after.starts_with("==>") {
            return Ok((
                &input[3..],
                Expr::Call {
                    name: Symbol::intern("now"),
                    args: vec![],
                    listop: false,
                },
            ));
        }
    }
    // time — returns current epoch time as Int (term)
    if let Some(rest) = crate::parser::stmt::simple::l10n_match_keyword("time", input).flatten() {
        let after = rest.trim_start();
        if after.starts_with('(') {
            return term_call_form("time", input);
        }
        if !after.starts_with_fat_arrow() || after.starts_with("==>") {
            return Ok((
                rest,
                Expr::Call {
                    name: Symbol::intern("time"),
                    args: vec![],
                    listop: false,
                },
            ));
        }
    }
    if input.starts_with("time")
        && !input[4..].starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-')
    {
        let after = input[4..].trim_start();
        // `time` is a term, not a routine: the call form `time(...)` is a
        // compile-time "Undeclared routine" in rakudo. Only an *adjacent* paren
        // is that call form — after whitespace the parenthesis belongs to the
        // operator position (`time (-) $set` is set-difference, `time (1)` is
        // rakudo's "two terms in a row"), so it must not be claimed here.
        if input[4..].starts_with('(') {
            return term_call_form("time", input);
        }
        // Don't treat as a call if followed by => (fat arrow creates a Pair)
        if !after.starts_with_fat_arrow() || after.starts_with("==>") {
            return Ok((
                &input[4..],
                Expr::Call {
                    name: Symbol::intern("time"),
                    args: vec![],
                    listop: false,
                },
            ));
        }
    }
    // nano — current epoch time in nanoseconds as Int (term, language 6.e+)
    if input.starts_with("nano")
        && !input[4..].starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-')
        && !input[4..].starts_with('(')
        && !input[4..].trim_start().starts_with_fat_arrow()
        && crate::parser::current_language_version().starts_with("6.e")
    {
        return Ok((
            &input[4..],
            Expr::Call {
                name: Symbol::intern("nano"),
                args: vec![],
                listop: false,
            },
        ));
    }
    // BEGIN/INIT/CHECK/END/ENTER/LEAVE as expression prefix phasers
    for (kw, kw_len, phaser_kind) in [
        ("BEGIN", 5, crate::ast::PhaserKind::Begin),
        ("INIT", 4, crate::ast::PhaserKind::Init),
        ("CHECK", 5, crate::ast::PhaserKind::Check),
        ("ENTER", 5, crate::ast::PhaserKind::Enter),
        ("LEAVE", 5, crate::ast::PhaserKind::Leave),
        ("END", 3, crate::ast::PhaserKind::End),
    ] {
        if input.starts_with(kw)
            && !input[kw_len..].starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-')
            // `LEAVE($x)` — the keyword immediately followed by `(` — is a call
            // to a routine of that name, not the phaser. Raku splits on exactly
            // that space (`BEGIN (1+2)` is the phaser, `BEGIN(1+2)` a call);
            // mirrors the statement-level check in `phaser_stmt`.
            && !input[kw_len..].starts_with('(')
        {
            let r = &input[kw_len..];
            super::lone_keyword::refuse_glued(kw, r)?;
            let (r, _) = ws(r)?;
            if r.starts_with('{') {
                let (r, body) = parse_prefix_block(r)?;
                if phaser_kind == crate::ast::PhaserKind::Begin {
                    return begin_value(input, r, body, false, |body| Expr::PhaserExpr {
                        kind: phaser_kind,
                        body,
                    });
                }
                return Ok((
                    r,
                    Expr::PhaserExpr {
                        kind: phaser_kind,
                        body,
                    },
                ));
            } else {
                // The phaser covers the whole comma list, as `once` does:
                // `10 - INIT 2, 3` is `10 - (INIT 2, 3)` (#22214).
                let (r, expr) = crate::parser::stmt::assign::parse_comma_or_expr(r)?;
                let is_begin = phaser_kind == crate::ast::PhaserKind::Begin;
                let phaser = |body| {
                    Expr::spelled(
                        Expr::PhaserExpr {
                            kind: phaser_kind,
                            body,
                        },
                        || Spelling::BareStatement,
                    )
                };
                if is_begin {
                    return begin_value(input, r, vec![Stmt::Expr(expr)], true, phaser);
                }
                return Ok((r, phaser(vec![Stmt::Expr(expr)])));
            }
        }
    }
    // The loop, routine and supply phasers as a term (`say (FIRST { 1 })`,
    // `say (FIRST my $x = 5)`): the phaser statement itself, as rakudo
    // parses any phaser where a term goes (#22962).
    for kw in [
        "FIRST", "NEXT", "LAST", "PRE", "POST", "KEEP", "UNDO", "CLOSE", "QUIT",
    ] {
        if let Some(after) = input.strip_prefix(kw)
            && !after.starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-' || c == '(')
            && !after.trim_start().starts_with_fat_arrow()
        {
            let (r, stmt) = crate::parser::stmt::simple::phaser_term(input)?;
            let r = super::statement_terminator::restore_statement_terminator(input, r);
            return Ok((
                r,
                Expr::spelled(Expr::DoStmt(Box::new(stmt)), || Spelling::BareStatement),
            ));
        }
    }
    // `once(...)` -- an identifier directly followed by `(` -- is always a
    // call of a routine named `once`, never the phaser (#18228).
    if input.starts_with("once")
        && !input[4..]
            .starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-' || c == '(')
    {
        let r = &input[4..];
        super::lone_keyword::refuse_glued("once", r)?;
        let (r, _) = ws(r)?;
        if r.starts_with('{') {
            let (r, body) = parse_prefix_block(r)?;
            return Ok((r, Expr::Once { body }));
        } else {
            // The phaser covers the whole comma list, a sequence included
            // (`(1, once 2 ... 5)` holds `(2 3 4 5)` as one element).
            let operand_start = r;
            let (r, expr) = crate::parser::stmt::assign::parse_comma_or_expr(r)?;
            // A same-line modifier is part of the phaser's statement (#18510).
            let (r, stmt) =
                crate::parser::stmt::modifier::prefix_operand_statement(operand_start, r, expr)?;
            return Ok((
                r,
                Expr::spelled(
                    Expr::Once {
                        body: vec![stmt.unwrap_or_else(Stmt::Expr)],
                    },
                    || Spelling::BareStatement,
                ),
            ));
        }
    }
    if let Ok(r) = try_kw("pi", Literal::num(std::f64::consts::PI)) {
        return Ok(r);
    }
    if let Ok(r) = try_kw("π", Literal::num(std::f64::consts::PI)) {
        return Ok(r);
    }
    if let Ok(r) = try_kw("tau", Literal::num(std::f64::consts::TAU)) {
        return Ok(r);
    }
    if let Ok(r) = try_kw("τ", Literal::num(std::f64::consts::TAU)) {
        return Ok(r);
    }
    if let Ok(r) = try_kw("e", Literal::num(std::f64::consts::E)) {
        return Ok(r);
    }
    if let Ok(r) = try_kw("\u{1D452}", Literal::num(std::f64::consts::E)) {
        return Ok(r);
    }

    Err(PError::expected("keyword literal"))
}

/// `::?NAME` as a term: the parser's `Var("?NAME")`, with the written `::?NAME`
/// kept for RakuAST (`Var::Lexical::Constant`).
// Cost: O(1).
fn pseudo_package(name: &str) -> Expr {
    Expr::spelled(Expr::Var(name.to_string()), || {
        crate::ast::spelled::Spelling::PseudoPackage(format!("::{name}").into())
    })
}

/// `::?CLASS:D` or `::?ROLE:U` as the only argument of the type `coercer`
/// (`Int(::?CLASS:D)`), at `input` behind the parenthesis: the coercion type
/// `Int(C:D)`.
// Cost: O(1).
pub(super) fn coercion_from_pseudo_class<'a>(
    coercer: &str,
    input: &'a str,
) -> Option<(&'a str, Expr)> {
    let (rest, class) = [("::?CLASS:", "?CLASS"), ("::?ROLE:", "?ROLE")]
        .into_iter()
        .find_map(|(spelled, name)| Some((input.strip_prefix(spelled)?, name)))?;
    let definite = rest.starts_with('D');
    if !definite && !rest.starts_with('U') {
        return None;
    }
    let (rest, _) = ws(&rest[1..]).ok()?;
    let rest = rest.strip_prefix(')')?;
    let named = |name: &str, value: Expr| Expr::Binary {
        left: Box::new(Expr::Literal(Literal::str(name.to_string()))),
        op: crate::token_kind::TokenKind::FatArrow,
        right: Box::new(value),
        form: Default::default(),
    };
    let new_type = |metaclass: &str, args: Vec<Expr>| Expr::MethodCall {
        target: Box::new(Expr::BareWord(metaclass.to_string())),
        name: Symbol::intern("new_type"),
        args,
        modifier: None,
        quoted: false,
        sugar: false,
    };
    let source = new_type(
        "Metamodel::DefiniteHOW",
        vec![
            named("base_type", pseudo_package(class)),
            named(
                "definite",
                Expr::Literal(if definite {
                    Literal::TRUE
                } else {
                    Literal::FALSE
                }),
            ),
        ],
    );
    let coercer = Expr::BareWord(coercer.to_string());
    Some((
        rest,
        new_type("Metamodel::CoercionHOW", vec![coercer, source]),
    ))
}

/// `::(A)::(B)...`: the dynamic parts after the first, as one symbolic name
/// `A ~ "::" ~ B ...` looked up like `CALLERS::('$x')` is (a pseudo-package
/// head walks its frames or scopes), keeping the parts apart for RakuAST.
// Cost: O(n), n = length of the parts.
fn indirect_parts(mut rest: &str, head: Expr) -> PResult<'_, Expr> {
    let mut parts = vec![head];
    while let Some(after) = rest.strip_prefix("::(") {
        let (r, _) = ws(after)?;
        let (r, part) = expression(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        parts.push(part);
        rest = r;
    }
    Ok((rest, crate::ast::spelled::indirect_parts_lookup(parts)))
}

/// A value-form `BEGIN` with `body` (`bare`: written without braces), parsed
/// up to `rest`: run now when the loader takes it, as rakudo runs it when its
/// parser reaches it, leaving its value in its place (ADR-20414); otherwise
/// `phaser(body)`, which the BEGIN-time prologue runs.
// Cost: O(n) besides the run, n = size of `body`.
pub(in crate::parser) fn begin_value<'a>(
    input: &'a str,
    rest: &'a str,
    body: Vec<Stmt>,
    bare: bool,
    phaser: impl FnOnce(Vec<Stmt>) -> Expr,
) -> PResult<'a, Expr> {
    use crate::parser::stmt::simple::UnitBeginValue;
    crate::parser::heredoc_timing::check_begin(input, rest, &body)?;
    let run = || crate::parser::stmt::simple::run_unit_begin_value(&body, bare);
    match crate::parser::stmt::simple::at_line_of(input, run) {
        UnitBeginValue::Ran(value) => Ok((rest, value)),
        UnitBeginValue::Failed(message) => Err(PError::fatal_at(message, input)),
        UnitBeginValue::Kept => Ok((rest, phaser(body))),
    }
}

/// The refusal of Perl 5's `rand()`, `rand(N)` and `rand N`; `after` is `rest`,
/// the text after the name, without its leading whitespace.
// Cost: O(w), w = whitespace inside the parentheses.
fn rand_with_argument(rest: &str, after: &str) -> Option<PError> {
    let empty = after
        .strip_prefix('(')
        .is_some_and(|inner| inner.trim_start().starts_with(')'));
    if empty {
        return Some(PError::obsolete_at("rand()", "rand", rest));
    }
    let number = after.starts_with(|c: char| c.is_ascii_digit());
    let variable = after
        .strip_prefix('$')
        .is_some_and(|name| name.starts_with(crate::parser::helpers::is_raku_identifier_start));
    (after.starts_with('(') || (rest.len() > after.len() && (number || variable))).then(|| {
        PError::obsolete_at(
            "rand(N)",
            "N.rand for Num or (^N).pick for Int result",
            rest,
        )
    })
}
