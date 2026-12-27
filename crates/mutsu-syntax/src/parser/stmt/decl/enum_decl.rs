use super::super::super::expr::expression;
use super::super::super::helpers::{skip_balanced_parens, ws, ws1};
use super::super::super::parse_result::{PError, PResult, parse_char, take_while1};
use super::super::keyword;
use super::enum_decl_traits::{parse_enum_trait_clauses, skip_trailing_enum_does_clause};
use super::take_while_opt;
use crate::ast::parsed::{ParsedExpr, WordItem};
use crate::ast::{EnumVariantForm, Expr, Stmt};
use crate::symbol::Symbol;

mod static_names;
use static_names::{collect_dynamic_enum_value_names, register_enum_values, static_enum_strings};

/// What rakudo says of an enum without a value list.
pub(super) const NO_VALUES: &str =
    "An enum must supply an expression using <>, \u{ab}\u{bb}, or ()";

/// The words of a constant's initializer when they are certain without
/// running it (a word list, a literal range, a string cross product), for a
/// later enum body that names the constant (#22121).
// Cost: O(n + w), n = nodes of `expr`, w = the words.
pub(super) fn static_list_words(expr: &Expr) -> Option<Vec<String>> {
    static_enum_strings(expr)
}

fn dynamic_enum_value_names(body: &Expr) -> Vec<String> {
    let mut names = static_enum_strings(body).unwrap_or_default();
    if let Expr::ArrayLiteral(items) = body.peel_parens() {
        for item in items {
            if let Some((name, _)) = enum_variant_from_expr(item.clone()) {
                names.push(name);
            }
        }
    }
    collect_dynamic_enum_value_names(body, &mut names);
    names
}

/// The value names an enum declaration's variants introduce. A computed
/// (`__DYNAMIC__`) body yields what can be read without evaluating it: the
/// names of its static `name => value` / `:name(value)` elements and the
/// literal words of its top-level `slip` entries.
// Cost: O(v), v = variants (elements of a computed body).
pub fn enum_value_names(variants: &[(String, Option<Expr>)]) -> Vec<String> {
    match variants {
        [(name, Some(body))] if name == "__DYNAMIC__" => dynamic_enum_value_names(body),
        _ => variants.iter().map(|(name, _)| name.clone()).collect(),
    }
}

/// Whether [`enum_value_names`] gives every name of the enum: a computed body
/// can have ones that only running it tells (`<a b> Z=> 0..*`).
// Cost: O(v), v = variants (elements of a computed body).
pub fn enum_value_names_are_complete(variants: &[(String, Option<Expr>)]) -> bool {
    let [(name, Some(body))] = variants else {
        return true;
    };
    if name != "__DYNAMIC__" || static_enum_strings(body).is_some() {
        return true;
    }
    let Expr::ArrayLiteral(items) = body.peel_parens() else {
        return false;
    };
    items.iter().all(|item| {
        matches!(item.peel_parens(), Expr::Call { name, .. } if name.resolve() == "slip")
            || enum_variant_from_expr(item.clone()).is_some()
    })
}

fn register_dynamic_enum_values(body: &Expr) {
    for name in dynamic_enum_value_names(body) {
        super::super::simple::register_user_enum_value(&name);
    }
}

/// Skip a balanced `[...]` role-parameterization argument. Returns the input
/// past the closing `]`, or `None` when the input does not start with `[`.
pub(super) fn skip_balanced_brackets(input: &str) -> Option<&str> {
    let mut rest = input.strip_prefix('[')?;
    let mut depth = 1u32;
    while depth > 0 {
        let c = rest.chars().next()?;
        rest = &rest[c.len_utf8()..];
        match c {
            '[' => depth += 1,
            ']' => depth -= 1,
            _ => {}
        }
    }
    Some(rest)
}

/// Parse `anon enum` declaration.
pub fn anon_enum_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("anon", input).ok_or_else(|| PError::expected("anon enum declaration"))?;
    let (rest, _) = ws1(rest)?;
    let rest = keyword("enum", rest).ok_or_else(|| PError::expected("enum after anon"))?;
    let (rest, _) = ws1(rest)?;
    // `anon enum RGB <R G B>`: the name is installed nowhere, and the
    // declaration's value is the same `Map` the nameless form gives.
    let rest = match crate::parser::parse_result::take_while1(rest, |c: char| {
        c.is_alphanumeric() || c == '_' || c == '-' || c == ':'
    }) {
        Ok((after, _name)) => ws(after)?.0,
        Err(_) => rest,
    };
    parse_anon_enum_body(rest)
}

/// Parse `enum` declaration.
pub fn enum_decl(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("enum", input).ok_or_else(|| PError::expected("enum declaration"))?;
    let (rest, _) = ws1(rest)?;
    // Anonymous enum: `enum < foo bar >` or `enum :: < foo bar >`
    if rest.starts_with(['<', '(', '\u{ab}']) {
        return parse_anon_enum_body(rest);
    }
    if let Some(r) = rest.strip_prefix("::") {
        // `enum ::("Foo") <a b>` has a name, `enum :: (a => 1)` has none.
        let named = r.starts_with('(');
        let (r, _) = ws(r)?;
        if !named && r.starts_with(['<', '(', '\u{ab}'])
            || keyword("is", r).is_some()
            || keyword("does", r).is_some()
        {
            return parse_anon_enum_body(r);
        }
    }
    parse_enum_decl_body(rest, false)
}

/// Parse anonymous enum body (after `enum` keyword with no name).
fn parse_anon_enum_body(input: &str) -> PResult<'_, Stmt> {
    let (mut is_export, mut export_tags) = (false, Vec::new());
    let (mut roles, mut custom_traits, mut complaint) = (Vec::new(), Vec::new(), None);
    let mut spans = Box::<crate::ast::parsed::TypeDeclSpans>::default();
    let input = parse_enum_trait_clauses(
        input,
        &mut is_export,
        &mut export_tags,
        &mut roles,
        &mut custom_traits,
        &mut complaint,
        &mut spans.order,
    )?;
    let (rest, variants, variant_form) = if input.starts_with("<<") || input.starts_with('\u{ab}') {
        let (rest, (variants, form)) = quote_words_body(input)?;
        (rest, variants, form)
    } else if input.starts_with('<') {
        let (r, _) = parse_char(input, '<')?;
        let body_start = r;
        let mut variants = Vec::new();
        let mut r = r;
        loop {
            let (r2, _) =
                take_while_opt(r, |c: char| c == ' ' || c == '\t' || c == '\n' || c == '\r');
            if let Some(r2) = r2.strip_prefix('>') {
                r = r2;
                break;
            }
            let (r2, word) = take_while1(r2, |c: char| {
                c != '>' && c != ' ' && c != '\t' && c != '\n' && c != '\r'
            })?;
            variants.push((word.to_string(), None));
            r = r2;
        }
        let form = words_form(&body_start[..body_start.len() - r.len() - 1], &variants);
        (r, variants, form)
    } else if input.starts_with('(') {
        let (r, body) = parse_paren_enum_body(input)?;
        match enum_variants_from_body(&body) {
            Some(variants) => (r, variants, pair_list_form(&body)),
            None => (
                r,
                vec![("__DYNAMIC__".to_string(), Some(body))],
                EnumVariantForm::Computed,
            ),
        }
    } else {
        return Err(PError::expected("anonymous enum variants"));
    };
    let (rest, _) = ws(rest)?;
    // Do NOT consume a trailing `;` here: the statement layer's
    // `consume_semicolons` already handles the terminator. Eating it in this
    // parser breaks the expression-context use (`my $e = enum <a b c>; say $x`),
    // where the swallowed `;` lets the expression parser absorb the following
    // statement as an infix continuation. (The dynamic-enum paths above already
    // return without consuming `;`.)
    register_enum_values(&variants);
    Ok((
        rest,
        Stmt::EnumDecl {
            spans: Some(spans),
            name: Symbol::intern(""),
            variants,
            variant_form,
            is_export,
            export_tags,
            is_my: false,
            base_type: None,
            roles,
            custom_traits,
            complaint,
            language_version: super::super::simple::current_language_version(),
            decl_id: crate::ast::next_class_decl_id(),
        },
    ))
}

/// The names an enum declares, with the values written for them.
type Variants = Vec<(String, Option<Expr>)>;

/// The `<< ... >>` or `« ... »` body of an enum: its variants and their form.
///
/// Such a body is an ordinary quote-words term, so a quoted word (`"b c"`) is
/// one value and an interpolated one (`b$c`) is computed. The words the reader
/// below takes literally are the plain ones only.
// Cost: O(n), n = length of the body.
fn quote_words_body(input: &str) -> PResult<'_, (Variants, EnumVariantForm)> {
    let plain = parse_double_angle_enum_variants(input);
    let is_plain = |(name, value): &(String, Option<Expr>)| {
        value.is_some() || !name.contains(['"', '\'', '$', '@', '%', '&', '{', '\\'])
    };
    match plain {
        Ok((rest, variants)) if variants.iter().all(is_plain) => {
            return Ok((rest, (variants, quote_words_form(input, rest))));
        }
        _ => {}
    }
    let (rest, body) = crate::parser::primary::primary(input)?;
    let variant = |word: &Expr| match word.peel_spelled() {
        // A colonpair atom is itemized in the list.
        Expr::MethodCall { target, args, .. } if args.is_empty() => {
            enum_variant_from_expr(target.peel_spelled().clone())
        }
        word => enum_variant_from_expr(word.clone()),
    };
    let variants = match body.peel_spelled() {
        Expr::Ast(node) => match node.as_ref() {
            ParsedExpr::WordList(words) => words
                .items
                .iter()
                .map(|item| match item {
                    WordItem::Expr(word) => variant(word),
                    WordItem::Atom { .. } => None,
                })
                .collect::<Option<Vec<_>>>(),
            _ => None,
        },
        word => variant(word).map(|only| vec![only]),
    };
    match variants {
        Some(variants) => Ok((rest, (variants, quote_words_form(input, rest)))),
        None => {
            register_dynamic_enum_values(&body);
            let computed = vec![("__DYNAMIC__".to_string(), Some(body))];
            Ok((rest, (computed, EnumVariantForm::Computed)))
        }
    }
}

/// Parse `<< ... >>` or `\u{ab} ... \u{bb}` enum variant list.
/// Supports plain words and colonpairs like `:key<value>` or `:key[expr, ...]`.
fn parse_double_angle_enum_variants(input: &str) -> PResult<'_, Vec<(String, Option<Expr>)>> {
    let (r, use_unicode_close) = if let Some(r) = input.strip_prefix("<<") {
        (r, false)
    } else if let Some(r) = input.strip_prefix('\u{ab}') {
        // «
        (r, true)
    } else {
        return Err(PError::expected("<< or \u{ab}"));
    };
    let mut variants = Vec::new();
    let mut r = r;
    loop {
        // Skip whitespace (including newlines)
        let (r2, _) = ws(r)?;
        r = r2;
        // Check for closing >> or »
        if use_unicode_close {
            if let Some(r2) = r.strip_prefix('\u{bb}') {
                return Ok((r2, variants));
            }
        } else if let Some(r2) = r.strip_prefix(">>") {
            return Ok((r2, variants));
        }
        // Colonpair: :key<value> or :key[expr, ...] or :!key
        if r.starts_with(':') && !r.starts_with("::") {
            let after_colon = &r[1..];
            // Handle :!key (negated boolean)
            let (after_neg, negated) = if let Some(stripped) = after_colon.strip_prefix('!') {
                (stripped, true)
            } else {
                (after_colon, false)
            };
            // Parse the key (identifier)
            let (after_key, key) = take_while1(after_neg, |c: char| {
                c.is_alphanumeric() || c == '_' || c == '-'
            })?;
            if negated {
                variants.push((
                    key.to_string(),
                    Some(Expr::Literal(crate::ast::Literal::FALSE)),
                ));
                r = after_key;
            } else if let Some(after_open) = after_key.strip_prefix('<') {
                // :key<value>
                let (after_val, val) = take_while1(after_open, |c: char| c != '>')?;
                let after_close = after_val
                    .strip_prefix('>')
                    .ok_or_else(|| PError::expected(">"))?;
                variants.push((
                    key.to_string(),
                    Some(Expr::Literal(crate::ast::Literal::str_from(val))),
                ));
                r = after_close;
            } else if after_key.starts_with('[') {
                // :key[expr, ...] — parse as array expression
                let (after_expr, expr) = crate::parser::primary::primary(after_key)?;
                variants.push((key.to_string(), Some(expr)));
                r = after_expr;
            } else if after_key.starts_with('(') {
                // :key(expr) — parse the balanced-paren content as an expression.
                // Parse only the text INSIDE the parens (via the balanced span),
                // not `expression(after_key)` on the raw remainder: otherwise the
                // enum's closing `»`/`>>` delimiter right after `)` is swallowed
                // as a hyper operator (`«:one(1)»` mis-parsed as `(1)».(...)`).
                // The parenthesized term as a whole, so a list value
                // (`:A4(210mm, 297mm)`) stays a list rather than its first
                // element.
                let after_parens = skip_balanced_parens(after_key);
                let term = &after_key[..after_key.len() - after_parens.len()];
                let (_, expr) = expression(term)?;
                variants.push((key.to_string(), Some(expr)));
                r = after_parens;
            } else {
                // `:key` with no value is `key => True`.
                variants.push((
                    key.to_string(),
                    Some(Expr::Literal(crate::ast::Literal::TRUE)),
                ));
                r = after_key;
            }
        } else {
            // Plain word
            let close_char = if use_unicode_close { '\u{bb}' } else { '>' };
            let (r2, word) = take_while1(r, |c: char| {
                !c.is_whitespace() && c != close_char && c != '>' && c != ':'
            })?;
            variants.push((word.to_string(), None));
            r = r2;
        }
    }
}

/// Parse an `enum`'s parenthesized body with the ordinary parenthesized-term
/// grammar rule.
///
/// Rakudo's `enum` does not have a variant-list grammar of its own: the body is
/// just a term, so every separator the parenthesized term supports works here.
/// In particular a top-level `;` splits the term into sections
/// (`enum Foo (A => 0; B => 10)`, and the multi-line spelling used by
/// `Language/nativecall.rakudoc`), a trailing `,`/`;` is a terminator rather
/// than an extra element, and computed bodies (`1..5 Z=> 'a'..'e'`, `%hash`)
/// come back as a single expression.
fn parse_paren_enum_body(input: &str) -> PResult<'_, Expr> {
    let (rest, body) = crate::parser::primary::container::paren_expr(input)?;
    crate::parser::heredoc_timing::check_declared(input, rest, &body)?;
    Ok((rest, body))
}

/// Turn one element of an already-parsed enum body into a static variant.
///
/// `None` means the element is not a plain name / `name => value` pair, so the
/// whole body has to stay a computed (`__DYNAMIC__`) expression.
// ast-walkers: allow -- matches the shape of one element of a literal enum body
fn enum_variant_from_expr(expr: Expr) -> Option<(String, Option<Expr>)> {
    match expr {
        // A *bare identifier* inside the parenthesised `(...)` enum body is a
        // term reference, not an autoquoted key (only the `<...>` word-list form
        // autoquotes). If it is not a declared symbol it is X::Undeclared — so
        // reject it here and let the computed-body fallback keep the expression,
        // which the undeclared-names check scans.
        // (Pairs like `A => 1` keep their bare LHS as an autoquoted key below.)
        Expr::BareWord(_) => None,
        Expr::Literal(lit) if lit.as_str().is_some() => {
            Some((lit.as_str().unwrap().to_string(), None))
        }
        // A single pair is wrapped as a positional pair by the term parser, and
        // the parenthesisation it was written with rides along as an inner
        // `Grouped` (the paren parser's marker — see `paren.rs`). Both are
        // transparent here: the pair underneath is what names the variant.
        Expr::PositionalPair(inner) | Expr::Grouped(inner) => enum_variant_from_expr(*inner),
        Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            right,
            ..
        } => match *left {
            Expr::Literal(lit) if lit.as_str().is_some() => {
                let name = lit.as_str().unwrap().to_string();
                Some((name, Some(*right)))
            }
            _ => None,
        },
        _ => None,
    }
}

/// Decompose a parsed `(...)` enum body into static variants, or `None` when at
/// least one element is not a static name/pair (the caller then keeps the body
/// as a computed expression).
/// The form of a `< >` body written as `text`: the text itself when it is not
/// the words joined by single spaces (`< >`, `< Red Green >`), which the
/// variants do not keep.
// Cost: O(n), n = length of the body.
fn words_form(text: &str, variants: &[(String, Option<Expr>)]) -> EnumVariantForm {
    let mut words = variants.iter().map(|(name, _)| name.as_str());
    let plain = text.split(' ').eq(&mut words) && !text.is_empty();
    if plain {
        EnumVariantForm::Words
    } else {
        EnumVariantForm::WrittenWords(text.into())
    }
}

/// The form of a `<< >>` / `« »` body that began at `start` and ended where
/// `after` begins: the text as written, since the variants keep neither the
/// spacing nor which words were colonpair atoms (`:k(7)`); the view reads the
/// atoms back from the text (`QuoteWordsAtom`, #18299).
// Cost: O(n), n = length of the body.
fn quote_words_form(start: &str, after: &str) -> EnumVariantForm {
    let written = start[..start.len() - after.len()].trim_end();
    EnumVariantForm::WrittenQuoteWords(written.into())
}

/// The form of a static parenthesized body: the elements as written when one
/// is a colonpair (`:x(1)`), plain [`EnumVariantForm::PairList`] otherwise;
/// a lone element is [`EnumVariantForm::Lone`].
// Cost: O(v), v = variants.
fn pair_list_form(body: &Expr) -> EnumVariantForm {
    let form_of = |e: &Expr| {
        // A lone pair is wrapped as a positional pair by the term parser.
        let e = match e.peel_parens() {
            Expr::PositionalPair(inner) => inner.peel_parens(),
            other => other,
        };
        match e {
            Expr::Binary { form, .. } => *form,
            _ => crate::ast::BinaryForm::Infix,
        }
    };
    // `(a => 3)`: one element and no comma is no list.
    let Expr::ArrayLiteral(items) = body.peel_parens() else {
        return EnumVariantForm::Lone(form_of(body));
    };
    let forms: Vec<_> = items.iter().map(form_of).collect();
    if forms.iter().any(|f| *f != crate::ast::BinaryForm::Infix) {
        EnumVariantForm::WrittenPairs(forms)
    } else {
        EnumVariantForm::PairList
    }
}

pub fn enum_variants_from_body(body: &Expr) -> Option<Vec<(String, Option<Expr>)>> {
    // `enum (a => 5, b => 10)` arrives parenthesized, and the parser records
    // that; the variant list is what is inside.
    match body.peel_parens() {
        Expr::ArrayLiteral(items) => items
            .iter()
            .cloned()
            .map(enum_variant_from_expr)
            .collect::<Option<Vec<_>>>(),
        other => enum_variant_from_expr(other.clone()).map(|variant| vec![variant]),
    }
}

pub(in crate::parser::stmt) fn parse_enum_decl_body(input: &str, is_my: bool) -> PResult<'_, Stmt> {
    parse_enum_decl_body_with_type(input, None, is_my)
}

/// Refuses `enum $foo <a b>`, given the declaration from its name on.
// Cost: O(n), n = length of the name and the list.
pub(super) fn refuse_variable_name(input: &str) -> Result<(), PError> {
    let Some(name) = input.strip_prefix(['$', '@', '%', '&']) else {
        return Ok(());
    };
    let Ok((rest, _)) = crate::parser::stmt::ident_pub(name) else {
        return Ok(());
    };
    let after_list = |rest: &'_ str, close: char| rest.find(close).map(|end| end + 1);
    let (body, _) = ws(rest)?;
    let end = match body.chars().next() {
        Some('<') => after_list(body, '>'),
        Some('(') => after_list(body, ')'),
        _ => None,
    };
    Err(super::refused_variable::refusal(
        "X::Comp::NYI",
        "Variable case of enums not yet implemented. Sorry.",
        &[("feature", "Variable case of enums")],
        end.map_or(rest, |end| &body[end..]),
    ))
}

pub(super) fn parse_enum_decl_body_with_type(
    input: &str,
    base_type: Option<String>,
    is_my: bool,
) -> PResult<'_, Stmt> {
    refuse_variable_name(input)?;
    let (rest, name_str) = crate::parser::stmt::sub::declared_or_known_name(input)?;
    crate::parser::stmt::class::refuse_pseudo_package(&name_str, "enum name")?;
    let name = Symbol::intern(&name_str);
    let mut spans = Box::new(crate::ast::parsed::TypeDeclSpans {
        name: crate::parser::primary::source_span(input, rest),
        ..Default::default()
    });
    // An enum's *name* is a type, exactly like a class or role name. Register
    // it as one so a bareword `Day` (or the `Day::Mon` value spelling, whose
    // head must resolve to the enum type) is recognized as declared — the
    // module-scan harvest already collects enum names this way for imported
    // enums; this is the same for the file being parsed.
    super::super::simple::register_user_type(&name_str);
    super::super::simple::register_user_enum_type(&name_str);
    // TODO: keep the `:ver<>`/`:auth<>` adverbs of the name (`enum E:ver<1>
    // <a b>`, #22962); they are read and dropped.
    let (rest, _) = crate::parser::stmt::class::parse_declarator_traits(rest)?;
    let (rest, _) = ws(rest)?;

    // Parse the declaration's trait clauses (`is export`, `does Role`) that
    // precede the value list -- see `parse_enum_trait_clauses`.
    let mut is_export = false;
    let mut export_tags: Vec<String> = Vec::new();
    let mut roles: Vec<String> = Vec::new();
    let mut custom_traits = Vec::new();
    let mut complaint = None;
    let rest = parse_enum_trait_clauses(
        rest,
        &mut is_export,
        &mut export_tags,
        &mut roles,
        &mut custom_traits,
        &mut complaint,
        &mut spans.order,
    )?;
    let spans = Some(spans);

    // Enum variants in << >>, « », <> or ()
    let (rest, variants, variant_form) = if rest.starts_with("<<") || rest.starts_with('\u{ab}') {
        let (after, (variants, form)) = quote_words_body(rest)?;
        (after, variants, form)
    } else if rest.starts_with('<') {
        let (r, _) = parse_char(rest, '<')?;
        let body_start = r;
        let mut variants = Vec::new();
        let mut r = r;
        loop {
            let (r2, _) =
                take_while_opt(r, |c: char| c == ' ' || c == '\t' || c == '\n' || c == '\r');
            if let Some(r2) = r2.strip_prefix('>') {
                r = r2;
                break;
            }
            let (r2, word) = take_while1(r2, |c: char| {
                c != '>' && c != ' ' && c != '\t' && c != '\n' && c != '\r'
            })?;
            variants.push((word.to_string(), None));
            r = r2;
        }
        let form = words_form(&body_start[..body_start.len() - r.len() - 1], &variants);
        (r, variants, form)
    } else if rest.starts_with('(') {
        // The body is an ordinary parenthesized term (see `parse_paren_enum_body`).
        // A failure here is a real syntax error in a construct we are already
        // committed to (`enum <Name> (`), so report it instead of letting the
        // statement layer backtrack and re-read the `enum` keyword as a call to
        // an undeclared routine — that produced the useless
        // "Undeclared routine: enum used" for every malformed enum body.
        let (r, body) = parse_paren_enum_body(rest).map_err(|err| {
            if err.is_fatal() {
                err
            } else {
                PError::fatal_at(format!("Malformed enum body for enum '{name_str}'"), rest)
            }
        })?;
        match enum_variants_from_body(&body) {
            Some(variants) => (r, variants, pair_list_form(&body)),
            None => {
                // Computed body (operators like `X~`, `Z=>`, `|`, a `%hash`, …):
                // keep the whole expression and let the runtime build the enum.
                register_dynamic_enum_values(&body);
                return Ok((
                    r,
                    Stmt::EnumDecl {
                        spans,
                        name,
                        variants: vec![("__DYNAMIC__".to_string(), Some(body))],
                        variant_form: EnumVariantForm::Computed,
                        is_export,
                        export_tags,
                        is_my,
                        base_type,
                        roles,
                        custom_traits,
                        complaint,
                        language_version: super::super::simple::current_language_version(),
                        decl_id: crate::ast::next_class_decl_id(),
                    },
                ));
            }
        }
    } else {
        let read = &input[..input.len() - rest.len()];
        let end = read.trim_end().len();
        return Err(PError::comp_adhoc_at(NO_VALUES.to_string(), &input[end..]));
    };

    let (rest, _) = ws(rest)?;
    // A `does` clause AFTER the value list (#8216) is consumed and discarded,
    // not composed -- see `skip_trailing_enum_does_clause` for why that
    // (rather than genuinely composing it, as the BEFORE-the-value-list loop
    // above does) is what actually matches rakudo here.
    let (rest, ()) = skip_trailing_enum_does_clause(rest)?;
    // See parse_anon_enum_body: leave the trailing `;` for the statement layer
    // so `enum` in expression context does not swallow the next statement.
    register_enum_values(&variants);
    if base_type.is_none() {
        reject_mixed_literal_values(&name_str, &variants, rest)?;
    }
    Ok((
        rest,
        Stmt::EnumDecl {
            spans,
            name,
            variants,
            variant_form,
            is_export,
            export_tags,
            is_my,
            base_type,
            roles,
            custom_traits,
            complaint,
            language_version: super::super::simple::current_language_version(),
            decl_id: crate::ast::next_class_decl_id(),
        },
    ))
}

/// The type and `.raku` of an enum value written as an integer or a string.
// Cost: O(p + |s|), p = parentheses around the value, s = a string value.
fn literal_value_type(value: &Expr) -> Option<(&'static str, String)> {
    let mut value = value;
    while let Expr::Grouped(inner) = value {
        value = inner;
    }
    match value {
        Expr::Literal(literal) => match literal.view() {
            crate::ast::LitView::Int(n) => Some(("Int", n.to_string())),
            crate::ast::LitView::Str(s) => Some(("Str", crate::raku_text::escape_raku_str(s))),
            _ => None,
        },
        _ => None,
    }
}

/// Refuse an enum with both integers and strings written as its values: every
/// value has the type of the first (`enum E (a => 1, b => "x")`). A computed
/// value is judged when the enum is made (`EnumAutoValues::check_type`).
// Cost: O(v + s), v = variants, s = length of their string values.
fn reject_mixed_literal_values(
    name: &str,
    variants: &[(String, Option<Expr>)],
    rest: &str,
) -> Result<(), PError> {
    let first = match variants.first() {
        Some((_, Some(value))) => literal_value_type(value).map(|(ty, _)| ty),
        Some((_, None)) => Some("Int"),
        None => None,
    };
    let Some(first) = first else {
        return Ok(());
    };
    for (variant, value) in variants {
        if let Some((got, text)) = value.as_ref().and_then(literal_value_type)
            && got != first
        {
            return Err(PError::fatal_at(
                format!(
                    "X::Comp::TypeCheck: Type check failed in enum {name}::{variant} definition; \
                     expected {first} but got {got} ({text})"
                ),
                rest,
            ));
        }
    }
    Ok(())
}
