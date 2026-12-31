use super::anon_regex::{anon_regex_term, named_regex_term};
use crate::ast::{Expr, RoutineDeclarator, Stmt, make_anon_sub, spelled::Spelling};
use crate::parser::expr::{
    expression, expression_no_sequence, quoted_pair_value, should_wrap_whatevercode, term_expr,
};
use crate::parser::fat_arrow::FatArrow;
use crate::parser::helpers::{
    consume_unspace, is_loop_label_name, is_raku_identifier_start, normalize_raku_identifier,
    skip_balanced_parens, ws, ws1,
};
use crate::parser::parse_result::{PError, PResult, merge_expected_messages, parse_char};
use crate::parser::primary::current_line_number;
use crate::parser::primary::ident::anon_sub::{
    make_anon_method, named_routine_literal, parse_anon_method_with_params,
    parse_anon_sub_with_params,
};
use crate::parser::primary::ident::bare_core_routine::{bare_routine_error, names_core_routine};
use crate::parser::primary::ident::listop::{
    callsite_line_arg, export_term_or_call, make_call_expr, make_call_expr_from_listop_args,
    make_listop_expr, operator_term_call, parse_expr_listop_args, parse_listop_arg,
    try_parse_no_paren_invocant_colon_call,
};
use crate::parser::primary::ident::loop_control::loop_control_call_form;
use crate::parser::primary::ident::predicates::{
    balanced_paren_text, is_expr_listop, is_infix_word_op, is_keyword, is_listop,
    is_require_terminator, is_stmt_modifier_ahead, is_unspace_before_postfix,
    is_zero_arg_callable_builtin, keyword_as_function_error, looks_like_binding, parens_then_block,
    starts_with_term_keyword,
};
use crate::parser::primary::ident::statement_terminator::restore_statement_terminator;
use crate::parser::primary::ident::supply::supply_block;
use crate::parser::primary::misc::{
    anon_class_expr_scoped, anon_grammar_expr, anon_role_expr, anon_role_expr_scoped, grammar_expr,
    mark_anon_package_decl, parse_block_body_routine, parse_prefix_block,
};
use crate::parser::stmt::keyword;

/// Read a `method` / `submethod` declarator keyword, returning what follows it
/// and which routine type a literal written with it produces.
///
/// The two spellings are identical everywhere a method *literal* is accepted —
/// only the resulting `Method` / `Submethod` type differs — so every site that
/// accepts one accepts the other through this.
fn anon_method_declarator_keyword(input: &str) -> Option<(&str, RoutineDeclarator)> {
    if let Some(rest) = keyword("submethod", input) {
        return Some((rest, RoutineDeclarator::Submethod));
    }
    keyword("method", input).map(|rest| (rest, RoutineDeclarator::Method))
}

use crate::symbol::Symbol;

/// Whether `s` starts with a hyper-prefix operator such as `+«`, `-«`, `~«`,
/// `?«`, `!«`, `+^«`, or their ASCII `<<` forms (`+<<`, `-<<`, ...). A symbolic
/// prefix operator immediately followed by a hyper marker (`«` / `<<`) is an
/// unambiguous term start — the marker can never begin an infix continuation —
/// so it may open a no-paren listop argument (`unique +«(1,2,3)`). A bare
/// `+`/`-` is deliberately excluded: distinguishing `pi - 1` (subtraction) from
/// a prefixed argument needs term-vs-listop knowledge unavailable at this gate.
/// Consume a `,` that ends an argument list (only whitespace, then `;`, `}`,
/// `)` or EOF follows); otherwise return `input` as is.
// Cost: O(w), w = whitespace skipped.
fn consume_trailing_comma(input: &str) -> &str {
    let Ok((r, _)) = ws(input) else {
        return input;
    };
    let Some(after) = r.strip_prefix(',') else {
        return input;
    };
    let Ok((after, _)) = ws(after) else {
        return input;
    };
    if after.starts_with(';')
        || after.starts_with('}')
        || after.starts_with(')')
        || after.is_empty()
    {
        after
    } else {
        input
    }
}

/// Whether `s` (directly after a listop name, no whitespace) starts with an
/// operator character, so the name is a bare term and the operator infix.
// Cost: O(1).
fn starts_glued_infix(s: &str) -> bool {
    matches!(
        s.as_bytes().first(),
        Some(b'~' | b'+' | b'-' | b'*' | b'/' | b'%' | b'=' | b'|' | b'&' | b'^' | b'?')
    )
}

/// Whether the `&` that opens `s` is an infix (`&&`, `&=`, a spaced `&`) rather
/// than the sigil of a code variable: `Int && given($h)`, `Int & 3`.
// Cost: O(1).
fn starts_ampersand_infix(s: &str) -> bool {
    s.strip_prefix('&').is_some_and(|rest| {
        rest.is_empty() || rest.starts_with(['&', '=']) || rest.starts_with(char::is_whitespace)
    })
}

fn starts_hyper_prefix_op(s: &str) -> bool {
    let rest = match s.as_bytes().first() {
        Some(b'+') | Some(b'-') | Some(b'~') | Some(b'?') | Some(b'!') => &s[1..],
        _ => return false,
    };
    // Optional bit-negation meta char (`+^«`, `~^«`, `?^«`).
    let rest = rest.strip_prefix('^').unwrap_or(rest);
    // `+<` alone is the numeric shift-left infix, so require the doubled `<<`.
    rest.starts_with('\u{00AB}') || rest.starts_with("<<")
}

/// A boolean prefix (`!` or `?`) directly followed by a term-starting
/// sigil/paren/literal is an unambiguous argument start, so
/// `proclaim !($got ~~ $rx), $desc` parses as a call even when `proclaim` is
/// declared further down the file (a *forward*-declared sub does not satisfy
/// `is_user_sub` at this point, so it falls through to this term-start gate).
///
/// Nothing else can appear here: every Raku infix that begins with `!` or `?`
/// continues with an operator character (`!=`, `!==`, `!~~`, `!=:=`, `??`,
/// `?|`, `?&`, `?^`), and the negation metaoperator forms (`!eq`, `!eqv`,
/// `!before`) continue with a letter. Requiring the very next byte to be a
/// sigil, an opening paren, a quote or a digit excludes all of them.
fn starts_bool_prefix_arg(s: &str) -> bool {
    let Some(rest) = s.strip_prefix(['!', '?']) else {
        return false;
    };
    rest.as_bytes().first().is_some_and(|b| {
        matches!(b, b'(' | b'$' | b'@' | b'%' | b'&' | b'\'' | b'"') || b.is_ascii_digit()
    })
}

/// A string/numeric prefix (`~`, `-`, `+`) glued to a term-starting
/// sigil/paren/quote/digit: `~$/`, `-1`, `+"5"`. After a package-qualified
/// routine name and a space (`Base58::decode ~$/`) it opens the routine's
/// listop argument, as in Rakudo. The glue excludes the spaced infix forms
/// (`M::x - 1`), and every two-character infix (`~~`, `--`, `-=`, `+<`, ...)
/// continues with an operator character, not a term start.
fn starts_glued_prefix_arg(s: &str) -> bool {
    let Some(rest) = s.strip_prefix(['~', '-', '+']) else {
        return false;
    };
    rest.as_bytes().first().is_some_and(|b| {
        matches!(b, b'(' | b'$' | b'@' | b'%' | b'&' | b'\'' | b'"') || b.is_ascii_digit()
    })
}

/// [`starts_glued_prefix_arg`] for a named unary builtin (`lc`, `uc`, `abs`,
/// ...), which is a listop: a chain of glued prefix operators (`lc ~?$b`,
/// `uc ~?True`) opens its argument too, and so does a prefix glued to a
/// bareword term (`lc ~?True`'s `?True`, `lc ?True`). The chain starts with
/// `~`, `-`, `+` or `?`: `!` is left out because `!eq`/`!before` are negated
/// infixes, `~~` and `??` are excluded outright, and every other
/// two-character infix (`-=`, `+<`, `?|`) continues with a character that is
/// neither a prefix operator nor a term start.
// Cost: O(p), p = prefix operators in the chain.
fn starts_glued_prefix_chain_arg(s: &str) -> bool {
    // `~~` (smartmatch) and `??` (ternary) are infixes, never a prefix chain.
    if s.starts_with("~~") || s.starts_with("??") {
        return false;
    }
    let Some(mut rest) = s.strip_prefix(['~', '-', '+', '?']) else {
        return false;
    };
    while let Some(r) = rest.strip_prefix(['~', '-', '+', '?', '!']) {
        rest = r;
    }
    rest.chars().next().is_some_and(|c| {
        matches!(c, '(' | '$' | '@' | '%' | '&' | '\'' | '"')
            || c.is_ascii_digit()
            || crate::parser::helpers::is_raku_identifier_start(c)
    })
}

/// A slip prefix (`|`) directly followed by a term-starting sigil/paren/angle
/// is an unambiguous argument start, so `unique |$x` / `min |@a` /
/// `test |<all is>` parse as a call with a flattened argument rather than
/// reading `|` as the infix any-junction. The no-space requirement between
/// `|` and the term disambiguates it from a spaced junction infix (`$a | $b`).
fn starts_slip_prefix_arg(s: &str) -> bool {
    let Some(rest) = s.strip_prefix('|') else {
        return false;
    };
    // `||` is the short-circuit-or infix, never a slip.
    matches!(
        rest.as_bytes().first(),
        Some(b'$') | Some(b'@') | Some(b'%') | Some(b'&') | Some(b'(') | Some(b'<')
    ) || rest.starts_with("\\(")
        || rest.strip_prefix("«").is_some_and(|s| {
            s.chars()
                .next()
                .is_some_and(|c| matches!(c, '$' | '@' | '%' | '&' | '('))
        })
}

/// Strip a bare `::` *null routine/method name* marker that is not glued to
/// `(`, so `sub :: ($x) {...}` / `anon method :: (Self: *@a) {...}` parse
/// exactly like the already-nameless `sub ($x) {...}` / `anon method (Self:
/// *@a) {...}` forms. Verified against rakudo (#8294): `sub :: (...)` (a
/// space before the paren) declares a nameless sub whose signature is the
/// following `(...)`, while `sub ::(...)` (glued) is the unrelated indirect-
/// declarator-name form (`parse_indirect_decl_name`) — so a `::` glued to `(`
/// is left untouched here and falls through to whatever already handles (or
/// rejects) that form.
fn strip_null_decl_name_marker(input: &str) -> &str {
    let Some(after_colons) = input.strip_prefix("::") else {
        return input;
    };
    if after_colons.starts_with('(') {
        return input;
    }
    ws(after_colons).map(|(r, _)| r).unwrap_or(after_colons)
}

/// Consume the distribution selectors (`:ver<…>` / `:ver(…)`, `:auth<…>`,
/// `:api<…>`, and `:v<…>` — Raku's short spelling of `:ver<…>`) that may follow
/// a `require` target's module name, returning the rest of the input and the
/// angle-bracket-literal selectors in the canonical `:key<value>` spelling that
/// `Interpreter::split_dist_selectors` understands.
///
/// These refine *which* distribution to load; they are not import tags, and
/// without consuming them `require CSS::Grammar:ver(v0.3.3+)` parsed as a call
/// to an undeclared routine `CSS::Grammar:ver`. `use` handles the same two forms
/// (see `use_decl.rs`): the parenthesized form holds an arbitrary expression
/// that cannot be reduced to a selector string at parse time, so — as there —
/// it is consumed and discarded.
fn parse_require_dist_selectors(input: &str) -> (&str, String) {
    let mut rest = input;
    let mut selectors = String::new();
    loop {
        let Some(after_colon) = rest.strip_prefix(':') else {
            return (rest, selectors);
        };
        let name_len = after_colon
            .bytes()
            .take_while(|b| b.is_ascii_alphanumeric())
            .count();
        let (name, after_name) = after_colon.split_at(name_len);
        // `:from<Perl5>` names a foreign loader (#22962).
        if !matches!(name, "ver" | "v" | "auth" | "api" | "from") {
            return (rest, selectors);
        }
        let canonical = if name == "v" { "ver" } else { name };
        // `:ver:<0.0.5>` spells the value with an extra colon; both forms legal.
        let after_name = after_name.strip_prefix(':').unwrap_or(after_name);
        if let Some(after_angle) = after_name.strip_prefix('<') {
            let Some(end) = after_angle.find('>') else {
                return (rest, selectors);
            };
            selectors.push_str(&format!(":{}<{}>", canonical, &after_angle[..end]));
            rest = &after_angle[end + 1..];
        } else if after_name.starts_with('(') {
            rest = skip_balanced_parens(after_name);
        } else {
            return (rest, selectors);
        }
    }
}

/// Split the distribution selectors back off a module name.
///
/// `parse_sub_name` reads an extended name, so the angle-bracket form of a
/// selector (`require Test:ver<0.0.1+>:auth<perl>`) arrives folded into the name
/// it returns, while the parenthesized form is still ahead in the input. The
/// tail must be selectors all the way to the end of the name, so an ordinary
/// package separator (`CSS::Grammar`) is never mistaken for one.
fn split_dist_selectors_from_name(name: &str) -> (&str, String) {
    for (i, _) in name.match_indices(':') {
        let (after, selectors) = parse_require_dist_selectors(&name[i..]);
        if !selectors.is_empty() && after.is_empty() {
            return (&name[..i], selectors);
        }
    }
    (name, String::new())
}

/// Where `delim` starts in `text`, a backslash keeping the character after it
/// out of the search (`infix:<\>>(1, 2)`).
// Cost: O(l), l = the length of `text` up to the delimiter.
fn find_unescaped(text: &str, delim: &str) -> Option<usize> {
    let mut chars = text.char_indices();
    while let Some((at, c)) = chars.next() {
        if c == '\\' {
            chars.next();
        } else if text[at..].starts_with(delim) {
            return Some(at);
        }
    }
    None
}

/// Find the `>` that closes a stash subscript whose body may contain a nested
/// angle-bracket construct, such as `CORE::<&infix:<+>>`. The first `>` closes
/// the inner `infix:<...>` name; it is not the end of the stash subscript.
pub(super) fn find_angle_subscript_end(input: &str) -> Option<usize> {
    let mut nested = 0;
    for (index, ch) in input.char_indices() {
        match ch {
            '<' => nested += 1,
            '>' if nested > 0 => nested -= 1,
            '>' => return Some(index),
            _ => {}
        }
    }
    None
}

/// Find the `»` that closes a `::«...»` stash subscript, treating a
/// backslash as escaping the next character (so a quoted `\»` inside the
/// content cannot end the subscript early). Unlike [`find_angle_subscript_end`]
/// this never needs to track nesting: guillemets do not nest inside a
/// symbol's own quoting the way `<...>` can.
fn find_guillemet_subscript_end(input: &str) -> Option<usize> {
    let mut chars = input.char_indices();
    while let Some((index, ch)) = chars.next() {
        match ch {
            '»' => return Some(index),
            '\\' => {
                chars.next();
            }
            _ => {}
        }
    }
    None
}

/// Resolve a `::«...»` stash-subscript body into its literal symbol text.
/// `«...»` is Raku's interpolating word-quote delimiter, but this qualified-
/// name parser is purely lexical (no runtime to evaluate a real `$var`
/// interpolation against), so only the compile-time-constant shapes actually
/// seen in the wild are supported: a single-quoted literal
/// (`'&infix:<@~~>'`), a double-quoted literal with no LIVE interpolation
/// trigger (`"\$y"`, where `\$` escapes the sigil rather than interpolating
/// it), or a bare unquoted word with no sigil/brace in it at all. Returns
/// `None` for anything else, so the caller falls through to the ordinary
/// "identifier after '::'" parse error.
fn resolve_guillemet_symbol(content: &str) -> Option<String> {
    let trimmed = content.trim();
    if let Some(inner) = trimmed
        .strip_prefix('\'')
        .and_then(|s| s.strip_suffix('\''))
    {
        // Single-quote escaping: only `\\` and `\'` are special.
        let mut out = String::with_capacity(inner.len());
        let mut chars = inner.chars();
        while let Some(c) = chars.next() {
            if c != '\\' {
                out.push(c);
                continue;
            }
            match chars.next() {
                Some(esc @ ('\\' | '\'')) => out.push(esc),
                Some(other) => {
                    out.push('\\');
                    out.push(other);
                }
                None => out.push('\\'),
            }
        }
        return Some(out);
    }
    if let Some(inner) = trimmed.strip_prefix('"').and_then(|s| s.strip_suffix('"')) {
        let mut out = String::with_capacity(inner.len());
        let mut chars = inner.chars();
        while let Some(c) = chars.next() {
            if c == '\\' {
                match chars.next() {
                    Some(esc @ ('\\' | '"' | '$' | '@' | '%')) => out.push(esc),
                    Some('n') => out.push('\n'),
                    Some('t') => out.push('\t'),
                    Some(other) => {
                        out.push('\\');
                        out.push(other);
                    }
                    None => out.push('\\'),
                }
            } else if matches!(c, '$' | '@' | '%') {
                // An unescaped interpolation trigger needs a runtime value.
                return None;
            } else {
                out.push(c);
            }
        }
        return Some(out);
    }
    if trimmed.contains(['$', '@', '%', '{']) {
        return None;
    }
    Some(trimmed.to_string())
}

fn parse_require_expr<'a>(input: &'a str, rest: &'a str) -> PResult<'a, Expr> {
    // `require(EXPR)` takes the parenthesized expression as its operand,
    // as `require (EXPR)` does (#22962).
    let mut rest = if rest.starts_with('(') {
        rest
    } else {
        ws1(rest)?.0
    };
    let mut dist_selectors = String::new();
    let (r_target, target_raw) =
        if let Ok((r_mod, mod_name)) = crate::parser::stmt::parse_sub_name_pub(rest) {
            let (bare_name, name_selectors) = split_dist_selectors_from_name(&mod_name);
            let (after_selectors, trailing_selectors) = parse_require_dist_selectors(r_mod);
            // A parenthesized selector is consumed but contributes no literal
            // (its value is an arbitrary expression), so test what was consumed
            // rather than what came back.
            if r_mod.starts_with(":file(")
                || !name_selectors.is_empty()
                || after_selectors.len() != r_mod.len()
                || matches!(
                    bare_name,
                    "Q" | "q" | "qq" | "qw" | "qqw" | "qx" | "qqx" | "m" | "s" | "rx" | "tr" | "y"
                )
            {
                dist_selectors = format!("{name_selectors}{trailing_selectors}");
                (
                    after_selectors,
                    Expr::Literal(crate::ast::Literal::package(Symbol::intern(
                        &normalize_raku_identifier(bare_name),
                    ))),
                )
            } else {
                let (r_term, term) = term_expr(rest)?;
                // A user `sub term:<Foo::Bar>` shadows the bareword as a term,
                // but `require`'s operand is a module name (IP::Addr's
                // `sub term:<IP::Addr> () { once require IP::Addr }`).
                let shadowed = matches!(
                    &term,
                    Expr::Call { name, args, .. }
                        if args.is_empty() && name.resolve() == format!("term:<{mod_name}>")
                );
                if shadowed {
                    (
                        r_mod,
                        Expr::Literal(crate::ast::Literal::package(Symbol::intern(
                            &normalize_raku_identifier(bare_name),
                        ))),
                    )
                } else {
                    (r_term, term)
                }
            }
        } else {
            term_expr(rest)?
        };
    // The operand is a module name whether or not the unit keeps the term's
    // shape (an import makes a bareword a `ParsedExpr::ImportedTerm`).
    let target_raw = match target_raw {
        Expr::Spelled(spelled) if matches!(spelled.expr, Expr::BareWord(_)) => spelled.expr,
        Expr::Ast(node) => match *node {
            crate::ast::parsed::ParsedExpr::ImportedTerm(name) => Expr::BareWord(name),
            node => Expr::Ast(Box::new(node)),
        },
        other => other,
    };
    let module_name_for_parse = match &target_raw {
        Expr::BareWord(name) => Some(name.clone()),
        Expr::Literal(v) => match v.view() {
            crate::ast::LitView::Package(name) => Some(name.resolve()),
            crate::ast::LitView::Str(name) => Some(name.to_string()),
            _ => None,
        },
        _ => None,
    };
    let target = if let Expr::BareWord(name) = target_raw {
        Expr::Literal(crate::ast::Literal::package(Symbol::intern(&name)))
    } else {
        target_raw
    };
    rest = r_target;

    let mut args = vec![target];
    if !dist_selectors.is_empty() {
        args.push(Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(
                "__mutsu_require_dist_selectors".to_string(),
            ))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::str(dist_selectors))),
            form: Default::default(),
        });
    }

    match module_name_for_parse {
        Some(module_name) => {
            let is_path_like = module_name.ends_with(".rakumod")
                || module_name.ends_with(".pm6")
                || module_name.contains('/')
                || module_name.contains('\\');
            if is_path_like {
                // A `require "path/to/File.rakumod"` is resolved at run time
                // only; the parser cannot harvest its type names.
                crate::parser::stmt::simple::note_type_index_incomplete();
            } else {
                crate::parser::stmt::simple::register_module_exports(&module_name);
                // Rakudo declares the target as a stub package while it parses
                // the statement, so the bare name is a type from here on even
                // when the load later fails (see `compiler/require_stubs.rs`).
                crate::parser::stmt::simple::register_user_type(&module_name);
            }
        }
        // `require ::($computed)` names a module only at run time, so the
        // parse-time type index cannot cover what it brings in.
        None => crate::parser::stmt::simple::note_type_index_incomplete(),
    }

    let (r_ws, _) = ws(rest)?;
    rest = r_ws;
    if let Some(after_file) = rest.strip_prefix(":file(") {
        let (r, _) = ws(after_file)?;
        let (r, file_expr) = expression(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        args.push(Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(
                "__mutsu_require_file".to_string(),
            ))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(file_expr),
            form: Default::default(),
        });
        rest = r;
    }

    loop {
        let ws_start = rest;
        let (r, _) = ws(rest)?;
        let consumed = &ws_start[..ws_start.len().saturating_sub(r.len())];
        if consumed.contains('\n') {
            rest = r;
            break;
        }
        rest = r;
        if is_require_terminator(rest) {
            break;
        }
        if rest.starts_with('<') {
            let (r, import_expr) = crate::parser::primary::primary(rest)?;
            args.push(import_expr);
            rest = r;
            continue;
        }
        let (r, import_expr) = parse_listop_arg(rest)?;
        args.push(import_expr);
        rest = r;
    }

    Ok((rest, make_call_expr("require".to_string(), input, args)))
}

pub fn identifier_or_call(input: &str) -> PResult<'_, Expr> {
    if let Some(rest) = input.strip_prefix("self") {
        crate::parser::primary::container::refuse_adverb_of_term("self", rest)?;
    }
    // `parse_raku_ident` deliberately diagnoses a trailing `::` without an
    // identifier.  Recognize the one legal parenthesized continuation first:
    // a bare package-qualified symbolic dereference (`MY::("$x")`).
    if let Ok((at_dynamic, head)) =
        crate::parser::primary::var::parse_qualified_ident_prefix_with_hyphens(input)
        && let Some(after_paren) = at_dynamic.strip_prefix("::(")
    {
        let (rest, key_expr) = expression(after_paren)?;
        let (rest, _) = ws(rest)?;
        let (rest, _) = parse_char(rest, ')')?;
        let key = key_expr.clone();
        let combined = Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(format!("{head}::")))),
            op: crate::token_kind::TokenKind::Tilde,
            right: Box::new(key_expr),
            form: Default::default(),
        };
        let (after, combined) =
            crate::parser::primary::var::parse_symbolic_deref_segments(rest, combined)?;
        let deref = Expr::SymbolicDeref {
            sigil: String::new(),
            expr: Box::new(combined),
        };
        // A lookup with no further `::(…)` / `::name` segments keeps its
        // package and key apart for RakuAST.
        if after.len() == rest.len() {
            return Ok((
                after,
                Expr::spelled(deref, || crate::ast::spelled::Spelling::PackageIndirect {
                    package: head.into(),
                    key: Box::new(key),
                }),
            ));
        }
        return Ok((after, deref));
    }
    let (rest, name) = crate::parser::stmt::parse_raku_ident(input)?;
    let mut name = normalize_raku_identifier(name);
    // L10N slang vocabulary: a localized spelling of a core routine / term /
    // enum value (`言う` for `say` under `L10N::JA`) is an additional name for
    // it, so translate it back to the canonical name here — the bareword term
    // production — and let everything downstream see the ordinary Raku name.
    //
    // A *replaced* keyword needs the same translation here, not only at the
    // `keyword()` seam: this production recognizes `try`/`do`/`gather`/`if`/
    // `for`/`last`/`redo`/... by matching the parsed identifier against a fixed
    // string below, so a localized spelling would otherwise fall through to a
    // bare word. `试试 { 10 / 2 }` (`stmt-prefix-try` under `L10N::ZH`) read as
    // `BareWord("试试")` instead of as a `try` block for exactly that reason.
    // The ASCII spelling keeps working here even where the vocabulary replaces
    // it — over-accepting, which cannot mis-parse a program rakudo accepts.
    if let Some(canonical) = crate::parser::stmt::simple::l10n_alias(&name)
        .or_else(|| crate::parser::stmt::simple::l10n_canonical_keyword(&name))
    {
        name = canonical;
    }
    // A slang's `identifier` / `name` token (Slangify's Piersing fixture) may
    // read a longer bareword name (`pass? "..."`): it runs on the slang host.
    let rest = crate::parser::stmt::simple::extend_slang_name(
        crate::parser::stmt::simple::NameSite::Term,
        input,
        &mut name,
        rest,
    )?;

    // C++ constructor syntax: `new TypeName` (indirect object notation) is
    // unsupported in Raku — `Foo.new` must be used instead. Detect `new`
    // followed by whitespace and an uppercase-initial bareword type name and
    // reject with X::Obsolete (matching rakudo). Restricting to an uppercase
    // initial keeps operator/keyword words (all lowercase: `new and`, `new if`)
    // and `new(...)` / `newFoo` from triggering.
    if name == "new" && rest.starts_with([' ', '\t']) {
        let after = rest.trim_start_matches([' ', '\t']);
        if after.chars().next().is_some_and(char::is_uppercase)
            && let Ok((tail, _typename)) = crate::parser::stmt::parse_raku_ident(after)
            // `new Foo: args` is the valid colon-invocant method call (== Foo.new(args));
            // only the bare `new Foo` / `new Foo(...)` indirect form is C++ syntax.
            && (!tail.starts_with(':') || tail.starts_with("::"))
        {
            return Err(PError::obsolete_at(
                "C++ constructor syntax",
                "method call syntax",
                tail,
            ));
        }
    }

    // A statement-control keyword immediately followed by `(...) { ... }` (no
    // whitespace before the parens) is a `keyword()`-as-function mistake
    // (`if() {}`, `with() {}`). Raku rejects this with an X::Comp::Group whose
    // first sorrow is X::Syntax::KeywordAsFunction. Without a trailing block
    // (`loop(5)`) Raku instead reports an undeclared routine, so we only flag
    // the block form here. A sub of that name is called: `if with(1) { ... }`.
    if rest.starts_with('(')
        && matches!(
            name.as_str(),
            "if" | "unless"
                | "while"
                | "until"
                | "for"
                | "given"
                | "when"
                | "with"
                | "without"
                | "loop"
        )
        && parens_then_block(rest)
        && !crate::parser::stmt::simple::is_user_declared_sub(&name)
    {
        return Err(keyword_as_function_error(&name));
    }

    // If the identifier is followed by `=>` (fat arrow), treat it as a pair
    // key regardless of whether it would otherwise be a declarator keyword.
    // e.g., `(my => 1)`, `(sub => 1)`, `(class => 1)` are all valid pairs.
    {
        if rest.quotes_word_before() {
            let (r, _) = ws(rest)?;
            let after = r.after_fat_arrow().unwrap_or(r);
            crate::parser::fat_arrow::require_value(rest)?;
            let (r2, _) = ws(after)?;
            let value_start = r2;
            let (r2, mut value) = quoted_pair_value(r2)?;
            // Wrap WhateverCode in the pair value (e.g. `foo => |*` should have
            // a WhateverCode as the value, not slip(Whatever)).
            if should_wrap_whatevercode(&value) {
                let source = crate::parser::expr::consumed_span(value_start, r2)
                    .map(str::trim)
                    .filter(|t| !t.is_empty())
                    .map(str::to_string);
                value = Expr::WhateverCurry(Box::new(value), source);
            }
            // A qualified name (`Bool::True`, `Foo::Bar`) is NOT autoquoted — it
            // is evaluated to its value, so `Bool::True => "a"` has the Bool
            // *value* as its (positional) key, matching raku.
            if name.contains("::") {
                return Ok((
                    r2,
                    Expr::PositionalPair(Box::new(Expr::Binary {
                        left: Box::new(Expr::BareWord(name)),
                        op: crate::token_kind::TokenKind::FatArrow,
                        right: Box::new(value),
                        form: Default::default(),
                    })),
                ));
            }
            return Ok((
                r2,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(value),
                    form: Default::default(),
                },
            ));
        }
    }

    // `self` is a term of the grammar: a routine of the name is reached with
    // parentheses only.
    if name == "self" && !rest.starts_with('(') {
        return Ok((rest, Expr::BareWord(name)));
    }

    // `do-1` subtracts from a routine `do`.
    if super::lone_keyword::is_minuend(&name, rest) {
        return Ok((rest, Expr::BareWord(name)));
    }
    super::lone_keyword::refuse(&name, input, rest)?;
    // `try for 1`: what the statement after the prefix misses.
    if matches!(
        name.as_str(),
        "try" | "gather" | "quietly" | "sink" | "start" | "once"
    ) && rest.starts_with(char::is_whitespace)
        && let (statement, _) = ws(rest)?
        && starts_with_control_statement(statement)
        && let Err(refusal) = crate::parser::stmt::statement_pub(statement)
        && refusal.is_fatal()
    {
        return Err(refusal);
    }

    // Try to extend the identifier with colon-pair adverbs (e.g. meow:foo<bar>)
    // if the extended name matches a known user-defined sub.
    let rest = if let Some((extended_rest, extended_name)) =
        crate::parser::stmt::parse_extended_sub_name(input, rest, false)
        && crate::parser::stmt::simple::is_user_declared_sub(&extended_name)
    {
        name = extended_name;
        extended_rest
    } else if let Some((extended_rest, extended_name)) =
        crate::parser::stmt::declared_paren_name(&name, input, rest)
    {
        // `a:x()` calls `sub a:x() { }`, whose name is `a:x<>` (#23068).
        name = extended_name;
        extended_rest
    } else {
        rest
    };

    // `undef` as a value is obsolete Perl 5 syntax. A following `(` makes it a
    // routine call instead (e.g. `sub undef {}; undef()`), so only flag the
    // bare-term use.
    if name == "undef" && !rest.starts_with('(') {
        let verb = rest.trim_start_matches([' ', '\t']);
        if verb.len() < rest.len()
            && verb.starts_with(['$', '@', '%', '&'])
            && !verb.starts_with("&&")
        {
            return Err(PError::obsolete_at(
                "undef as a verb",
                "undefine() or assignment of Nil",
                rest,
            ));
        }
        return Err(PError::obsolete_at(
            "undef as a value",
            "something more specific: an undefined type object such as Any or Int, \
             :!defined as a matcher, Any:U as a type constraint, Nil as the absence of \
             an expected value or fail() as a failure return ",
            rest,
        ));
    }

    // A statement-prefix word that names an in-scope sigilless term, with no
    // whitespace after it, is that term (#19364).
    if crate::parser::stmt::simple::is_statement_prefix_word(&name)
        && super::predicates::declared_term_shadows_prefix(&name, rest)
    {
        return Ok((rest, Expr::BareWord(name)));
    }

    // Handle special expression keywords before qualified name resolution
    if let Some(call) = super::lone_keyword::as_operand(&name, input, rest) {
        return Ok(call);
    }
    match name.as_str() {
        "infix" | "prefix" | "postfix" | "circumfix" | "postcircumfix" | "trait_mod" => {
            // `infix:(...)` adverbs the operator declarator with a signature
            // literal, which is illegal -> X::Syntax::Adverb ("You can't adverb
            // :(...)"). Operator names use `:<...>`/`:sym<...>`, never `:(...)`.
            if rest.starts_with(":(") {
                let adverb_text =
                    balanced_paren_text(&rest[1..]).unwrap_or_else(|| "(...)".to_string());
                return Err(PError::fatal(format!(
                    "X::Syntax::Adverb: You can't adverb :{}",
                    adverb_text
                )));
            }
            // infix:<OP>(args) — operator reference
            if rest.starts_with(":<") || rest.starts_with(":<<") {
                let r = &rest[1..]; // skip ':'
                let (delim_start, delim_end) = if r.starts_with("<<") {
                    ("<<", ">>")
                } else {
                    ("<", ">")
                };
                let r = &r[delim_start.len()..];
                if let Some(end_pos) = find_unescaped(r, delim_end) {
                    let op_name = crate::parser::stmt::sub::unescape_operator_symbol(&r[..end_pos]);
                    let name_rest = &r[end_pos + delim_end.len()..];
                    let full_name = Symbol::intern(&format!("{}:<{}>", name, op_name));
                    // Check if followed by (args)
                    let (r, _) = ws(name_rest)?;
                    if let Some(r) = r.strip_prefix('(') {
                        let (r, _) = ws(r)?;
                        if let Some(r) = r.strip_prefix(')') {
                            return Ok((
                                r,
                                Expr::Call {
                                    name: full_name,
                                    args: vec![],
                                    listop: false,
                                },
                            ));
                        }
                        let (r, args) = crate::parser::primary::parse_call_arg_list(r)?;
                        let (r, _) = ws(r)?;
                        let Some(r) = r.strip_prefix(')') else {
                            return Err(PError::expected("')'"));
                        };
                        return Ok((
                            r,
                            Expr::Call {
                                name: full_name,
                                args,
                                listop: false,
                            },
                        ));
                    }
                    return operator_term_call(name_rest, input, full_name);
                }
            }
            // infix:['OP'](args) / infix:«OP»(args) — operator reference via
            // the square-bracket / French-quote adverb-value forms (compile-time
            // string lookup), e.g. `infix:['+'](2,3)`. `parse_adverb_value_pub`
            // canonicalizes both bracket forms to the same `<OP>` shape the
            // `:<...>` branch above already understands.
            if (rest.starts_with(":[") || rest.starts_with(":\u{00AB}"))
                && let Some((canonical, r)) =
                    crate::parser::primary::var::parse_adverb_value_pub(&rest[1..])
                // A value the parser left for BEGIN-time evaluation
                // (`infix:«$op»`) is not a compile-time string lookup: it names
                // the operator dynamically and is handled by the `&infix:«$op»`
                // symbolic-deref branch. Fall through rather than interning a
                // Symbol around the unevaluated spelling.
                && !crate::adverb_name::needs_interp(&canonical)
            {
                let op_name = canonical
                    .strip_prefix('<')
                    .and_then(|s| s.strip_suffix('>'))
                    .unwrap_or(&canonical);
                let full_name = Symbol::intern(&format!("{}:<{}>", name, op_name));
                let (spaced, _) = ws(r)?;
                if let Some(r) = spaced.strip_prefix('(') {
                    let (r, _) = ws(r)?;
                    if let Some(r) = r.strip_prefix(')') {
                        return Ok((
                            r,
                            Expr::Call {
                                name: full_name,
                                args: vec![],
                                listop: false,
                            },
                        ));
                    }
                    let (r, args) = crate::parser::primary::parse_call_arg_list(r)?;
                    let (r, _) = ws(r)?;
                    let Some(r) = r.strip_prefix(')') else {
                        return Err(PError::expected("')'"));
                    };
                    return Ok((
                        r,
                        Expr::Call {
                            name: full_name,
                            args,
                            listop: false,
                        },
                    ));
                }
                return operator_term_call(r, input, full_name);
            }
        }
        // `(react { })` / `my $r = react { ... }`: the statement prefix in
        // term position, its value the statement's (Nil).
        "react"
            if ws(rest).is_ok_and(|(r, _)| r.starts_with('{'))
                && !crate::parser::stmt::simple::is_user_declared_sub("react") =>
        {
            if let Ok((r, stmt)) = crate::parser::stmt::control::react_block(input) {
                return Ok((
                    r,
                    Expr::spelled(Expr::DoStmt(Box::new(stmt)), || Spelling::BareStatement),
                ));
            }
        }
        // `(react for 1 { })`: the prefix over a loop or other control
        // statement, as `do for` (#22962).
        "react"
            if ws1(rest).is_ok_and(|(r, _)| starts_with_control_statement(r))
                && !crate::parser::stmt::simple::is_user_declared_sub("react") =>
        {
            let (r, _) = ws(rest)?;
            let (r_after, stmt) = crate::parser::stmt::statement_pub(r)?;
            let r_after = restore_statement_terminator(r, r_after);
            return Ok((
                r_after,
                Expr::spelled(
                    Expr::DoStmt(Box::new(Stmt::React {
                        body: vec![stmt],
                        blorst: true,
                    })),
                    || Spelling::BareStatement,
                ),
            ));
        }
        // `my $a = react 1`: the prefix over an expression (#22962).
        "react"
            if ws1(rest)
                .is_ok_and(|(r, _)| !r.starts_with(['{', ';', ')', '}']) && !r.is_empty())
                && !crate::parser::stmt::simple::is_user_declared_sub("react") =>
        {
            let (r, _) = ws(rest)?;
            let (r_after, expr) = crate::parser::expr::expression(r)?;
            return Ok((
                r_after,
                Expr::spelled(
                    Expr::DoStmt(Box::new(Stmt::React {
                        body: vec![Stmt::Expr(expr)],
                        blorst: true,
                    })),
                    || Spelling::BareStatement,
                ),
            ));
        }
        // A statement prefix takes a statement, `use`, `no` and `need` among
        // them: those act on the enclosing scope and answer `Nil`.
        "try" | "quietly" | "eager" | "lazy" | "hyper" | "race" | "sink"
            if super::predicates::starts_scope_statement(rest) =>
        {
            let (r, _) = ws(rest)?;
            let (r_after, stmt) = crate::parser::stmt::statement_pub(r)?;
            return Ok((
                restore_statement_terminator(r, r_after),
                Expr::spelled(Expr::DoStmt(Box::new(stmt)), || Spelling::BareStatement),
            ));
        }
        "try" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            if r.starts_with('{') {
                let (r, body) = parse_prefix_block(r)?;
                return Ok((r, Expr::Try { body, catch: None }));
            }
            // `try` accepts a statement. Keep `react` in statement position so
            // its body remains a `Stmt::React` for the lexical `whenever`
            // scope check; parsing it as an expression loses that enclosure.
            if keyword("react", r).is_some()
                && let Ok((r, stmt)) = crate::parser::stmt::control::react_stmt(r)
            {
                return Ok((
                    r,
                    Expr::spelled(
                        Expr::Try {
                            body: vec![stmt],
                            catch: None,
                        },
                        || Spelling::BareStatement,
                    ),
                ));
            }
            // try STMT — wrap the following statement in try.
            // Check if it's a binding statement ($a := expr) which the
            // expression parser can't handle. Only try assign_stmt when
            // the input looks like a binding (contains := before ;).
            if looks_like_binding(r)
                && let Ok((r, stmt)) = crate::parser::stmt::assign_stmt(r)
            {
                return Ok((
                    r,
                    Expr::spelled(
                        Expr::Try {
                            body: vec![stmt],
                            catch: None,
                        },
                        || Spelling::BareStatement,
                    ),
                ));
            }
            // `try` takes a statement, so a trailing modifier (`try foo if $c`,
            // `try foo for @x`) binds inside it, as in raku. The statement is
            // an expression here because a full statement parse would also
            // swallow the terminator. It is the whole comma list
            // (`say try 1, 2` says `(1 2)`); `try(...)` written without a
            // blank covers only its parentheses.
            let (r, expr) = if rest.starts_with('(') {
                expression(r)?
            } else {
                crate::parser::stmt::assign::parse_comma_or_expr(r)?
            };
            // `try retry { ... }`: the statement after `try` may be a call to a
            // post-declared routine taking a block (Pakku).
            let (r, expr) = match ws(r).ok().and_then(|(r_ws, _)| {
                crate::parser::stmt::simple_expr_stmt::bareword_block_call_expr(input, &expr, r_ws)
                    .filter(|_| !r[..r.len() - r_ws.len()].contains(['\n', '\r']))
            }) {
                Some(call) => call,
                None => (r, expr),
            };
            // Only a same-line modifier: `try f;` then `if ...` on the next
            // line is two statements.
            let same_line = ws(r)
                .map(|(r_ws, _)| {
                    !r[..r.len() - r_ws.len()].contains(['\n', '\r'])
                        && crate::parser::stmt::modifier::leading_modifier_keyword(r_ws).is_some()
                })
                .unwrap_or(false);
            let (r, stmt) = if same_line {
                crate::parser::stmt::modifier::parse_statement_modifier(r, Stmt::Expr(expr))?
            } else {
                (r, Stmt::Expr(expr))
            };
            return Ok((
                r,
                Expr::spelled(
                    Expr::Try {
                        body: vec![stmt],
                        catch: None,
                    },
                    || Spelling::BareStatement,
                ),
            ));
        }
        // `do(...)` with the paren glued on is a call of a routine named `do`
        // (a `&do` parameter or lexical), not the statement prefix: rakudo's
        // keyword boundary rejects a directly following `(`.
        "do" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            if r.starts_with('{') {
                let opens = opens_statement(input);
                let (r, body) = parse_prefix_block(r)?;
                let (r_ws, _) = ws(r)?;
                // A `}` that ends its line ends the statement, so a loop
                // keyword on a later line opens a new one; only the same-line
                // spelling is the Perl 5 `do BLOCK while ...` idiom.
                let skipped = &r[..r.len() - r_ws.len()];
                // Only a `do` that opens its statement is the idiom: rakudo
                // takes `my $x = do { 1 } for 1` as the modifier (#22962).
                if !skipped.contains('\n') && opens {
                    for kw in &["while", "until", "for", "given"] {
                        if keyword(kw, r_ws).is_some() {
                            return Err(PError::obsolete_at(
                                &format!("do...{kw}"),
                                "repeat...while or repeat...until",
                                end_of_modified(r)?,
                            ));
                        }
                    }
                }
                // The one site that parses the `do` keyword's own braces, and
                // so the one that mints a value-position node which really is
                // a Raku block — `let`/`temp` inside it resolve here, not at
                // the enclosing block (GH-7635).
                return Ok((
                    r,
                    Expr::DoBlock {
                        body,
                        label: None,
                        origin: crate::ast::DoBlockOrigin::SourceBlock,
                    },
                ));
            }
            // do if/unless/given/for/while — wrap the control flow statement
            {
                // `do if 1 { } <=> 1`: the conditional alone, so an infix
                // after its block applies to the `do` (#22962).
                let control = |r| {
                    if keyword("if", r).is_some() {
                        crate::parser::stmt::if_stmt_pub(r)
                    } else if keyword("unless", r).is_some() {
                        crate::parser::stmt::unless_stmt_pub(r)
                    } else {
                        crate::parser::stmt::statement_pub(r)
                    }
                };
                if starts_with_control_statement(r)
                    && let Some((r_after, stmt)) = control_statement_term(r, control(r))?
                {
                    let r_after = restore_statement_terminator(r, r_after);
                    return Ok((
                        r_after,
                        Expr::spelled(Expr::DoStmt(Box::new(stmt)), || Spelling::BareStatement),
                    ));
                }
            }
            // do STMT — wrap an assignment or other statement
            if let Ok((r_after, stmt)) = crate::parser::stmt::statement_pub(r) {
                let r_after = restore_statement_terminator(r, r_after);
                // A modifier the statement parser left unparsed because a
                // block follows its list: `given do 1 for 1 { .say }`, where
                // the `{` is the `given` block (as for `gather` below).
                if ws(r_after).is_ok_and(|(after, _)| {
                    crate::parser::stmt::modifier::leading_modifier_keyword(after).is_some()
                }) && let Ok((r_expr, expr)) =
                    crate::parser::stmt::assign::parse_comma_or_expr(r)
                    && let Ok((r_mod, Ok(stmt))) =
                        crate::parser::stmt::modifier::prefix_operand_statement(r, r_expr, expr)
                {
                    return Ok((
                        r_mod,
                        Expr::spelled(Expr::DoStmt(Box::new(stmt)), || Spelling::BareStatement),
                    ));
                }
                return Ok((
                    r_after,
                    Expr::spelled(Expr::DoStmt(Box::new(stmt)), || Spelling::BareStatement),
                ));
            }
            // do EXPR — just evaluate the expression
            let (r, expr) = expression(r)?;
            return Ok((r, expr));
        }
        "if" if !super::lone_keyword::names_declared_routine(&name, input) => {
            // One-pass parsing rule: `if` is a control keyword only when followed by whitespace.
            // This allows user-defined `sub if` to be called as `if()` / `if;`.
            if ws1(rest).is_ok() && !rest.trim_start().is_empty() {
                let (r, stmt) = crate::parser::stmt::if_stmt_pub(input)?;
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "unless" if !super::lone_keyword::names_declared_routine(&name, input) => {
            if ws1(rest).is_ok() && !rest.trim_start().is_empty() {
                let (r, stmt) = crate::parser::stmt::unless_stmt_pub(input)?;
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "for" if !super::lone_keyword::names_declared_routine(&name, input) => {
            if let Ok((r, stmt)) = crate::parser::stmt::for_stmt_pub(input) {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        // `(with $x { ... })` / `(given $x { ... })` are statements used as expressions,
        // exactly like `(for ...)` above. The `ws1` guard keeps a user-defined `sub with`
        // callable as `with()`.
        "with" | "without" if !super::lone_keyword::names_declared_routine(&name, input) => {
            if ws1(rest).is_ok()
                && let Some((r, stmt)) =
                    control_statement_term(input, crate::parser::stmt::with_stmt_pub(input))?
            {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "given" if !super::lone_keyword::names_declared_routine(&name, input) => {
            if ws1(rest).is_ok()
                && let Some((r, stmt)) =
                    control_statement_term(input, crate::parser::stmt::given_stmt_pub(input))?
            {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        // `when COND { ... }` / `default { ... }` used as a TERM. Raku's `(...)`
        // holds a semilist of statements, so a control clause is legal there:
        // `$_ == 42 and (default { "b".say; 43 })` (control.rakudoc) runs the
        // block and then unwinds the enclosing topicalizer via `succeed`,
        // exactly like the statement form. The `ws1` guard keeps a user-defined
        // `sub when` callable as `when()`; `default` additionally requires its
        // block, since a bare `default` is a common routine/named-argument name.
        "when" if !super::lone_keyword::names_declared_routine(&name, input) => {
            if ws1(rest).is_ok()
                && let Some((r, stmt)) =
                    control_statement_term(input, crate::parser::stmt::when_stmt_pub(input))?
            {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        // `(whenever $supply { ... }).close`: the statement as a term is its
        // `Tap` (#22962).
        "whenever" => {
            if ws1(rest).is_ok()
                && let Ok((r, stmt)) = crate::parser::stmt::control::whenever_stmt(input)
            {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "default" if super::lone_keyword::statement_may_start(input) => {
            let after = rest.trim_start();
            if after.starts_with('{')
                && let Ok((r, stmt)) = crate::parser::stmt::default_stmt_pub(input)
            {
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "while" if !rest.starts_with('(') => {
            if let Ok((r, mut stmt)) = crate::parser::stmt::while_stmt_pub(input) {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                mark_bare_term(&mut stmt);
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "until" if !rest.starts_with('(') => {
            if let Ok((r, mut stmt)) = crate::parser::stmt::until_stmt_pub(input) {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                mark_bare_term(&mut stmt);
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "loop" if !rest.starts_with('(') => {
            if let Ok((r, mut stmt)) = crate::parser::stmt::loop_stmt_pub(input) {
                super::lone_keyword::refuse_statement_as_term(&name, input)?;
                mark_bare_term(&mut stmt);
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "repeat" if super::lone_keyword::statement_may_start(input) => {
            if let Ok((r, mut stmt)) = crate::parser::stmt::repeat_stmt_pub(input) {
                mark_bare_term(&mut stmt);
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        // `let`/`temp` used as a TERM. They are statement prefixes over an
        // assignment, and the value of the assignment is the value of the term,
        // so one stands wherever a term may — including as an ARGUMENT:
        // `MapIterator.new(THIS, 'push', let %!record .= push: @values)`
        // (Data::Record::Map, #7954). Only the parenthesized form `(let $x = 5)`
        // had a branch (`container/paren.rs`), which demands the `)` immediately
        // after, so an argument-position one was not a term in any reading.
        // The `ws1` guard keeps a user-defined `sub let` callable as `let()`.
        "let" | "temp" => {
            if ws1(rest).is_ok() {
                let parsed = if name == "let" {
                    crate::parser::stmt::let_stmt_pub(input)
                } else {
                    crate::parser::stmt::temp_stmt_pub(input)
                };
                if let Ok((r, stmt)) = parsed {
                    // The statement parser swallows the terminator; put it back,
                    // or the enclosing listop keeps reading its argument list
                    // across the `;` (`undefine temp $b; say 2` became
                    // `undefine(temp $b say 2)`). Same reason the `do` arm does it.
                    let r = restore_statement_terminator(input, r);
                    return Ok((r, Expr::DoStmt(Box::new(stmt))));
                }
            }
        }
        // `has $.v but True`: the declaration is the leading operand.
        "has" | "HAS" if crate::parser::stmt::has_term_at_pub(input) => {
            let (r, stmt) = crate::parser::stmt::has_decl_pub(input)?;
            // The declaration reads the space after its last trait. Give it
            // back: `has $.x is index [1]` has no subscript.
            let consumed = input[..input.len() - r.len()].trim_end().len();
            return Ok((&input[consumed..], Expr::DoStmt(Box::new(stmt))));
        }
        "my" | "our" | "state" => {
            // my/our/state declaration in expression context
            // e.g., (my $x = 5) or (state $x = 3)
            match crate::parser::stmt::my_decl_expr_pub(input) {
                Ok((r, stmt)) => {
                    // The declaration reads the space after its name. Give it
                    // back: `my $x < 1` compares, `my $x<1>` subscripts.
                    // The rest after a heredoc is no part of `input`.
                    let r = match crate::parser::expr::consumed_span(input, r) {
                        Some(consumed) => &input[consumed.trim_end().len()..],
                        None => r,
                    };
                    return Ok((r, Expr::DoStmt(Box::new(stmt))));
                }
                Err(err) if err.is_fatal() => return Err(err),
                Err(decl_err) => {
                    // `my grammar { ... }` / `my class { ... }` / `my role { ... }`:
                    // an *anonymous* lexical package declarator used as an
                    // expression (e.g. `my grammar { ... }.parse: $s`). The named
                    // declarator parser above can't parse the no-name form, so
                    // delegate to the anonymous-package expression parsers on the
                    // text after the `my`/`our`/`state` keyword.
                    if let Some(after_kw) = keyword("my", input)
                        .or_else(|| keyword("our", input))
                        .or_else(|| keyword("state", input))
                        && let Ok((after_kw, _)) = ws1(after_kw)
                    {
                        let is_my = keyword("my", input).is_some();
                        if let Ok(res) = anon_grammar_expr(after_kw)
                            .or_else(|_| anon_class_expr_scoped(after_kw, is_my, true))
                            .or_else(|_| anon_role_expr_scoped(after_kw, is_my))
                        {
                            return Ok(res);
                        }
                        // `my method (...) { ... }` / `my method { ... }` used as
                        // a TERM (`$obj.&(my method (List:D:) { ... })`), and the
                        // `my submethod` spelling of both. The named-declarator
                        // parser cannot parse the no-name form, so fall through to
                        // the anonymous-method term parser the bare `method` arm
                        // below uses.
                        if let Some((after_method, declarator)) =
                            anon_method_declarator_keyword(after_kw)
                            && let Ok((r_ws, _)) = ws(after_method)
                        {
                            if r_ws.starts_with('(')
                                && let Ok(res) = parse_anon_method_with_params(r_ws, declarator)
                            {
                                return Ok(res);
                            }
                            if r_ws.starts_with('{')
                                && let Ok((r, body)) = parse_block_body_routine(r_ws)
                            {
                                return Ok((r, make_anon_method(body, declarator)));
                            }
                        }
                    }
                    // No anonymous form fits either. A declaration that got
                    // past its own `my $x` before failing (`(my $a = 42 *)`)
                    // reports THAT failure, not a bare "expected term" at the
                    // keyword, so the caller can diagnose the missing operand.
                    if decl_err
                        .remaining_len
                        .is_some_and(|remaining| remaining + 4 < input.len())
                    {
                        return Err(decl_err);
                    }
                }
            }
        }
        "constant" => {
            // constant declaration in expression context
            if let Ok((r, stmt)) = crate::parser::stmt::constant_decl_pub(input) {
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "enum" => {
            // enum in expression context: enum < ... > or enum :: < ... >
            if let Ok((r, stmt)) = crate::parser::stmt::decl::enum_decl(input) {
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "subset" => {
            // Inline anonymous/named subset used as a TERM (an expression that
            // yields the subset's type object), e.g.
            // `$x ~~ (subset :: where Int|Str)`. The statement dispatcher handles
            // a leading `subset` declaration before expression parsing, so this
            // arm is only reached in genuine term position.
            if let Ok((r, expr)) = crate::parser::stmt::decl::inline_subset_term(rest) {
                return Ok((r, expr));
            }
        }
        "anon" => {
            // anon enum < ... > in expression context
            if let Ok((r, stmt)) = crate::parser::stmt::decl::anon_enum_decl(input) {
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
            // anon method (...) { ... } in expression context
            let (r_ws, _) = ws(rest)?;
            crate::parser::stmt::decl::refuse_anon_variable(r_ws)?;
            // `anon token a { a }`: the anonymous regex term (#22962).
            if ["token", "regex", "rule"]
                .iter()
                .any(|kw| keyword(kw, r_ws).is_some())
            {
                let (after, word) = crate::parser::stmt::ident_pub(r_ws)?;
                if let Some(term) = anon_regex_term(r_ws, &word, after)? {
                    return Ok(term);
                }
                return crate::parser::useless_has::unnoted(|| identifier_or_call(r_ws));
            }
            // `anon subset NAME of T where ...`: the subset's type object,
            // named but installed nowhere.
            if let Some(after) = keyword("subset", r_ws)
                && let Ok((r, expr)) = crate::parser::stmt::decl::anon_subset_term(after)
            {
                return Ok((r, expr));
            }
            // anon class/role/grammar { ... } in expression context. The
            // anonymous-package expression parsers (also used for `my class { }`)
            // build the type object as a value; `anon` just means it is not
            // installed in the namespace, which the `{...}` form already is.
            // Without this `anon class { ... }` fell through and `anon` was parsed
            // as a BareWord, leaving `sub`/`class` as a separate declaration.
            if let Ok((r, mut expr)) = grammar_expr(r_ws, false)
                .or_else(|_| anon_class_expr_scoped(r_ws, false, false))
                .or_else(|_| anon_role_expr(r_ws))
            {
                // A NAMED `anon class Foo { ... }` keeps its name (`.^name`,
                // gist `(Foo)`) but installs no symbol anywhere — not the
                // enclosing scope, not the current package's stash. Marks the
                // declaration `anon` (`marks.anon`) and mangles its registry name so
                // no env/alias/stash write it triggers is bareword-reachable.
                // See `mark_anon_package_decl`'s doc comment for the full
                // mechanism.
                mark_anon_package_decl(&mut expr);
                return Ok((r, expr));
            }
            // `anon method [NAME] (...) { ... }` / `anon submethod [NAME] ...`.
            // `anon` only means "install no symbol", which a routine literal
            // already does — so every spelling here is the ordinary method
            // literal the `method` term arm builds, and delegating to it is
            // what gives these forms an invocant and a `Method`/`Submethod`
            // type. The copy this replaced routed them through the anonymous
            // *sub* parser instead, so `anon method ($x) { self }` had no
            // receiver, and `anon submethod` reached no branch at all
            // (MetamodelX::Dataclass writes exactly that).
            if let Some((after_method, declarator)) = anon_method_declarator_keyword(r_ws) {
                let (r, _) = ws(after_method)?;
                // `anon method :: (...)`: a bare `::` is a null-name marker,
                // so strip it and let the nameless form below handle it
                // (#8294).
                let r = strip_null_decl_name_marker(r);
                // `anon method NAME ...`: the routine keeps the name, and no
                // class gets a method.
                let (r_after_name, name) =
                    match crate::parser::primary::var::parse_ident_with_hyphens(r) {
                        Ok((rest, name)) => (ws(rest)?.0, Some(name)),
                        Err(_) => (r, None),
                    };
                if r_after_name.starts_with('(') {
                    let (r, params_body) = parse_anon_method_with_params(r_after_name, declarator)
                        .map_err(|err| PError {
                            messages: merge_expected_messages(
                                "expected anonymous method parameter list/body",
                                &err.messages,
                            ),
                            remaining_len: err.remaining_len.or(Some(r_after_name.len())),
                            exception: err.exception,
                        })?;
                    return Ok((r, named_routine_literal(params_body, name)));
                }
                if r_after_name.starts_with('{') {
                    let (r, body) = parse_block_body_routine(r_after_name)?;
                    let literal = make_anon_method(body, declarator);
                    return Ok((r, named_routine_literal(literal, name)));
                }
            }
            // anon [Type] sub { ... } — anonymous sub with return type
            if let Some(after_sub) = keyword("sub", r_ws) {
                // `anon sub { }` — no return type
                let (r_sub, _) = ws(after_sub)?;
                let r_sub = strip_null_decl_name_marker(r_sub);
                if r_sub.starts_with('{') {
                    let (r, body) = parse_block_body_routine(r_sub)?;
                    return Ok((
                        r,
                        Expr::AnonSub {
                            body,
                            is_rw: false,
                            is_raw: false,
                            is_block: false,
                            doc: Default::default(),
                        },
                    ));
                }
                if r_sub.starts_with('(') {
                    let (r, params_body) =
                        parse_anon_sub_with_params(r_sub).map_err(|err| PError {
                            messages: merge_expected_messages(
                                "expected anonymous sub parameter list/body",
                                &err.messages,
                            ),
                            remaining_len: err.remaining_len.or(Some(r_sub.len())),
                            exception: err.exception,
                        })?;
                    return Ok((r, params_body));
                }
                // `anon sub NAME(...) { ... }` / `anon sub NAME { ... }` — a named
                // anonymous sub in expression context (e.g. `(&f = anon sub g($x)
                // {...})($y)`). The name is kept on the routine (`.name`, gist
                // `&NAME`) but `anon` means it is NOT installed in the enclosing
                // namespace. Parse the full declaration like the plain named-sub
                // expression form below, and mark it `anon` so the
                // compiler builds the value without registering it.
                if crate::parser::stmt::parse_sub_name_pub(r_sub).is_ok()
                    && let Some((r_decl, mut stmt)) =
                        unless_refused(crate::parser::stmt::sub_decl_body_pub(r_sub))?
                {
                    if let Stmt::SubDecl { scope, .. } = &mut stmt {
                        *scope = crate::ast::SubScope::Anon;
                    }
                    return Ok((r_decl, Expr::DoStmt(Box::new(stmt))));
                }
            } else if let Ok((r_type, type_name)) =
                crate::parser::parse_result::take_while1(r_ws, |c: char| {
                    c.is_alphanumeric() || c == ':' || c == '_'
                })
            {
                // anon Str sub { ... } — with return type
                let (r_type, _) = ws(r_type)?;
                if let Some(after_sub) = keyword("sub", r_type) {
                    let (r_sub, _) = ws(after_sub)?;
                    if r_sub.starts_with('{') {
                        let (r, body) = parse_block_body_routine(r_sub)?;
                        return Ok((
                            r,
                            Expr::AnonSubParams {
                                params: Vec::new(),
                                param_defs: Vec::new(),
                                return_type: Some(type_name.to_string()),
                                body,
                                is_rw: false,
                                is_raw: false,
                                custom_traits: Default::default(),
                                is_whatever_code: false,
                                // `anon Type sub { }` IS a sub: this selects the
                                // Sub compile path, so `(anon Str sub {}).^name`
                                // stays `Sub+{Callable[Str]}` rather than
                                // becoming a `Block`.
                                declarator: crate::ast::RoutineDeclarator::Sub,
                            },
                        ));
                    }
                    if r_sub.starts_with('(') {
                        let (r, mut params_body) =
                            parse_anon_sub_with_params(r_sub).map_err(|err| PError {
                                messages: merge_expected_messages(
                                    "expected anonymous sub parameter list/body",
                                    &err.messages,
                                ),
                                remaining_len: err.remaining_len.or(Some(r_sub.len())),
                                exception: err.exception,
                            })?;
                        // Wrap with return type info
                        if let Expr::AnonSubParams {
                            ref mut return_type,
                            ..
                        } = params_body
                            && return_type.is_none()
                        {
                            *return_type = Some(type_name.to_string());
                        }
                        return Ok((r, params_body));
                    }
                }
            }
        }
        "sub" => {
            if let Some(found) = sub_after_keyword(rest)? {
                return Ok(found);
            }
        }
        // `only method m { 5 }.name`: a declaration as without `only`.
        "only"
            if let Ok((r, _)) = ws1(rest)
                && let Some((r, is_submethod)) = keyword("method", r)
                    .map(|r| (r, false))
                    .or_else(|| keyword("submethod", r).map(|r| (r, true)))
                && let Ok((r, _)) = ws1(r) =>
        {
            let (r, mut stmt) =
                crate::parser::stmt::expr_position_method_decl_pub(r, is_submethod)?;
            crate::parser::stmt::sub::mark_only(&mut stmt);
            return Ok((r, Expr::DoStmt(Box::new(stmt))));
        }
        "multi" => {
            let (r, _) = ws(rest)?;
            let regex = ["token", "rule", "regex"]
                .iter()
                .find_map(|word| keyword(word, r));
            if let Some(after) = regex
                && let Some(term) = named_regex_term(input, after)?
            {
                return Ok(term);
            }
            let method = keyword("method", r)
                .map(|r| (r, false))
                .or_else(|| keyword("submethod", r).map(|r| (r, true)));
            if let Some((r, is_submethod)) = method {
                let (r, _) = ws(r)?;
                let (r, mut stmt) =
                    crate::parser::stmt::expr_position_method_decl_pub(r, is_submethod)?;
                if let Stmt::MethodDecl { multi, .. } = &mut stmt {
                    *multi = true;
                }
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
            // `multi sub name(...) { ... }` / `multi name(...) { ... }` in
            // expression context: a `DoStmt(SubDecl)`, which declares the
            // candidate in the current scope and evaluates to it (see the
            // compiler's `compile_expr_do_stmt`) -- upstream NativeCall's
            // `my $t := multi trait_mod:<is>(...) { ... }; ... $t.dispatcher`.
            let (r, _) = ws(rest)?;
            let names_routine = keyword("sub", r).is_some()
                || (r.starts_with(|c: char| c.is_alphabetic() || c == '_')
                    && keyword("method", r).is_none()
                    && keyword("submethod", r).is_none());
            if names_routine {
                // Call the declaration parser directly to avoid infinite
                // recursion (statement_pub -> expr_stmt -> expression ->
                // "multi" -> statement_pub).
                if let Ok((r2, stmt)) =
                    crate::parser::stmt::sub_decl_with_semicolon_mode_pub(input, false)
                    && matches!(stmt, Stmt::SubDecl { .. })
                {
                    return Ok((r2, Expr::DoStmt(Box::new(stmt))));
                }
            }
            if let Some(after_sub) = keyword("sub", r) {
                // Check for anonymous multi sub
                let after_sub_ws = ws(after_sub).map(|(r2, _)| r2).unwrap_or(after_sub);
                if after_sub_ws.starts_with('{') || after_sub_ws.starts_with('(') {
                    return Err(PError::fatal(
                        "X::Anon::Multi: An anonymous routine may not take a multi declarator"
                            .to_string(),
                    ));
                }
            }
            // multi { } — anonymous multi with block, always invalid
            if r.starts_with('{') {
                return Err(PError::fatal(
                    "X::Anon::Multi: An anonymous routine may not take a multi declarator"
                        .to_string(),
                ));
            }
            // multi(...) could be a function call if `sub multi` was defined;
            // don't emit fatal — fall through to normal call parsing.
        }
        "method" | "submethod" => {
            // Anonymous method literal in expression context:
            // `method () { ... }` / `method { ... }`, and the `submethod`
            // spelling of both. They differ only in the type the closure
            // reports, so one arm serves both rather than a second copy that
            // would (as `submethod`'s absence did) support fewer forms.
            let declarator = if name == "submethod" {
                RoutineDeclarator::Submethod
            } else {
                RoutineDeclarator::Method
            };
            let (r, _) = ws(rest)?;
            let r = strip_null_decl_name_marker(r);
            if r.starts_with('(') {
                // Try parsing as anonymous method. If it fails (e.g. no block
                // after params), fall through to treat `method` as a regular
                // function call (for cases like `sub method {}; method();`).
                // A typed refusal of what was written is final.
                match parse_anon_method_with_params(r, declarator) {
                    Ok(parsed) => return Ok(parsed),
                    Err(e) if e.is_fatal() && (e.exception.is_some() || !rest.starts_with('(')) => {
                        return Err(e);
                    }
                    Err(_) => {}
                }
            } else if r.starts_with('{') {
                let (r, body) = parse_block_body_routine(r)?;
                return Ok((r, make_anon_method(body, declarator)));
            } else if r
                .strip_prefix(['!', '^'])
                .unwrap_or(r)
                .starts_with(|c: char| c.is_alphabetic() || c == '_')
                && let Some((r_decl, stmt)) =
                    unless_refused(crate::parser::stmt::expr_position_method_decl_pub(
                        r,
                        matches!(declarator, RoutineDeclarator::Submethod),
                    ))?
            {
                // A *named* method in expression position
                // (`has @.x = method TOP ($/) { ... }`) is still a declaration:
                // inside a package body it installs `TOP` as a method there,
                // and the expression evaluates to the method object.
                return Ok((r_decl, Expr::DoStmt(Box::new(stmt))));
            } else {
                crate::parser::stmt::control::refuse_word_after_routine_name(r)?;
            }
        }
        "proto" => {
            // `proto method NAME(...) {*}` in expression position
            // (`my constant &p = proto method handler(|) {*}`): the same
            // declaration the statement path parses, whose value is the proto.
            let (r, _) = ws(rest)?;
            if keyword("method", r).is_some() || keyword("submethod", r).is_some() {
                let (r, stmt) = crate::parser::stmt::proto_decl_pub(input)?;
                return Ok((r, Expr::DoStmt(Box::new(stmt))));
            }
        }
        "token" | "regex" | "rule" => {
            if let Some(term) = named_regex_term(input, rest)? {
                return Ok(term);
            }
            if let Some(term) = anon_regex_term(input, &name, rest)? {
                return Ok(term);
            }
        }
        "gather" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            if r.starts_with('{') {
                let (r, body) = parse_prefix_block(r)?;
                return Ok((r, Expr::Gather(body)));
            }
            // A modified statement that does not end the enclosing statement:
            // `given flat gather take 1 for @r { .say }`, where the `{` after
            // the modifier's list is the `given` block. The statement parser
            // leaves such a modifier unparsed, taking the `{` for a loop's.
            let modified = || {
                let (r_expr, expr) = crate::parser::stmt::assign::parse_comma_or_expr(r).ok()?;
                match crate::parser::stmt::modifier::prefix_operand_statement(r, r_expr, expr) {
                    Ok((r_after, Ok(stmt))) => Some((
                        r_after,
                        Expr::spelled(Expr::Gather(vec![stmt]), || Spelling::BareStatement),
                    )),
                    _ => None,
                }
            };
            // gather <statement> (e.g. `gather for ^5 { ... }`)
            if let Ok((r_after, stmt)) = crate::parser::stmt::statement_pub(r) {
                // The statement parse consumes the terminating `;`, but the
                // gather expression must stop before it — otherwise the rest
                // of the line (`my @a = gather do {…}; say "x"`) is misread
                // as an infix on the gather.
                let r_after = restore_statement_terminator(r, r_after);
                if ws(r_after).is_ok_and(|(after, _)| {
                    crate::parser::stmt::modifier::leading_modifier_keyword(after).is_some()
                }) && let Some(parsed) = modified()
                {
                    return Ok(parsed);
                }
                // `gather do { ... }` is `gather { ... }`: the do-block is the
                // whole body, so inline its statements. This also lets the
                // lazy-gather coroutine suspend at each take (it can only
                // suspend at the body's top level, not inside a nested
                // DoBlockExpr frame).
                if let crate::ast::Stmt::Expr(Expr::DoBlock {
                    body, label: None, ..
                }) = &stmt
                {
                    return Ok((r_after, Expr::Gather(body.clone())));
                }
                return Ok((
                    r_after,
                    Expr::spelled(Expr::Gather(vec![stmt]), || Spelling::BareStatement),
                ));
            }
            if let Some(parsed) = modified() {
                return Ok(parsed);
            }
        }
        "die" | "fail" => {
            // `die(1, 2)`: the parentheses are the call's own, so the arguments
            // are the call's (`die((1, 2))` is the grouped one). A listop `die`
            // takes the rest of the expression as its one argument.
            if let Some(inner) = rest.strip_prefix('(') {
                let (inner, _) = ws(inner)?;
                if let Some(closed) = inner.strip_prefix(')') {
                    let (r, _) = ws(closed)?;
                    return Ok((r, make_call_expr(name, input, vec![])));
                }
                if let Ok((after, args)) = crate::parser::primary::parse_call_arg_list(inner) {
                    let (after, _) = ws(after)?;
                    if let Ok((after, _)) = parse_char(after, ')') {
                        return Ok((after, make_call_expr(name, input, args)));
                    }
                }
            }
            let (r, _) = ws(rest)?;
            // die/fail with no argument
            if r.is_empty() || r.starts_with([';', '}', ')', ']']) || is_stmt_modifier_ahead(r) {
                let call = if rest.starts_with('(') {
                    make_call_expr(name, input, vec![])
                } else {
                    make_listop_expr(name, input, vec![])
                };
                return Ok((r, call));
            }
            // A listop `die` takes a LIST of arguments (`die "a", "b"` is two
            // arguments, concatenated; `die ("a", "b")` and `die <a b>` are one
            // List argument), so keep the items apart for it.
            if name == "die" && !rest.starts_with('(') {
                let (r, items) = die_call_args(r)?;
                return Ok((r, make_listop_expr(name, input, items)));
            }
            let (r, arg) = expression(r)?;
            let call = if rest.starts_with('(') {
                make_call_expr(name, input, vec![arg])
            } else {
                make_listop_expr(name, input, vec![arg])
            };
            return Ok((r, call));
        }
        "quietly" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            // `quietly EXPR` — pass the raw expression so the compiler can run it
            // INLINE in the current scope under a warning-suppression frame
            // (so `quietly my $x = ...` leaks `$x`, matching Raku). A block form
            // `quietly { ... }` arrives as an AnonSub and is handled there too.
            // The prefix covers the whole comma list (`say quietly 1, 2`);
            // `quietly { ... }` (a block) and `quietly(...)` written without a
            // blank cover only their braces or parentheses.
            let (r, expr) = if r.starts_with('{') {
                crate::parser::primary::primary(r)?
            } else if rest.starts_with('(') {
                expression(r)?
            } else {
                let operand_start = r;
                let (r, expr) = crate::parser::stmt::assign::parse_comma_or_expr(r)?;
                // A same-line modifier is part of the prefix's statement (#18510).
                crate::parser::stmt::modifier::prefix_operand_expr(operand_start, r, expr)?
            };
            return Ok((
                r,
                Expr::Call {
                    name: Symbol::intern(&name),
                    args: vec![expr],
                    listop: true,
                },
            ));
        }
        "sink" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            // sink expr — evaluate expression and discard result. The prefix
            // covers the whole comma list (`sink $i++, $i++` sinks both).
            // A block is the whole operand (`sink { ... } // 3`).
            let operand_start = r;
            let (r, expr) = if r.starts_with('{') {
                crate::parser::primary::primary(r)?
            } else {
                let (r, expr) = crate::parser::stmt::assign::parse_comma_or_expr(r)?;
                crate::parser::stmt::modifier::prefix_operand_expr(operand_start, r, expr)?
            };
            return Ok((
                r,
                Expr::Call {
                    name: Symbol::intern(&name),
                    args: vec![expr],
                    listop: true,
                },
            ));
        }
        "list" | "cache" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            // list/cache take a comma expression as a single argument
            // e.g. `list 1,2,4...16` → `list((1,2,4)...16)`.
            // With no argument (`list;`, or `list` at statement end), they are a
            // zero-arg call yielding the empty list; without this fallback the
            // mandatory comma-expression parse aborted the whole statement.
            if let Ok((r, expr)) = crate::parser::stmt::assign::parse_comma_or_expr(r) {
                let args = match expr {
                    Expr::ArrayLiteral(items) => items,
                    other => vec![other],
                };
                return Ok((
                    r,
                    Expr::Call {
                        name: Symbol::intern(&name),
                        args,
                        listop: true,
                    },
                ));
            }
            return Ok((
                r,
                Expr::Call {
                    name: Symbol::intern(&name),
                    args: vec![],
                    listop: true,
                },
            ));
        }
        // `start(...)` with no space is a call of a routine named `start`, not
        // the statement prefix (rakudo: the prefix is a keyword, which `(`
        // may not follow directly).
        "start" if !rest.starts_with('(') => {
            let (r, _) = ws(rest)?;
            if r.starts_with('{') {
                let (r, body) = parse_prefix_block(r)?;
                // A `start` block takes no signature, so a placeholder used
                // directly in it can never be captured: rakudo rejects the
                // program at compile time, in a routine body as much as in
                // the mainline (#16303). `%_` is legal in a method, and `@_`
                // can be the one of the code around (`stray_placeholders`).
                let arg = if let Some(placeholder) =
                    crate::ast::collect_unattached_placeholders(&body)
                        .into_iter()
                        .find(|placeholder| !matches!(placeholder.as_str(), "@_" | "%_"))
                {
                    return Err(start_block_placeholder_error(&placeholder));
                } else {
                    make_anon_sub(body)
                };
                return Ok((
                    r,
                    Expr::Call {
                        name: Symbol::intern("start"),
                        args: vec![arg],
                        listop: true,
                    },
                ));
            }
            // start <statement> — wrap the next statement in a block
            if let Ok((r_after, stmt)) = crate::parser::stmt::statement_pub(r) {
                // Give back a consumed statement terminator (see the gather arm).
                let r_after = restore_statement_terminator(r, r_after);
                return Ok((
                    r_after,
                    Expr::spelled(
                        Expr::Call {
                            name: Symbol::intern("start"),
                            args: vec![make_anon_sub(vec![stmt])],
                            listop: true,
                        },
                        || Spelling::BareStatement,
                    ),
                ));
            }
        }
        "require" => {
            return parse_require_expr(input, rest);
        }
        "last" if !crate::parser::stmt::simple::is_user_declared_sub("last") => {
            if rest.quotes_word_before() {
                return Ok((rest, Expr::BareWord(name)));
            }
            if let (rest, Some(call)) = loop_control_call_form("last", rest)? {
                return Ok((rest, call));
            }
            let (rest, label) = control_flow_label(rest);
            return Ok((
                rest,
                Expr::ControlFlow {
                    kind: crate::ast::ControlFlowKind::Last,
                    label,
                    value: None,
                    take_value: false,
                },
            ));
        }
        "next" if !crate::parser::stmt::simple::is_user_declared_sub("next") => {
            if rest.quotes_word_before() {
                return Ok((rest, Expr::BareWord(name)));
            }
            if let (rest, Some(call)) = loop_control_call_form("next", rest)? {
                return Ok((rest, call));
            }
            let (rest, label) = control_flow_label(rest);
            return Ok((
                rest,
                Expr::ControlFlow {
                    kind: crate::ast::ControlFlowKind::Next,
                    label,
                    value: None,
                    take_value: false,
                },
            ));
        }
        "redo" if !crate::parser::stmt::simple::is_user_declared_sub("redo") => {
            if rest.quotes_word_before() {
                return Ok((rest, Expr::BareWord(name)));
            }
            if let (rest, Some(call)) = loop_control_call_form("redo", rest)? {
                return Ok((rest, call));
            }
            let (rest, label) = control_flow_label(rest);
            return Ok((
                rest,
                Expr::ControlFlow {
                    kind: crate::ast::ControlFlowKind::Redo,
                    label,
                    value: None,
                    take_value: false,
                },
            ));
        }
        _ => {}
    }

    if matches!(name.as_str(), "R" | "S") && rest.starts_with("??") {
        return Err(PError::expected("expression"));
    }

    // Labeled loop in expression context, e.g. `MEOW: for ^10 { ... }`. A
    // declared type is the invocant of a call there: `f(A: 1, 2)`.
    if is_loop_label_name(&name) && !crate::parser::stmt::simple::is_user_declared_type(&name) {
        let (r_ws, _) = ws(rest)?;
        if r_ws.starts_with(':')
            && let Ok((r, stmt)) = crate::parser::stmt::labeled_loop_stmt_pub(input)
        {
            return Ok((r, Expr::DoStmt(Box::new(stmt))));
        }
    }

    // A declared loop label in term position is its `Label` object
    // (`FOO.next`, `f(FOO)`, `say FOO.name`), built once at the declaration.
    // `FOO(...)`, `FOO::Bar` and `FOO => ...` are not label references.
    if !rest.starts_with('(')
        && !rest.starts_with("::")
        && !rest.quotes_word_before()
        && let Some(label) = crate::parser::stmt::simple::declared_loop_label_value(&name)
    {
        return Ok((
            rest,
            Expr::spelled(crate::ast::Expr::Host(label), || {
                crate::ast::spelled::Spelling::LabelTerm(name.into_boxed_str())
            }),
        ));
    }

    // Check for :: qualified name (e.g. Foo::Bar, CORE::<&run>)
    let (rest, name) = {
        let mut full_name = name;
        let mut r = rest;
        while r.starts_with("::") {
            let after = &r[2..];
            // `Foo::::Bar` — an empty component between `::` separators is a
            // null name component. The sigilled forms (`$a::::b`) are rejected
            // by `qualified_ident`; a bareword type name reaches here instead,
            // and used to fall through to the generic "identifier after '::'".
            if after.starts_with("::") {
                return Err(crate::parser::stmt::name_null_error_pub());
            }
            if let Some(after_brace) = after.strip_prefix('{') {
                // The subscript holds a semilist, as an ordinary hash
                // subscript's does: a statement modifier is part of it
                // (Termbox's `OUR::{ S/.../.../ given $k } = ...`, #20846).
                let (r2, _) = ws(after_brace)?;
                let (r2, parsed) = crate::parser::expr::parse_bracket_indices_inner(r2)?;
                let (r2, _) = ws(r2)?;
                let (r2, _) = parse_char(r2, '}')?;
                let target = Box::new(Expr::PseudoStash(format!("{full_name}::")));
                let expr = match parsed {
                    crate::parser::expr::ParsedBracketIndex::Single(index) => Expr::Index {
                        target,
                        index: Box::new(index),
                        is_positional: false,
                        spelling: Default::default(),
                    },
                    crate::parser::expr::ParsedBracketIndex::MultiDim(dimensions) => {
                        Expr::MultiDimIndex {
                            target,
                            is_positional: false,
                            dimensions,
                        }
                    }
                };
                return Ok((r2, expr));
            }
            // Handle ::<SYMBOL> subscript syntax (e.g., CORE::<&run>)
            if let Some(after_bracket) = after.strip_prefix('<')
                && !after.starts_with("<<")
                && let Some(end) = find_angle_subscript_end(after_bracket)
            {
                let symbol = &after_bracket[..end];
                // A bare key is also a stash lookup: an absent member is Nil,
                // while a present nested type remains usable as a type object.
                // Keep the subscript distinct from a qualified name.
                return Ok((
                    &after_bracket[end + 1..],
                    Expr::Index {
                        target: Box::new(Expr::PseudoStash(format!("{full_name}::"))),
                        index: Box::new(stash_angle_index(symbol)),
                        is_positional: false,
                        spelling: crate::ast::IndexSpelling::Angle,
                    },
                ));
            }
            // Handle ::«SYMBOL» subscript syntax: the interpolating
            // word-quote spelling of `::<SYMBOL>`, needed when the symbol
            // text itself contains unbalanced `<`/`>` that `<...>` cannot
            // delimit, e.g. `OUR::«'&infix:<@~~>'»` (Data::Record::Lifter
            // binds its exported operator this way -- issue #8466). Only a
            // compile-time-constant spelling is supported (a single- or
            // double-quoted literal, or a bare word with no live
            // interpolation trigger): this is a purely lexical qualified-name
            // parser with no runtime to resolve a real interpolated `$var`
            // against. Anything else falls through to the existing
            // "identifier after '::'" error below, exactly as before this
            // arm existed.
            // An unquoted `«&foo:<bar> baz»` is several words (`&foo`, `bar`,
            // `baz`): a slice of the stash, as the quote-word list spells it
            // anywhere else (Unix::errno's `MY::«&item:<errno>»:exists`).
            if let Some(after_bracket) = after.strip_prefix('«')
                && let Some(end) = find_guillemet_subscript_end(after_bracket)
                && {
                    let raw = &after_bracket[..end];
                    !raw.trim_start().starts_with(['\'', '"'])
                        && (raw.contains(char::is_whitespace) || raw.contains(":<"))
                }
                && let Ok((r2, words)) = crate::parser::primary::container::french_quote_list(after)
            {
                return Ok((
                    r2,
                    Expr::Index {
                        target: Box::new(Expr::PseudoStash(format!("{full_name}::"))),
                        index: Box::new(words),
                        is_positional: false,
                        spelling: Default::default(),
                    },
                ));
            }
            if let Some(after_bracket) = after.strip_prefix('«')
                && let Some(end) = find_guillemet_subscript_end(after_bracket)
                && let Some(symbol) = resolve_guillemet_symbol(&after_bracket[..end])
            {
                if matches!(symbol.chars().next(), Some('$' | '@' | '%' | '&')) {
                    let stash_name = format!("{full_name}::");
                    return Ok((
                        &after_bracket[end + '»'.len_utf8()..],
                        Expr::Index {
                            target: Box::new(Expr::PseudoStash(stash_name)),
                            index: Box::new(Expr::Literal(crate::ast::Literal::str(symbol))),
                            is_positional: false,
                            spelling: Default::default(),
                        },
                    ));
                }
                full_name.push_str("::");
                full_name.push_str(&symbol);
                r = &after_bracket[end + '»'.len_utf8()..];
                continue;
            }
            // Any other `::«...»` interpolates at run time (`OEIS::«$key» =
            // $value`, OEIS re-exporting its keyword enum): rakudo parses it
            // as the stash `Foo::` subscripted by the quote-word list, the
            // same as `Foo::{...}`.
            if after.starts_with('«')
                && let Ok((r2, words)) = crate::parser::primary::container::french_quote_list(after)
            {
                return Ok((
                    r2,
                    Expr::Index {
                        target: Box::new(Expr::PseudoStash(format!("{full_name}::"))),
                        index: Box::new(words),
                        is_positional: false,
                        spelling: Default::default(),
                    },
                ));
            }
            if let Ok((rest2, part)) = crate::parser::stmt::parse_sub_name_pub(after) {
                full_name.push_str("::");
                full_name.push_str(&part);
                r = rest2;
            } else if after.starts_with('.')
                || after.is_empty()
                || after.starts_with(';')
                || after.starts_with(')')
                || after.starts_with(',')
                || after.starts_with("<<")
                || after.starts_with(' ')
                || after.starts_with('\n')
                || after.starts_with('\r')
                || after.starts_with('\t')
                || after.starts_with(['}', ']'])
            {
                // Trailing `::` stash lookup form (e.g. `A::`, `MY::`).
                // Pseudo packages remain supported, and ordinary package stashes are accepted
                // for parse compatibility.
                let mut stash_name = full_name.clone();
                stash_name.push_str("::");
                return Ok((after, Expr::PseudoStash(stash_name)));
            } else {
                return Err(PError::expected_at("identifier after '::'", after));
            }
        }
        // Type smileys: TypeName:U, TypeName:D, TypeName:_
        //
        // Lowercase native type names (`int:D`, `array:U`, `num64:_`) carry a
        // smiley in Rakudo too, but they cannot be admitted by the same
        // "starts uppercase" rule: an arbitrary lowercase identifier followed
        // by `:D...` is normally a colonpair adverb (`foo:Debug`). So they are
        // gated on the native-type name set *and* on the smiley not being the
        // prefix of a longer adverb name.
        if super::term_literals::invalid_smiley(&full_name, r).is_none()
            && (r.starts_with(":D") || r.starts_with(":U") || r.starts_with(":_"))
            && !r[2..].starts_with('<')
            && super::term_literals::can_name_type_smiley(&full_name)
            && (full_name
                .chars()
                .next()
                .is_some_and(|c| c.is_ascii_uppercase())
                || !r[2..].starts_with(|c: char| c.is_alphanumeric() || c == '_' || c == '-'))
        {
            let smiley = &r[..2];
            full_name.push_str(smiley);
            r = &r[2..];
        } else if let Some(smiley) = super::term_literals::invalid_smiley(&full_name, r) {
            crate::parser::stmt::sub_param::check_invalid_type_smiley(
                &format!("{full_name}:{smiley}"),
                r,
            )?;
        }
        (r, full_name)
    };

    if matches!(name.as_str(), "qx" | "qqx")
        && rest.starts_with('=')
        && let Ok(parsed) = crate::parser::primary::string::qx_string(input)
    {
        return Ok(parsed);
    }

    // Check if followed by `(` for function call (including degenerate unspace: `foo\(42)`)
    let rest_unspaced = consume_unspace(rest);
    // Slang spaced-call mode (ADR-0026 §2.3, Slang::Tuxic's
    // `term:sym<identifier>` override): an identifier followed by whitespace
    // and `(` parses as a call with the parenthesized arguments — except for
    // control keywords and known type names (the token's own exclusion list).
    let rest_unspaced = if !rest_unspaced.starts_with('(')
        && rest_unspaced.starts_with(char::is_whitespace)
        && crate::parser::stmt::simple::slang_spaced_call()
        && !matches!(
            name.as_str(),
            "sub" | "if" | "elsif" | "while" | "until" | "for"
        )
        && !crate::known_types::is_known_type_constraint(&name)
        && !crate::parser::stmt::simple::is_user_declared_type(&name)
    {
        let trimmed = rest_unspaced.trim_start();
        if trimmed.starts_with('(') {
            trimmed
        } else {
            rest_unspaced
        }
    } else {
        rest_unspaced
    };
    if rest_unspaced.starts_with('(') {
        let (rest, _) = parse_char(rest_unspaced, '(')?;
        let (rest, _) = ws(rest)?;
        if (crate::known_types::is_known_type_constraint(&name)
            || crate::parser::stmt::simple::is_user_declared_type(&name))
            && let Some(coercion) = super::term_literals::coercion_from_pseudo_class(&name, rest)
        {
            return Ok(coercion);
        }
        // Try invocant colon syntax: foo($obj:) or foo($obj: $a, $b)
        // Parse first arg, then check for ':'
        if let Ok((r_first, first_arg)) = expression(rest) {
            let (r_ws, _) = ws(r_first)?;
            // Check for invocant colon: foo($obj:) or foo($obj: args)
            // Must NOT confuse with adjacent colonpairs like foo(:a :b :c)
            // where `:b` is a colonpair, not invocant syntax.
            let is_invocant_colon =
                r_ws.starts_with(':') && !r_ws.starts_with("::") && r_ws.len() > 1 && {
                    let after = r_ws.as_bytes()[1];
                    // Colonpair starts: identifier char, !, $, @, %, &, digit.
                    // `foo(@a[0, 1] := 1, 2)` binds.
                    !(after == b'='
                        || after.is_ascii_alphabetic()
                        || after == b'_'
                        || after == b'!'
                        || after == b'$'
                        || after == b'@'
                        || after == b'%'
                        || after == b'&'
                        || after.is_ascii_digit())
                };
            if is_invocant_colon {
                let after_colon = &r_ws[1..];
                let (after_ws, _) = ws(after_colon)?;
                if after_ws.starts_with(')') {
                    // foo($obj:) → $obj.foo()
                    let (rest, _) = parse_char(after_ws, ')')?;
                    let sym_name = Symbol::intern(&name);
                    return Ok((
                        rest,
                        Expr::MethodCall {
                            target: Box::new(first_arg),
                            name: sym_name,
                            args: vec![],
                            modifier: None,
                            quoted: false,
                            sugar: false,
                        },
                    ));
                }
                // foo($obj: $a, $b) → $obj.foo($a, $b)
                if let Some(after_comma) = after_ws.strip_prefix(',') {
                    let (after_ws2, _) = ws(after_comma)?;
                    let (rest, method_args) =
                        crate::parser::primary::parse_call_arg_list(after_ws2)?;
                    let (rest, _) = ws(rest)?;
                    let (rest, _) = parse_char(rest, ')')?;
                    return Ok((
                        rest,
                        Expr::MethodCall {
                            target: Box::new(first_arg),
                            name: Symbol::intern(&name),
                            args: method_args,
                            modifier: None,
                            quoted: false,
                            sugar: false,
                        },
                    ));
                }
                // Invocant colon followed by more args (without comma separator)
                let (rest, method_args) = crate::parser::primary::parse_call_arg_list(after_ws)?;
                let (rest, _) = ws(rest)?;
                let (rest, _) = parse_char(rest, ')')?;
                return Ok((
                    rest,
                    Expr::MethodCall {
                        target: Box::new(first_arg),
                        name: Symbol::intern(&name),
                        args: method_args,
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    },
                ));
            }
        }
        let (rest, args) = crate::parser::primary::parse_call_arg_list(rest)?;
        let (rest, _) = ws(rest)?;
        let (rest, _) = parse_char(rest, ')')?;
        // `name()` with a declared type of that name is the type's coercion
        // type literal even when a same-named `sub` is declared too: the
        // type wins the bare/parenthesised term, and the sub stays
        // reachable as `&name()` (a `CallOn` of `CodeVar`).
        if args.is_empty() && call_names_a_type(&name, input) {
            return Ok((
                rest,
                Expr::Literal(crate::ast::Literal::package(Symbol::intern(&format!(
                    "{name}(Any)"
                )))),
            ));
        }
        // `Foo(3)` invokes the type `Foo`, whatever routine shares its name.
        if !args.is_empty() && call_names_a_type(&name, input) {
            return Ok((
                rest,
                Expr::CallOn {
                    target: Box::new(type_term(name)),
                    args,
                },
            ));
        }
        if let Some(entry) = pseudo_stash_member(&name) {
            return Ok((
                rest,
                Expr::CallOn {
                    target: Box::new(entry),
                    args,
                },
            ));
        }
        // A `Call` of one of these names is the statement prefix to the
        // compiler (`quietly EXPR`), so a call names the user's own routine by
        // its code object, which is undeclared when there is none (#23324).
        if matches!(name.as_str(), "start" | "quietly" | "sink") {
            return Ok((
                rest,
                Expr::CallOn {
                    target: Box::new(Expr::CodeVar(name)),
                    args,
                },
            ));
        }
        let mut args = args;
        if args.is_empty() {
            args.push(callsite_line_arg(current_line_number(input)));
        }
        return Ok((rest, make_call_expr(name, input, args)));
    }

    // Identifier immediately followed by a quote character (no whitespace) is a syntax
    // error in Raku: "Two terms in a row".  e.g., `foo'bar'` or `foo"bar"`.
    // The only valid forms are `foo(...)` (handled above) or `foo 'bar'` (with space).
    if rest.starts_with('\'') || rest.starts_with('"') {
        return Err(PError::fatal_at(
            "X::Syntax::Confused: Two terms in a row".to_string(),
            rest,
        ));
    }

    // Identifier immediately followed by single `:` and alphabetic char (no space):
    // `foo:bar` is a package-qualified long name, not a function call with adverb.
    // Raku treats this as an undeclared symbol.
    if rest.starts_with(':')
        && !rest.starts_with("::")
        && rest.len() > 1
        && rest.as_bytes()[1].is_ascii_alphabetic()
    {
        // Consume the `:name` part to form the full long name
        let adverb_rest = &rest[1..];
        let end = adverb_rest
            .find(|c: char| !c.is_ascii_alphanumeric() && c != '-' && c != '_')
            .unwrap_or(adverb_rest.len());
        let long_name = format!("{}:{}", name, &adverb_rest[..end]);
        return Err(PError::fatal(format!(
            "X::Undeclared::Symbols: Undeclared routine:\n    {} used at line 1",
            long_name
        )));
    }

    // Bareword followed by => — Pair constructor (higher precedence than operators)
    // e.g., b => "foo" should parse as Pair even in `%a ~~ b => "foo"`
    //
    // Only a SIMPLE identifier makes a term-level pair. Raku's `<fatarrow>` term
    // rule keys on `<identifier>`, which admits no `::`, so a qualified name
    // (`OpCode::A`) is an ordinary term and the `=>` after it is the ordinary
    // infix at its own (very loose) precedence. Claiming it here would bind the
    // arrow to the qualified name alone and steal it from a tighter infix on the
    // left: `OpCode::A | OpCode::B => 3` is `any(A, B) => 3` in raku, not
    // `any(A, B => 3)`. The loose reading is built by `expression`'s own fat-arrow
    // handler once this returns the bareword term.
    let (r, _) = ws(rest)?;
    // If ws() consumed unspace (e.g., `foo\ .lc` → r = ".lc"), record this so
    // we can prevent parsing `.lc` as a listop argument below.
    let ws_consumed_unspace = rest.starts_with('\\') && !std::ptr::eq(r, rest);
    // Unspace is not allowed within an identifier: `fo\ o` is an error.
    // If unspace was consumed and the next character starts an identifier,
    // that means someone wrote `ident\ ident` which is forbidden.
    if ws_consumed_unspace && r.chars().next().is_some_and(is_raku_identifier_start) {
        return Err(PError::fatal(
            "X::Comp: Unspace is not allowed in the middle of an identifier".to_string(),
        ));
    }
    if rest.quotes_word_before()
        && !name.contains("::")
        && let Some(r2) = r.after_fat_arrow()
    {
        crate::parser::fat_arrow::require_value(rest)?;
        let (r2, _) = ws(r2)?;
        // Use quoted_pair_value for right-associative chaining:
        // a => b => c parses as a => (b => c)
        let (r2, value) = quoted_pair_value(r2)?;
        return Ok((
            r2,
            Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(value),
                form: Default::default(),
            },
        ));
    }

    // Bareword followed by block { ... } and comma/colon — function call with block arg
    // e.g., map { $_ * 2 }, @arr  or  map { $_ * 2 }: @arr
    //
    // A brace is classified by what is between the braces, never by what
    // follows the `}` — so `f { "a" => 1 }, @rest` passes a *Hash*, exactly as
    // the same braces do with no `@rest` after them. Leave a hash composer to
    // the ordinary term path (`block_or_hash_expr`) below instead of claiming
    // it as a block here. `BEGIN { ... }` is the one shape that wants a block
    // regardless: it is a phaser, not a call taking a first argument.
    if r.starts_with('{')
        && !is_unshadowed_keyword(&name)
        // A nullary term keyword (`self`, `Mu`, ...) is a complete term, so a
        // brace after it subscripts it (`self{$k}:exists`) rather than opening
        // a listop's block argument.
        && !(crate::parser::primary::ident::predicates::is_term_keyword(&name)
            && !crate::parser::stmt::simple::is_user_declared_sub(&name)
            && !crate::parser::stmt::simple::is_imported_function(&name))
        && (name == "BEGIN" || !crate::parser::primary::misc::braces_are_hash_composer(r))
        && let Ok((r2, block_body)) = parse_prefix_block(r)
    {
        if name == "BEGIN" {
            return super::term_literals::begin_value(input, r2, block_body, false, |body| {
                Expr::PhaserExpr {
                    kind: crate::ast::PhaserKind::Begin,
                    body,
                }
            });
        }
        let (r3, _) = ws(r2)?;
        // Also consume unspace before separator: `{ block }\ : args`
        let r3_unspaced = consume_unspace(r3);
        let is_comma = r3_unspaced.starts_with(',');
        // A colon that opens a colonpair (`}:exists`, `}:k`) is an adverb,
        // not the invocant colon of `name { block }: args`.
        let is_colon = r3_unspaced.starts_with(':')
            && !r3_unspaced.starts_with("::")
            && !crate::parser::primary::ident::listop::colon_starts_colonpair(r3_unspaced);
        if is_comma || is_colon {
            let r3 = &r3_unspaced[1..];
            let (r3, _) = ws(r3)?;
            let block_expr = make_anon_sub(block_body);
            // A trailing comma after the block argument ends the argument
            // list (`check { ... },` then `}` / `;` / `)`), exactly as
            // `foo 1, 2,` does: the listop takes just the block
            // (DB::Migration::Declare's tests wrap `check { ... },` in a block).
            if is_comma && (r3.is_empty() || r3.starts_with([';', '}', ')', ']'])) {
                return Ok((r3, make_listop_expr(name, input, vec![block_expr])));
            }
            let mut method_args = Vec::new();
            // The arguments after the block are a listop's: the loose
            // word-logicals end them (`lives-ok { ... }, "x" and is ...`).
            let (mut r3, first_arg) = crate::parser::expr::listop_arg_expr_list_infix(r3)?;
            method_args.push(first_arg);
            loop {
                let (r4, _) = ws(r3)?;
                if !r4.starts_with(',') {
                    break;
                }
                let r4 = &r4[1..];
                let (r4, _) = ws(r4)?;
                // A trailing comma ends the list at any terminator, `)` and
                // `]` included (`(map { ... }, 1, 2, )`, #20548), as it does
                // right after the block above.
                if r4.is_empty() || r4.starts_with([';', '}', ')', ']']) {
                    r3 = r4;
                    break;
                }
                let (r4, next_arg) = crate::parser::expr::listop_arg_expr_list_infix(r4)?;
                method_args.push(next_arg);
                r3 = r4;
            }
            if is_colon {
                // Invocant colon: `name { block }: args` → `{ block }.name(args)`
                let sym_name = Symbol::intern(&name);
                return Ok((
                    r3,
                    Expr::MethodCall {
                        target: Box::new(block_expr),
                        name: sym_name,
                        args: method_args,
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    },
                ));
            }
            // Comma separator: `name { block }, args` → `name(block, args)`
            let mut args = vec![block_expr];
            args.extend(method_args);
            return Ok((r3, make_listop_expr(name, input, args)));
        }
        // Block without trailing comma — return as separate expressions
        // Fall through to BareWord
    }

    // `my $a = DOC BEGIN { 1 }`: a DOC phaser in expression position is the
    // phaser statement, whose value is `Nil` without `--doc` (#22962).
    if name == "DOC"
        && let Ok((r2, stmt)) = crate::parser::stmt::simple::phaser_term(input)
        && matches!(stmt, Stmt::DocPhaser(_))
    {
        return Ok((r2, Expr::DoStmt(Box::new(stmt))));
    }

    // BEGIN/CHECK/INIT as statement prefix without braces in expression context:
    // e.g., `my $x = BEGIN uc 'moin'` should parse as `my $x = BEGIN(uc('moin'))`
    let prefix_phaser = match name.as_str() {
        "BEGIN" => Some(crate::ast::PhaserKind::Begin),
        "CHECK" => Some(crate::ast::PhaserKind::Check),
        "INIT" => Some(crate::ast::PhaserKind::Init),
        _ => None,
    };
    if let Some(kind) = prefix_phaser
        && !r.starts_with('{')
    {
        let (r2, expr) = expression(r)?;
        let is_begin = kind == crate::ast::PhaserKind::Begin;
        let phaser =
            |body| Expr::spelled(Expr::PhaserExpr { kind, body }, || Spelling::BareStatement);
        if is_begin {
            return super::term_literals::begin_value(
                input,
                r2,
                vec![Stmt::Expr(expr)],
                true,
                phaser,
            );
        }
        return Ok((r2, phaser(vec![Stmt::Expr(expr)])));
    }

    // `supply whenever EXPR { ... }` shorthand for `supply { whenever EXPR { ... } }`
    // (mirrors `react whenever ...`). Lower through the same emitter wrapper so the
    // whenever is lexically inside a supply scope.
    if name == "supply"
        && let Ok((r2, whenever)) = crate::parser::stmt::control::whenever_stmt(r)
    {
        return Ok((
            r2,
            Expr::spelled(supply_block(vec![whenever]), || Spelling::BareStatement),
        ));
    }

    // `supply { ... }` expression: lower to `Supply.on-demand(-> $emitter { ... })`.
    if name == "supply"
        && r.starts_with('{')
        && let Ok((r2, block_body)) = parse_prefix_block(r)
    {
        return Ok((r2, supply_block(block_body)));
    }

    // `supply STATEMENT` — the statement-prefix form (S06), e.g.
    // `my $s = supply emit $req;` or `supply for ^3 { emit $_ }`. The statement
    // becomes the whole supply body, so `emit` inside it binds to this block's
    // emitter instead of escaping as an unhandled CX::Emit.
    if name == "supply"
        && let Ok((r_after, stmt)) = crate::parser::stmt::statement_pub(r)
    {
        // As for `gather`, the statement parse eats the terminating `;` but the
        // supply expression must stop before it.
        let r_after = restore_statement_terminator(r, r_after);
        if let crate::ast::Stmt::Expr(Expr::DoBlock {
            body, label: None, ..
        }) = &stmt
        {
            return Ok((r_after, supply_block(body.clone())));
        }
        return Ok((
            r_after,
            Expr::spelled(supply_block(vec![stmt]), || Spelling::BareStatement),
        ));
    }

    // set/bag/mix followed immediately by < (no whitespace) is a parse error
    if matches!(name.as_str(), "set" | "bag" | "mix")
        && rest.starts_with('<')
        && std::ptr::eq(rest, r)
    {
        let msg = format!(
            "Use of non-subscript brackets after \"{}\" where postfix is expected; \
             please use whitespace before any arguments",
            name
        );
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(msg.clone()),
        );
        let exception = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Syntax::Confused"),
            attrs,
        );
        return Err(PError::fatal_with_exception(msg, Box::new(exception)));
    }

    // Check for listop: bareword followed by space and argument (but not statement modifier)
    // e.g., shift @a, push @a, 42, etc.
    // Skip when directly followed by '.' — `func.method` is `(func()).method`,
    // but `func .method` is a listop call with topic-method-call argument.
    if is_listop(&name)
        // A lexical enum value shadows the core routine of the same name, and a
        // value is a complete nullary term: Pakku's `my enum LogLevel <... all>`
        // makes `all ≤ $!verbose` a comparison, not a call to the junction
        // builtin with `≤ $!verbose` demanded as its argument.
        && !crate::parser::stmt::simple::is_user_declared_enum_value(&name)
        && !r.is_empty()
        && !r.starts_with(';')
        && !r.starts_with('}')
        && !r.starts_with(')')
        && !r.starts_with(']')
        && !r.starts_with(',')
        // `-->` is a signature's return arrow, never a listop argument:
        // `:$id = uuid-v4 --> Str:D` calls `uuid-v4` with no arguments.
        && !r.starts_with("-->")
        && !rest.starts_with('.')
        && !rest.starts_with('[')
        // A `{` with NO whitespace after the name is a postcircumfix hash
        // subscript on the call result (`routes{'/'}` is `routes(){'/'}` —
        // Humming-Bird's route table), not a hash-composer argument. Leave the
        // bareword for the postfix loop's Index arm. `routes {'/'}` (spaced)
        // still parses as a listop argument below.
        && !rest.starts_with('{')
        // Likewise a `<` with no whitespace after the name is a postcircumfix
        // key subscript on the call result (`T<cpu>` is `T()<cpu>`,
        // Telemetry's exported `T`), not a word-list argument. `<=`/`<<` keep
        // their operator reading.
        && !(rest.starts_with('<') && !rest.starts_with("<=") && !rest.starts_with("<<"))
        && !(ws_consumed_unspace && r.starts_with('.') && !r.starts_with(".."))
        && !is_unspace_before_postfix(r)
        // rakudo's listop `args` need whitespace before the argument list, so
        // an operator glued to the name is infix on the bare call:
        // `'<' ~ callsame~'>'` (Method::Modifiers) and `"a"~join~"b"`.
        && !(std::ptr::eq(rest, r) && starts_glued_infix(rest))
    {
        // Check if next token is a statement modifier keyword
        if !is_stmt_modifier_ahead(r) {
            // Expression listops (ok, is, diag, etc.) parse full expressions as args
            if is_expr_listop(&name) {
                return parse_expr_listop_args(r, name);
            }
            // Try to parse an argument.
            // List operators (grep, map, sort, etc.) parse full expressions as args
            // (up to comma/feed precedence), matching Raku's "list prefix" semantics.
            // e.g. `grep $_ == 1, 1, 2, 3` → `grep(($_ == 1), 1, 2, 3)`.
            // A sequence operator (`...`/`…`) is looser than comma, so
            // `say a, b ... limit` is ONE sequence argument (seed `a, b`). Absorb the
            // whole comma level like the parenthesized-list parser, unless a method
            // invocant colon follows (`name arg: ...`), which the normal path handles.
            if let Some(result) = crate::parser::primary::try_parse_sequence_arg_list(r)
                && !is_stmt_modifier_ahead(r)
            {
                let (r2, seq) = result?;
                let (r2_ws, _) = ws(r2)?;
                if !r2_ws.starts_with(':') || r2_ws.starts_with("::") {
                    return Ok((r2, make_listop_expr(name, input, vec![seq])));
                }
            }
            let parse_arg = |input| {
                if is_stmt_modifier_ahead(input) {
                    return Err(PError::expected("listop argument"));
                }
                parse_listop_arg(input)
            };
            let (r2, arg) = parse_arg(r).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected listop argument expression",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(r.len())),
                exception: err.exception,
            })?;
            // A list-infix operator (Z/X/meta/infix func) binds tighter than the
            // comma separating listop arguments, so it is absorbed into the
            // argument here (`reverse @a Z @b` is `reverse(@a Z @b)`); the whole
            // comma level is then lifted below. (Same as the user-sub path in
            // `make_call_expr_from_listop_args`.)
            let (r2, arg) = crate::parser::expr::extend_listop_arg_list_infix(r2, input, arg)?;
            let (r2, invocant_colon_call) =
                try_parse_no_paren_invocant_colon_call(&name, arg.clone(), r2)?;
            if let Some(method_call) = invocant_colon_call {
                return Ok((r2, method_call));
            }
            let mut args = vec![arg];
            let mut rest_after = r2;
            loop {
                let (r3, _) = ws(rest_after)?;
                // Adjacent colonpairs without commas: `sort :a :b, @x` / `sort :a:b, @x`.
                if let Some((r4, adverb)) =
                    crate::parser::primary::ident::listop::try_adjacent_colonpair_arg(r3)
                {
                    args.push(adverb);
                    rest_after = r4;
                    continue;
                }
                if !r3.starts_with(',') {
                    break;
                }
                let r3 = &r3[1..];
                let (r3, _) = ws(r3)?;
                // Trailing comma: the comma just consumed had no argument after
                // it, so the argument list ends here. A statement modifier counts
                // as a terminator — `die sprintf "%s", 1, if @c;` is legal Raku
                // (the trailing comma is an empty list slot), and `parse_arg`
                // would otherwise try to read `if` as a term. The generic
                // user-sub listop loop in `listop.rs` already does this; the
                // builtin-listop loop here did not, so only builtin heads
                // (`sprintf`, `join`, ...) rejected the shape.
                if r3.starts_with(';')
                    || r3.starts_with('}')
                    || r3.starts_with(')')
                    || r3.starts_with(']')
                    || r3.is_empty()
                    || is_stmt_modifier_ahead(r3)
                {
                    // The trailing comma belongs to the argument list: left
                    // behind, the statement parser would read it as a
                    // one-element list around the whole call
                    // (`join '', 'a', 'b',;` gave `("ab",)`, Selkie).
                    rest_after = r3;
                    break;
                }
                let (r3, rest_arg) = parse_arg(r3)?;
                let (r3, rest_arg) =
                    crate::parser::expr::extend_listop_arg_list_infix(r3, input, rest_arg)?;
                args.push(rest_arg);
                rest_after = r3;
            }
            // A top-level list-infix meta-op (`Z`/`X`) or `minmax` is LOOSER than
            // the comma separating listop arguments, so it owns the whole comma
            // level: `reverse 1, 2 Z 3, 4` is `reverse((1,2) Z (3,4))`. The
            // per-argument parse above left the meta-op bound only to its
            // neighbouring element; lift it across the full argument list,
            // mirroring `make_call_expr_from_listop_args`.
            let args = crate::parser::primary::lift_list_infix_in_arg_list(args);
            return Ok((rest_after, make_listop_expr(name, input, args)));
        }
    }

    // User-defined function call in listop style: bareword followed by space and a term
    // e.g., `äöü 17` or `my-func $x`
    // Exclude single uppercase letters (like Z, X, R) which are infix meta-operators.
    // Raku requires whitespace between an identifier and listop arguments.
    // `foo'bar'` is a syntax error (two terms in a row), not `foo('bar')`.
    // `foo:bar` is a package-qualified name, not `foo(:bar)`.
    // Declarator keywords (`method foo {}`, `multi bar {}`) are routine/method
    // declarations parsed by their own declarator path — never a listop head.
    // They are not in `is_keyword`, so exclude them here so a following bareword
    // (`method foo {}`) is not gobbled as a listop argument.
    let is_declarator_head = matches!(
        name.as_str(),
        "method" | "submethod" | "multi" | "proto" | "macro" | "regex" | "token" | "rule"
    );
    // A nullary term keyword (`self`, `Mu`, `now`, `time`, ...) is a complete
    // term, so it is never a listop head: rakudo's `term:sym<self>` leaves what
    // follows to the OPERATOR position, which is why `self (-) %allowed` is
    // set-difference (Hash::Restricted's `STORE` method) and `now (1)` is "two
    // terms in a row" rather than a call with a parenthesized argument list.
    // Without this, the `next == '('` term-start test below read the `(-)` as
    // `self((-) %allowed)` and died with "Unknown prefix operator: (-)".
    // A user-declared or imported routine of the same name wins, as it does
    // everywhere else in this branch.
    let is_nullary_term_keyword = crate::parser::primary::ident::predicates::is_term_keyword(&name)
        && !crate::parser::stmt::simple::is_user_declared_sub(&name)
        && !crate::parser::stmt::simple::is_imported_function(&name);
    // A built-in or package-qualified type name (`Int (elem) @types`,
    // `IO::Path (elem) @types`) is a complete term: a following `(` starts an
    // infix, not the argument list of a call. A type is spelled with a capital
    // and a lowercase letter in its last component (`TEST-ITER-OPT args` is an
    // all-caps routine, and `Keccak $x, ...` still reads as a listop call).
    let is_type_like_name = name.rsplit("::").next().is_some_and(|last| {
        last.starts_with(|c: char| c.is_ascii_uppercase())
            && last.chars().any(|c| c.is_ascii_lowercase())
    }) && !crate::parser::stmt::simple::is_user_declared_sub(&name)
        && !crate::parser::stmt::simple::is_imported_function(&name);
    // A type's name is a complete term: a routine sharing it is reachable as
    // `&name` only.
    if call_names_a_type(&name, input) {
        return Ok((rest, type_term(name)));
    }
    // `if Foo::Bar { }`, `Foo::Bar == 3` of a name that nothing declares.
    if !std::ptr::eq(rest, r) && !ws_consumed_unspace {
        if let Some(call) = super::unknown_name::call_with_block(&name, input, r)
            .or_else(|| super::unknown_name::call_with_term(&name, input, r))
            .or_else(|| super::unknown_name::call_with_infix_word(&name, input, r))
        {
            return call;
        }
        super::unknown_name::refuse_infix(&name, r)?;
    }
    // `say=3`, `abs , 3`: rakudo decides both by the word alone.
    if rest.starts_with(['=', ' ', '\t', '\n'])
        && let Some(error) = super::bare_core_routine::error_before_operator(&name, rest)
    {
        return Err(error);
    }
    // `f=3`, `f+=3`: no argument of the routine `f`, but a write to its result.
    if super::infix_after_listop::assigns_to_result(rest)
        && !is_type_like_name
        && !is_nullary_term_keyword
        && !is_infix_word_op(&name)
        && !crate::parser::binds_term_name(&name)
        && !crate::parser::term_keywords_shadowable()
        && super::listop_head::is_routine(&name)
    {
        return Ok((rest, make_call_expr(name, input, Vec::new())));
    }
    if (!is_unshadowed_keyword(&name)
        // `my $x = repeat { ... } while $y`: no statement starts there.
        || name == "repeat"
        || super::lone_keyword::names_declared_routine(&name, input))
        && !is_declarator_head
        && !is_nullary_term_keyword
        // A declared type is a complete term. It can be called with adjacent
        // parentheses, but cannot gobble a following infix as a listop arg.
        && (!crate::parser::stmt::simple::is_user_declared_type(&name)
            || crate::parser::stmt::simple::is_user_declared_sub(&name))
        && (!crate::core_type_names::contains(&name)
            || crate::parser::stmt::simple::is_user_declared_sub(&name)
            || crate::parser::stmt::simple::is_imported_function(&name))
        // Nor can an enum's value: `A max 3`. The values of a block's enum are
        // recorded for the whole unit, so one that shadows a core routine
        // (`enum <all>`) stays a listop head: outside the block, it is one.
        && (!crate::parser::stmt::simple::is_user_declared_enum_value(&name)
            || crate::parser::stmt::simple::is_user_declared_sub(&name)
            || crate::core_routine_names::is_core_routine(&name))
        // An infix word (`before`, `eq`, `and`, ...) is refused as a listop
        // head UNLESS a `sub` of that exact name is declared and in scope —
        // this is term position (a fresh term is being parsed), so a
        // declared routine wins; the infix reading is unconditional at
        // OPERATOR position (`{1} before {2}`, `@a min @b`), a structurally
        // separate code path (the flat operator matchers in
        // `expr/operators.rs`/`expr/precedence/`) this branch cannot reach
        // either way.
        && (!is_infix_word_op(&name)
            || crate::parser::stmt::simple::is_user_declared_sub(&name)
            || opens_term(&name, input))
        && !r.is_empty()
        && !r.starts_with(';')
        && !r.starts_with('}')
        && !r.starts_with(')')
        && !r.starts_with(']')
        && !r.starts_with(',')
        && !rest.starts_with('.')
        && !(ws_consumed_unspace && r.starts_with('.') && !r.starts_with(".."))
        && !is_stmt_modifier_ahead(r)
        && !std::ptr::eq(rest, r)
    {
        // An `our` routine seen declared is known by its qualified name too.
        let is_user_sub = crate::parser::stmt::simple::is_user_declared_sub(&name)
            || crate::parser::stmt::simple::is_qualified_routine(&name);
        let is_user_prefix_sub = crate::parser::stmt::simple::is_user_declared_prefix_sub(&name);
        // Raku removed prefix/listop `int`; only `int(...)` should parse as the builtin.
        if name == "int" && !is_user_sub && !is_user_prefix_sub {
            return Ok((rest, Expr::BareWord(name)));
        }
        let is_imported_sub = crate::parser::stmt::simple::is_imported_function(&name);
        let call_name = if is_user_prefix_sub {
            format!("prefix:<{}>", name)
        } else {
            name.clone()
        };
        let next = r.chars().next().unwrap();
        // A hyphenated bareword that is NOT a declared sub is speculatively
        // treated as a forward-referenced sub (`do-thing { ... }` where
        // `do-thing` is defined later), so its listop arguments — including a
        // block — are gobbled. But when the name is a declared *type* (class,
        // role, grammar, enum), raku does NOT gobble a following block: it
        // belongs to the enclosing construct (e.g. `$x ~~ Sub-Test { ... }`
        // where `{ ... }` is the `if`/`when` body). Exclude declared types so
        // the block is not consumed as an argument. A qualified reference
        // (`TAP::Sub-Test`) registers under its short name, so also check the
        // final `::` component.
        let name_is_declared_type = crate::parser::stmt::simple::is_user_declared_type(&name)
            || name
                .rsplit_once("::")
                .is_some_and(|(_, tail)| crate::parser::stmt::simple::is_user_declared_type(tail));
        // A hyphenated bareword whose short name starts with an uppercase letter
        // is a *type* reference (`PB-Lottery::Ticket`, `Sub-Test`), not a
        // forward-referenced sub — even when the type is not declared here (e.g.
        // it comes from a not-yet-loaded dependency). raku never gobbles a block
        // after such a type, so `$x ~~ PB-Lottery::Ticket { ... }` keeps its
        // `{ ... }` as the enclosing `if`/`unless` body. Forward-ref subs
        // (`do-thing`, `strip-comment`) are lowercase and still gobble their args.
        let short_name = name
            .rsplit_once("::")
            .map(|(_, t)| t)
            .unwrap_or(name.as_str());
        let short_name_is_type = short_name.starts_with(|c: char| c.is_ascii_uppercase());
        // A declared enum *value* is a complete nullary term, never a
        // forward-referenced sub: `%streams{$_}.state !~~ header-c { ... }`
        // (Cro::HTTP2::GeneralParser) must leave the block to the enclosing
        // `if`, exactly like the declared-type exclusion above.
        let qualified_enum_member = name.rsplit_once("::").is_some_and(|(head, member)| {
            let head_is_enum_type = crate::parser::stmt::simple::is_user_declared_enum_type(head)
                || head.rsplit_once("::").is_some_and(|(_, short)| {
                    crate::parser::stmt::simple::is_user_declared_enum_type(short)
                });
            let head_is_type = crate::parser::stmt::simple::is_user_declared_type(head)
                || head.rsplit_once("::").is_some_and(|(_, short)| {
                    crate::parser::stmt::simple::is_user_declared_type(short)
                });
            (head_is_enum_type || head_is_type) && member.contains('-')
        });
        let name_is_enum_value = crate::parser::stmt::simple::is_user_declared_enum_value(&name)
            || crate::builtin_enum_consts::is_variant(&name)
            || qualified_enum_member;
        let hyphen_forward_call = !is_user_sub
            && !name_is_declared_type
            && !short_name_is_type
            && !name_is_enum_value
            && name.contains('-');
        // A lowercase package-qualified name that is no known type, enum value
        // or value term names a routine (`Base58::decode`), whose listop
        // argument may open with a glued prefix (`Base58::decode ~$/`), a
        // statement prefix that begins a term (`Pkg::run supply { ... }`) or
        // a pointy block.
        let qualified_routine_prefix_arg = !name_is_declared_type
            && !name_is_enum_value
            && super::qualified_call::names_routine(&name, short_name)
            && (starts_glued_prefix_arg(r)
                || super::qualified_call::starts_with_term_prefix(r)
                || super::qualified_call::starts_with_pointy_block_arg(r));
        if is_user_prefix_sub {
            // An operator's operand is positional: `s:foo` hands the Pair
            // `:foo` to `prefix:<s>`, not a named argument (Symbol).
            if let Ok((r2, arg)) = expression_no_sequence(r) {
                let arg = super::circumfix::positional_operand(arg);
                return Ok((r2, make_listop_expr(call_name, input, vec![arg])));
            }
        } else if is_user_sub || is_imported_sub {
            match make_call_expr_from_listop_args(r, input, call_name.clone()) {
                Ok(call) => return Ok(call),
                Err(err) if crate::parser::expr::precedence::term_adverb::is_refusal(&err) => {
                    return Err(err);
                }
                Err(_) => {}
            }
        }
        if hyphen_forward_call
            && let Ok((r2, expr)) = make_call_expr_from_listop_args(r, input, name.clone())
        {
            return Ok((r2, expr));
        }
        if !(is_type_like_name || is_user_sub || is_imported_sub || hyphen_forward_call)
            && (super::listop_head::is_undeclared_listop(&name)
                || super::listop_head::is_unknown_name_with_block(&name, r))
            // `if foo { ... }`: the block is the statement's.
            && !((r.starts_with('{') || r.starts_with("->") || r.starts_with("<->"))
                && crate::parser::expr::precedence::brace_goal::block_is_the_statements())
            && let Ok((r2, expr)) = make_call_expr_from_listop_args(r, input, name.clone())
        {
            return Ok((r2, expr));
        }
        // `f == 3` of a routine `f`: the operator stands where rakudo looks for
        // the first argument.
        if !is_type_like_name
            && !is_user_prefix_sub
            && !name_is_enum_value
            && !crate::parser::stmt::simple::is_user_declared_value_term(&name)
            && !crate::parser::stmt::simple::is_imported_value_term(&name)
            && !crate::parser::term_keywords_shadowable()
            && (is_user_sub || is_imported_sub || super::listop_head::is_undeclared_listop(&name))
            && rest.starts_with(char::is_whitespace)
        {
            super::infix_after_listop::refuse(r)?;
        }
        // A type name followed by a bare anonymous sigil that ends at a
        // closing delimiter (`[@ Int @]`, `(Int @)`) is not a call of the
        // type with an anonymous variable: the sigil belongs to what follows
        // (a user circumfix's closer).
        let type_before_bare_sigil = is_type_like_name
            && matches!(next, '$' | '@' | '%')
            && r[next.len_utf8()..].chars().next().is_none_or(|c| {
                c.is_whitespace() || matches!(c, ']' | ')' | '}' | '>' | ',' | ';')
            });
        // `Int max 1`: a type name is a complete term, so the word after it is
        // the infix, never the routine `max`; nor is `%%` in `Int %% 2` a hash.
        let type_before_infix_word = is_type_like_name
            && (r.starts_with("%%")
                || crate::parser::primary::ident::predicates::starts_with_extrema_infix(r));
        // A package-qualified name that is no declared type
        // (`SDL::GetTextureBlendMode ($!texture, $mode)`, a routine of a
        // package that may not be loaded here) followed by a spaced
        // parenthesized list is a call of that routine, as in raku. The
        // set-operator spellings (`IO::Path (elem) @types`, `(-)`, ...) are
        // never an argument list, which keeps a qualified type an infix operand.
        let unknown_qualified_call_paren = next == '('
            && name.contains("::")
            && !name_is_declared_type
            && r.find(')').is_some_and(|close| {
                !matches!(
                    r[1..close].trim(),
                    "elem"
                        | "cont"
                        | "-"
                        | "|"
                        | "&"
                        | "^"
                        | "+"
                        | "."
                        | "<"
                        | ">"
                        | "<="
                        | ">="
                        | "<+"
                        | "<-"
                        | "<."
                        | ">."
                        | "(<=)"
                )
            });
        // Only trigger if next token starts a term (not an operator)
        if !type_before_bare_sigil
            && !type_before_infix_word
            && (next == '$'
            || next == '@'
            || next == '%'
            || (next == '&' && !starts_ampersand_infix(r))
            || next == ':'
            || next == '\''
            || next == '"'
            || next == '\u{00AB}'
            || next == '\u{2018}'
            || next == '\u{2019}'
            || next == '\u{201A}'
            || next == '\u{201C}'
            || next == '\u{201D}'
            || next == '\u{201E}'
            || next == '\u{FF62}'
            || (next == '(' && (!is_type_like_name || unknown_qualified_call_paren))
            || (next == '\\' && r.starts_with("\\("))
            || next.is_ascii_digit()
            // `color .5, .01`: a number, where `color .5` of a type name is a
            // malformed method call (#24891).
            || (!is_type_like_name && starts_dotted_number(r))
            // A Unicode numeric literal (vulgar fraction `⅔`, superscript, ...)
            // also starts a term, so `atan2 ⅔, ⅓` parses as a call rather than
            // stranding the fraction as a separate statement.
            || crate::ucd::numeric::unicode_rat_value(next).is_some()
            || crate::ucd::numeric::unicode_numeric_int_value(next).is_some()
            // A hyper-prefix operator (`+«`, `-«`, `~«`, `+<<`, ...) is an
            // unambiguous term start — the hyper marker can never begin an
            // infix continuation — so `unique +«(1,2,2,3)` parses as a call.
            // (A bare `+`/`-` is left out on purpose: `pi - 1` must stay a
            // subtraction, which needs term-vs-listop knowledge we lack here.)
            || starts_hyper_prefix_op(r)
            || starts_bool_prefix_arg(r)
            || starts_slip_prefix_arg(r)
            || qualified_routine_prefix_arg
            || starts_with_term_keyword(r)
            // A named unary builtin takes a glued string/numeric prefix as its
            // argument: `trim ~$cell`, `uc ~$x` are `trim(~$cell)`, `uc(~$x)`,
            // not the bareword concatenated with `~$cell`. The glue (no space
            // between the sigil and the term) separates it from the infix.
            || (crate::parser::primary::ident::predicates::is_named_unary_builtin(&name)
                && (starts_glued_prefix_arg(r) || starts_glued_prefix_chain_arg(r)))
            // After whitespace, `[` opens an array literal or a reduction
            // (`flip [~] 1, 2`, `uc [~] <a b>`) for a named unary builtin:
            // `flip [~] ...` is `flip([~] ...)`, not `flip ~ ...`.
            || (next == '['
                && crate::parser::primary::ident::predicates::is_named_unary_builtin(&name))
            // A quote construct (`q:to/END/`, `qw<>`, `Q/…/`, …) starts a term,
            // so `undeclared-sub q:to/END/` is a no-paren listop call.
            || crate::parser::primary::ident::predicates::starts_with_quote_construct(r)
            || crate::parser::stmt::simple::match_user_declared_term_symbol(r).is_some()
            // A bareword fat-arrow pair (`key => $v`) is unambiguously a Pair,
            // so a preceding known/builtin listop takes it as an argument:
            // `samewith key => $v` is `samewith(key => $v)`.
            || crate::parser::primary::ident::predicates::next_is_bareword_fat_arrow_pair(r)
            // A plain bareword term (`color White`) is a listop argument too:
            // an undeclared identifier followed by another bareword is a no-paren
            // call `color(White)`, matching raku (both then undeclared at runtime).
            // mutsu already gobbles `$`/digit/quoted args here — this closes the
            // bareword gap so `:fill-color(color White)` parses structurally.
            || crate::parser::primary::ident::predicates::next_word_is_listop_bareword_arg(r)
            || hyphen_forward_call
            || is_user_sub
            || is_imported_sub
            || crate::parser::stmt::simple::is_known_call(&name)
            || crate::parser::primary::ident::predicates::next_word_is_builtin_term_op(r)
            // `WHAT {...}` / `HOW {...}` / `VAR {...}` etc: a bare `{` right
            // after one of these prefix pseudo-routines is unambiguously its
            // hash-literal/block argument (see `is_prefix_pseudo_op`), unlike
            // the general "does a following block belong to me or to the
            // enclosing construct" ambiguity this fallback otherwise avoids.
            || (next == '{'
                && crate::parser::primary::ident::predicates::is_prefix_pseudo_op(&name)))
            && let Ok((r2, arg)) = parse_listop_arg(r)
        {
            let (r2, invocant_colon_call) =
                try_parse_no_paren_invocant_colon_call(&name, arg.clone(), r2)?;
            if let Some(method_call) = invocant_colon_call {
                return Ok((r2, method_call));
            }
            // For user subs, collect comma-separated args
            if is_user_prefix_sub {
                let (r2, arg) = expression_no_sequence(r)?;
                return Ok((r2, make_listop_expr(call_name, input, vec![arg])));
            }
            if is_user_sub || is_imported_sub || hyphen_forward_call {
                return make_call_expr_from_listop_args(r, input, call_name);
            }
            // Known builtin calls like `defined`, `elems` take a single arg
            // in expression context (no comma-separated multi-arg collection).
            if !is_imported_sub
                && !hyphen_forward_call
                && crate::parser::stmt::simple::is_known_call(&name)
            {
                // A trailing comma before a terminator is swallowed, as the
                // listop loop below does: `lc "A",;` is `lc("A")`.
                let r2 = consume_trailing_comma(r2);
                return Ok((r2, make_listop_expr(call_name, input, vec![arg])));
            }
            let mut args = vec![arg];
            let mut rest_after = r2;
            loop {
                let (r3, _) = ws(rest_after)?;
                // Adjacent colonpairs without commas: `foo :a :b, "x"` / `foo :a:b, "x"`.
                if let Some((r4, adverb)) =
                    crate::parser::primary::ident::listop::try_adjacent_colonpair_arg(r3)
                {
                    args.push(adverb);
                    rest_after = r4;
                    continue;
                }
                if !r3.starts_with(',') {
                    break;
                }
                let r3 = &r3[1..];
                let (r3, _) = ws(r3)?;
                // Trailing comma ends the argument list; a statement modifier is
                // one of its terminators (`die sprintf "%s", 1, if @c;` — the
                // comma is an empty list slot). See the same guard in the
                // builtin-listop loop above and in `listop.rs`.
                if r3.starts_with(';')
                    || r3.starts_with('}')
                    || r3.starts_with(')')
                    || r3.starts_with(']')
                    || r3.is_empty()
                    || is_stmt_modifier_ahead(r3)
                {
                    // The trailing comma belongs to this call's argument list.
                    rest_after = r3;
                    break;
                }
                let (r3, next_arg) = parse_listop_arg(r3)?;
                args.push(next_arg);
                rest_after = r3;
            }
            return Ok((rest_after, make_listop_expr(call_name, input, args)));
        }
    }

    let rest_trimmed = rest.trim_start();
    let is_terminator = rest_trimmed.starts_with(';')
        || rest_trimmed.starts_with('}')
        || rest_trimmed.starts_with(')')
        || rest_trimmed.starts_with(']')
        || is_stmt_modifier_ahead(rest_trimmed)
        || rest_trimmed.is_empty();
    // For zero-arg bare-word functions (e.g. slurp, set), a following '.'
    // means a method call on the result, so treat it as a terminator too.
    let is_terminator_or_dot = is_terminator || rest_trimmed.starts_with('.');

    let bare_core_routine =
        (is_terminator || rest.starts_with(['.', ','])) && names_core_routine(&name);
    if bare_core_routine && let Some(error) = bare_routine_error(&name, rest) {
        return Err(error);
    }

    // User-declared and imported subs can be called with no args as bare words
    // in statement position (e.g., `make-temp-dir;`). A declared enum value of
    // the same name is a term, and a bare identifier names the term before it
    // names `&name`: with `enum U <minutes>` and `sub minutes($n)` both in
    // scope, `timeunit(3, minutes)` passes the enum value (TimeUnit).
    if (crate::parser::stmt::simple::is_user_declared_sub(&name)
        || crate::parser::stmt::simple::is_imported_function(&name))
        && !crate::parser::stmt::simple::is_user_declared_enum_value(&name)
        // A comma ends a no-arg call too (`:$user = generate-key, :$host`): left
        // as a BareWord it would resolve at run time in the *caller's* scope, which
        // cannot see a module's lexical sub (Email::MessageID). A capitalised name is a type object.
        && (is_terminator
            || (rest_trimmed.starts_with(',')
                && !name.starts_with(char::is_uppercase)))
    {
        let args = vec![callsite_line_arg(current_line_number(input))];
        let call = make_listop_expr(name.clone(), input, args);
        // `foo , 1`: after whitespace the name is a list operator, whose
        // arguments do not start with a comma.
        if let Some(after) = rest_trimmed.strip_prefix(',')
            && rest_trimmed.len() < rest.len()
            && (crate::parser::stmt::simple::is_user_declared_sub(&name)
                || crate::parser::stmt::simple::is_imported_function(&name))
        {
            return Err(PError::fatal_infix_in_term_position(",", after));
        }
        return Ok((rest, export_term_or_call(&name, call)));
    }

    // A core routine whose parameters are ALL optional is a real zero-arg call
    // when nothing follows it, not a bare word: `sleep;` must sleep forever and
    // `my $x = exit;` must exit rather than binding the string "exit" and
    // letting execution carry on. A following `.` counts as "nothing follows"
    // because it is a method call on the result (`slurp.lines`). Routines that
    // genuinely need an argument are absent from the table and keep falling
    // through to the bareword/X::Obsolete path below. See
    // [`is_zero_arg_callable_builtin`] for how the table was measured.
    // …unless a lexical enum value shadows the routine, in which case the name is
    // that value: with `my enum Dir <asc sort desc>` in scope, `sort.value` is the
    // enum value's `.value`, not `sort().value` on an empty sort.
    if is_terminator_or_dot
        && is_zero_arg_callable_builtin(&name)
        && !crate::parser::stmt::simple::is_user_declared_enum_value(&name)
    {
        return Ok((rest, make_listop_expr(name, input, vec![])));
    }

    // The same rescue, but UNGATED: these four must compile to a zero-arg call
    // even when what follows is not a statement terminator.
    //
    // `callframe`/`caller` are term-like functions. A bare `return` in
    // EXPRESSION position (`$err and return;`) transfers control with Nil, so it
    // has to raise the return control exception rather than resolve to an inert
    // BareWord — that resolved to the `&return` routine object and fell through,
    // so Text::CSV's `$error and return;` guard kept executing the rest of the
    // sub. `return-rw` gets the same treatment. A user-declared `\return` term
    // never reaches this fallback (term_literals resolves it first).
    if matches!(
        name.as_str(),
        "callframe" | "caller" | "return" | "return-rw"
    ) {
        return Ok((rest, make_listop_expr(name, input, vec![])));
    }

    // `lc .contains('x')` (whitespace, then a topic method call) is a call with
    // an argument: the `.method` term, i.e. `lc($_.contains('x'))`.
    if matches!(name.as_str(), "ord" | "chr" | "lc" | "uc" | "abs")
        && rest.starts_with(char::is_whitespace)
        && rest_trimmed.starts_with('.')
        && rest_trimmed[1..].starts_with(crate::parser::helpers::is_raku_identifier_start)
        && let Ok((r2, arg)) = parse_listop_arg(rest_trimmed)
    {
        return Ok((r2, make_listop_expr(name, input, vec![arg])));
    }
    if bare_core_routine {
        return Ok((rest, make_listop_expr(name, input, vec![])));
    }

    // Method-like: .new, .elems etc. is handled at expression level
    let is_imported_function = crate::parser::is_imported_function(&name);
    let expr = Expr::BareWord(name);
    let expr = match expr {
        Expr::BareWord(name)
            if crate::parser::term_keywords_shadowable() || is_imported_function =>
        {
            crate::ast::parsed::imported_term(name)
        }
        other => other,
    };
    Ok((rest, expr))
}

/// The optional loop label after an expression-position `next` / `last` /
/// `redo` (`$ok ?? ... !! (next LEVEL)`, Rakudo-Type-Introspection): the same
/// label rule the statement forms (`next_stmt` and friends) apply. Without it
/// the label was left behind as a stray bareword and the enclosing labeled
/// loop failed to parse.
/// `proceed |c` / `succeed |c`, whose control transfer must stay a statement
/// of the enclosing block: with an empty argument list this is the plain
/// control transfer; a non-empty one has no candidate, so it is rejected
/// rather than silently dropped.
pub fn slipped_control_stmt(name: &str, slip: Expr, flow: Stmt) -> Stmt {
    Stmt::If {
        cond: slip_arg_count(slip),
        then_branch: vec![reject_slipped_args(name)],
        else_branch: vec![flow],
        binding_var: None,
        is_statement_modifier: true,
        is_unless: false,
        with_kind: None,
    }
}

/// Whether `input` starts with a number that has no digits before its dot.
// Cost: O(1).
fn starts_dotted_number(input: &str) -> bool {
    input
        .strip_prefix('.')
        .is_some_and(|digits| digits.starts_with(|c: char| c.is_ascii_digit()))
}

fn slip_arg_count(slip: Expr) -> Expr {
    Expr::MethodCall {
        target: Box::new(Expr::ArrayLiteral(vec![slip])),
        name: Symbol::intern("elems"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

fn reject_slipped_args(name: &str) -> Stmt {
    Stmt::Die(Expr::Literal(crate::ast::Literal::str(format!(
        "Cannot resolve caller {name}: too many positionals passed"
    ))))
}

fn control_flow_label(input: &str) -> (&str, Option<String>) {
    let Ok((after_ws, _)) = ws(input) else {
        return (input, None);
    };
    if after_ws.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && let Ok((r, label)) = crate::parser::stmt::ident_pub(after_ws)
        && is_loop_label_name(&label)
    {
        return (r, Some(label));
    }
    (input, None)
}

/// The callee of a call `PSEUDO::name(...)`: the pseudo-stash lookup
/// `PSEUDO::<name>` with the *sigilless* key, as rakudo reads it. For a routine
/// name that key is absent (only `&name` is in the stash), so the call dies
/// with Nil's `CALL-ME` failure, as on rakudo (whose `CORE::`/`SETTING::`
/// spelling dies too, with an internal `BOOTCode` error); `&CORE::uc(...)` is
/// the way to call the routine. `GLOBAL::` names an ordinary package (and
/// reports its own "Could not find symbol"), `PROCESS::` and `COMPILING::`
/// resolve through their own paths, and a member with a further `::`
/// (`CORE::X::AdHoc`) is a nested package name, not a stash key.
fn pseudo_stash_member(name: &str) -> Option<Expr> {
    let (package, member) = name.split_once("::")?;
    if member.is_empty()
        || member.contains("::")
        || matches!(package, "GLOBAL" | "PROCESS" | "COMPILING")
        || !crate::parser::primary::var::is_pseudo_package(package)
    {
        return None;
    }
    Some(Expr::Index {
        target: Box::new(Expr::PseudoStash(format!("{package}::"))),
        index: Box::new(Expr::Literal(crate::ast::Literal::str(member.to_string()))),
        is_positional: false,
        spelling: Default::default(),
    })
}

/// The index expression for `MY::<...>`-style angle subscripts: several
/// whitespace-separated words form a slice (`MY::<$x $y>`), a single word (or
/// text containing a nested `<`, e.g. `&infix:<+>`) stays one literal key.
pub(super) fn stash_angle_index(symbol: &str) -> Expr {
    let words: Vec<&str> = symbol.split_whitespace().collect();
    if words.len() > 1 && !symbol.contains('<') {
        Expr::ArrayLiteral(
            words
                .into_iter()
                .map(|w| Expr::Literal(crate::ast::Literal::str(w.to_string())))
                .collect(),
        )
    } else {
        Expr::Literal(crate::ast::Literal::str(symbol.to_string()))
    }
}

/// Record that a `while` / `until` / `loop` / `repeat` statement stands as a
/// term without a `do` in front of it (`(while COND { ... })`).
fn mark_bare_term(stmt: &mut crate::ast::Stmt) {
    match stmt {
        crate::ast::Stmt::While { is_bare_term, .. }
        | crate::ast::Stmt::Loop { is_bare_term, .. } => *is_bare_term = true,
        crate::ast::Stmt::Ast(node) => node.mark_bare_loop_term(),
        _ => {}
    }
}

/// The fatal compile error for a placeholder variable used directly inside a
/// `start { ... }` block, which takes no signature.
// Cost: O(1).
fn start_block_placeholder_error(placeholder: &str) -> PError {
    let exception =
        crate::ast::compile_error::CompileError::placeholder_scope("block", placeholder);
    // Spell the message in the `"X::Type: text"` convention as well as
    // attaching the structured exception, so an expression-level caller that
    // rebuilds the error keeps the class (see
    // `placeholder_overrides_signature_error`).
    let message = format!(
        "X::Placeholder::Block: {}",
        crate::ast::stray_placeholders::signatureless_block_message(placeholder)
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// The rest of a `sub` after its keyword, in term position: an anonymous
/// routine (`sub { }`, `sub ($x) { }`, `sub is rw { }`) or a named one
/// (`sub foo { }`, which also declares it). `None` when `sub(` is a call of a
/// routine named `sub`. Shared with a slang's `routine-def` shim, so a slang
/// keyword (`lambda`, `λ`) reads the same forms.
// Cost: the parse of the routine.
pub fn sub_after_keyword(rest: &str) -> Result<Option<(&str, Expr)>, PError> {
    let (r, _) = ws(rest)?;
    let named = r;
    let r = strip_null_decl_name_marker(r);
    // `sub :: is rw { }`: after the empty name a word can only be a trait.
    // `sub ::x { }` declares `x`, which the declaration rules read.
    let names_routine = crate::parser::stmt::sub::after_leading_name_colons(named) != named;
    if r.len() < named.len() && !names_routine && !r.starts_with(['{', '(']) {
        return super::anon_sub::parse_null_named_sub(r).map(Some);
    }
    if r.starts_with('{') {
        let (r, body) = parse_block_body_routine(r)?;
        // `sub { }` is a routine boundary (unlike bare blocks)
        return Ok(Some((
            r,
            crate::parser::stmt::sub::anon_routine_with_also(Expr::AnonSub {
                body,
                is_rw: false,
                is_raw: false,
                is_block: false,
                doc: Default::default(),
            }),
        )));
    }
    // A NAMED sub in expression position (`my $s = sub foo {...}`)
    // is a full declaration in Raku: it installs `&foo` lexically AND
    // evaluates to the routine object (whose `.name` is "foo").
    // Delegate to the statement sub-decl parser and wrap in `DoStmt` —
    // the compiler's do-expr `SubDecl` arm registers the routine and
    // loads `&NAME` as the expression value.
    if crate::parser::stmt::parse_sub_name_pub(r).is_ok()
        && let Some((r_decl, stmt)) = unless_refused(crate::parser::stmt::sub_decl_body_pub(r))?
    {
        // `sub foo { ... }(args)` as a term: declare `foo` in the enclosing
        // scope (the `DoStmt` of the declaration evaluates to `&foo`) and
        // call that value, so `foo` stays visible after the expression
        // (#20493).
        let expr = match stmt {
            Stmt::Ast(node) => match *node {
                crate::ast::parsed::ParsedStmt::ImmediateCall { decl, args } => Expr::CallOn {
                    target: Box::new(Expr::DoStmt(decl)),
                    args,
                },
                other => Expr::DoStmt(Box::new(Stmt::Ast(Box::new(other)))),
            },
            stmt => Expr::DoStmt(Box::new(stmt)),
        };
        return Ok(Some((r_decl, expr)));
    }
    crate::parser::stmt::control::refuse_word_after_routine_name(r)?;
    // sub with params: sub ($x, $y) { ... }
    if r.starts_with('(') {
        match parse_anon_sub_with_params(r) {
            Ok((r2, params_body)) => return Ok(Some((r2, params_body))),
            Err(err) if err.is_fatal() && !rest.starts_with('(') => return Err(err),
            Err(err) => {
                // `sub(` without whitespace can be a call to a routine named `sub`.
                // Keep anonymous-sub diagnostics for `sub (...)` forms, but fall through
                // for tight-call syntax so generic call parsing can handle it.
                if !rest.starts_with('(') {
                    return Err(PError {
                        messages: merge_expected_messages(
                            "expected anonymous sub parameter list/body",
                            &err.messages,
                        ),
                        remaining_len: err.remaining_len.or(Some(r.len())),
                        exception: err.exception,
                    });
                }
            }
        }
    }
    // sub not followed by { or ( in expression context — not valid.
    if rest.starts_with('(') {
        // Let generic identifier/call parsing handle `sub(...)` call syntax.
    } else if crate::parser::stmt::parse_sub_name_pub(r).is_err() {
        // A bare anonymous `sub` with neither a signature nor a block is a
        // missing block (`for () { sub }` -> X::Syntax::Missing, what =>
        // 'block'). A *named* forward sub without a body (`sub foo;`) is a
        // separate X::UnitScope::Invalid handled by the statement path, so
        // only fire here for the anonymous case.
        return Err(missing_block_error(r));
    } else {
        return Err(PError::expected_at("anonymous sub body '{' or '('", r));
    }
    Ok(None)
}

/// `X::Syntax::Missing` for an anonymous `sub` that has no block at `at`.
// Cost: O(1).
pub(super) fn missing_block_error(at: &str) -> PError {
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("block".to_string()),
    );
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str("Missing block".to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Missing"),
        attrs,
    );
    PError::fatal_with_exception_at(
        crate::parser::parse_result::MISSING_BLOCK.to_string(),
        Box::new(ex),
        at,
    )
}

/// A declaration read as a term: `None` where it is none, the error where it is
/// one that is refused.
// Cost: O(1).
fn unless_refused(parsed: PResult<'_, Stmt>) -> Result<Option<(&str, Stmt)>, PError> {
    match parsed {
        Ok(found) => Ok(Some(found)),
        Err(error) if error.is_fatal() => Err(error),
        Err(_) => Ok(None),
    }
}

/// The comma-separated arguments of a `die` call, each one expression; a
/// trailing comma ends the list.
// Cost: O(n), n = source length of the arguments.
fn die_call_args(input: &str) -> PResult<'_, Vec<Expr>> {
    let mut items = Vec::new();
    let (mut r, first) = expression(input)?;
    items.push(first);
    loop {
        let (r2, _) = ws(r)?;
        let Some(after) = r2.strip_prefix(',') else {
            return Ok((r, items));
        };
        if after.starts_with(',') {
            return Ok((r, items));
        }
        let (after, _) = ws(after)?;
        if crate::parser::stmt::assign::comma_list_ends_here(after) {
            return Ok((after, items));
        }
        let (next_r, next) = expression(after)?;
        items.push(next);
        r = next_r;
    }
}

/// A keyword that still reads as one: not a loop-control word (`next`,
/// `last`, `redo`) that a routine of the same name in scope shadows. Such a
/// routine is called as a listop (`next floor($x) - 1, { ... }`, Date::Calendars'
/// `Algorithms`), as the statement and bare-term forms already decide.
// Cost: O(s), s = open parser scopes (only for those three names).
fn is_unshadowed_keyword(name: &str) -> bool {
    is_keyword(name)
        && !(matches!(name, "next" | "last" | "redo")
            && crate::parser::stmt::simple::is_user_declared_sub(name))
}

/// A control statement read as a term: its own fatal error is the diagnosis
/// (`do given 5 { when 3 { } when 4 { } }`: "Strange text after block"), and so
/// is one of the code in its block (`do given 5 { say 1 2 }`); any other failure
/// lets the word at `input` be read as something else.
// Cost: O(n), n = length of the text before the error.
fn control_statement_term<'a>(
    input: &str,
    read: PResult<'a, Stmt>,
) -> Result<Option<(&'a str, Stmt)>, PError> {
    match read {
        Ok(found) => Ok(Some(found)),
        Err(error) if error.is_fatal() => Err(error),
        Err(error) => {
            let failed_at = error
                .remaining_len
                .and_then(|left| input.len().checked_sub(left))
                .and_then(|read| input.split_at_checked(read))
                .filter(|(read, _)| read.contains(" {"));
            let Some((_, tail)) = failed_at else {
                return Ok(None);
            };
            match crate::parser::unclosed::error_at(tail) {
                Some(unclosed) => Err(unclosed),
                None if error.names_exception() => Err(error.hardened()),
                None => Ok(None),
            }
        }
    }
}

/// Whether `s` opens a control statement (`if`, `for`, ...) that a statement
/// prefix in term position (`do for ...`, `react for ...`) takes whole.
fn starts_with_control_statement(s: &str) -> bool {
    ["if", "unless", "given", "for", "while", "until"]
        .iter()
        .any(|kw| {
            s.starts_with(kw)
                && !s
                    .as_bytes()
                    .get(kw.len())
                    .is_some_and(|&c| c.is_ascii_alphanumeric() || c == b'_' || c == b'-')
        })
}

/// Whether `input` starts, with the infix word `name`, where only a term can
/// go: behind an opening bracket, a separator, a symbolic operator or the name
/// of a routine, or at the start of the unit. rakudo reads a call there:
/// `x 3`, `1 + eq 3`, `say x 3`.
// Cost: O(p), p = the length of the unit text before `input`.
fn opens_term(name: &str, input: &str) -> bool {
    if name == "not" {
        return false;
    }
    let Some((text, _)) = crate::parser::primary::unit_text_at(input) else {
        return false;
    };
    let before = text.get(..text.len() - input.len()).unwrap_or_default();
    // The first argument of a routine: `say x 3`.
    if super::listop_head::ends_before_arguments(before) {
        return true;
    }
    let before = before.trim_end();
    before.is_empty() || before.ends_with([';', '{', '(', '[', ',', '=', '+'])
}

/// Whether `input` is at the start of a statement: nothing but blanks since
/// the previous `;`, `{` or `}`, or since the `(` or `[` of a list of
/// statements (or the start of the unit). A position whose
/// unit text is not known counts as a statement start.
// Cost: O(p), p = the length of the unit text before `input`.
fn opens_statement(input: &str) -> bool {
    let Some((text, _)) = crate::parser::primary::unit_text_at(input) else {
        return true;
    };
    // `unit_text_at` answers only for a suffix of the unit's text.
    let before = text
        .get(..text.len() - input.len())
        .unwrap_or_default()
        .trim_end();
    // The arguments of a call `f(` are an expression, not statements.
    let in_parens = before.strip_suffix('(').is_some_and(|outside| {
        !outside.ends_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
    });
    in_parens
        || before.ends_with([';', '{', '}', '['])
        || before.is_empty()
        // Behind a comment, the statement parser knows where it started.
        || (before.lines().next_back().is_some_and(|line| line.contains('#'))
            && crate::parser::stmt::starts_at(input))
}

/// Whether `name(...)` invokes a type rather than a routine: rakudo reads the
/// name of a type it knows here as that type, so a `sub` of the same name is
/// reachable as `&name(...)` only. The coercers the compiler spells as routine
/// calls (`Int(...)`) keep their `Call`; the VM never gives those to a user's
/// routine.
///
/// A type of the program is one where the unit spells a routine of its name at
/// all: a `sub` declared further down or an `&name` variable, which no scope
/// lists here, does not take the call either.
// Cost: O(s + log t), s = open scopes, t = core type names; O(u) more, u = the
// unit's length, for the name of a type of the program.
fn call_names_a_type(name: &str, input: &str) -> bool {
    use crate::parser::stmt::simple::{is_imported_function, is_user_declared_sub};
    let of_program = crate::parser::stmt::simple::is_user_declared_type(name);
    if is_user_declared_sub(name) || is_imported_function(name) {
        return of_program || crate::core_type_names::contains(name);
    }
    of_program && unit_spells_routine(name, input)
}

/// Whether the text of the unit `input` is a rest of holds `sub name` or
/// `&name`, `name` without its package.
// Cost: O(u), u = the unit's length.
fn unit_spells_routine(name: &str, input: &str) -> bool {
    let Some((text, _)) = crate::parser::primary::unit_text_at(input) else {
        return false;
    };
    let short = name.rsplit("::").next().unwrap_or(name);
    text.match_indices(short).any(|(at, _)| {
        let before = &text[..at];
        let ends = !text[at + short.len()..]
            .starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | ':'));
        ends && (before.ends_with('&') || before.trim_end().ends_with("sub"))
    })
}

/// The term a type's name reads as when a routine shares the name
/// ([`call_names_a_type`]). A type of the program is resolved in its scope; a
/// core type is itself, so the routine cannot answer for the bare word.
// Cost: O(s), s = open scopes.
fn type_term(name: String) -> Expr {
    if crate::parser::stmt::simple::is_user_declared_type(&name) {
        return Expr::BareWord(name);
    }
    Expr::Literal(crate::ast::Literal::package(Symbol::intern(&name)))
}

/// Where a statement that ends at `input` ends together with the modifiers
/// after it: before a `;`, or at whatever else follows the blanks. An error in
/// a modifier itself comes first.
// Cost: O(n), n = length of the modifiers.
fn end_of_modified(input: &str) -> Result<&str, PError> {
    let nothing = Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL));
    let Some((rest, _)) = crate::parser::parse_result::matched(
        crate::parser::stmt::modifier::parse_statement_modifier(input, nothing),
    )?
    else {
        return Ok(ws(input)?.0);
    };
    let (next, _) = ws(rest)?;
    Ok(match next.starts_with(';') {
        true => &input[input[..input.len() - next.len()].trim_end().len()..],
        false => next,
    })
}
