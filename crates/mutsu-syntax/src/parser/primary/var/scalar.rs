/// Scalar variable parsing ($-sigil) and related block forms.
///
/// Covers `$var`, `$*dyn`, `$?compile`, `$.attr`, `$<cap>`, `$(block)`,
/// symbolic derefs `$::("name")`, and variable name parsing for interpolation.
use std::sync::atomic::{AtomicU64, Ordering};

use crate::ast::Expr;
use crate::parser::helpers::{is_raku_identifier_continue, is_raku_identifier_start, ws};
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

use super::adverb::parse_var_name_adverb_suffixes;
use super::ident::{
    parse_ident_with_hyphens, parse_interpolation_qualified_ident_with_hyphens_or_empty,
    parse_qualified_ident_prefix_with_hyphens, parse_qualified_ident_with_hyphens,
};
use super::perl5::perl5_var_error;

static ANON_STATE_COUNTER: AtomicU64 = AtomicU64::new(0);

/// Mint a fresh anonymous-state variable name (one per source occurrence of a
/// bare `$`) and record it in the current lexical scope, which turns it into an
/// implicit `state` declaration at the top of the enclosing block — Raku's bare
/// `$` IS a `state` variable of that block, so its cell belongs to the block's
/// clone. See `simple::take_anon_state_decls` for why that (rather than a
/// parallel per-call store) is how the reset semantics are obtained. Also used
/// by the assignment-statement parser for a bare-`$` assignment target, which
/// otherwise collapsed every occurrence onto one shared `__ANON_STATE#` name.
pub(in crate::parser) fn mint_anon_state_name() -> String {
    let name = fresh_anon_state_name(crate::parser::stmt::simple::anon_state_is_per_call());
    crate::parser::stmt::simple::record_anon_state_name(&name);
    name
}

/// A fresh anonymous-state variable name that no scope records: the name the
/// RakuAST lowering gives a `VarDeclaration::Anonymous`, which declares it
/// itself. `per_call` names the variant of a block nested below a routine
/// body (see [`mint_anon_state_name`]).
// Cost: O(1).
pub fn fresh_anon_state_name(per_call: bool) -> String {
    let id = ANON_STATE_COUNTER.fetch_add(1, Ordering::Relaxed);
    if per_call {
        format!("__ANON_STATE#PC_{id}__")
    } else {
        format!("__ANON_STATE#{id}__")
    }
}

/// Whether `rest`, the text after a bare `$`, starts a named placeholder
/// (`$:foo`): the `:` directly followed by an identifier. That `$` is the
/// twigil's sigil, not a bare-`$` anonymous state variable, so a statement
/// parser that speculatively read it as an assignment target must not mint a
/// state name for it (the name would stay recorded in the scope after the
/// attempt failed and declare a variable nobody wrote).
// Cost: O(1).
pub(in crate::parser) fn starts_named_placeholder(rest: &str) -> bool {
    rest.strip_prefix(':')
        .and_then(|after| after.chars().next())
        .is_some_and(is_raku_identifier_start)
}

/// Whether `rest`, the text after a `$` that `var_name` read as the bare
/// anonymous `__ANON_STATE#`, makes that `$` an assignment target of its own,
/// so a statement parser should mint it a per-occurrence state name.
///
/// Not when the `$` is really the sigil of something else:
/// - a named placeholder (`$:foo`, see [`starts_named_placeholder`]);
/// - a positional match variable (`$0`, `$1`): `var_name` has no arm for a
///   digit, so it hands back `__ANON_STATE#` with the digits still in `rest`.
///   A speculative assignment parse of `$a += $0` reached the `$0` this way,
///   and the minted name stayed recorded in the scope after the attempt
///   failed, declaring a `state` nobody wrote. The enclosing block then reset
///   that state on every entry: about 3.5k instructions per iteration of a
///   loop whose body reads `$0`;
/// - a `.` / subscript follows: there the collapsed `__ANON_STATE#` is
///   load-bearing (`$.attr op= …` resolves it to `self`; `$<x>` keeps its
///   historical target).
// Cost: O(1).
pub(in crate::parser) fn bare_dollar_is_assign_target(rest: &str) -> bool {
    !starts_named_placeholder(rest)
        && !rest.as_bytes().first().is_some_and(u8::is_ascii_digit)
        && !matches!(
            rest.trim_start().as_bytes().first(),
            Some(b'.') | Some(b'[') | Some(b'{') | Some(b'<')
        )
}

/// Build a string concatenation expression: left ~ right
fn concat_exprs(left: Expr, right: Expr) -> Expr {
    Expr::Binary {
        left: Box::new(left),
        op: TokenKind::Tilde,
        right: Box::new(right),
        form: Default::default(),
    }
}

/// The symbolic variable `$::("name")`, `@::("pkg")::name::($dyn)` whose text
/// after `::(` is `input`.
// Cost: O(n), n = length of the name's source.
pub(super) fn symbolic_variable<'a>(input: &'a str, sigil: &str) -> PResult<'a, Expr> {
    let (after_expr, first_expr) = crate::parser::expr::expression(ws(input)?.0)?;
    let (after_expr, _) = ws(after_expr)?;
    let (rest, _) = parse_char(after_expr, ')')?;
    let tail = static_tail(rest);
    let (rest, combined) = parse_symbolic_deref_segments(rest, first_expr)?;
    let deref = Expr::SymbolicDeref {
        sigil: sigil.to_string(),
        expr: Box::new(combined),
    };
    Ok((
        rest,
        if tail.is_empty() {
            deref
        } else {
            Expr::spelled(deref, || crate::ast::spelled::Spelling::IndirectTail(tail))
        },
    ))
}

/// Consume the `::(expr)` / `::Ident` tail of a symbolic deref, appending each
/// segment to `combined` as `~ "::" ~ <segment>` so the full name is built at
/// runtime. Shared with the `&`-sigil parser, which needs the same tail after a
/// package-qualified head (`&CALLER::LEXICAL::("infix:<+>")`).
pub(in crate::parser) fn parse_symbolic_deref_segments(
    mut rest: &str,
    mut combined: Expr,
) -> PResult<'_, Expr> {
    loop {
        if let Some(after_sep) = rest.strip_prefix("::(") {
            combined = concat_exprs(
                combined,
                Expr::Literal(crate::ast::Literal::str("::".to_string())),
            );
            let (after_expr, seg_expr) = crate::parser::expr::expression(ws(after_sep)?.0)?;
            let (after_expr, _) = ws(after_expr)?;
            let (r, _) = parse_char(after_expr, ')')?;
            combined = concat_exprs(combined, seg_expr);
            rest = r;
        } else if let Some(after_sep) = rest.strip_prefix("::") {
            if let Ok((r, ident)) = parse_ident_with_hyphens(after_sep) {
                let sep_ident = format!("::{}", ident);
                combined =
                    concat_exprs(combined, Expr::Literal(crate::ast::Literal::str(sep_ident)));
                rest = r;
            } else {
                break;
            }
        } else {
            break;
        }
    }
    Ok((rest, combined))
}

/// The `::name` segments that follow a `$::(EXPR)` when every following
/// segment is a static name (`$::($x)::a::b` has `a`, `b`), else none.
// Cost: O(n), n = length of the tail.
fn static_tail(mut rest: &str) -> Vec<Box<str>> {
    let mut names = Vec::new();
    while let Some(after) = rest.strip_prefix("::") {
        if after.starts_with('(') {
            return Vec::new();
        }
        let Ok((r, name)) = parse_ident_with_hyphens(after) else {
            break;
        };
        names.push(name.into());
        rest = r;
    }
    names
}

/// Parse a variable name from raw string (used in interpolation).
pub fn parse_var_name_from_str(input: &str) -> (&str, String) {
    // Handle twigils: $*, $?, $!, $^, $:
    let (rest, twigil) = if input.starts_with('*')
        || input.starts_with('?')
        || input.starts_with('!')
        || input.starts_with('^')
        || (input.starts_with(':')
            && input[1..]
                .chars()
                .next()
                .is_some_and(is_raku_identifier_start))
    {
        (&input[1..], &input[..1])
    } else {
        (input, "")
    };
    let (rest_after_name, name) = parse_interpolation_qualified_ident_with_hyphens_or_empty(rest);
    let (rest_after_name, name) = parse_var_name_adverb_suffixes(rest_after_name, name);
    let full_name = if twigil.is_empty() {
        name
    } else {
        format!("{}{}", twigil, name)
    };
    (rest_after_name, full_name)
}

/// Parse a $variable reference.
pub fn scalar_var(input: &str) -> PResult<'_, Expr> {
    super::ident::refuse_dynamic_in_package(input)?;
    let (input, _) = parse_char(input, '$')?;
    // Detect Perl 5 special variables and throw X::Syntax::Perl5Var errors.
    if let Some(err) = perl5_var_error('$', input) {
        return Err(err);
    }
    // Handle $(stmt; expr) — statement block in scalar context
    // Try to parse as a statement list first (for cases like `$(let $a = 23; $a)`)
    if let Some(read) = crate::parser::primary::container::item_of_the_match(input) {
        return Ok(read);
    }
    if let Some(inner) = input.strip_prefix('(') {
        // Handle $(;) — semicolons only inside $() produce an empty itemized list
        {
            let mut r = inner;
            loop {
                r = r.trim_start();
                if let Some(rest) = r.strip_prefix(';') {
                    r = rest;
                } else {
                    break;
                }
            }
            r = r.trim_start();
            if let Some(rest) = r.strip_prefix(')') {
                return Ok((
                    rest,
                    Expr::MethodCall {
                        target: Box::new(Expr::ArrayLiteral(Vec::new())),
                        name: Symbol::intern("item"),
                        args: vec![],
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    },
                ));
            }
        }
        return parse_dollar_paren_block(inner).or_else(|refused| {
            let read = crate::parser::primary::container::paren_expr(input);
            read.map_err(|error| if refused.is_fatal() { refused } else { error })
        });
    }
    // Handle $@array (array in item context) and $%hash (hash in item context)
    if input.starts_with('@') || input.starts_with('%') {
        let sigil = &input[..1];
        let after_sigil = &input[1..];
        // Check for twigils or plain identifier
        let (rest, twigil) = if after_sigil.starts_with('*')
            || after_sigil.starts_with('?')
            || after_sigil.starts_with('!')
        {
            (&after_sigil[1..], &after_sigil[..1])
        } else {
            (after_sigil, "")
        };
        if let Ok((rest, name)) = parse_qualified_ident_with_hyphens(rest) {
            let full_name = if twigil.is_empty() {
                name
            } else {
                format!("{}{}", twigil, name)
            };
            let inner = if sigil == "@" {
                Expr::ArrayVar(full_name)
            } else {
                Expr::HashVar(full_name)
            };
            return Ok((rest, Expr::Itemize(Box::new(inner))));
        }
        // `$@` / `$%`: the item contextualizer over an anonymous array/hash
        // (rakudo: `say $@` prints `[]`). Reading `$` alone left the `@` as a
        // second term.
        if twigil.is_empty() && !rest.starts_with(is_raku_identifier_start) {
            let (rest, inner) = if sigil == "@" {
                super::sigil_vars::array_var(input)?
            } else {
                super::sigil_vars::hash_var(input)?
            };
            return Ok((rest, Expr::Itemize(Box::new(inner))));
        }
    }
    // Handle nested scalar dereference syntax ($$x / $&f) by parsing the
    // inner variable term. This keeps '$' from being misparsed as an
    // anonymous bare-sigil state variable in expressions like `is($$o, ...)`.
    if input.starts_with('$') {
        return scalar_var(input);
    }
    if input.starts_with('&') {
        return super::sigil_vars::code_var(input);
    }
    // Handle $_ special variable
    if input.starts_with('_')
        && (input.len() == 1
            || !input[1..]
                .chars()
                .next()
                .is_some_and(is_raku_identifier_continue))
    {
        return Ok((&input[1..], Expr::Var("_".to_string())));
    }
    // Handle $/ (match variable)
    if let Some(stripped) = input.strip_prefix('/') {
        return Ok((stripped, Expr::Var("/".to_string())));
    }
    // Handle $¢ (current match cursor variable)
    if let Some(stripped) = input.strip_prefix('\u{00A2}') {
        return Ok((stripped, Expr::Var("\u{00A2}".to_string())));
    }
    // Handle $! (exception variable) — bare $! without name after it
    if let Some(after) = input.strip_prefix('!') {
        // If next char is alphanumeric or _, it's a twigil (e.g. $!attr)
        // If not, it's the bare $! variable
        let is_twigil =
            !after.is_empty() && after.chars().next().is_some_and(is_raku_identifier_start);
        if !is_twigil {
            return Ok((after, Expr::Var("!".to_string())));
        }
    }
    // Handle $<name> (named capture variable), including forms like $<&foo>.
    if let Some(after_lt) = input.strip_prefix('<')
        && let Some(end) = after_lt.find('>')
    {
        let name = &after_lt[..end];
        if !name.is_empty() {
            let after_gt = &after_lt[end + 1..];
            return Ok((after_gt, Expr::CaptureVar(name.to_string())));
        }
        // `$<>` is the zen slice of the match variable: sugar for `$/<>`.
        // Return `$/` and leave the `<>` for postfix zen-angle parsing.
        return Ok((input, Expr::Var("/".to_string())));
    }
    // Handle $=finish and other Pod variables ($=pod, $=data, etc.)
    if let Some(after_eq) = input.strip_prefix('=')
        && after_eq
            .chars()
            .next()
            .is_some_and(is_raku_identifier_start)
    {
        if let Some(err) = super::sigil_vars::doc_var_error('$', input) {
            return Err(err);
        }
        let (rest, name) = parse_ident_with_hyphens(after_eq)?;
        let full_name = format!("={}", name);
        return Ok((rest, Expr::Var(full_name)));
    }
    // Symbolic variable dereference: $::("name"), $::("pkg")::name::($dyn)
    if let Some(after_colons) = input.strip_prefix("::(") {
        return symbolic_variable(after_colons, "$");
    }
    if let Some(after_brace) = input.strip_prefix("::{") {
        let (rest, _) = ws(after_brace)?;
        let (rest, key_expr) = crate::parser::expr::expression(rest)?;
        let (rest, _) = ws(rest)?;
        let (rest, _) = parse_char(rest, '}')?;
        return Ok((
            rest,
            Expr::Index {
                target: Box::new(Expr::PseudoStash("::".to_string())),
                index: Box::new(key_expr),
                is_positional: false,
                spelling: Default::default(),
            },
        ));
    }
    if let Some(after_bracket) = input.strip_prefix("::<")
        && let Some(end) = after_bracket.find('>')
    {
        let symbol = &after_bracket[..end];
        if !symbol.is_empty() {
            return Ok((
                &after_bracket[end + 1..],
                Expr::Index {
                    target: Box::new(Expr::PseudoStash("::".to_string())),
                    index: Box::new(Expr::Literal(crate::ast::Literal::str(symbol.to_string()))),
                    is_positional: false,
                    spelling: Default::default(),
                },
            ));
        }
    }
    // `$::Pkg::($name)`: a leading-`::` package head with a symbolic tail is the
    // same lookup as `$Pkg::($name)`.
    if let Some(after_colons) = input.strip_prefix("::")
        && let Ok((after_name, name)) = parse_qualified_ident_prefix_with_hyphens(after_colons)
        && after_name.starts_with("::(")
    {
        let (rest, combined) = parse_symbolic_deref_segments(
            after_name,
            Expr::Literal(crate::ast::Literal::str(name)),
        )?;
        return Ok((
            rest,
            Expr::SymbolicDeref {
                sigil: "$".to_string(),
                expr: Box::new(combined),
            },
        ));
    }
    // `$::x` / `$::Pkg::x`: the optional leading `::` names the same variable
    // as `$x` / `$Pkg::x` (#22962).
    if let Some(after_colons) = input.strip_prefix("::")
        && after_colons.starts_with(is_raku_identifier_start)
        && let Ok((rest, name)) = parse_qualified_ident_with_hyphens(after_colons)
        && !rest.starts_with("::")
    {
        return Ok((
            rest,
            super::ident::leading_colon_variable("$", name, Expr::Var),
        ));
    }
    // Named parameter variable inside blocks: $:name
    if let Some(after_colon) = input.strip_prefix(':')
        && after_colon.starts_with(is_raku_identifier_start)
    {
        let (rest, name) = parse_ident_with_hyphens(after_colon)?;
        return Ok((rest, Expr::Var(format!(":{}", name))));
    }
    // Handle bare $ (anonymous state variable)
    // If next char is not a valid identifier start, twigil, or special char, it's an anonymous var
    let next_is_ident_or_twigil = !input.is_empty() && {
        let first_char = input.chars().next().unwrap();
        is_raku_identifier_start(first_char)
            || first_char.is_numeric()
            // `$*` is a dynamic variable only with a name after it; otherwise it
            // is the anonymous `$` followed by an infix `*` (`$*.c` is
            // `$ * .c`, as rakudo parses it, #20464).
            || (matches!(first_char, '*' | '^' | '~')
                && input[1..].starts_with(|c: char| is_raku_identifier_start(c)))
            || first_char == '?'
            || first_char == '!'
            || first_char == '.'
    };
    if !next_is_ident_or_twigil {
        return Ok((input, Expr::Var(mint_anon_state_name())));
    }
    // $. followed by non-alphabetic: shorthand for self. (e.g., $.^name = self.^name)
    // Return "self" as a BareWord and leave the '.' for postfix parsing.
    if input.starts_with('.')
        && input.len() > 1
        && !input.as_bytes()[1].is_ascii_alphabetic()
        && input.as_bytes()[1] != b'_'
    {
        return Ok((input, attribute_call_self()));
    }
    // $.ident followed by ( or : → parse as self.ident(args) or self.ident: args
    // This ensures $.method(args) works as a method call, not a variable call.
    if input.starts_with('.')
        && input.len() > 1
        && (input.as_bytes()[1].is_ascii_alphabetic() || input.as_bytes()[1] == b'_')
    {
        // Look ahead past the identifier to check for ( or :
        let after_dot = &input[1..];
        let ident_end = after_dot
            .find(|c: char| !is_raku_identifier_continue(c) && c != '-')
            .unwrap_or(after_dot.len());
        let after_ident = &after_dot[ident_end..];
        if let Some(call) =
            super::self_call::longname_self_call(after_ident, &after_dot[..ident_end])
        {
            return call;
        }
        if after_ident.starts_with('(')
            || (after_ident.starts_with(':') && !after_ident.starts_with("::"))
        {
            return Ok((input, attribute_call_self()));
        }
    }
    // Handle twigils: $*FOO, $?FILE, $!attr, $.attr, $~MAIN
    let (rest, twigil) = if input.starts_with('*')
        || input.starts_with('?')
        || input.starts_with('!')
        || input.starts_with('^')
        || (input.starts_with('.')
            && input.len() > 1
            && (input.as_bytes()[1].is_ascii_alphabetic() || input.as_bytes()[1] == b'_'))
        || (input.starts_with('~') && input.len() > 1 && input.as_bytes()[1].is_ascii_alphabetic())
    {
        (&input[1..], &input[..1])
    } else {
        (input, "")
    };
    let (rest, name) = parse_qualified_ident_prefix_with_hyphens(rest)?;
    if rest.starts_with("::(") {
        let (rest, combined) =
            parse_symbolic_deref_segments(rest, Expr::Literal(crate::ast::Literal::str(name)))?;
        return Ok((
            rest,
            Expr::SymbolicDeref {
                sigil: "$".to_string(),
                expr: Box::new(combined),
            },
        ));
    }
    let rest = super::ident::skip_trailing_package_sep(rest);
    // `$١` is `$1`: a capture number may be written in any script's digits.
    let name = match name
        .chars()
        .map(crate::ucd::numeric::unicode_decimal_digit_ascii)
        .collect::<Option<String>>()
    {
        Some(ascii) if !name.is_empty() => ascii,
        _ => name,
    };
    // A positional capture variable (`$0`) is not a long name, so it takes no
    // name colonpairs: `$0:exists` is `$/[0]:exists`, a subscript adverb.
    let (rest, name) = if name.starts_with(|c: char| c.is_ascii_digit()) {
        (rest, name)
    } else {
        parse_var_name_adverb_suffixes(rest, name)
    };
    let full_name = if twigil.is_empty() {
        name
    } else {
        format!("{}{}", twigil, name)
    };
    if let Some(slang) = full_name.strip_prefix('~') {
        super::compile_time::reject_unknown_slang(slang, input)?;
    }
    if let Some(literal) = super::compile_time::folded(&full_name, input) {
        return Ok((rest, literal));
    }
    // `$?LANG` is the language of this point of the unit: the slangs in force
    // here travel with it (`slang_lang`). A plain literal, not a spelled
    // compiler variable: the RakuAST round trip lowers a `$?LANG` lookup to
    // the runtime variable, which is the stock language.
    if full_name == "?LANG"
        && let Some(lang) = crate::parser::stmt::simple::comp_lang_value()
    {
        return Ok((rest, crate::ast::Expr::Host(lang)));
    }
    // Normalize positional capture variables: $00 → $0, $01 → $1, etc.
    // Strip leading zeros from all-digit variable names so $00 resolves to $0.
    let full_name = if !full_name.is_empty()
        && full_name.chars().next().unwrap().is_ascii_digit()
        && full_name.chars().all(|c| c.is_ascii_digit())
    {
        let trimmed = full_name.trim_start_matches('0');
        if trimmed.is_empty() {
            "0".to_string()
        } else {
            trimmed.to_string()
        }
    } else {
        full_name
    };
    // `$self` is an ordinary user lexical, NOT the `self` term: in Raku the two
    // never interact. mutsu stores scalars sigil-less, so the plain key `self`
    // would be the very key a method's invocant binds under — give the lexical
    // the reserved sigiled key instead (ADR-0061). A routine whose own signature
    // declares a `$self` parameter maps it back at compile time.
    Ok((rest, crate::ast::scalar_var_expr(full_name)))
}

/// What a contextualizer's parentheses hold.
pub struct StatementSequence {
    /// The statements, each after the marker of its position.
    pub stmts: Vec<crate::ast::Stmt>,
    /// The `;` that end no statement.
    empties: usize,
}

impl StatementSequence {
    /// Whether this is at most one statement and nothing else, as in
    /// `$(1, 2)` and `$()`: what a parenthesized expression holds.
    // Cost: O(s), s = statements.
    pub fn is_plain(&self) -> bool {
        let written = |s: &&crate::ast::Stmt| !matches!(s, crate::ast::Stmt::SetLine(..));
        self.empties == 0 && self.stmts.iter().filter(written).count() < 2
    }
}

/// The statements of a contextualizer, up to and over its `)`: `input` starts
/// after the `(`. Each is preceded by its position, and in a `.AST` parse each
/// `;` that ends no statement is one of its own (`Statement::Empty`).
// Cost: O(n), n = length of the contents.
pub fn statement_sequence(input: &str) -> PResult<'_, StatementSequence> {
    use crate::ast::Stmt;
    let (mut rest, _) = ws(input)?;
    let mut stmts = Vec::new();
    let mut empties = 0;
    // Whether the next `;` ends the statement before it.
    let mut open = false;
    loop {
        if let Some(after) = rest.strip_prefix(';') {
            if !open {
                empties += 1;
            }
            if !open && crate::ast::spelled::kept() {
                stmts.push(Stmt::Expr(Expr::spelled(
                    Expr::Literal(crate::ast::Literal::NIL),
                    || crate::ast::spelled::Spelling::EmptyStatement,
                )));
            }
            open = false;
            rest = ws(after)?.0;
            continue;
        }
        if rest.starts_with(')') || rest.is_empty() {
            break;
        }
        let statement_start = rest;
        let (r, stmt) = crate::parser::stmt::statement_pub(rest)?;
        if crate::parser::primary::is_within_original_source(statement_start) {
            stmts.push(Stmt::SetLine(
                crate::parser::primary::current_line_number(statement_start),
                crate::parser::primary::statement_span(statement_start, r),
            ));
        }
        stmts.push(stmt);
        // The statement parser may swallow the line break after the statement,
        // so look at the text from the statement's start up to the next term.
        let (r, _) = ws(r)?;
        let written = &statement_start[..statement_start.len() - r.len()];
        let consumed = crate::parser::stmt::without_trailing_pod(written.trim_end()).trim_end();
        let gap = &written[consumed.len()..];
        if !consumed.ends_with(';') && !r.is_empty() && !r.starts_with([';', ')', ',']) {
            let expression = matches!(stmts.last(), Some(Stmt::Expr(_)));
            let behind = &statement_start[consumed.len()..];
            if let Some(error) =
                crate::parser::broken_list::unseparated(consumed, gap, behind, expression)
            {
                return Err(error);
            }
        }
        // A single-line expression statement followed, on the next line, by a
        // plain term with no `;` between is a missing separator, as in a block
        // (rakudo: "Two terms in a row across lines").
        if !consumed.ends_with([';', '}'])
            && !r.starts_with(';')
            && !consumed.contains(['\n', '\r'])
            && gap.contains(['\n', '\r'])
            && crate::parser::stmt::next_line_opens_with_plain_term(r)
            && matches!(stmts.last(), Some(Stmt::Expr(_)))
        {
            return Err(PError::fatal_at(
                "X::Syntax::Confused: Two terms in a row across lines (missing semicolon or comma?)"
                    .to_string(),
                r,
            ));
        }
        open = !consumed.ends_with(';');
        rest = r;
    }
    let (rest, _) = parse_char(rest, ')')?;
    Ok((rest, StatementSequence { stmts, empties }))
}

/// `$(...)` read as a plain term (a string's `"$(1; 2)"`): the statements as
/// one scope-transparent block when there are several. `$( ... )` is a
/// statement-list CONTEXTUALIZER, not a block: raku scopes a `let`/`temp`
/// inside it to the enclosing block, so `{ $(let $a = 23; $a); Mu }` still
/// restores `$a` when the enclosing block fails (roast
/// S04-blocks-and-statements/let.t, temp.t). `Expr::DoBlock` is reused here
/// only to carry the statement list, which is what `DoBlockOrigin::Desugar`
/// marks.
// Cost: O(n), n = length of the contents.
fn parse_dollar_paren_block(input: &str) -> PResult<'_, Expr> {
    let (rest, sequence) = statement_sequence(input)?;
    if sequence.is_plain() {
        return Err(PError::expected("statement block with multiple statements"));
    }
    Ok((rest, Expr::desugar_block(sequence.stmts)))
}

/// A compiler variable's folded literal, with its written name kept for a
/// `.AST` parse (`Spelling::CompilerVar`).
// Cost: O(1).
pub fn compiler_var(literal: Expr, written: &str) -> Expr {
    Expr::spelled(literal, || {
        crate::ast::spelled::Spelling::CompilerVar(written.into())
    })
}

/// The `self` a `$.meth(...)` / `$.^meth` call is made on, marked so RakuAST
/// keeps the `$.` spelling (`Spelling::AttributeCall`).
// Cost: O(1).
fn attribute_call_self() -> Expr {
    Expr::spelled(Expr::BareWord("self".to_string()), || {
        crate::ast::spelled::Spelling::AttributeCall('$')
    })
}
