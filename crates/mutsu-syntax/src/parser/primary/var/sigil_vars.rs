/// Array (@), hash (%), and code (&) sigil variable parsing.
///
/// Covers `@array`, `%hash`, `&code`, sigil-context coercions, symbolic
/// derefs, and operator-code-ref syntax (`&infix:<+>`, `&[op]`).
use std::sync::atomic::{AtomicU64, Ordering};

use crate::ast::Expr;
use crate::parser::helpers::{is_raku_identifier_start, normalize_raku_identifier, ws};
use crate::parser::parse_result::{PError, PResult, parse_char};

use super::adverb::parse_var_name_adverb_suffixes;
use super::ident::{
    is_pseudo_package, parse_ident_with_hyphens, parse_qualified_ident_with_hyphens,
};
use super::perl5::perl5_var_error;
use super::scalar::{scalar_var, starts_named_placeholder};
use super::self_call::contextualized_self_call;

static ANON_ARRAY_COUNTER: AtomicU64 = AtomicU64::new(0);

/// Mint the name of a bare `@` and record it in the current lexical scope,
/// which declares it as a `state` array at the top of the enclosing block, as
/// a bare `$` is (see `mint_anon_state_name`).
// Cost: O(1).
fn mint_anon_array_name() -> String {
    let name = fresh_anon_array_name();
    crate::parser::stmt::simple::record_anon_state_name(&format!("@{name}"));
    name
}

/// [`mint_anon_array_name`] for a bare `%`.
// Cost: O(1).
fn mint_anon_hash_name() -> String {
    let name = crate::ast::anon_state::fresh_hash_name();
    crate::parser::stmt::simple::record_anon_state_name(&format!("%{name}"));
    name
}

/// A fresh name for a bare `@` (each occurrence is its own anonymous array).
// Cost: O(1).
pub fn fresh_anon_array_name() -> String {
    let id = ANON_ARRAY_COUNTER.fetch_add(1, Ordering::Relaxed);
    format!("__ANON_ARRAY_{id}__")
}

/// Find the `]` that closes the outer `[` of an `&[op]` operator reference,
/// balancing nested brackets. `input` starts just past the outer `[`. This lets
/// a metaop whose operand is itself bracketed parse correctly: `&[R[~~]]` has
/// the operator `R[~~]` (reverse of the reduce `[~~]`), not `R[~~` cut at the
/// first `]`. Returns the byte offset of the matching `]`, or `None` if
/// unbalanced.
fn matching_op_bracket_end(input: &str) -> Option<usize> {
    let mut depth = 0usize;
    for (idx, ch) in input.char_indices() {
        match ch {
            '[' => depth += 1,
            ']' => {
                if depth == 0 {
                    return Some(idx);
                }
                depth -= 1;
            }
            _ => {}
        }
    }
    None
}

/// Split `Ident::Ident::...::(` into its identifier parts and the remainder
/// starting at the final `::(`. Returns `None` unless there is at least one
/// identifier and the chain really ends in a `::(` segment, so ordinary
/// qualified code refs (`&Foo::Bar::baz`) are left to their own parser.
fn split_qualified_symbolic_head(input: &str) -> Option<(Vec<String>, &str)> {
    let mut parts: Vec<String> = Vec::new();
    let mut rest = input;
    loop {
        let (after_ident, ident) = parse_ident_with_hyphens(rest).ok()?;
        let after_sep = after_ident.strip_prefix("::")?;
        parts.push(normalize_raku_identifier(ident));
        if after_sep.starts_with('(') {
            return Some((parts, after_ident));
        }
        rest = after_sep;
    }
}

/// Parse a leading-`::` qualified variable name after a sigil, i.e. the
/// `::Pkg::name` / `::Pkg::('name')` form (`input` starts at the first `::`).
///
/// Returns `(rest, static_name, dynamic)`:
/// - `static_name` is the fully-qualified name with `::` separators (e.g.
///   `Pkg::name`), used when every segment is a static identifier.
/// - `dynamic` is `Some(expr)` when any segment is a runtime `::('expr')` lookup;
///   the expression evaluates to the qualified name string (`"Pkg::" ~ name`),
///   for a `SymbolicDeref`.
///
/// Mirrors the qualified-name deduction in `ident/term_literals.rs` so
/// `@::Pkg::('name')` resolves the same variable as `@Pkg::name`.
fn parse_leading_colon_qualified(input: &str) -> Option<(&str, String, Option<Expr>)> {
    let after = input.strip_prefix("::")?;
    // The first segment must be a static identifier (`::Pkg…`); `::(...)` alone
    // is the already-handled `@::(expr)` symbolic form.
    let (mut r, first) = parse_ident_with_hyphens(after).ok()?;
    let mut full_name = first.to_string();
    let mut dynamic: Option<Expr> = None;
    while let Some(r2) = r.strip_prefix("::") {
        if let Some(after_paren) = r2.strip_prefix('(') {
            let (r3, _) = ws(after_paren).ok()?;
            let (r3, seg) = crate::parser::expr::expression(r3).ok()?;
            let (r3, _) = ws(r3).ok()?;
            let (r3, _) = parse_char(r3, ')').ok()?;
            let base = match dynamic.take() {
                Some(prev) => Expr::Binary {
                    left: Box::new(prev),
                    op: crate::token_kind::TokenKind::Tilde,
                    right: Box::new(Expr::Literal(crate::ast::Literal::str("::".to_string()))),
                    form: Default::default(),
                },
                None => Expr::Literal(crate::ast::Literal::str(format!("{}::", full_name))),
            };
            dynamic = Some(Expr::Binary {
                left: Box::new(base),
                op: crate::token_kind::TokenKind::Tilde,
                right: Box::new(seg),
                form: Default::default(),
            });
            r = r3;
        } else if let Ok((r2b, part)) = parse_ident_with_hyphens(r2) {
            if let Some(dyn_expr) = dynamic.as_mut() {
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
            r = r2b;
        } else {
            break;
        }
    }
    Some((r, full_name, dynamic))
}

/// Parse `@{...}` as Raku's list contextualizer, given the source at the `{`.
///
/// The mirror of [`crate::parser::primary::container::itemized_brace_expr`] for
/// the `@` sigil: rakudo's `contextualizer` token is
/// `<sigil> <?[ \[ \{ ]> <coercee=circumfix>`, so `@{:a, :b}` is the `{...}`
/// circumfix in list context, not a dereference. Fails (so the caller can fall
/// back to diagnosing the Perl 5 deref) whenever
/// [`super::is_brace_contextualizer`] says the braces do not hold a composer.
fn brace_list_contextualizer(input: &str) -> PResult<'_, Expr> {
    if !input.starts_with('{') {
        return Err(PError::expected("brace list contextualizer"));
    }
    if !super::is_brace_contextualizer(super::brace_deref_text(input)) {
        return Err(PError::expected("brace list contextualizer"));
    }
    let (rest, inner) = crate::parser::primary::misc::block_or_hash_expr(input)?;
    Ok((
        rest,
        Expr::MethodCall {
            target: Box::new(inner),
            name: crate::symbol::Symbol::intern("list"),
            args: vec![],
            modifier: None,
            quoted: false,
            sugar: true,
        },
    ))
}

/// Parse an @array variable reference.
/// `%::{''}`, `@::`: an array or hash sigil followed by a bare `::` names the
/// variable with an empty name in the unnamed package, which is never declared
/// (rakudo: "Variable '%' is not declared"). `input` is the text after the
/// sigil. `%::x` / `%::("x")` (a leading-`::` qualified name or a symbolic
/// lookup) are not this, and neither is the scalar `$::<x>`, which mutsu reads
/// as a root-stash lookup (roast `S02-names-vars/names.t`).
pub(super) fn empty_package_var_error(sigil: char, input: &str) -> Option<PError> {
    let after = input.strip_prefix("::")?;
    let is_bare = match after.chars().next() {
        None => true,
        Some(c) => matches!(c, '{' | '<' | '[' | '«' | ';' | ')' | '}') || c.is_whitespace(),
    };
    if !is_bare {
        return None;
    }
    Some(PError::fatal_at(
        format!(
            "X::Undeclared: Variable '{sigil}' is not declared. Perhaps you forgot a 'sub' if \
             this was intended to be part of a signature?"
        ),
        input,
    ))
}

/// The RakuDoc variables rakudo has: `$=pod`, `$=data`, `$=finish` and
/// `$=rakudoc`.
const DOC_VARS: [&str; 4] = ["pod", "data", "finish", "rakudoc"];

/// The refusal of a variable with the `=` twigil that is not one of
/// [`DOC_VARS`] with a `$` (`$=foo`, `@=data`); `input` follows the sigil.
// Cost: O(k), k = length of the name.
pub(in crate::parser) fn doc_var_error(sigil: char, input: &str) -> Option<PError> {
    let after = input.strip_prefix('=')?;
    if !after.starts_with(crate::parser::helpers::is_raku_identifier_start) {
        return None;
    }
    let (_, name) = super::ident::parse_ident_with_hyphens(after).ok()?;
    (sigil != '$' || !DOC_VARS.contains(&name))
        .then(|| PError::fatal_at(format!("RakuDoc variable {sigil}={name} NYI"), input))
}

pub fn array_var(input: &str) -> PResult<'_, Expr> {
    super::ident::refuse_dynamic_in_package(input)?;
    let (input, _) = parse_char(input, '@')?;
    // Detect Perl 5 special array variables (@-, @+) and throw X::Syntax::Perl5Var.
    if let Some(err) = perl5_var_error('@', input) {
        return Err(err);
    }
    if let Some(err) = empty_package_var_error('@', input).or_else(|| doc_var_error('@', input)) {
        return Err(err);
    }
    // Symbolic variable dereference: @::("name")
    if let Some(after_colons) = input.strip_prefix("::(") {
        return super::scalar::symbolic_variable(after_colons, "@");
    }
    // Leading-`::` qualified array: `@::Pkg::bar` (static) / `@::Pkg::('bar')`
    // (symbolic). The leading `::` is optional in Raku, so `@::Pkg::bar` names
    // the same `@Pkg::bar`; a `::('expr')` segment makes it a runtime lookup.
    if input.starts_with("::")
        && input
            .as_bytes()
            .get(2)
            .is_some_and(|&b| b.is_ascii_alphabetic() || b == b'_')
        && let Some((rest, name, dynamic)) = parse_leading_colon_qualified(input)
    {
        return Ok((
            rest,
            match dynamic {
                Some(expr) => Expr::SymbolicDeref {
                    sigil: "@".to_string(),
                    expr: Box::new(expr),
                },
                None => super::ident::leading_colon_variable("@", name, Expr::ArrayVar),
            },
        ));
    }
    // Handle `.` twigil: @.attr → self.attr (in list context)
    if input.starts_with('.')
        && input.len() > 1
        && (input.as_bytes()[1].is_ascii_alphabetic() || input.as_bytes()[1] == b'_')
    {
        let after_dot = &input[1..];
        let (rest, name) = parse_qualified_ident_with_hyphens(after_dot)?;
        if let Some(call) = contextualized_self_call(rest, &name, "list") {
            return call;
        }
        return Ok((rest, Expr::ArrayVar(format!(".{}", name))));
    }
    // Handle twigils
    let (rest, twigil) = if input.starts_with('*')
        || input.starts_with('?')
        || input.starts_with('!')
        || input.starts_with('^')
        || starts_named_placeholder(input)
        || (input.starts_with('~') && input.len() > 1 && input.as_bytes()[1].is_ascii_alphabetic())
    {
        (&input[1..], &input[..1])
    } else {
        (input, "")
    };
    // Numbered positional-capture array (`@0`, `@1`, ...). Raku defines `@N`
    // as `$N.list`, so lift to a `Var` + `.list` call and reuse the already-
    // correct `$N` resolution — mirrors the `@$<name>` handling just below.
    // Without this, a digit doesn't count as an identifier start, so `@0`
    // fell through to the bare-`@` (anonymous array) case, silently leaving
    // the `0` unconsumed as a stray following token.
    if twigil.is_empty()
        && let Some(parsed) = numbered_capture_contextualized(rest, "list")
    {
        return Ok(parsed);
    }
    // Contextualized scalar specials (e.g., @$/, @$_): parse `$...` then lift
    // to an array variable targeting the same underlying name.
    if twigil.is_empty() && rest.starts_with('$') {
        // Handle @$<name> — list coercion of a named capture variable
        if let Ok((r2, expr @ Expr::CaptureVar(_))) = scalar_var(rest) {
            return Ok((
                r2,
                Expr::MethodCall {
                    target: Box::new(expr),
                    name: crate::symbol::Symbol::intern("list"),
                    args: vec![],
                    modifier: None,
                    quoted: false,
                    sugar: true,
                },
            ));
        }
        // `@$x` is the positional deref of the SCALAR `$x` — the same node
        // `@($x)` produces — never the separate array variable `@x`. Emitting
        // `ArrayVar(name)` conflated the two: with both `my $b` and `my @b` in
        // scope `@$b` read `@b`, and inside a routine `@$_` read the implicit
        // slurpy `@_` (which is what made `map { blob32.new: @$_ }` collapse
        // each chunk to one element in Digest::SHA1).
        if let Ok((r2, expr @ Expr::Var(_))) = scalar_var(rest) {
            return Ok((
                r2,
                Expr::MethodCall {
                    // `Grouped` so the subscript-assign lvalue path recognizes it
                    // exactly as it does for the spelled-out `@($x)[0] = …`.
                    target: Box::new(Expr::Grouped(Box::new(expr))),
                    name: crate::symbol::Symbol::intern("list"),
                    args: vec![],
                    modifier: None,
                    quoted: false,
                    sugar: true,
                },
            ));
        }
    }
    // `@%h`: list-contextualize the hash variable (`@%h` is `%h.list`).
    if twigil.is_empty()
        && rest.starts_with('%')
        && let Ok((r2, expr @ Expr::HashVar(_))) = hash_var(rest)
    {
        return Ok((
            r2,
            Expr::MethodCall {
                target: Box::new(expr),
                name: crate::symbol::Symbol::intern("list"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: true,
            },
        ));
    }
    // `@{...}` is either Raku's list contextualizer over the `{...}` circumfix
    // (`@{:a, :b}` is the two-pair list) or the Perl 5 array dereference. The
    // guard that tells them apart is rakudo's own — see `is_brace_contextualizer`.
    if twigil.is_empty() && rest.starts_with('{') {
        if let Ok(parsed) = brace_list_contextualizer(rest) {
            return Ok(parsed);
        }
        if let Ok((r2, inner)) = crate::parser::primary::misc::block_or_hash_expr(rest)
            && !matches!(inner, crate::ast::Expr::Hash(..))
        {
            let block_src = &rest[..rest.len() - r2.len()];
            let deref_inner = block_src
                .strip_prefix('{')
                .and_then(|s| s.strip_suffix('}'))
                .unwrap_or("expr");
            return Err(PError::from_typed(
                crate::ast::compile_error::CompileError::obsolete_p5_deref('@', deref_inner, false),
            )
            .or_at(r2));
        }
    }
    // Handle @<name> — list coercion of a named capture variable from $/
    // (e.g., after a regex match, @<fie> gives the positional elements of $<fie>)
    if twigil.is_empty()
        && rest.starts_with('<')
        && let Some(after_lt) = rest.strip_prefix('<')
        && let Some(end) = after_lt.find('>')
    {
        let name = &after_lt[..end];
        if !name.is_empty() {
            let after_gt = &after_lt[end + 1..];
            return Ok((after_gt, Expr::named_capture_sigiled(name, '@')));
        }
    }
    // `@%hash` applies list context to a hash variable (`.list`).
    if twigil.is_empty()
        && rest.starts_with('%')
        && rest[1..]
            .chars()
            .next()
            .is_some_and(is_raku_identifier_start)
        && let Ok((r2, expr)) = hash_var(rest)
    {
        return Ok((
            r2,
            Expr::MethodCall {
                target: Box::new(expr),
                name: crate::symbol::Symbol::intern("list"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: false,
            },
        ));
    }
    // `@@array` applies list context to an array variable.  It is equivalent
    // to `@array` for an ordinary array, but the second sigil still belongs to
    // the variable name: without this, the first `@` falls through as an
    // anonymous array and leaves `@array` as a discarded following term.
    if twigil.is_empty() && rest.starts_with('@') {
        let (after, var) = array_var(rest)?;
        // `@@x` is `@(@x)`: a user `Positional` bound to `@x` answers its
        // `.list` (an Array is its own list context).
        return Ok((
            after,
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::List,
                inner: Box::new(Expr::Grouped(Box::new(var))),
            },
        ));
    }
    // Bare @ (anonymous array variable) — each occurrence gets a unique name
    let next_is_ident =
        !rest.is_empty() && rest.chars().next().is_some_and(is_raku_identifier_start);
    if !next_is_ident && twigil.is_empty() {
        return Ok((rest, Expr::ArrayVar(mint_anon_array_name())));
    }
    let (rest, name) = super::ident::parse_var_longname_with_hyphens(rest)?;
    let (rest, name) = parse_var_name_adverb_suffixes(rest, name);
    let full_name = if twigil.is_empty() {
        name
    } else {
        format!("{}{}", twigil, name)
    };
    Ok((rest, Expr::ArrayVar(full_name)))
}

/// Parse a %hash variable reference.
pub fn hash_var(input: &str) -> PResult<'_, Expr> {
    super::ident::refuse_dynamic_in_package(input)?;
    let (input, _) = parse_char(input, '%')?;
    // Detect Perl 5 special hash variables (%-, %+, %!) and throw X::Syntax::Perl5Var.
    if let Some(err) = perl5_var_error('%', input) {
        return Err(err);
    }
    if let Some(err) = empty_package_var_error('%', input).or_else(|| doc_var_error('%', input)) {
        return Err(err);
    }
    // Symbolic variable dereference: %::("name")
    if let Some(after_colons) = input.strip_prefix("::(") {
        return super::scalar::symbolic_variable(after_colons, "%");
    }
    // Leading-`::` qualified hash: `%::Pkg::h` (static) / `%::Pkg::('h')`.
    if input.starts_with("::")
        && input
            .as_bytes()
            .get(2)
            .is_some_and(|&b| b.is_ascii_alphabetic() || b == b'_')
        && let Some((rest, name, dynamic)) = parse_leading_colon_qualified(input)
    {
        return Ok((
            rest,
            match dynamic {
                Some(expr) => Expr::SymbolicDeref {
                    sigil: "%".to_string(),
                    expr: Box::new(expr),
                },
                None => super::ident::leading_colon_variable("%", name, Expr::HashVar),
            },
        ));
    }
    // Handle `.` twigil: %.attr → self.attr (in hash context)
    if input.starts_with('.')
        && input.len() > 1
        && (input.as_bytes()[1].is_ascii_alphabetic() || input.as_bytes()[1] == b'_')
    {
        let after_dot = &input[1..];
        let (rest, name) = parse_qualified_ident_with_hyphens(after_dot)?;
        if let Some(call) = contextualized_self_call(rest, &name, "hash") {
            return call;
        }
        return Ok((rest, Expr::HashVar(format!(".{}", name))));
    }
    // Handle twigils
    let (rest, twigil) = if input.starts_with('*')
        || input.starts_with('?')
        || input.starts_with('!')
        || input.starts_with('^')
        || starts_named_placeholder(input)
        || (input.starts_with('~') && input.len() > 1 && input.as_bytes()[1].is_ascii_alphabetic())
    {
        (&input[1..], &input[..1])
    } else {
        (input, "")
    };
    // Numbered positional-capture hash (`%0`, `%1`, ...): `$N.hash`.
    if twigil.is_empty()
        && let Some(parsed) = numbered_capture_contextualized(rest, "hash")
    {
        return Ok(parsed);
    }
    // Contextualized scalar specials (e.g., %$h, %$/, %$_): parse `$...` then
    // coerce to hash context via a `.hash` method call.
    if twigil.is_empty()
        && rest.starts_with('$')
        && let Ok((r2, expr)) = scalar_var(rest)
    {
        // `sugar`: the contextualizer spelling, which `.AST` shows as
        // `Contextualizer::Hash` and not as a written `.hash` call.
        return Ok((
            r2,
            Expr::MethodCall {
                target: Box::new(expr),
                name: crate::symbol::Symbol::intern("hash"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: true,
            },
        ));
    }
    // `%@a` / `%%h`-style stacked sigils: hash-contextualize the inner variable
    // (`%@a` is `@a.hash`).
    if twigil.is_empty()
        && rest.starts_with('@')
        && let Ok((r2, expr)) = array_var(rest)
    {
        return Ok((
            r2,
            Expr::MethodCall {
                target: Box::new(expr),
                name: crate::symbol::Symbol::intern("hash"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: false,
            },
        ));
    }
    // %{...} — hash coercion of a block expression
    // In Raku, %{expr} treats the block as a hash initializer.
    if twigil.is_empty()
        && rest.starts_with('{')
        && let Ok((r2, inner)) = crate::parser::primary::misc::block_or_hash_expr(rest)
    {
        // Wrap in hash() call — this will fail at runtime if odd number of elements
        return Ok((
            r2,
            Expr::Call {
                name: crate::symbol::Symbol::intern("hash"),
                args: vec![inner],
                listop: false,
            },
        ));
    }
    // Handle %<name> — hash coercion of a named capture variable from $/
    // (e.g., after a regex match, %<foe> gives the hash view of $<foe>)
    if twigil.is_empty()
        && rest.starts_with('<')
        && let Some(after_lt) = rest.strip_prefix('<')
        && let Some(end) = after_lt.find('>')
    {
        let name = &after_lt[..end];
        if !name.is_empty() {
            let after_gt = &after_lt[end + 1..];
            return Ok((after_gt, Expr::named_capture_sigiled(name, '%')));
        }
    }
    // `%@array` applies hash context to an array variable (`.hash`).
    if twigil.is_empty()
        && rest.starts_with('@')
        && rest[1..]
            .chars()
            .next()
            .is_some_and(is_raku_identifier_start)
        && let Ok((r2, expr)) = array_var(rest)
    {
        return Ok((
            r2,
            Expr::MethodCall {
                target: Box::new(expr),
                name: crate::symbol::Symbol::intern("hash"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: false,
            },
        ));
    }
    // `%%hash` applies hash context to a hash variable, and a bare `%%` is the
    // anonymous hash (an empty Hash term), mirroring `@@` above.  Only reached
    // in term position; the infix `%%` (divisibility) never gets here.
    if twigil.is_empty() && rest.starts_with('%') {
        return hash_var(rest);
    }
    // Bare % (anonymous hash variable)
    let next_is_ident =
        !rest.is_empty() && rest.chars().next().is_some_and(is_raku_identifier_start);
    if !next_is_ident && twigil.is_empty() {
        if let Some(after_colons) = rest.strip_prefix("::") {
            // `%::name` is the root-namespace-qualified form of `%name`.
            // `%::` followed by anything else (`%::{''}`, `%::<x>`) is rakudo's
            // undeclared bare variable `%` — compile it to a typed
            // X::Undeclared die (integration/error-reporting.t test 25).
            if after_colons
                .chars()
                .next()
                .is_some_and(is_raku_identifier_start)
            {
                let (rest2, name) = parse_qualified_ident_with_hyphens(after_colons)?;
                let (rest2, name) = parse_var_name_adverb_suffixes(rest2, name);
                return Ok((rest2, Expr::HashVar(name)));
            }
            return Ok((
                rest,
                Expr::Call {
                    name: crate::symbol::Symbol::intern("__mutsu_undeclared_var_die"),
                    args: vec![Expr::Literal(crate::ast::Literal::str_from("%"))],
                    listop: false,
                },
            ));
        }
        return Ok((rest, Expr::HashVar(mint_anon_hash_name())));
    }
    // Special: %*ENV
    let (rest, name) = super::ident::parse_var_longname_with_hyphens(rest)?;
    let (rest, name) = parse_var_name_adverb_suffixes(rest, name);
    let full_name = if twigil.is_empty() {
        name
    } else {
        format!("{}{}", twigil, name)
    };
    Ok((rest, Expr::HashVar(full_name)))
}

/// Whether `after`, what follows a `&`, ends the term there: a closer, a
/// separator, an assignment, a statement modifier or the end of the input.
// Cost: O(w), w = whitespace before the next token.
fn bare_code_sigil_ends(after: &str) -> bool {
    let Ok((next, _)) = crate::parser::helpers::ws(after) else {
        return false;
    };
    next.is_empty()
        || next.starts_with(['}', ';', ')', ',', ']', '='])
        || (next.len() < after.len()
            && crate::parser::stmt::modifier::is_stmt_modifier_keyword(next))
}

/// Parse a &code variable reference.
/// Handles `&foo`, twigil forms `&?BLOCK`, operator references like `&infix:<+>`,
/// package-qualified code refs like `&SETTING::OUTER::name`, and indirect package
/// lookups like `&::($expr)::name` or `&CALLER::($expr)::name`.
pub fn code_var(input: &str) -> PResult<'_, Expr> {
    super::ident::refuse_dynamic_in_package(input)?;
    let (input, _) = parse_char(input, '&')?;
    if let Some(err) = doc_var_error('&', input) {
        return Err(err);
    }
    // A bare `&` is an anonymous `state` callable, as a bare `$` is a scalar
    // (`{ say & }` says `(Callable)`, #22962). A `&` with a term after it is the
    // all-junction infix (`Int & Str`), whose left operand's parser may ask.
    // `&& 1` is a bare `&&`, the callable, ahead of a second term.
    if let Some(after) = input.strip_prefix('&')
        && let Ok((next, _)) = crate::parser::helpers::ws(after)
        && next.len() < after.len()
        && next.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '$' | '@' | '"' | '\''))
        && !crate::parser::stmt::modifier::is_stmt_modifier_keyword(next)
    {
        return Err(PError::fatal_at(
            "Confused. Two terms in a row".to_string(),
            after,
        ));
    }
    if bare_code_sigil_ends(input) {
        let name = crate::ast::anon_state::fresh_code_name();
        crate::parser::stmt::simple::record_anon_state_name(&format!("&{name}"));
        return Ok((input, Expr::CodeVar(name)));
    }
    // `&::f` / `&::Pkg::f`: the optional leading `::` names the same routine
    // as `&f` / `&Pkg::f` (#22962).
    if let Some(after) = input.strip_prefix("::")
        && after.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && parse_qualified_ident_with_hyphens(after).is_ok_and(|(rest, _)| !rest.starts_with("::"))
    {
        let (rest, var) = code_var_name(after)?;
        let var = match var {
            Expr::CodeVar(name) => super::ident::leading_colon_variable("&", name, Expr::CodeVar),
            other => other,
        };
        return Ok((rest, var));
    }
    code_var_name(input)
}

/// The code variable whose name, after the `&`, starts at `input`.
// Cost: O(n), n = length of the name and of an expression inside it.
fn code_var_name(input: &str) -> PResult<'_, Expr> {
    // `.` twigil: `&.name` → the public accessor of a `has &.name` callable
    // attribute, i.e. `self.name`, mirroring `$.attr`. Desugaring to the method
    // call (rather than a `.`-named CodeVar) reuses the accessor dispatch, so a
    // following `.( ... )` invokes the returned callable (`&.function.($x)`).
    if input.starts_with('.')
        && input.len() > 1
        && (input.as_bytes()[1].is_ascii_alphabetic() || input.as_bytes()[1] == b'_')
    {
        let after_dot = &input[1..];
        let (rest, name) = parse_qualified_ident_with_hyphens(after_dot)?;
        // An explicit arg list immediately after the accessor name
        // (`&.cb(...)`) belongs to THIS method call, not to a follow-on
        // invocation of whatever it returns. Without consuming it here, the
        // generic postfix `expr(args)` rule (which treats any callable
        // expression followed by `(` as "invoke the result") wrapped an
        // extra invocation around the already-zero-arg accessor call, so
        // `&.cb()(|%args)` called the stored callable TWICE: once with no
        // args (via the phantom wrap) and once with `%args` (via the
        // trailing call on that empty-arg result) — see
        // Jupyter::Kernel::Comm.run, which relies on exactly this idiom to
        // fetch a callable attribute and invoke it with computed named args.
        let (rest, args) = if rest.starts_with('(') {
            let (r, _) = parse_char(rest, '(')?;
            let (r, _) = ws(r)?;
            let (r, args) = crate::parser::primary::parse_call_arg_list(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            (r, args)
        } else {
            (rest, Vec::new())
        };
        // The `self` is marked, so RakuAST keeps `Var::Attribute::Public("&.name")`.
        let target = Expr::spelled(Expr::BareWord("self".to_string()), || {
            crate::ast::spelled::Spelling::AttributeCall('&')
        });
        return Ok((
            rest,
            Expr::MethodCall {
                target: Box::new(target),
                name: crate::symbol::Symbol::intern(&name),
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            },
        ));
    }
    // Named placeholder callable: `&:name` (the `&` counterpart of `$:name`).
    if let Some(after_colon) = input.strip_prefix(':')
        && after_colon.starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        let (rest, name) = parse_ident_with_hyphens(after_colon)?;
        return Ok((rest, Expr::CodeVar(format!(":{}", name))));
    }
    // Dereference callable stored in a variable/expression:
    // &$x, &@x, &%x, &($expr)
    if input.starts_with('$') {
        return scalar_var(input);
    }
    if input.starts_with('@') {
        return array_var(input);
    }
    if input.starts_with('%') {
        return hash_var(input);
    }
    // A contextualizer takes another contextualizer as its operand, so the
    // sigils stack: `&&(0, 1)` is `&(&(0, 1))` and `&&f` is `&(&f)`. Without
    // this the second `&` is not a term at all, which is what made a statement
    // beginning with `&&(...)` unparsable.
    if input.starts_with('&') {
        return code_var(input);
    }
    // `&( ... )` is an item contextualizer, as `$( ... )` is: `&(1; 2)` is 2.
    if input.starts_with('(') {
        return crate::parser::primary::container::item_parens(input);
    }
    // Callable block literal dereference: &{ ... }
    if input.starts_with('{') {
        let (rest, body) = crate::parser::primary::misc::parse_block_body(input)?;
        return Ok((
            rest,
            Expr::AnonSub {
                body,
                is_rw: false,
                is_raw: false,
                is_block: true,
                doc: Default::default(),
            },
        ));
    }
    // Handle &[op] — short form for &infix:<op>
    if let Some(after_bracket) = input.strip_prefix('[')
        && let Some(end_pos) = matching_op_bracket_end(after_bracket)
    {
        let op_name = &after_bracket[..end_pos];
        let rest = &after_bracket[end_pos + 1..];
        // A bare lowercase *word* inside `&[...]` must name a real word infix
        // (`&[cmp]`, `&[min]`, ...) or a user-declared `infix:<word>`. An unknown
        // word (`&[doesntexist]`) is a compile error: "Missing infix inside []".
        // Restricted to all-lowercase-letter names so symbolic ops (`&[+]`) and
        // uppercase meta-ops (`&[Z]`, `&[Xcmp]`) are never affected.
        if !op_name.is_empty()
            && op_name.bytes().all(|b| b.is_ascii_lowercase())
            && !is_known_word_infix(op_name)
            && !crate::parser::stmt::simple::is_user_defined_infix(op_name)
        {
            let message = "Missing infix inside []".to_string();
            let exception = crate::ast::compile_error::CompileError::make_exception(
                "X::Syntax::Missing",
                &[
                    (
                        "what",
                        crate::ast::compile_error::ErrAttr::str("infix".to_string()),
                    ),
                    (
                        "message",
                        crate::ast::compile_error::ErrAttr::str(message.clone()),
                    ),
                ],
            );
            return Err(PError::fatal_with_exception(message, Box::new(exception)));
        }
        let full_name = format!("infix:<{}>", unbracketed_meta_op(op_name));
        return Ok((rest, Expr::CodeVar(full_name)));
    }
    // Handle &Pkg::...::("name") — a package-qualified symbolic code deref, e.g.
    // `&CALLER::LEXICAL::("infix:<+>")`. The name is built at runtime as
    // `Pkg::...::<key>` and resolved as a code variable, so the pseudo-package
    // prefix selects the scope rather than becoming part of the bare name.
    if let Some((parts, at_scope)) = split_qualified_symbolic_head(input) {
        let (after_expr, key_expr) = crate::parser::expr::expression(&at_scope[3..])?;
        let (after_expr, _) = ws(after_expr)?;
        let (after_expr, _) = parse_char(after_expr, ')')?;
        // `&CALLER::($expr)::name` is a different construct: the parenthesised
        // expression names the *package* and the tail names the routine.
        if parts.len() == 1
            && parts[0] == "CALLER"
            && let Some(after_sep) = after_expr.strip_prefix("::")
            && let Ok((rest, name)) = parse_ident_with_hyphens(after_sep)
        {
            return Ok((
                rest,
                Expr::IndirectCodeLookup {
                    package: Box::new(key_expr),
                    name: normalize_raku_identifier(name),
                    caller: true,
                },
            ));
        }
        let combined = Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(format!(
                "{}::",
                parts.join("::")
            )))),
            op: crate::token_kind::TokenKind::Tilde,
            right: Box::new(key_expr),
            form: Default::default(),
        };
        let (rest, combined) = crate::parser::primary::var::scalar::parse_symbolic_deref_segments(
            after_expr, combined,
        )?;
        return Ok((
            rest,
            Expr::SymbolicDeref {
                sigil: "&".to_string(),
                expr: Box::new(combined),
            },
        ));
    }
    // Handle &CALLER::($expr)::name — CALLER prefix followed by indirect lookup
    if let Some(after_caller) = input.strip_prefix("CALLER::(") {
        let (after_expr, expr) = crate::parser::expr::expression(ws(after_caller)?.0)?;
        let (after_expr, _) = parse_char(after_expr, ')')?;
        let (after_expr, _) = ws(after_expr)?;
        if let Some(after_sep) = after_expr.strip_prefix("::") {
            let (rest, name) = parse_ident_with_hyphens(after_sep)?;
            return Ok((
                rest,
                Expr::IndirectCodeLookup {
                    package: Box::new(expr),
                    name: normalize_raku_identifier(name),
                    caller: true,
                },
            ));
        }
        return Err(PError::expected(":: after indirect package lookup"));
    }
    // Handle &::($expr)::name — indirect package lookup
    // Handle &::($expr) — symbolic code dereference (looks up &name at runtime)
    if let Some(after_colons) = input.strip_prefix("::(") {
        let (after_expr, expr) = crate::parser::expr::expression(ws(after_colons)?.0)?;
        // `&::( $name )` (ProcStats): whitespace may precede the `)`.
        let (after_expr, _) = ws(after_expr)?;
        let (after_expr, _) = parse_char(after_expr, ')')?;
        if let Some(after_sep) = after_expr.strip_prefix("::") {
            let (rest, name) = parse_ident_with_hyphens(after_sep)?;
            return Ok((
                rest,
                Expr::IndirectCodeLookup {
                    package: Box::new(expr),
                    name: normalize_raku_identifier(name),
                    caller: false,
                },
            ));
        }
        // No ::name suffix — this is &::("name"), a symbolic code variable deref
        return Ok((
            after_expr,
            Expr::SymbolicDeref {
                sigil: "&".to_string(),
                expr: Box::new(expr),
            },
        ));
    }
    if let Ok((suffix, _)) = parse_qualified_ident_with_hyphens(input)
        && let Some((rest, name)) =
            crate::parser::stmt::parse_extended_sub_name(input, suffix, true)
    {
        return Ok((rest, Expr::CodeVar(name)));
    }
    // Handle package-qualified code refs: &SETTING::OUTER::...::name
    // or &CALLER::SETTING::OUTER::...::name
    if let Ok((_, first_ident)) = parse_ident_with_hyphens(input)
        && is_pseudo_package(first_ident)
    {
        let after_first = &input[first_ident.len()..];
        if after_first.starts_with("::") {
            // Consume the full Package::Package::...::name chain
            let mut pos = 0;
            let mut qualified = String::new();
            loop {
                if let Ok((_, ident)) = parse_ident_with_hyphens(&input[pos..]) {
                    let after_ident = &input[pos + ident.len()..];
                    if after_ident.starts_with("::") {
                        // A pseudo-package, or a package below one
                        // (`&GLOBAL::Pkg::name`): consume it and the ::
                        qualified.push_str(ident);
                        qualified.push_str("::");
                        pos += ident.len() + 2;
                        continue;
                    }
                    // This is the final name
                    pos += ident.len();
                    // `&CORE::infix:<+>`: the operator suffix follows the
                    // category, as in the package-qualified form below.
                    if matches!(
                        ident,
                        "infix"
                            | "prefix"
                            | "postfix"
                            | "term"
                            | "circumfix"
                            | "postcircumfix"
                            | "trait_mod"
                    ) && let Some((r, OperatorCodeRefSuffix::Static(op_name))) =
                        parse_operator_code_ref_suffix(ident, &input[pos..])
                    {
                        qualified.push_str(&op_name);
                        return Ok((r, Expr::CodeVar(qualified)));
                    }
                    qualified.push_str(&normalize_raku_identifier(ident));
                    return Ok((&input[pos..], Expr::CodeVar(qualified)));
                }
                break;
            }
        }
    }
    // Handle package-qualified code refs: &ClassName::method, &Foo::Bar::method, etc.
    if let Ok((_, first_ident)) = parse_ident_with_hyphens(input) {
        let after_first = &input[first_ident.len()..];
        if after_first.starts_with("::") {
            let mut pos = 0;
            let mut parts: Vec<String> = Vec::new();
            // Consume all Ident:: segments
            loop {
                if let Ok((_, ident)) = parse_ident_with_hyphens(&input[pos..]) {
                    let after_ident = &input[pos + ident.len()..];
                    if after_ident.starts_with("::") {
                        parts.push(normalize_raku_identifier(ident));
                        pos += ident.len() + 2; // skip ident and ::
                        continue;
                    }
                    // Final identifier (no :: after it)
                    parts.push(normalize_raku_identifier(ident));
                    pos += ident.len();
                    // `&Pkg::infix:<op>`: a package-qualified operator
                    // reference carries its `:<op>` suffix after the category.
                    if parts.len() >= 2
                        && matches!(
                            ident,
                            "infix"
                                | "prefix"
                                | "postfix"
                                | "term"
                                | "circumfix"
                                | "postcircumfix"
                                | "trait_mod"
                        )
                        && let Some((r, OperatorCodeRefSuffix::Static(op_name))) =
                            parse_operator_code_ref_suffix(ident, &input[pos..])
                    {
                        parts.pop();
                        parts.push(op_name);
                        return Ok((r, Expr::CodeVar(parts.join("::"))));
                    }
                    if parts.len() >= 2 {
                        let qualified = parts.join("::");
                        return Ok((&input[pos..], Expr::CodeVar(qualified)));
                    }
                }
                break;
            }
        }
    }
    // Handle twigils on code vars: &?BLOCK, &!DISPATCHER, &^x, &*FOO
    let (rest, twigil) = if let Some(stripped) = input.strip_prefix('?') {
        (stripped, "?")
    } else if let Some(stripped) = input.strip_prefix('!') {
        (stripped, "!")
    } else if let Some(stripped) = input.strip_prefix('^') {
        (stripped, "^")
    } else if starts_named_placeholder(input) {
        (&input[1..], ":")
    } else if let Some(stripped) = input.strip_prefix('*') {
        (stripped, "*")
    } else {
        (input, "")
    };
    if twigil.is_empty()
        && let Ok((op_rest, op_name)) = crate::parser::stmt::parse_sub_name_pub(rest)
        && matches!(
            op_name.as_str(),
            n if n.starts_with("infix:<")
                || n.starts_with("prefix:<")
                || n.starts_with("postfix:<")
                || n.starts_with("term:<")
                || n.starts_with("circumfix:<")
                || n.starts_with("postcircumfix:<")
                || n.starts_with("trait_mod:<")
        )
        // `parse_sub_name_pub` only resolves a `:<<...>>`/`:«...»` operator
        // name through the compile-time-*constant* registry (`constant`
        // declarations), falling back to the raw, unresolved text when the
        // name isn't a registered constant (e.g. `BEGIN my $plus = '+'`).
        // A leftover interpolation sigil in the resolved name means that
        // fallback fired, so skip this static path and let the slower
        // `parse_operator_code_ref_suffix` path below build a genuine
        // runtime lookup instead.
        && !op_name.contains(['$', '@', '%'])
    {
        return Ok((op_rest, Expr::CodeVar(op_name)));
    }

    let (rest, name) = parse_ident_with_hyphens(rest)?;
    if twigil.is_empty()
        && let Some(error) = crate::parser::stmt::sub::interpolated_bracket_error(rest)
    {
        return Err(error);
    }
    // Check for operator reference:
    // &infix:<OP>, &infix:<<OP>>, &infix:«OP», &[op], ...
    if twigil.is_empty()
        && matches!(
            name,
            "infix" | "prefix" | "postfix" | "term" | "circumfix" | "postcircumfix" | "trait_mod"
        )
        && let Some((r, suffix)) = parse_operator_code_ref_suffix(name, rest)
    {
        let code_var_expr = match suffix {
            OperatorCodeRefSuffix::Static(full_name) => Expr::CodeVar(full_name),
            // `:<<...>>` / `:«...»` / a bare `:[...]` interpolate/evaluate their
            // content at runtime (unlike the literal `:<...>` form), so the
            // operator name is only known at runtime. Build it as string
            // concatenation and resolve it the same way `&::("infix:<+>")`
            // does (SymbolicDeref), rather than a compile-time CodeVar
            // constant.
            OperatorCodeRefSuffix::Dynamic(name_expr) => Expr::SymbolicDeref {
                sigil: "&".to_string(),
                expr: Box::new(Expr::Binary {
                    left: Box::new(Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str(format!(
                            "{name}:<"
                        )))),
                        op: crate::token_kind::TokenKind::Tilde,
                        right: Box::new(name_expr),
                        form: Default::default(),
                    }),
                    op: crate::token_kind::TokenKind::Tilde,
                    right: Box::new(Expr::Literal(crate::ast::Literal::str(">".to_string()))),
                    form: Default::default(),
                }),
            },
        };
        return Ok((r, code_var_expr));
    }
    let full_name = if twigil.is_empty() {
        normalize_raku_identifier(name)
    } else {
        format!("{}{}", twigil, normalize_raku_identifier(name))
    };
    // A colonpair is part of the name (`&?ROUTINE:signature`), which then is
    // that of no compiler variable.
    let (rest, full_name) = if twigil == "?" {
        super::adverb::parse_var_name_adverb_suffixes(rest, full_name)
    } else {
        (rest, full_name)
    };
    crate::rakuast::inline_block_var::note_code_var(&full_name);
    Ok((rest, Expr::CodeVar(full_name)))
}

/// The operator name suffix (`:<+>`, `:<<$plus>>`, `:«$plus»`, `:[$plus]`)
/// following an extended identifier category (`infix`, `prefix`, ...).
enum OperatorCodeRefSuffix {
    /// `:<...>` (and the quoted-string `:['...']`/`:["..."]` forms) — the
    /// operator name is known at compile time.
    Static(String),
    /// `:<<...>>` / `:«...»` (qq-style interpolation) or a bare `:[expr]`
    /// (a runtime expression) — the operator name is only known at
    /// runtime.
    Dynamic(Expr),
}

fn parse_operator_code_ref_suffix<'a>(
    category: &str,
    rest: &'a str,
) -> Option<(&'a str, OperatorCodeRefSuffix)> {
    if let Some(after_open) = rest.strip_prefix(":<<")
        && let Some(end_pos) = after_open.find(">>")
    {
        let symbol = after_open[..end_pos].trim();
        let after_close = &after_open[end_pos + 2..];
        let name_expr = crate::parser::primary::quote_adverbs::process_content_with_flags(
            symbol,
            &crate::parser::primary::quote_adverbs::QuoteFlags::qq_double(),
        )
        .ok()?;
        return Some((after_close, OperatorCodeRefSuffix::Dynamic(name_expr)));
    }

    if let Some(after_open) = rest.strip_prefix(":<") {
        // Nested <...> is valid in categorical operator names.
        let mut depth = 1u32;
        let mut chars = after_open.char_indices();
        while let Some((i, c)) = chars.next() {
            match c {
                '>' => {
                    depth -= 1;
                    if depth == 0 {
                        let symbol =
                            crate::parser::stmt::sub::unescape_operator_symbol(&after_open[..i]);
                        let after_close = &after_open[i + 1..];
                        return Some((
                            after_close,
                            OperatorCodeRefSuffix::Static(format!("{category}:<{symbol}>")),
                        ));
                    }
                }
                '<' => depth += 1,
                '\\' => {
                    chars.next();
                }
                _ => {}
            }
        }
    }

    if let Some(after_open) = rest.strip_prefix(":\u{ab}")
        && let Some(end_pos) = after_open.find('\u{bb}')
    {
        let symbol = after_open[..end_pos].trim();
        let after_close = &after_open[end_pos + '\u{bb}'.len_utf8()..];
        let name_expr = crate::parser::primary::quote_adverbs::process_content_with_flags(
            symbol,
            &crate::parser::primary::quote_adverbs::QuoteFlags::qq_double(),
        )
        .ok()?;
        return Some((after_close, OperatorCodeRefSuffix::Dynamic(name_expr)));
    }

    if let Some(after_open) = rest.strip_prefix(":['")
        && let Some(end_pos) = after_open.find("']")
    {
        let symbol = after_open[..end_pos]
            .replace("\\'", "'")
            .replace("\\\\", "\\");
        let after_close = &after_open[end_pos + 2..];
        return Some((
            after_close,
            OperatorCodeRefSuffix::Static(format!("{category}:<{symbol}>")),
        ));
    }

    if let Some(after_open) = rest.strip_prefix(":[\"")
        && let Some(end_pos) = after_open.find("\"]")
    {
        let symbol = &after_open[..end_pos];
        let after_close = &after_open[end_pos + 2..];
        return Some((
            after_close,
            OperatorCodeRefSuffix::Static(format!("{category}:<{symbol}>")),
        ));
    }

    // A bare expression inside `[...]` (no quotes), e.g. `&infix:[$plus]` —
    // the operator name is a runtime value, not a string literal.
    if let Some(after_open) = rest.strip_prefix(":[")
        && let Ok((after_expr, expr)) = crate::parser::expr::expression(after_open)
        && let Some(after_close) = after_expr.strip_prefix(']')
    {
        return Some((after_close, OperatorCodeRefSuffix::Dynamic(expr)));
    }

    None
}

/// The complete set of all-lowercase-letter word infix operators, used to
/// validate the `&[word]` operator-reference form. Symbolic infixes (`&[+]`)
/// and uppercase meta-ops (`&[Z]`, `&[Xcmp]`) are handled separately and are
/// never checked against this list.
///
/// Also reused by `parser::expr::operators::parse_prefix_unary_op`'s `!!`
/// double-negation check: a word infix's own name can never be a term, so
/// `!!eq`/`!!and`/`!!div` etc. are illegal (`X::Syntax::Confused`), not
/// double negation of a bareword call.
pub fn is_known_word_infix(name: &str) -> bool {
    matches!(
        name,
        "div"
            | "mod"
            | "gcd"
            | "lcm"
            | "min"
            | "max"
            | "minmax"
            | "cmp"
            | "leg"
            | "coll"
            | "unicmp"
            | "eqv"
            | "before"
            | "after"
            | "and"
            | "or"
            | "xor"
            | "andthen"
            | "orelse"
            | "notandthen"
            | "x"
            | "xx"
            | "but"
            | "does"
            | "o"
            | "eq"
            | "ne"
            | "lt"
            | "gt"
            | "le"
            | "ge"
    )
}

/// `R[~~]` / `Z[+]` / `X[,]` name the same operator as `R~~` / `Z+` / `X,`:
/// the brackets only group the inner operator. The runtime resolves the
/// unbracketed spelling, so `&[R[~~]]` is rewritten to `&[R~~]` here.
// Cost: O(n), n = the operator's length.
fn unbracketed_meta_op(op: &str) -> std::borrow::Cow<'_, str> {
    let mut chars = op.chars();
    if let Some(meta @ ('R' | 'Z' | 'X')) = chars.next()
        && let Some(inner) = chars
            .as_str()
            .strip_prefix('[')
            .and_then(|r| r.strip_suffix(']'))
        && !inner.is_empty()
    {
        return std::borrow::Cow::Owned(format!("{meta}{}", unbracketed_meta_op(inner)));
    }
    std::borrow::Cow::Borrowed(op)
}

/// `@N` / `%N`: the numbered capture `$N` contextualized by `method` (`list`
/// for `@N`, `hash` for `%N`), as Raku defines them. `None` when `rest` does
/// not open with a digit.
// Cost: O(d), d = digits of the capture number.
fn numbered_capture_contextualized<'a>(rest: &'a str, method: &str) -> Option<(&'a str, Expr)> {
    if !rest.starts_with(|c: char| c.is_ascii_digit()) {
        return None;
    }
    let digits_end = rest
        .find(|c: char| !c.is_ascii_digit())
        .unwrap_or(rest.len());
    let trimmed = rest[..digits_end].trim_start_matches('0');
    let name = if trimmed.is_empty() { "0" } else { trimmed };
    let call = Expr::MethodCall {
        target: Box::new(Expr::Var(name.to_string())),
        name: crate::symbol::Symbol::intern(method),
        args: vec![],
        modifier: None,
        quoted: false,
        sugar: true,
    };
    // RakuAST keeps the capture variable with the sigil it was written with.
    let sigil = if method == "list" { '@' } else { '%' };
    Some((
        &rest[digits_end..],
        Expr::spelled(call, || crate::ast::spelled::Spelling::CaptureSigil(sigil)),
    ))
}
