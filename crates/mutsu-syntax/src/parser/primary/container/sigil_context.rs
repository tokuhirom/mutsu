use crate::ast::{ContextKind, Expr, Stmt};
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

use super::array::array_literal;
use super::paren::paren_expr;

/// `$(STMT; STMT; ...)`, `@(...)` or `%(...)`: the contextualizer over the
/// statements as one scope-transparent block, whose value is that of the last.
///
/// Built here for the parser and for RakuAST lowering, and taken apart again
/// by [`context_statements`] when `.AST` renders the written
/// `Contextualizer::*(StatementSequence(..))`.
// Cost: O(1).
pub fn context_statements_expr(kind: ContextKind, stmts: Vec<Stmt>) -> Expr {
    Expr::Contextualizer {
        kind,
        inner: Box::new(Expr::desugar_block(stmts)),
    }
}

/// The statements a contextualizer holds, when `inner`, its operand, is the
/// block [`context_statements_expr`] builds.
// Cost: O(1).
pub fn context_statements(inner: &Expr) -> Option<&[Stmt]> {
    match inner {
        Expr::DoBlock {
            body,
            label: None,
            origin: crate::ast::DoBlockOrigin::Desugar,
        } => Some(body.as_slice()),
        _ => None,
    }
}

/// The parentheses of a contextualizer, which hold a statement sequence and
/// not a semilist: `@(1; 2)` is `(2,)`.
// Cost: O(n), n = length of the contents.
fn context_parens(input: &str) -> PResult<'_, Expr> {
    let inner = input
        .strip_prefix('(')
        .ok_or_else(|| PError::expected("contextualizer parentheses"))?;
    let statements = crate::parser::primary::var::statement_sequence(inner);
    let statements = match statements {
        Ok((rest, sequence)) if sequence.is_plain() => Ok((rest, sequence.stmts)),
        // `$(;)` holds only empty statements: the empty list `$( )`.
        Ok((rest, sequence)) if sequence.stmts.is_empty() => {
            return Ok((rest, Expr::ArrayLiteral(Vec::new())));
        }
        Ok((rest, sequence)) => return Ok((rest, Expr::desugar_block(sequence.stmts))),
        Err(e) => Err(e),
    };
    let single =
        crate::parser::unclosed::bracketed(crate::parser::unclosed::CONTEXTUALIZER, input, || {
            paren_expr(input)
        });
    match (single, statements) {
        // `@(if $x { ... })`: a statement that is no expression.
        (Err(_), Ok((rest, stmts))) if stmts.iter().any(is_control) => {
            Ok((rest, Expr::desugar_block(stmts)))
        }
        (single, _) => single,
    }
}

/// Whether `stmt` is a control statement, which no expression parser takes.
// Cost: O(1).
fn is_control(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::If { .. }
            | Stmt::For { .. }
            | Stmt::Given { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::When { .. }
            | Stmt::Ast(_)
    )
}

/// The operand of a contextualizer that is itself one: `@$(1, 2)`,
/// `$%(a => 1)`, `%@[1, 2]`. The sigils stack, and the innermost one takes the
/// parentheses, the array composer or (after `$`) the hash composer. A lone
/// sigil is read here only before an array composer (`@[1, 2]`, `%[1, 2]`).
// Cost: O(n), n = length of the term.
pub fn stacked_contextualizer(input: &str) -> PResult<'_, Expr> {
    let not_one = || PError::expected("contextualizer");
    let kind_of = |sigil: u8| match sigil {
        b'@' => ContextKind::List,
        b'%' => ContextKind::Hash,
        _ => ContextKind::Item,
    };
    let depth = input
        .bytes()
        .take_while(|b| matches!(b, b'$' | b'@' | b'%' | b'&'))
        .count();
    let Some(innermost) = depth.checked_sub(1) else {
        return Err(not_one());
    };
    let term = &input[innermost..];
    let wrap = |kind, inner| Expr::Contextualizer {
        kind,
        inner: Box::new(inner),
    };
    let (rest, mut expr) = match (term.as_bytes(), innermost) {
        ([sigil @ (b'@' | b'%'), b'[', ..], _) => {
            let (rest, array) = array_literal(&term[1..])?;
            (rest, wrap(kind_of(*sigil), array))
        }
        (_, 0) => return Err(not_one()),
        ([b'$' | b'&', b'(', ..], _) => item_parens(&term[1..])?,
        ([b'@', b'(', ..], _) => list_context_paren_expr(term)?,
        ([b'%', b'(', ..], _) => {
            super::array::percent_hash_literal(term).or_else(|_| hash_context_paren_expr(term))?
        }
        ([b'$', b'[', ..], _) => itemized_bracket_expr(term)?,
        ([b'$', b'{', ..], _) => itemized_brace_expr(term)?,
        _ => return Err(not_one()),
    };
    for sigil in input.as_bytes()[..innermost].iter().rev() {
        expr = wrap(kind_of(*sigil), expr);
    }
    Ok((rest, expr))
}

/// Parse itemized parenthesized expression: `$(...)`.
///
/// In Raku, `$(expr)` creates an item container — the value is evaluated and
/// wrapped in a scalar so that operations like `.flat` treat it as a single
/// opaque element.  We lower this to a method call `.item` on the inner
/// expression, which mirrors what Rakudo does internally.
pub fn itemized_paren_expr(input: &str) -> PResult<'_, Expr> {
    let Some(rest) = input.strip_prefix('$') else {
        return Err(PError::expected("itemized parenthesized expression"));
    };
    item_parens(rest)
}

/// The parentheses of an item contextualizer, after its sigil: `$(...)`, and
/// `&(...)`, which rakudo reads the same way.
// Cost: O(n), n = length of the contents.
pub(in crate::parser) fn item_parens(rest: &str) -> PResult<'_, Expr> {
    if !rest.starts_with('(') {
        return Err(PError::expected("itemized parenthesized expression"));
    }
    let (rest, inner) = context_parens(rest)?;
    // $(expr) compiles to expr.item — wraps the value in a Scalar container
    Ok((
        rest,
        Expr::Contextualizer {
            kind: ContextKind::Item,
            inner: Box::new(inner),
        },
    ))
}

/// Parse list-context parenthesized expression: `@(...)`.
///
/// In Raku, `@(expr)` coerces the expression into list context.
/// We lower this to a method call `.list` on the inner expression.
pub fn list_context_paren_expr(input: &str) -> PResult<'_, Expr> {
    let Some(rest) = input.strip_prefix('@') else {
        return Err(PError::expected("list-context parenthesized expression"));
    };
    if !rest.starts_with('(') {
        return Err(PError::expected("list-context parenthesized expression"));
    }
    let (rest, inner) = context_parens(rest)?;
    Ok((
        rest,
        Expr::Contextualizer {
            kind: ContextKind::List,
            inner: Box::new(inner),
        },
    ))
}

/// Parse hash-context parenthesized expression: `%(...)`.
///
/// In Raku, `%(expr)` coerces the expression into hash context.
/// We lower this to a method call `.hash` on the inner expression.
pub fn hash_context_paren_expr(input: &str) -> PResult<'_, Expr> {
    let Some(rest) = input.strip_prefix('%') else {
        return Err(PError::expected("hash-context parenthesized expression"));
    };
    if !rest.starts_with('(') {
        return Err(PError::expected("hash-context parenthesized expression"));
    }
    let (rest, inner) = context_parens(rest)?;
    Ok((
        rest,
        Expr::Contextualizer {
            kind: ContextKind::Hash,
            inner: Box::new(inner),
        },
    ))
}

/// Parse itemized brace expression: `${ }`.
///
/// In Raku, `${ a => 1, b => 2 }` creates an itemized hash — it wraps the
/// hash in a Scalar container so it's treated as a single element.
pub fn itemized_brace_expr(input: &str) -> PResult<'_, Expr> {
    let Some(rest) = input.strip_prefix('$') else {
        return Err(PError::expected("itemized brace expression"));
    };
    if !rest.starts_with('{') {
        return Err(PError::expected("itemized brace expression"));
    }
    let block_start = rest;
    // rakudo's `special_variable:sym<${ }>` guard decides this before the block
    // is parsed: a `{...}` holding a pair, a `=>` or a `|%` slip is the Raku
    // contextualizer, not the Perl 5 deref (see `is_brace_contextualizer`).
    let is_contextualizer = crate::parser::primary::var::is_brace_contextualizer(
        crate::parser::primary::var::brace_deref_text(block_start),
    );
    let (rest, inner) = crate::parser::primary::misc::block_or_hash_expr(rest)?;
    // When the inner expression is a Hash literal, ${ } creates an itemized hash
    // (wrapped in a Scalar container), not a Capture.
    if is_contextualizer || matches!(inner, Expr::Hash(..)) {
        Ok((
            rest,
            Expr::MethodCall {
                target: Box::new(inner),
                name: Symbol::intern("item"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: true,
            },
        ))
    } else {
        // ${expr} where expr is not a hash is Perl 5 scalar dereference syntax
        let block_src = &block_start[..block_start.len() - rest.len()];
        let deref_inner = block_src
            .strip_prefix('{')
            .and_then(|s| s.strip_suffix('}'))
            .unwrap_or("expr");
        Err(crate::parser::parse_result::PError::from_typed(
            crate::ast::compile_error::CompileError::obsolete_p5_deref('$', deref_inner),
        ))
    }
}

/// Parse itemized bracket expression: `$[...]`.
///
/// Rakudo lowers this as a normal bracket constructor followed by `.item`.
pub fn itemized_bracket_expr(input: &str) -> PResult<'_, Expr> {
    let Some(rest) = input.strip_prefix('$') else {
        return Err(PError::expected("itemized bracket expression"));
    };
    if !rest.starts_with('[') {
        return Err(PError::expected("itemized bracket expression"));
    }
    let (rest, inner) = array_literal(rest)?;
    Ok((
        rest,
        Expr::MethodCall {
            target: Box::new(inner),
            name: Symbol::intern("item"),
            args: vec![],
            modifier: None,
            quoted: false,
            sugar: true,
        },
    ))
}
