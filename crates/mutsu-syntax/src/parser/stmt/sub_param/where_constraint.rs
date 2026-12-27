use crate::ast::{Expr, Stmt};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The constraint after a parameter's `where`, together with those of the
/// `where` clauses behind it: a value has to pass each one, the first one first.
// Cost: O(n), n = length of the clauses.
pub fn parse_where_constraint_expr(input: &str) -> PResult<'_, Expr> {
    let (mut rest, first) = parse_one_constraint(input)?;
    let mut passed: Option<Expr> = None;
    let mut last = first;
    while let Some(r) = crate::parser::stmt::keyword("where", ws(rest)?.0) {
        let (r, next) = parse_one_constraint(r)?;
        passed = Some(all_pass(passed, std::mem::replace(&mut last, next)));
        rest = r;
    }
    let constraint = match passed {
        None => last,
        some => Expr::AnonSub {
            body: vec![Stmt::Expr(all_pass(some, last))],
            is_rw: false,
            is_raw: false,
            is_block: true,
            doc: Default::default(),
        },
    };
    Ok((rest, constraint))
}

/// `passed && $_ ~~ constraint`, or the match alone.
// Cost: O(1).
fn all_pass(passed: Option<Expr>, constraint: Expr) -> Expr {
    let binary = |left, op, right| Expr::Binary {
        left: Box::new(left),
        op,
        right: Box::new(right),
        form: Default::default(),
    };
    let matches = binary(
        Expr::Var("_".to_string()),
        TokenKind::SmartMatch,
        constraint,
    );
    match passed {
        None => matches,
        Some(passed) => binary(passed, TokenKind::AndAnd, matches),
    }
}

// Cost: O(n), n = length of the constraint.
fn parse_one_constraint(input: &str) -> PResult<'_, Expr> {
    let (r, _) = ws(input)?;
    if r.starts_with('{')
        && let (after, body) = crate::parser::primary::parse_block_body(r)?
        // `where { $_ > 4 } | { $_ < 0 }`, `where { ... }.so`: the block is an
        // operand of a longer expression (#23182).
        && !block_is_operand(after)
    {
        let r = after;
        if stmts_lead_with_whatever(&body) {
            return Err(malformed_double_closure_error());
        }
        return Ok((
            r,
            Expr::AnonSub {
                body,
                is_rw: false,
                is_raw: false,
                is_block: true,
                doc: Default::default(),
            },
        ));
    }
    // Parse the constraint without consuming a trailing `=` default value: in a
    // signature `$x where <constraint> = <default>`, the `=` introduces the
    // parameter default, not an assignment to the constraint expression.
    crate::parser::expr::tighter_than_assignment(input)
}

/// Whether an operator or a postfix follows a block, on its line.
// Cost: O(w), w = bytes of the leading word.
fn block_is_operand(after: &str) -> bool {
    let next = after.trim_start_matches([' ', '\t']);
    !next.starts_with("->")
        && !next.starts_with("--")
        && !(next.starts_with('.') && next.len() < after.len())
        && crate::parser::stmt::decl::infix_follows_declarator(next)
}

/// An optional `where` clause after a sigilless parameter name (`\N where
/// * > 0`, `+bar where all-items ...`), with the whitespace after it. Returns
/// the input unchanged and `None` when no `where` follows.
pub fn parse_optional_where(input: &str) -> PResult<'_, Option<Box<Expr>>> {
    let Some(r) = crate::parser::stmt::keyword("where", input) else {
        return Ok((input, None));
    };
    let (r, _) = crate::parser::helpers::ws1(r)?;
    let (r, constraint) = parse_where_constraint_expr(r)?;
    let (r, _) = ws(r)?;
    Ok((r, Some(Box::new(constraint))))
}

pub fn malformed_double_closure_error() -> PError {
    let msg = "Malformed double closure; WhateverCode is already a closure without curlies, so either remove the curlies or use valid parameter syntax instead of *".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("closure".to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Malformed"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Reject placeholder (`$:x`, `$^x`) and twigil (`$?x`, `$=x`, `$~x`) variables
/// when they appear as a signature parameter. `input` is the remaining param
/// text, positioned at the sigil. Returns `Ok(())` when the param is not one of
/// these forms (the caller proceeds with normal parsing).
/// Reject a numeric parameter (`sub f($0) { }`). rakudo diagnoses this with the
/// same `X::Syntax::Variable::Numeric` it uses for `my $0`, distinguishing the
/// two through `.what` ("parameter" vs "variable") — which
/// `roast/S32-exceptions/misc2.t` matches on. Its message IS
/// `Cannot declare a numeric {what}`, so `.what` is derived from the text
/// rather than stored twice. Without this the signature parser merely failed to
/// find a name and the whole declaration was reported as the generic
/// `X::Syntax::Confused` parse-error blob.
///
/// Like the `my $0` twin, the rule is about the digit *property*, not ASCII.
pub fn reject_numeric_param(input: &str) -> Result<(), PError> {
    let mut chars = input.chars();
    if !matches!(chars.next(), Some('$' | '@' | '%' | '&')) {
        return Ok(());
    }
    if !chars.next().is_some_and(char::is_numeric) {
        return Ok(());
    }
    let msg = "Cannot declare a numeric parameter".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("parameter".to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Variable::Numeric"),
        attrs,
    );
    Err(PError::fatal_with_exception(msg, Box::new(ex)))
}

pub fn reject_placeholder_or_twigil_param(input: &str) -> Result<(), PError> {
    let bytes = input.as_bytes();
    if bytes.len() < 3 || !matches!(bytes[0], b'$' | b'@' | b'%' | b'&') {
        return Ok(());
    }
    let sigil = bytes[0] as char;
    let twigil = bytes[1] as char;
    if !matches!(twigil, ':' | '^' | '?' | '=' | '~') {
        return Ok(());
    }
    // `$::x` is a package-qualified variable, not a `:` placeholder.
    if twigil == ':' && bytes[2] == b':' {
        return Ok(());
    }
    // Must be followed by an identifier character to be a placeholder/twigil var.
    let after = &input[2..];
    let next = after.chars().next();
    if !next.is_some_and(|c| c.is_alphabetic() || c == '_') {
        return Ok(());
    }
    let end = after
        .find(|c: char| !c.is_alphanumeric() && c != '_')
        .unwrap_or(after.len());
    let name = &after[..end];
    let parameter = format!("{sigil}{twigil}{name}");

    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "parameter",
        crate::ast::compile_error::ErrAttr::str(parameter.clone()),
    );

    let (class, msg) = match twigil {
        ':' => {
            let right = format!(":{sigil}{name}");
            attrs.insert(
                "right",
                crate::ast::compile_error::ErrAttr::str(right.clone()),
            );
            (
                "X::Parameter::Placeholder",
                format!(
                    "Named placeholder variables like '{parameter}' are not allowed in signatures. \nDid you mean: '{right}' ?"
                ),
            )
        }
        '^' => {
            let right = format!("{sigil}{name}");
            attrs.insert(
                "right",
                crate::ast::compile_error::ErrAttr::str(right.clone()),
            );
            (
                "X::Parameter::Placeholder",
                format!(
                    "Positional placeholder variables like '{parameter}' are not allowed in signatures.  Did you mean: '{right}' ?"
                ),
            )
        }
        _ => {
            attrs.insert(
                "twigil",
                crate::ast::compile_error::ErrAttr::str(twigil.to_string()),
            );
            (
                "X::Parameter::Twigil",
                format!(
                    "Parameters with a '{twigil}' twigil, like '{parameter}', are not allowed in signatures."
                ),
            )
        }
    };
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(Symbol::intern(class), attrs);
    // A parameter is also a `my` declaration, which refuses the `?` twigil of a
    // compile-time variable first.
    if twigil == '?' {
        let (reserved, declaration) = reserved_twigil(&parameter, "my");
        let message = format!("{reserved}\n{msg}");
        return Err(PError::comp_group_with_panic(
            declaration,
            false,
            ex,
            message,
        ));
    }
    Err(PError::fatal_with_exception(msg, Box::new(ex)))
}

/// The refusal of a declaration of the compile-time variable `name` (`$?FOO`),
/// as its message and its `X::Syntax::Variable::Twigil`.
// Cost: O(n), n = length of `name`.
pub fn reserved_twigil(
    name: &str,
    scope: &str,
) -> (String, crate::ast::compile_error::CompileError) {
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let message =
        format!("Cannot use a '?' twigil on a '{scope} {name}' variable because it is reserved.");
    let text = |s: &str| ErrAttr::str(s.to_string());
    let error = CompileError::make_exception(
        "X::Syntax::Variable::Twigil",
        &[
            ("message", text(&message)),
            ("what", text("variable")),
            ("name", text(name)),
            ("twigil", text("?")),
            ("scope", text(scope)),
            ("additional", text(" because it is reserved")),
        ],
    );
    (message, error)
}

/// A `{ ... }` where-constraint is a "malformed double closure" only when its
/// body would itself curry into a WhateverCode — i.e. when the LEADING term
/// (leftmost leaf on the left spine) of a statement is a bare `*`. A `*` nested
/// as a call/method ARGUMENT (`{ .grep: * > 2 }`, `{ $_.map(* + 1) }`) forms its
/// own inner WhateverCode confined to that argument and does NOT make the block a
/// WhateverCode, so it must not trip the guard. Matches raku, which SORRYs on
/// `{ * > 2 }` (leads with `*`) but accepts `{ $_ > * }` / `{ .grep: * > 2 }`.
pub fn stmts_lead_with_whatever(stmts: &[Stmt]) -> bool {
    stmts.iter().any(stmt_leads_with_whatever)
}

// ast-walkers: allow -- a spine: follows the left operand to the leftmost leaf
fn stmt_leads_with_whatever(stmt: &Stmt) -> bool {
    match stmt {
        // `{ * }` returns a `Whatever`: there is nothing to curry.
        Stmt::Expr(Expr::Whatever | Expr::HyperWhatever) => false,
        Stmt::Expr(expr)
        | Stmt::Return(expr)
        | Stmt::Take(expr, _)
        | Stmt::Die(expr)
        | Stmt::Fail(expr) => expr_leads_with_whatever(expr),
        Stmt::Label { stmt, .. } => stmt_leads_with_whatever(stmt),
        _ => false,
    }
}

/// Walk the LEFT spine (left operand / receiver / base) to the leftmost leaf and
/// report whether the block *leads* with a `*`. Does NOT descend into argument
/// lists or right operands — a `*` there is self-contained and forms its own
/// inner WhateverCode (`{ .grep: * > 2 }`, `{ $_ > * }`).
///
/// Currying rewrites the leading `*` in two shapes, both handled here:
///   `{ * > 2 }`        -> topic-param `Lambda { is_whatever_code }` (the `*` is
///                        the standalone leading operand; always a double closure)
///   `{ * > 2 && * < 9 }`-> `AnonSubParams { is_whatever_code, params:[__wc_N] }`
///                        whose body's leftmost leaf is a `__wc_N` placeholder
/// vs the accepted `{ $_ > * }`, also `AnonSubParams`, but whose leftmost leaf is
/// the genuine `$_` (`Var("_")`), not a `__wc_N` placeholder.
// ast-walkers: allow -- a spine: follows the left operand to the leftmost leaf
fn expr_leads_with_whatever(expr: &Expr) -> bool {
    match expr {
        Expr::Whatever | Expr::HyperWhatever => true,
        // A curried whatever placeholder reached as the leftmost leaf. Only
        // reachable pre-ADR-0033 (a build_closure-substituted body); kept as a
        // belt-and-suspenders match since it is harmless.
        Expr::Var(name) if name.starts_with("__wc_") => true,
        // ADR-0033 Phase 1: the parser no longer builds the closure eagerly —
        // `{ * > 2 }` / `{ * > 2 && * < 9 }` parse to `WhateverCurry` wrapping
        // the un-curried body, still with literal `Expr::Whatever` leaves.
        // Recursing into the body walks the same left spine `build_closure`
        // would have produced a `__wc_N`/`Whatever` leaf from, so this gives
        // the identical answer without needing the closure to be built.
        Expr::WhateverCurry(inner, ..) => expr_leads_with_whatever(inner),
        // Topic-param WhateverCode: only produced by a standalone leading `*`.
        // Only reachable pre-ADR-0033; see the `WhateverCurry` arm above.
        Expr::Lambda {
            is_whatever_code: true,
            ..
        } => true,
        // `__wc_`-param WhateverCode: descend to its body's leftmost leaf, which
        // is a `__wc_N` placeholder iff the block actually led with `*`. Only
        // reachable pre-ADR-0033; see the `WhateverCurry` arm above.
        Expr::AnonSubParams {
            is_whatever_code: true,
            body,
            ..
        } => body.first().is_some_and(stmt_leads_with_whatever),
        // A smartmatch does not curry a WhateverCode on its left: in
        // `{ *.all ~~ Int }` the `*.all` is a closure of its own and the
        // statement is a smartmatch (LLVM's `where {*.all ~~ ...}`). Only a
        // bare `*` there makes the whole block a WhateverCode.
        Expr::Binary {
            op: TokenKind::SmartMatch,
            left,
            ..
        } => matches!(left.as_ref(), Expr::Whatever | Expr::HyperWhatever),
        Expr::Binary { left, .. }
        | Expr::HyperOp { left, .. }
        | Expr::MetaOp { left, .. }
        | Expr::InfixFunc { left, .. } => expr_leads_with_whatever(left),
        // `todo/tickets/chained-compare-ast-node.md`: `{ * < 2 < 5 }` leads
        // with `*` in its first operand, same as an ordinary `Binary` left.
        Expr::ChainedCompare { operands, .. } => expr_leads_with_whatever(&operands[0]),
        Expr::MethodCall { target, .. }
        | Expr::HyperMethodCall { target, .. }
        | Expr::DynamicMethodCall { target, .. }
        | Expr::HyperMethodCallDynamic { target, .. }
        | Expr::CallOn { target, .. }
        | Expr::Index { target, .. }
        | Expr::MultiDimIndex { target, .. }
        | Expr::HyperSlice { target, .. } => expr_leads_with_whatever(target),
        Expr::Unary { expr: inner, .. }
        | Expr::PostfixOp { expr: inner, .. }
        | Expr::Itemize(inner)
        | Expr::Eager(inner)
        | Expr::Reduction { expr: inner, .. } => expr_leads_with_whatever(inner),
        Expr::Ternary { cond, .. } => expr_leads_with_whatever(cond),
        _ => false,
    }
}
