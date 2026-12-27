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
        let constraint = Expr::AnonSub {
            body,
            is_rw: false,
            is_raw: false,
            is_block: true,
            doc: Default::default(),
        };
        refuse_double_closure(&constraint)?;
        return Ok((after, constraint));
    }
    // Parse the constraint without consuming a trailing `=` default value: in a
    // signature `$x where <constraint> = <default>`, the `=` introduces the
    // parameter default, not an assignment to the constraint expression.
    let (r, constraint) = crate::parser::expr::tighter_than_assignment(r)?;
    refuse_double_closure(&constraint)?;
    Ok((r, constraint))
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

/// Refuses a `where` block whose value is a WhateverCode or is decided by one
/// (`where {* < 5}`, `where {$_ > 0 and * < 5}`): the closure is written twice.
// Cost: O(n), n = the operators that decide the value of the block.
pub fn refuse_double_closure(constraint: &Expr) -> Result<(), PError> {
    let Expr::AnonSub {
        body,
        is_block: true,
        ..
    } = constraint.peel_parens()
    else {
        return Ok(());
    };
    let mut statements = body
        .iter()
        .filter(|stmt| !matches!(stmt, Stmt::SetLine(..)));
    match (statements.next(), statements.next()) {
        (Some(Stmt::Expr(value)), None) if tests_whatever_code(value) => {
            Err(malformed_double_closure_error())
        }
        _ => Ok(()),
    }
}

/// Whether testing the value of `expr` can test a WhateverCode. The right
/// operand of `andthen` and its like is called, not tested.
// ast-walkers: allow -- follows only the operands that decide a value, not
// what those are made of
// Cost: O(n), n = the operators that decide the value.
fn tests_whatever_code(expr: &Expr) -> bool {
    match expr.peel_parens() {
        Expr::WhateverCurry(..) => true,
        Expr::Unary {
            op: TokenKind::Bang | TokenKind::Question,
            expr: tested,
            ..
        } => tests_whatever_code(tested),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            ..
        } => [cond, then_expr, else_expr]
            .into_iter()
            .any(|part| tests_whatever_code(part)),
        Expr::Binary {
            left,
            op:
                TokenKind::AndAnd
                | TokenKind::AndWord
                | TokenKind::OrOr
                | TokenKind::OrWord
                | TokenKind::SlashSlash
                | TokenKind::XorXor,
            right,
            ..
        } => tests_whatever_code(left) || tests_whatever_code(right),
        Expr::Binary {
            left,
            op: TokenKind::AndThen | TokenKind::NotAndThen | TokenKind::OrElse,
            ..
        } => tests_whatever_code(left),
        // Not every operand has got its marker yet.
        operand => crate::parser::expr::should_wrap_whatevercode(operand),
    }
}
