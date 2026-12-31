//! The one lowering of the compound-assignment family (ADR-10723 Stage 2,
//! #14948). A [`CompoundAssign`] the parser built, or one `rakuast::lower`
//! read off a hand-built `ApplyInfix(MetaInfix::Assign)`, becomes the
//! source-level `Expr::CompoundAssign` marker over the execution expansion
//! [`build_compound_assign_expr`] builds for its target. How the infix was
//! spelled (`[+]=`, a scalar `Z+=`) does not change what runs.

use super::*;
use crate::ast::parsed::{CompoundAssign, CompoundMeta, ParsedExpr};

/// The operator a [`CompoundAssign`] names.
// Cost: O(1).
fn operator(node: &CompoundAssign) -> Result<CompoundAssignOp, PError> {
    compound_assign_op_from_name(&node.op)
        .or_else(|| CompoundAssignOp::from_op_name(&node.op))
        .ok_or_else(|| PError::expected("compound assignment operator"))
}

/// `node` with the source of a thunky operator (`//=`) finished as the priming
/// scope it is: `$a //= *-1` stores the WhateverCode.
// Cost: O(n), n = size of the source.
fn finish_thunked_source(mut node: CompoundAssign) -> CompoundAssign {
    if matches!(node.meta, CompoundMeta::Plain | CompoundMeta::Bracketed(_))
        && operator(&node).is_ok_and(CompoundAssignOp::is_thunky)
    {
        node.source = curried(node.source);
    }
    node
}

/// `expr` as a WhateverCode when a `*` in it primes it.
// Cost: O(n), n = size of `expr`.
fn curried(expr: Expr) -> Expr {
    if crate::parser::should_wrap_whatevercode(&expr) {
        Expr::curry(expr)
    } else {
        expr
    }
}

/// Lower a compound assignment in expression position. A short-circuit
/// operator (`//=`, `||=`, `&&=`) on a scalar does not store when it keeps the
/// current value.
// Cost: O(n), n = size of the target and source.
pub fn lower_compound_expression(node: CompoundAssign) -> Result<Expr, PError> {
    lower_compound_expression_with(node, &crate::parser::is_user_declared_value_term)
}

/// [`lower_compound_expression`] where `is_term` says which barewords name a
/// sigilless term: the parser asks its own scopes, the lowering of a parsed
/// unit the terms the unit declares.
// Cost: O(n), n = size of the target and source.
pub fn lower_compound_expression_with(
    node: CompoundAssign,
    is_term: &dyn Fn(&str) -> bool,
) -> Result<Expr, PError> {
    let node = finish_thunked_source(node);
    match node.meta {
        CompoundMeta::Reverse => return Ok(lower_reverse(node)),
        CompoundMeta::TopicDotty => return Ok(topic_dotty_expression(node.source)),
        CompoundMeta::Dotty => {
            return Ok(lower_dotty(node, false, is_term));
        }
        CompoundMeta::BracketedMeta(..) => return bracketed_meta_expression(node),
        CompoundMeta::Plain if is_routine_infix(&node.op) => {
            let primes = crate::parser::compound_source_primes(&node.op, &node.source);
            let assign = build_custom_compound_assign_expr(node.target, node.op, node.source)?;
            return Ok(if primes { Expr::curry(assign) } else { assign });
        }
        _ => {}
    }
    let op = operator(&node)?;
    let CompoundAssign { target, source, .. } = node;
    if let Some(name) = super::op::plain_variable_name(&target)
        && let Some(short) =
            short_circuit_compound_assign_expr(&name, target.clone(), op, source.clone())
    {
        return Ok(compound_assign_marker(target, op, source, short));
    }
    preserve_compound_assign(target, op, source)
}

/// Lower a compound assignment written as a statement. A variable target is
/// a `Stmt::Assign` of its expansion; any other target, a public attribute
/// (`$.n`), and a short-circuit operator, is the expression form
/// as a statement.
// Cost: O(n), n = size of the target and source.
pub fn lower_compound_statement(node: CompoundAssign) -> Result<Stmt, PError> {
    lower_compound_statement_with(node, &crate::parser::is_user_declared_value_term)
}

/// [`lower_compound_statement`] with the caller's notion of a sigilless term.
// Cost: O(n), n = size of the target and source.
pub fn lower_compound_statement_with(
    node: CompoundAssign,
    is_term: &dyn Fn(&str) -> bool,
) -> Result<Stmt, PError> {
    // `$a += *;` makes a WhateverCode and stores nothing.
    if matches!(node.meta, CompoundMeta::Plain | CompoundMeta::Bracketed(_))
        && crate::parser::compound_source_primes(&node.op, &node.source)
    {
        return Ok(Stmt::Expr(curried(lower_compound_expression_with(
            node, is_term,
        )?)));
    }
    if matches!(node.meta, CompoundMeta::Dotty | CompoundMeta::TopicDotty) {
        return Ok(lower_dotty_statement(node, is_term));
    }
    if let CompoundMeta::BracketedMeta(..) = node.meta {
        // `$.n [mod]= 1` writes through the accessor, as `$.n mod= 1` does.
        let accessor = matches!(&node.target, Expr::Var(name) if name.starts_with('.'));
        if accessor || !is_variable(&node.target) || node.op == "=" {
            return Ok(Stmt::Expr(bracketed_meta_expression(node)?));
        }
        let (name, value) = meta_assignment(node)?;
        return Ok(Stmt::Assign {
            name,
            expr: value,
            op: AssignOp::Assign,
            target_is_sigilless: false,
        });
    }
    if matches!(node.meta, CompoundMeta::Reverse | CompoundMeta::Set) {
        return Ok(Stmt::Expr(lower_compound_expression_with(node, is_term)?));
    }
    if node.meta == CompoundMeta::Plain && is_routine_infix(&node.op) {
        return lower_routine_statement(node);
    }
    let name = match &node.target {
        // `$.n += 1` writes through the accessor: the expression form's
        // `AssignExpr` is what the compiler reads the `$.` twigil from.
        Expr::Var(name) if name.starts_with('.') => {
            return Ok(Stmt::Expr(lower_compound_expression_with(node, is_term)?));
        }
        Expr::Var(name) => name.clone(),
        Expr::ArrayVar(name) => format!("@{name}"),
        Expr::HashVar(name) => format!("%{name}"),
        _ => return Ok(Stmt::Expr(lower_compound_expression_with(node, is_term)?)),
    };
    let op = operator(&node)?;
    if short_circuit_keep(op).is_some() {
        return Ok(Stmt::Expr(lower_compound_expression_with(node, is_term)?));
    }
    Ok(Stmt::Assign {
        name,
        expr: preserve_compound_assign(node.target, op, node.source)?,
        op: AssignOp::Assign,
        target_is_sigilless: false,
    })
}

/// Whether `op` is an infix with no built-in compound operator: a word
/// operator (`mod`) or a user-declared infix (`+%+`, or `×` while a user
/// `infix:<×>` is in scope), which `OP=` calls by name.
// Cost: O(k), k = number of compound operators.
fn is_routine_infix(op: &str) -> bool {
    compound_assign_op_from_name(op).is_none()
}

/// `VAR mod= SOURCE;` assigns `VAR mod SOURCE` to the variable; any other
/// target is the expression form as a statement.
// Cost: O(n), n = size of the target and source.
fn lower_routine_statement(node: CompoundAssign) -> Result<Stmt, PError> {
    let name = match &node.target {
        Expr::Var(name) if !name.starts_with('.') => name.clone(),
        Expr::ArrayVar(name) => format!("@{name}"),
        Expr::HashVar(name) => format!("%{name}"),
        _ => return Ok(Stmt::Expr(lower_compound_expression(node)?)),
    };
    Ok(Stmt::Assign {
        name,
        expr: Expr::InfixFunc {
            left: Box::new(super::op::autoviv_routine_compound_lhs(
                node.target,
                &node.op,
            )),
            name: node.op,
            right: vec![node.source],
            modifier: None,
        },
        op: AssignOp::Assign,
        target_is_sigilless: false,
    })
}

/// `TARGET mod= SOURCE` over an infix [`is_routine_infix`] names: kept in its
/// RakuAST shape for the conversion, after checking that the target takes the
/// operator.
// Cost: O(n), n = size of the target and source.
pub fn written_routine_compound_assignment(
    target: Expr,
    op: String,
    source: Expr,
) -> Result<Expr, PError> {
    build_custom_compound_assign_expr(target.clone(), op.clone(), source.clone())?;
    Ok(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(
        CompoundAssign {
            target,
            op,
            meta: CompoundMeta::Plain,
            source,
        },
    ))))
}

/// Whether `target` is a plain variable (`$x`, `@a`, `%h`).
// Cost: O(1).
fn is_variable(target: &Expr) -> bool {
    matches!(target, Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
}

/// `TARGET [X+]= SOURCE` in expression position. A variable is assigned
/// `VAR X+ SOURCE`; an element (`%h<k> [R//]= v`, `@a[i] [X+]= v`) stores the
/// metaoperator's value through its subscript.
// Cost: O(n), n = size of the target and source.
fn bracketed_meta_expression(node: CompoundAssign) -> Result<Expr, PError> {
    if !is_variable(&node.target) || node.op == "=" {
        let CompoundMeta::BracketedMeta(meta, _) = node.meta else {
            return Err(PError::expected("bracketed metaoperator assignment"));
        };
        return build_meta_assign_expr(
            node.target,
            meta.spelling().to_string(),
            node.op,
            node.source,
        );
    }
    let (name, value) = meta_assignment(node)?;
    Ok(Expr::AssignExpr {
        name,
        expr: Box::new(value),
        is_bind: false,
    })
}

/// `TARGET [OP]= SOURCE` as `parse_bracket_meta_assign_op` read it, over a
/// subscripted (`%h<k> [R//]= v`) or parenthesized target: `meta` is `X`,
/// `Z`, `R` or `reduce`, and `depth` the bracket nesting. A plain bracketed
/// compound operator (`@a[1] [+]= 10`) is the bracketed compound node.
// Cost: O(n), n = size of the target and source.
pub fn written_bracketed_meta_assignment(
    target: Expr,
    meta: &str,
    depth: usize,
    op: String,
    source: Expr,
) -> Result<Expr, PError> {
    let depth = u8::try_from(depth)
        .map_err(|_| PError::expected("a bracketed infix nested at most 255 levels"))?;
    if meta == "reduce"
        && let Some(compound) = compound_assign_op_from_name(&op)
    {
        return written_compound_assignment(
            target,
            compound,
            CompoundMeta::Bracketed(depth),
            source,
        );
    }
    let kind = crate::ast::parsed::BracketedMeta::from_spelling(meta)
        .ok_or_else(|| PError::expected("bracketed metaoperator"))?;
    written_meta_assignment(target, kind, depth, op, source)
}

/// `VAR [X+]= SOURCE` assigns `VAR X+ SOURCE` to the variable: its name and
/// that value.
// Cost: O(n), n = size of the source.
fn meta_assignment(node: CompoundAssign) -> Result<(String, Expr), PError> {
    let CompoundMeta::BracketedMeta(meta, _) = node.meta else {
        return Err(PError::expected("bracketed metaoperator assignment"));
    };
    let name = match &node.target {
        Expr::Var(name) => name.clone(),
        Expr::ArrayVar(name) => format!("@{name}"),
        Expr::HashVar(name) => format!("%{name}"),
        _ => {
            return Err(PError::expected(
                "variable before bracketed metaoperator assignment",
            ));
        }
    };
    let left = super::op::autoviv_reversed_lhs(node.target, meta.spelling(), &node.op);
    Ok((
        name,
        Expr::MetaOp {
            meta: meta.spelling().to_string(),
            op: node.op,
            left: Box::new(left),
            right: Box::new(node.source),
        },
    ))
}

/// `VAR [X+]= SOURCE`, kept in its RakuAST shape for the conversion.
// Cost: O(n), n = size of the target and source.
pub fn written_meta_assignment(
    target: Expr,
    meta: crate::ast::parsed::BracketedMeta,
    depth: u8,
    op: String,
    source: Expr,
) -> Result<Expr, PError> {
    let node = CompoundAssign {
        target,
        op,
        meta: CompoundMeta::BracketedMeta(meta, depth),
        source,
    };
    // A `.AST` parse accepts the same targets the lowering does.
    if !is_variable(&node.target) {
        build_meta_assign_expr(
            node.target.clone(),
            meta.spelling().to_string(),
            node.op.clone(),
            node.source.clone(),
        )?;
    }
    Ok(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(node))))
}

/// [`written_meta_assignment`] written as a statement.
// Cost: O(n), n = size of the target and source.
pub fn written_meta_assignment_stmt(
    target: Expr,
    meta: crate::ast::parsed::BracketedMeta,
    depth: u8,
    op: String,
    source: Expr,
) -> Result<Stmt, PError> {
    let node = CompoundAssign {
        target,
        op,
        meta: CompoundMeta::BracketedMeta(meta, depth),
        source,
    };
    Ok(Stmt::Expr(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(
        node,
    )))))
}

/// `TARGET R OP= SOURCE` assigns `SOURCE OP= TARGET`: the marker over the
/// assignment to the right operand.
// Cost: O(n), n = size of the target and source.
fn lower_reverse(node: CompoundAssign) -> Expr {
    let CompoundAssign {
        target, op, source, ..
    } = node;
    let expanded =
        crate::parser::build_compound_assign_target_expr(source.clone(), &op, target.clone());
    reverse_assign_marker(target, &op, source, expanded)
}

/// `TARGET .= meth(args)`: the marker over the `.=` expansion, which writes
/// the method's result back through the target. As a statement, `$_ .= meth`
/// is the topic form, which can write through a read-only whole-container
/// topic (`given @a { .= uc }`). `is_term` says which barewords name a
/// sigilless term: the parser asks its scopes, `rakuast::lower` the
/// declarations its unit carries.
// Cost: O(n), n = size of the target and the call.
pub fn lower_dotty(
    node: CompoundAssign,
    as_statement: bool,
    is_term: &dyn Fn(&str) -> bool,
) -> Expr {
    let CompoundAssign {
        target,
        source: call,
        ..
    } = node;
    if as_statement && matches!(&target, Expr::Var(topic) if topic == "_") {
        return crate::rakuast::dotty_assign::topic_dot_assign(call);
    }
    // A bareword that names no sigilless term is a type object: the
    // assignment to it dies ("Cannot modify an immutable 'C' type object").
    if let Expr::BareWord(name) = &target
        && !is_term(name)
    {
        return Expr::AssignExpr {
            name: crate::term_names::bareword_target_key(name),
            expr: Box::new(call),
            is_bind: false,
        };
    }
    crate::rakuast::dotty_assign::wrap_dot_assign_with_terms(
        target,
        |invocant| crate::rakuast::dotty_assign::retarget_dotty_call(&call, invocant),
        is_term,
    )
}

/// `TARGET .= meth(args);` written as a statement. A bareword that names no
/// sigilless term is a type object (`C .= new`): the statement assigns to it,
/// which dies as on rakudo ("Cannot modify an immutable 'C' type object").
// Cost: O(n), n = size of the target and the call.
pub fn lower_dotty_statement(node: CompoundAssign, is_term: &dyn Fn(&str) -> bool) -> Stmt {
    if let Expr::BareWord(name) = &node.target
        && !is_term(name)
    {
        return Stmt::Assign {
            name: name.clone(),
            expr: node.source,
            op: AssignOp::Assign,
            // The bareword itself is the target, as in `C = C.new`.
            target_is_sigilless: true,
        };
    }
    Stmt::Expr(lower_dotty(node, true, is_term))
}

/// `TARGET .= meth(args)`, kept in its RakuAST shape for the conversion. `call` is the method call over the target.
// Cost: O(n), n = size of the target and the call.
pub fn written_dotty_assignment(target: Expr, call: Expr) -> Expr {
    let node = CompoundAssign {
        target,
        op: ".".to_string(),
        meta: CompoundMeta::Dotty,
        source: call,
    };
    Expr::Ast(Box::new(ParsedExpr::CompoundAssign(node)))
}

/// `.= meth(args)` written with no target: the topic's `.=`, kept as the
/// `Term::TopicCall` RakuAST shows, the same way `$_ .= meth(args)` is. `call` is the method call over `$_`.
// Cost: O(n), n = size of the call.
pub fn written_topic_dotty_assignment(call: Expr) -> Expr {
    let node = CompoundAssign {
        target: Expr::Var("_".to_string()),
        op: ".".to_string(),
        meta: CompoundMeta::TopicDotty,
        source: call,
    };
    Expr::Ast(Box::new(ParsedExpr::CompoundAssign(node)))
}

/// The bare `.= meth` in expression position (the right side of an
/// `andthen`/`orelse` chain): the plain `$_ = $_.meth` assignment, which the
/// chain retargets to its root variable. The statement form writes through a
/// whole-container topic instead (`given @a { .=uc }`).
// Cost: O(1).
fn topic_dotty_expression(mut call: Expr) -> Expr {
    // The sugar flag (unread by the compiler) is what tells this assignment
    // from a written `$_ = $_.meth` to the ternary's precedence check
    // (`compound_expr::is_dotty_assign`). A written `$_ = .meth` is
    // indistinguishable from it there.
    if let Expr::MethodCall { sugar, .. } = &mut call {
        *sugar = true;
    }
    Expr::AssignExpr {
        name: "_".to_string(),
        expr: Box::new(call),
        is_bind: false,
    }
}

/// `TARGET (|)= SOURCE`, kept in its RakuAST shape for the conversion. `spelling` is the set operator as written.
// Cost: O(n), n = size of the target and source.
pub fn written_set_assignment(target: Expr, spelling: &str, source: Expr) -> Expr {
    Expr::Ast(Box::new(ParsedExpr::CompoundAssign(CompoundAssign {
        target,
        op: spelling.to_string(),
        meta: CompoundMeta::Set,
        source,
    })))
}

/// `TARGET R OP= SOURCE`, kept in its RakuAST shape for the conversion. `op` is the reversed infix (`-`, or `=`).
/// The operators associate to the left, so `A R+= B R+= C` with a `source` of
/// `B R+= C` is `(A R+= B) R+= C`.
// ast-walkers: allow -- regroups the operands of one chain, not a question about a subtree
// Cost: O(n), n = size of the target and source.
pub fn written_reverse_assignment(target: Expr, op: &str, source: Expr) -> Result<Expr, PError> {
    if op == "," {
        return Err(PError::fatal(
            "X::Syntax::CannotMeta: Cannot reverse the args of = because list assignment \
             operators are too fiddly"
                .to_string(),
        ));
    }
    let source = match source {
        Expr::Ast(node) => match *node {
            ParsedExpr::CompoundAssign(chained) if chained.meta == CompoundMeta::Reverse => {
                let first = written_reverse_assignment(target, op, chained.target)?;
                return Ok(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(
                    CompoundAssign {
                        target: first,
                        ..chained
                    },
                ))));
            }
            other => Expr::Ast(Box::new(other)),
        },
        other => other,
    };
    let node = CompoundAssign {
        target,
        op: op.to_string(),
        meta: CompoundMeta::Reverse,
        source,
    };
    Ok(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(node))))
}

/// `TARGET OP= SOURCE` in expression position: kept in its RakuAST shape
/// for the conversion, after checking that the target takes the operator.
// Cost: O(n), n = size of the target and source.
pub fn written_compound_assignment(
    target: Expr,
    op: CompoundAssignOp,
    meta: CompoundMeta,
    source: Expr,
) -> Result<Expr, PError> {
    let node = compound_node(target, op, meta, source);
    build_compound_assign_expr(node.target.clone(), op, node.source.clone())?;
    Ok(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(node))))
}

/// `TARGET OP= SOURCE;` written as a statement, the same way.
// Cost: O(n), n = size of the target and source.
pub fn written_compound_assignment_stmt(
    target: Expr,
    op: CompoundAssignOp,
    meta: CompoundMeta,
    source: Expr,
) -> Result<Stmt, PError> {
    let node = compound_node(target, op, meta, source);
    build_compound_assign_expr(node.target.clone(), op, node.source.clone())?;
    Ok(Stmt::Expr(Expr::Ast(Box::new(ParsedExpr::CompoundAssign(
        node,
    )))))
}

// Cost: O(1).
fn compound_node(
    target: Expr,
    op: CompoundAssignOp,
    meta: CompoundMeta,
    source: Expr,
) -> CompoundAssign {
    CompoundAssign {
        target,
        op: op.symbol().trim_end_matches('=').to_string(),
        meta,
        source,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_operator_names_itself() {
        use CompoundAssignOp::*;
        for op in [
            Comma,
            DefinedOr,
            LogicalOr,
            LogicalAnd,
            Add,
            Sub,
            Concat,
            Mul,
            Div,
            Mod,
            Power,
            Repeat,
            ListRepeat,
            BitOr,
            BitAnd,
            BitXor,
            BitShiftLeft,
            BitShiftRight,
            Min,
            Max,
            KeywordOr,
            KeywordAnd,
            KeywordXor,
            Orelse,
            Andthen,
            Notandthen,
            IntDiv,
            Lcm,
            Gcd,
            StrBitAnd,
            StrBitOr,
            StrBitXor,
            StrShiftLeft,
            StrShiftRight,
            BoolBitAnd,
            BoolBitOr,
            BoolBitXor,
            XorXor,
            JuncAny,
            JuncAll,
            JuncOne,
        ] {
            let node = compound_node(
                Expr::Var("x".into()),
                op,
                CompoundMeta::Plain,
                Expr::Var("y".into()),
            );
            assert_eq!(operator(&node).ok(), Some(op), "{}", op.symbol());
        }
    }
}
