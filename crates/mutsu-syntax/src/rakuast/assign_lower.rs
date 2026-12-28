//! The one lowering of the assignment family (ADR-10723 Stage 2, #14948): an
//! [`Assign`] the parser built, or one read off a hand-built
//! `ApplyInfix(Assignment)`, becomes the expression the compiler runs.
//!
//! Each target kind has its own executable form: a variable an `AssignExpr`,
//! a subscript an `IndexAssign`, a call or a parenthesised list a writeback
//! through its container, a method call the rw-accessor writeback. This is
//! the dispatch the parser used to do at the `=` it read.

use crate::ast::parsed::{Assign, ParsedExpr};
use crate::ast::{AssignOp, Expr, Stmt};

/// Whether an assignment in expression position assigns to `target`, as
/// written. `$(EXPR) = v` is not one here: its item assignment is the
/// statement parser's (`EXPR.item = v` binds tighter than the comma).
// Cost: O(d), d = levels of parentheses around the target.
pub fn is_expression_target(target: &Expr) -> bool {
    let mut target = target;
    loop {
        match target {
            Expr::Grouped(inner) => target = inner,
            Expr::Spelled(spelled) => target = &spelled.expr,
            _ => break,
        }
    }
    match target {
        Expr::MethodCall { name, args, .. } => !(*name == crate::sym!("item") && args.is_empty()),
        Expr::Var(_)
        | Expr::CodeVar(_)
        | Expr::ArrayVar(_)
        | Expr::HashVar(_)
        | Expr::Index { .. }
        | Expr::Call { .. }
        | Expr::UserRoutineCall { .. }
        | Expr::LvalueCall { .. }
        | Expr::MultiDimIndex { .. }
        | Expr::SymbolicDeref { .. }
        | Expr::IndirectTypeLookup(_)
        | Expr::BareWord(_)
        | Expr::CallOn { .. }
        | Expr::DynamicMethodCall { .. }
        | Expr::ArrayLiteral(_) => true,
        // `(temp $x) = 5`: assigns to what the `temp`/`let` saved
        // (`assign_target::temporized_lvalue`).
        Expr::DoStmt(stmt) => super::assign_target::temporized_lvalue_of(stmt).is_some(),
        // `($c := @b) = 1, 2`: assigns to what was just bound.
        Expr::AssignExpr { is_bind: true, .. } => {
            super::assign_target::bound_variable(target).is_some()
        }
        // `@a[0]:v = 1`: the adverbs make the read a value, which refuses.
        Expr::Ast(node) => matches!(node.as_ref(), ParsedExpr::SubscriptAdverbs(_)),
        _ => false,
    }
}

/// Whether `target` is an lvalue expression the statement parser assigns
/// through at run time (`-$x = 5`, `c ?? $a !! $b = 1`, `$<c> = $0`,
/// `($a || $b) = 1`, `(my $v) = 1, 2`, `($x = 5) = 6`, `("a" R~ "b") = 1`): the conditional,
/// operator, declaration or assignment is evaluated and its result container
/// is written.
// Cost: O(d), d = levels of parentheses around the target.
pub fn is_callable_lvalue_target(target: &Expr) -> bool {
    let mut target = target.peel_parens();
    while let Expr::Spelled(spelled) = target {
        target = spelled.expr.peel_parens();
    }
    match target {
        Expr::Unary { .. }
        | Expr::Ternary { .. }
        | Expr::CaptureVar(_)
        | Expr::Binary { .. }
        // `("a" R~ "b") = 1` (dies with `X::Assignment::RO`), `(key => $v) = 1`.
        | Expr::MetaOp { .. }
        // `@a[] = 1`: the zen slice is the container itself (#22962).
        | Expr::ZenSlice(_)
        // `[$a, $b] = LIST`: the composed array is.
        | Expr::BracketArray(..)
        // `@a[0;1]:!exists = 1` is an immutable `Bool`.
        | Expr::Exists { .. }
        | Expr::PositionalPair(_)
        // `([,] @a) = 1, 2`, `(@a>>.Int) = 1, 2`, `($x++) = 1`, `"$x" = 1`:
        // an operator's result, a composed value or a code object.
        | Expr::Reduction { .. }
        | Expr::HyperOp { .. }
        | Expr::HyperFuncOp { .. }
        | Expr::HyperMethodCall { .. }
        | Expr::HyperMethodCallDynamic { .. }
        | Expr::PostfixOp { .. }
        | Expr::StringInterpolation(_)
        | Expr::Hash(..)
        | Expr::CaptureLiteral(..)
        | Expr::RegexLiteral { .. }
        | Expr::WhateverCurry(..)
        | Expr::Lambda { .. }
        | Expr::AnonSub { .. }
        | Expr::AnonSubParams { .. }
        // `(do { $x }) = 1`: the block's last statement answers a container.
        | Expr::DoBlock { .. }
        | Expr::Try { .. }
        // `gather { … } = 1`, `eager { … } = 1`, `once { … } = 1`: what the
        // block answers.
        | Expr::Gather(..)
        | Expr::Eager(_)
        | Expr::Once { .. }
        | Expr::PhaserExpr { .. } => true,
        Expr::DoStmt(stmt) => match stmt.as_ref() {
            Stmt::VarDecl { .. } | Stmt::ReadonlyBindGroup(_) => true,
            Stmt::If { .. } | Stmt::Given { .. } | Stmt::Expr(_) | Stmt::Assign { .. } => true,
            // `react { … } = 1`, `BEGIN { … } = 1`: what the block answers.
            Stmt::React { .. } | Stmt::Phaser { .. } => true,
            // `(my $x += 1) = 2`, as parsed or expanded.
            Stmt::Ast(node) => {
                matches!(
                    node.as_ref(),
                    crate::ast::parsed::ParsedStmt::DeclCompound { .. }
                        | crate::ast::parsed::ParsedStmt::Conditional(_)
                        | crate::ast::parsed::ParsedStmt::Given { .. }
                        | crate::ast::parsed::ParsedStmt::Modified(_)
                )
            }
            stmt => crate::ast::decl_compound_assign::declared(stmt).is_some(),
        },
        // `($x = 5) = 6`, `(@a[0] = 5) = 7`, `($x //= 5) = 6`: an assignment
        // yields its target's container.
        Expr::Ast(node) => match node.as_ref() {
            ParsedExpr::Assign(_) | ParsedExpr::CompoundAssign(_) => true,
            // `@a[0;1]:!exists = 1` is an immutable `Bool`.
            ParsedExpr::SubscriptAdverbs(adverbs) => adverbs.has_exists(),
            _ => false,
        },
        // `($c := $d) = 2` writes to what was just bound.
        Expr::AssignExpr { .. } | Expr::CompoundAssign { .. } => true,
        Expr::IndexAssign { .. } | Expr::MultiDimIndexAssign { .. } => true,
        _ => false,
    }
}

/// Whether `target` is a block behind a prefix (`do { }`, `try { }`,
/// `BEGIN { }`), whose answer is assigned to.
// Cost: O(1).
pub fn is_block_answer(target: &Expr) -> bool {
    match target.peel_spelled() {
        Expr::DoBlock { origin, .. } => *origin == crate::ast::DoBlockOrigin::SourceBlock,
        Expr::Try { .. }
        | Expr::Gather(..)
        | Expr::Eager(_)
        | Expr::Once { .. }
        | Expr::PhaserExpr { .. } => true,
        Expr::DoStmt(stmt) => matches!(
            stmt.as_ref(),
            Stmt::If { .. } | Stmt::Given { .. } | Stmt::React { .. } | Stmt::Phaser { .. }
        ),
        _ => false,
    }
}

/// Whether `target` is a block, a routine or a declared type as written, or what
/// `start { }` and `supply { }` make: a value that no call answers.
// Cost: O(1).
pub fn is_written_value(target: &Expr) -> bool {
    match target.peel_spelled() {
        Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. } => true,
        Expr::DoStmt(stmt) => matches!(
            stmt.as_ref(),
            Stmt::SubDecl { .. } | Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. }
        ),
        Expr::Ast(node) => matches!(node.as_ref(), ParsedExpr::Supply(_)),
        Expr::Call { name, args, .. } => {
            *name == crate::sym!("start")
                && matches!(args.as_slice(), [Expr::AnonSub { is_block: true, .. }])
        }
        Expr::MethodCall { name, args, .. } => {
            *name == crate::sym!("on-demand")
                && matches!(args.as_slice(), [Expr::Lambda { param, .. }]
                    if param.starts_with("__mutsu_supply_emitter"))
        }
        _ => false,
    }
}

/// Whether `target` is a binding (`my $c := @b`, `$c := @b`).
// Cost: O(n), n = length of the bound name.
fn answers_bound_container(target: &Expr) -> bool {
    match target {
        Expr::DoStmt(stmt) => super::assign_target::temporized_lvalue_of(stmt).is_some(),
        _ => super::assign_target::bound_variable(target).is_some(),
    }
}

/// Whether `target` is an item contextualizer (`$(EXPR)`, `EXPR.item`), whose
/// assignment writes through to `EXPR` as an item assignment. The statement
/// parser owns it: `$(EXPR) = a, b` leaves the comma to the statement.
// Cost: O(d), d = levels of parentheses around the target.
pub fn is_item_target(target: &Expr) -> bool {
    match target.peel_parens() {
        Expr::Contextualizer { kind, .. } => *kind == crate::ast::ContextKind::Item,
        Expr::MethodCall { name, args, .. } => *name == crate::sym!("item") && args.is_empty(),
        _ => false,
    }
}

/// Lower an assignment in expression position.
// Cost: O(n), n = size of the target and source.
pub fn lower_expression(node: Assign) -> Expr {
    let Assign {
        mut target, source, ..
    } = node;
    // How the target was spelled (`@a[0;1]:foo`'s adverbs) takes no part in
    // the write.
    while let Expr::Spelled(spelled) = target {
        target = spelled.expr;
    }
    let grouped = matches!(target, Expr::Grouped(_));
    match listed_elements(super::assign_target::unwrap_grouped_lvalue(target)) {
        // `120 = 3`: an immutable literal, which dies once the source has run.
        Expr::Literal(value) => super::literal_assign_ro_expr(Expr::Literal(value), source),
        Expr::LiteralSrc(value, _) => super::literal_assign_ro_expr(Expr::Literal(value), source),
        // `&f = …, …` (a statement whose comma list follows the assignment).
        Expr::CodeVar(name) => Expr::AssignExpr {
            name: format!("&{name}"),
            expr: Box::new(source),
            is_bind: false,
        },
        // A bareword target is a term, spelled by its term key (ADR-12441).
        Expr::BareWord(name) => Expr::AssignExpr {
            name: crate::term_names::bareword_target_key(&name),
            expr: Box::new(source),
            is_bind: false,
        },
        Expr::ArrayLiteral(items) => super::assign_target::assign_to_list(items, source),
        // `sub { } = 3`, `start { } = 3`: a value, which is not called.
        value if is_written_value(&value) => super::literal_assign_ro_expr(value, source),
        // `-$x = 5`, `c ?? $a !! $b = 1`, `$<c> = $0`, `($a || $b) = 1`,
        // `(my $v) = 1, 2`: write through the expression's result. But
        // `(my $c := @b) = 1, 2`: a binding answers the container it bound,
        // which `assign_to_target_expr` writes.
        target if !answers_bound_container(&target) && is_callable_lvalue_target(&target) => {
            super::assign_writeback::callable_lvalue_assign_expr(target, Vec::new(), source)
        }
        // Every other target is the one general dispatch: a variable, a
        // subscript, a call, a method call (the rw-accessor writeback, and
        // `$(EXPR) = v` through its `.item` call), a symbolic or type
        // lookup. An immutable one (`pi = 4`, a literal) dies with
        // `X::Assignment::RO` when the assignment runs.
        other => {
            let mut store = super::assign_target::assign_to_target_expr(other, source);
            if grouped && let Expr::IndexAssign { spelling, .. } = &mut store {
                *spelling = crate::ast::IndexSpelling::Grouped;
            }
            store
        }
    }
}

/// `|@a`, `slip(@a)`, `@a.Slip` and `[,] @a` as the list of the elements they answer,
/// which `(|@a) = 1, 2` assigns to one by one as `(|@a, $x) = 1, 2` does. Any
/// other target is answered as it is.
// Cost: O(1).
fn listed_elements(target: Expr) -> Expr {
    match target {
        Expr::Reduction { op, expr } if op == "," => match *expr {
            Expr::ArrayLiteral(items) => Expr::ArrayLiteral(items),
            list => Expr::ArrayLiteral(vec![Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr: Box::new(list),
                word: false,
            }]),
        },
        Expr::Unary {
            op: crate::token_kind::TokenKind::Pipe,
            ..
        } => Expr::ArrayLiteral(vec![target]),
        Expr::Call { name, ref args, .. } if name == crate::sym!("slip") && args.len() == 1 => {
            Expr::ArrayLiteral(vec![target])
        }
        Expr::MethodCall {
            target: list,
            name,
            args,
            modifier: None,
            ..
        } if name == crate::sym!("Slip")
            && args.is_empty()
            && matches!(*list, Expr::ArrayVar(_)) =>
        {
            Expr::ArrayLiteral(vec![Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr: list,
                word: false,
            }])
        }
        target => target,
    }
}

/// Lower an assignment written as a statement. A variable target is a
/// `Stmt::Assign`; any other target is the expression form as a statement.
// Cost: O(n), n = size of the target and source.
pub fn lower_statement(node: Assign) -> Stmt {
    match variable_name(&node.target) {
        // `$.x = v` writes through the attribute's rw accessor, which
        // `Stmt::Assign` has no path for: it is the assignment expression.
        Some(name) if name.starts_with('.') => Stmt::Expr(Expr::AssignExpr {
            name,
            expr: Box::new(node.source),
            is_bind: false,
        }),
        Some(name) => Stmt::Assign {
            name,
            expr: node.source,
            op: AssignOp::Assign,
            target_is_sigilless: false,
        },
        None => Stmt::Expr(lower_expression(node)),
    }
}

/// The storage name of a variable target, as `Stmt::Assign` spells it:
/// `$x` is `x`, `@a` is `@a`, `%h` is `%h`, `&f` is `&f`.
// Cost: O(1).
pub(super) fn variable_name(target: &Expr) -> Option<String> {
    match target {
        Expr::Var(name) => Some(name.clone()),
        Expr::ArrayVar(name) => Some(format!("@{name}")),
        Expr::HashVar(name) => Some(format!("%{name}")),
        Expr::CodeVar(name) => Some(format!("&{name}")),
        _ => None,
    }
}
