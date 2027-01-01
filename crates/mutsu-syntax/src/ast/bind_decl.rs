//! The expansion of a binding declaration, `my $x := …` / `my @a := …` /
//! `my %h := …`.
//!
//! The compiler needs a binding declaration wrapped in bookkeeping statements
//! (`VarMarks::bound`, `MarkReadonly`, the bound-array length record) chosen by the
//! sigil and the right-hand side. The parser keeps the declaration as written
//! (`ParsedStmt::BindDecl`, ADR-10723 Stage 2) and [`expand`] is the one place
//! the wrapping is built: the lowering of that node calls it, for the parser's
//! node and for a hand-built
//! `VarDeclaration::Simple(initializer => Initializer::Bind(…))` alike.
//! [`declared`] reads the compiler's input form for passes that need the
//! declaration inside it.

use super::{Expr, ReadonlyKind, Stmt};

/// What a binding declaration (`:=`) binds, recorded on `Stmt::VarDecl::bind`
/// (ADR-10723 Stage 2: a field of the declaration, not a marker trait).
/// `@` and `%` binds carry none: their wrapping statements say so.
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum BindKind {
    /// `my $x := …`: the compiler binds instead of storing into a Scalar.
    Scalar,
    /// `my &f := …`: a callable declaration, whose execution needs no
    /// scalar-container or aggregate binding bookkeeping.
    Code,
}

/// Whether a binding declaration of `name` (a `$` name carries no sigil) is a
/// scalar bind, the kind recorded as [`BindKind::Scalar`].
pub fn is_scalar_bind_name(name: &str) -> bool {
    !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&')
}

/// The statement the compiler runs for the binding declaration `decl`, a
/// `Stmt::VarDecl` whose `expr` is the bound right-hand side (and whose `bind` is
/// [`BindKind::Scalar`] when [`is_scalar_bind_name`] says so).
// Cost: O(n), n = name length.
pub fn expand(mut decl: Stmt) -> Stmt {
    if let Stmt::VarDecl { name, bind, .. } = &mut decl
        && name.starts_with('&')
    {
        *bind = Some(BindKind::Code);
    }
    // `my $node := @a.AT-POS($i)` is the subscript `@a[$i]` spelled as a
    // method: it binds the element's container, autovivified on its first
    // assignment (BinaryHeap's `!insert`), so it takes the subscript's route.
    if let Stmt::VarDecl { name, expr, .. } = &mut decl
        && is_scalar_bind_name(name)
        && let Some(index) = array_at_pos_as_index(expr)
    {
        *expr = index;
    }
    let Stmt::VarDecl { name, expr, .. } = &decl else {
        return decl;
    };
    let bound_name = name.clone();
    let is_array = bound_name.starts_with('@');
    let is_hash = bound_name.starts_with('%');
    if is_array || is_hash {
        // The bound mark tells the compiler the declaration binds (keeps the
        // bound container's type: a List stays a List).
        let mut stmts = vec![super::var_marks::with_bound_mark(decl)];
        if is_hash {
            // A `SyntheticBlock` yields its LAST statement's value, so re-read
            // the now-bound hash to keep `my %h := %src` usable in expression
            // position (mirrors the array branch's trailing read below).
            stmts.push(Stmt::Expr(Expr::Var(bound_name.clone())));
        }
        if is_array {
            // Return the bound variable so the expression evaluates to the
            // bound value (important for `+my @a := ...` which expects the
            // list count).
            stmts.push(Stmt::Expr(Expr::Var(bound_name)));
        }
        return super::var_marks::bind_group(stmts);
    }
    if matches!(expr, Expr::Literal(_)) {
        // Note: a declaration resets the bare name's readonly state (see
        // `vm_var_assign_set_local.rs`'s `is_vardecl` block), so this marking is
        // erased again by the declaration that follows it and is re-applied by
        // that same store's `bind_marks_immutable` arm — which covers exactly
        // the literal kinds accepted here. It is kept here (rather than moved
        // after the declaration) because a `SyntheticBlock` yields its LAST
        // statement's value, and `my $x := 5` must still evaluate to `5` in
        // expression position.
        return Stmt::ReadonlyBindGroup(vec![
            Stmt::MarkReadonly(bound_name, ReadonlyKind::Immutable),
            decl,
        ]);
    }
    // A multi-dimensional subscript RHS (`my $x := @a[0;0;3]`) binds the leaf
    // element's container exactly like the single-dimension form, so it takes
    // the same bound-declaration route: the compiler then emits `MultiDimIndexBindRef`
    // (via `compile_call_arg`) instead of a plain read, and a later `$x = v`
    // writes through to the real nested slot.
    // A conditional whose every branch is such a container binds the branch
    // it selects (`my $x := $c ?? @a[0] !! @a[1]`).
    if binds_a_container(expr) || is_code_variable(expr) && is_scalar_bind_name(&bound_name) {
        return super::var_marks::bound_decl_group(decl);
    }
    decl
}

/// `@var.AT-POS(EXPR)` -- a plain one-argument call on an `@` variable, never
/// a scalar that may hold a class with its own `AT-POS` -- as the subscript
/// `@var[EXPR]` it spells; `None` for any other expression.
// Cost: O(1) plus a clone of the index expression.
fn array_at_pos_as_index(expr: &Expr) -> Option<Expr> {
    let Expr::MethodCall {
        target,
        name,
        args,
        modifier: None,
        quoted: false,
        ..
    } = expr
    else {
        return None;
    };
    let [index] = args.as_slice() else {
        return None;
    };
    (matches!(**target, Expr::ArrayVar(_)) && name.with_str(|n| n == "AT-POS")).then(|| {
        Expr::Index {
            target: target.clone(),
            index: Box::new(index.clone()),
            is_positional: true,
            spelling: Default::default(),
        }
    })
}

/// Whether binding to `expr` aliases an existing container: a variable, an
/// element, a symbolic name (`$::($n)`), or a conditional (`?? !!`, `//`, `||`,
/// `&&`) with such an arm or one that may read an accessor.
// Cost: O(b), b = branches of the conditional.
pub(crate) fn binds_a_container(expr: &Expr) -> bool {
    // `my $x := (%h<k>)`: the compiler binds through the parentheses itself.
    if matches!(expr, Expr::Grouped(_)) {
        return false;
    }
    let mut pending = vec![expr];
    while let Some(branch) = pending.pop() {
        match branch.peel_parens() {
            Expr::Var(_) | Expr::Index { .. } | Expr::MultiDimIndex { .. } => return true,
            Expr::SymbolicDeref { sigil, .. } if sigil == "$" => return true,
            // `$c ?? $o.attr !! 3`; a lone accessor has its own bind.
            Expr::MethodCall {
                args,
                modifier: None,
                quoted: false,
                ..
            } if args.is_empty() && !std::ptr::eq(branch, expr) => return true,
            // `$k //= 3` yields the variable it assigned to.
            Expr::CompoundAssign { target, .. } => pending.push(target),
            Expr::Ternary {
                then_expr,
                else_expr,
                ..
            } => pending.extend([then_expr.as_ref(), else_expr.as_ref()]),
            Expr::Binary {
                left, op, right, ..
            } if op.is_short_circuit_choice() => {
                pending.extend([left.as_ref(), right.as_ref()]);
            }
            _ => {}
        }
    }
    false
}

/// Whether `expr` is `&name`. A variable of that name is a container; the
/// compiler knows whether the name is a routine's, which is a value.
// Cost: O(1).
pub(crate) fn is_code_variable(expr: &Expr) -> bool {
    matches!(expr, Expr::CodeVar(_))
}

/// Whether `expr` is an assignment, whose value is the container it assigned
/// to: `$x = 3`, `$x += 3`, `@a[0] = 3`, `$o.attr = 3`.
// Cost: O(1).
pub fn assigns_a_container(expr: &Expr) -> bool {
    match expr {
        Expr::AssignExpr { name, is_bind, .. } => !is_bind && !name.starts_with('&'),
        Expr::CompoundAssign { .. } => true,
        Expr::IndexAssign { value, .. } | Expr::MultiDimIndexAssign { value, .. } => {
            !matches!(value.as_ref(), Expr::IndexBindValue(_))
        }
        Expr::LvalueCall { form, .. } => *form == crate::lvalue_call::LvalueCallForm::AssignMethod,
        _ => false,
    }
}

/// The `VarDecl` inside the lowered form of a binding declaration (see
/// [`expand`]); a pass over the compiler's input uses it to find what a bind
/// declares. A plain `VarDecl` is its own declaration.
// Cost: O(s), s = statements of the expansion (at most four).
pub fn declared(stmt: &Stmt) -> Option<&Stmt> {
    match stmt {
        // A bare `$` / `&` bind carries its marker trait; `@` and `%` binds
        // are always wrapped.
        Stmt::VarDecl { name, bind, .. } => {
            let expected = if name.starts_with('&') {
                BindKind::Code
            } else {
                BindKind::Scalar
            };
            (is_scalar_bind_name(name) || name.starts_with('&'))
                .then_some(())
                .filter(|_| *bind == Some(expected))
                .map(|_| stmt)
        }
        Stmt::BindGroup(stmts) | Stmt::ReadonlyBindGroup(stmts) => {
            let mut decls = stmts.iter().filter(|s| matches!(s, Stmt::VarDecl { .. }));
            let decl = decls.next()?;
            decls.next().is_none().then_some(decl)
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decl(name: &str, expr: Expr, bind: Option<BindKind>) -> Stmt {
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: name.to_string(),
            expr,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind,
            where_constraint: None,
        }
    }

    #[test]
    fn every_expansion_reads_back_as_its_declaration() {
        for d in [
            decl(
                "x",
                Expr::Literal(crate::ast::Literal::int(1)),
                Some(BindKind::Scalar),
            ),
            decl("x", Expr::Var("y".to_string()), Some(BindKind::Scalar)),
            decl("x", Expr::BareWord("f".to_string()), Some(BindKind::Scalar)),
            decl("@a", Expr::ArrayVar("b".to_string()), None),
            decl("%h", Expr::HashVar("s".to_string()), None),
            decl(
                "&f",
                Expr::CodeVar("source".to_string()),
                Some(BindKind::Code),
            ),
        ] {
            let expanded = expand(d.clone());
            assert!(declared(&expanded).is_some(), "{expanded:?}");
        }
    }

    #[test]
    fn each_expansion_is_its_typed_variant() {
        let kind = |d: Stmt| match expand(d) {
            Stmt::BindGroup(_) => "bind",
            Stmt::ReadonlyBindGroup(_) => "readonly",
            Stmt::VarDecl { .. } => "decl",
            other => panic!("unexpected expansion {other:?}"),
        };
        // `my $x := 1`: the readonly mark, then the declaration.
        let literal = decl(
            "x",
            Expr::Literal(crate::ast::Literal::int(1)),
            Some(BindKind::Scalar),
        );
        assert_eq!(kind(literal.clone()), "readonly");
        let Stmt::ReadonlyBindGroup(stmts) = expand(literal) else {
            unreachable!()
        };
        assert!(matches!(
            stmts.as_slice(),
            [Stmt::MarkReadonly(..), Stmt::VarDecl { .. }]
        ));
        // `my $x := $y`, `my @a := @b`, `my %h := %s`: a bound declaration.
        assert_eq!(
            kind(decl(
                "x",
                Expr::Var("y".to_string()),
                Some(BindKind::Scalar)
            )),
            "bind"
        );
        assert_eq!(
            kind(decl("@a", Expr::ArrayVar("b".to_string()), None)),
            "bind"
        );
        assert_eq!(
            kind(decl("%h", Expr::HashVar("s".to_string()), None)),
            "bind"
        );
        // `my $x := f`: neither, the declaration alone.
        assert_eq!(
            kind(decl(
                "x",
                Expr::BareWord("f".to_string()),
                Some(BindKind::Scalar)
            )),
            "decl"
        );
    }

    #[test]
    fn an_assignment_is_not_a_binding() {
        // `my $x = $y`: no bind trait.
        let assign = decl("x", Expr::Var("y".to_string()), None);
        assert!(declared(&assign).is_none());
        let code_assign = decl("&f", Expr::CodeVar("source".to_string()), None);
        assert!(declared(&code_assign).is_none());
        // `my @a = …` is never wrapped the way a bind is.
        assert!(declared(&decl("@a", Expr::ArrayVar("b".to_string()), None)).is_none());
    }
}
