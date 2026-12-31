//! The one lowering of an assignment target to the expression the compiler runs
//! (ADR-15334 slice 1): the general target dispatch [`assign_to_target_expr`]
//! that [`super::assign_lower`] falls back to, over the writebacks of
//! [`super::assign_writeback`].

use super::assign_writeback::{
    dynamic_method_lvalue_assign_expr, method_lvalue_assign_expr, named_sub_lvalue_assign_expr,
};
use super::assignment_ro_expr;
use crate::ast::{Expr, Stmt};
use crate::parser::method_lvalue_target_name;

// ast-walkers: allow -- a spine: unwraps the grouping of an lvalue
pub fn unwrap_grouped_lvalue(target: Expr) -> Expr {
    match target {
        Expr::Grouped(inner) => unwrap_grouped_lvalue(*inner),
        // Source-origin wrappers do not change whether a term is bindable.
        // The target form is rebuilt from the bind node for RakuAST.
        Expr::Spelled(spelled) => unwrap_grouped_lvalue(spelled.expr),
        // A source-preserving literal is an immutable lvalue exactly like the
        // plain literal it wraps; the sink-warn source text is irrelevant here.
        Expr::LiteralSrc(v, _) => Expr::Literal(v),
        // `$(EXPR) = v` decides on the `.item` call the contextualizer is.
        contextualizer @ Expr::Contextualizer { .. } => contextualizer.contextualizer_call(),
        other => other,
    }
}

// ast-walkers: allow -- a lowering: builds the assignment to a target
pub fn assign_to_target_expr(target: Expr, value: Expr) -> Expr {
    let target = match temporized_lvalue(unwrap_grouped_lvalue(target)) {
        Ok((mut body, lvalue)) => {
            body.push(Stmt::Expr(assign_to_target_expr(lvalue, value)));
            return Expr::desugar_block(body);
        }
        Err(target) => target,
    };
    match target {
        Expr::Var(name) => Expr::AssignExpr {
            name,
            expr: Box::new(value),
            is_bind: false,
        },
        Expr::ArrayVar(name) => Expr::AssignExpr {
            name: format!("@{}", name),
            expr: Box::new(value),
            is_bind: false,
        },
        Expr::HashVar(name) => Expr::AssignExpr {
            name: format!("%{}", name),
            expr: Box::new(value),
            is_bind: false,
        },
        // `f(&c = sub { ... })`, `[&Pkg::name = ...]`: a code variable assigned
        // in expression position, as the statement form assigns it.
        Expr::CodeVar(name) => Expr::AssignExpr {
            name: format!("&{}", name),
            expr: Box::new(value),
            is_bind: false,
        },
        Expr::Index {
            target,
            index,
            is_positional,
            spelling,
            ..
        } => Expr::IndexAssign {
            target,
            index,
            value: Box::new(value),
            is_positional,
            spelling,
        },
        Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        } => Expr::MultiDimIndexAssign {
            target,
            dimensions,
            value: Box::new(value),
            is_positional,
        },
        // `$o.?a = v` assigns to what the call returned: Nil where there is no
        // such method.
        call @ Expr::MethodCall {
            modifier: Some('?'),
            ..
        } => {
            let (mut body, result) = crate::ast::call_result::bind_call(call);
            if let Expr::Var(name) = result {
                body.push(crate::ast::Stmt::Expr(Expr::AssignExpr {
                    name,
                    expr: Box::new(value),
                    is_bind: false,
                }));
            }
            Expr::desugar_block(body)
        }
        // A method-call lvalue (`$o.a = v` — an rw accessor, or `$o.AT-POS(i) = v`).
        // Mirrors the statement-level `lvalue_assign_to_expr` so a chained assignment
        // whose middle term is a method call (`my $c = $o.a = 42`, `say($o.a = 42)`)
        // lowers to the `__mutsu_assign_method_lvalue` writeback instead of being
        // left unconsumed (which surfaced as a `Confused` parse error).
        Expr::MethodCall {
            target,
            name,
            args,
            modifier,
            ..
        } => {
            // Match the expression-context lowering in `paren.rs` (NOT the
            // statement-level `lvalue_assign_to_expr`, which drops a
            // `BareWord` target to `None`): a sigilless raw binding (`\h`)
            // reaches here as a `BareWord`, and the writeback needs its name
            // so `h.AT-KEY(k) = v` mutates the bound container in place.
            // The write-back name is a property of what the parentheses
            // hold: `(my $x = $s).substr-rw(...) = $c` writes back through
            // `$x`.
            let target_var_name = method_lvalue_target_name(&target);
            let method_name = if let Some(m @ ('!' | '^')) = modifier {
                format!("{m}{}", name.resolve())
            } else {
                name.resolve()
            };
            method_lvalue_assign_expr(*target, target_var_name, method_name, args, value)
        }
        // An indirect method-call lvalue (`$o."$name"() = v`) in expression
        // position, e.g. the middle term of a chained assignment. Mirror the
        // `MethodCall` arm but with a runtime-computed name (see
        // `dynamic_method_lvalue_assign_expr`).
        Expr::DynamicMethodCall {
            target,
            name_expr,
            args,
            modifier,
            ..
        } => {
            let target_var_name = method_lvalue_target_name(&target);
            dynamic_method_lvalue_assign_expr(
                *target,
                target_var_name,
                *name_expr,
                modifier,
                args,
                value,
            )
        }
        Expr::Call { name, args, .. } => named_sub_lvalue_assign_expr(name.resolve(), args, value),
        // A user's routine named like a built-in one (`sub item`).
        Expr::UserRoutineCall { name, args, .. } => {
            crate::lvalue_call::assign_named_sub(name.resolve(), args, value)
        }
        Expr::LvalueCall { form, args } => {
            named_sub_lvalue_assign_expr(form.name().to_string(), args, value)
        }
        Expr::CallOn { target, args } => crate::lvalue_call::assign_call_on(*target, args, value),
        // A compound assignment is transparent to the execution AST marker.
        // When its result is itself used as an lvalue (for example the RHS of
        // a reverse meta compound assignment), apply the writeback to the
        // established expansion so short-circuiting still preserves the
        // original assignment semantics.
        Expr::CompoundAssign { expanded, .. } => assign_to_target_expr(*expanded, value),
        // `(cond ?? $a !! $b) = rhs`: the ternary selects an lvalue branch; the
        // assignment writes through to whichever branch is taken. Desugar to
        // `cond ?? ($a = rhs) !! ($b = rhs)`. A non-lvalue branch recurses to the
        // RO-error `other` arm, which raises only when that branch is selected.
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => Expr::Ternary {
            cond,
            then_expr: Box::new(assign_to_target_expr(*then_expr, value.clone())),
            else_expr: Box::new(assign_to_target_expr(*else_expr, value)),
        },
        Expr::SymbolicDeref { sigil, expr } => Expr::SymbolicDerefAssign {
            sigil,
            expr,
            value: Box::new(value),
        },
        Expr::IndirectTypeLookup(inner) => Expr::IndirectTypeLookupAssign {
            expr: inner,
            value: Box::new(value),
        },
        Expr::ArrayLiteral(items) => assign_to_list(items, value),
        Expr::DoStmt(stmt) => {
            if let Stmt::VarDecl {
                name,
                type_constraint,
                is_state,
                is_our,
                is_dynamic,
                is_export,
                export_tags,
                custom_traits,
                marks,
                where_constraint,
                ..
            } = *stmt
            {
                Expr::DoStmt(Box::new(Stmt::VarDecl {
                    marks,
                    anonymous: false,
                    name,
                    expr: value,
                    type_constraint,
                    is_state,
                    is_our,
                    is_dynamic,
                    is_export,
                    export_tags,
                    custom_traits,
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint,
                }))
            } else {
                assignment_ro_expr(Expr::DoStmt(stmt), value)
            }
        }
        other => assignment_ro_expr(other, value),
    }
}

/// An assignment to a parenthesized list (`($a, $b) = foo()`): a lone
/// `*`-slurpy target takes its element by position, any other list assigns
/// through the list container.
// Cost: O(n), n = size of the target and source.
pub fn assign_to_list(items: Vec<Expr>, source: Expr) -> Expr {
    match crate::parser::single_target_list_lvalue_expr(items.clone(), source.clone()) {
        Some(expr) => expr,
        None => super::assign_writeback::callable_lvalue_assign_expr(
            Expr::ArrayLiteral(items),
            Vec::new(),
            source,
        ),
    }
}

/// The variables of a list declared with nothing assigned (`my ($a, @b)`), as
/// parsed or expanded, which `(my ($a, @b)) = LIST` assigns to.
// Cost: O(v), v = variables of the list.
fn declared_list(stmt: &Stmt) -> Option<Expr> {
    let variable = |name: &str| match name.strip_prefix('&') {
        Some(code) => Expr::CodeVar(code.to_string()),
        None => crate::ast::temporize::variable_expr(name),
    };
    let items: Option<Vec<Expr>> = match stmt {
        // `my ($x, ($y, $z))`: the declarations, and then the nested list. An
        // assignment still fills the variables in order.
        Stmt::DestructureGroup(members) => Some(
            members
                .iter()
                .filter_map(|member| match member {
                    Stmt::VarDecl { name, .. } => Some(variable(name)),
                    _ => None,
                })
                .collect(),
        ),
        Stmt::GroupDecl(members) => members
            .iter()
            .filter(|member| !matches!(member, Stmt::SetLine(..)))
            .map(|member| match member {
                Stmt::VarDecl {
                    name,
                    has_initializer: false,
                    ..
                } => Some(variable(name)),
                _ => None,
            })
            .collect(),
        _ => crate::ast::decl_tail::signature_declaration(stmt)
            .map(|decl| decl.vars.iter().map(|var| variable(&var.name)).collect()),
    };
    items
        .filter(|items| !items.is_empty())
        .map(Expr::ArrayLiteral)
}

/// The save and the lvalue of a parenthesized `temp`/`let` with nothing
/// assigned (`(temp $x)`, `(temp @a)`, `(let %h<k>)`), which answers the
/// container it saved: the statements to run first, and the variable or
/// element an assignment to it then writes, as the statement form
/// `temp $x += 2` lowers. A binding (`(my $c := @b)`, `($c := @b)`) answers the
/// container it bound in the same way, and a declared list (`(my ($a, $b))`)
/// its variables. Any other target comes back unchanged.
// Cost: O(n), n = nodes of the lvalue.
pub fn temporized_lvalue(target: Expr) -> Result<(Vec<Stmt>, Expr), Expr> {
    if let Some(variable) = bound_variable(&target) {
        return Ok((vec![Stmt::Expr(target)], variable));
    }
    let Expr::DoStmt(mut stmt) = target else {
        return Err(target);
    };
    if temporized_lvalue_of(&stmt).is_none() {
        return Err(Expr::DoStmt(stmt));
    }
    let mut body = hold_saved_parts(&mut stmt);
    match temporized_lvalue_of(&stmt) {
        Some(lvalue) => {
            body.push(*stmt);
            Ok((body, lvalue))
        }
        None => Err(Expr::DoStmt(stmt)),
    }
}

/// Bind to temporaries what the bare `temp`/`let` statement `save` would
/// compute again in the assignment that follows it: the subscripts of
/// `(temp @a[$i++]) = 7`, the invocant of `(temp f().x)++`. Answers the
/// declarations to run first, none when nothing in it runs code.
// Cost: O(n), n = nodes of the lvalue.
pub fn hold_saved_parts(save: &mut Stmt) -> Vec<Stmt> {
    use crate::ast::temporize::{Assigned, Target};
    match save {
        Stmt::Ast(node) => match node.as_mut() {
            crate::ast::parsed::ParsedStmt::Temporize(t) if matches!(t.assigned, Assigned::No) => {
                match &mut t.target {
                    Target::Element(element) => hold_subscripts(element),
                    _ => Vec::new(),
                }
            }
            _ => Vec::new(),
        },
        Stmt::Let {
            index: Some(index),
            value: None,
            nested_lvalue: false,
            ..
        } => hold_subscript(index).into_iter().collect(),
        Stmt::Let {
            value: Some(element),
            nested_lvalue: true,
            ..
        } => hold_subscripts(element),
        Stmt::TempMethodAssign {
            value: None,
            invocant_expr: Some(invocant),
            ..
        } if !matches!(invocant.peel_parens(), Expr::BareWord(_))
            && !super::compound::subscript_runs_no_code(invocant) =>
        {
            let call = std::mem::replace(&mut **invocant, Expr::Whatever);
            let (declaration, held) = crate::ast::call_result::bind_call_result(call);
            **invocant = held;
            vec![declaration]
        }
        _ => Vec::new(),
    }
}

/// [`hold_saved_parts`] for the subscripts of one element, from left to right,
/// and for the call whose answer they are written on.
// Cost: O(n), n = nodes of `element`.
fn hold_subscripts(element: &mut Expr) -> Vec<Stmt> {
    let Expr::Index { target, index, .. } = element else {
        return Vec::new();
    };
    let mut held = super::compound::hoist_inner_subscripts(target, index);
    held.extend(hold_subscript(index));
    let mut root = &mut **target;
    while let Expr::Index { target, .. } | Expr::Grouped(target) = root {
        root = target;
    }
    if crate::ast::call_result::is_container_call(root) {
        let call = std::mem::replace(root, Expr::Whatever);
        let (declaration, answer) = crate::ast::call_result::bind_call_result(call);
        *root = answer;
        held.insert(0, declaration);
    }
    held
}

/// The declaration of a temporary for a subscript that runs code, which
/// `index` then names. A list stays as written: in a scalar it would be one
/// subscript, not a slice.
// Cost: O(n), n = nodes of `index`.
fn hold_subscript(index: &mut Expr) -> Option<Stmt> {
    if matches!(index.peel_parens(), Expr::ArrayLiteral(_))
        || super::compound::subscript_runs_no_code(index)
    {
        return None;
    }
    let name = super::compound::subscript_temp_name();
    let subscript = std::mem::replace(index, Expr::Var(name.clone()));
    Some(super::compound::subscript_declaration(name, subscript))
}

/// The variable of a binding expression, `$c := @b`.
// Cost: O(n), n = length of the name.
pub fn bound_variable(target: &Expr) -> Option<Expr> {
    match target {
        Expr::AssignExpr {
            name,
            expr,
            is_bind: true,
        } if !name.starts_with('&') => Some(bound_container(name, expr)),
        _ => None,
    }
}

/// What an assignment to a just-made binding of `name` to `source` writes: the
/// variable, or the array or hash itself when a scalar name was bound to one
/// (`(my $c := @b) = 1, 2` stores the list into `@b`).
// Cost: O(n), n = length of the name.
fn bound_container(name: &str, source: &Expr) -> Expr {
    match source {
        Expr::ArrayVar(_) | Expr::HashVar(_) => source.clone(),
        _ => crate::ast::temporize::variable_expr(name),
    }
}

/// The variable or element a `temp`/`let` statement with nothing assigned
/// saves, in its parsed (`Temporize`) or lowered (`Stmt::Let`) form, or the
/// variable or variables a declaration binds or declares.
// Cost: O(1), and O(v) for a list of v variables, besides cloning the element expression.
pub fn temporized_lvalue_of(stmt: &Stmt) -> Option<Expr> {
    use crate::ast::temporize::{Assigned, Target, variable_expr};
    if let Some(list) = declared_list(stmt) {
        return Some(list);
    }
    // `my $c := @b`, as parsed or expanded.
    let bound = match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            crate::ast::parsed::ParsedStmt::BindDecl(decl) => Some(decl.as_ref()),
            _ => None,
        },
        _ => crate::ast::bind_decl::declared(stmt),
    };
    if let Some(Stmt::VarDecl {
        name, expr, marks, ..
    }) = bound
        && !name.starts_with('&')
        && !marks.sigilless_decl
    {
        return Some(bound_container(name, expr));
    }
    match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            crate::ast::parsed::ParsedStmt::Temporize(t) if matches!(t.assigned, Assigned::No) => {
                match &t.target {
                    Target::Variable(name) if !name.starts_with('&') => Some(variable_expr(name)),
                    Target::Element(element) => Some(element.clone()),
                    _ => None,
                }
            }
            _ => None,
        },
        Stmt::Let {
            name,
            index,
            value: None,
            nested_lvalue: false,
            undefine_first: false,
            ..
        } if !name.starts_with('&') => {
            let var = variable_expr(name);
            Some(match index {
                None => var,
                Some(index) => Expr::Index {
                    is_positional: name.starts_with('@'),
                    target: Box::new(var),
                    index: index.clone(),
                    spelling: Default::default(),
                },
            })
        }
        Stmt::Let {
            value: Some(element),
            nested_lvalue: true,
            undefine_first: false,
            ..
        } if matches!(element.as_ref(), Expr::Index { .. }) => Some(element.as_ref().clone()),
        // `(temp $o.x) = 3`: the accessor called again.
        Stmt::TempMethodAssign {
            var_name,
            method_name,
            method_args,
            value: None,
            is_attribute,
            type_invocant,
            invocant_expr,
            method_expr: None,
            ..
        } => Some(Expr::MethodCall {
            target: Box::new(match invocant_expr {
                Some(invocant) => invocant.as_ref().clone(),
                None if *is_attribute => Expr::BareWord("self".to_string()),
                None if *type_invocant || var_name == "self" => Expr::BareWord(var_name.clone()),
                None => Expr::Var(var_name.clone()),
            }),
            name: crate::symbol::Symbol::intern(method_name),
            args: method_args.clone(),
            modifier: None,
            quoted: false,
            sugar: false,
        }),
        // `(temp f().x) += 3`: the container bound to a temporary.
        _ => crate::ast::temporize::bound_operand(stmt),
    }
}
