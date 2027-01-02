//! `temp` / `let` as a prefix operator over an lvalue.
//!
//! Rakudo has `temp LVALUE` as an `ApplyPrefix` and the assignment as the
//! `ApplyInfix` around it. The parser keeps that shape
//! (`ParsedStmt::Temporize`), and [`expand`] is its one lowering to what the
//! compiler runs: a [`Stmt::Let`] that saves the variable (or one element of
//! it) and, when a plain assignment follows, assigns inside the same node. A
//! compound assignment (`temp $x ~= "a"`) cannot be spelled in one
//! `Stmt::Let`, so it is a [`Stmt::SyntheticBlock`] of the save and the
//! ordinary statement. A declaration (`temp my $x`) is kept as written by the
//! parser (`ParsedStmt::TempDecl`) and lowered to the declaration plus its save.

use super::{Expr, Stmt};

/// What a `temp` / `let` saves.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum Target {
    /// A variable, by its environment key (`x`, `@a`, `%h`, `*CWD`, `!attr`).
    /// Also a `&f`, which may be a routine: the compiler refuses that one.
    Variable(String),
    /// `temp undefine($x) = VALUE`: the variable is undefined first, then
    /// saved in that state.
    Undefine(String),
    /// An element of a variable or a deeper subscript, as the lvalue
    /// expression (`@a[1]`, `%h<k>`, `$s[1]<k>`).
    Element(Expr),
    /// A method-call lvalue a compound assignment follows (`temp $o.m ~= "a"`),
    /// as the `Stmt::TempMethodAssign` that saves it without assigning.
    Method(Box<Stmt>),
    /// Any other operand. One that may answer a container (`temp f() = 5`,
    /// `temp OUTER::<$x>`, `temp $::($name)`) is run, and the container it
    /// answers is saved. For a value (`temp 5`, `temp &OUR::f`)
    /// `X::Localizer::NoContainer` is thrown, as in Rakudo.
    Operand(Expr),
}

/// The assignment that follows the prefix, if any.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum Assigned {
    No,
    /// `= VALUE`.
    Plain(Expr),
    /// `OP= VALUE`, as the parser's marked `CompoundAssign` expression.
    Compound(Expr),
}

/// A `temp` / `let` statement: the prefix over its lvalue and what follows.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct Temporized {
    pub is_temp: bool,
    pub target: Target,
    pub assigned: Assigned,
}

/// The expression for the container the environment key `key` names.
// Cost: O(|key|).
pub fn variable_expr(key: &str) -> Expr {
    if let Some(rest) = key.strip_prefix('@') {
        Expr::ArrayVar(rest.to_string())
    } else if let Some(rest) = key.strip_prefix('%') {
        Expr::HashVar(rest.to_string())
    } else if let Some(rest) = key.strip_prefix('&') {
        Expr::CodeVar(rest.to_string())
    } else {
        Expr::Var(key.to_string())
    }
}

/// The element lvalue `name[index]` / `name<index>` a single-level save names.
// Cost: O(n), n = size of the index (it is cloned).
pub fn element_expr(
    name: &str,
    index: &Expr,
    is_positional: bool,
    spelling: super::IndexSpelling,
) -> Expr {
    Expr::Index {
        target: Box::new(variable_expr(name)),
        index: Box::new(index.clone()),
        is_positional,
        spelling,
    }
}

/// `temp` / `let` over an operand that is not a container: the operand runs,
/// then `X::Localizer::NoContainer` is thrown naming the prefix.
// Cost: O(1), plus the size of the operand (it is moved, not copied).
pub fn no_container(operand: Expr, is_temp: bool) -> Stmt {
    let localizer = if is_temp { "temp" } else { "let" };
    let error = Expr::MethodCall {
        target: Box::new(Expr::BareWord("X::Localizer::NoContainer".to_string())),
        name: crate::symbol::Symbol::intern("new"),
        args: vec![Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str_from("localizer"))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::str_from(localizer))),
            form: Default::default(),
        }],
        modifier: None,
        quoted: false,
        sugar: false,
    };
    Stmt::SyntheticBlock(vec![Stmt::Expr(operand), Stmt::Die(error)])
}

/// What a `temp` / `let` over `operand` saves: a parenthesised variable is
/// that variable, a parenthesised element that element.
// Cost: O(n), n = size of `operand`.
pub fn operand_target(mut operand: Expr) -> Target {
    // `temp $($x)`: the item contextualizer names the same container.
    while let Expr::Contextualizer {
        kind: super::ContextKind::Item,
        inner,
    } = operand
    {
        operand = *inner;
    }
    match operand.peel_parens().container_var_key() {
        Some(name) => Target::Variable(name),
        None => match operand.peel_parens() {
            Expr::CodeVar(name)
                if crate::env_key_names::is_plain_user_lexical(&format!("&{name}")) =>
            {
                Target::Variable(format!("&{name}"))
            }
            element @ Expr::Index { target, .. }
                if !matches!(target.as_ref(), Expr::PseudoStash(_)) =>
            {
                Target::Element(element.clone())
            }
            _ => Target::Operand(operand),
        },
    }
}

/// Whether `operand` names a variable that a pseudo-package reaches or that is
/// known only when it runs, or is a call or a conditional: what answers a
/// container without being a variable or an element.
// Cost: O(d), d = the parentheses around `operand`.
fn may_answer_container(operand: &Expr) -> bool {
    match operand.peel_parens() {
        Expr::Index { target, .. } => matches!(target.as_ref(), Expr::PseudoStash(_)),
        Expr::SymbolicDeref { .. } | Expr::Ternary { .. } => true,
        // A sigilless variable.
        Expr::BareWord(_) => true,
        expr => {
            super::call_result::contextualized_sigil(expr).is_some()
                || super::call_result::is_container_call(expr)
        }
    }
}

/// Whether `operand` calls a built-in method that answers the container of an
/// element of its invocant, or a list of them, and changes nothing: calling it
/// twice reaches the same element.
// Cost: O(d), d = calls in the chain.
pub fn answers_element(operand: &Expr) -> bool {
    let mut operand = operand.peel_parens();
    let mut picked = false;
    while let Expr::MethodCall {
        target,
        name,
        args,
        modifier: None,
        quoted: false,
        ..
    } = operand
    {
        let picks = name.with_str(|name| {
            matches!(
                name,
                "head" | "tail" | "first" | "item" | "AT-POS" | "AT-KEY" | "grep" | "skip"
            ) || args.is_empty() && matches!(name, "sort" | "reverse" | "values" | "list")
        });
        if !picks {
            return false;
        }
        picked = true;
        operand = target.peel_parens();
    }
    picked && operand.container_var_key().is_some()
}

/// The variable `name` when it is spelled through a pseudo-package
/// (`$OUTER::x`), as the expression that reads it.
// Cost: O(|name|).
fn pseudo_package_variable(name: &str) -> Option<Expr> {
    let bare = name.trim_start_matches(['@', '%']);
    let (package, _) = bare.split_once("::")?;
    let through_scopes = matches!(
        package,
        "OUTER"
            | "OUTERS"
            | "CALLER"
            | "CALLERS"
            | "CLIENT"
            | "UNIT"
            | "DYNAMIC"
            | "MY"
            | "LEXICAL"
    );
    through_scopes.then(|| variable_expr(name))
}

/// The lowering of a `temp` / `let` over [`Target::Operand`]: the container is
/// bound to a temporary, which is saved and assigned like a variable.
// Cost: O(n), n = size of the operand and the assigned expression.
fn expand_operand(operand: Expr, is_temp: bool, assigned: Assigned) -> Stmt {
    bind_operand(operand, is_temp, assigned)
        .unwrap_or_else(|operand| no_container(operand, is_temp))
}

/// Whether `body` is the lowering [`expand`] gives a [`Target::Operand`] that
/// answers a container.
// Cost: O(1).
pub fn binds_operand(body: &[Stmt]) -> bool {
    matches!(
        body,
        [Stmt::VarDecl { name, .. }, Stmt::Let { name: saved, .. }, ..]
            if name == saved
                && super::call_result::is_call_result_name(name.trim_start_matches(['@', '%']))
    )
}

// Cost: as `expand_operand`.
fn bind_operand(operand: Expr, is_temp: bool, assigned: Assigned) -> Result<Stmt, Expr> {
    let is_variable = matches!(operand, Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_));
    if !is_variable && !may_answer_container(&operand) {
        return Err(operand);
    }
    // A compound assignment reads the operand again, which must be the same
    // variable.
    if matches!(assigned, Assigned::Compound(_))
        && super::call_result::is_container_call(&operand)
        && !answers_element(&operand)
    {
        return Err(operand);
    }
    let (decl, held) = super::call_result::bind_container(operand);
    let Some(name) = held.container_var_key() else {
        return Ok(decl);
    };
    let mut body = vec![decl, save(&name, None, None, is_temp)];
    match assigned {
        Assigned::No => {}
        Assigned::Plain(value) => body.push(Stmt::Expr(Expr::AssignExpr {
            name,
            expr: Box::new(value),
            is_bind: false,
        })),
        Assigned::Compound(assignment) => body.push(Stmt::Expr(assignment)),
    }
    Ok(Stmt::SyntheticBlock(body))
}

/// The `Stmt::Let` a `temp` / `let` over the variable (or element) `name`
/// parses to, with an optional assigned value.
pub fn save(name: &str, index: Option<&Expr>, value: Option<Expr>, is_temp: bool) -> Stmt {
    Stmt::Let {
        name: name.to_string(),
        index: index.map(|i| Box::new(i.clone())),
        value: value.map(Box::new),
        is_temp,
        undefine_first: false,
        nested_lvalue: false,
    }
}

/// The `Stmt::Let` a `temp` over a compound element (`temp $s[1]<k> = v`,
/// `temp (@a)[0]`) parses to: `value` is the whole element assignment, or the
/// bare element, and `name` is the base variable.
pub fn save_nested(name: &str, value: Expr, is_temp: bool) -> Stmt {
    Stmt::Let {
        name: name.to_string(),
        index: None,
        value: Some(Box::new(value)),
        is_temp,
        undefine_first: false,
        nested_lvalue: true,
    }
}

/// The base variable's environment key under any depth of subscripts and
/// parentheses (`temp (@a)[0]` and `temp $s[1]<k>` name elements of `@a` and
/// `$s`), or `None` when the base is not a plain variable.
// Cost: O(d + |name|), d = subscript and paren depth.
pub fn base_name(expr: &Expr) -> Option<String> {
    let mut expr = expr;
    loop {
        match expr {
            Expr::Index { target, .. } | Expr::Grouped(target) => expr = target,
            other => return other.container_var_key(),
        }
    }
}

/// What `operand` is an element of, at any depth of subscripts, when a store
/// through it reaches a container: a variable, a bareword, a pseudo-package's
/// entry, or what a call answers.
// Cost: O(d + |name|), d = subscript and paren depth.
fn subscripted_root(operand: &Expr) -> Option<&Expr> {
    let Expr::Index { target, .. } = operand.peel_parens() else {
        return None;
    };
    let mut root = target.peel_parens();
    while let Expr::Index { target, .. } = root {
        if matches!(target.as_ref(), Expr::PseudoStash(_)) {
            return Some(root);
        }
        root = target.peel_parens();
    }
    let holds_elements = match root {
        // `self`, a sigilless variable, or a routine called without parentheses.
        Expr::BareWord(_) => true,
        root => {
            root.container_var_key().is_some()
                || super::call_result::contextualized_sigil(root).is_some()
                || super::call_result::is_container_call(root)
        }
    };
    holds_elements.then_some(root)
}

/// `@a[$i;$j]` as `@a[$i][$j]`, whose last step the save addresses; any other
/// operand as it is. (`%h{$a;$b}` answers a list, which is no container.)
// Cost: O(d), d = dimensions.
fn dimensions_as_steps(operand: Expr) -> Expr {
    match operand {
        Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional: true,
        } => dimensions
            .into_iter()
            .fold(*target, |target, index| Expr::Index {
                target: Box::new(target),
                index: Box::new(index),
                is_positional: true,
                spelling: Default::default(),
            }),
        other => other,
    }
}

/// `element` with its root ([`subscripted_root`]) bound to a temporary: the
/// binding, and the element of the temporary.
// Cost: O(d), d = subscript and paren depth.
fn hold_root(mut element: Expr) -> (Stmt, Expr) {
    let mut root = &mut element;
    while let Expr::Index { target, .. } | Expr::Grouped(target) = root {
        root = target;
    }
    let call = std::mem::replace(root, Expr::Literal(crate::ast::Literal::NIL));
    let (decl, held) = super::call_result::bind_container(call);
    *root = held;
    (decl, element)
}

/// Whether the element is a subscript of a plain variable (`@a[1]`, `%h<k>`).
// Cost: O(1).
fn single_level(element: &Expr) -> bool {
    matches!(
        element,
        Expr::Index { target, .. }
            if matches!(target.as_ref(), Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
    )
}

/// `temp @a[$i++] += 7` as `(temp @a[$i++]) += 7`, whose lowering computes the
/// subscript once. `None` when nothing in the lvalue runs code, or for another
/// assignment.
// Cost: O(n), n = size of the lvalue and the assignment.
fn step_of_held_parts(t: &Temporized) -> Option<Stmt> {
    use super::parsed::{CompoundAssign, CompoundMeta, ParsedExpr};
    let Assigned::Compound(assignment) = &t.assigned else {
        return None;
    };
    let save = match &t.target {
        // `temp f().x += 5`: the call runs once.
        Target::Operand(operand) if !super::call_result::is_container_call(operand) => return None,
        Target::Element(_) | Target::Operand(_) => expand(Temporized {
            assigned: Assigned::No,
            ..t.clone()
        })?,
        Target::Method(save) => save.as_ref().clone(),
        _ => return None,
    };
    let target = Expr::DoStmt(Box::new(save));
    let (body, _) = crate::rakuast::assign_target::temporized_lvalue(target.clone()).ok()?;
    if body.len() < 2 {
        return None;
    }
    let step = match assignment {
        Expr::Ast(node) => match node.as_ref() {
            ParsedExpr::CompoundAssign(step) if step.meta != CompoundMeta::Reverse => {
                CompoundAssign {
                    target,
                    ..step.clone()
                }
            }
            _ => return None,
        },
        Expr::CompoundAssign { op, rhs, .. } => CompoundAssign {
            target,
            op: op.strip_suffix('=').unwrap_or(op).to_string(),
            meta: if op == crate::parser::DOTTY_ASSIGN_OP {
                CompoundMeta::Dotty
            } else {
                CompoundMeta::Plain
            },
            source: rhs.as_ref().clone(),
        },
        _ => return None,
    };
    crate::rakuast::compound::lower::lower_compound_expression(step)
        .ok()
        .map(Stmt::Expr)
}

/// The statement the compiler runs for a `temp` / `let`: the one lowering of
/// `ParsedStmt::Temporize`. `None` when the lvalue names no variable.
// Cost: O(n), n = size of the lvalue and the assigned expression.
pub fn expand(t: Temporized) -> Option<Stmt> {
    if let Some(step) = step_of_held_parts(&t) {
        return Some(step);
    }
    let Temporized {
        is_temp,
        target,
        assigned,
    } = t;
    let value = match &assigned {
        Assigned::Plain(value) => Some(value.clone()),
        _ => None,
    };
    let (stmt, name, index) = match target {
        Target::Operand(operand) => {
            let operand = dimensions_as_steps(operand);
            let Some(root) = subscripted_root(&operand) else {
                return Some(expand_operand(operand, is_temp, assigned));
            };
            // `temp f()<k> = v`: the call runs once. A compound assignment
            // was parsed whole and names the call itself.
            if super::call_result::is_container_call(root)
                && !matches!(assigned, Assigned::Compound(_))
            {
                let (decl, element) = hold_root(operand);
                let save = expand(Temporized {
                    is_temp,
                    target: Target::Element(element),
                    assigned,
                })?;
                return Some(Stmt::SyntheticBlock(vec![decl, save]));
            }
            return expand(Temporized {
                is_temp,
                target: Target::Element(operand),
                assigned,
            });
        }
        Target::Method(save) => {
            let mut body = vec![*save];
            if let Assigned::Compound(assignment) = assigned {
                body.push(Stmt::Expr(assignment));
            }
            return Some(Stmt::SyntheticBlock(body));
        }
        Target::Undefine(name) => {
            return Some(Stmt::Let {
                name,
                index: None,
                value: value.map(Box::new),
                is_temp: true,
                undefine_first: true,
                nested_lvalue: false,
            });
        }
        Target::Variable(name) => {
            if let Some(entry) = pseudo_package_variable(&name) {
                return Some(expand_operand(entry, is_temp, assigned));
            }
            (None, name, None)
        }
        Target::Element(element) => {
            let Expr::Index {
                target,
                index,
                is_positional,
                ..
            } = &element
            else {
                return None;
            };
            // `temp $obj.attr<k> = v`: the container is whatever the method call
            // yields (the shared hash behind an accessor), not a variable, so
            // there is no base name; the compiled save addresses the container
            // value itself.
            let name = match base_name(target) {
                Some(name) => name,
                // So with `temp self<k>` in a class that `is Hash`.
                None if subscripted_root(&element).is_some() => String::new(),
                None => return None,
            };
            // `Stmt::Let` tells a `[...]` from a `{...}` by the sigil, which a
            // scalar does not say.
            let keys_a_scalar = !is_positional && matches!(target.as_ref(), Expr::Var(_));
            let addressed_by_name = single_level(&element) && !keys_a_scalar;
            if !addressed_by_name && let Assigned::Compound(assignment) = assigned {
                return Some(Stmt::SyntheticBlock(vec![
                    save_nested(&name, element, is_temp),
                    Stmt::Expr(assignment),
                ]));
            }
            if addressed_by_name {
                (None, name, Some(index.as_ref().clone()))
            } else {
                // A deeper subscript or a parenthesised container: the
                // element assignment (or the bare element) rides in the save.
                let carried = match value {
                    Some(value) => Expr::IndexAssign {
                        target: target.clone(),
                        index: index.clone(),
                        value: Box::new(value),
                        is_positional: *is_positional,
                        spelling: Default::default(),
                    },
                    None => element.clone(),
                };
                (Some(save_nested(&name, carried, is_temp)), name, None)
            }
        }
    };
    if let Some(nested) = stmt {
        return Some(nested);
    }
    Some(match assigned {
        // `temp $x ~= "a"`: the save, then the assignment parsed from the
        // variable on.
        Assigned::Compound(assignment) => Stmt::SyntheticBlock(vec![
            save(&name, index.as_ref(), None, is_temp),
            Stmt::Expr(assignment),
        ]),
        Assigned::Plain(value) => save(&name, index.as_ref(), Some(value), is_temp),
        Assigned::No => save(&name, index.as_ref(), None, is_temp),
    })
}

/// The save of a `temp`/`let` whose operand calls something (`temp g().x`),
/// apart from the statements that hold the call's answer for it. `None`, and
/// `stmt` as it was, when `takes` refuses the save.
// Cost: O(s), s = those statements.
pub fn split_held_save(
    stmt: &mut Stmt,
    takes: impl Fn(&Stmt) -> bool,
) -> Option<(Vec<Stmt>, Stmt)> {
    let Stmt::SyntheticBlock(stmts) = stmt else {
        return None;
    };
    let save = stmts.pop_if(|save| matches!(save, Stmt::Let { .. }) && takes(save))?;
    Some((std::mem::take(stmts), save))
}
