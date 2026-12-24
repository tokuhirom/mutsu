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
    /// An operand that is not a container (`temp 5`, `temp &f`,
    /// `temp &f.wrap({ ... })`): it is evaluated, then
    /// `X::Localizer::NoContainer` is thrown, as in Rakudo.
    // TODO: a call to an `is rw` routine (`temp f() = 5`) yields a container
    // in Rakudo; it lands here too until the parser can tell such a call from
    // one that yields a value.
    NoContainer(Expr),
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
fn no_container(operand: Expr, is_temp: bool) -> Stmt {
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

/// Whether the element is a subscript of a plain variable (`@a[1]`, `%h<k>`).
// Cost: O(1).
fn single_level(element: &Expr) -> bool {
    matches!(
        element,
        Expr::Index { target, .. }
            if matches!(target.as_ref(), Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_))
    )
}

/// The statement the compiler runs for a `temp` / `let`: the one lowering of
/// `ParsedStmt::Temporize`. `None` when the lvalue names no variable.
// Cost: O(n), n = size of the lvalue and the assigned expression.
pub fn expand(t: Temporized) -> Option<Stmt> {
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
        Target::NoContainer(operand) => return Some(no_container(operand, is_temp)),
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
        Target::Variable(name) => (None, name, None),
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
                None if matches!(target.as_ref(), Expr::MethodCall { .. }) => String::new(),
                None => return None,
            };
            // `Stmt::Let` tells a `[...]` from a `{...}` by the sigil, which a
            // scalar does not say.
            let keys_a_scalar = !is_positional && matches!(target.as_ref(), Expr::Var(_));
            if keys_a_scalar && let Assigned::Compound(assignment) = assigned {
                return Some(Stmt::SyntheticBlock(vec![
                    save_nested(&name, element, is_temp),
                    Stmt::Expr(assignment),
                ]));
            }
            if single_level(&element) && !keys_a_scalar {
                (None, name, Some(index.as_ref().clone()))
            } else {
                // A deeper subscript or a parenthesised container: the
                // element assignment (or the bare element) rides in the save,
                // so a compound assignment cannot.
                if matches!(assigned, Assigned::Compound(_)) {
                    return None;
                }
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
