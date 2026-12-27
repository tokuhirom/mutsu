//! `also is TRAIT;` statements of a package body across the RakuAST boundary.
//!
//! The parser takes each one out of the body and applies it as a header trait
//! (a parent, a flag or a `custom_traits` entry), and records it as a
//! `RoutineTrait::Also`. Rakudo keeps it as a `Statement::Also` in the body.
//! The view puts the statements back in front of the body, and the lowering
//! turns each into the statement the parser reads, which the declaration's
//! lowering takes out the same way.

use super::{Item, ItemView, RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::routine_trait::{ParentKind, RoutineTrait};
use crate::ast::{Expr, Stmt};
use crate::scope::NameScope;

/// What the body of a class or grammar adds to its declaration.
pub(super) struct AlsoParts {
    /// The parents the header itself names.
    pub header_parents: Vec<String>,
    /// The body's `Statement::Also` statements.
    pub statements: Vec<RakuAstNode>,
}

/// Split the `parents` of a declaration into the header's and the body's. A
/// declaration that no parse built has no record of what its body said; its
/// `body_parents` are rendered then.
// Cost: O(n + p * b + a), n = statements of the body, p = parents, b =
// `body_parents`, a = size of the traits' arguments.
pub(super) fn parts(
    names: &NameScope,
    body: &[Stmt],
    parents: &[String],
    body_parents: &[String],
    parent_args: &[(String, Vec<Expr>)],
) -> Result<AlsoParts, ParseFailure> {
    let mut header_parents = parents.to_vec();
    for parent in body_parents {
        if let Some(at) = header_parents.iter().rposition(|p| p == parent) {
            header_parents.remove(at);
        }
    }
    let mut statements = recorded(names, body)?;
    if statements.is_empty() {
        for parent in body_parents {
            statements.push(statement(names, &also_parent(parent, parent_args))?);
        }
    }
    Ok(AlsoParts {
        header_parents,
        statements,
    })
}

/// The `Statement::Also` of each `also is TRAIT;` the record of `body` says
/// was written, in source order.
// Cost: O(n + a), n = statements of the body, a = size of the arguments.
pub(super) fn recorded(names: &NameScope, body: &[Stmt]) -> Result<Vec<RakuAstNode>, ParseFailure> {
    crate::ast::routine_trait::also(body)
        .map(|item| statement(names, item))
        .collect()
}

/// Whether the body says `also is NAME;`.
// Cost: O(n), n = statements of the body.
pub(super) fn says(body: &[Stmt], wanted: &str) -> bool {
    crate::ast::routine_trait::also(body)
        .any(|item| matches!(item, RoutineTrait::Is { name, .. } if name == wanted))
}

/// The `Statement::Also` of a routine's body whose place the trait record `stmt`
/// marks; `None` for the record that opens the body, and for a place in the
/// body of a type, whose record gives the statement.
// Cost: O(t + a), t = traits, a = size of their arguments.
pub(super) fn in_routine(
    names: &NameScope,
    stmt: &Stmt,
) -> Result<Option<RakuAstNode>, ParseFailure> {
    let Some(traits) = crate::ast::routine_trait::also_at(stmt) else {
        return Ok(None);
    };
    if crate::ast::routine_trait::type_also_at(stmt).is_some() {
        return Ok(None);
    }
    let nodes = traits.iter().map(|item| {
        super::routine_source::trait_node(names, item).map(|node| Item::rakuast(Box::new(node)))
    });
    let nodes = nodes.collect::<Result<_, _>>()?;
    Ok(Some(super::role::also_is_statement(nodes)))
}

// Cost: O(a), a = size of the trait.
fn statement(names: &NameScope, item: &RoutineTrait) -> Result<RakuAstNode, ParseFailure> {
    let node = super::routine_source::trait_node(names, item)?;
    let node = Item::rakuast(Box::new(node));
    Ok(super::role::also_is_statement(vec![node]))
}

/// The `is` clause an `also is Parent;` statement of a class or grammar body
/// stands for.
// Cost: O(p), p = parents with arguments.
fn also_parent(parent: &str, parent_args: &[(String, Vec<Expr>)]) -> RoutineTrait {
    RoutineTrait::Parent {
        kind: ParentKind::Is,
        name: parent.to_string(),
        args: parent_args
            .iter()
            .find(|(name, _)| name == parent)
            .map(|(_, args)| args.clone()),
    }
}

/// The statement the parser reads `also is NAME;` / `also is NAME(ARG);` as.
// Cost: O(|name|).
pub(super) fn lower(name: &str, argument: Option<Expr>) -> Stmt {
    clause("is", name, argument)
}

/// The statement the parser reads `also hides NAME;` as.
// Cost: O(|name| + a), a = size of the arguments.
pub(super) fn lower_hides(name: &str, args: Option<Vec<Expr>>) -> Stmt {
    clause("hides", name, args.unwrap_or_default())
}

// Cost: O(|name|).
fn clause(keyword: &str, name: &str, argument: impl IntoIterator<Item = Expr>) -> Stmt {
    let mut right = vec![Expr::BareWord(name.to_string())];
    right.extend(argument);
    Stmt::Expr(Expr::InfixFunc {
        name: keyword.to_string(),
        left: Box::new(Expr::BareWord("also".to_string())),
        right,
        modifier: None,
    })
}

/// The argument of a `Trait::Is` as the parser keeps it: a list is grouped.
// Cost: O(n), n = nodes of the argument.
pub(super) fn argument(
    names: &NameScope,
    owner: &RakuAstNode,
    argument: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    Ok(
        match super::lower::trait_argument(names, owner, argument)? {
            list @ Expr::ArrayLiteral(_) => Expr::Grouped(Box::new(list)),
            other => other,
        },
    )
}

/// The node of an `also is TRAIT` that stands among the statements of a
/// `unit module` / `unit package`, or `None` for any other statement.
// Cost: O(a), a = size of the trait.
pub(super) fn standing(
    names: &NameScope,
    stmt: &Stmt,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    crate::parser::stmt_also_is(stmt)?;
    let mut only = vec![stmt.clone()];
    let written = crate::parser::written_also_traits(&mut only);
    let [RoutineTrait::Also(item)] = written.as_slice() else {
        return None;
    };
    Some(statement(names, item))
}

/// Take every `also is TRAIT;` out of a lowered `module` or `package` body,
/// which has no parent to name.
// Cost: O(s + a), s = statements of the body, a = size of the arguments.
pub(super) fn take_for_package(body: &mut Vec<Stmt>) -> Vec<(String, Option<Expr>)> {
    let mut traits: Vec<_> = super::role::take_also_is(body)
        .into_iter()
        .map(|parent| (parent.name, None))
        .collect();
    crate::parser::take_package_also(body, &mut traits);
    traits
}

/// The traits of a lowered body's `also is` statements.
#[derive(Default)]
pub(super) struct LoweredAlso {
    pub is_rw: bool,
    pub is_hidden: bool,
    pub custom_traits: Vec<(String, Option<Expr>)>,
}

/// Take the `also is TRAIT;` statements that name no parent out of a lowered
/// class, grammar or role `body`.
// Cost: O(s + a), s = statements of the body, a = size of the arguments.
pub(super) fn take(body: &mut Vec<Stmt>) -> LoweredAlso {
    let mut taken = LoweredAlso::default();
    body.retain(|stmt| {
        if crate::parser::stmt_is_also_is_rw(stmt) {
            taken.is_rw = true;
        } else if crate::parser::stmt_is_also_is_hidden(stmt) {
            taken.is_hidden = true;
        } else if let Some(applied) = crate::parser::stmt_also_is_trait(stmt) {
            taken.custom_traits.push(applied);
        } else {
            return true;
        }
        false
    });
    taken
}

/// The routine `node` with the traits of the `also is` statements of its body,
/// those of its nested blocks too, as its own; `None` when it has none.
// Cost: O(n), n = size of the body.
pub(super) fn applied_to_routine(node: &RakuAstNode) -> Option<RakuAstNode> {
    if !is_routine(node.class) || !holds_also(node, true) {
        return None;
    }
    let mut node = node.clone();
    let mut taken = Vec::new();
    take_from(&mut node, &mut taken);
    match node
        .fields
        .iter_mut()
        .find(|field| field.name == Some("traits"))
    {
        Some(RakuAstField {
            value: RakuAstFieldValue::List(traits),
            ..
        }) => traits.append(&mut taken),
        _ => node.fields.push(RakuAstField {
            name: Some("traits"),
            value: RakuAstFieldValue::List(taken),
        }),
    }
    Some(node)
}

// Cost: O(1).
fn is_routine(class: RakuAstClass) -> bool {
    matches!(
        class,
        RakuAstClass::Sub | RakuAstClass::Method | RakuAstClass::Submethod
    )
}

/// Whether an `also` statement below a node of `class` is another's.
// Cost: O(1).
fn owns_also(class: RakuAstClass) -> bool {
    is_routine(class)
        || matches!(
            class,
            RakuAstClass::Class
                | RakuAstClass::Role
                | RakuAstClass::Grammar
                | RakuAstClass::Module
                | RakuAstClass::Package
        )
}

/// Whether `node` is a `Statement::Also` that a routine's body applies: `also
/// does` is left to the statement's own lowering.
// Cost: O(t), t = traits of the statement.
fn is_trait_statement(node: &RakuAstNode) -> bool {
    node.class == RakuAstClass::StatementAlso
        && node.fields.iter().all(|field| match &field.value {
            RakuAstFieldValue::List(traits) => traits.iter().all(|item| {
                matches!(item.view(), ItemView::RakuAst(item) if item.class == RakuAstClass::TraitIs)
            }),
            _ => false,
        })
}

// Cost: O(n), n = size of `node`.
fn holds_also(node: &RakuAstNode, top: bool) -> bool {
    if is_trait_statement(node) {
        return true;
    }
    let below =
        |item: &Item| matches!(item.view(), ItemView::RakuAst(node) if holds_also(node, false));
    (top || !owns_also(node.class))
        && node.fields.iter().any(|field| match &field.value {
            RakuAstFieldValue::Node(value) => below(value),
            RakuAstFieldValue::List(items) => items.iter().any(below),
            _ => false,
        })
}

/// Moves the traits of the `also` statements below `node` to `taken`.
// Cost: O(n * d), n = size of `node`, d = depth of the blocks around them.
fn take_from(node: &mut RakuAstNode, taken: &mut Vec<Item>) {
    let mut visit = |item: &mut Item| {
        let ItemView::RakuAst(below) = item.view() else {
            return true;
        };
        if is_trait_statement(below) {
            for field in &below.fields {
                if let RakuAstFieldValue::List(traits) = &field.value {
                    taken.extend(traits.iter().cloned());
                }
            }
            return false;
        }
        if holds_also(below, false) {
            let mut below = RakuAstNode::clone(below);
            take_from(&mut below, taken);
            *item = Item::rakuast(Box::new(below));
        }
        true
    };
    node.fields.retain_mut(|field| match &mut field.value {
        RakuAstFieldValue::Node(value) => visit(value),
        RakuAstFieldValue::List(items) => {
            items.retain_mut(&mut visit);
            true
        }
        _ => true,
    });
}
