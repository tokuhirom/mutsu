//! A package declared as a type argument of a declaration's type:
//! `my Positional[my class X1 { }] $t`.
//!
//! Rakudo (measured on 2026.11) keeps the declaration as the argument itself:
//! the `VarDeclaration::Simple`'s `type` is a `Type::Parameterized` whose
//! `args` hold the `RakuAST::Class`. The parser declares the package ahead of
//! the variable and spells the type with the package's name
//! (`ParsedStmt::TypeArgDecl`); [`view`] puts the declaration back in the
//! argument, and [`hoist`] takes it out again for the lowering.

use super::lower::named_child;
use super::view::{expression_of, node_field, unsupported, view_stmt};
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::Stmt;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::ItemView;
use crate::scope::NameScope;

const OWNER: &str = "a package declared in a type argument";

/// The declaration's node with each hoisted package back in the type
/// argument it was written as.
// Cost: O(n), n = size of the declarations.
pub(super) fn view(
    names: &NameScope,
    decls: &[(usize, Stmt)],
    decl: &Stmt,
) -> Result<RakuAstNode, ParseFailure> {
    let mut node = declaration_expression(names, decl)?;
    let type_field = node
        .fields
        .iter_mut()
        .find(|f| f.name == Some("type"))
        .ok_or_else(|| unsupported(OWNER))?;
    let RakuAstFieldValue::Node(ty) = &type_field.value else {
        return Err(unsupported(OWNER));
    };
    let ItemView::RakuAst(ty) = ty.view() else {
        return Err(unsupported(OWNER));
    };
    if ty.class != RakuAstClass::TypeParameterized {
        return Err(unsupported(OWNER));
    }
    let mut ty = ty.clone();
    let args_field = ty
        .fields
        .iter_mut()
        .find(|f| f.name == Some("args"))
        .ok_or_else(|| unsupported(OWNER))?;
    let RakuAstFieldValue::Node(args) = &args_field.value else {
        return Err(unsupported(OWNER));
    };
    let ItemView::RakuAst(args) = args.view() else {
        return Err(unsupported(OWNER));
    };
    let mut args = args.clone();
    for (index, package) in decls {
        let slot = args
            .fields
            .get_mut(*index)
            .ok_or_else(|| unsupported(OWNER))?;
        *slot = node_field(None, declaration_expression(names, package)?);
    }
    *args_field = node_field(Some("args"), args);
    *type_field = node_field(Some("type"), ty);
    Ok(node)
}

/// The expression a declaration statement views as.
// Cost: O(n), n = size of the declaration.
fn declaration_expression(names: &NameScope, decl: &Stmt) -> Result<RakuAstNode, ParseFailure> {
    let statement = view_stmt(names, decl)?.ok_or_else(|| unsupported(OWNER))?;
    expression_of(&statement).ok_or_else(|| unsupported(OWNER))
}

/// Whether a type argument node declares a package.
// Cost: O(1).
fn is_package(node: &RakuAstNode) -> bool {
    matches!(
        node.class,
        RakuAstClass::Class
            | RakuAstClass::Role
            | RakuAstClass::Grammar
            | RakuAstClass::Module
            | RakuAstClass::Package
    )
}

/// `node` (a `VarDeclaration::Simple`) with each package declared in its
/// type's arguments replaced by a `Type::Simple` of the package's name, and
/// those declarations in argument order. `None` when it declares none.
/// (The lowering is the parser's: the packages are declared ahead.)
// Cost: O(a), a = type arguments, besides the clones.
pub(super) fn hoist(node: &RakuAstNode) -> Option<(RakuAstNode, Vec<RakuAstNode>)> {
    let ty = named_child(node, "type").ok()?;
    if ty.class != RakuAstClass::TypeParameterized {
        return None;
    }
    let args = named_child(ty, "args").ok()?;
    let mut packages = Vec::new();
    let mut new_args = args.clone();
    for field in &mut new_args.fields {
        let RakuAstFieldValue::Node(value) = &field.value else {
            continue;
        };
        let ItemView::RakuAst(arg) = value.view() else {
            continue;
        };
        if !is_package(arg) {
            continue;
        }
        let name = named_child(arg, "name").ok()?.clone();
        packages.push(arg.clone());
        *field = node_field(
            field.name,
            RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::TypeSimple,
                fields: vec![node_field(None, name)],
            },
        );
    }
    if packages.is_empty() {
        return None;
    }
    let mut ty = ty.clone();
    for field in &mut ty.fields {
        if field.name == Some("args") {
            *field = node_field(Some("args"), new_args.clone());
        }
    }
    let mut node = node.clone();
    for field in &mut node.fields {
        if field.name == Some("type") {
            *field = node_field(Some("type"), ty.clone());
        }
    }
    Some((node, packages))
}
