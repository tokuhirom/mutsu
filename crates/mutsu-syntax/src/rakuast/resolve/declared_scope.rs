//! The declarations a scope makes without a node of its own (its `$_`, `$/`,
//! `$!`), those an `enum`, a `subset` or a `use` makes, and those of the scope
//! `Str.AST` is called in (#24929). Measured on rakudo 2026.12:
//!
//! - `$_`, `$/` and `$!` are each an `Implicit::Special` of the method or the
//!   file's unit around them. The unit `Str.AST` parses declares none: there `$_` is a `VarDeclaration::Implicit::BlockTopic`, `$/` an
//!   `Implicit::Outer` and `$!` a `Declaration::External`.
//! - `enum E <a>` declares `E` as an `Implicit::Constant` and `a` as an
//!   `Implicit::EnumValue`; `E::a` is a `Declaration::ResolvedConstant`.
//!   `subset S` declares an `Implicit::Constant` too.
//! - a name of the calling scope is a `Declaration::External`, in type position
//!   a `Declaration::External::Constant`.
//!
//! The value of an enum, its members and an imported routine needs the
//! interpreter, which reads it when it is asked for: the declaration carries the
//! node that declares it ([`DECLARED_BY`]), see [`declared_lookup`].

use super::super::{RakuAstClass as C, RakuAstField, RakuAstFieldValue, RakuAstNode};
use super::{Scopes, external, leaf, type_node_name};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;
use crate::symbol::Symbol;

/// The attribute of a declaration object that holds the declaring node.
pub const DECLARED_BY: &str = "__declared_by";

/// The attribute of a package declaration that holds the package's full name,
/// where it is not the name the scope knows it by.
pub const FULL_NAME: &str = "__full_name";

const ENUM_VALUE: &str = "RakuAST::VarDeclaration::Implicit::EnumValue";

/// A declaration object of `class`, with rakudo's `name` and `lexical-name`.
// Cost: O(k), k = length of the name.
pub(super) fn implicit(class: &str, name: &str) -> Option<Item> {
    Item::make_instance(
        Symbol::intern(class),
        vec![
            ("lexical-name".to_string(), Item::str_from(name)),
            ("name".to_string(), Item::str_from(name)),
        ],
    )
}

/// A declaration object of `class` whose value `declaration` makes.
// Cost: O(k), k = length of the name.
pub(super) fn declared_by(class: &str, name: &str, declaration: &Item) -> Option<Item> {
    let mut attributes = vec![
        ("lexical-name".to_string(), Item::str_from(name)),
        (DECLARED_BY.to_string(), declaration.clone()),
    ];
    if class == ENUM_VALUE {
        attributes.push(("name".to_string(), Item::str_from(name)));
    }
    Item::make_instance(Symbol::intern(class), attributes)
}

/// The declaration of the package `full` as `name` in its scope.
// Cost: O(k), k = length of the names.
pub(super) fn lexical_package(name: &str, full: &str) -> Option<Item> {
    let mut attributes = vec![("lexical-name".to_string(), Item::str_from(name))];
    if name != full {
        attributes.push((FULL_NAME.to_string(), Item::str_from(full)));
    }
    Item::make_instance(
        Symbol::intern("RakuAST::Declaration::LexicalPackage"),
        attributes,
    )
}

/// The stand-in for the value `declaration` gives `name`.
// Cost: O(k), k = length of the name.
pub(super) fn value_of(name: &str, declaration: &Item) -> Option<Item> {
    declared_by(ENUM_VALUE, name, declaration)
}

/// The declaration of `name` as a member of the enum `declaration` makes in
/// `scope`.
// Cost: O(k), k = length of the names.
fn enum_member(name: &str, declaration: &Item, scope: &str) -> Option<Item> {
    Item::make_instance(
        Symbol::intern(ENUM_VALUE),
        vec![
            ("lexical-name".to_string(), Item::str_from(name)),
            (DECLARED_BY.to_string(), declaration.clone()),
            ("name".to_string(), Item::str_from(name)),
            ("scope".to_string(), Item::str_from(scope)),
        ],
    )
}

/// [`value_of`] for the type the `enum` or `subset` `held` declares in
/// `package`: a subset is called by its full name, an enum is not.
// Cost: O(k), k = length of the names.
pub(super) fn type_value(
    name: &str,
    package: &str,
    declaration: &Item,
    held: &RakuAstNode,
) -> Option<Item> {
    if held.class != C::TypeSubset || package.is_empty() {
        return value_of(name, declaration);
    }
    let full = format!("{package}::{name}");
    let mut subset = RakuAstNode::clone(held);
    let field = subset.fields.iter_mut().find(|f| f.name == Some("name"))?;
    field.value = RakuAstFieldValue::Node(Item::rakuast(Box::new(
        super::super::name_parts::qualified_name(&full),
    )));
    value_of(&full, &Item::rakuast(Box::new(subset)))
}

/// The members of the enum `held`, where they can be read off its body: not
/// those of one that has to run (`(a => 1, slip <b>)`).
// Cost: O(v), v = members written.
pub(super) fn enum_members(held: &RakuAstNode) -> Vec<String> {
    match super::super::enum_term::lower_enum_term(&NameScope::default(), held) {
        Ok((members, form)) if !matches!(form, crate::ast::EnumVariantForm::Computed) => {
            members.into_iter().map(|(member, _)| member).collect()
        }
        _ => Vec::new(),
    }
}

/// `$_`, `$/` or `$!` outside a method; `str_ast`: in a
/// tree `Str.AST` hands out.
// Cost: O(1).
pub(super) fn special_variable(name: &str, str_ast: bool) -> Option<Item> {
    match name {
        _ if !str_ast => implicit("RakuAST::VarDeclaration::Implicit::Special", name),
        "$_" => implicit("RakuAST::VarDeclaration::Implicit::BlockTopic", name),
        "$/" => implicit("RakuAST::VarDeclaration::Implicit::Outer", name),
        _ => external("RakuAST::Declaration::External", name),
    }
}

/// The special variables of the method whose scope was just opened.
// Cost: O(1).
pub(super) fn declare_method_specials(scopes: &mut Scopes) {
    for name in ["$_", "$/", "$!"] {
        if let Some(special) = implicit("RakuAST::VarDeclaration::Implicit::Special", name) {
            scopes.declare(name.to_string(), special);
        }
    }
}

/// The names `enum` or `subset` declares in its scope (see [`enum_members`]).
// Cost: O(v), v = enum members written.
pub(super) fn declare_enum_or_subset(child: &Item, held: &RakuAstNode, scopes: &mut Scopes) {
    let name = type_node_name(held).filter(|name| !name.is_empty());
    let scope = leaf(held, "scope").unwrap_or_else(|| "our".to_string());
    if let Some(name) = &name
        && let Some(value) = type_value(name, &scopes.packages.join("::"), child, held)
    {
        scopes.declare(name.clone(), constant(name, &scope, value));
    }
    if held.class != C::TypeEnum {
        return;
    }
    for member in enum_members(held) {
        let Some(value) = value_of(&member, child) else {
            continue;
        };
        if let Some(name) = &name {
            let qualified = format!("{name}::{member}");
            scopes.declare(qualified, resolved_constant(value));
        }
        if let Some(declaration) = enum_member(&member, child, &scope) {
            scopes.declare(member, declaration);
        }
    }
}

// Cost: O(1).
fn constant(name: &str, scope: &str, value: Item) -> Item {
    let field = |name, item| RakuAstField {
        name: Some(name),
        value: RakuAstFieldValue::Node(item),
    };
    node(
        C::VarDeclarationImplicitConstant,
        vec![
            field("scope", Item::str_from(scope)),
            field("name", Item::str_from(name)),
            field("value", value),
        ],
    )
}

// Cost: O(1).
pub(super) fn resolved_constant(value: Item) -> Item {
    node(
        C::DeclarationResolvedConstant,
        vec![RakuAstField {
            name: Some("compile-time-value"),
            value: RakuAstFieldValue::Node(value),
        }],
    )
}

// Cost: O(1).
fn node(class: C, fields: Vec<RakuAstField>) -> Item {
    Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class,
        fields,
    }))
}

/// The routine `name` (`&ok`) no scope of the tree declares: `Str.AST` finds it
/// in the calling scope (not a qualified `M::f`), a unit among its imports.
// Cost: O(k), k = length of the name.
pub(super) fn imported_routine(name: &str, scopes: &Scopes) -> Option<Item> {
    if scopes.keep_shape {
        (!crate::qualified::is_qualified_str(name))
            .then(|| external("RakuAST::Declaration::External", name))
            .flatten()
    } else {
        external("RakuAST::Declaration::Import", name)
    }
}

/// Whether the operator routine `name` (`infix:<zz>`) is one the calling scope
/// declares under a name the language has no operator of.
// Cost: O(k), k = length of the name.
pub(super) fn user_operator(name: &str, scopes: &Scopes) -> bool {
    let builtin = crate::op_prec::split_op_name(name)
        .is_none_or(|(category, symbol)| crate::op_prec::builtin(category, symbol).is_some());
    !builtin && !crate::builtin_functions::is_builtin_function(name) && (scopes.imported)(name)
}

/// The variable or term `name` of the calling scope.
// Cost: one probe of the calling scope.
pub(super) fn outer_name(name: &str, scopes: &Scopes) -> Option<Item> {
    if !(scopes.outer)(name) {
        return None;
    }
    if crate::qualified::is_qualified_str(name) {
        return outer_type(name);
    }
    external("RakuAST::Declaration::External", name)
}

/// The package `package` whose stash a name asks for (`C::`, `C::D::`).
// Cost: O(d), d = scope depth, plus the probes of `outer_name`.
pub(super) fn stash_owner(package: &str, scopes: &Scopes) -> Option<Item> {
    if let Some(declared) = scopes.find(package) {
        return Some(declared.clone());
    }
    if let Some(member) = super::installed::find(package, scopes) {
        return Some(member);
    }
    if crate::core_type_names::contains(package) {
        return external("RakuAST::Declaration::External::Setting", package);
    }
    outer_name(package, scopes)
}

/// The type `name` of the calling scope.
// Cost: O(k), k = length of the name.
pub(super) fn outer_type(name: &str) -> Option<Item> {
    let constant = external("RakuAST::Declaration::External::Constant", name)?;
    Some(if crate::qualified::is_qualified_str(name) {
        resolved_constant(constant)
    } else {
        constant
    })
}

/// The tree that runs `declaration` and answers what it declares as `name`
/// (`E`, `&ok`).
// Cost: O(1).
pub fn declared_lookup(declaration: &Item, name: &str) -> Item {
    let lookup = if name.starts_with('&') {
        node(
            C::VarLexical,
            vec![RakuAstField {
                name: None,
                value: RakuAstFieldValue::Node(Item::str_from(name)),
            }],
        )
    } else {
        let mut term = super::super::bareword::simple_type_node(name);
        term.class = C::TermName;
        Item::rakuast(Box::new(term))
    };
    let is_statement = matches!(declaration.view(), ItemView::RakuAst(held)
        if held.class == C::StatementUse);
    let first = if is_statement {
        declaration.clone()
    } else {
        super::super::as_statement(declaration)
    };
    node(
        C::StatementList,
        [first, super::super::as_statement(&lookup)]
            .into_iter()
            .map(|statement| RakuAstField {
                name: None,
                value: RakuAstFieldValue::Node(statement),
            })
            .collect(),
    )
}
