//! The nodes Rakudo's `visit-children` shows that the source never wrote.
//!
//! A `Method`'s `Signature` carries two parameters of its own: a leading
//! invocant, typed by the enclosing package (`Parameter(Type::Simple(Name))`,
//! a bare `Parameter` outside a package), unless the written signature opens
//! with an invocant of its own (`Int:D: $x`, `$self: $x`); and a trailing
//! `%_` (`Parameter(ParameterTarget::Var(VarDeclaration::Simple))`), unless
//! the written signature already collects named arguments (`*%h`, `|c`). A
//! method without a written signature gets a whole one. None of these has an
//! origin, and none is part of the node's fields: its constructor form,
//! equality and `EVAL` round trip stay what the source wrote.
//!
//! A `Var::Attribute::Public` (`$.n`) visits its expansion,
//! `self.n.item` (`.list` for `@`, `.hash` for `%`), also without origins.

use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};

fn node(class: RakuAstClass, fields: Vec<RakuAstField>) -> Item {
    Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class,
        fields,
    }))
}

fn field(name: Option<&'static str>, value: Item) -> RakuAstField {
    RakuAstField {
        name,
        value: RakuAstFieldValue::Node(value),
    }
}

/// Whether the written parameter `param` is the signature's own invocant.
// Cost: O(f), f = fields of `param`.
fn is_invocant(param: &Item) -> bool {
    matches!(param.view(), ItemView::RakuAst(p)
        if p.fields.iter().any(|f| f.name == Some("invocant")
            && matches!(&f.value, RakuAstFieldValue::Node(v) if v.truthy())))
}

/// Whether the written parameter `param` takes the named arguments `%_` would
/// (a slurpy hash, a capture).
// Cost: O(f), f = fields of `param`.
fn collects_named(param: &Item) -> bool {
    let ItemView::RakuAst(p) = param.view() else {
        return false;
    };
    p.fields.iter().any(|f| {
        f.name == Some("slurpy")
            && matches!(&f.value, RakuAstFieldValue::Node(marker)
                if super::slurpy_marker_class(marker) == Some(RakuAstClass::ParameterSlurpyCapture))
    }) || p.fields.iter().any(|f| {
        f.name == Some("slurpy")
            && p.fields.iter().any(|t| {
                t.name == Some("target")
                    && matches!(&t.value, RakuAstFieldValue::Node(target)
                        if matches!(target.view(), ItemView::RakuAst(t)
                            if t.fields.iter().any(|n| n.name == Some("name")
                                && matches!(&n.value, RakuAstFieldValue::Node(v)
                                    if v.as_str().is_some_and(|s| s.starts_with('%'))))))
            })
    })
}

/// The `Type::Simple` an implicit invocant is typed by: `package`, the
/// enclosing package's full name (`$?CLASS` in a role). In a tree the resolver
/// walked (`resolved`, `$*CU`), it carries the resolution rakudo gives it: a
/// role's `Type::Capture`, a qualified name's package constant
/// (`VarDeclaration::Implicit::Constant`), else the lexical package (#18107).
// Cost: O(|package|).
fn invocant_type(package: &str, resolved: bool) -> Item {
    let name = || Item::rakuast(Box::new(super::view::name_from_identifier(package)));
    let mut type_node = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::TypeSimple,
        fields: vec![field(None, name())],
    };
    if resolved {
        type_node.origin.2 = if package == "$?CLASS" {
            Some(generic_class())
        } else if crate::qualified::is_qualified_str(package) {
            Some(node(
                RakuAstClass::VarDeclarationImplicitConstant,
                vec![
                    field(Some("name"), Item::str_from(package)),
                    field(
                        Some("value"),
                        Item::package(crate::symbol::Symbol::intern(package)),
                    ),
                ],
            ))
        } else {
            super::resolve::external("RakuAST::Declaration::LexicalPackage", package)
        };
    }
    Item::rakuast(Box::new(type_node))
}

/// The `Type::Capture` of `$?CLASS` in a role: the class it is composed into.
// Cost: O(1).
pub(super) fn generic_class() -> Item {
    let name = Item::rakuast(Box::new(super::view::name_from_identifier("$?CLASS")));
    node(RakuAstClass::TypeCapture, vec![field(None, name)])
}

/// The `Signature` a `Method` / `Submethod` visits: the written one (or an
/// empty one) with the implicit parameters added.
// Cost: O(p), p = written parameters.
fn method_signature(method: &RakuAstNode) -> Item {
    let written = method.fields.iter().find_map(|f| match &f.value {
        RakuAstFieldValue::Node(v) if f.name == Some("signature") => match v.view() {
            ItemView::RakuAst(sig) => Some(sig.clone()),
            _ => None,
        },
        _ => None,
    });
    // An empty `()` keeps the origin the parse recorded for it.
    let mut signature = written.unwrap_or_else(|| RakuAstNode {
        origin: match super::empty_fields::empty_node(method, "signature", RakuAstClass::Signature)
            .view()
        {
            ItemView::RakuAst(empty) => empty.origin.clone(),
            _ => Default::default(),
        },
        class: RakuAstClass::Signature,
        fields: Vec::new(),
    });
    let mut parameters = signature
        .fields
        .iter()
        .find_map(|f| match &f.value {
            RakuAstFieldValue::List(items) if f.name == Some("parameters") => Some(items.clone()),
            _ => None,
        })
        .unwrap_or_default();
    if !parameters.first().is_some_and(is_invocant) {
        let fields = match method.origin.3.as_deref() {
            Some(package) => vec![field(
                Some("type"),
                invocant_type(package, method.origin.2.is_some()),
            )],
            None => Vec::new(),
        };
        parameters.insert(0, node(RakuAstClass::Parameter, fields));
    }
    if !parameters.iter().any(collects_named) {
        let target = node(
            RakuAstClass::ParameterTargetVar,
            vec![field(Some("name"), Item::str_from("%_"))],
        );
        parameters.push(node(
            RakuAstClass::Parameter,
            vec![field(Some("target"), target)],
        ));
    }
    signature.fields.retain(|f| f.name != Some("parameters"));
    signature.fields.insert(
        0,
        RakuAstField {
            name: Some("parameters"),
            value: RakuAstFieldValue::List(parameters),
        },
    );
    Item::rakuast(Box::new(signature))
}

/// `method` with its `Signature` field filled in as `visit-children` shows it,
/// in field order (after the name, ahead of the traits and the body).
// Cost: O(f + p), f = fields of `method`, p = written parameters.
pub fn method_with_signature(method: &RakuAstNode) -> Option<RakuAstNode> {
    // A regex declaration is a method too (`my regex r { }`, `token t { }`).
    if !matches!(
        method.class,
        RakuAstClass::Method
            | RakuAstClass::Submethod
            | RakuAstClass::MethodInitializer
            | RakuAstClass::MethodClassAccessor
            | RakuAstClass::RegexDeclaration
            | RakuAstClass::TokenDeclaration
            | RakuAstClass::RuleDeclaration
    ) {
        return None;
    }
    let signature = method_signature(method);
    let mut out = method.clone();
    match out.fields.iter().position(|f| f.name == Some("signature")) {
        Some(at) => out.fields[at].value = RakuAstFieldValue::Node(signature),
        None => {
            let at = out
                .fields
                .iter()
                .position(|f| f.name == Some("name"))
                .map_or(0, |i| i + 1);
            out.fields.insert(at, field(Some("signature"), signature));
        }
    }
    Some(out)
}

/// The expansion a `Var::Attribute::Public` visits, `None` for one written
/// with arguments (`$.n(1)`).
// Cost: O(f), f = fields of `var`.
pub fn public_attribute_expansion(var: &RakuAstNode) -> Option<Item> {
    if var.class != RakuAstClass::VarAttributePublic
        || var.fields.iter().any(|f| f.name == Some("args"))
    {
        return None;
    }
    let spelling = var.fields.iter().find_map(|f| match &f.value {
        RakuAstFieldValue::Node(v) if f.name == Some("name") => v.as_str().map(str::to_string),
        _ => None,
    })?;
    let sigil = spelling.chars().next()?;
    let attribute = spelling.split_once('.')?.1;
    let coercion = match sigil {
        '@' => "list",
        '%' => "hash",
        _ => "item",
    };
    let call = |name: &str| {
        node(
            RakuAstClass::CallMethod,
            vec![field(
                Some("name"),
                Item::rakuast(Box::new(super::view::name_from_identifier(name))),
            )],
        )
    };
    let accessor = node(
        RakuAstClass::ApplyPostfix,
        vec![
            field(Some("operand"), node(RakuAstClass::TermSelf, Vec::new())),
            field(Some("postfix"), call(attribute)),
        ],
    );
    Some(node(
        RakuAstClass::ApplyPostfix,
        vec![
            field(Some("operand"), accessor),
            field(Some("postfix"), call(coercion)),
        ],
    ))
}

/// `body` converted as the body of the package `name` (`None`: a grammar,
/// whose methods have a bare invocant parameter), so a method inside it
/// records the package its implicit invocant is typed by.
// Cost: O(n), n = size of the body.
pub(super) fn pkg(
    names: &crate::scope::NameScope,
    name: Option<crate::symbol::Symbol>,
    body: &[crate::ast::Stmt],
) -> Result<RakuAstNode, ParseFailure> {
    let _package = crate::scope::PackageGuard::enter(names, name.map(|n| n.resolve().to_string()));
    super::view::block_node(names, body)
}

/// `role P[$x] { }` / `role P { }`: a role's signature visits, ahead of the written
/// parameters, the implicit one capturing the class it is composed into
/// (`Parameter(type-captures => ($?CLASS, ::?CLASS))`), which the source
/// never wrote and so has no origin. `None` for any other node.
// Cost: O(f + p), f = fields of `body`, p = written parameters.
pub fn role_body_with_signature(body: &RakuAstNode) -> Option<RakuAstNode> {
    if body.class != RakuAstClass::RoleBody {
        return None;
    }
    let at = body
        .fields
        .iter()
        .position(|f| matches!(f.name, Some("parameterization" | "signature")))?;
    let RakuAstFieldValue::Node(signature) = &body.fields[at].value else {
        return None;
    };
    let ItemView::RakuAst(signature) = signature.view() else {
        return None;
    };
    let capture = |name: &str| {
        node(
            RakuAstClass::TypeCapture,
            vec![field(
                None,
                Item::rakuast(Box::new(super::view::name_from_identifier(name))),
            )],
        )
    };
    let implicit = node(
        RakuAstClass::Parameter,
        vec![RakuAstField {
            name: Some("type-captures"),
            value: RakuAstFieldValue::List(vec![capture("$?CLASS"), capture("::?CLASS")]),
        }],
    );
    let mut signature = signature.clone();
    match signature
        .fields
        .iter_mut()
        .find(|f| f.name == Some("parameters"))
    {
        Some(RakuAstField {
            value: RakuAstFieldValue::List(params),
            ..
        }) => params.insert(0, implicit),
        _ => signature.fields.insert(
            0,
            RakuAstField {
                name: Some("parameters"),
                value: RakuAstFieldValue::List(vec![implicit]),
            },
        ),
    }
    let mut out = body.clone();
    out.fields[at].value = RakuAstFieldValue::Node(Item::rakuast(Box::new(signature)));
    Some(out)
}
