//! The header of a `class` / `grammar` / `module` / `package` in RakuAST,
//! measured on rakudo 2026.09: the adverbs of the name and `is export`.
//!
//! `class A:ver<1.0>:auth<me> is export { }` is a `Class` whose `name` is
//! `Name.from-identifier("A", colonpairs => (ColonPair::Value(key => "ver",
//! value => QuotedString(<words val>, "1.0")), ...))` and whose `traits` hold
//! `Trait::Is(name => export)` (with `argument => (:tag, ...)` for tags); the
//! parser instead wraps the declaration in meta setters and an export
//! registration (`ast::package_header`). [`apply`] turns the parser's header
//! into those fields, [`strip`] takes them off a node again for the lowering.

use super::lower::{list_field, named_child};
use super::routine_traits::{IsTraits, export_argument, trait_is};
use super::view::{leaf_field, node_field, unsupported};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::package_header::Header;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{AugmentKind, Expr};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

pub(super) fn words_value(text: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::QuotedString,
        fields: vec![
            RakuAstField {
                name: Some("processors"),
                value: RakuAstFieldValue::List(vec![
                    Item::str_from("words"),
                    Item::str_from("val"),
                ]),
            },
            RakuAstField {
                name: Some("segments"),
                value: RakuAstFieldValue::List(vec![Item::rakuast(Box::new(RakuAstNode {
                    origin: Default::default(),
                    class: RakuAstClass::StrLiteral,
                    fields: vec![leaf_field(None, Item::str(text.to_string()))],
                }))]),
            },
        ],
    }
}

/// The header's fields added to the declaration expression `node`.
// Cost: O(n), n = size of the adverbs and the node's field list.
pub(super) fn apply(
    names: &NameScope,
    node: &RakuAstNode,
    header: &Header,
) -> Result<RakuAstNode, ParseFailure> {
    let mut node = node.clone();
    if !header.adverbs.is_empty() {
        let field = node
            .fields
            .iter_mut()
            .find(|f| f.name == Some("name"))
            .ok_or_else(|| unsupported("a declaration with adverbs but no name"))?;
        let RakuAstFieldValue::Node(name) = &field.value else {
            return Err(unsupported("declaration name"));
        };
        let ItemView::RakuAst(name) = name.view() else {
            return Err(unsupported("declaration name"));
        };
        if name.fields.iter().any(|f| f.name == Some("colonpairs")) {
            return Err(unsupported("a name that already has colonpairs"));
        }
        let mut name = name.clone();
        let mut pairs = Vec::new();
        for (key, value) in &header.adverbs {
            let value = match value {
                // Keep the parser's compact representation for angle words:
                // `:ver<1.2>` is a words quote in Rakudo's RakuAST.
                Expr::Literal(value) if let crate::ast::LitView::Str(text) = value.view() => {
                    node_field(Some("value"), words_value(text))
                }
                value => node_field(Some("value"), super::view::view_expr(names, value)?),
            };
            pairs.push(Item::rakuast(Box::new(RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::ColonPairValue,
                fields: vec![leaf_field(Some("key"), Item::str(key.clone())), value],
            })));
        }
        name.fields.push(RakuAstField {
            name: Some("colonpairs"),
            value: RakuAstFieldValue::List(pairs),
        });
        *field = node_field(Some("name"), name);
    }
    if let Some(tags) = &header.export_tags
        && !super::package_traits::has_export(&node)
    {
        let export = Item::rakuast(Box::new(trait_is("export", export_argument(tags))));
        match node.fields.iter_mut().find(|f| f.name == Some("traits")) {
            Some(field) => {
                let RakuAstFieldValue::List(list) = &mut field.value else {
                    return Err(unsupported("declaration traits"));
                };
                list.push(export);
            }
            None => {
                let at = node
                    .fields
                    .iter()
                    .position(|f| matches!(f.name, Some("body" | "term")))
                    .unwrap_or(node.fields.len());
                node.fields.insert(
                    at,
                    RakuAstField {
                        name: Some("traits"),
                        value: RakuAstFieldValue::List(vec![export]),
                    },
                );
            }
        }
    }
    Ok(node)
}

/// `node` without the adverbs and the `is export` it carries, and what they
/// said.
// Cost: O(n), n = size of the node's field list and traits.
pub(super) fn strip(
    names: &NameScope,
    node: &RakuAstNode,
    strip_export: bool,
) -> Result<(RakuAstNode, Header), ParseFailure> {
    let mut header = Header::default();
    let mut stripped = node.clone();
    // The adverbs of the name. A regex declaration has none: every colonpair of
    // `token alt:x { }` is part of the name `alt:x`, as `name_shape` reads it.
    let is_regex = matches!(
        node.class,
        RakuAstClass::RegexDeclaration
            | RakuAstClass::TokenDeclaration
            | RakuAstClass::RuleDeclaration
    );
    if !is_regex
        && let Some(field) = stripped.fields.iter_mut().find(|f| f.name == Some("name"))
        && let RakuAstFieldValue::Node(name) = &field.value
        && let ItemView::RakuAst(name) = name.view()
        && name.class == RakuAstClass::Name
        && name.fields.iter().any(|f| f.name == Some("colonpairs"))
    {
        // A `:sym` pair is part of the declared name (`token alt:sym<foo>`),
        // spelled back into the flat name by `name_shape`, not a header adverb.
        let mut kept_pairs = Vec::new();
        for pair_value in list_field(name, "colonpairs")? {
            let ItemView::RakuAst(pair) = pair_value.view() else {
                return Err(super::lower::unsupported(node));
            };
            if pair.class != RakuAstClass::ColonPairValue {
                return Err(super::lower::unsupported(node));
            }
            let key = super::lower::leaf_str(pair, "key")?;
            if key == "sym" {
                kept_pairs.push(pair_value.clone());
                continue;
            }
            let value = named_child(pair, "value")?;
            header
                .adverbs
                .push((key, super::lower::lower_expr(names, value)?));
        }
        let mut bare = name.clone();
        bare.fields.retain(|f| f.name != Some("colonpairs"));
        if !kept_pairs.is_empty() {
            bare.fields.push(RakuAstField {
                name: Some("colonpairs"),
                value: RakuAstFieldValue::List(kept_pairs),
            });
        }
        *field = node_field(Some("name"), bare);
    }
    // `is export`, which the parser keeps as a registration, not a trait.
    if strip_export
        && let Some(field) = stripped
            .fields
            .iter_mut()
            .find(|f| f.name == Some("traits"))
        && let RakuAstFieldValue::List(list) = &mut field.value
    {
        let mut kept = Vec::new();
        for item in list.iter() {
            let ItemView::RakuAst(item_node) = item.view() else {
                kept.push(item.clone());
                continue;
            };
            let mut flags = IsTraits::default();
            if item_node.class == RakuAstClass::TraitIs
                && item_node.fields.iter().any(|f| f.name == Some("name"))
                && flags.read(names, item_node)?
                && !flags.export_tags.is_empty()
            {
                header.export_tags = Some(flags.export_tags);
            } else {
                kept.push(item.clone());
            }
        }
        *list = kept;
    }
    stripped.fields.retain(|f| {
        !(f.name == Some("traits")
            && matches!(&f.value, RakuAstFieldValue::List(list) if list.is_empty()))
    });
    Ok((stripped, header))
}

/// Lower a package-like declaration node with `lower`, then put its header
/// back the way the parser spells it: the registration and meta setters around
/// the declaration, or, for a lexical class, the marker in its traits.
// Cost: O(n), n = size of the node.
pub(super) fn lower_with_header(
    names: &NameScope,
    node: &RakuAstNode,
    lower: impl FnOnce(&NameScope, &RakuAstNode) -> Result<crate::ast::Stmt, ParseFailure>,
) -> Result<crate::ast::Stmt, ParseFailure> {
    use crate::ast::Stmt;
    let (stripped, mut header) = strip(names, node, node.class != RakuAstClass::Role)?;
    let mut stmt = lower(names, &stripped)?;
    if super::routine_source::has_supersede(node) {
        match &mut stmt {
            Stmt::ClassDecl { marks, .. } => marks.declarator = Some("class".to_string()),
            Stmt::RoleDecl { marks, .. } => marks.declarator = Some("role".to_string()),
            _ => return Err(super::lower::unsupported(node)),
        }
    }
    if let Stmt::Package { body, .. } = &mut stmt {
        super::routine_source::retain(names, node, body)?;
    }
    let name = match &stmt {
        Stmt::ClassDecl { name, .. } | Stmt::Package { name, .. } | Stmt::RoleDecl { name, .. } => {
            name.resolve()
        }
        _ => return Err(super::lower::unsupported(node)),
    };
    if let Stmt::ClassDecl {
        is_lexical: true,
        export_tags,
        ..
    } = &mut stmt
    {
        *export_tags = header.export_tags.take();
    }
    if let Stmt::RoleDecl {
        is_lexical: true, ..
    } = &mut stmt
    {
        header.export_tags.take();
    }
    super::conditional_lower::lower_parsed(
        names,
        crate::ast::parsed::ParsedStmt::PackageHeader {
            decl: Box::new(stmt),
            name,
            header,
        },
    )
}

/// The `is export` trait node of an enum or subset that is exported, from its
/// recorded tags (bare `is export` is the `DEFAULT` tag).
// Cost: O(t), t = tags.
pub(super) fn export_trait_value(is_export: bool, export_tags: &[String]) -> Option<Item> {
    if !is_export {
        return None;
    }
    let tags: Vec<String> = if export_tags.is_empty() {
        vec!["DEFAULT".to_string()]
    } else {
        export_tags.to_vec()
    };
    Some(Item::rakuast(Box::new(trait_is(
        "export",
        export_argument(&tags),
    ))))
}

/// The `scope => "my"` leading field of a lexical enum or subset.
// Cost: O(1).
pub(super) fn my_scope_field(is_my: bool) -> Option<RakuAstField> {
    is_my.then(|| leaf_field(Some("scope"), Item::str_from("my")))
}

/// The scope and export a lowered enum or subset node says, with the node as
/// the lowering reads it: the `traits` of its `is export` taken off.
// Cost: O(n), n = size of the node's field list and traits.
pub(super) fn strip_scope_and_export(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(RakuAstNode, bool, bool, Vec<String>), ParseFailure> {
    let is_my = match node.fields.iter().find(|f| f.name == Some("scope")) {
        None => false,
        Some(_) => match super::lower::leaf_str(node, "scope")?.as_str() {
            "my" => true,
            "our" => false,
            _ => return Err(super::lower::unsupported(node)),
        },
    };
    let (stripped, header) = strip(names, node, true)?;
    let (is_export, tags) = match header.export_tags {
        None => (false, Vec::new()),
        // The parser keeps a bare `is export` as an empty tag list.
        Some(tags) if tags == ["DEFAULT"] => (true, Vec::new()),
        Some(tags) => (true, tags),
    };
    Ok((stripped, is_my, is_export, tags))
}

/// Adds the representation a package header names (`is repr('CStruct')`),
/// which stands between the name and the traits.
// Cost: O(n), n = length of the name.
pub(super) fn push_repr(fields: &mut Vec<RakuAstField>, repr: Option<&str>) {
    if let Some(repr) = repr {
        fields.push(super::view::leaf_field(Some("repr"), Item::str_from(repr)));
    }
}

/// The node class of `augment class C { }` and of its other declarators.
// Cost: O(1).
pub(super) fn augmented_class(kind: AugmentKind) -> RakuAstClass {
    match kind {
        AugmentKind::Class => RakuAstClass::Class,
        AugmentKind::Grammar => RakuAstClass::Grammar,
        AugmentKind::Role => RakuAstClass::Role,
        AugmentKind::Module => RakuAstClass::Module,
        AugmentKind::Package => RakuAstClass::Package,
    }
}

/// The declarator [`augmented_class`] answers `class` for.
// Cost: O(1).
pub(super) fn augment_kind(class: RakuAstClass) -> Option<AugmentKind> {
    AugmentKind::ALL
        .into_iter()
        .find(|kind| augmented_class(*kind) == class)
}
