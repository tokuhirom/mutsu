//! Regex declaration nodes and their parser-owned reflection provenance.
use super::view::{leaf_field, name_from_identifier, node_field, regex_node, signature};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, ParamDef, Stmt};
use crate::rakuast::Item;
use crate::regex_tree::RegexTree;
use crate::scope::NameScope;

/// `[my|our] token NAME(SIG) { … }`: scope precedes the method-style signature
/// and body; the default `has` scope is omitted.
// Cost: O(r + p), r = size of the regex, p = size of the parameters.
pub(super) fn view_node(
    names: &NameScope,
    class: RakuAstClass,
    name: &str,
    tree: &RegexTree,
    placement: (Option<&str>, Option<&str>),
    param_defs: &[ParamDef],
    traits: Vec<Item>,
) -> Result<RakuAstNode, ParseFailure> {
    let _underscore_scope = super::underscore_bindings::Scope::parameters(param_defs);
    with_body(
        names,
        class,
        Some(name),
        placement,
        param_defs,
        regex_node(names, &tree.body)?,
        traits,
    )
}

/// The `is` traits of a named regex. The parser keeps its own traits apart from
/// `is export`, and an argument by its value, so an `is export` renders last and
/// `is foo<x>` renders as `is foo("x")`.
// Cost: O(t + a), t = traits and tags, a = size of the arguments.
pub(super) fn view_traits(
    names: &NameScope,
    custom: &[(String, Option<Expr>)],
    is_export: bool,
    export_tags: &[String],
) -> Result<Vec<Item>, ParseFailure> {
    use crate::ast::routine_trait::{RoutineTrait, TraitArgument};
    let mut traits = Vec::with_capacity(custom.len() + 1);
    for (name, argument) in custom.iter().filter(|(name, _)| !name.starts_with("__")) {
        let (name, argument) = match super::routine_traits::deprecated_message(name) {
            Some(message) if !message.is_empty() => (
                "DEPRECATED",
                Some(Expr::Literal(crate::ast::Literal::str(message.to_string()))),
            ),
            Some(_) => ("DEPRECATED", argument.clone()),
            None => (name.as_str(), argument.clone()),
        };
        let written = RoutineTrait::Is {
            name: name.to_string(),
            argument: argument.map(TraitArgument::Parentheses),
        };
        let node = super::routine_source::trait_node(names, &written)?;
        traits.push(Item::rakuast(Box::new(node)));
    }
    traits.extend(super::package_header::export_trait_value(
        is_export || !export_tags.is_empty(),
        export_tags,
    ));
    Ok(traits)
}

/// The traits of a declaration node whose `is export` is already taken off, as
/// the parser keeps them.
// Cost: O(t + a), t = traits, a = size of the arguments.
pub(super) fn lower_traits(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Vec<(String, Option<Expr>)>, ParseFailure> {
    let unsupported = || super::lower::unsupported(node);
    let Some(field) = node.fields.iter().find(|f| f.name == Some("traits")) else {
        return Ok(Vec::new());
    };
    let RakuAstFieldValue::List(items) = &field.value else {
        return Err(unsupported());
    };
    items
        .iter()
        .map(|item| match item.view() {
            crate::rakuast::ItemView::RakuAst(t) if t.class == RakuAstClass::TraitIs => {
                super::routine_traits::lower_custom(names, node, t)?.ok_or_else(unsupported)
            }
            _ => Err(unsupported()),
        })
        .collect()
}

/// [`view_node`] over an already converted body (the `{*}` of a proto).
// Cost: O(p), p = size of the parameters.
pub fn with_body(
    names: &NameScope,
    class: RakuAstClass,
    name: Option<&str>,
    placement: (Option<&str>, Option<&str>),
    param_defs: &[ParamDef],
    body: RakuAstNode,
    traits: Vec<Item>,
) -> Result<RakuAstNode, ParseFailure> {
    let (scope, multiness) = placement;
    let mut fields = Vec::with_capacity(6);
    if let Some(scope) = scope {
        fields.push(leaf_field(Some("scope"), Item::str_from(scope)));
    }
    if let Some(multiness) = multiness {
        fields.push(leaf_field(Some("multiness"), Item::str_from(multiness)));
    }
    if let Some(name) = name {
        fields.push(node_field(Some("name"), name_from_identifier(name)));
    }
    if !param_defs.is_empty() {
        fields.push(node_field(
            Some("signature"),
            signature(names, param_defs, true, None)?,
        ));
    }
    if !traits.is_empty() {
        fields.push(RakuAstField {
            name: Some("traits"),
            value: RakuAstFieldValue::List(traits),
        });
    }
    fields.push(node_field(Some("body"), body));
    Ok(RakuAstNode {
        origin: Default::default(),
        class,
        fields,
    })
}

const SOURCE: &str = "declaration-source";

/// Declaration reflection refers to the parsed source even after public AST
/// edits; execution always uses the current lowered tree (Rakudo oracle).
// Cost: O(s), s = declaration source length.
pub(super) fn retain_source(node: &mut RakuAstNode, body: &[Stmt]) {
    if let [Stmt::Expr(Expr::Literal(value))] = body {
        retain_value_source(node, &Item::from(value.clone()));
    }
}

// Cost: O(s), s = declaration source length.
pub fn retain_value_source(node: &mut RakuAstNode, value: &Item) {
    if let Some(source) = value
        .as_lit()
        .and_then(crate::ast::Literal::regex_declared_source)
    {
        node.fields
            .push(leaf_field(Some(SOURCE), Item::str(source.to_string())));
    }
}

// Cost: O(1).
pub(super) fn is_source_field(field: &RakuAstField) -> bool {
    field.name == Some(SOURCE)
}

/// Retain only reflection provenance; never parse or execute it again.
// Cost: O(f + s), f = field count, s = source length.
pub(super) fn restore_source(
    node: &RakuAstNode,
    value: crate::ast::regex_lit::RegexLit,
) -> Result<crate::ast::regex_lit::RegexLit, ParseFailure> {
    if !node.fields.iter().any(is_source_field) {
        return Ok(value);
    }
    let source = super::lower::leaf_str(node, SOURCE)?;
    Ok(value.with_declared_source(&source))
}

/// Refuse a declaration whose parameter names came without their definitions.
// Cost: O(1).
pub(super) fn check_params(params: &[String], defs: &[ParamDef]) -> Result<(), ParseFailure> {
    if params.len() == defs.len() {
        return Ok(());
    }
    Err(super::view::unsupported(
        "regex declaration with an unnamed parameter list",
    ))
}

/// The `scope` a `token`/`regex`/`rule` declaration was written with: `my`,
/// `our` or none.
// Cost: O(1).
pub(super) fn scope(is_my: bool, is_our: bool) -> Result<Option<&'static str>, ParseFailure> {
    match (is_my, is_our) {
        (false, false) => Ok(None),
        (true, false) => Ok(Some("my")),
        (false, true) => Ok(Some("our")),
        (true, true) => Err(super::view::unsupported(
            "regex declaration both `my` and `our`",
        )),
    }
}

/// A literal value's node without the object model (the parser used as a
/// library): `regex { }` / `token { }` / `rule { }` as a term, whose
/// declarator's tree is on the literal the parser built. Any other literal is
/// unsupported there.
// Cost: O(n), n = size of the regex tree.
pub(super) fn anon_term(
    names: &NameScope,
    lit: &crate::ast::Literal,
) -> Result<RakuAstNode, ParseFailure> {
    use crate::ast::regex_lit::RegexLitKind;
    use crate::regex_tree::RegexDeclKind;
    let unsupported = || super::view::unsupported("literal value");
    let regex = lit.as_regex().ok_or_else(unsupported)?;
    let RegexLitKind::Code { signature } = regex.kind() else {
        return Err(unsupported());
    };
    let tree = regex.source_tree().ok_or_else(unsupported)?;
    let class = match tree.declaration_kind.ok_or_else(unsupported)? {
        RegexDeclKind::Token => RakuAstClass::TokenDeclaration,
        RegexDeclKind::Rule => RakuAstClass::RuleDeclaration,
        _ => RakuAstClass::RegexDeclaration,
    };
    let params = signature.as_deref().cloned().unwrap_or_default();
    let body = regex_node(names, &tree.body)?;
    let mut declaration = with_body(names, class, None, (None, None), &params, body, Vec::new())?;
    retain_value_source(&mut declaration, &Item::Lit(lit.clone()));
    Ok(declaration)
}
