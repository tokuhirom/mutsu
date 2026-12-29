//! The traits of a `Parameter` (`$x is copy`, `$x will complain { … }`).

use super::view::{name_from_identifier, node_field};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, ParamDef};
use crate::rakuast::Item;
use crate::scope::NameScope;

/// Render the `traits` field shared by ordinary and anonymous destructuring
/// parameters.
// Cost: O(n), n = nodes of the traits.
pub(super) fn parameter_traits(
    names: &NameScope,
    pd: &ParamDef,
) -> Result<Option<RakuAstField>, ParseFailure> {
    let traits: Vec<&str> = pd.traits.iter().map(String::as_str).collect();
    if traits.is_empty() {
        return Ok(None);
    }
    let values = traits
        .iter()
        .map(|t| {
            if let Some(phase) = crate::ast::routine_trait::will_phase(t)
                && let Some((_, block)) = pd.trait_args.iter().find(|(name, _)| name == t)
            {
                let node = super::will_trait::will_node(names, phase, Some(block))?;
                return Ok(Item::rakuast(Box::new(node)));
            }
            if let Some(role) = crate::ast::routine_trait::does_type(t) {
                let node = super::routine_traits::does_node(names, role)?;
                return Ok(Item::rakuast(Box::new(node)));
            }
            let mut fields = vec![node_field(Some("name"), name_from_identifier(t))];
            if let Some((_, argument)) = pd.trait_args.iter().find(|(name, _)| name == t) {
                fields.push(node_field(
                    Some("argument"),
                    parameter_trait_argument(names, argument)?,
                ));
            }
            Ok(Item::rakuast(Box::new(RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::TraitIs,
                fields,
            })))
        })
        .collect::<Result<Vec<_>, ParseFailure>>()?;
    Ok(Some(RakuAstField {
        name: Some("traits"),
        value: RakuAstFieldValue::List(values),
    }))
}

/// The built-in parameter traits that take no argument.
// Cost: O(1).
fn is_parameter_is_trait(name: &str) -> bool {
    matches!(name, "copy" | "rw" | "raw" | "readonly")
}

/// Whether `name` is a trait the view renders on a parameter: a builtin
/// one, or a plain user-level name (`is marked`, `is option<!>`); the parser's
/// internal markers (`__...`) and qualified names are not.
// Cost: O(n), n = length of the name.
pub(super) fn is_parameter_trait_name(name: &str) -> bool {
    is_parameter_is_trait(name)
        || crate::ast::routine_trait::will_phase(name).is_some()
        || crate::ast::routine_trait::does_type(name).is_some()
        || (!name.starts_with("__")
            && !name.is_empty()
            && name
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-'))
}

/// The `(ARGS)` argument of a custom parameter trait, a list as one comma list.
// Cost: O(n), n = nodes of the argument.
fn parameter_trait_argument(
    names: &NameScope,
    argument: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    match argument {
        Expr::Grouped(inner) if matches!(**inner, Expr::ArrayLiteral(_)) => {
            super::attribute::paren_argument(names, inner)
        }
        other => super::attribute::paren_argument(names, other),
    }
}
