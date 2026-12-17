//! Written control signatures and their shared parser expansions.

use super::lower::{name_for_unpack_params, signature_positional_params};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::ParamDef;
use crate::ast::parse_failure::ParseFailure;
use crate::scope::NameScope;

// Cost: O(1), bounded class names.
pub(super) fn constructor_schema(name: &str) -> Option<(RakuAstClass, &'static [&'static str])> {
    use RakuAstClass::*;
    let class = match name {
        "RakuAST::Statement::If" => StatementIf,
        "RakuAST::Statement::With" => StatementWith,
        "RakuAST::Statement::Unless" => StatementUnless,
        "RakuAST::Statement::Without" => StatementWithout,
        "RakuAST::Statement::Elsif" => StatementElsif,
        "RakuAST::Statement::Orwith" => StatementOrwith,
        "RakuAST::Statement::Loop::While" => StatementLoopWhile,
        "RakuAST::Statement::Loop::Until" => StatementLoopUntil,
        _ => return None,
    };
    Some((
        class,
        if matches!(
            class,
            StatementIf | StatementWith | StatementElsif | StatementOrwith
        ) {
            &["condition", "then"]
        } else {
            &["condition", "body"]
        },
    ))
}

// Cost: O(a + l), a = arguments, l = labels and continuation clauses.
pub(super) fn construct(
    name: &str,
    args: &[crate::value::Value],
) -> Option<Result<crate::value::Value, ParseFailure>> {
    use super::{RakuAstField, RakuAstFieldValue};
    use crate::value::Value;
    let (class, schema) = constructor_schema(name)?;
    Some((|| {
        let mut fields = Vec::new();
        for &field in schema {
            let value = super::named_arg(args, field).ok_or_else(|| {
                ParseFailure::new(format!("{name}.new requires a `{field}` argument"))
            })?;
            super::require_any_rakuast(&value, name, field)?;
            fields.push(RakuAstField {
                name: Some(field),
                value: RakuAstFieldValue::Node(value),
            });
        }
        let chain = matches!(
            class,
            RakuAstClass::StatementIf | RakuAstClass::StatementWith
        );
        if chain && let Some(value) = super::named_arg(args, "else") {
            super::require_any_rakuast(&value, name, "else")?;
            fields.push(RakuAstField {
                name: Some("else"),
                value: RakuAstFieldValue::Node(value),
            });
        }
        for field in ["labels", "elsifs"] {
            if field == "elsifs" && !chain {
                continue;
            }
            if let Some(value) = super::named_arg(args, field) {
                let items = value.as_list_items().ok_or_else(|| {
                    ParseFailure::new(format!("{name}.new expects a list for `{field}`"))
                })?;
                let mut list = Vec::new();
                list.try_reserve(items.len())
                    .map_err(|_| ParseFailure::new("RakuAST: control field list is too large"))?;
                for item in items {
                    let item = item.with_deref(|value| value.descalarize().clone());
                    if field == "labels" {
                        super::require_rakuast_class(&item, RakuAstClass::Label, name)?;
                    } else {
                        super::require_any_rakuast(&item, name, field)?;
                    }
                    list.push(item);
                }
                fields.push(RakuAstField {
                    name: Some(field),
                    value: RakuAstFieldValue::List(list),
                });
            }
        }
        Ok(Value::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class,
            fields,
        })))
    })())
}

// Cost: O(p), p = size of the signature.
pub(super) fn params(
    names: &NameScope,
    block: &RakuAstNode,
) -> Result<Vec<ParamDef>, ParseFailure> {
    let (mut names, mut defs) = signature_positional_params(names, block)?;
    name_for_unpack_params(&mut names, &mut defs);
    Ok(defs)
}
