//! The `use` statements the command line writes for `-M` (#21119).
//!
//! `mutsu -MFoo` writes `use Foo;` on the program's first line, so the module
//! loads and imports as a written `use` would. rakudo loads `-M` modules
//! outside the unit's statements, so its `$*CU` does not list them: these
//! helpers take them out of a built `CompUnit` and put them back in front of a
//! tree a CHECK phaser rewrote, which the program then runs from.

use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::rakuast::{Item, ItemView};

/// `cu` without the first `count` statements of its statement list when
/// they are all `use` statements, and those statements; `None` when `cu` is
/// no `CompUnit` of that shape.
// Cost: O(s), s = the statements of the unit.
pub(crate) fn split_leading_uses(cu: &Item, count: usize) -> Option<(Item, Vec<Item>)> {
    if count == 0 {
        return None;
    }
    let (unit, list_at, list) = statement_list(cu)?;
    let leading: Vec<Item> = list
        .fields
        .iter()
        .take(count)
        .filter_map(|field| match &field.value {
            RakuAstFieldValue::Node(value) => Some(value.clone()),
            _ => None,
        })
        .collect();
    let all_uses = leading.len() == count
        && leading.iter().all(|value| {
            matches!(value.view(), ItemView::RakuAst(node) if node.class == RakuAstClass::StatementUse)
        });
    if !all_uses {
        return None;
    }
    let mut rest = list.clone();
    rest.fields.drain(..count);
    Some((with_statement_list(unit, list_at, rest), leading))
}

/// `cu` with `statements` in front of its statement list.
// Cost: O(s + p), s = the statements of the unit, p = `statements`.
pub(crate) fn prepend_statements(cu: &Item, statements: &[Item]) -> Item {
    if statements.is_empty() {
        return cu.clone();
    }
    let Some((unit, list_at, list)) = statement_list(cu) else {
        return cu.clone();
    };
    let mut full = list.clone();
    full.fields.splice(
        0..0,
        statements.iter().map(|statement| RakuAstField {
            name: None,
            value: RakuAstFieldValue::Node(statement.clone()),
        }),
    );
    with_statement_list(unit, list_at, full)
}

/// The `CompUnit` node of `cu`, the index of its `statement-list` field and
/// the `StatementList` node it holds.
// Cost: O(f), f = the fields of the `CompUnit`.
fn statement_list(cu: &Item) -> Option<(&RakuAstNode, usize, &RakuAstNode)> {
    let ItemView::RakuAst(unit) = cu.view() else {
        return None;
    };
    if unit.class != RakuAstClass::CompUnit {
        return None;
    }
    let list_at = unit
        .fields
        .iter()
        .position(|field| field.name == Some("statement-list"))?;
    let RakuAstFieldValue::Node(list) = &unit.fields[list_at].value else {
        return None;
    };
    let ItemView::RakuAst(list) = list.view() else {
        return None;
    };
    (list.class == RakuAstClass::StatementList).then_some((unit, list_at, list))
}

/// A copy of `unit` whose field `list_at` holds `list`.
// Cost: O(f), f = the fields of `unit`.
fn with_statement_list(unit: &RakuAstNode, list_at: usize, list: RakuAstNode) -> Item {
    let mut unit = unit.clone();
    unit.fields[list_at].value = RakuAstFieldValue::Node(Item::rakuast(Box::new(list)));
    Item::rakuast(Box::new(unit))
}

#[cfg(test)]
mod tests {
    use super::{prepend_statements, split_leading_uses, statement_list};
    use crate::rakuast::Item;
    use crate::value::ItemValueExt;

    fn compunit(source: &str) -> Item {
        let (stmts, _) = crate::parse_dispatch::parse_source_unfinalized(source).unwrap();
        crate::rakuast::compile_time_compunit_of_stmts(
            source,
            stmts,
            Vec::new(),
            &|_| false,
            &|_| false,
        )
        .unwrap()
    }

    fn statement_count(cu: &Item) -> usize {
        statement_list(cu).map_or(0, |(_, _, list)| list.fields.len())
    }

    #[test]
    fn leading_uses_come_out_and_go_back() {
        let cu = compunit("use Test; say 1; say 2;");
        let (stripped, uses) = split_leading_uses(&cu, 1).expect("a leading use");
        assert_eq!((statement_count(&stripped), uses.len()), (2, 1));
        let restored = prepend_statements(&stripped, &uses);
        assert_eq!(statement_count(&restored), 3);
        assert_eq!(
            crate::unit_source_text::tree_fingerprint(&restored.to_value()),
            crate::unit_source_text::tree_fingerprint(&cu.to_value())
        );
    }

    #[test]
    fn a_statement_that_is_no_use_stays() {
        let cu = compunit("say 1; use Test;");
        assert!(split_leading_uses(&cu, 1).is_none());
        assert!(split_leading_uses(&cu, 0).is_none());
    }
}
