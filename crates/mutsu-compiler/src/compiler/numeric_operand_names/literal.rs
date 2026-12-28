use super::*;

/// Select a statically known item without executing the literal. A Capture's
/// named arguments occupy no positions. A Slip can change all later indices.
// Cost: O(n), n = items.
pub(super) fn literal_item(
    items: &[Expr],
    capture: bool,
    positional: bool,
    key: OwnedKey,
) -> Option<&Expr> {
    if items
        .iter()
        .any(|item| Compiler::expr_may_produce_slip(item.peel_parens()))
    {
        return None;
    }
    let named = |e: &Expr| {
        capture
            && matches!(
                e,
                Expr::Binary {
                    op: TokenKind::FatArrow,
                    ..
                }
            )
    };
    if positional {
        let positions = items.iter().filter(|e| !named(e));
        return match key {
            OwnedKey::Literal(i) => at_position(positions, i.parse().ok()?),
            OwnedKey::OffsetFromEnd(n) => at_position(positions.rev(), n.checked_sub(1)?),
            _ => None,
        };
    }
    let OwnedKey::Literal(key) = key else {
        return None;
    };
    for item in items.iter().rev().filter(|e| named(e)) {
        let Expr::Binary { left, right, .. } = item else {
            return None;
        };
        let Expr::Literal(name) = left.as_ref() else {
            return None;
        };
        if matches!(name.view(), crate::ast::LitView::Str(s) if s == key.as_str()) {
            return Some(right);
        }
    }
    None
}

/// A call or computed expression can return a Slip. Do not attribute
/// an operand to a variable across a position of unknown width.
fn at_position<'a>(items: impl Iterator<Item = &'a Expr>, index: usize) -> Option<&'a Expr> {
    for (i, item) in items.enumerate() {
        if i == index {
            return Some(item);
        }
        if !matches!(item.peel_parens(), Expr::Literal(_) | Expr::Var(_)) {
            return None;
        }
    }
    None
}
