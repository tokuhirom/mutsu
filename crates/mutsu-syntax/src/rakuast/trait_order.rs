//! The written order of an `enum` / `subset` declaration's traits.
//!
//! The parser keeps an enum's roles and a subset's own `is` traits in lists of
//! their own and `of` / `is export` as fields, so their interleaving is gone
//! from the declaration; `TypeDeclSpans::order` records where `of` and
//! `is export` stood among the clauses. Rakudo keeps the `traits` in source
//! order (`enum E is export does R`, `subset S is foo of Int`; measured on
//! 2026.11).

use super::view::node_field;
use super::{RakuAstClass, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::TypeDeclSpans;
use crate::rakuast::Item;
use crate::scope::NameScope;

/// A trait node over a type named `name` (`Trait::Does(R)`, `Trait::Of(Int)`).
// Cost: O(|name|).
fn type_trait(names: &NameScope, class: RakuAstClass, name: &str) -> Result<Item, ParseFailure> {
    Ok(Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class,
        fields: vec![node_field(
            None,
            super::type_build::build_type_node(names, name)?,
        )],
    })))
}

/// The trait clauses of an `enum`, but `is export`: its roles, its `is` traits
/// and the block of `will complain`.
pub(super) struct EnumClauses<'a>(
    pub(super) &'a [String],
    pub(super) &'a [(String, Option<Expr>)],
    pub(super) &'a Option<Box<Expr>>,
);

/// The `traits` of an `enum`: its `does` roles, `is` traits and `is export`, as
/// written, and its `will complain`.
// Cost: O(t log t), t = traits.
pub(super) fn enum_traits(
    names: &NameScope,
    clauses: EnumClauses<'_>,
    export: Option<Item>,
    spans: &Option<Box<TypeDeclSpans>>,
) -> Result<Vec<Item>, ParseFailure> {
    let EnumClauses(roles, custom_traits, complaint) = clauses;
    let mut others = roles
        .iter()
        .map(|role| type_trait(names, RakuAstClass::TraitDoes, role))
        .collect::<Result<Vec<_>, _>>()?;
    // Not kept: a role written after an `is` trait is rendered ahead of it.
    others.extend(super::decl_traits::view_node(names, custom_traits)?);
    // Without the spans, `is export` follows the others.
    let at = spans.as_ref().map_or(u8::MAX, |s| s.order.export);
    let mut traits = interleave(others, export.into_iter().map(|e| (at, e)).collect());
    if let Some(block) = complaint {
        traits.push(super::will_trait::complain_node(names, block)?);
    }
    Ok(traits)
}

/// The `traits` of a `subset`: `is export`, its own `is` traits and the `of`
/// base, as written. A clause nobody wrote (no spans, or `my Int subset S`,
/// whose base is no `of` clause) keeps the order `is export`, the `is`
/// traits, `of`.
// Cost: O(t log t), t = traits.
pub(super) fn subset_traits(
    names: &NameScope,
    export: Option<Item>,
    custom_traits: &[(String, Option<Expr>)],
    of: Option<&str>,
    spans: Option<&TypeDeclSpans>,
) -> Result<Vec<Item>, ParseFailure> {
    let others = super::decl_traits::view_node(names, custom_traits)?;
    let written = |at: u8, span: crate::ast::SrcSpan, default: u8| {
        if span.is_some() { at } else { default }
    };
    let (export_at, of_at) = spans.map_or((0, u8::MAX), |s| {
        (
            written(s.order.export, s.export.whole, 0),
            written(s.order.of, s.of.whole, u8::MAX),
        )
    });
    let mut placed: Vec<(u8, Item)> = export.into_iter().map(|e| (export_at, e)).collect();
    if let Some(base) = of {
        placed.push((of_at, type_trait(names, RakuAstClass::TraitOf, base)?));
    }
    Ok(interleave(others, placed))
}

/// `others` (in their own order) with each `(place, trait)` of `placed` put at
/// its written place. A place past the end appends.
// Cost: O(t log t), t = traits.
pub(super) fn interleave(others: Vec<Item>, mut placed: Vec<(u8, Item)>) -> Vec<Item> {
    placed.sort_by_key(|(at, _)| *at);
    let mut placed = placed.into_iter().peekable();
    let mut others = others.into_iter();
    let mut out = Vec::new();
    loop {
        let at = out.len();
        if let Some((_, value)) = placed.next_if(|(place, _)| usize::from(*place) <= at) {
            out.push(value);
        } else if let Some(value) = others.next() {
            out.push(value);
        } else if let Some((_, value)) = placed.next() {
            out.push(value);
        } else {
            return out;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::interleave;
    use crate::rakuast::Item;

    fn names(values: &[Item]) -> Vec<String> {
        values.iter().map(|v| v.to_string_value()).collect()
    }

    #[test]
    fn places_the_fixed_traits_among_the_others() {
        let others = vec![Item::str_from("a"), Item::str_from("b")];
        let placed = vec![(2, Item::str_from("of")), (0, Item::str_from("export"))];
        assert_eq!(
            names(&interleave(others, placed)),
            ["export", "a", "of", "b"]
        );
    }

    #[test]
    fn a_place_past_the_end_appends() {
        let placed = vec![(5, Item::str_from("of"))];
        assert_eq!(
            names(&interleave(vec![Item::str_from("a")], placed)),
            ["a", "of"]
        );
    }
}
