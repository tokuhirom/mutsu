//! Package header traits, including their source spelling.

use crate::ast::Expr;
use crate::ast::routine_trait::{RoutineTrait, TraitArgument};
use crate::parser::expr::expression;
use crate::parser::helpers::{skip_balanced_parens, ws, ws1};
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::{keyword, qualified_ident};

#[derive(Default)]
pub struct PackageTraits {
    pub export_tags: Option<Vec<String>>,
    pub custom: Vec<(String, Option<Expr>)>,
    pub source: Vec<RoutineTrait>,
}

pub fn parse_package_is_traits(input: &str) -> PResult<'_, PackageTraits> {
    let mut rest = input;
    let mut parsed = PackageTraits::default();
    // Rakudo takes the clause on a module and nothing ever reads it: a module
    // is no type a check can fail against.
    if let Some(after) = crate::parser::stmt::will_complain::header_clause(
        rest,
        "a module",
        &mut parsed.source,
        None,
    )? {
        rest = after;
    }
    while let Some(after_is) = keyword("is", rest) {
        let (after_is, _) = ws1(after_is)?;
        let (after_name, name) = qualified_ident(after_is)?;
        let (after_name, _) = ws(after_name)?;
        let (after, argument, source_argument) = if name == "export" {
            let mut tags = Vec::new();
            super::class_decl::push_export_tags(after_name, &mut tags)?;
            parsed.export_tags = Some(tags.clone());
            // Only a written tag list is an argument (bare `is export` has
            // none, as in rakudo's tree).
            let source = after_name
                .starts_with('(')
                .then_some(TraitArgument::ExportTags(tags));
            (skip_balanced_parens(after_name), None, source)
        } else if after_name.starts_with('<') {
            let (after, words) = crate::parser::helpers::parse_trait_angle_arg(after_name)?;
            (
                after,
                Some(Expr::Literal(crate::ast::Literal::str(words.clone()))),
                Some(TraitArgument::Words(words)),
            )
        } else if let Some(inner) = after_name.strip_prefix('(') {
            let (inner, _) = ws(inner)?;
            let (after, argument) = if let Some(after) = inner.strip_prefix(')') {
                (after, Expr::ArrayLiteral(Vec::new()))
            } else {
                let (after, argument) = expression(inner)?;
                let (after, _) = ws(after)?;
                let after = after
                    .strip_prefix(')')
                    .ok_or_else(|| PError::expected("closing trait parenthesis"))?;
                (after, argument)
            };
            (
                after,
                Some(argument.clone()),
                Some(TraitArgument::Parentheses(argument)),
            )
        } else {
            (after_name, None, None)
        };
        parsed.source.push(RoutineTrait::Is {
            name: name.clone(),
            argument: source_argument,
        });
        // Export has its existing registration; deprecation follows the
        // class declarator's existing core-trait handling.
        if !matches!(name.as_str(), "export" | "DEPRECATED") {
            parsed.custom.push((name, argument));
        }
        let (after, _) = ws(after)?;
        rest = after;
    }
    Ok((rest, parsed))
}
