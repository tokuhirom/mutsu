//! Trait-clause parsing for `enum` declarations (`is export`, `does Role`),
//! split out of `enum_decl.rs` to keep that file under the 500-line limit.
//! A `does` behind the value list is no trait but the operator (#8216).

use super::super::super::helpers::{ws, ws1};
use super::super::super::parse_result::PError;
use super::super::{ident, keyword, qualified_ident};
use super::enum_decl::skip_balanced_brackets;
use super::helpers::{has_export_tag_argument, parse_export_trait_tags};

/// Parse a run of the declaration's trait clauses -- `is <trait>` (e.g. `is
/// export`) and `does <Role>` -- BEFORE the enum's value list, which may
/// appear in any order and repeat (`enum E does A does B is export <x y>`).
/// Without the `does` arm at all, the clause was left unconsumed, the
/// `(...)`/`<...>` body was never read as the enum's value list, and the
/// leftover `does Role (A => 1, B => 2)` parsed as a plain expression
/// statement -- which is where the spurious "Useless use of '=>' in sink
/// context" warning came from, and why the enum ended up with no values at
/// all.
///
/// A `does` behind the value list is the infix operator, applied to the
/// enum's type object, and does NOT reach this function.
pub(super) fn parse_enum_trait_clauses<'a>(
    input: &'a str,
    is_export: &mut bool,
    export_tags: &mut Vec<String>,
    roles: &mut Vec<String>,
    custom_traits: &mut Vec<(String, Option<crate::ast::Expr>)>,
    complaint: &mut Option<Box<crate::ast::Expr>>,
    order: &mut crate::ast::parsed::TraitOrder,
) -> Result<&'a str, PError> {
    let mut rest = input;
    loop {
        if let Some(r) = keyword("is", rest) {
            crate::parser::stmt::decl::malformed_declarator::require_trait_name(r)?;
            let (r, _) = ws1(r)?;
            let (r, trait_name) = ident(r)?;
            if trait_name == "export" {
                *is_export = true;
                // The rendered clauses before it: those read so far.
                order.export = u8::try_from(roles.len() + custom_traits.len()).unwrap_or(u8::MAX);
                let (r, tags) = if has_export_tag_argument(r) {
                    parse_export_trait_tags(r)?
                } else {
                    (r, Vec::new())
                };
                if tags.is_empty() {
                    if !export_tags.iter().any(|t| t == "DEFAULT") {
                        export_tags.push("DEFAULT".to_string());
                    }
                } else {
                    for tag in tags {
                        if !export_tags.iter().any(|t| t == &tag) {
                            export_tags.push(tag);
                        }
                    }
                }
                let (r, _) = ws(r)?;
                rest = r;
                continue;
            }
            // Any other trait is a user `trait_mod:<is>` candidate.
            let (r, argument) = super::constant_subset::user_trait_argument(r);
            custom_traits.push((trait_name, argument));
            let (r, _) = ws(r)?;
            rest = r;
            continue;
        }
        if let Some((r, block)) = super::super::will_complain::clause(rest, "an enum")? {
            *complaint = Some(Box::new(block));
            rest = r;
            continue;
        }
        if let Some(r) = keyword("does", rest) {
            let (r, _) = ws1(r)?;
            // An anonymous role LITERAL (`does role { ... }`) is invalid
            // here, exactly as rakudo rejects it ("Invalid typename
            // 'role'") -- unlike the AFTER-the-value-list spelling
            // (`enum X <values> does role {...}`), this BEFORE-the-values
            // `does` is a genuine declarator trait, and rakudo's trait slot
            // only ever accepts a role NAME there, never a literal. Falling
            // through to `qualified_ident` below (unchanged) reads `role`
            // as an ordinary name and reports "Unknown role: role" at
            // composition time -- a different error text than rakudo's, but
            // the same rejection, not a silent mis-composition (#8216).
            let (r, role_name) = qualified_ident(r)?;
            // A parameterized role (`does R[Int]`) keeps its argument list in
            // the recorded name, the same spelling class composition uses.
            let (r, role_name) = match skip_balanced_brackets(r) {
                Some(after) => {
                    let consumed = &r[..r.len() - after.len()];
                    (after, format!("{role_name}{consumed}"))
                }
                None => (r, role_name),
            };
            roles.push(role_name);
            let (r, _) = ws(r)?;
            rest = r;
            continue;
        }
        break;
    }
    Ok(rest)
}
