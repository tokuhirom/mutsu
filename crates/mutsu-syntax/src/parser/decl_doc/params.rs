//! The parameters of signatures as documentable declarations, the variables of
//! a declared list (`my ($a, $b)`) included: rakudo declares each of those as a
//! parameter, and documents the parameter.

use super::lines::{self, SiteLines};
use super::{SiteIdent, active, attach_claiming, claim_end, source_offset, with_table};
use crate::ast::{ParamDef, ParamTarget, Stmt};

/// What the documentation of a parameter needs to know of it.
#[derive(Clone, Debug)]
pub(in crate::parser) struct ParamSite {
    /// `$name`, or a bare sigil for an anonymous parameter.
    pub(super) sigiled: String,
    pub(super) def: ParamDef,
    /// The offset its text starts at; the site itself is filed under the place
    /// of its variable.
    pub(super) start: usize,
    /// Whether it is in the sub-signature of another parameter.
    pub(super) nested: bool,
    /// Whether it is a variable of a declared list.
    pub(super) declared: bool,
}

/// Whether `param` declares something a comment can document. One that binds a
/// term or matches a value does not.
// Cost: O(d), d = depth of its names.
fn is_documentable(input: &str, param: &ParamDef) -> bool {
    let leaf = param.alias_leaf();
    !leaf.sigilless
        && !input.starts_with(['|', '\\'])
        && matches!(
            leaf.target,
            ParamTarget::Variable
                | ParamTarget::Anonymous(_)
                | ParamTarget::Parens
                | ParamTarget::Brackets
        )
}

/// A signature parameter parsed from `start` to `end`.
// Cost: O(n), n = length of the parameter; O(1) in a unit without such comments.
pub(in crate::parser) fn attach_param(start: &str, end: &str, param: &ParamDef) {
    if !active() {
        return;
    }
    let (Some(from), Some(to)) = (source_offset(start), source_offset(end)) else {
        return;
    };
    // The parameters it unpacks its argument into are read before it is.
    if !param.named_alias && param.sub_signature.is_some() {
        with_table(|t| {
            for (_, site) in t.sites.range_mut(from..to) {
                if let SiteIdent::Param(inner) = &mut site.ident {
                    inner.nested = true;
                }
            }
        });
    }
    if !is_documentable(start, param) {
        return;
    }
    let (sigil, name) = crate::ast::param_display::sigil_and_name(param);
    // Rakudo lets a `#=` document the parameter only right after its
    // variable (`$a #= doc`, `Int $a? #= doc`) or after the `,` that ends it.
    // After a default, a `where` or a trait with no `,` in between
    // (`$a = 1 #= doc\n)`) the comment documents the routine instead (#10953).
    let decorated =
        param.default.is_some() || param.where_constraint.is_some() || !param.traits.is_empty();
    // The parameter parser hands back its input past the trailing whitespace,
    // so a `#=` there sits inside `start..end`; cut the extent where it starts.
    let end = lines::trailing_doc_start(start, end).unwrap_or(end);
    // The `,` must come before the comment: `$a = 1 #= doc\n, $b` documents
    // the routine.
    let after_comma = end.trim_start().starts_with(',');
    // `($a, $b)` is declared behind its variables, by its bracket.
    let unpacks_only = matches!(
        param.alias_leaf().target,
        ParamTarget::Parens | ParamTarget::Brackets
    );
    let declared_at = if unpacks_only {
        let text = start[..start.len() - end.len()].trim_end();
        text.len().checked_sub(1)
    } else {
        let spans = crate::parser::stmt::sub_param::param_spans(start, end, param);
        (spans.target.is_some())
            .then_some(spans.target.from as usize)
            .and_then(|at| at.checked_sub(from))
    };
    let variable = declared_at.and_then(|at| start.get(at..)).unwrap_or(start);
    attach_claiming(
        variable,
        end,
        SiteIdent::Param(Box::new(ParamSite {
            sigiled: format!("{sigil}{name}"),
            def: param.clone(),
            start: from,
            nested: false,
            declared: false,
        })),
        false,
        after_comma || !decorated,
    );
}

/// The attribute `member` of a declared list (`has ($.a, $.b)`), written from
/// `start` to `end`: a parameter of the list to rakudo, whose documentation the
/// `Attribute` itself does not have.
// Cost: O(n), n = length of the attribute.
pub(in crate::parser) fn attach_listed_attribute(start: &str, end: &str, member: &Stmt) {
    let Stmt::HasDecl {
        name,
        sigil,
        is_public,
        type_constraint,
        ..
    } = member
    else {
        return;
    };
    let Some(from) = source_offset(start).filter(|_| active()) else {
        return;
    };
    let twigil = if *is_public { '.' } else { '!' };
    let name = name.resolve();
    let mut def = ParamDef::plain_positional(&match sigil {
        '$' => format!("{twigil}{name}"),
        _ => format!("{sigil}{twigil}{name}"),
    });
    def.type_constraint = type_constraint.clone();
    def.traits.push("rw".to_string());
    let site = ParamSite {
        sigiled: format!("{sigil}{twigil}{name}"),
        def,
        start: from,
        nested: false,
        declared: true,
    };
    attach_claiming(start, end, SiteIdent::Param(Box::new(site)), false, true);
}

/// The list of a declaration (`my ($a, $b) = ...`), written from `list` and
/// ending at `list_end`, was read, and the declaration ends at `end`.
/// `list_type` is the type written ahead of the list, `bound` says that its
/// variables are bound and not assigned to.
// Cost: O(n), n = length of the declaration.
pub(in crate::parser) fn note_declared_list(
    list: &str,
    list_end: &str,
    end: &str,
    list_type: Option<&str>,
    bound: bool,
) {
    let (Some(from), Some(to)) = (source_offset(list), source_offset(list_end)) else {
        return;
    };
    let mut last = None;
    with_table(|t| {
        for (&at, site) in t.sites.range_mut(from..to) {
            let SiteIdent::Param(param) = &mut site.ident else {
                continue;
            };
            param.declared = true;
            param.nested = false;
            if !bound {
                param.def.traits = vec!["rw".to_string()];
            }
            if param.def.type_constraint.is_none() {
                param.def.type_constraint = list_type.map(str::to_string);
            }
            last = Some(at);
        }
    });
    // The last variable stays the declaration a `#=` behind the list documents.
    let Some(last) = last else { return };
    let ident = SiteIdent::Variable {
        initialized: false,
        behind: false,
    };
    let lines = SiteLines::of(&list[last - from..], end, &ident, false);
    let claim = source_offset(claim_end(end));
    with_table(|t| {
        if let Some(site) = t.sites.get_mut(&last) {
            site.lines = lines;
            site.claim_end = site.claim_end.max(claim.unwrap_or_default());
        }
    });
}
