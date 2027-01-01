//! Per-element parsing helpers for a grouped declaration
//! (`my ($a is rw, (\b, $c)) = ...`).

use super::super::super::super::helpers::{ws, ws1};
use super::super::super::super::parse_result::{PError, parse_char};
use super::super::super::{ident, keyword};
use super::super::helpers::register_term_symbol_from_decl_name;
use super::parse_list_separator;
use crate::ast::{ParamTrait, SignatureGroup, SignatureVar as DestructureVar};

/// The last `is rw`-style trait of a declarator-list element and the value
/// of its `is default(EXPR)`, its `will complain` block, and its `of TYPE`.
pub(super) type ElementTraits = (
    Option<ParamTrait>,
    Option<crate::ast::Expr>,
    Option<crate::ast::Expr>,
    Option<String>,
);

/// Parse the `is rw` / `is raw` / `is copy` / `is readonly` traits a
/// declarator-list element may carry (`my ($a is rw, $b) := ...`). An unknown
/// trait is a compile-time error, as in a variable declaration; `is rw` on an
/// `@`/`%` element is refused like rakudo does. Returns the input past the
/// traits (and trailing whitespace) plus the last trait seen and the
/// `is default(EXPR)` value, the `will complain` block and the type of an
/// `of` trait.
pub(super) fn parse_element_traits<'a>(
    input: &'a str,
    declared: &str,
    name: &str,
) -> Result<(&'a str, ElementTraits), PError> {
    let mut r = input;
    let mut found = None;
    let mut container_default = None;
    let mut complaint = None;
    let mut of_type = None;
    loop {
        if let Some((after, block)) = crate::parser::stmt::will_complain::clause(r, "a variable")? {
            complaint = Some(block);
            r = after;
            continue;
        }
        if of_type.is_none()
            && let Some(after_of) = keyword("of", r)
            && let Ok((after_ws, _)) = ws1(after_of)
            && let Some((after, of)) =
                crate::parser::stmt::decl::parse_decl_type_constraint(after_ws)
        {
            of_type = Some(of);
            r = ws(after)?.0;
            continue;
        }
        let Some(after_is) = keyword("is", r) else {
            break;
        };
        crate::parser::stmt::decl::malformed_declarator::require_trait_name(after_is)?;
        let Ok((after_ws, _)) = ws1(after_is) else {
            break;
        };
        let (after_name, trait_name) = ident(after_ws)?;
        // `$a is default(1)`: the variable trait of the element's container.
        if trait_name == "default"
            && let Some(after_paren) = after_name.strip_prefix('(')
        {
            let (after, _) = ws(after_paren)?;
            let argument = after;
            let (after, value) = crate::parser::expr::expression(after)?;
            let value = super::super::default_trait::value_at_parse(
                argument,
                after,
                value,
                crate::compile_time_loader::TraitTarget::Variable,
            )?;
            let (after, _) = ws(after)?;
            let (after, _) = parse_char(after, ')')?;
            if container_default.replace(value).is_some() {
                super::super::duplicate_trait::warn("default", declared);
            }
            r = ws(after)?.0;
            continue;
        }
        let t = match trait_name.as_str() {
            "rw" => ParamTrait::Rw,
            "raw" => ParamTrait::Raw,
            "copy" => ParamTrait::Copy,
            "readonly" => ParamTrait::Readonly,
            // They say nothing about a variable, which `my $a is required`
            // refuses.
            "required" | "onearg" => {
                r = ws(after_name)?.0;
                continue;
            }
            // It only tells multi candidates apart.
            "item" if name.starts_with(['@', '%']) => {
                r = ws(after_name)?.0;
                continue;
            }
            "item" => {
                return Err(PError::from_typed(
                    crate::ast::compile_error::CompileError::item_trait_on_scalar(name),
                ));
            }
            other => {
                return Err(PError::from_typed(
                    crate::ast::compile_error::CompileError::unknown_variable_trait(other),
                ));
            }
        };
        if t == ParamTrait::Rw && name.starts_with(['@', '%']) {
            let sigil = &name[..1];
            return Err(PError::fatal(format!(
                "For parameter '{name}', '{sigil}' sigil containers don't need 'is rw' to be writable\n\
Can only use 'is rw' on a scalar ('$' sigil) parameter, not '{name}'"
            )));
        }
        found = Some(t);
        let (after, _) = ws(after_name)?;
        r = after;
    }
    Ok((r, (found, container_default, complaint, of_type)))
}

/// Collect the flattened targets and the source nesting of a declaration group.
// Cost: O(n), n = targets and delimiters, with nesting bounded at 128.
pub(super) fn collect_nested_group_vars<'a>(
    input: &'a str,
    vars: &mut Vec<DestructureVar>,
    scope: &str,
    depth: usize,
) -> Result<(&'a str, SignatureGroup), PError> {
    if depth > 128 {
        return Err(PError::fatal(
            "nested declaration group exceeds 128 levels".to_string(),
        ));
    }
    let (mut r, _) = parse_char(input, '(')?;
    let (r2, _) = ws(r)?;
    r = r2;
    let mut members = Vec::new();
    loop {
        if r.starts_with(')') {
            break;
        }
        crate::parser::stmt::sub_param::refuse_type(r)?;
        leave_type_capture(r)?;
        if r.starts_with('(') {
            let (rest, group) = collect_nested_group_vars(r, vars, scope, depth + 1)?;
            members.push(group);
            r = rest;
        } else if let Some(after_backslash) = r.strip_prefix('\\') {
            let (r2, name) = ident(after_backslash)?;
            register_term_symbol_from_decl_name(&name);
            crate::parser::stmt::simple::note_run_time_term(&name);
            vars.push(DestructureVar {
                name,
                is_slurpy: false,
                is_optional: false,
                is_named: false,
                default: None,
                per_var_type_constraint: None,
                where_constraint: None,
                sigilless: true,
                literal_value: None,
                param_trait: None,
                container_default: None,
                complaint: None,
            });
            members.push(SignatureGroup::Var(vars.len() - 1));
            r = r2;
        } else {
            let sigil = r.as_bytes().first().copied().unwrap_or(0);
            if sigil == b'$' || sigil == b'@' || sigil == b'%' || sigil == b'&' {
                let prefix = match sigil {
                    b'@' => "@",
                    b'%' => "%",
                    b'&' => "&",
                    _ => "",
                };
                super::refuse_listed_twigil(r, scope)?;
                let (r2, n) = crate::parser::stmt::lexical_var_name(r)?;
                // `$b ($c, $d)` destructures the value of `$b` as well.
                if ws(r2)?.0.starts_with('(') {
                    return Err(PError::expected("`,` or `)` after a declared variable"));
                }
                vars.push(DestructureVar {
                    name: format!("{}{}", prefix, n),
                    is_slurpy: false,
                    is_optional: false,
                    is_named: false,
                    default: None,
                    per_var_type_constraint: None,
                    where_constraint: None,
                    sigilless: false,
                    literal_value: None,
                    param_trait: None,
                    container_default: None,
                    complaint: None,
                });
                members.push(SignatureGroup::Var(vars.len() - 1));
                r = r2;
            } else {
                return Err(PError::expected(
                    "variable sigil ($, @, %, &) or sigilless (\\name) in nested destructure group",
                ));
            }
        }
        r = after_element(ws(r)?.0)?;
    }
    let (r, _) = parse_char(r, ')')?;
    Ok((r, SignatureGroup::Group(members)))
}

/// The input at the next element of a declaration list, where `r` is what
/// follows an element and its whitespace. A variable without a comma before it
/// is refused (`my ($a $b)`), as in a routine's signature.
// Cost: O(n), n = whitespace around the separator.
pub(super) fn after_element(r: &str) -> Result<&str, PError> {
    let next = match r.starts_with([',', ';']) {
        true => ws(parse_list_separator(r).0)?.0,
        false => r,
    };
    if next.len() < r.len() && !next.starts_with(',') {
        return Ok(next);
    }
    // `my (&g:(Int $x))`: only the signature reader takes one.
    if r.starts_with(":(") {
        return Err(PError::expected("`,` or `)` after a declared variable"));
    }
    if r.starts_with(':') && !r.starts_with("::") {
        return Err(crate::parser::stmt::sub::invocant_not_allowed_error().or_at(&r[1..]));
    }
    if r.starts_with(['$', '@', '%', '&', '\\', ',']) || r.starts_with(|c: char| c.is_ascii_digit())
    {
        return Err(PError::raw_with_what(
            "X::Syntax::Malformed: Malformed parameter".to_string(),
            Some(r.len()),
            "X::Syntax::Malformed",
            "parameter",
        ));
    }
    Ok(r)
}

/// Refuse an element that captures a type (`::T`, `::T $x`): only the
/// signature reader, which the caller falls back to, takes one.
// Cost: O(1).
pub(super) fn leave_type_capture(r: &str) -> Result<(), PError> {
    match r.strip_prefix("::") {
        Some(after) if after.starts_with(crate::parser::helpers::is_raku_identifier_start) => {
            Err(PError::expected("a variable"))
        }
        _ => Ok(()),
    }
}
