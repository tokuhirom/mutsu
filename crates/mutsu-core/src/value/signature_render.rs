//! `Signature.raku` and `.gist`, and the signatures an error message lists.
//! One renderer writes them all, as rakudo's does.

use super::signature::{SigHome, SigInfo, SigParam, SubsetBases, subset_nominal_base};
use super::user_facing_type_name;
use crate::ast::{Expr, ParamTarget};
use crate::value::ExprConstantExt;

/// A signature as rakudo's `.gist` writes it (`(Int, Str :$s)`): the code form
/// without its `:`, and without the `$` of a nameless parameter whose type
/// ends in a word character.
// Cost: O(p), p = parameters, sub-signatures included.
pub fn signature_gist(info: &SigInfo, interp: Option<&dyn SubsetBases>) -> String {
    render(info, interp, true)
}

/// A signature as code that rebuilds it (`:(Int $, Str :$s)`).
// Cost: O(p), p = parameters, sub-signatures included.
pub fn signature_raku(info: &SigInfo, interp: Option<&dyn SubsetBases>) -> String {
    format!(":{}", render(info, interp, false))
}

/// A type as a signature spells it: `Int()` is `Int(Any)`.
// Cost: O(n), n = chars of the name.
pub(super) fn type_spelling(name: &str) -> String {
    // `CORE::` is the parser's mark on a core type a later `my` type hides.
    user_facing_type_name(name)
        .replace("CORE::", "")
        .replace("()", "(Any)")
}

// Cost: O(p), p = parameters, sub-signatures included.
fn render(info: &SigInfo, interp: Option<&dyn SubsetBases>, gist: bool) -> String {
    let mut out = String::from("(");
    let mut prev_multi_invocant = true;
    let mut separator = "";
    for p in &info.params {
        if prev_multi_invocant && !p.multi_invocant {
            // `;;` replaces the comma, and stands alone before a first parameter.
            out.push_str(";; ");
        } else {
            out.push_str(separator);
        }
        let mut text = render_param(p, info.home, interp);
        if gist
            && let Some(typed) = text.strip_suffix(" $")
            && typed.ends_with(|c: char| c.is_alphanumeric() || c == '_')
        {
            text.truncate(typed.len());
        }
        out.push_str(&text);
        // The `::` of an invocant takes the place of the comma.
        separator = if p.is_invocant { " " } else { ", " };
        prev_multi_invocant = p.multi_invocant;
    }
    if let Some(ret) = &info.return_type {
        // The arrow stays spaced with no parameters: `( --> Int)`.
        out.push_str(" --> ");
        match super::signature::return_literal_value(ret) {
            Some(value) => out.push_str(&crate::value::raku_repr::raku_value(&value)),
            None => out.push_str(&type_spelling(ret)),
        }
    }
    out.push(')');
    out
}

/// The type a parameter is written with, and whether its constraint is a
/// subset (which adds a `where { ... }`).
// Cost: O(d), d = depth of a subset of subsets.
fn shown_type(
    p: &SigParam,
    home: SigHome,
    interp: Option<&dyn SubsetBases>,
) -> (Option<String>, bool) {
    let plain_scalar = p.sigil == '$' && !p.slurpy && !p.double_slurpy && !p.onearg;
    let Some(constraint) = p.type_constraint.as_deref() else {
        let implied = if p.is_invocant && p.name.is_empty() && p.untyped_is_mu {
            "Mu"
        } else if !plain_scalar || p.is_capture || p.is_invocant || p.type_capture.is_some() {
            return (None, false);
        } else if p.untyped_is_mu {
            "Mu"
        } else {
            "Any"
        };
        return (written(implied, home), false);
    };
    if p.is_capture {
        let shown = (constraint != "Any").then(|| type_spelling(constraint));
        return (shown, false);
    }
    let Some((base, smiley)) = subset_nominal_base(constraint, interp) else {
        return (written(constraint, home), false);
    };
    if p.sigil != '$' {
        return (Some(type_spelling(constraint)), true);
    }
    if p.name.is_empty() && base != "Any" {
        // A nameless parameter keeps the subset, with neither sigil nor `where`.
        return (Some(type_spelling(constraint)), false);
    }
    (written(&format!("{base}{smiley}"), home), true)
}

/// `name` unless it is the type `home` leaves out.
// Cost: O(n), n = chars of the name.
fn written(name: &str, home: SigHome) -> Option<String> {
    let left_out = match home {
        SigHome::Block => "Mu",
        SigHome::Routine => "Any",
    };
    (name != left_out).then(|| type_spelling(name))
}

/// Whether a nameless parameter is written as its subset alone (`UInt`).
// Cost: as `subset_nominal_base`.
fn is_subset_alone(p: &SigParam, interp: Option<&dyn SubsetBases>) -> bool {
    p.name.is_empty()
        && p.sigil == '$'
        && p.where_constraint.is_none()
        && p.type_constraint
            .as_deref()
            .and_then(|constraint| subset_nominal_base(constraint, interp))
            .is_some_and(|(base, _)| base != "Any")
}

// Cost: O(p), p = parameters.
fn sub_signature(params: &[SigParam], home: SigHome, interp: Option<&dyn SubsetBases>) -> String {
    let parts: Vec<String> = params
        .iter()
        .map(|p| render_param(p, home, interp))
        .collect();
    format!("({})", parts.join(", "))
}

// Cost: O(p), p = parameters of the sub-signatures, 1 without one.
fn render_param(p: &SigParam, home: SigHome, interp: Option<&dyn SubsetBases>) -> String {
    if p.target == ParamTarget::Literal
        && let Some(lit) = &p.literal_value
    {
        return crate::value::raku_repr::raku_value(lit);
    }
    if p.target == ParamTarget::TypeOnly
        && let Some(name) = p.type_constraint.as_deref()
        && let Some(value) = interp.and_then(|interp| interp.enum_param(name))
    {
        return crate::value::raku_repr::raku_value(&value);
    }
    let mut out = String::new();
    if !p.is_capture && !p.sigilless && !p.is_invocant {
        out.push_str(if p.double_slurpy {
            "**"
        } else if p.onearg {
            "+"
        } else if p.slurpy {
            "*"
        } else if p.traits.iter().any(|t| t == "onearg") {
            "+"
        } else {
            ""
        });
    }
    let (shown, from_subset) = shown_type(p, home, interp);
    // rakudo writes a `::T` capture, the type and the target with a space
    // between each two, so a capture alone gives two (`::T  $x`).
    if let Some(capture) = &p.type_capture
        && !p.is_capture
    {
        out.push_str(&format!("::{capture} "));
        if shown.is_none() {
            out.push(' ');
        }
    }
    if let Some(shown) = &shown {
        // A type in front of a bare `+` (`Int +$`), the only typed one.
        let bare_plus = p.onearg && !p.sigilless && out == "+";
        if bare_plus {
            out.clear();
        }
        out.push_str(shown);
        out.push(' ');
        if bare_plus {
            out.push('+');
        }
    }
    // The `^` of a placeholder (`{ $^a }`) is declaration syntax, not a part
    // of the name.
    let name = p.name.strip_prefix('^').unwrap_or(&p.name);
    if p.is_invocant {
        out.push(if p.sigilless { '\\' } else { p.sigil });
        out.push_str(name);
        out.push_str("::");
        return out;
    }
    if p.is_capture {
        out.push('|');
        out.push_str(name);
        if let Some(sub) = &p.sub_signature {
            out.push(' ');
            out.push_str(&sub_signature(sub, SigHome::Block, interp));
        }
        return out;
    }
    if is_subset_alone(p, interp) {
        out.truncate(out.trim_end().len());
        return out;
    }
    if p.sigilless {
        out.push(if p.onearg { '+' } else { '\\' });
        out.push_str(name);
    } else if p.named_alias
        && let Some(alias) = &p.sub_signature
    {
        // `:key($var)`; the sub-signature of the variable follows the traits.
        out.push(':');
        out.push_str(name);
        out.push_str(&sub_signature(alias, home, interp));
    } else {
        if p.named {
            out.push(':');
        }
        out.push(p.sigil);
        out.push_str(name);
    }
    if let Some(code) = &p.code_signature {
        out.push_str(&signature_raku(code, interp));
    }
    if p.optional_marker && !p.slurpy && !p.named {
        out.push('?');
    } else if p.required && p.named {
        out.push('!');
    }
    // rakudo's order, whatever the written one.
    let mut traits: Vec<&String> = p.traits.iter().collect();
    traits.sort_by_key(|t| match t.as_str() {
        "rw" | "copy" => 0,
        "item" => 1,
        _ => 2,
    });
    for t in traits {
        // A sigilless parameter is raw by construction, and says no `is raw`.
        // `is readonly` is what a parameter is anyway, and `is onearg` shows as
        // the `+`.
        if p.sigilless && t == "raw" || t == "readonly" || t == "onearg" {
            continue;
        }
        out.push_str(" is ");
        out.push_str(t);
    }
    let parts = if p.named_alias {
        &p.outer_sub_signature
    } else {
        &p.sub_signature
    };
    if let Some(parts) = parts {
        out.push(' ');
        out.push_str(&sub_signature(parts, SigHome::Block, interp));
    }
    // rakudo never writes the constraint's source, and one `where` stands for
    // all of them.
    if p.where_constraint.is_some() || from_subset {
        out.push_str(" where { ... }");
    }
    if let Some(default) = default_text(p) {
        out.push_str(" = ");
        out.push_str(&default);
    }
    out
}

/// A parameter's default: a literal as its value (`5`), a type object as its
/// name, and code, which runs at the call, as `Code.new`. An operator over
/// literals is the value it folds to.
// Cost: O(n), n = size of the default expression.
fn default_text(p: &SigParam) -> Option<String> {
    let default = p.default_expr.as_deref()?;
    let literal = default
        .constant_value()
        .or_else(|| super::signature::folded_constant(default));
    if let Some(literal) = literal {
        return Some(crate::value::raku_repr::raku_value(&literal));
    }
    Some(match default {
        // A bare block's synthetic topic parameter defaults to the outer topic.
        Expr::Var(name) if p.name == "_" && name == "$_" => "OUTER::<$_>".to_string(),
        Expr::BareWord(name) if name.starts_with(|c: char| c.is_ascii_uppercase()) => name.clone(),
        _ => "Code.new".to_string(),
    })
}
