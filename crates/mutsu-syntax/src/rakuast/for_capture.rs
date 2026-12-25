//! The parameters of a `for` loop's block that its binder does not know.
//!
//! A `for` loop whose pointy signature has a capture parameter (`-> |c`,
//! `-> $a, |c`): the capture binds a `Capture` of the iteration's arguments
//! that no other parameter took (#22777).
//!
//! The loop binder (`Stmt::For`'s `param` / `params_def`) knows positional
//! parameters only. A lone `|c` takes one element per iteration (its arity is
//! 0, and a loop takes at least one), all of which the capture holds:
//! `\(elem)`; the capture becomes a declaration at the top of the body.
//! With positionals before it the signature's count is Inf, so rakudo hands
//! the block one element per iteration and binds the whole signature to it
//! (`-> $a, $b, |c` dies "Too few positionals"): the body becomes a call of
//! the pointy block with the original signature on that element.
//!
//! A named parameter (`-> $a, :$b = 1`, `$:b`) takes no element: the body
//! becomes a call, without arguments, of a pointy block that has the named
//! parameters alone. Without positionals beside it the block still gets one
//! element, which its signature refuses.

use crate::ast::{Expr, ParamDef, Stmt};

/// The hidden parameter a lone capture's element is bound to.
const CAPTURE_ELEM: &str = "__for_capture_elem";

/// The hidden variable a capture's sub-signature takes apart.
const CAPTURE_PARTS: &str = "__for_capture_parts";

/// Whether `def` is a capture parameter (`|c`).
// Cost: O(1).
pub(super) fn is_capture(def: &ParamDef) -> bool {
    def.slurpy && def.sigilless && !def.named
}

/// `stmt` (a `Stmt::For`) with its capture parameter moved into the body, or
/// `None` when its signature has none.
// Cost: O(p), p = the loop's parameters (the body is moved once).
pub fn desugar(stmt: &Stmt) -> Option<Stmt> {
    let Stmt::For {
        param_def,
        params: _,
        params_def,
        body,
        ..
    } = stmt
    else {
        return None;
    };
    let mut out = stmt.clone();
    let Stmt::For {
        param: out_param,
        param_def: out_param_def,
        params: out_params,
        params_def: out_params_def,
        body: out_body,
        ..
    } = &mut out
    else {
        return None;
    };
    if let Some(def) = param_def.as_ref().as_ref().filter(|def| is_capture(def)) {
        // `-> |c`: the element binds a hidden parameter, the capture holds it.
        *out_param = Some(CAPTURE_ELEM.to_string());
        **out_param_def = Some(hidden_elem());
        let mut binds = capture_binds(def, Expr::BareWord(CAPTURE_ELEM.to_string()));
        binds.extend(body.iter().cloned());
        *out_body = binds;
        return Some(out);
    }
    if !params_def.iter().any(is_capture) {
        return named_params(stmt, out);
    }
    // `-> $a, |c`: the signature's count is Inf, so each iteration hands the
    // block one element and the whole signature binds against it (rakudo:
    // `for 1..4 -> $a, $b, |c {}` dies "Too few positionals", #22784).
    *out_param = Some(CAPTURE_ELEM.to_string());
    **out_param_def = Some(hidden_elem());
    out_params.clear();
    out_params_def.clear();
    *out_body = super::loop_bind::call_pointy(
        params_def.clone(),
        body.clone(),
        vec![Expr::BareWord(CAPTURE_ELEM.to_string())],
    );
    Some(out)
}

/// Whether `def` is a named parameter, but no slurpy.
// Cost: O(1).
fn is_named(def: &ParamDef) -> bool {
    def.named && !def.slurpy && !def.double_slurpy
}

/// `out`, a copy of the `for` loop `stmt`, without the named parameters of its
/// block, which its body binds; `None` when there are none.
// Cost: O(p + n), p = parameters, n = size of the body if one is `$:a`.
fn named_params(stmt: &Stmt, mut out: Stmt) -> Option<Stmt> {
    let Stmt::For {
        param,
        param_def,
        params,
        params_def,
        body,
        ..
    } = &mut out
    else {
        return None;
    };
    let written = param_def.is_some() || !params_def.is_empty();
    let defs: Vec<ParamDef> = if written {
        param_def.iter().chain(params_def.iter()).cloned().collect()
    } else {
        // The placeholders of a block without a signature.
        let names: Vec<String> = param.iter().chain(params.iter()).cloned().collect();
        let is_named = |name: &String| name.trim_start_matches(['@', '%', '&']).starts_with(':');
        if !names.iter().any(is_named) {
            return None;
        }
        let Stmt::For { body, .. } = stmt else {
            return None;
        };
        crate::ast::placeholders::placeholder_param_defs(names, body).1
    };
    if !defs.iter().any(is_named) {
        return None;
    }
    let block = std::mem::take(body);
    params.clear();
    params_def.clear();
    if super::loop_bind::takes_no_positional(&defs) {
        *param = Some(CAPTURE_ELEM.to_string());
        **param_def = Some(hidden_elem());
        let elem = Expr::BareWord(CAPTURE_ELEM.to_string());
        *body = super::loop_bind::call_pointy(defs, block, vec![elem]);
        return Some(out);
    }
    let (named, mut positional): (Vec<_>, Vec<_>) = defs.into_iter().partition(is_named);
    *body = super::loop_bind::call_pointy(named, block, Vec::new());
    // A lone slurpy stays in the list, which is where the loop binds one.
    if positional.len() == 1 && !positional[0].slurpy && !positional[0].onearg {
        let def = positional.remove(0);
        *param = Some(def.name.clone());
        **param_def = written.then_some(def);
    } else {
        *param = None;
        **param_def = None;
        *params = positional.iter().map(|def| def.name.clone()).collect();
        if written {
            *params_def = positional;
        }
    }
    Some(out)
}

/// The hidden sigilless parameter an iteration's element binds to.
// Cost: O(1).
fn hidden_elem() -> ParamDef {
    let mut elem = super::lower::positional_param(CAPTURE_ELEM);
    elem.block_param = true;
    elem.sigilless = true;
    elem
}

/// The declarations a lone capture parameter `def` makes of the block's one
/// argument `elem`: the capture itself, and what its sub-signature
/// (`|c ($a)`) takes out of it.
// Cost: O(p), p = the sub-signature's parameters.
pub(super) fn capture_binds(def: &ParamDef, elem: Expr) -> Vec<Stmt> {
    let capture = Expr::CaptureLiteral(vec![elem], true);
    let bind = |value: &Expr| super::pointy_bind::simple_pointy_bind(&def.name, value, true);
    let Some(sub_params) = &def.sub_signature else {
        return vec![bind(&capture)];
    };
    // The sub-signature reads a plain variable, not the term `c`.
    let mut out = vec![
        crate::param_destructure::decl_stmt(CAPTURE_PARTS.to_string(), capture),
        bind(&Expr::Var(CAPTURE_PARTS.to_string())),
    ];
    crate::param_destructure::destructure_declaring(CAPTURE_PARTS, sub_params, &mut out);
    out
}
