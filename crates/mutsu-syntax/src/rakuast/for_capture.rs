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

use crate::ast::{Expr, ParamDef, Stmt};

/// The hidden parameter a lone capture's element is bound to.
const CAPTURE_ELEM: &str = "__for_capture_elem";

/// Whether `def` is a capture parameter (`|c`).
// Cost: O(1).
fn is_capture(def: &ParamDef) -> bool {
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
        let capture = Expr::CaptureLiteral(vec![Expr::BareWord(CAPTURE_ELEM.to_string())], true);
        *out_body = prepend_capture(&def.name, capture, body);
        return Some(out);
    }
    if !params_def.iter().any(is_capture) {
        return None;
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
        Expr::BareWord(CAPTURE_ELEM.to_string()),
    );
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

/// `body` after a sigilless declaration of `name` bound to `capture`.
// Cost: O(b), b = statements of the body (moved once).
fn prepend_capture(name: &str, capture: Expr, body: &[Stmt]) -> Vec<Stmt> {
    let mut out = Vec::with_capacity(body.len() + 1);
    out.push(super::pointy_bind::simple_pointy_bind(name, &capture, true));
    out.extend(body.iter().cloned());
    out
}
