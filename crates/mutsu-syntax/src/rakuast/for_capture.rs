//! A `for` loop whose pointy signature has a capture parameter (`-> |c`,
//! `-> $a, |c`): the capture binds a `Capture` of the iteration's arguments
//! that no other parameter took (#22777).
//!
//! The loop binder (`Stmt::For`'s `param` / `params_def`) knows positional
//! parameters only. A lone `|c` takes one element per iteration (its arity is
//! 0, and a loop takes at least one), all of which the capture holds:
//! `\(elem)`. After positionals the capture holds nothing the chunk did not
//! hand them: `\()` (rakudo: `for 1, 2 -> $a, |c { say c }` prints `\()`).
//! So the capture becomes a declaration at the top of the body, and the loop
//! keeps only the positional parameters.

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
        params,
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
        let mut elem = super::lower::positional_param(CAPTURE_ELEM);
        elem.block_param = true;
        elem.sigilless = true;
        *out_param = Some(CAPTURE_ELEM.to_string());
        **out_param_def = Some(elem);
        let capture = Expr::CaptureLiteral(vec![Expr::BareWord(CAPTURE_ELEM.to_string())], true);
        *out_body = prepend_capture(&def.name, capture, body);
        return Some(out);
    }
    let position = params_def.iter().position(is_capture)?;
    let def = &params_def[position];
    // `-> $a, |c`: the positionals take the chunk, the capture nothing.
    let mut kept_names = params.clone();
    let mut kept_defs = params_def.clone();
    kept_defs.remove(position);
    if position < kept_names.len() {
        kept_names.remove(position);
    }
    let capture = Expr::CaptureLiteral(Vec::new(), true);
    let new_body = prepend_capture(&def.name, capture, body);
    match kept_defs.len() {
        // A lone positional keeps the single-parameter shape the parser
        // gives `-> $a`.
        1 => {
            *out_param = kept_names.pop();
            **out_param_def = kept_defs.pop();
            out_params.clear();
            out_params_def.clear();
        }
        _ => {
            *out_params = kept_names;
            *out_params_def = kept_defs;
        }
    }
    *out_body = new_body;
    Some(out)
}

/// `body` after a sigilless declaration of `name` bound to `capture`.
// Cost: O(b), b = statements of the body (moved once).
fn prepend_capture(name: &str, capture: Expr, body: &[Stmt]) -> Vec<Stmt> {
    let mut out = Vec::with_capacity(body.len() + 1);
    out.push(super::pointy_bind::simple_pointy_bind(name, &capture, true));
    out.extend(body.iter().cloned());
    out
}
