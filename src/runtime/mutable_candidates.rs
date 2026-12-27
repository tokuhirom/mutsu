//! `X::Multi::NoMatch` for a call that only fails to pass a container.
//!
//! A candidate whose `is rw` parameter was given a value takes the call but
//! for that. Rakudo lists such candidates apart:
//!
//! ```text
//! Cannot resolve caller f(Int:D); the following candidates
//! match the type but require mutable arguments:
//!     (Int $x is rw)
//!
//! The following do not match for other reasons:
//!     (Str $x)
//! ```

use crate::ast::ParamDef;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

use super::Interpreter;

fn is_rw(param: &ParamDef) -> bool {
    param.traits.iter().any(|t| t == "rw")
}

/// `params` as they would be without `is rw`, when one of them has it.
// Cost: O(p), p = parameters.
fn without_rw(params: &[ParamDef]) -> Option<Vec<ParamDef>> {
    if !params.iter().any(is_rw) {
        return None;
    }
    let mut params = params.to_vec();
    for param in &mut params {
        param.traits.retain(|t| t != "rw");
    }
    Some(params)
}

/// What follows `Cannot resolve caller ...; `: the candidates `mutable`, which
/// need a container, and the `other` ones, sorted.
// Cost: O(c log c), c = candidates.
pub(crate) fn mutable_candidates_text(mutable: &[&str], mut other: Vec<&str>) -> String {
    let mut text = String::from(
        "the following candidates\nmatch the type but require mutable arguments:",
    );
    for signature in mutable {
        text.push_str("\n    ");
        text.push_str(signature);
    }
    if !other.is_empty() {
        other.sort_unstable();
        text.push_str("\n\nThe following do not match for other reasons:");
        for signature in other {
            text.push_str("\n    ");
            text.push_str(signature);
        }
    }
    text
}

/// [`mutable_candidates_text`] of `signatures`, of which `needs_container`
/// tells the ones that need a container; `None` when none does.
// Cost: as `mutable_candidates_text`.
fn split_text<'a>(signatures: impl Iterator<Item = (&'a str, bool)>) -> Option<String> {
    let (mutable, other): (Vec<_>, Vec<_>) = signatures.partition(|(_, needs)| *needs);
    if mutable.is_empty() {
        return None;
    }
    let text_of = |list: Vec<(&'a str, bool)>| list.into_iter().map(|(text, _)| text).collect();
    let mutable: Vec<&str> = text_of(mutable);
    Some(mutable_candidates_text(&mutable, text_of(other)))
}

impl Interpreter {
    /// The candidate listing of a multi sub call with `args`, when a candidate
    /// lacks only a container.
    // Cost: O(c) matches of a candidate against the call, c = candidates.
    pub(crate) fn mutable_sub_candidates(
        &mut self,
        candidates: &[(String, std::sync::Arc<crate::ast::FunctionDef>)],
        args: &[Value],
    ) -> Option<String> {
        let mut needs = Vec::with_capacity(candidates.len());
        for (_, def) in candidates {
            needs.push(match without_rw(&def.param_defs) {
                Some(params) => {
                    let mut relaxed = (**def).clone();
                    relaxed.param_defs = std::sync::Arc::new(params);
                    self.args_match_param_types_in_scope(args, &relaxed)
                        .unwrap_or(false)
                }
                None => false,
            });
        }
        split_text(candidates.iter().map(|(text, _)| text.trim_start()).zip(needs))
    }

    /// The `X::Multi::NoMatch` of a call of a class's multi method when a
    /// candidate lacks only a container.
    // Cost: O(c) matches of a candidate against the call, c = candidates.
    pub(crate) fn mutable_method_no_match(
        &mut self,
        target: &Value,
        class_name: &str,
        method_name: &str,
        args: &[Value],
        boundary_owner: Option<Symbol>,
    ) -> Option<RuntimeError> {
        let candidates = self.listed_method_candidates(class_name, method_name, boundary_owner);
        let mut needs = Vec::with_capacity(candidates.len());
        for (_, def) in &candidates {
            needs.push(match without_rw(&def.param_defs) {
                Some(params) => {
                    let mut relaxed = def.clone();
                    relaxed.param_defs = std::sync::Arc::new(params);
                    self.method_args_match_for_invocant(
                        class_name,
                        &relaxed,
                        args,
                        None,
                        Some(target),
                    )
                    .unwrap_or(false)
                }
                None => false,
            });
        }
        let text = split_text(candidates.iter().map(|(text, _)| text.as_str()).zip(needs))?;
        let signatures: Vec<String> = candidates.into_iter().map(|(text, _)| text).collect();
        let call = if super::call_value_profile::signatures_have_where(&signatures) {
            format!("{}: {}", self.call_value_text(target), self.call_values_profile(args))
        } else {
            let smiley = match target.view() {
                ValueView::Package(_) | ValueView::ParametricRole { .. } => ":U",
                _ => ":D",
            };
            format!(
                "{}{smiley}: {}",
                super::methods_signature_errors::declared_class_name(class_name),
                self.format_call_arg_profile(args)
            )
        };
        Some(super::methods_signature_errors::make_no_match_error_with_message(format!(
            "Cannot resolve caller {method_name}({call}); {text}"
        )))
    }
}
