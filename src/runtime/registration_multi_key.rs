//! The shared arity and type spelling of a registered multi candidate.

use crate::ast::ParamDef;

pub(crate) struct MultiCandidateKeyShape<'a> {
    pub(crate) arity: usize,
    pub(crate) types: Vec<&'a str>,
    pub(crate) has_types: bool,
}

/// Derive the multi key's signature once for ordinary registration and
/// validation of a recorded effect. Named and ordinary slurpy parameters do
/// not contribute to its arity; a `_capture` slurpy does.
// Cost: O(p), p = signature parameters.
pub(crate) fn multi_candidate_key_shape<'a>(
    params: &[String],
    param_defs: &'a [ParamDef],
) -> MultiCandidateKeyShape<'a> {
    let relevant = |p: &&ParamDef| {
        !p.named && (!p.slurpy || p.name == "_capture") && !p.is_capture_subsignature()
    };
    let types: Vec<&str> = param_defs
        .iter()
        .filter(relevant)
        .map(|p| p.type_constraint.as_deref().unwrap_or("Any"))
        .collect();
    let arity = if param_defs.is_empty() && !params.is_empty() {
        params.len()
    } else {
        types.len()
    };
    let has_types = types.iter().any(|name| *name != "Any");
    MultiCandidateKeyShape {
        arity,
        types,
        has_types,
    }
}
