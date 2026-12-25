//! What a light call runs between binding its positional parameters and the
//! body (ADR-23784 D2, D3): the default expressions of omitted parameters and
//! the `where` clauses, from left to right.
//!
//! The light bind checks every argument's type first and hands a call that
//! fails one to the general binder before any of this code has run, so
//! running the user's code after the whole bind keeps the general order, as
//! long as no expression can see a parameter that is declared later.

use std::sync::OnceLock;

use super::CompiledFunction;
use super::default_prologue_scan::{
    named_where_shape_ok, reads_no_later_parameter, scalar_param_shape_ok,
};
use crate::ast::ParamDef;
use crate::param_code::ParamCode;

/// The user code of one positional parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PrologueStep {
    /// The parameter's index.
    pub param: u32,
    /// An omitted argument's value is a default to evaluate.
    pub runs_default: bool,
    /// The parameter has a `where` clause.
    pub runs_where: bool,
    /// The default is an expression that opens no scope and does not name its
    /// own parameter, which a default sees as undefined: it needs no scoping
    /// of its own.
    pub simple_default: bool,
    /// A [`Self::simple_default`] that only combines constants and variables
    /// with built-in operators (`CompiledDeclExpr::is_operator_expression`).
    pub operator_default: bool,
}

/// The positional parameters' user code, in binding order.
#[derive(Debug, Default)]
pub struct PositionalPrologue {
    pub steps: Box<[PrologueStep]>,
    /// The parameters (by index, the first 64) an expression of `steps` reads:
    /// it finds them by name, so the bind has to put them in the env.
    pub reads_params: u64,
    /// The parameters of either kind (indices, in binding order) whose `where`
    /// clause a light named call runs.
    pub named_call_wheres: Box<[u32]>,
    /// Whether a clause of `named_call_wheres` may read a parameter by name.
    pub named_call_where_reads: bool,
}

impl PositionalPrologue {
    /// Whether a call with `given` arguments has a step to run. `wheres`: no
    /// dispatch has run the `where` clauses yet.
    // Cost: O(s), s = steps; O(1) for a routine without any.
    #[inline]
    pub fn runs(&self, given: usize, wheres: bool) -> bool {
        self.steps.iter().any(|step| step.runs(given, wheres))
    }

    /// Whether a step of a parameter before `param` runs.
    // Cost: O(s), s = steps.
    pub fn runs_before(&self, param: usize, given: usize, wheres: bool) -> bool {
        self.steps
            .iter()
            .any(|step| (step.param as usize) < param && step.runs(given, wheres))
    }
}

impl PrologueStep {
    // Cost: O(1).
    #[inline]
    fn runs(&self, given: usize, wheres: bool) -> bool {
        (self.runs_default && self.param as usize >= given) || (self.runs_where && wheres)
    }
}

/// A [`PositionalPrologue`] computed on first use; a clone starts empty.
#[derive(Debug, Default)]
pub struct PositionalPrologueMemo(OnceLock<PositionalPrologue>);

impl Clone for PositionalPrologueMemo {
    // Cost: O(1).
    fn clone(&self) -> Self {
        Self::default()
    }
}

/// Per parameter: whether its omitted value is a default expression the
/// prologue may evaluate. A constant default is a fill, not a step.
// Cost: O(p * (d + p)), p = parameters, d = size of a default expression.
pub fn positional_default_deferrable(param_defs: &[ParamDef]) -> Box<[bool]> {
    param_defs
        .iter()
        .enumerate()
        .map(|(i, pd)| {
            pd.default.as_ref().is_some_and(|default| {
                positional_shape_ok(pd) && reads_no_later_parameter(param_defs, i, default)
            })
        })
        .collect()
}

/// Whether the prologue may run the `where` clause of parameter `i`. A clause
/// that assigns an outer variable keeps the general binder, which carries the
/// write back to the caller; a regex match keeps it for the body's `$/`.
// Cost: O(w + p), w = size of the clause, p = parameters.
pub fn positional_where_deferrable(param_defs: &[ParamDef], i: usize) -> bool {
    where_deferrable(param_defs, i, positional_shape_ok)
}

/// [`positional_where_deferrable`] for a named parameter of a light named
/// call.
// Cost: as `positional_where_deferrable`.
pub fn named_where_deferrable(param_defs: &[ParamDef], i: usize) -> bool {
    where_deferrable(param_defs, i, named_where_shape_ok)
}

// Cost: O(w + p), w = size of the clause, p = parameters.
fn where_deferrable(param_defs: &[ParamDef], i: usize, shape_ok: fn(&ParamDef) -> bool) -> bool {
    let pd = &param_defs[i];
    pd.where_constraint.as_ref().is_some_and(|clause| {
        shape_ok(pd)
            && !pd.where_is_regex_match()
            && pd
                .code
                .chunks()
                .and_then(|chunks| chunks.where_chunk.as_ref())
                .is_some_and(|chunk| {
                    chunk.code.free_var_writes.is_empty()
                        && chunk.code.free_var_container_writes.is_empty()
                })
            && reads_no_later_parameter(param_defs, i, clause)
    })
}

/// Whether `code` may read the parameter `pd`. A term (`\x`) and a routine
/// call (`c()` of a `&c`) are not among its free variables, so a parameter
/// they could name counts as read.
// Cost: O(f), f = free variables of `code`.
fn may_read_parameter(code: &super::CompiledCode, pd: &ParamDef) -> bool {
    let name = pd.name.as_str();
    if pd.sigilless || name.starts_with('&') {
        return true;
    }
    let bare = name.trim_start_matches('$');
    code.free_var_syms
        .iter()
        .any(|sym| sym.with_str(|free| free == name || free == bare))
}

/// A plain `$x`, or an untyped `&c`.
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
fn positional_shape_ok(pd: &ParamDef) -> bool {
    !pd.named
        && !pd.required
        && !pd.named_alias
        && pd.sub_signature.is_none()
        && match pd.name.strip_prefix('&') {
            Some(bare) => pd.type_constraint.is_none() && scalar_param_shape_ok(pd, bare),
            None => scalar_param_shape_ok(pd, &pd.name),
        }
}

impl CompiledFunction {
    /// The user code a light call of this routine runs before the body.
    // Cost: O(1) after the first call per routine; that one costs O(p * (e +
    // p)), p = parameters, e = size of their expressions.
    #[inline]
    pub fn positional_prologue(&self) -> &PositionalPrologue {
        self.positional_prologue_memo
            .0
            .get_or_init(|| self.compute_positional_prologue())
    }

    // Cost: O(p * (e + p)), p = parameters, e = size of their expressions.
    fn compute_positional_prologue(&self) -> PositionalPrologue {
        let defs = &self.param_defs;
        if defs
            .iter()
            .all(|pd| pd.default.is_none() && pd.where_constraint.is_none())
        {
            return PositionalPrologue::default();
        }
        let deferrable = positional_default_deferrable(defs);
        let mut steps = Vec::new();
        let mut reads_params = 0u64;
        for (i, pd) in defs.iter().enumerate() {
            // An `is raw` parameter keeps the container a default gives.
            let simple_chunk = pd
                .code
                .chunks()
                .and_then(|chunks| chunks.default_chunk.as_ref())
                .filter(|chunk| {
                    pd.traits.iter().all(|t| t != "raw")
                        && chunk.opens_no_scope()
                        && !may_read_parameter(&chunk.code, pd)
                });
            let step = PrologueStep {
                param: i as u32,
                runs_default: deferrable[i]
                    && self.param_const_fills.get(i).is_none_or(Option::is_none),
                runs_where: positional_where_deferrable(defs, i),
                simple_default: simple_chunk.is_some(),
                operator_default: simple_chunk.is_some_and(|c| c.is_operator_expression()),
            };
            if !step.runs_default && !step.runs_where {
                continue;
            }
            steps.push(step);
            let Some(chunks) = pd.code.chunks() else {
                reads_params = u64::MAX;
                continue;
            };
            for chunk in chunks.default_chunk.iter().chain(&chunks.where_chunk) {
                // An expression with a body of its own may name more than its
                // free variables say.
                if chunk.code.needs_reflective_capture || !chunk.code.stmt_pool.is_empty() {
                    reads_params = u64::MAX;
                }
                for (j, other) in defs.iter().enumerate().take(64) {
                    if may_read_parameter(&chunk.code, other) {
                        reads_params |= 1 << j;
                    }
                }
            }
        }
        let named_call_wheres: Box<[u32]> = (0..defs.len())
            .filter(|&i| positional_where_deferrable(defs, i) || named_where_deferrable(defs, i))
            .map(|i| i as u32)
            .collect();
        let named_call_where_reads = named_call_wheres.iter().any(|&i| {
            defs[i as usize]
                .code
                .chunks()
                .and_then(|chunks| chunks.where_chunk.as_ref())
                .is_none_or(|chunk| {
                    chunk.code.needs_reflective_capture
                        || !chunk.code.stmt_pool.is_empty()
                        // A rename binds names of its own.
                        || defs.iter().any(|pd| {
                            pd.sub_signature.is_some() || may_read_parameter(&chunk.code, pd)
                        })
                })
        });
        PositionalPrologue {
            steps: steps.into(),
            reads_params,
            named_call_wheres,
            named_call_where_reads,
        }
    }
}
