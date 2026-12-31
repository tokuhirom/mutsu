//! Which omitted parameters a fast binder may hand to a *default prologue*
//! (ADR-15737 D1): the defaults it evaluates inside the callee frame, after
//! every parameter is bound, instead of sending the call to the general
//! binder. Used by the method fast binder (`vm_method_default_prologue`) and
//! the light named-call plan ([`crate::opcode::NamedParamBind::deferred`]).

use crate::ast::{Expr, ParamDef};
use crate::ast_visit::{NameKind, Visit, walk_expr};
use crate::param_code::ParamCode;

/// Whether `pd`'s shape is one the default prologue binds: a `$` scalar
/// (positional or named, never an alias or an attributive one), a plain
/// positional `@`/`%` ([`crate::opcode::FastParamCheck::defaulted_aggregate_sigil`]) or `&`
/// ([`crate::opcode::FastParamCheck::is_defaulted_code`]), or a plain
/// named `@`/`%`/`&` ([`crate::opcode::FastParamCheck::plain_named_sigil`]), with a
/// precompiled or constant default, no trait but `is copy` / `is raw`, and no
/// constraint the default's binding would have to do more than type-check
/// and coerce.
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
pub fn default_prologue_shape_ok(pd: &ParamDef) -> bool {
    pd.default.as_ref().is_some_and(|default| {
        pd.code
            .chunks()
            .is_some_and(|code| code.default_chunk.is_some())
            || crate::opcode::CompiledFunction::constant_default_value(default).is_some()
    }) && !pd.named_alias
        && pd.sub_signature.is_none()
        && (deferrable_param_shape_ok(pd)
            || crate::opcode::FastParamCheck::defaulted_aggregate_sigil(pd).is_some()
            || crate::opcode::FastParamCheck::is_defaulted_code(pd)
            || (!pd.required && crate::opcode::FastParamCheck::plain_named_sigil(pd).is_some()))
}

/// [`default_prologue_shape_ok`] without its two parts that differ between
/// the binders: that the default is already compiled (the light named-call
/// plan is built before its parameters' chunks are, and checks the chunk at
/// the call) and that the parameter is no rename (the light plan binds a
/// plain one's leaf).
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
fn deferrable_param_shape_ok(pd: &ParamDef) -> bool {
    pd.default.is_some()
        && pd.where_constraint.is_none()
        && !pd.required
        && scalar_param_shape_ok(pd, &pd.name)
}

/// Whether the light named-call prologue can check `pd`'s `where` clause: a
/// plain named scalar that is no rename.
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
pub(super) fn named_where_shape_ok(pd: &ParamDef) -> bool {
    pd.named
        && pd.where_constraint.is_some()
        && !pd.named_alias
        && pd.sub_signature.is_none()
        && scalar_param_shape_ok(pd, &pd.name)
}

/// The part of the shape a default and a `where` clause share: a plain scalar
/// parameter, `name` its name without a sigil the caller has dealt with.
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
pub(super) fn scalar_param_shape_ok(pd: &ParamDef, name: &str) -> bool {
    !pd.is_invocant
        && !pd.sigilless
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.onearg
        && !pd.is_does_target()
        && pd.outer_sub_signature.is_none()
        && pd.code_signature.is_none()
        && pd.literal_value.is_none()
        && pd.shape_constraints.is_none()
        && pd.type_capture.is_none()
        && pd.captured_type_name().is_none()
        && name != "_"
        && name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        && pd
            .traits
            .iter()
            .all(|t| matches!(t.as_str(), "copy" | "raw"))
        && pd.type_constraint.as_deref().is_none_or(|tc| {
            // A coercion or a native constraint binds a converted value
            // whose conversion only the general binder performs.
            !tc.contains('(')
                && tc.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
                && !crate::qualified::is_type_capture(tc)
        })
}

/// Per parameter of `param_defs`: whether its default may be deferred to the
/// prologue. Its shape must be one the prologue binds
/// ([`default_prologue_shape_ok`]) and its default must read no name a LATER
/// parameter declares, nor names by string (`EVAL`).
// Cost: O(p * (d + p)), p = parameters, d = size of a default expression;
// computed once per method (`MethodDef::default_prologue`).
pub fn default_prologue_safety(param_defs: &[ParamDef]) -> Box<[bool]> {
    deferral_scan(param_defs, default_prologue_shape_ok)
}

/// Per parameter of `param_defs`: whether the light named-call plan may defer
/// an omitted NAMED parameter's default to its prologue
/// (`vm_call_light_named_prologue`). The shape is the method prologue's, except
/// that the default need not be compiled yet (the call checks its chunk) and a
/// plain rename (`:tol(:$tolerance) = 2 * $eps`) qualifies: the prologue binds
/// its one leaf variable.
// Cost: O(p * (d + p)), p = parameters, d = size of a default expression;
// computed once per routine, with its named-call plan.
pub fn light_named_default_deferrable(param_defs: &[ParamDef]) -> Box<[bool]> {
    deferral_scan(param_defs, |pd| {
        pd.named
            && (deferrable_param_shape_ok(pd)
                || (pd.default.is_some()
                    && !pd.required
                    && crate::opcode::FastParamCheck::plain_named_sigil(pd).is_some())
                || (pd.default.is_some() && named_where_shape_ok(pd) && !pd.required))
            && match pd.sub_signature.as_deref() {
                None => !pd.named_alias,
                Some(leaves) => {
                    pd.named_alias && pd.type_constraint.is_none() && plain_rename_leaf(leaves)
                }
            }
    })
}

/// Whether a rename's sub-signature is one plain `$` leaf variable
/// (`:tol(:$tolerance)`): untyped, undefaulted, no trait or constraint.
// Cost: O(1).
fn plain_rename_leaf(leaves: &[ParamDef]) -> bool {
    let [leaf] = leaves else {
        return false;
    };
    leaf.sub_signature.is_none()
        && leaf.type_constraint.is_none()
        && leaf.default.is_none()
        && leaf.where_constraint.is_none()
        && leaf.traits.is_empty()
        && !leaf.slurpy
        && !leaf.double_slurpy
        && !leaf.sigilless
        && leaf.code_signature.is_none()
        && leaf.outer_sub_signature.is_none()
        && leaf.captured_type_name().is_none()
        && leaf
            .name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
}

/// The walk both deferral tables share: `shape_ok` per parameter, then the
/// default must read no name a later parameter declares (a later rename's
/// leaf included), nor names by string.
// Cost: O(p * (d + p)), p = parameters, d = size of a default expression.
fn deferral_scan(param_defs: &[ParamDef], shape_ok: impl Fn(&ParamDef) -> bool) -> Box<[bool]> {
    param_defs
        .iter()
        .enumerate()
        .map(|(i, pd)| {
            if !shape_ok(pd) {
                return false;
            }
            let Some(default) = pd.default.as_ref() else {
                return false;
            };
            reads_no_later_parameter(param_defs, i, default)
        })
        .collect()
}

/// Whether `expr`, an expression of parameter `i`, reads no name a later
/// parameter declares (a later rename's leaf included), nor names by string.
// Cost: O(d + p), d = size of `expr`, p = parameters.
pub(super) fn reads_no_later_parameter(param_defs: &[ParamDef], i: usize, expr: &Expr) -> bool {
    reads_no_later_name(param_defs, i, expr, false)
}

/// [`reads_no_later_parameter`] for the `where` clause of parameter `i`: its
/// `$_` is the value under test, not a later `*%_` (every method has one).
// Cost: as `reads_no_later_parameter`.
pub(super) fn where_reads_no_later_parameter(
    param_defs: &[ParamDef],
    i: usize,
    clause: &Expr,
) -> bool {
    reads_no_later_name(param_defs, i, clause, true)
}

// Cost: as `reads_no_later_parameter`.
fn reads_no_later_name(param_defs: &[ParamDef], i: usize, expr: &Expr, own_topic: bool) -> bool {
    let later: Vec<&str> = param_defs[i + 1..]
        .iter()
        .flat_map(|later| {
            std::iter::once(later).chain(later.sub_signature.iter().flat_map(|sub| sub.iter()))
        })
        .filter(|later| !later.name.is_empty())
        .map(|later| bare_var_name(&later.name))
        .collect();
    let mut scan = DefaultNameScan {
        later: &later,
        own_topic,
        unsafe_name: false,
    };
    scan.visit_expr(expr);
    !scan.unsafe_name
}

/// A variable name without its sigils and twigil (`@a` → `a`, `$!x` → `x`),
/// so a parameter and a read of it compare equal however each spells it.
// Cost: O(1).
fn bare_var_name(name: &str) -> &str {
    name.trim_start_matches(['$', '@', '%', '&', '!', '.', '*', '^', ':', '?'])
}

/// The walk of [`default_prologue_safety`] (ADR-0137): does a default read a
/// later parameter's name, or reach names by string?
struct DefaultNameScan<'a> {
    later: &'a [&'a str],
    /// `$_` is bound for the expression itself.
    own_topic: bool,
    unsafe_name: bool,
}

impl<'ast> Visit<'ast> for DefaultNameScan<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.unsafe_name {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::Call | NameKind::UserRoutineCall if matches!(name, "EVAL" | "EVALFILE") => {
                self.unsafe_name = true;
            }
            NameKind::Var if self.own_topic && name == "_" => {}
            NameKind::Var
            | NameKind::ArrayVar
            | NameKind::HashVar
            | NameKind::CodeVar
            | NameKind::AssignTarget
            | NameKind::TempTarget => {
                let bare = bare_var_name(name);
                if self.later.contains(&bare) {
                    self.unsafe_name = true;
                }
            }
            _ => {}
        }
    }
}
