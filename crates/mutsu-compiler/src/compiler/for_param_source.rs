//! `for $x` over a parameter: whether `$x` is one item or its elements.
//!
//! Rakudo wraps the argument of `$x` in a Scalar only when the parameter's
//! nominal type relates to `Iterable`. `sub f(Positional $x) { for $x {...} }`
//! iterates the elements, `sub f(List $x)` sees one item. For a class, role or
//! subset the registry answers when the loop runs.

use super::*;
use crate::param_bind_shape::{ScalarParamBind, nominal_base, scalar_param_bind};

impl Compiler {
    /// Record `pd` when its type decides at run time how it binds.
    // Cost: O(t + len(tc)), t = the traits of `pd`, tc = its type.
    pub(super) fn note_nominal_scalar_param(&mut self, pd: &crate::ast::ParamDef) {
        if !pd.name.is_empty()
            && let Some(tc) = &pd.type_constraint
            && scalar_param_bind(pd) == ScalarParamBind::Nominal
        {
            self.nominal_scalar_params
                .insert(pd.name.clone(), nominal_base(tc).to_string());
        }
    }

    /// Whether `$name` is a parameter, of this routine or of one around it,
    /// that holds its argument without a Scalar.
    // Cost: O(1).
    pub(super) fn is_bare_param(&self, name: &str) -> bool {
        self.decont_scalar_params.contains(name)
            || self.enclosing_decont_scalar_params.contains(name)
                && !self.local_map.contains_key(name)
    }

    /// The type that decides whether the parameter `$name` holds its argument
    /// without a Scalar.
    // Cost: O(1).
    fn nominal_param_type(&self, name: &str) -> Option<&String> {
        self.nominal_scalar_params.get(name).or_else(|| {
            self.enclosing_nominal_scalar_params
                .get(name)
                .filter(|_| !self.local_map.contains_key(name))
        })
    }

    /// Tell `sub`, the compiler of a body inside this one, about the bare
    /// parameters it can name.
    // Cost: O(p), p = the parameters of the routines around `sub`.
    pub(super) fn pass_on_bare_params(&self, sub: &mut Compiler) {
        let inherited = |name: &str| !self.local_map.contains_key(name);
        sub.enclosing_decont_scalar_params.extend(
            self.enclosing_decont_scalar_params
                .iter()
                .filter(|name| inherited(name))
                .chain(&self.decont_scalar_params)
                .cloned(),
        );
        sub.enclosing_nominal_scalar_params.extend(
            self.enclosing_nominal_scalar_params
                .iter()
                .filter(|(name, _)| inherited(name))
                .chain(&self.nominal_scalar_params)
                .map(|(name, tc)| (name.clone(), tc.clone())),
        );
    }

    /// The source of `for $x` was compiled as the one-item list `normalized`:
    /// where the type of the parameter `$x` decides, let it take the elements.
    // Cost: O(1).
    pub(super) fn emit_for_nominal_param(&mut self, iterable: &Expr, normalized: &Expr) {
        if let Expr::Var(name) = iterable.peel_parens()
            && matches!(normalized, Expr::ArrayLiteral(_))
            && let Some(tc) = self.nominal_param_type(name).cloned()
        {
            let type_idx = self.code.add_constant(Value::str(tc));
            self.code.emit(OpCode::ForNominalParam(type_idx));
        }
    }
}
