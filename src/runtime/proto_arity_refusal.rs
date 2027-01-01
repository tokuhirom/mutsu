//! A declared `proto` refuses a call of the wrong arity, or with a named
//! argument it does not declare, before any candidate is tried (#20221,
//! #26019).
//!
//! Rakudo binds a call against the proto's signature first, so
//! `&cas($x)` (`proto cas(Mu $, Mu $, Mu $?, *%)`) dies with the proto's
//! "Too few positionals passed; expected 2 or 3 arguments but got 1", not
//! with "Cannot resolve caller", and `proto f($) {*}` refuses `f(1, :k)` with
//! "Unexpected named argument 'k' passed" whatever the candidates take. The
//! types of a `{*}`-only proto are not checked: a call that differs in them
//! only goes to the candidates.

use super::*;

impl Interpreter {
    /// The proto's arity error for `args` when `func` is a dispatcher value
    /// carrying its declared `proto` and that proto's positional arity
    /// refuses them; `None` otherwise.
    // Cost: O(p + a), p = proto parameters, a = arguments.
    pub(super) fn proto_arity_refusal(&self, func: &Value, args: &[Value]) -> Option<RuntimeError> {
        let ValueView::Sub(data) = func.view() else {
            return None;
        };
        let proto = [
            crate::symbol::wk::multi_dispatch_declared_proto(),
            crate::symbol::wk::multi_dispatch_proto(),
        ]
        .into_iter()
        .find_map(|key| data.env.get_sym(key).cloned())?;
        let ValueView::Sub(proto) = proto.view() else {
            return None;
        };
        proto_params_arity_refusal(&proto.param_defs, args)
    }

    /// The by-name form of [`Self::proto_arity_refusal`]: the arity error the
    /// proto declared for the family `name` gives `args`, or `None` when it
    /// has none or accepts them (#20269).
    // Cost: O(p + a) plus one proto lookup by name.
    pub(super) fn named_proto_arity_refusal(&self, name: &str, args: &[Value]) -> Option<RuntimeError> {
        let proto = self.resolve_proto_function(name)?;
        proto_params_arity_refusal(&proto.param_defs, args)
    }

}

/// The error a proto with parameters `params` gives `args` for the number of
/// positionals ("Too few/many positionals") or a named argument it does not
/// declare, or `None` when it accepts them.
// Cost: O(p + a * p) at most, p = proto parameters, a = arguments.
pub(crate) fn proto_params_arity_refusal(
    params: &[crate::ast::ParamDef],
    args: &[Value],
) -> Option<RuntimeError> {
    // A proto declared without a parameter list (`proto f {*}`) has no
    // arity of its own here.
    if params.is_empty() {
        return None;
    }
    // A capture parameter (`|`) takes any arguments.
    if params.iter().any(|p| p.onearg || (p.slurpy && p.sigilless)) {
        return None;
    }
    let positional = |p: &&crate::ast::ParamDef| {
        !p.named && !p.slurpy && !p.double_slurpy && !p.name.starts_with(':')
    };
    let required = params
        .iter()
        .filter(positional)
        .filter(|p| p.default.is_none() && !p.optional_marker)
        .count();
    let max = (!params
        .iter()
        .any(|p| p.slurpy && !p.name.starts_with('%')))
    .then(|| params.iter().filter(positional).count());
    // Only a bare `Pair` is a named argument; one in a variable or between
    // parentheses is positional.
    let got = args
        .iter()
        .filter(|a| !matches!(a.view(), ValueView::Pair(..)))
        .count();
    let message = if got < required {
        super::types::arity_message::too_few_positionals(required, max, got)
    } else if let Some(max) = max
        && got > max
    {
        super::types::arity_message::too_many_positionals(required, max, got)
    } else {
        let takes_any_named = || {
            params
                .iter()
                .any(|p| p.slurpy && p.name.starts_with('%'))
        };
        let unexpected = args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(key, _) if !Interpreter::named_arg_consumed(params, key) => Some(key),
            _ => None,
        });
        match unexpected {
            Some(key) if !takes_any_named() => format!("Unexpected named argument '{key}' passed"),
            _ => return None,
        }
    };
    Some(RuntimeError::new(message))
}
