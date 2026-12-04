//! A captured dispatcher's declared `proto` refuses a call of the wrong arity
//! before any candidate is tried (#20221).
//!
//! Rakudo binds a call against the proto's signature first, so
//! `&cas($x)` (`proto cas(Mu $, Mu $, Mu $?, *%)`) dies with the proto's
//! "Too few positionals passed; expected 2 or 3 arguments but got 1", not
//! with "Cannot resolve caller". A `{*}`-only proto is never run, so mutsu
//! checks its arity only when no candidate accepted the call. Its answer is
//! the same there: a call the proto refuses has no candidate either, since
//! each candidate's signature lies within the proto's.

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
        Self::proto_params_arity_refusal(&proto.param_defs, args)
    }

    /// The by-name form of [`Self::proto_arity_refusal`]: the arity error the
    /// proto declared for the family `name` gives `args`, or `None` when it
    /// has none or accepts them (#20269).
    // Cost: O(p + a) plus one proto lookup by name.
    pub(super) fn named_proto_arity_refusal(&self, name: &str, args: &[Value]) -> Option<RuntimeError> {
        let proto = self.resolve_proto_function(name)?;
        Self::proto_params_arity_refusal(&proto.param_defs, args)
    }

    /// The "Too few/many positionals" error a proto with parameters `params`
    /// gives `args`, or `None` when its positional arity accepts them.
    // Cost: O(p + a), p = proto parameters, a = arguments.
    fn proto_params_arity_refusal(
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
        let got = args
            .iter()
            .filter(|a| !a.unwrap_varref().is_any_pair_value())
            .count();
        let message = if got < required {
            super::types::arity_message::too_few_positionals(required, max, got)
        } else if let Some(max) = max
            && got > max
        {
            super::types::arity_message::too_many_positionals(required, max, got)
        } else {
            return None;
        };
        Some(RuntimeError::new(message))
    }
}
