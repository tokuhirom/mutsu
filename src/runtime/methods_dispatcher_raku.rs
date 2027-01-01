//! `.raku` of a multi dispatcher.
//!
//! A routine with `multi` candidates is, as a *value*, its dispatcher: the
//! `proto` the source declared, or the one Rakudo generates when it declared
//! none. Rakudo spells it as that proto, never as a candidate or a bare body:
//!
//! ```raku
//! proto sub hs (|) { * }; multi sub hs(@a) { 1 }
//! say &hs.raku;    # proto sub hs (|) {*}
//! ```
//!
//! A declared proto shows its own signature; a protoless multi shows the
//! generated proto's, `(|)`.

use super::*;
use crate::symbol::Symbol;
use crate::value::signature::{SigHome, make_signature_value, param_defs_to_sig_info};

impl Interpreter {
    /// The signature of the dispatcher that `package`/`name` names, or `None`
    /// when it names no multi: neither a proto nor any candidate is registered
    /// under it. A declared proto answers its own signature; a protoless multi
    /// answers the generated proto's, `(|)`. Rakudo's `.signature`,
    /// `.arity` and `.count` on a dispatcher are this, never its candidates'.
    ///
    /// `name` may already be package-qualified (a `&Pkg::name` handle), in
    /// which case it spells the whole registry key.
    // Cost: O(f + p), f = registered functions (the candidate scan of
    // `routine_candidate_subs`, run only when no proto is declared),
    // p = proto parameters.
    pub(super) fn dispatcher_signature(&mut self, package: &str, name: &str) -> Option<Value> {
        let proto = self.dispatcher_proto(package, name);
        // A plain (non-multi) sub is listed among the candidates too; only a
        // `multi` one makes the name a dispatcher.
        if proto.is_none()
            && !self
                .routine_candidate_subs(package, name)
                .iter()
                .any(|c| match c.view() {
                    ValueView::Sub(data) => data.env.contains_key("__mutsu_is_multi_candidate"),
                    _ => false,
                })
        {
            return None;
        }
        Some(self.proto_signature_value(proto.as_ref()))
    }


    /// The signature of a materialized dispatcher `Sub` (`&name` of a `multi
    /// sub`, carrying its candidates), or `None` when `data` is not one. A
    /// multi *method*'s dispatcher keeps its candidate-based answers.
    // Cost: O(f + p), as `dispatcher_signature`.
    pub(super) fn sub_dispatcher_signature(
        &mut self,
        data: &crate::value::SubData,
    ) -> Option<Value> {
        let disp_name = multi_sub_dispatcher_name(data)?;
        // A dispatcher over a built-in operator's user candidates stands for
        // the operator: its signature is the operator's, which
        // `with_builtin_operator_fallback` gave it (#13792).
        if data
            .env
            .get_sym(crate::symbol::wk::multi_dispatch_builtin_fallback())
            .is_some()
        {
            return Some(make_signature_value(
                param_defs_to_sig_info(&data.param_defs, None, SigHome::Routine),
                Some(self),
            ));
        }
        // The proto the dispatcher was built with is its own, wherever the
        // name now resolves (a candidate `add_dispatchee` registered under the
        // name generates a protoless family there).
        for key in [
            crate::symbol::wk::multi_dispatch_declared_proto(),
            crate::symbol::wk::multi_dispatch_proto(),
        ] {
            if let Some(proto) = data.env.get_sym(key)
                && let ValueView::Sub(proto) = proto.view()
            {
                return Some(self.sub_signature_value(&proto));
            }
        }
        if let Some(sig) = self.dispatcher_signature(data.package.as_str(), &disp_name) {
            return Some(sig);
        }
        // The name's own scope has popped (an imported multi used after its
        // import scope ended): only the captured candidates are left, so the
        // dispatcher is answered as the generated proto.
        // TODO: capture the declared proto alongside the candidates of every
        // dispatcher, not only a candidate-less one (`with_declared_proto`).
        data.env
            .contains_key("__mutsu_multi_dispatch_candidates")
            .then(|| self.proto_signature_value(None))
    }

    /// Whether `data` is the dispatcher of a `multi sub` family that declares
    /// no proto, so that [`Self::sub_dispatcher_signature`] answers `(|)`.
    // Cost: O(1) expected (the proto lookup).
    pub(super) fn is_dispatcher_without_proto(&mut self, data: &crate::value::SubData) -> bool {
        use crate::symbol::wk;
        let own = [
            wk::multi_dispatch_builtin_fallback(),
            wk::multi_dispatch_declared_proto(),
            wk::multi_dispatch_proto(),
        ];
        data.env.contains_key_sym(wk::multi_dispatch_candidates())
            && !own.into_iter().any(|key| data.env.contains_key_sym(key))
            && multi_sub_dispatcher_name(data)
                .is_some_and(|name| self.dispatcher_proto(data.package.as_str(), &name).is_none())
    }

    /// The signature value of `proto`, or of the proto Rakudo generates for a
    /// protoless multi (`(|)`) when there is none.
    // Cost: O(p), p = proto parameters.
    pub(super) fn proto_signature_value(&self, proto: Option<&FunctionDef>) -> Value {
        let (defs, return_type) = match proto {
            Some(def) if def.param_defs.is_empty() => (
                def.params
                    .iter()
                    .map(|p| ParamDef::plain_positional(p))
                    .collect::<Vec<_>>(),
                def.return_type.clone(),
            ),
            Some(def) => (def.param_defs.as_ref().clone(), def.return_type.clone()),
            None => {
                let mut capture = ParamDef::plain_positional("_capture");
                capture.slurpy = true;
                capture.required = false;
                (vec![capture], None)
            }
        };
        make_signature_value(param_defs_to_sig_info(&defs, return_type, SigHome::Routine), Some(self))
    }

    /// The proto declared for `package`/`name` (qualified key first, then the
    /// bare name), if any.
    // Cost: O(1) amortized (registry lookups).
    fn dispatcher_proto(&mut self, package: &str, name: &str) -> Option<FunctionDef> {
        let key = if crate::qualified::is_qualified(Symbol::intern(name)) {
            name.to_string()
        } else {
            crate::qualified::qualified(Symbol::intern(package), Symbol::intern(name))
                .as_str()
                .to_string()
        };
        self.resolve_proto_function(&key)
            .or_else(|| self.resolve_proto_function(name))
    }

    /// The `.raku` of `value` when it is a multi sub's dispatcher -- a
    /// `Routine` handle naming a multi, or a `Sub` carrying its candidates --
    /// and `None` for anything else.
    // Cost: O(f + p), as `dispatcher_signature`.
    pub(crate) fn routine_dispatcher_raku(&mut self, value: &Value) -> Option<String> {
        match value.view() {
            ValueView::Routine { package, name, .. } => {
                self.dispatcher_raku(package.as_str(), name.as_str())
            }
            ValueView::Sub(data) => {
                let disp_name = multi_sub_dispatcher_name(&data)?;
                self.dispatcher_raku(data.package.as_str(), &disp_name)
            }
            _ => None,
        }
    }

    /// The `.raku` of the dispatcher that `package`/`name` names, or `None`
    /// when it names no multi, so the caller falls through to the
    /// plain-routine rendering.
    // Cost: O(f + p), as `dispatcher_signature`.
    pub(super) fn dispatcher_raku(&mut self, package: &str, name: &str) -> Option<String> {
        let sig = self.dispatcher_signature(package, name)?;
        Some(Self::proto_raku(name, &sig))
    }

    /// The `.raku` of the dispatcher `name` with the signature `sig`.
    // Cost: O(k), k = length of the name and the signature's text.
    pub(super) fn proto_raku(name: &str, sig: &Value) -> String {
        let gist = match sig.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get("gist")
                .map(Value::to_string_value)
                .unwrap_or_else(|| "()".to_string()),
            _ => "()".to_string(),
        };
        let bare = crate::qualified::unqualified_part(Symbol::intern(name));
        let (declarator, _) = super::methods_code_render::declarator_and_class(bare);
        format!("proto {declarator} {} {gist} {{*}}", bare.as_str())
    }
}

/// The name a materialized multi *sub* dispatcher (`&name`, carrying its
/// candidates) dispatches on; `None` for any other `Sub`, a multi method's
/// dispatcher included.
// Cost: O(1).
fn multi_sub_dispatcher_name(data: &crate::value::SubData) -> Option<String> {
    let ValueView::Str(disp_name) = data.env.get("__mutsu_multi_dispatch_name")?.view() else {
        return None;
    };
    if matches!(
        data.env.get("__mutsu_callable_type").map(Value::view),
        Some(ValueView::Str(kind)) if matches!(kind.as_str(), "Method" | "Submethod")
    ) {
        return None;
    }
    Some(disp_name.to_string())
}
