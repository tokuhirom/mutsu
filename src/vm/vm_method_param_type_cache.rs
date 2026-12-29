//! A method's typed parameters, resolved once per routine (ADR-21102 extended
//! to parameters): the fast binder reads each typed parameter's resolved
//! constraint and the instance memo's key for it from the method body's
//! cache instead of re-resolving the spelling and re-reading the scope to
//! admit it to the memo on every call.

use super::*;
use crate::opcode::inline_param_admission::InlineParamAdmission;

impl Interpreter {
    /// The method compiled to `cc`'s per-parameter type keys for `owner`,
    /// filled on the first call of the registry generation, or `None` when
    /// some parameter's constraint may name a binding an activation makes
    /// (`CompiledCode::param_types_capture_free`). Index `i` is the key of
    /// `param_defs[i]`. A sub's light binder asks it too, with the routine's
    /// declaring package as `owner_sym` (ADR-22584).
    // Cost: one lock on a hit in the same generation and owner; else one
    // resolution and one memo admission per typed parameter.
    pub(super) fn routine_param_type_keys(
        &mut self,
        cc: &CompiledCode,
        owner_sym: Symbol,
        param_defs: &[crate::ast::ParamDef],
    ) -> Option<crate::opcode::ParamTypeKeys> {
        if !cc.param_types_capture_free {
            return None;
        }
        let generation = self.types.registry_write_generation();
        if let Some(keys) = cc.param_type_cache.get(generation, owner_sym) {
            // A resolution rule the cache does not know about shows up here
            // in a debug build instead of silently diverging.
            #[cfg(debug_assertions)]
            for (pd, key) in param_defs.iter().zip(keys.iter()) {
                if let (Some(key), Some(tc)) = (key, pd.type_constraint.as_deref()) {
                    debug_assert_eq!(
                        &*key.resolved,
                        &*self.resolved_param_constraint_cow(pd, tc),
                        "ADR-21102: cached parameter type of a capture-free method diverged"
                    );
                }
            }
            return Some(keys);
        }
        let keys: crate::opcode::ParamTypeKeys = param_defs
            .iter()
            .map(|pd| {
                let tc = pd.type_constraint.as_deref().filter(|_| !pd.is_invocant)?;
                let resolved: std::sync::Arc<str> =
                    self.resolved_param_constraint_cow(pd, tc).into();
                let memo = self.declared_type_memo_key(&resolved);
                let inline = self.inline_param_admission(&resolved);
                let omitted = (pd.named
                    && pd.default.is_none()
                    && !pd.required
                    && !resolved.contains(":D")
                    && (matches!(memo, Some((_, false)))
                        || matches!(
                            inline,
                            Some(
                                InlineParamAdmission::Enum { .. }
                                    | InlineParamAdmission::Identity(_)
                            )
                        )))
                .then(|| self.omitted_optional_param_value(pd));
                Some(crate::opcode::ParamTypeKey {
                    resolved,
                    memo,
                    inline,
                    omitted,
                })
            })
            .collect();
        // Resolution or the keys' admission may have written the registry:
        // the entry is only good for the generation it was computed in.
        if self.types.registry_write_generation() == generation {
            cc.param_type_cache
                .set(generation, owner_sym, std::sync::Arc::clone(&keys));
        }
        Some(keys)
    }
}
