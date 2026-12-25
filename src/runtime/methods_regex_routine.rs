//! `Regex`-as-`Routine` introspection: `.signature`, `.arity`, `.count`.
//!
//! A Raku `Regex` is a `Method`, so it answers the whole `Routine`
//! introspection surface — and the answer is never just the parameters the
//! declarator wrote. The signature of a declared regex carries the cursor
//! invocant (`Mu $::`) and the implicit `*%_` that every method signature
//! gets; a literal, which declares nothing at all, takes its cursor as an
//! unnamed positional:
//!
//! ```text
//! $ raku -e 'say rx/a/.signature.raku'
//! :(;; Mu $)
//! $ raku -e 'my $t = token ($x) { \d+ }; say $t.signature.raku'
//! :(Mu $:: Mu $x, *%_)
//! ```
//!
//! mutsu stores a regex as a pattern string, with (since #8293) an anonymous
//! declarator's parameters riding alongside it on the value itself
//! ([`Value::regex_signature`]); a grammar `token`/`rule`/`regex`'s live on
//! its `Registry::token_defs` `FunctionDef`. So the *declared* half was
//! already reachable from both shapes and only the synthesized half, plus a
//! dispatch entry point, was missing — mutsu answered `No such method` for
//! all three names. See #8318.

use crate::ast::ParamDef;
use crate::runtime::Interpreter;
use crate::value::Value;
use crate::value::signature::SigInfo;

impl Interpreter {


    /// `.signature` on a `Regex` *value* (a `/.../` or `rx/.../` literal, or an
    /// anonymous `token`/`rule`/`regex` term); `target` must be a regex, which
    /// the caller's match arm guarantees.
    ///
    /// TODO: the `Signature` is rebuilt on every read, so
    /// `$t.signature === $t.signature` is `False` where rakudo says `True`
    /// (and a mixin on it does not stick). `cached_sub_signature` is the
    /// mechanism for this, but every `SubSignatureKey` variant deliberately
    /// holds the `Arc` it keys on rather than its address -- a bare address
    /// aliased two unrelated declarations under `MUTSU_GC=on` -- and a
    /// NaN-boxed regex word hands out only a borrow of its payload. Keying on
    /// the pattern text is not a substitute: rakudo answers `False` for two
    /// textually identical declarations. Needs a key design, not a lookup:
    /// #8417, which covers the same gap on name-based `Routine` handles.
    pub(super) fn regex_value_signature(&self, target: &Value) -> Value {
        if let Some(regex_key) = target.regex_signature_cache_key() {
            let key = crate::value::signature::SubSignatureKey::from_regex(regex_key);
            if let Some(cached) = crate::value::signature::cached_sub_signature(&key) {
                return cached;
            }
            let info = regex_value_sig_info(target);
            let signature = crate::value::signature::make_signature_value(info, Some(self));
            crate::value::signature::cache_sub_signature(key, signature.clone());
            signature
        } else {
            // The caller only reaches this method for regex values. Keep the
            // result correct if a future representation falls outside the
            // owned-payload variants above.
            let info = regex_value_sig_info(target);
            crate::value::signature::make_signature_value(info, Some(self))
        }
    }

}

/// The full parameter list a declared regex's signature reports: the cursor
/// invocant, the declarator's own parameters, and the implicit `*%_`. The
/// invocant is `Mu` for a grammar's rule too (`G.^lookup('foo')` answers
/// `:(Mu $:: Mu $x, *%_)`).
// Cost: O(p), p = the declared parameters.
pub(super) fn regex_routine_param_defs(declared: &[ParamDef]) -> Vec<ParamDef> {
    let mut defs = Vec::with_capacity(declared.len() + 2);
    defs.push(crate::runtime::methods_classhow_lookup::make_invocant_param("Mu"));
    // `effective_method_param_defs` is the same helper that decides what
    // a method *body* sees, so a declarator that writes its own `*%foo`
    // does not get a second named slurpy here either.
    defs.extend(
        crate::method_signature_shared::effective_method_param_defs(declared, false)
            .into_iter()
            .map(with_nominal_type),
    );
    defs
}

/// [`regex_routine_param_defs`] as a `SigInfo`. A regex declares no
/// return type (`rx/a/.signature.returns` is `Mu`), so there is none to
/// thread.
// Cost: O(p), p = the declared parameters.
pub(super) fn regex_routine_sig_info(declared: &[ParamDef]) -> SigInfo {
    crate::value::signature::param_defs_to_sig_info(
        &regex_routine_param_defs(declared),
        None,
        crate::value::signature::SigHome::Routine,
    )
}

/// The signature a regex value declares, with the implicit `Mu` invocant:
/// what `.signature` renders and `.arity`/`.count` read (ADR-11276 §9.218).
// Cost: O(p), p = the regex's declared parameters.
pub(super) fn regex_value_sig_info(target: &Value) -> crate::value::signature::SigInfo {
    // A literal (`/a/`, `rx/a/`) is no declaration: its one parameter is an
    // unnamed positional past a `;;`.
    if target.regex_declared_source_arc().is_none() && target.regex_signature().is_none() {
        let mut cursor = crate::runtime::methods_classhow_lookup::make_invocant_param("Mu");
        cursor.is_invocant = false;
        cursor.multi_invocant = false;
        return crate::value::signature::param_defs_to_sig_info(
            &[cursor],
            None,
            crate::value::signature::SigHome::Routine,
        );
    }
    let declared = target.regex_signature();
    let declared = declared.as_deref().map(Vec::as_slice).unwrap_or(&[]);
    regex_routine_sig_info(declared)
}

/// A regex's untyped scalar parameter, which rakudo gives the type `Mu`
/// (`token ($x) {...}` answers `Mu $x`); an array, hash, callable or slurpy
/// one keeps its own form.
// Cost: O(1).
fn with_nominal_type(mut def: ParamDef) -> ParamDef {
    if !def.slurpy
        && !def.double_slurpy
        && !def.name.starts_with(['@', '%', '&'])
        && def.type_constraint.is_none()
        && def.type_capture.is_none()
        && def.literal_value.is_none()
        && def.sub_signature.is_none()
    {
        def.type_constraint = Some("Mu".to_string());
    }
    def
}
