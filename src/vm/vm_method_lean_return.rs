//! A lean method frame's user-class return spec (`method m(--> Node)`).
//!
//! `lean_frame_eligible_with` admits a return spec that names a user class
//! nothing in the owner's scope renames, as it admits such a class for a lean
//! parameter. The finalize then passes a plain instance of exactly that class
//! without the full return check, and hands every other result to it.

use super::vm_method_lean_frame::{lean_type_ok, plain_class_name};
use super::*;

/// Whether the return spec `spec` of a lean method names a user class:
/// spelled as a plain class name, optionally with the `:D` smiley,
/// registered as a class that is no role, subset or enum. Such a spec's check passes an instance of exactly that
/// class, which [`crate::vm::vm_method_lean_return::lean_return_passes_user_class`] answers per
/// call.
// Cost: O(k) in the length of `spec`, plus four registry probes.
pub(super) fn lean_user_class_return(interp: &Interpreter, spec: &str) -> bool {
    let base = user_class_return_base(spec);
    !lean_type_ok(spec) && plain_class_name(base) && interp.types.is_lean_nominal_class(base)
}

/// The class a user-class return spec names: `spec` itself, or `Node` for
/// `Node:D`. Every instance is defined, so an instance of exactly `Node`
/// passes `--> Node:D` as it passes `--> Node`.
// Cost: O(1).
fn user_class_return_base(spec: &str) -> &str {
    spec.strip_suffix(":D").unwrap_or(spec)
}

/// Whether a lean method's result `outcome` passes its return spec `spec`
/// without the full check: `spec` was admitted as a user class
/// ([`lean_user_class_return`], so it is no builtin type name or literal)
/// and the result is a plain instance of exactly that class. A subclass
/// instance, a type object, `Nil`, a `Failure`, a container or a proxy
/// takes the full return check, as a lean parameter's argument takes the
/// general binder.
// Cost: O(k), k = length of `spec` (one string compare).
pub(super) fn lean_return_passes_user_class(
    spec: &str,
    outcome: &Result<Value, RuntimeError>,
) -> bool {
    let Ok(v) = outcome else {
        return false;
    };
    !lean_type_ok(spec)
        && !matches!(spec, "Nil" | "True" | "False" | "Empty")
        && !v.is_container_ref()
        && !v.is_proxy_value()
        && matches!(
            v.view(),
            ValueView::Instance { class_name, .. }
                if class_name.as_str() == user_class_return_base(spec)
        )
}
