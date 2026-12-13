//! Render guards (ADR-21132 D5): the rendering calls (`.raku`, `.gist`, ...)
//! that a call-method op answers or refuses before the method table, because
//! the receiver is not an ordinary value: a Rakudo metarole or `NQPMu`, which
//! cannot render, and an itemized receiver, whose `$` wrapper `.raku` shows.
//! Named here so the call-method ops hold no method-name test for them
//! (ADR-21132 D6 condition 2).

use super::*;

/// Whether the call is `.raku` on an itemized receiver (`$(1, 2).raku`,
/// `$[1, 2]`), which renders its `$` wrapper through the dispatching
/// renderer instead of a row.
// Cost: O(1).
#[inline]
pub(crate) fn renders_itemized_raku(method: &str, target: &Value) -> bool {
    method == "raku" && crate::builtins::methods_0arg::raku_repr::raku_scalar_itemized(target)
}

impl Interpreter {
    /// Rendering (`.raku`, `.gist`) a Rakudo metarole (`Metamodel::Naming`), or
    /// a junction of them, dies: it is an NQP-level object whose `HOW` has no
    /// `find_method`. `Kind`'s naming relies on that to fall back to the type
    /// name (`Kind[Junction]`).
    // Cost: O(v), v = values of a junction target; O(1) otherwise.
    pub(crate) fn metarole_render_failure(
        method: &str,
        target: &Value,
    ) -> Result<(), RuntimeError> {
        // `NQPMu` (the bootstrap type of an unbound `my ::T $x`) has no `Mu`
        // methods beyond the meta-object ones; the native `gist`/`raku` lanes
        // would otherwise answer before the dispatcher's gate sees it.
        // Tag-probed: `view()` of a lazy Match would materialize it.
        if target.is_package_value()
            && matches!(target.view(), ValueView::Package(name) if name == crate::sym!("NQPMu"))
            && matches!(
                method,
                "raku" | "gist" | "perl" | "Str" | "say" | "put" | "print"
            )
        {
            return Err(
                crate::runtime::methods_signature_errors::make_method_not_found_error(
                    method, "NQPMu", false,
                ),
            );
        }
        if !matches!(method, "raku" | "gist") {
            return Ok(());
        }
        let is_metarole = |v: &Value| {
            matches!(v.view(), ValueView::Package(name)
                if crate::runtime::types::metamodel_how_roles::metarole_bare_name(name.as_str()).is_some())
        };
        let hit = match target.view() {
            ValueView::Junction { values, .. } => values.iter().any(is_metarole),
            _ => is_metarole(target),
        };
        if hit {
            return Err(RuntimeError::new(
                "Cannot find method 'find_method' on object of type NQPParametricRoleHOW",
            ));
        }
        Ok(())
    }
}
