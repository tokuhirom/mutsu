//! `.can(NAME)` and `.^can(NAME)` on an object of an ordinary user class, its
//! type object, or a plain scalar value such as an `Int` or a `Str` (#17552).
//!
//! `$obj.^can("m")` is `$obj.HOW.can($obj, "m")`, and `Mu.can("m")` asks the
//! same. For a receiver whose class has the default `ClassHOW` (no EXPORTHOW /
//! `new_type` metaclass in `class_how_values`) and declares no method of that
//! name itself, the general `CallMethod` / `CallMethodMut` path reached the
//! answer and its per-class memo only after the whole probe chain (~20k
//! instructions per call for `.^can`, ~25k for `.can`). Red's
//! `Red::Column.gist` asks `$!attr.package.HOW.^can("as")` for every column
//! it renders, and a user metaclass instance is exactly such a receiver: its
//! own class (`MetamodelX::Red::Model`) has the default metaclass.

use super::*;

impl Interpreter {
    /// Answer `.can(NAME)` or `.^can(NAME)` (unquoted, one positional
    /// argument), replacing the receiver and the argument on the stack with
    /// the result. `None` leaves the stack untouched and the call to the
    /// generic path.
    // Cost: O(1) amortized to decide (hash probes and memoized MRO probes); a
    // hit costs the probe of `mop_can`'s memo, O(1) amortized.
    pub(super) fn try_can_lane(
        &mut self,
        code: &CompiledCode,
        method: &str,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "can" || arity != 1 || quoted || self.accessor_ref().get() {
            return None;
        }
        let caret = match modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx))
        {
            None => false,
            Some("^") => true,
            Some(_) => return None,
        };
        if self.types.registry().method_name_ever_wrapped("can") {
            return None;
        }
        let len = self.stack.len();
        let target = self.stack.get(len.checked_sub(2)?)?.clone();
        let name = self.stack.last()?;
        // A plain name; a Pair would be a named argument, anything else is
        // left to the generic path's coercion.
        name.as_str()?;
        let class = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => target.builtin_scalar_type()?,
        };
        let builtin = !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Package(_)
        );
        {
            let registry = self.types.registry();
            if (!builtin && !registry.classes.contains_key(class.as_str()))
                || registry.class_has_custom_how(class.as_str())
            {
                return None;
            }
        }
        if Self::is_metamodel_how(&class) || !self.can_is_mus(&target, class, caret) {
            return None;
        }
        let name = self.stack.pop()?;
        self.stack.pop()?;
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "can-lane");
        Some(self.mop_can(vec![target, name]))
    }

    /// Whether `.can` (`.^can` with `caret`) on `target`, of class `class`, is
    /// the built-in one: neither the class nor a parent declares a method, or
    /// a `$.can`, that takes the call, and no metaclass finds methods itself.
    // Cost: O(1) amortized (memoized class probes).
    fn can_is_mus(&mut self, target: &Value, class: Symbol, caret: bool) -> bool {
        if caret {
            return !self.has_user_method_sym(class.as_str(), crate::sym!("^can"));
        }
        let can = crate::sym!("can");
        !self.types.find_method_for(target)
            && crate::builtins::native_base::redirect(target, "can").is_none()
            && !self.has_user_method_sym(class.as_str(), can)
            && self
                .resolve_user_method_or_accessor_sym(class.as_str(), can)
                .is_none()
    }
}
