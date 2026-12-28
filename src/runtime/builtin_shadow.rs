//! The one shadow query: does a user-level declaration take a call from the
//! built-in method row it would otherwise reach (ADR-11276 §2.3, §2.4)?
//!
//! Rakudo has no such question: a built-in method is an ordinary method in
//! its class's method table, and resolution walks the receiver's MRO once.
//! mutsu's built-in rows live in their own table, so every entry that can
//! answer a call from a row (the interpreter's `call_method_with_values`, the
//! VM's `try_native_method`, and the `CallMethod`/`CallMethodMut` lanes) asks
//! first whether something the program declared comes first. Until slice 5
//! each entry wrote its own copy of that question, and the copies drifted:
//! one counted a public accessor only for a quoted name, another ignored an
//! augmented multi that the built-in outranks. This is the one answer they
//! all read.
//!
//! What it does *not* decide is whether the receiver's own state needs the
//! interpreter (a lazy `Seq` body, a `Proxy`, a computed exception message):
//! those are receiver guards, which stay with each entry.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Whether a declaration of the program takes `target.method(|args)` from
    /// the built-in row: a method (or a public or class-scoped accessor) of
    /// the receiver's class or a role it does, a role
    /// mixed into the receiver, an `augment` or `.wrap` of the built-in type
    /// it is, or, for a `Cool`-only name the class lacks, its `handles *` or
    /// `FALLBACK`. A MOP macro's name is no exception: the plain macro call
    /// never dispatches (ADR-22082), so every call that does is ordinary.
    // Cost: O(1) amortized: each probe is memoized per `(class, method)` for
    // one registry write generation; a miss is O(d), d = MRO depth.
    pub(crate) fn user_shadows_builtin(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let name = method.as_str();
        // A deferral (`nextsame`/`callsame`) into the built-in method runs it
        // for exactly this receiver: nothing shadows it there.
        if self.dispatch.native_base_bypass_hit(target, method) {
            return Ok(false);
        }
        // A rule is a method of its grammar.
        if self.rule_shadows_core_method(target, method) {
            return Ok(true);
        }
        // A lazy Match dispatches under its cursor's class (a grammar's own
        // methods come first); `view()` would materialize it.
        if target.is_lazy_match_value() {
            let owner = Symbol::intern(target.match_dispatch_class());
            return Ok(self.instance_class_shadows_builtin(owner, method, args));
        }
        // The built-in iterator's protocol rows outrank the default methods
        // of the Iterator role it composes. Those defaults are registered as
        // class methods, so the general instance probe would mistake them for
        // a user override. Only an augment or wrapper can override this
        // built-in instance; a user subclass has a different receiver shape.
        if matches!(
            target.receiver_shape(),
            Some(
                crate::value::DispatchShape::Iterator
                    | crate::value::DispatchShape::PredictiveIterator
            )
        ) {
            return Ok(self.native_lever_a_user_override_sym(target, method));
        }
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                if self.instance_class_shadows_builtin(class_name, method, args) {
                    return Ok(true);
                }
            }
            ValueView::Package(class_name) => {
                return self.package_shadows_builtin(target, class_name, method, args);
            }
            // A role with its arguments (`R[5].sum`) puns as the bare role does.
            ValueView::ParametricRole { base_name, .. } => {
                return Ok(self.types.role_declares_for_pun(base_name.as_str(), name)
                    || self.native_lever_a_user_override_sym(target, method));
            }
            // The `.VAR` object of a `Proxy` subclass (`class P is Proxy`) is
            // an instance of that class: its own methods come first, as an
            // instance's do (#14855). A plain read of the Proxy is not: the
            // call goes to the value it FETCHes.
            ValueView::Proxy {
                subclass: Some((class_sym, _)),
                var_object: true,
                ..
            } if self.instance_class_shadows_builtin(*class_sym, method, args) => {
                return Ok(true);
            }
            // A role mixed into a built-in value (`42 but R`, `my @a is R`):
            // its own `augment`ed type comes first too.
            ValueView::Mixin(inner, _) => {
                if self.native_lever_a_user_override_sym(target, method) {
                    return Ok(true);
                }
                // A mixin type object (`C.^mixin(R)`, `CArray[num64]`) is
                // its base class's type object first: a method the class
                // declares takes the call from the built-in row, as on the
                // bare type object (`CArray[num64].elems` dies with the
                // `:D` invocant error, #22932).
                if let ValueView::Package(class) = inner.view()
                    && self.package_shadows_builtin(inner, class, method, args)?
                {
                    return Ok(true);
                }
            }
            // An enum member: a role its enum composes (`enum E does R`)
            // comes before the enumeration roles' own rows.
            ValueView::Enum { .. } => {
                return Ok(self.types.enum_composes_role_method(target, name)
                    || self.native_lever_a_user_override_sym(target, method));
            }
            // A plain built-in receiver (`Array`, `Str`, a `Range`, ...): only
            // an `augment` or a `.wrap` of its type comes first.
            _ => {
                return Ok(self.native_lever_a_user_override_sym(target, method) && {
                    // An `augment`ed `multi` is ranked with the built-in
                    // candidates of the method (#12751).
                    let owner = self.dispatch_owner_name(target);
                    !self.builtin_candidate_outranks_user(target, owner, name, args)?
                });
            }
        }
        Ok(self.types.mixin_role_has_method(target, name)
            || self.mixin_wrapped_instance_has_method(target, name))
    }

    /// [`Self::user_shadows_builtin`] for an instance of `class`.
    // Cost: O(1) amortized, see `user_shadows_builtin`; a `Cool`-only name on a
    // class with `handles *`/`FALLBACK` adds an O(m) MRO walk, m = its classes.
    fn instance_class_shadows_builtin(
        &mut self,
        class: Symbol,
        method: Symbol,
        args: &[Value],
    ) -> bool {
        let cn = class.as_str();
        let name = method.as_str();
        // An augmented slurpy-only `multi` on a built-in ancestor ranks after
        // the built-in method, so it takes no call (#12751, #13509).
        ((self.grammar_has_user_method_memo(class, method)
            || self.resolve_user_method_or_accessor_of(class, method).is_some())
            && !self.user_candidates_all_outranked_by_builtin_sym(class, method))
            || self.types.class_scoped_accessor_shadows(cn, name, args)
            // A `Cool`-only name (`.uc`, `.flip`, ...) is not resolvable on a
            // plain `Any`-derived instance, so `handles *` / `FALLBACK` gets
            // it; name-gated first so the MRO walk runs only for those names.
            // A class that IS `Cool` (a grammar, whose matches are `Match`
            // objects, or `class C is Cool`) has those methods itself, so
            // they never reach its `FALLBACK` (Grammar::ABNF's `$/[0].comb`).
            || (crate::runtime::methods_native_bypass::cool_only_builtin_method(name)
                && self.class_has_wildcard_handles_or_fallback(cn)
                && !self.types.class_mro(cn).iter().any(|c| *c == crate::sym!("Cool")))
    }

    /// [`Self::user_shadows_builtin`] for the type object `class`. A type
    /// object has no instance attributes, so only a class-scoped accessor
    /// counts. Its `gist`/`raku` with no argument shadow only when a user
    /// candidate accepts the type object: an inherited `multi raku(::?CLASS:D:)`
    /// leaves `Mu`'s rendering to answer, as in Rakudo.
    // Cost: O(1) amortized, plus one candidate resolution for `gist`/`raku`.
    fn package_shadows_builtin(
        &mut self,
        target: &Value,
        class: Symbol,
        method: Symbol,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let cn = class.as_str();
        let name = method.as_str();
        Ok((self.grammar_has_user_method_memo(class, method)
            && (!matches!(name, "gist" | "raku")
                || !args.is_empty()
                || self
                    .resolve_method_with_owner_invocant(cn, name, args, target)?
                    .is_some()))
            || self.types.class_scoped_accessor_shadows(cn, name, args)
            || self.types.role_type_object_puns_for(cn, name))
    }

}

impl crate::runtime::type_state::TypeState {
    /// Whether a call of `name` on the role type object `cn` puns the role:
    /// the role (or a role it does) declares `name`, and `name` is none of
    /// the methods rakudo keeps on `Mu` for a role type object. A built-in
    /// method of that name (`R.list`, `R.elems`) must not answer first
    /// (#18062).
    // Cost: O(1) for a class or a kept name; otherwise O(m), m = the role
    // and its parents' method tables.
    fn role_type_object_puns_for(&self, cn: &str, name: &str) -> bool {
        !self.registry().classes.contains_key(cn) && self.role_declares_for_pun(cn, name)
    }

    /// Whether the role `cn`, or a role it does, declares a method `name` that
    /// a call on the role's type object puns the role for.
    // Cost: as `role_type_object_puns_for`.
    fn role_declares_for_pun(&self, cn: &str, name: &str) -> bool {
        !crate::runtime::role_type_object_keeps_mu_method(name)
            && !crate::runtime::role_type_object_identity_method(name)
            && name != "new"
            && self.is_role(cn)
            && self.role_or_parent_has_method(&self.role_group_name(cn), name)
    }
}
