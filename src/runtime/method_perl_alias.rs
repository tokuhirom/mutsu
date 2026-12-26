//! `Mu.perl` is `self.raku` (ADR-11276 §9.152).
//!
//! Rakudo declares `perl` once, on `Mu`, as `method perl(|c) { self.raku(|c) }`.
//! mutsu used to treat the two names as aliases at every place that answered
//! either one: about a hundred `"raku" | "perl"` tests across the cascades,
//! the VM's call paths and the rows, which drifted (a class with only a user
//! `raku` rendered its attribute dump under `.perl`). The call entries now
//! resolve the name once, so nothing below them sees `perl` unless a
//! user-declared `perl` is in reach.

use crate::runtime::Interpreter;
use crate::symbol::{Symbol, wk};
use crate::value::{Value, ValueView};

impl Interpreter {
    /// The method a call to `method` on `target` dispatches as: `raku` for a
    /// `perl` that no user-declared `perl` answers, `perl` for a type
    /// object's `raku` that only a user-declared `perl` answers, `method`
    /// otherwise.
    // Cost: O(1) for every name but `perl` and `raku` (symbol compares), and
    // for a `raku` on anything but a type object; for `perl`,
    // O(w) to scan the wrap chains, w = wrapped methods, plus O(1) amortized
    // for the user-method probe (memoized) and, when some role declares
    // `perl`, O(r + d), r = roles, d = MRO depth; a mixin adds O(m), m =
    // mixed-in roles.
    pub(crate) fn perl_as_raku(&mut self, target: &Value, method: Symbol) -> Symbol {
        // An explicit Mu::perl selects Mu's body even when the receiver has
        // its own perl; that body delegates to the receiver's raku.
        if method == crate::sym!("Mu::perl") {
            self.record_mu_perl();
            return wk::raku();
        }
        // Rakudo's `Mu.raku` answers a user `perl`. An instance reaches that
        // base in `default_instance_repr`; a type object's `raku` is a pure
        // row that cannot call it, so the turn is taken here, when no user
        // `raku` is in reach to answer first.
        if method == wk::raku() {
            if matches!(target.descalarize().view(), ValueView::Package(_))
                && self.user_perl_in_reach(target)
                && !self.user_method_in_reach(target, wk::raku())
                && !self.types.user_perl_type_object_multis(target, false)
            {
                return wk::perl();
            }
            return method;
        }
        if method != wk::perl()
            || (self.user_perl_in_reach(target) && !self.types.user_perl_type_object_multis(target, true))
        {
            method
        } else {
            self.record_mu_perl();
            wk::raku()
        }
    }

    /// `Mu.perl` is deprecated in favour of `raku`: note the call for the
    /// report at the end of the program.
    // Cost: O(d), d = deprecations and call sites noted so far.
    fn record_mu_perl(&self) {
        self.check_deprecation_for_method("perl", "Mu", "raku");
    }


    /// Whether a user-declared `perl` (a class's, a composed or mixed-in
    /// role's, an `augment`'s or a `.wrap` of a `perl`) answers a call to
    /// `perl` on `target`.
    pub(crate) fn user_perl_in_reach(&mut self, target: &Value) -> bool {
        self.user_method_in_reach(target, wk::perl())
    }

    /// Whether a user-declared method `method` (a class's, a composed
    /// or mixed-in role's, an `augment`'s or a `.wrap` of one) answers a call
    /// of that name on `target`.
    pub(crate) fn user_method_in_reach(&mut self, target: &Value, method: Symbol) -> bool {
        // A `.wrap` of the method (`Mu.perl`'s included) runs before it.
        // A stale `true` after an unwrap only costs the general path.
        if self.types.registry().method_name_ever_wrapped(method.as_str()) {
            return true;
        }
        let target = target.descalarize();
        if target.is_mixin_value() {
            if self.types.mixin_role_has_method(target, method.as_str()) {
                return true;
            }
            if let ValueView::Mixin(inner, _) = target.view() {
                return self.user_method_in_reach(inner, method);
            }
            return false;
        }
        let owner = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => Symbol::intern_static(crate::runtime::utils::value_type_name(target)),
        };
        let owner = owner.resolve();
        if self.has_user_method_sym(&owner, method) {
            return true;
        }
        // A role's methods stay in the role registry, which the class method
        // table does not list (`grammar_has_user_method_sym` reads it the same
        // way); a punned role's type object is the role itself.
        let name = method.as_str();
        let registry = self.types.registry();
        if !registry.roles.values().any(|r| declares_public(r, name)) {
            return false;
        }
        self.types.mro_readonly(&owner).iter().any(|ancestor| {
            self.types.registry()
                .roles
                .get(ancestor.as_str())
                .is_some_and(|r| declares_public(r, name))
        }) || self
            .types.registry()
            .roles
            .get(owner.as_str())
            .is_some_and(|r| declares_public(r, name))
    }
}

fn declares_public(role: &crate::runtime::RoleDef, name: &str) -> bool {
    role.methods
        .get(name)
        .is_some_and(|defs| defs.iter().any(|def| !def.is_private))
}

impl crate::runtime::type_state::TypeState {
    /// Whether `target` is a type object whose class's own `perl` candidates
    /// are all `multi`s (with `defined_only`, all on a defined invocant,
    /// `multi method perl(::?CLASS:D:)`). Rakudo's `Mu.perl` is a proto, so
    /// such multis join it: `find_method("perl").package` stays `Mu` and a
    /// type object's `Mu.raku` answers the type name without calling `perl`;
    /// a type object's `perl` that no user candidate accepts reaches Mu's
    /// catch-all, which is `self.raku`.
    fn user_perl_type_object_multis(&mut self, target: &Value, defined_only: bool) -> bool {
        let ValueView::Package(name) = target.descalarize().view() else {
            return false;
        };
        let owner = name.resolve();
        let perl = wk::perl();
        let mro = self.class_mro(&owner);
        let registry = self.registry();
        for level in mro.iter() {
            let Some(defs) = registry.user_method_overloads_sym(*level, perl) else {
                continue;
            };
            let public: Vec<_> = defs.iter().filter(|d| !d.is_private).collect();
            if public.is_empty() {
                continue;
            }
            return public.iter().all(|def| {
                def.is_multi
                    && (!defined_only
                        || def.param_defs.iter().any(|p| {
                        p.is_invocant
                            && p.type_constraint
                                .as_deref()
                                .is_some_and(|t| t.ends_with(":D"))
                        }))
            });
        }
        false
    }
}
