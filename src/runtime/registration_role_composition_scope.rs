//! The lexical scope a role body gets in each class that composes it.
//!
//! Rakudo runs a role body once per composing class, and the role's methods
//! close over that run's lexicals, `sub`s included. So a role method calling
//! `f()` reaches the role body's `sub f` even when the composing class declares
//! a `sub f` of its own; the class's methods reach the class's (#14177).
//!
//! mutsu resolves a bare routine call through packages
//! (`bare_name_packages`), and a composed role method runs in the composing
//! class's package `K`. The role body's `sub`s that close over something of the
//! composition, or whose name another body declares, are declared once more per
//! composer (`register_role_body_subs_per_composer`), in the composition scope
//! `K::&role:R`, and the role's methods composed into `K` run in that scope
//! (`method_body_package`). Any other role's methods run in the role's own
//! package, where its one registration of the `sub`s is.
//!
//! The body's variables are statics of `K`. When the class's body or another
//! role's declares one of the names too, they are statics of the scope instead
//! (`role_body_lexicals_home`), so each body keeps its own (#24086). The role
//! also has the scope when its code names a variable that only the class's body
//! declares: the role means one further out (#26157).
//!
//! It is a routine-scoped package name (the `::&` marker), so a lookup from it
//! tries the scope, then `K`, then `K`'s enclosing packages, as a lookup from a
//! nested sub's scope does; the per-package call caches tell it apart from `K`.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;

impl Interpreter {
    /// The package a unit that the running method evaluates is compiled in,
    /// when it is not the running one: the method's. A method of a role's body
    /// that runs in its composition scope stays there, so that the unit sees
    /// what the method does.
    // Cost: O(1) outside a composition scope; in one O(n), n = its length.
    pub(super) fn method_unit_package(&self) -> Option<String> {
        let frame = self.routine_stack.last().filter(|frame| frame.is_method)?;
        let current = self.current_package_sym();
        let in_own_scope = self.is_composition_scope(current)
            && composer_and_role(current).is_some_and(|(class, _)| class == frame.package);
        (!in_own_scope).then(|| frame.package.resolve())
    }

    /// Give the body of `role` a composition scope of its own in `class` when
    /// its code names a variable that the class's body declares: the role's is
    /// another one, and a by-name access in the class's package would find the
    /// class's.
    // Cost: O(n * v), n = the names in the role's code, v = the variables of
    // `class_body` (usually 0).
    pub(super) fn scope_role_names_beside(
        &mut self,
        class: &str,
        role: &str,
        class_body: &crate::opcode::ClassBodyNames,
    ) {
        let own = || class_body.vars.iter().chain(&class_body.ours);
        if own().next().is_none() {
            return;
        }
        let scope = {
            let registry = self.types.registry();
            let Some(def) = registry.roles.get(role) else {
                return;
            };
            if !own().any(|var| crate::opcode::ClassBodyNames::may_name(&def.named, *var)) {
                return;
            }
            role_composition_scope(Symbol::intern(class), Symbol::intern(role))
        };
        self.types.registry_mut().role_composition_scopes.insert(scope);
    }
}

/// The composition scope of `role`'s body in `class`: `class::&role:role`,
/// built once per pair.
// Cost: O(1) amortized: memoized per (class, role).
pub(crate) fn role_composition_scope(class: Symbol, role: Symbol) -> Symbol {
    thread_local! {
        static SCOPES: std::cell::RefCell<rustc_hash::FxHashMap<(Symbol, Symbol), Symbol>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    if let Some(scope) = SCOPES.with(|c| c.borrow().get(&(class, role)).copied()) {
        return scope;
    }
    let marker = Symbol::intern(&format!("&role:{}", role.as_str()));
    let scope = crate::qualified::qualified(class, marker);
    SCOPES.with(|c| {
        c.borrow_mut().insert((class, role), scope);
    });
    scope
}

/// The role whose composition scope the package `name` is, or lies in (a
/// routine declared in one of the body's `sub`s); `None` for any other package.
// Cost: O(n), n = the length of `name`.
pub(crate) fn role_of_composition_scope(name: Symbol) -> Option<Symbol> {
    name.with_str(|n| {
        let (_, role) = n.rsplit_once("::&role:")?;
        Some(Symbol::intern(role.split_once("::&").map_or(role, |(role, _)| role)))
    })
}

/// The composing class and the role of the composition scope `scope`
/// ([`role_composition_scope`]); `None` for any other package.
// Cost: O(n), n = the length of `scope`.
pub(crate) fn composer_and_role(scope: Symbol) -> Option<(Symbol, Symbol)> {
    scope.with_str(|n| {
        let (class, role) = n.rsplit_once("::&role:")?;
        Some((Symbol::intern(class), Symbol::intern(role)))
    })
}
