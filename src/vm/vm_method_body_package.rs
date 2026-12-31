//! The package a method body runs in.

use crate::meta_ns::MetaNs;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

impl Interpreter {
    /// The package to make current while the body of `method_def`, declared
    /// by `owner_class`, runs; `None` keeps the caller's.
    ///
    /// Keyed on the owner (the class or role that lexically declares the
    /// body), not on the receiver's dynamic class: a method's lexical scope is
    /// fixed by where it is written. Using the receiver broke an inherited
    /// method whose own body declares a recursive nested `sub` (#9008).
    ///
    /// A mixin type (`C+{M::R}`, made by `$obj does M::R`) is declared
    /// nowhere: its methods come from the roles it composes, so a role method
    /// runs in its role's package, as `$?PACKAGE` says. The `::` inside the
    /// braces is no package nesting; anchoring the package to the mixin type
    /// registered a `sub` the method declares where a `samewith`, run from the
    /// role's package, could not find it (AttrX::Mooish's `set-option`).
    // Cost: O(1) amortized: memoized registry probes.
    pub(crate) fn method_body_package(
        &mut self,
        owner_class: &str,
        owner_sym: Symbol,
        method_def: &crate::runtime::MethodDef,
    ) -> Option<Symbol> {
        // A role method composed into a class where the role body has a scope
        // of its own runs there: it finds the role's names first and the
        // class's package next (#14177, #24086).
        if let Some(scope) = self.types.role_method_scope(owner_sym, method_def) {
            return Some(scope);
        }
        // A type that the body of a role's method declares is the role's
        // (`R::A`), whichever class runs the method, and the compiler names it
        // so (#24528).
        if let Some(role) = method_def.declaring_role()
            && role != owner_class
            && self.types.class_has_method_type_decls(role)
        {
            return Some(Symbol::intern(role));
        }
        if self.types.published_mixins.may_hold(owner_class) {
            return method_def
                .original_role
                .as_deref()
                .or(method_def.role_origin.as_deref())
                .map(Symbol::intern);
        }
        // A mixin runs the methods of the role it holds, and of the roles that
        // role does, with the held role as the owner. A method of one of the
        // latter is written in its own role's body.
        if let Some(role) = method_def.declaring_role()
            && role != owner_class
            && self.types.registry().roles.contains_key(owner_class)
            && self.has_class_scoped_subs(role)
        {
            return Some(Symbol::intern(role));
        }
        // The class body declared subs, method-local types, `my` or `our` statics,
        // which a method read resolves through the owner's package; or the
        // class is declared inside a package (`class Searcher` inside `unit
        // module NL` registers as `NL::Searcher`), or it is a flat role/class
        // whose own deferred `use` imported a routine under its bare name
        // (#8646 shape 1) -- either way, bare-name lookup walks outwards from
        // the owner (`bare_name_packages`).
        if self.has_class_scoped_subs(owner_class)
            || self.types.class_has_method_type_decls(owner_class)
            || self.lexicals.class_has_package_lexicals(owner_class)
            || self.lexicals.our_table().declares_scalar(owner_sym)
            || crate::qualified::is_qualified(owner_sym)
            || self.module.package_has_deferred_use_imports(owner_class)
        {
            return Some(owner_sym);
        }
        // The role body's subs that close over nothing of the composition have
        // one registration, in the role's package. The method runs there, so
        // that what its calls resolve to is remembered for the role's package
        // and not for the unit's.
        let role = method_def.declaring_role();
        if let Some(role) = role
            && role != owner_class
            && self.has_class_scoped_subs(role)
        {
            return Some(Symbol::intern(role));
        }
        // The body reads the role's parameters by name, and the `my` of a
        // caller's class body answers a name before they do when its package
        // is still the current one (`class C { my $k; method m { D.new.h } }`,
        // `D` composing `role R[$k] { method h { $k } }`).
        let binds = method_def.role_param_bindings.is_some()
            || (role.is_some()
                && self
                    .types
                    .registry()
                    .class_role_param_bindings
                    .contains_key(owner_class));
        binds.then(crate::symbol::wk::global_package)
    }
}

/// The type whose attributes the body of `method_def` works on, and whether it
/// is a role. It is the owner, except for a role mixed into the value `base`
/// whose body has a scope of its own there: the owner is then that scope's
/// home, the mixin type, and the attributes are the role's all the same.
// Cost: O(1) for a method that comes from no role or a `base` that is no
// mixin; else O(n), n = length of the role's name.
pub(crate) fn attribute_owner(
    base: &Value,
    owner: Symbol,
    owner_is_role: bool,
    method_def: &crate::runtime::MethodDef,
) -> (Symbol, bool) {
    if !owner_is_role
        && let Some(role) = method_def.role_origin.as_deref()
        && let ValueView::Mixin(_, mixins) = base.view()
        && mixins
            .get(MetaNs::RoleBodyHome.str_key_for_str(role))
            .is_some_and(|home| matches!(home.view(), ValueView::Package(home) if home == owner))
    {
        return (Symbol::intern(role), true);
    }
    (owner, owner_is_role)
}

impl Interpreter {
    /// Put the class-body statics the body of `method_def`, declared by
    /// `owner`, sees into its frame's env: the owner's, and those of the role
    /// body the method was composed from when that body has a scope of its own.
    // Cost: O(s), s = the statics injected, or O(1) when a fresh frame adopts
    // the plan's tier.
    pub(super) fn inject_method_body_statics(
        &mut self,
        owner: Symbol,
        method_def: &crate::runtime::MethodDef,
    ) {
        let scope = self.types.role_method_scope(owner, method_def);
        self.inject_class_body_statics_sym(scope.unwrap_or(owner));
    }
}

impl crate::runtime::type_state::TypeState {
    /// The composition scope `method_def`, a role's method composed into
    /// `owner`, runs in (`role_composition_scope`); `None` when it is no such
    /// method or the role body has no scope of its own in `owner`.
    // Cost: O(n), n = bytes of the role's name, plus memoized registry probes;
    // O(1) for a method that comes from no role.
    pub(crate) fn role_method_scope(
        &self,
        owner: Symbol,
        method_def: &crate::runtime::MethodDef,
    ) -> Option<Symbol> {
        // A method reached through a role that does its declarer closes over
        // the declarer's body.
        let role = method_def.declaring_role()?;
        if role == owner.as_str() {
            return None;
        }
        self.role_body_scope(owner, Symbol::intern(role))
    }

    /// [`Self::role_method_scope`] for a candidate looked up on `receiver`,
    /// whose owner is the class of its MRO that composes the role.
    // Cost: O(1) when no role body has a scope of its own; else O(m), m = MRO.
    pub(crate) fn composed_role_scope(
        &self,
        receiver: &str,
        method_def: &crate::runtime::MethodDef,
    ) -> Option<Symbol> {
        if self.registry().role_composition_scopes.is_empty() {
            return None;
        }
        method_def.declaring_role()?;
        let mro = self.class_mro(receiver);
        mro.iter()
            .find_map(|owner| self.role_method_scope(*owner, method_def))
    }

    /// The package the code of rule `def` runs in: the composition scope of
    /// the role that declares it, if it has one in the rule's grammar, else the
    /// grammar.
    // Cost: as `role_body_scope`; O(1) for a rule that comes from no role.
    pub(crate) fn rule_code_package(&self, def: &crate::ast::FunctionDef) -> Symbol {
        def.composed_role
            .and_then(|role| self.role_body_scope(def.package, role))
            .unwrap_or(def.package)
    }

    /// The composition scope of `role`'s body in `class`, if it has one.
    // Cost: O(1) amortized: memoized registry probes.
    pub(crate) fn role_body_scope(&self, class: Symbol, role: Symbol) -> Option<Symbol> {
        let registry = self.registry();
        if registry.role_composition_scopes.is_empty() {
            return None;
        }
        let scope = crate::runtime::registration_role_composition_scope::role_composition_scope(
            class, role,
        );
        registry
            .role_composition_scopes
            .contains(&scope)
            .then_some(scope)
    }
}
