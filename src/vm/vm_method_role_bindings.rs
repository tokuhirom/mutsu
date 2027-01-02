//! A role method's composition bindings: the role's type parameters (`T` of
//! `role R[::T]`) and the other per-composition names the class composed with
//! the role carries, put into the method's env before its body runs.
//!
//! Both method binders (`call_compiled_method_in_unit` and its fast twin) run
//! the same steps from here, so a role method no longer has to give up the
//! fast binder just because its body can see role context (#17331).

use super::*;

impl Interpreter {
    /// Put a method's own composition bindings (a role's type parameters and the
    /// role-body lexicals persisted with the composition) into the method's env.
    /// `::?CLASS` is the frame record's, not an env key.
    // Cost: O(b), b = the method's bindings.
    pub(super) fn apply_method_role_bindings(&mut self, method_def: &crate::runtime::MethodDef) {
        let Some(bindings) = method_def.role_param_bindings.as_deref() else {
            return;
        };
        // The names were interned once per def (`MethodDef::role_binding_syms`).
        let syms = method_def.role_binding_syms();
        for (i, (name, value)) in bindings.iter().enumerate() {
            if name != "?CLASS" {
                let sym = match syms {
                    Some(syms) => syms[i],
                    None => Symbol::intern(name),
                };
                self.env_mut().insert_sym_noting(sym, value.clone());
            }
        }
    }

    /// Install the role parameter bindings a method call sees, before its
    /// parameters are bound (a `T`-typed parameter resolves `T` through them).
    ///
    /// The per-class map (`class_role_param_bindings`) carries more than
    /// type-param bindings (`T => Int`) — composing a role with a nested
    /// generic class (`role R[::T] { my package G { class A is Array[T] {} } }`)
    /// also stores a per-composition rename entry keyed by the class's
    /// UNPARAMETRIZED name (`"G::A" => Package("R::G::A[Int]")`, see
    /// `registration_class_compose_body.rs`'s `rename_generic_composed_class`
    /// call), which a bareword read of `G::A` inside the method body resolves
    /// through this same env injection. So the class-level map is always
    /// applied first; the candidate's own `role_param_bindings` (present when
    /// the SAME role is composed twice with different type args, `does R[Int]
    /// does R[Str]` — the class-level map is last-write-wins there) is then
    /// overlaid on top to correct just the type-param keys for this specific
    /// candidate.
    ///
    /// Returns the class-level names it installed: they are this call's own
    /// bindings, which the exit merge must not carry back into the caller.
    // Cost: O(b * m), b = the class's bindings, m = the method's (a handful).
    pub(super) fn install_method_role_bindings(
        &mut self,
        receiver_class_name: &str,
        owner_sym: Symbol,
        method_name: &str,
        method_def: &crate::runtime::MethodDef,
    ) -> std::sync::Arc<[String]> {
        let owner_class = owner_sym.as_str();
        if !self.types.is_role_method(method_def, owner_class) {
            return Vec::new().into();
        }
        if matches!(method_name, "BUILD" | "TWEAK") {
            let mut installed = Vec::new();
            // Construction-phase role methods are run with the consuming class
            // as the receiver even when their owner is the role declaration.
            // Its concrete role bindings must win over the bare role pun's
            // default bindings so captures such as `ValueType()` coerce
            // constructor arguments against the consuming class's type.
            if let Some(role_bindings) = self.types.class_role_param_bindings(receiver_class_name) {
                for (name, value) in role_bindings {
                    installed.push(name.clone());
                    self.env_mut().insert(name, value);
                }
            }
            if let Some(role_bindings) = self.types.class_role_param_bindings(owner_class) {
                for (name, value) in role_bindings {
                    if !self.env().contains_key(&name) {
                        installed.push(name.clone());
                        self.env_mut().insert(name, value);
                    }
                }
            }
            self.apply_method_role_bindings(method_def);
            return installed.into();
        }
        let memo = self.method_role_bindings(owner_sym, receiver_class_name);
        // A name the candidate binds itself is written once, by
        // `apply_method_role_bindings` below: its value wins anyway.
        let own = method_def.role_binding_syms().unwrap_or(&[]);
        for (sym, value) in memo.pairs.iter() {
            if !own.contains(sym) || *sym == crate::sym!("?CLASS") {
                self.env_mut().insert_sym_noting(*sym, value.clone());
            }
        }
        self.apply_method_role_bindings(method_def);
        memo.names
    }

    /// [`Self::install_method_role_bindings`] for a compiled body `cc`, or
    /// `None` -- installing nothing -- when the call can observe none of the
    /// bindings (`vm_role_binding_observers`). `BUILD`/`TWEAK` always install:
    /// their bindings come from the receiver class and coerce constructor
    /// arguments.
    // Cost: O(b), b = the class's and the method's bindings.
    pub(super) fn install_observed_method_role_bindings(
        &mut self,
        receiver_class_name: &str,
        owner_sym: Symbol,
        method_name: &str,
        method_def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
    ) -> Option<std::sync::Arc<[String]>> {
        if !self.types.is_role_method(method_def, owner_sym.as_str()) {
            return None;
        }
        if !matches!(method_name, "BUILD" | "TWEAK") {
            let memo = self.method_role_bindings(owner_sym, receiver_class_name);
            let own = method_def.role_binding_syms();
            if (own.is_some() || method_def.role_param_bindings.is_none())
                && crate::vm::vm_role_binding_observers::role_bindings_unobservable(
                    method_def,
                    cc,
                    memo.pairs
                        .iter()
                        .map(|(sym, _)| sym)
                        .chain(own.unwrap_or(&[]).iter()),
                )
            {
                return None;
            }
        }
        Some(self.install_method_role_bindings(
            receiver_class_name,
            owner_sym,
            method_name,
            method_def,
        ))
    }

    /// Whether a call of `def` (body `cc`, declared by `owner`, dispatched on
    /// `receiver`) can observe none of its composition bindings, so that a
    /// frame which installs none may run it. An answer kept in a plan is keyed
    /// on `TypeState::registry_write_generation`, which moves with the bindings
    /// and with the first code that reads a caller's names.
    // Cost: O(b), b = the class's and the method's bindings.
    pub(super) fn method_sees_no_role_binding(
        &self,
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        owner: &str,
        receiver: &str,
    ) -> bool {
        self.role_binding_names_of(def, owner, receiver)
            .is_some_and(|names| {
                crate::vm::vm_role_binding_observers::role_bindings_unobservable(def, cc, &names)
            })
    }

    /// Whether no parameter or return type of `def` names a composition
    /// binding, and no parameter carries an expression that could.
    // Cost: O(b), b = the class's and the method's bindings.
    pub(super) fn signature_sees_no_role_binding(
        &self,
        def: &crate::runtime::MethodDef,
        owner: &str,
        receiver: &str,
    ) -> bool {
        self.role_binding_names_of(def, owner, receiver)
            .is_some_and(|names| {
                crate::vm::vm_role_binding_observers::signature_names_none(def, &names)
            })
    }

    /// The names a call of `def` has bound by role composition: its class's
    /// and its own. `None` when its own were not interned.
    // Cost: O(b), b = the class's and the method's bindings.
    fn role_binding_names_of(
        &self,
        def: &crate::runtime::MethodDef,
        owner: &str,
        receiver: &str,
    ) -> Option<Vec<Symbol>> {
        let own = def.role_binding_syms();
        if own.is_none() && def.role_param_bindings.is_some() {
            return None;
        }
        if !self.types.is_role_method(def, owner) {
            return Some(Vec::new());
        }
        let mut names: Vec<Symbol> = self
            .types
            .class_role_param_bindings(owner)
            .or_else(|| self.types.class_role_param_bindings(receiver))
            .unwrap_or_default()
            .keys()
            .map(|name| Symbol::intern(name))
            .collect();
        names.extend_from_slice(own.unwrap_or(&[]));
        Some(names)
    }

    /// The class-level bindings an ordinary (not `BUILD`/`TWEAK`) role method
    /// call installs: the owner's `class_role_param_bindings` entry, or the
    /// receiver's when the owner has none. A pure function of that table, so
    /// it is read once per `(owner, receiver)` and table state instead of
    /// cloning the per-class map (and its `String` keys) on every call
    /// (#17331).
    // Cost: O(1) expected on a hit (one hash probe and a table-state compare);
    // O(b) on a miss, b = the class's bindings.
    fn method_role_bindings(
        &mut self,
        owner_sym: Symbol,
        receiver: &str,
    ) -> MethodRoleBindingsMemo {
        let owner_class = owner_sym.as_str();
        let key = (owner_sym, Symbol::intern(receiver));
        let state = self.types.registry().class_role_param_bindings.state_id();
        if let Some(memo) = self.caches.method_role_bindings_memo.get(&key)
            && memo.state == state
        {
            return memo.clone();
        }
        let bindings = self
            .types
            .class_role_param_bindings(owner_class)
            .or_else(|| self.types.class_role_param_bindings(receiver))
            .unwrap_or_default();
        let mut pairs = Vec::with_capacity(bindings.len());
        let mut names = Vec::with_capacity(bindings.len());
        for (name, value) in bindings {
            pairs.push((Symbol::intern(&name), value));
            names.push(name);
        }
        let memo = MethodRoleBindingsMemo {
            state,
            pairs: pairs.into(),
            names: names.into(),
        };
        self.caches
            .method_role_bindings_memo
            .insert(key, memo.clone());
        memo
    }
}

/// One `(owner, receiver)` entry of [`ResolutionCaches::method_role_bindings_memo`]:
/// the bindings in the order they are installed, their names for the exit
/// merge, and the table state they were read under.
///
/// [`ResolutionCaches::method_role_bindings_memo`]:
///     crate::runtime::resolution_caches::ResolutionCaches::method_role_bindings_memo
#[derive(Clone)]
pub(crate) struct MethodRoleBindingsMemo {
    state: (usize, u64),
    pairs: std::sync::Arc<[(Symbol, Value)]>,
    names: std::sync::Arc<[String]>,
}

impl crate::runtime::type_state::TypeState {
    /// Whether a call of `method_def` (declared by `owner_class`, dispatched on
    /// `receiver_class_name`) has role composition bindings to install.
    // Cost: O(1) expected: three hash probes.
    pub(super) fn method_has_role_bindings(
        &self,
        method_def: &crate::runtime::MethodDef,
        owner_class: &str,
        receiver_class_name: &str,
    ) -> bool {
        if method_def.role_param_bindings.is_some() {
            return true;
        }
        let bound = {
            let registry = self.registry();
            registry.class_role_param_bindings.contains_key(owner_class)
                || registry
                    .class_role_param_bindings
                    .contains_key(receiver_class_name)
        };
        bound && self.is_role_method(method_def, owner_class)
    }

    /// Whether `method_def`, declared by `owner`, is written in a role's body.
    /// Only such a method sees the parameters of the roles its class composes:
    /// a method of the class itself, or of a parent, is outside their scope.
    // Cost: O(1) expected: one hash probe for a method that comes from no role.
    fn is_role_method(&self, method_def: &crate::runtime::MethodDef, owner: &str) -> bool {
        method_def.role_param_bindings.is_some()
            || method_def.role_origin.is_some()
            || method_def.original_role.is_some()
            || self.is_role(owner)
    }
}
