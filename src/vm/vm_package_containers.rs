//! Writes to an `@`/`%` variable addressed through a package stash
//! (`@GLOBAL::a`, `%P::h`), whose canonical store is `our_vars`.
//!
//! A slot nobody declared with `our` is, in Rakudo, an auto-created **Scalar**:
//! `@GLOBAL::u = 1, 2` item-assigns the List (`.raku` is `$(1, 2)`), and an
//! element write vivifies an itemized container in it (`$[1]`, `${:a(1)}`).
//! A declared `our @a` / `our %h` keeps its plain container and ordinary list
//! assignment. Element writes run in the running frame's env, which dies with
//! the frame, so they are bracketed by a prologue that loads the stored
//! container and an epilogue that persists a replaced one (#10901, #11000).

use super::*;

impl Interpreter {
    /// The `our_vars` key a package-qualified name persists under: the name
    /// itself, unless only its pseudo-package-stripped spelling is stored (a
    /// top-level `our %h` reached as `%GLOBAL::h`), or its qualifier is a
    /// constant naming another package. An explicitly stored spelling wins.
    /// An `OUR::` name is one of the running package (#24462).
    // Cost: O(n), n = the length of `name`.
    pub(super) fn package_container_key(&self, name: &str) -> String {
        if let Some(key) = self.our_pseudo_var_key(name) {
            return key;
        }
        if !self.has_our_var(name) {
            if let Some(bare) = crate::vm::vm_env_helpers::pseudo_package_unqualified_name(name)
                && self.has_our_var(&bare)
            {
                return bare;
            }
            if let Some(real) = self.package_alias_var_name(name) {
                return real;
            }
        }
        name.to_string()
    }

    /// The name a whole-container store to `name` lands on: the bare
    /// spelling for a pseudo-package name, or the real package spelling for
    /// a constant package alias, else `name`.
    // Cost: O(n) for a qualified name, n = the length of `name`; O(1) otherwise.
    pub(crate) fn package_container_store_name(&self, name_sym: Symbol) -> String {
        let name = name_sym.as_str();
        if crate::qualified::is_package_array(name_sym)
            || crate::qualified::is_package_hash(name_sym)
        {
            return self.package_container_key(name);
        }
        name.to_string()
    }

    /// The name a plain assignment to the scalar `name` stores under:
    /// `$GLOBAL::x = ...` of a top-level `our $x` writes its one stash entry,
    /// whose store key is the bare spelling, as `@`/`%` do above (#20416). A
    /// bind keeps the qualified spelling, which rebinds the stash entry.
    // Cost: O(n) for a pseudo-package-qualified name, n = its length (the
    // prefix test interns nothing); O(1) otherwise.
    pub(crate) fn pseudo_package_scalar_store_name(&self, name: &str) -> Option<String> {
        // An `OUR::` store goes to the running package below the name
        // (`set_env_with_main_alias`): the bare one may be a lexical's.
        if name.starts_with("OUR::") {
            return None;
        }
        // The bare name of `$GLOBAL::P::q` may be a lexical `P`'s.
        if self.global_key_beside_lexical(name).is_some() {
            return None;
        }
        let bare = crate::vm::vm_env_helpers::pseudo_package_unqualified_name(name)?;
        // After `$x := $y` the stash still holds the container of the
        // declaration, which an `OUR::` store finds.
        if crate::qualified::is_global_package(self.current_package_sym())
            && let Some(cell) = self.root_stash_scalar(&bare)
            && self
                .get_our_var(&bare)
                .is_some_and(|bound| !bound.same_binding(cell))
        {
            return Some(format!("OUR::{bare}"));
        }
        (!bare.starts_with(['*', '@', '%', '&'])
            && !self.has_our_var(name)
            && self.has_our_var(&bare))
        .then_some(bare)
    }

    /// `@PKG::a = RHS` / `%PKG::h = RHS` on a slot no `our` declared: store
    /// RHS itemized, as rakudo's item assignment into the auto-created Scalar
    /// does, instead of list-assigning it into a fresh Array/Hash. Pops the
    /// RHS and answers `true` when it handled the store; a declared slot (or a
    /// `PROCESS::` dynamic) is left to the ordinary list assignment. The
    /// `our @a = ...` declaration itself publishes through this same store
    /// before the slot exists, which `code.our_locals` identifies. A declared
    /// container with an element type or a default is list-assigned here.
    // Cost: O(o + n), o = `our` declarations of the running chunk, n = the
    // length of a qualified name; O(1) for an unqualified name.
    pub(crate) fn package_container_item_assign(
        &mut self,
        code: &CompiledCode,
        name_sym: Symbol,
    ) -> Result<bool, RuntimeError> {
        let positional = crate::qualified::is_package_array(name_sym);
        if !positional && !crate::qualified::is_package_hash(name_sym) {
            return Ok(false);
        }
        let name = name_sym.as_str();
        if code
            .our_locals
            .iter()
            .any(|(_, qualified)| qualified == name)
        {
            return Ok(false);
        }
        let bare = crate::vm::vm_env_helpers::pseudo_package_unqualified_name(name);
        if bare.as_deref().is_some_and(|b| b[1..].starts_with('*')) {
            return Ok(false);
        }
        let key = self.package_container_key(name);
        let existing = self.get_our_var(&key).or_else(|| {
            let written = self.env().get(name);
            written.filter(|_| !names_our_stash(name)).cloned()
        });
        if let Some(declared) =
            existing.filter(|held| is_declared_package_container(held, positional))
        {
            // The type and the default of the elements are the container's own:
            // the record by name has only the spelling of the declaration.
            let typed = match declared.view() {
                ValueView::Array(array, _) => array.value_type.is_some() || array.default.is_some(),
                ValueView::Hash(map) => map.value_type.is_some() || map.default.is_some(),
                _ => false,
            };
            if !typed {
                return Ok(false);
            }
            let rhs = self.stack.pop().unwrap_or(Value::NIL);
            self.assign_to_expression_value(declared, rhs)?;
            return Ok(true);
        }
        let rhs = self.stack.pop().unwrap_or(Value::NIL);
        let stored = Self::itemize_scalar_store_value(rhs);
        if !names_our_stash(name) {
            self.env_mut().insert(name.to_string(), stored.clone());
        }
        self.set_our_var(key, stored);
        Ok(true)
    }

    /// Before an element write to a package-qualified container
    /// (`%GLOBAL::h<a>++`, `@P::a[0] = v`): make the running frame's env hold
    /// the persisted container, so the op mutates it rather than a frame-local
    /// one. An empty slot is vivified as rakudo's auto-created Scalar holding a
    /// fresh container (`${...}` / `$[...]`); the element ops themselves only
    /// vivify a declared container. Returns the container the op starts from,
    /// for [`Self::package_container_elem_epilogue`].
    // Cost: O(n) for a qualified name, n = the length of `name`; O(1) otherwise.
    pub(crate) fn package_container_elem_prologue(&mut self, name_sym: Symbol) -> Option<Value> {
        let positional = crate::qualified::is_package_array(name_sym);
        let name = name_sym.as_str();
        let key = self.package_container_key(name);
        let env_val = self
            .env()
            .get(name)
            .filter(|_| !names_our_stash(name))
            .cloned();
        // A name bound to a shared cell (a parse-time `BEGIN`'s
        // `%GLOBAL::h`, the unit pad's `%h`, #20606) is that variable: the
        // element store writes through the cell, and a container put in its
        // place would take the store away from it.
        if env_val.as_ref().is_some_and(Value::is_container_ref) {
            return None;
        }
        let stored = match self.get_our_var(&key) {
            Some(stored) => stored,
            None => {
                let fresh = env_val
                    .clone()
                    .filter(|v| match v.view() {
                        ValueView::Array(..) => positional,
                        ValueView::Hash(_) => !positional,
                        _ => false,
                    })
                    .unwrap_or_else(|| {
                        if positional {
                            Self::itemize_scalar_store_value(Value::real_array(Vec::new()))
                        } else {
                            Value::hash(crate::value::ValueMap::default()).with_hash_itemized(true)
                        }
                    });
                self.set_our_var(key, fresh.clone());
                fresh
            }
        };
        if !env_val.is_some_and(|v| {
            crate::vm::vm_var_assign_computed_attr::same_container_arc(&v, &stored)
        }) {
            self.env_mut().insert(name.to_string(), stored.clone());
        }
        Some(stored)
    }

    /// After the element write: persist env's container into `our_vars` unless
    /// the op mutated the prologue's container in place.
    // Cost: O(n) for a qualified name, n = the length of `name`; O(1) otherwise.
    pub(crate) fn package_container_elem_epilogue(&mut self, name_sym: Symbol, pre: Option<Value>) {
        let name = name_sym.as_str();
        let Some(val) = self.env().get(name).cloned() else {
            return;
        };
        if !matches!(val.view(), ValueView::Hash(_) | ValueView::Array(..))
            || pre.is_some_and(|pre| {
                crate::vm::vm_var_assign_computed_attr::same_container_arc(&pre, &val)
            })
        {
            return;
        }
        let key = self.package_container_key(name);
        self.set_our_var(key, val);
    }
}

/// Whether `val` is the plain container a declared `our @a` / `our %h`
/// holds, as opposed to the content of an auto-created Scalar slot.
fn is_declared_package_container(val: &Value, positional: bool) -> bool {
    match val.view() {
        ValueView::Array(_, kind) => positional && !kind.is_itemized(),
        ValueView::Hash(_) => !positional && !val.hash_is_itemized(),
        _ => false,
    }
}

/// Whether `name` (a sub's free variable, as `code.locals` spells it) is the
/// lexical alias an `our` declaration of the frame running `code` installs.
// Cost: O(o), o = `our` declarations of `code`.
pub(super) fn our_alias_of_frame(code: &CompiledCode, name: &str) -> bool {
    code.our_locals
        .iter()
        .any(|(slot, _)| code.locals.get(*slot).is_some_and(|n| n == name))
}

/// Whether `name` is spelled `@OUR::a` / `%OUR::h`: which variable that is
/// depends on the running package, so a value kept in env under the written
/// name may be another package's.
// Cost: O(1).
fn names_our_stash(name: &str) -> bool {
    name.get(1..).is_some_and(|rest| rest.starts_with("OUR::"))
}
