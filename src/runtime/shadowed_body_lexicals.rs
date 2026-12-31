//! A class body's own variables, while a statement of the body shadows them.
//!
//! ```raku
//! class C { my $q = 3; sub f { $q }; { my $q = 5; say f() } }   # raku: 3
//! ```
//!
//! The routines of a class or role body read its lexicals from the package
//! store, which the body fills when it ends. Until then they find them by name
//! in the env, where a block of the body that calls them has put its own `$q`.
//! For such a statement the body's variables are in the store while it runs
//! (`CompiledCode::shadowed_body_lexicals`, #23622).

use super::registration_class_body_exit::share_body_static_scalar;
use super::*;

impl Interpreter {
    /// Put the body's variables the statement `code` shadows in the package
    /// store, sharing their containers with the env. Returns the names put
    /// there: one the store already holds (a body run again) stays as it is.
    // Cost: O(s), s = `code.shadowed_body_lexicals`; 0 for nearly all code.
    pub(super) fn publish_shadowed_body_lexicals(&mut self, code: &CompiledCode) -> Vec<Symbol> {
        if code.shadowed_body_lexicals.is_empty() {
            return Vec::new();
        }
        let package = self.current_package();
        let mut published = Vec::new();
        for &name in &code.shadowed_body_lexicals {
            let bare = name.as_str();
            // An `our` variable is read from the package's own variables.
            if self.bare_name_is_our_var(
                crate::qualified::qualified_var(self.current_package_sym(), name).as_str(),
            ) {
                continue;
            }
            let Some(value) = self.env.get_sym(name).cloned() else {
                continue;
            };
            let shared = self.share_shadowed_lexical(bare, value);
            self.env.insert_sym(name, shared.clone());
            let added = self.lexicals.package_lexicals_write(|table| {
                let store = table.entry(package.clone()).or_default();
                let added = !store.contains_key(bare);
                if added {
                    store.insert(bare.to_string(), shared);
                }
                added
            });
            if added {
                published.push(name);
            }
        }
        published
    }

    /// The container of the body's variable `bare`, holding `value`, that the
    /// store gets. Whether it takes stores is settled on it: the statement may
    /// mark its own variable of the name read-only (`for 5 -> $q { f() }`).
    // Cost: O(1), one cell allocation for an unboxed scalar.
    fn share_shadowed_lexical(&self, bare: &str, value: Value) -> Value {
        let shared = share_body_static_scalar(bare, value, None);
        if let ValueView::ContainerRef(cell) = shared.view()
            && cell.binding_decision().is_none()
        {
            cell.set_binding_decision(self.lexicals.readonly_kind(bare));
        }
        shared
    }

    /// Take back what [`Self::publish_shadowed_body_lexicals`] put in the
    /// store: the body's exit records the final values.
    // Cost: O(p), p = `published`.
    pub(super) fn withdraw_shadowed_body_lexicals(&mut self, published: Vec<Symbol>) {
        if published.is_empty() {
            return;
        }
        let package = self.current_package();
        self.lexicals.package_lexicals_write(|table| {
            if let Some(store) = table.get_mut(&package) {
                for name in &published {
                    store.remove(name.as_str());
                }
            }
        });
    }

    /// `OpCode::ShadowedBodySlots`: the same for a statement of a package
    /// body, which holds the body's variables in slots of the running frame.
    // Cost: O(s), s = slots listed.
    pub(crate) fn exec_shadowed_body_slots_op(
        &mut self,
        code: &CompiledCode,
        slots_idx: u32,
        publish: bool,
    ) {
        let package = self.current_package();
        for slot in code.const_int_list(slots_idx) {
            let bare = &code.locals[slot];
            if !publish {
                self.lexicals.package_lexicals_write(|table| {
                    if let Some(store) = table.get_mut(&package) {
                        store.remove(bare);
                    }
                });
                continue;
            }
            // Declared further down.
            if self.locals[slot].is_nil() {
                continue;
            }
            let shared = self.share_shadowed_lexical(bare, self.locals[slot].clone());
            self.locals[slot] = shared.clone();
            self.env.insert(bare.clone(), shared.clone());
            self.lexicals.package_lexicals_write(|table| {
                table
                    .entry(package.clone())
                    .or_default()
                    .insert(bare.clone(), shared);
            });
        }
    }
}
