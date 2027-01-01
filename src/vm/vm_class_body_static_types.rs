//! The declared types of typed class-body `my` statics (#10524).
//!
//! A class body's `my` lexicals outlive the body in the package's static store
//! (`package_lexicals`), where its methods read and write them. A scalar's
//! declared type, though, was registered in the name-keyed env lane
//! (`__mutsu_type::<name>`) and stayed there after the body: the next class
//! body declaring a same-named typed static overwrote it, and the first
//! class's methods then checked their stores against the second class's type
//! (`class A { my A $i; method m { $i = A.new } }; class B { my B $i }` died
//! assigning an `A` to `$i`). The BEGIN prologue registers every class ahead
//! of the run-time code, which made that the common case.
//!
//! So leaving a class body records each static's type per class, and puts
//! the env lane back the way the enclosing scope had it, as it already did
//! for the binding itself. A by-name store from the class's code checks the
//! record.

use super::*;

/// The type lanes the scope around a role's body had for the variables the
/// body declares, by the variable's name.
pub(crate) type SavedTypeLanes = Vec<(Symbol, Option<Value>)>;

impl Interpreter {
    /// What the composing scope has in the type lanes of `names`, which a
    /// role's body is about to declare.
    // Cost: O(n), n = `names`.
    pub(crate) fn save_type_lanes<'a>(
        &self,
        names: impl Iterator<Item = &'a String>,
    ) -> SavedTypeLanes {
        names
            .filter(|name| !name.starts_with('&'))
            .map(|name| {
                let name = Symbol::intern(name);
                let key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(name);
                (name, self.env().get_sym(key).cloned())
            })
            .collect()
    }

    /// Leaving the body of a role: record the declared types of its variables
    /// in `home`, the package that holds them, and put the lanes back. Left in
    /// the env, the type of the body's `my Int @v` was checked by a store of
    /// the class's own method into the file's `@v`.
    // Cost: O(n), n = `saved`.
    pub(crate) fn leave_role_body_static_types(&mut self, home: &str, saved: SavedTypeLanes) {
        for (name, previous) in saved {
            let key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(name);
            let now = self.env().get_sym(key).cloned();
            let own = match (&now, &previous) {
                (Some(now), Some(previous)) => !now.same_binding(previous),
                (now, _) => now.is_some(),
            };
            if !own {
                continue;
            }
            if let Some(ValueView::Str(tc)) = now.as_ref().map(Value::view) {
                let tc = tc.as_str().to_owned();
                let bare = name.as_str();
                let lane = match bare.starts_with(['@', '%']) {
                    true => key.resolve(),
                    false => bare.to_string(),
                };
                self.lexicals.class_body_static_types.write(|t| {
                    t.entry(home.to_string()).or_default().insert(lane, tc);
                });
            }
            self.put_back_type_lane(key, previous);
        }
    }

    /// Leaving the body of `class`: record the declared type of its scalar
    /// static `bare` (what the body's `__mutsu_type::` entry says, if any)
    /// and restore that entry to what `saved_env`, the enclosing scope, had.
    // Cost: O(1), two env probes and one table insert.
    pub(crate) fn leave_class_body_static_type(
        &mut self,
        class: &str,
        bare: &str,
        saved_env: &crate::env::Env,
    ) {
        let sym = Symbol::intern(bare);
        // An `@`/`%` static's element type is read from its env lane too (a
        // key type travels on the hash, #21148), and a `unit class` body runs
        // in its loader's env: the next module's same-named typed hash
        // overwrote the lane,
        // and this class's methods checked their stores against it (#12903).
        // Record the lanes per class, for `inject_class_body_statics` to put
        // back on method entry, and restore them like the scalar's.
        if bare.starts_with(['@', '%']) {
            let key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym);
            if let Some(ValueView::Str(tc)) = self.env().get_sym(key).map(Value::view) {
                let tc = tc.as_str().to_owned();
                self.lexicals.class_body_static_types.write(|t| {
                    t.entry(class.to_string())
                        .or_default()
                        .insert(key.resolve(), tc);
                });
            }
            self.restore_static_meta_lane(key, saved_env);
            return;
        }
        if bare.starts_with('&') {
            return;
        }
        // The body's own record first: the code running at the body's exit
        // can be the enclosing chunk, whose same-named baked slot is another
        // variable (`my Str $typed; class C { my Int $typed }`).
        if let Some(constraint) = self
            .var_type_constraint_sym(sym)
            .or_else(|| self.running_baked_scalar_type(bare))
        {
            self.lexicals.class_body_static_types.write(|t| {
                t.entry(class.to_string())
                    .or_default()
                    .insert(bare.to_string(), constraint);
            });
        }
        self.restore_static_meta_lane(
            crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym),
            saved_env,
        );
    }

    /// Put the env metadata lane `key` back to what `saved_env`, the scope
    /// enclosing a class body, had for it.
    // Cost: O(1), one env probe and one insert or remove.
    fn restore_static_meta_lane(&mut self, key: Symbol, saved_env: &crate::env::Env) {
        self.put_back_type_lane(key, saved_env.get_sym(key).cloned());
    }

    // Cost: O(1).
    fn put_back_type_lane(&mut self, key: Symbol, previous: Option<Value>) {
        match previous {
            Some(previous) => {
                self.env_mut().insert_sym(key, previous);
            }
            None => {
                self.env_mut().remove_sym(key);
            }
        }
    }

    /// The type a by-name store to `name` checks when `name` is a class-body
    /// static of the running code's class: `Some(constraint)`, where
    /// `constraint` is `None` for an untyped static. `None` when `name` is
    /// not such a static.
    // Cost: O(|name|), `package_scope_lexical_key` plus two table probes.
    pub(crate) fn class_body_static_store_type(&self, name: &str) -> Option<Option<String>> {
        if self.lexicals.class_body_static_names.read().is_empty() {
            return None;
        }
        let (class, key) = self.package_scope_lexical_key(name)?;
        if !self
            .lexicals
            .class_body_static_names
            .read()
            .get(class)
            .is_some_and(|names| names.contains(key.as_ref()))
        {
            return None;
        }
        Some(
            self.lexicals
                .class_body_static_types
                .read()
                .get(class)
                .and_then(|types| types.get(key.as_ref()))
                .cloned(),
        )
    }
}
