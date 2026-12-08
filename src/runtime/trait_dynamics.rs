//! The dynamic variables a declaration's trait handler sees: `$*SCOPE` (the
//! declarator: `my`, `our`, `state`, or empty) and `$*MULTINESS` (`multi`,
//! `proto`, `only`, or empty), which Rakudo's grammar binds while the
//! declaration, and so its traits, are compiled (#20471).

use super::*;

/// The declarator and multiness of a routine whose traits are applied.
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct RoutineTraitDynamics {
    /// `$*SCOPE`: `my`, `our`, `anon`, or empty.
    pub(crate) scope: &'static str,
    /// `$*MULTINESS`: `multi`, `proto`, `only`, or empty.
    pub(crate) multiness: &'static str,
}

impl RoutineTraitDynamics {
    // Cost: O(1).
    pub(crate) fn new(scope: &'static str, multiness: &'static str) -> Self {
        Self { scope, multiness }
    }

    /// The `$*SCOPE` / `$*MULTINESS` bindings for [`Interpreter::with_trait_dynamics`].
    // Cost: O(1).
    pub(crate) fn bindings(self) -> [(&'static str, &'static str); 2] {
        [("*SCOPE", self.scope), ("*MULTINESS", self.multiness)]
    }

    // Cost: O(1).
    pub(crate) fn is_proto(self) -> bool {
        self.multiness == "proto"
    }
}

impl Interpreter {
    /// Bind each `(name, value)` dynamic (`*SCOPE`, `*MULTINESS`) to a `Str`
    /// while `f` runs, then put back what was there before.
    // Cost: O(b), b = bindings; excludes `f`.
    pub(crate) fn with_trait_dynamics<T>(
        &mut self,
        bindings: &[(&str, &str)],
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved: Vec<(&str, Option<Value>)> = bindings
            .iter()
            .map(|(name, value)| {
                let previous = self.env.get(name).cloned();
                self.env.insert(name.to_string(), Value::str_from(value));
                (*name, previous)
            })
            .collect();
        let result = f(self);
        for (name, previous) in saved.into_iter().rev() {
            match previous {
                Some(v) => self.env.insert(name.to_string(), v),
                None => self.env.remove(name),
            };
        }
        result
    }
}
