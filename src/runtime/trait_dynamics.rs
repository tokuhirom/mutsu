//! The dynamic variables a declaration's trait handler sees: `$*SCOPE` (the
//! declarator: `my`, `our`, `state`, or empty) and `$*MULTINESS` (`multi`,
//! `proto`, `only`, or empty), which Rakudo's grammar binds while the
//! declaration, and so its traits, are compiled (#20471).

use super::*;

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
