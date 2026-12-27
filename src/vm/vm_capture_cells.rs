//! Writing a kept lexical class's method captures into their site cells
//! (ADR-17639 D1, `runtime::SiteCaptureCell`).

use crate::env::Env;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;

impl Interpreter {
    /// Whether a method or an attribute's default or a rule of the class `owner`
    /// closes over a frame already: its scope was entered before. A method of a role
    /// says nothing of it: the role is declared again on every entry.
    // Cost: O(a + m + t), `owner`'s attributes and user method candidates, and
    // the rules with a capture.
    pub(super) fn has_declared_capture(&self, owner: &str) -> bool {
        let registry = self.types.registry();
        let class = Symbol::intern(owner);
        let default_captures = registry.classes.get(owner).is_some_and(|def| {
            def.attributes
                .iter()
                .any(|attr| attr.captured_env.is_some())
        });
        let rule_captures = self
            .types
            .routines()
            .token_captures
            .keys()
            .any(|rule| crate::qualified::package_parent(*rule) == Some(class));
        default_captures
            || rule_captures
            || registry.owner_method_names(owner).into_iter().any(|name| {
                registry.user_methods(class, name).is_some_and(|defs| {
                    defs.iter()
                        .any(|def| def.role_origin.is_none() && def.captured_env.is_some())
                })
            })
    }

    /// Write `captures` into the site cells of `owner`'s methods, when every
    /// method that takes one already has a cell (a kept class's re-entry).
    /// Returns `false`, writing nothing, when some method has none: the
    /// caller then rewrites the definitions, which creates the cells.
    // Cost: O(m), m = `owner`'s user method candidates.
    pub(super) fn write_declared_capture_cells(
        &mut self,
        owner: Symbol,
        captures: &std::collections::HashMap<usize, std::cell::RefCell<Vec<Env>>>,
    ) -> bool {
        let registry = self.types.registry();
        let names = registry.owner_method_names(owner.as_str());
        let takes_capture = |def: &crate::runtime::MethodDef| {
            def.compiled_code
                .as_ref()
                .is_some_and(|code| captures.contains_key(&(std::sync::Arc::as_ptr(code) as usize)))
                && declared_capture_replaceable(def)
        };
        let all_have_cells = names.iter().all(|name| {
            registry.user_methods(owner, *name).is_none_or(|defs| {
                defs.iter()
                    .filter(|def| takes_capture(def))
                    .all(|def| def.capture_cell.is_some())
            })
        });
        if !all_have_cells {
            return false;
        }
        for name in &names {
            for def in registry.user_methods(owner, *name).unwrap_or_default() {
                if !takes_capture(def) {
                    continue;
                }
                let (Some(code), Some(cell)) = (&def.compiled_code, &def.capture_cell) else {
                    continue;
                };
                if let Some(env) = super::vm_register_ops::captures_pop(
                    captures,
                    std::sync::Arc::as_ptr(code) as usize,
                ) {
                    cell.set(env);
                }
            }
        }
        true
    }
}

/// Whether `capture` (marker 1 or none) is one the declared-method
/// capture pass replaces; a closure installed through the MOP keeps its
/// own.
// Cost: O(1).
pub(super) fn declared_capture_replaceable(def: &crate::runtime::MethodDef) -> bool {
    !def.captured_env.as_ref().is_some_and(|env| {
        env.get_sym(crate::symbol::well_known::declared_method_capture())
            .is_some_and(|marker| marker.as_int() != Some(1))
    })
}
