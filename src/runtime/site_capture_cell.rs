//! The per-site capture cell of a kept lexical class (ADR-17639 D1).
//!
//! A `my class` declared in a routine is one type per declaration site, and
//! its methods read the frame of the routine's most recent entry (rakudo:
//! `sub g($x) { my class D { method m { $x } }; D }` makes `g(1).m` and
//! `g(2).m` both `2` once `g(2)` ran). A re-entry that keeps the class used to
//! rewrite every `MethodDef`'s `captured_env`, which bumps
//! `Registry::method_generation` and so empties every method, multi-dispatch
//! and call-plan cache in the program on every call of the routine.
//!
//! The methods of such a registration instead hold one of these cells, each
//! method its own (its capture is specific to its free variables). A re-entry
//! writes the new environment into the cell, which every clone of the
//! `MethodDef` (the registry's, and each cached `Arc<MethodDef>`) shares, so
//! no definition changes and no cache needs flushing.

use crate::env::Env;
use std::sync::RwLock;

impl super::MethodDef {
    /// The lexical environment the method closes over: its site cell's
    /// current capture when it has one, else `captured_env`.
    // Cost: O(1) (an `Arc` bump; a lock read for a method with a cell).
    pub(crate) fn capture_env(&self) -> Option<Env> {
        self.capture_cell
            .as_ref()
            .and_then(|cell| cell.get())
            .or_else(|| self.captured_env.clone())
    }

    /// Whether the method closes over any environment.
    // Cost: O(1).
    pub(crate) fn has_capture(&self) -> bool {
        self.capture_cell.is_some() || self.captured_env.is_some()
    }
}

/// One method's capture, shared by every clone of its definition.
#[derive(Debug, Default)]
pub(crate) struct SiteCaptureCell(RwLock<Option<Env>>);

impl SiteCaptureCell {
    // Cost: O(1).
    pub(crate) fn new(env: Env) -> Self {
        Self(RwLock::new(Some(env)))
    }

    /// The current capture (an `Arc` bump of the stored environment).
    // Cost: O(1).
    pub(crate) fn get(&self) -> Option<Env> {
        match self.0.read() {
            Ok(guard) => guard.clone(),
            Err(poisoned) => poisoned.into_inner().clone(),
        }
    }

    /// Replace the capture; every holder of the cell reads `env` from now on.
    // Cost: O(1) (the previous environment is dropped).
    pub(crate) fn set(&self, env: Env) {
        let mut guard = match self.0.write() {
            Ok(guard) => guard,
            Err(poisoned) => poisoned.into_inner(),
        };
        *guard = Some(env);
    }
}
