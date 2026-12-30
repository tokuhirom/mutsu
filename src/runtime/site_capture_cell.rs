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
use crate::value::Value;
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

    /// What the method's current capture binds `sym` to, when that binding is
    /// the one its frame installs whatever the caller's scope holds: the
    /// capture of a declared method (marker `1`), not that of a closure given
    /// to `.^add_method` (marker `2`).
    // Cost: O(1), two hash probes (a lock read for a method with a cell).
    pub(crate) fn declared_capture_binding(&self, sym: crate::symbol::Symbol) -> Option<Value> {
        let read = |env: &Env| {
            env.get_sym(crate::symbol::well_known::declared_method_capture())
                .filter(|marker| marker.as_int() != Some(2))?;
            env.get_sym(sym).cloned()
        };
        match &self.capture_cell {
            Some(cell) => match cell.with(|env| env.map(read)) {
                Some(found) => found,
                None => read(self.captured_env.as_ref()?),
            },
            None => read(self.captured_env.as_ref()?),
        }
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

    /// `f` of the current capture, read in place.
    // Cost: O(1) plus `f`.
    fn with<R>(&self, f: impl FnOnce(Option<&Env>) -> R) -> R {
        match self.0.read() {
            Ok(guard) => f(guard.as_ref()),
            Err(poisoned) => f(poisoned.into_inner().as_ref()),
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
