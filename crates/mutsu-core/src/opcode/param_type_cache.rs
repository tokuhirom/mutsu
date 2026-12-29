//! The per-routine cache of a method's resolved parameter types (ADR-21102
//! extended to parameters): for one registry write generation and one owner
//! class, each typed parameter's resolved constraint and the instance
//! type-check memo's key for it.

use crate::symbol::Symbol;
use std::sync::Arc;

/// One typed parameter's entry: the constraint as resolution spells it in the
/// method's scope, and the type half of the instance memo's key for it
/// (`None` when the memo refuses the type).
#[derive(Debug)]
pub struct ParamTypeKey {
    pub resolved: Arc<str>,
    pub memo: Option<(Symbol, bool)>,
    /// Set when the constraint means the core type of that name here and an
    /// argument's shape can answer it.
    pub inline: Option<super::inline_param_admission::InlineParamAdmission>,
    /// The type object an omitted named parameter without a default binds;
    /// `None` when the general binder has to answer (a subset's refinee is
    /// checked, a `:D` type has none).
    pub omitted: Option<crate::value::Value>,
}

/// Per parameter index, its [`ParamTypeKey`]; `None` for an untyped
/// parameter or the invocant.
pub type ParamTypeKeys = Arc<[Option<ParamTypeKey>]>;

#[derive(Debug)]
struct ParamTypeEntry {
    generation: u64,
    owner: Symbol,
    keys: ParamTypeKeys,
}

/// The one-entry cache a method body keeps, synchronized like
/// [`super::ReturnSpecCache`]: one lock, tagged with the interpreter's
/// registry write generation (a range of its own per interpreter). A cloned
/// or decoded chunk starts cold.
#[derive(Debug, Default)]
pub struct ParamTypeCache(std::sync::Mutex<Option<ParamTypeEntry>>);

impl Clone for ParamTypeCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl ParamTypeCache {
    /// The keys filled for `owner` in `generation`.
    // Cost: one uncontended lock and an `Arc` clone.
    pub fn get(&self, generation: u64, owner: Symbol) -> Option<ParamTypeKeys> {
        let guard = self.0.lock().unwrap_or_else(|e| e.into_inner());
        guard
            .as_ref()
            .filter(|e| e.generation == generation && e.owner == owner)
            .map(|e| Arc::clone(&e.keys))
    }

    // Cost: one uncontended lock.
    pub fn set(&self, generation: u64, owner: Symbol, keys: ParamTypeKeys) {
        *self.0.lock().unwrap_or_else(|e| e.into_inner()) = Some(ParamTypeEntry {
            generation,
            owner,
            keys,
        });
    }
}
