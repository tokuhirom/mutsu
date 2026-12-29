//! Lookups confined to the running call frame (ADR-12529).
//!
//! A frame's env chain continues into its callers' tiers, so a plain lookup of
//! a name the frame did not declare can answer with a caller's binding. A
//! reader that has a better source than the callers for such a name (a unit's
//! recorded type lanes, `vm/vm_unit_lexical_meta_lanes.rs`) first asks only
//! the frame's own tiers.

use super::Env;
use crate::symbol::Symbol;
use crate::value::Value;
use std::sync::Arc;

impl Env {
    /// A type namespace binding in this frame or its lexical outer, never
    /// in an intervening caller. Parameter binding uses this even while
    /// ordinary parameter/default lookups temporarily ignore static links.
    // Cost: O(d + l), d = frame/static-outer tiers, l = lexical capture layers.
    pub fn get_lexical_type_binding(&self, key: Symbol, name: Symbol) -> Option<&Value> {
        if crate::symbol::env_key_probe(key) == crate::symbol::EnvKeyProbe::Absent {
            return None;
        }
        let mut current = self;
        loop {
            if let Some(value) = current.inner.get(&key) {
                return Some(value);
            }
            if current.is_tombstoned(key) {
                return None;
            }
            if current.frame_root {
                if let Some(super::static_link::StaticLink::UnitOuter {
                    target,
                    activation,
                    capture_first,
                    capture_names,
                    ..
                }) = current.inner.static_link()
                {
                    if let Some(value) = activation.as_ref().and_then(|capture| capture.get(&key)) {
                        return Some(value);
                    }
                    let captures_type = *capture_first
                        || capture_names
                            .as_ref()
                            .is_some_and(|names| names.contains(&name) || names.contains(&key));
                    if captures_type
                        && let Some(value) = current
                            .fallback
                            .as_deref()
                            .and_then(|capture| capture.get(&key))
                    {
                        return Some(value);
                    }
                    return target.get_sym(key);
                }
                if !current.outer_is_unit {
                    return current
                        .fallback
                        .as_deref()
                        .and_then(|capture| capture.get(&key));
                }
                if current.static_hides(key) {
                    return None;
                }
                return current
                    .outer_is_unit
                    .then_some(current.parent.as_deref())
                    .flatten()
                    .and_then(|parent| Self::program_scope_from(parent).get_sym(key));
            }
            current = current.parent.as_deref()?;
        }
    }

    /// `key`'s binding in the running call frame's own tiers: from this env
    /// down to and including the frame root, never a caller's tier or a
    /// capture. The whole chain when no tier is a frame root (the program
    /// scope, a module body).
    // Cost: O(d), d = the frame's tiers.
    pub fn get_sym_in_frame(&self, key: Symbol) -> Option<&Value> {
        let mut cur = self;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            if cur.frame_root {
                return None;
            }
            cur = cur.parent.as_deref()?;
        }
    }

    /// The first local binding or deletion marker for `key` in this frame.
    /// The second result distinguishes an absent binding from a tombstone:
    /// restoring an inline callback must preserve the latter, while leaving
    /// the former unshadowed so the lexical outer remains visible.
    // Cost: O(d), d = tiers in the running frame.
    #[inline]
    pub fn binding_state_in_frame(&self, key: Symbol) -> (Option<&Value>, bool) {
        if crate::symbol::env_key_probe(key) == crate::symbol::EnvKeyProbe::Absent {
            return (None, false);
        }
        let mut cur = self;
        loop {
            if let Some(value) = cur.inner.get(&key) {
                return (Some(value), false);
            }
            if cur.is_tombstoned(key) {
                return (None, true);
            }
            if cur.frame_root {
                return (None, false);
            }
            let Some(parent) = cur.parent.as_deref() else {
                return (None, false);
            };
            cur = parent;
        }
    }

    /// `key`'s binding in any tier of this env's chain, callers included,
    /// never the base tier (the process-level dynamics) or a capture: where a
    /// call frame that pushed no record of its caller (a light call) still
    /// reaches the caller's bindings.
    // Cost: O(d), d = chain tiers.
    pub fn get_sym_in_tiers(&self, key: Symbol) -> Option<&Value> {
        let mut cur = self;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            cur = cur.parent.as_deref()?;
        }
    }

    /// Which of `keys` the innermost scope binds: each tier of the chain,
    /// followed by the capture of the closure its frame runs. In a tier that
    /// binds several, the last of them. `None` when no tier binds any.
    // Cost: O(t * k) probes, t = tiers up to the one that answers, k = keys.
    pub fn innermost_bound_of(&self, keys: &[Symbol]) -> Option<Symbol> {
        let mut cur = self;
        loop {
            let own = keys.iter().rfind(|key| cur.inner.contains_key(key));
            let bound = own.or_else(|| {
                let capture = cur.fallback.as_deref()?;
                keys.iter().rfind(|key| capture.get(key).is_some())
            });
            if bound.is_some() {
                return bound.copied();
            }
            cur = cur.parent.as_deref()?;
        }
    }

    /// `key`'s binding in a tier above the running call frame: skip the
    /// frame's own tiers (down to and including its frame root), then search
    /// every tier of the callers' chain, as [`Self::get_sym_in_tiers`] does.
    /// `None` when no tier is a frame root (the program scope has no caller
    /// above it) or no caller binds `key`.
    // Cost: O(d), d = chain tiers.
    pub fn get_sym_above_frame(&self, key: Symbol) -> Option<&Value> {
        let mut cur = self;
        while !cur.frame_root {
            cur = cur.parent.as_deref()?;
        }
        cur.parent.as_deref()?.get_sym_in_tiers(key)
    }

    /// Move the caller's variable `key` from the plain value `old` into
    /// `cell`, in `caller` (the env the return restores) and in the running
    /// frame's own view of the caller: the two share their entries until one
    /// is written, so a cell put in `caller` alone leaves a callee that reads
    /// the variable by name with the old value (#24382). Only `caller` changes
    /// when the frame has no caller above it, or sees another binding of
    /// `key` there.
    // Cost: O(d), d = the running frame's tiers, plus the copy-on-write of the
    // caller's innermost tier (twice only when the chain was flattened).
    pub fn box_caller_binding(&mut self, key: Symbol, old: &Value, cell: &Value, caller: &mut Env) {
        let view = self
            .caller_view_mut()
            .filter(|view| view.inner.get(&key).is_some_and(|v| v.same_binding(old)));
        let Some(view) = view else {
            caller.insert_sym(key, cell.clone());
            return;
        };
        let shared = Arc::ptr_eq(&view.inner, &caller.inner);
        caller.insert_sym(key, cell.clone());
        let view = Arc::make_mut(view);
        if shared {
            view.inner = Arc::clone(&caller.inner);
        } else {
            view.insert_sym(key, cell.clone());
        }
    }

    /// The env the running frame was pushed over: its view of the caller.
    // Cost: O(d), d = the running frame's tiers.
    fn caller_view_mut(&mut self) -> Option<&mut Arc<Env>> {
        let parent = self.parent.as_mut()?;
        if self.frame_root {
            return Some(parent);
        }
        Arc::make_mut(parent).caller_view_mut()
    }

    /// `key` as the CALLER sees it: skip the running call frame's tiers (down
    /// to and including its frame root), then look the name up from the
    /// caller's env, through the caller's own frame and its static link (the
    /// lexical scopes it is declared in), never through an older caller. For a
    /// callee binding its arguments: a same-named variable of a grand-caller is
    /// another variable (#16177), while a free variable the caller reads from
    /// an enclosing scope is the caller's own. `None` when the running frame
    /// has no caller above it (the program scope).
    // Cost: O(d), d = the two frames' tiers.
    pub fn get_sym_in_caller_frame(&self, key: Symbol) -> Option<&Value> {
        let mut cur = self;
        loop {
            let parent = cur.parent.as_deref();
            if cur.frame_root {
                return super::static_link::with_static_links_honoured(|| parent?.get_sym(key));
            }
            cur = parent?;
        }
    }

    /// A variable's type record (`__mutsu_type::x` and kin) when the running
    /// code declares the variable itself (ADR-13757 step 4): the record was
    /// written in this frame, so the lookup ends at the frame root and never
    /// reads a same-named record of a frame that called it. A key removed in
    /// a tier of the frame (an untyped parameter's shadowing) answers `None`.
    /// The whole chain when no tier is a frame root (the program scope).
    // Cost: O(d), d = the frame's tiers.
    pub fn get_record_in_frame(&self, key: Symbol) -> Option<&Value> {
        let mut cur = self;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            if cur.is_tombstoned(key) || cur.frame_root {
                return None;
            }
            match cur.parent.as_deref() {
                Some(parent) => cur = parent,
                None => return cur.base_get(key),
            }
        }
    }

    /// Remove a variable's shadow metadata only when this frame owns that
    /// record. A caller's same-named record belongs to another binding: an
    /// untyped declaration here has nothing to delete or tombstone there.
    /// Captured records still use the ordinary removal because a declaration
    /// in a closure must hide its lexical outer's record.
    // Cost: O(d), d = tiers in the running frame.
    pub fn remove_record_in_frame(&mut self, key: Symbol) {
        debug_assert!(key.shadow_meta_subject().is_some());
        let mut cur: &Env = self;
        loop {
            if cur.inner.contains_key(&key) || cur.fallback.is_some() {
                self.remove_sym(key);
                return;
            }
            if cur.is_tombstoned(key) || cur.frame_root {
                return;
            }
            let Some(parent) = cur.parent.as_deref() else {
                return;
            };
            cur = parent;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn removing_missing_record_does_not_tombstone_caller_record() {
        let name = crate::sym!("frame_record_owner_probe");
        let record = crate::meta_ns::MetaNs::Type.key(name);
        let mut caller = Env::new();
        caller.insert_sym(record, Value::str("Int".to_string()));
        let mut callee = Env::scoped_child(caller);
        callee.insert_sym(name, Value::int(1));

        callee.remove_record_in_frame(record);
        assert_eq!(callee.get_record_in_frame(record), None);
        assert!(callee.tombstones.is_none());
        assert_eq!(
            callee.parent.as_deref().unwrap().get_sym(record),
            Some(&Value::str("Int".to_string()))
        );
    }

    #[test]
    fn removing_owned_record_still_hides_lower_record() {
        let name = crate::sym!("owned_frame_record_probe");
        let record = crate::meta_ns::MetaNs::Type.key(name);
        let mut caller = Env::new();
        caller.insert_sym(record, Value::str("Int".to_string()));
        let mut callee = Env::scoped_child(caller);
        callee.insert_sym(record, Value::str("Str".to_string()));

        callee.remove_record_in_frame(record);
        assert_eq!(callee.get_record_in_frame(record), None);
        assert!(
            callee
                .tombstones
                .as_ref()
                .is_some_and(|t| t.contains(&record))
        );
    }
}
