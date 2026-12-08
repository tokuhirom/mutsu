//! A variable's type record follows the variable (ADR-13757 step 4).
//!
//! A typed declaration records its constraint as an env entry keyed by the
//! variable's name (`__mutsu_type::x` and its hash-key twin), next to the
//! variable, in the frame that declares it. A by-name lookup of that record
//! used to walk the whole caller chain, so when the frame that binds the
//! variable has no record (an untyped or `Mu` parameter, a binder that writes
//! none), the walk went on and found a same-named record of a frame that
//! called it: a caller's `Str $input` constrained a callee's `$input`.
//!
//! [`Env::get_record_sym`] answers instead with the record of the variable
//! the running code sees: the walk ends at the frame root of a routine that
//! has a lexical outer of its own (`Env::walk_with_fallback`), and a block or
//! closure frame, whose outer is the frame that ran it, keeps walking. The
//! frame the lookup starts in keeps its own rules (the static link and the
//! capture, `Env::get_sym`); a slot the running code declares reads its record
//! in its frame only (`Env::get_record_in_frame`). A sigilless alias parameter
//! carries its source's record under its own name (the binder writes it).

use super::Env;
use super::static_link::same_variable;
use crate::symbol::Symbol;
use crate::value::Value;

impl Env {
    /// [`Self::get_sym_with_fallback`]'s walk. With `follow`, `key` is the
    /// record of the variable `follow` and the walk ends at the running
    /// routine's lexical frame roots.
    pub(super) fn walk_with_fallback(&self, key: Symbol, follow: Option<Symbol>) -> Option<&Value> {
        let mut cur = self;
        // A record may continue into an enclosing frame. Keep that frame's
        // top tier so its own binding wins over the linked outer's names.
        let mut frame_head = self;
        // Tail-most wins, so keep overwriting: a closure created inside another
        // closure's body chains over it, and the outer capture is the enclosing
        // lexical scope of the inner one.
        let mut found = None;
        // A plain lookup uses only the starting frame's root to choose its
        // lexical continuation. A record lookup reapplies the boundary at
        // each enclosing frame: an untyped local there hides a typed caller.
        let mut origin_root_seen = false;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            if cur.is_tombstoned(key) {
                return None;
            }
            if let Some(fb) = &cur.fallback {
                // A layered capture's own system-name layers resolve above
                // the base, as its flat copy did (`Layer::above_base`). Only
                // a flat env -- the chain's tail -- carries them.
                if fb.has_above_base()
                    && cur.parent.is_none()
                    && let Some(v) = fb.get_above_base(&key)
                {
                    return Some(v);
                }
                if let Some(v) = fb.get_below_base(&key) {
                    found = Some(v);
                }
            }
            if cur.frame_root && !origin_root_seen {
                origin_root_seen = true;
                if let Some(v) = cur.static_capture_hit(key) {
                    return Some(v);
                }
                if cur.static_hides(key) {
                    // A program-scope binding the running code cannot see:
                    // the lookup ends with what a capture gave (#13604).
                    return found;
                }
                if let Some(v) = cur.closure_outer_hit(key) {
                    return Some(v);
                }
                if cur.closure_outer_ends(key) {
                    return found;
                }
                // A closure whose capture holds the variable takes the
                // variable's record from that capture too, never from the
                // frames that happen to call it (ADR-13757).
                if let Some(subject) = key.shadow_meta_subject()
                    && cur
                        .fallback
                        .as_deref()
                        .is_some_and(|fb| fb.get(&subject).is_some())
                {
                    return found;
                }
                // A variable's record follows the variable: it takes the link
                // only when the program scope binds the variable and the frame
                // either does not or holds that same container (an element
                // store seeds a captured cell's container under its name). A
                // record of a variable the frame binds to something else (a
                // sigilless alias's mirror) or does not bind yet keeps the
                // walk it had; the running code's own untyped locals no
                // longer ask (`DeclaredConstraint::Untyped`, ADR-13757).
                if let Some(outer) = cur.static_skip(key)
                    && key.shadow_meta_subject().is_none_or(|subject| {
                        outer.get_sym(subject).is_some_and(|theirs| {
                            (if follow.is_some() { frame_head } else { self })
                                .get_sym_in_frame(subject)
                                .is_none_or(|mine| same_variable(mine, theirs))
                        })
                    })
                {
                    if follow.is_some() {
                        origin_root_seen = false;
                        frame_head = outer;
                    }
                    cur = outer;
                    continue;
                }
                // A routine's record is the variable's own, and the variable is
                // not reached through the frames that called it (ADR-13757
                // step 4): a caller's `my Int @x` says nothing about this
                // code's `@x`. A sigilless alias parameter carries its
                // source's record under its own name (the binder writes it,
                // `alias_param_declared_type`). A frame with no outer of its
                // own is a block or closure running inside the frame below it,
                // whose records are its scope, so those keep the walk.
                if follow.is_some() && cur.has_static_outer() {
                    return found;
                }
                // A block or nested routine without its own static outer
                // continues into the frame that ran it. That frame must
                // still apply its own record boundary: its untyped local
                // cannot inherit a same-named typed caller's record.
                if follow.is_some() {
                    origin_root_seen = false;
                }
            }
            match &cur.parent {
                Some(parent) => {
                    if follow.is_some() && cur.frame_root {
                        frame_head = parent;
                    }
                    cur = parent;
                }
                None => break,
            }
        }
        cur.base_get(key).or(found)
    }

    /// The record `key` (`__mutsu_type::x` and kin) of the variable it names,
    /// as the frame that binds the variable holds it. Any other key is an
    /// ordinary [`Self::get_sym`].
    // Cost: O(d), d = chain tiers walked.
    pub(crate) fn get_record_sym(&self, key: Symbol) -> Option<&Value> {
        let Some(subject) = key
            .shadow_meta_subject()
            .filter(|subject| subject.is_plain_user_lexical())
        else {
            return self.get_sym(key);
        };
        if let Some(v) = self.inner.get(&key) {
            return Some(v);
        }
        match crate::symbol::env_key_probe(key) {
            crate::symbol::EnvKeyProbe::Absent => None,
            crate::symbol::EnvKeyProbe::RoutineOwned if self.chain_has_routine_owner => {
                self.get_sym(key)
            }
            _ => self.walk_with_fallback(key, Some(subject)),
        }
    }
}
