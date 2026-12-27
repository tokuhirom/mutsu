//! The routine-owned implicits -- `$/` with its capture views, `$!` and `$_`
//! -- looked up by name without passing the routine that owns them
//! (ADR-12529 phase 3, slices 10, 11 and 13).
//!
//! In Raku every routine declares its own `$/` (and with it `$0`, `$<name>`,
//! which are views into it) and its own `$!`, initially `Nil`; a block has
//! none of its own and uses those of the routine it is lexically inside.
//! mutsu keeps them as env names (`/`, `0`, `<name>`, `!`) written into
//! whatever frame runs the match or the `try`, and a frame's env is chained
//! over its caller's. A routine's writes were already kept out of its caller
//! (the return merge skips [`crate::symbol::flags::ROUTINE_SCOPED_IMPLICIT`]
//! names), but a read that missed the routine's own frame walked on into the
//! caller frames and answered with the caller's (#12398, #12902): `m:c`
//! continued from the caller's position, and a sub with parameters started
//! with the caller's `$!`.
//!
//! A routine's frame root is marked [`Env::mark_owns_routine_state`], and a
//! lookup of a routine-owned name ([`Symbol::is_routine_owned`]) does not pass
//! it: the routine has not set it yet, so the answer is "unset" (`Nil`).
//! A block's frame root -- a closure called from somewhere else, whose
//! capture (`Env::fallback`) is its lexical scope -- answers `$/` and `$!`
//! from that capture instead of from its caller, so a block passed to another
//! routine reads those of the scope it was written in. Its capture views go
//! on to the caller, where a routine running the block per match (`.subst`,
//! `.trans`) publishes them, and stop at the owning routine like any other
//! read; a miss there derives them from `$/`. The block's *writes* reach its
//! scope through the shared cells its creation boxed `$/` and `$!` into
//! (`Interpreter::capture_block_match_var`), which the setters store through
//! ([`Env::assign_match_var`], [`Env::assign_error_var`]).
//!
//! The topic `$_` takes the same walk ([`crate::symbol::flags::ROUTINE_OWNED`]),
//! with two differences. A routine's own starts as `Any`, not unset, so the
//! owning frame root answers `Any` -- which is why no call path inserts one
//! per call any more. And a block that binds its own (an argument, a `for`
//! or `.map` iteration) binds it in its frame; only one called with no
//! argument reaches its frame root, which answers from its capture, and a
//! capture made in a routine that had not set its `$_` holds that routine's
//! `Any` (`Env::layered_capture`).
//!
//! The marking costs nothing per lookup on any other chain: the walk is
//! selected by `Env::chain_has_routine_owner`, a latch like
//! `chain_has_static_link`, and only for the handful of routine-owned
//! symbols, which the lookup's miss path learns from the same flag read that
//! answers `maybe_env_key` (`symbol::env_key_probe`).

use super::Env;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// The `$_` a routine starts with: `Any`, which its frame root answers until
/// the routine binds its own, so a call inserts nothing for it.
// Cost: O(1) after the first call per process.
fn routine_topic() -> &'static Value {
    static ANY: std::sync::OnceLock<Value> = std::sync::OnceLock::new();
    ANY.get_or_init(|| Value::package(crate::symbol::wk::any()))
}

/// The `$/` a [`Env::publish_match_var`] replaced: the shared cell it stored
/// through and the value the cell held, or the binding it shadowed.
pub enum SavedMatchVar {
    Cell(crate::gc::Gc<crate::value::ContainerCell>, Value),
    Binding(Option<Value>),
}

impl Env {
    /// Mark this frame root as a routine's, owning its `$/` and `$!`: a lookup
    /// of one (or of a capture view) that misses the frame stops here.
    // Cost: O(1).
    #[inline]
    pub fn mark_owns_routine_state(&mut self) {
        debug_assert!(self.frame_root, "only a frame root owns routine state");
        self.owns_routine_state = true;
        self.chain_has_routine_owner = true;
    }

    /// Whether this env is a frame root marked by
    /// [`Self::mark_owns_routine_state`].
    // Cost: O(1).
    #[inline]
    pub fn owns_routine_state(&self) -> bool {
        self.owns_routine_state
    }

    /// Whether the running call frame is a routine's own -- its frame root is
    /// marked by [`Self::mark_owns_routine_state`] -- rather than a block's,
    /// whose `$/` and `$!` are its lexical scope's.
    // Cost: O(d), d = tiers between this env and the running frame root.
    pub fn running_frame_owns_routine_state(&self) -> bool {
        let mut cur = self;
        loop {
            if cur.frame_root {
                return cur.owns_routine_state;
            }
            match cur.parent.as_deref() {
                Some(parent) => cur = parent,
                None => return false,
            }
        }
    }

    /// Look up a routine-owned name (`/`, `0`, `<name>`, `!`) as the running
    /// code sees it: the innermost tier that binds it, but never past the
    /// frame root of the routine that owns it; and `$/` or `$!` never past a
    /// block's frame root into its caller -- a block's are its lexical
    /// scope's, which its capture holds.
    // Cost: O(d), d = tiers between the lookup and the owning frame root.
    pub fn get_routine_owned_sym(&self, key: Symbol) -> Option<&Value> {
        let mut cur = self;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            if cur.is_tombstoned(key) {
                return None;
            }
            if cur.frame_root {
                if cur.owns_routine_state {
                    // A routine's own `$_` starts as `Any`; the others unset.
                    return (key == crate::symbol::wk::topic()).then(routine_topic);
                }
                // A block's `$/` and `$!` are its lexical scope's, which its
                // capture holds. Its capture views (`$0`, `$<name>`) go on to the
                // caller: a routine that runs the block for a match (`.subst`,
                // `.trans`) publishes them there, and past the owning routine
                // the read derives them from `$/` instead.
                if let Some(fb) = &cur.fallback
                    && (key == crate::symbol::wk::match_var()
                        || key == crate::symbol::wk::error_var())
                {
                    return fb.get(&key);
                }
                // A block called with no argument reads its lexical scope's
                // `$_` (one that binds its own found it in its frame above).
                // A capture that holds none was made in a routine that had not
                // set its own, whose root answers `Any`.
                if let Some(fb) = &cur.fallback
                    && key == crate::symbol::wk::topic()
                {
                    return Some(match fb.get(&key) {
                        Some(v) => v,
                        None => routine_topic(),
                    });
                }
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => break,
            }
        }
        // No owning frame on the way: the program scope's own tiers, which
        // the ordinary walk answers from (base tier and flat-capture layers
        // included).
        self.get_sym_walk(key)
    }

    /// Set `$/` to a match result, as the running code sees it: when the
    /// visible binding is a shared cell -- the one a block that touches the
    /// match state shares with the scope it was written in -- store through
    /// it, so the scope's `$/` and every block sharing it see the result;
    /// otherwise bind it in this frame. Binding a `$/` (a parameter, `my $/`)
    /// is not this: it always rebinds.
    // Cost: O(d), d = tiers between the write and the owning frame root.
    #[inline]
    pub fn assign_match_var(&mut self, value: Value) {
        // `$/` is a `$` container: the list a `:g` match leaves there is one
        // item (`for $/ { … }` runs once). `is_array_view_value` first, a tag
        // probe: viewing the value would force a lazy Match.
        let value = if value.is_array_view_value()
            && let ValueView::Array(items, kind) = value.view()
            && !kind.is_itemized()
        {
            Value::array_with_kind(items.clone(), kind.itemize())
        } else {
            value
        };
        self.assign_routine_owned(crate::symbol::wk::match_var(), value);
    }

    /// Set `$!`, as [`Self::assign_match_var`] sets `$/`: through the cell a
    /// block shares with its scope, else bound in this frame.
    // Cost: O(d), as `assign_match_var`.
    #[inline]
    pub fn assign_error_var(&mut self, value: Value) {
        self.assign_routine_owned(crate::symbol::wk::error_var(), value);
    }

    /// Give an inlined BEGIN/CHECK phaser its own `$!` binding. Inserting a
    /// plain value shadows a captured outer cell, so a closure from outside
    /// the phaser still reads its original exception while the phaser runs.
    // Cost: O(1) expected.
    pub fn begin_phaser_error_var(&mut self) -> Option<Value> {
        let key = crate::symbol::wk::error_var();
        let previous = self.inner.get(&key).cloned();
        self.insert_sym(key, Value::NIL);
        previous
    }

    /// Give a block of 6.e its own `$/`, holding `value`. As in
    /// [`Self::begin_phaser_error_var`], the plain value shadows a cell that is
    /// shared with the scope around the block.
    // Cost: O(1) expected.
    pub fn begin_own_match_var(&mut self, value: Value) -> Option<Value> {
        let key = crate::symbol::wk::match_var();
        let previous = self.inner.get(&key).cloned();
        self.insert_sym(key, value);
        previous
    }

    /// Restore the binding shadowed by [`Self::begin_own_match_var`].
    // Cost: O(1) expected.
    pub fn end_own_match_var(&mut self, previous: Option<Value>) {
        let key = crate::symbol::wk::match_var();
        if let Some(previous) = previous {
            self.insert_sym(key, previous);
        } else {
            self.unshadow_sym(key);
        }
    }

    /// Restore the binding shadowed by [`Self::begin_phaser_error_var`].
    // Cost: O(1) expected.
    pub fn end_phaser_error_var(&mut self, previous: Option<Value>) {
        let key = crate::symbol::wk::error_var();
        if let Some(previous) = previous {
            self.insert_sym(key, previous);
        } else {
            self.unshadow_sym(key);
        }
    }

    // Cost: O(d), d = tiers between the write and the owning frame root.
    fn assign_routine_owned(&mut self, key: Symbol, value: Value) {
        // The common case, a frame setting it again: its own tier already
        // binds a plain value, which nothing below can shadow.
        if self.inner.get(&key).is_some_and(|v| !v.is_container_ref()) {
            self.insert_sym(key, value);
            return;
        }
        // `is_container_ref` first: viewing the previous value would force a
        // lazy Match the program never looked at.
        if let Some(bound) = self.get_routine_owned_sym(key)
            && bound.is_container_ref()
            && let ValueView::ContainerRef(cell) = bound.view()
        {
            Value::store_through_cell(&cell, &value.deref_container());
            return;
        }
        self.insert_sym(key, value);
    }

    /// Publish `value` as `$/` for a block the running builtin is about to call
    /// per match (`.subst`, `.trans`), the way [`Self::assign_match_var`]
    /// sets it, and return what [`Self::restore_match_var`] needs to put the
    /// previous `$/` back afterwards.
    // Cost: O(d), as `assign_match_var`.
    pub fn publish_match_var(&mut self, value: Value) -> SavedMatchVar {
        let key = crate::symbol::wk::match_var();
        // `is_container_ref` first: viewing the previous `$/` would force a
        // lazy Match the program never looked at.
        if let Some(bound) = self.get_routine_owned_sym(key)
            && bound.is_container_ref()
            && let ValueView::ContainerRef(cell) = bound.view()
        {
            let old = cell.load();
            Value::store_through_cell(&cell, &value.deref_container());
            return SavedMatchVar::Cell(cell.clone(), old);
        }
        let old = self.get_sym(key).cloned();
        self.insert_sym(key, value);
        SavedMatchVar::Binding(old)
    }

    /// The `$/` of the running scope as it is now, for
    /// [`Self::restore_match_var`] to put back.
    // Cost: O(d), d = tiers to the owning frame root.
    pub fn save_match_var(&self) -> SavedMatchVar {
        let bound = self.get_routine_owned_sym(crate::symbol::wk::match_var());
        if let Some(bound) = &bound
            && bound.is_container_ref()
            && let ValueView::ContainerRef(cell) = bound.view()
        {
            return SavedMatchVar::Cell(cell.clone(), cell.load());
        }
        SavedMatchVar::Binding(bound.cloned())
    }

    /// Undo a [`Self::publish_match_var`], or go back to a
    /// [`Self::save_match_var`].
    // Cost: O(1).
    pub fn restore_match_var(&mut self, saved: SavedMatchVar) {
        let key = crate::symbol::wk::match_var();
        match saved {
            SavedMatchVar::Cell(cell, old) => Value::store_through_cell(&cell, &old),
            SavedMatchVar::Binding(Some(old)) => {
                self.insert_sym(key, old);
            }
            SavedMatchVar::Binding(None) => {
                self.remove_sym(key);
            }
        }
    }

    /// Make `flat`, a flattening of this chain, answer every routine-owned
    /// name as a lookup on the chain does. A flattening merges every tier's
    /// names, the callers' included, so without this a routine frame replaced
    /// by its flattening (a method call flattens the running frame) would read
    /// its caller's `$/` or `$!` from then on.
    // Cost: O(c * d), c = routine-owned names bound in `flat` (`/`, `!` plus
    // the capture-shaped symbols, a hash probe each), d = chain tiers; nothing
    // unless the chain has an owning frame.
    /// Make a closure capture's own entries for `$/` and `$!` the bindings the
    /// creating frame sees ([`Self::get_routine_owned_sym`]). The capture
    /// walks keep the creating frame's tiers plus the chain's flat tail (the
    /// program scope), and take a volatile name from the first tier that
    /// holds it, ahead of the frame root's capture fallback. A block's `$/`
    /// is its lexical scope's, which that fallback holds, so a `$/` the tail
    /// happens to bind would otherwise shadow it: a block created inside a
    /// block that a routine called would read the program scope's `$/`, not
    /// the routine's (EEL 0.3's `[ ... ]` group patterns, #19536).
    // Cost: O(d) per name the capture holds, d = tiers to the owning frame
    // root; nothing unless the chain has a capture fallback or an owner.
    pub(super) fn settle_captured_match_vars(&self, own: &mut super::SymMap) {
        if !(self.chain_has_fallback || self.chain_has_routine_owner) {
            return;
        }
        for key in [
            crate::symbol::wk::match_var(),
            crate::symbol::wk::error_var(),
        ] {
            let Some(held) = own.get(&key) else {
                continue;
            };
            match self.get_routine_owned_sym(key) {
                Some(live) if live.same_binding(held) => {}
                Some(live) => {
                    own.insert(key, live.clone());
                }
                None => {
                    own.remove(&key);
                }
            }
        }
    }

    pub(super) fn settle_routine_owned(&self, flat: &mut Env) {
        if !self.chain_has_routine_owner {
            return;
        }
        let mut fixes: Vec<(Symbol, Option<Value>)> = Vec::new();
        let mut check = |key: Symbol| {
            let Some(held) = flat.inner.get(&key) else {
                return;
            };
            match self.get_routine_owned_sym(key) {
                Some(live) if live.same_binding(held) => {}
                // Unset and `Nil` read the same, and leaving the entry keeps
                // a flattening that shares its map (an empty frame over a
                // flat caller) from copying it.
                None if held.is_nil() => {}
                live => fixes.push((key, live.cloned())),
            }
        };
        check(crate::symbol::wk::match_var());
        check(crate::symbol::wk::error_var());
        check(crate::symbol::wk::topic());
        crate::symbol::for_each_capture_shaped_symbol(check);
        if fixes.is_empty() {
            return;
        }
        let tier = flat.cow_mut();
        for (key, live) in fixes {
            match live {
                Some(v) => {
                    tier.insert(key, v);
                }
                None => {
                    tier.remove(&key);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn slash() -> Symbol {
        crate::sym!("/")
    }

    #[test]
    fn a_routine_frame_does_not_see_its_callers_match() {
        let mut caller = Env::new();
        caller.insert_sym(slash(), Value::int(1));
        let mut frame = Env::scoped_child(caller.clone());
        frame.mark_owns_routine_state();
        assert!(frame.get_sym(slash()).is_none());
        assert!(!frame.contains_key_sym(slash()));
        // Its own match answers.
        frame.insert_sym(slash(), Value::int(2));
        assert_eq!(frame.get_sym(slash()).cloned(), Some(Value::int(2)));
        // A frame that is not a routine's keeps reading through.
        let other = Env::scoped_child(caller);
        assert_eq!(other.get_sym(slash()).cloned(), Some(Value::int(1)));
    }

    #[test]
    fn a_block_tier_inside_the_routine_sees_the_routines_match() {
        let mut frame = Env::scoped_child(Env::new());
        frame.mark_owns_routine_state();
        frame.insert_sym(slash(), Value::int(3));
        let (block, _) = Env::open_block_tier(frame).ok().unwrap();
        assert_eq!(block.get_sym(slash()).cloned(), Some(Value::int(3)));
    }
}
