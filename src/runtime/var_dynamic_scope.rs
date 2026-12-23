//! A plain lexical's `is dynamic`, scoped with its declaration (#22155).
//!
//! `my $x is dynamic` used to set a flag in one program-wide name-keyed
//! table, and every plain `my $x` removed it again: a same-named
//! declaration in a sub, a bare block or a loop body erased the outer
//! variable's flag for good, and a later `$CALLER::x` of the outer one died
//! "not declared as dynamic". The flag now lives in the env under
//! `__mutsu_var_dynamic::<name>` ([`MetaNs::VarDynamic`]), in the tier of
//! the declaration, like the variable's `is default` value: a call frame or
//! a bare block takes its own declarations' marks away with its tier.
//!
//! A non-dynamic declaration that shadows a dynamic one writes `False`, so a
//! name resolves to the mark of the declaration it resolves to. A loop or
//! `if` body shares the enclosing tier, so a mark its declaration replaces
//! is journaled for that body's exit restore
//! ([`Interpreter::journal_body_shadowed_meta`]), as the declaration's
//! `is default` and type records are.
//!
//! A twigil name (`$*x`) is dynamic by its spelling and keeps the
//! declared-anywhere table in `LexicalState::var_dynamic_flags`.

use super::*;
use crate::meta_ns::MetaNs;

/// Process-global, monotonic: set the first time any plain lexical is
/// declared `is dynamic` on any interpreter. While clear, no env holds a
/// [`MetaNs::VarDynamic`] key, so a plain declaration and every
/// `is_var_dynamic` of a plain name skip the probe. Process-global for the
/// reason `VAR_DEFAULT_SEEN` is: an interpreter that adopts another one's env
/// inherits its keys.
static PLAIN_DYNAMIC_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Whether any plain lexical has been declared `is dynamic` in the process.
// Cost: O(1).
#[inline]
pub(crate) fn plain_var_dynamic_possible() -> bool {
    PLAIN_DYNAMIC_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

/// Open the declaration paths [`plain_var_dynamic_possible`] gates, for the
/// other metadata a declaration scopes with its variable.
// Cost: O(1).
pub(crate) fn note_scoped_var_meta() {
    PLAIN_DYNAMIC_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
}

/// Whether `env` resolves the plain lexical `bare` (sigil stripped) to a
/// declaration marked `is dynamic`.
// Cost: O(d), d = env tiers walked; O(1) while no plain dynamic exists.
pub(crate) fn env_declares_plain_dynamic(env: &crate::env::Env, bare: &str) -> bool {
    if !plain_var_dynamic_possible() {
        return false;
    }
    let key = MetaNs::VarDynamic.key_for_str(bare);
    crate::symbol::maybe_env_key(key)
        && matches!(env.get_sym(key).map(Value::view), Some(ValueView::Bool(true)))
}

impl Interpreter {
    /// Record a declaration of the plain lexical `bare` (sigil stripped) in
    /// the current scope: `dynamic`, or not dynamic. A non-dynamic one
    /// writes nothing unless it shadows a dynamic one the env resolves the
    /// name to.
    // Cost: O(d), d = env tiers walked; O(1) while no plain dynamic exists.
    pub(crate) fn set_plain_var_dynamic(&mut self, bare: &str, dynamic: bool) {
        if !dynamic && !plain_var_dynamic_possible() {
            return;
        }
        let key = MetaNs::VarDynamic.key_for_str(bare);
        if dynamic {
            PLAIN_DYNAMIC_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
            self.journal_body_shadowed_meta(key);
            self.env.insert_sym(key, Value::TRUE);
        } else if env_declares_plain_dynamic(&self.env, bare) {
            self.journal_body_shadowed_meta(key);
            self.env.insert_sym(key, Value::FALSE);
        }
    }

    /// Before a declaration replaces or removes the metadata key `key` that
    /// an enclosing same-named declaration set, keep its value for the exit
    /// restore of the loop or `if` body running it
    /// (`pop_loop_local_scope`). Such a body shares the enclosing env tier,
    /// so without this the outer variable lost its `is default` / `is
    /// dynamic` for good (#22154, #22155). Only an existing key is kept, and
    /// only the first time in the body, so the restore puts back the value
    /// from before the body ran.
    // Cost: O(d), d = env tiers walked, when a body scope is open; O(1) otherwise.
    pub(crate) fn journal_body_shadowed_meta(&mut self, key: Symbol) {
        let Some(saved) = self.topic_state.loop_local_saved_env.last() else {
            return;
        };
        if saved.contains_key(&key) {
            return;
        }
        let Some(current) = self.env.get_sym(key).cloned() else {
            return;
        };
        if let Some(saved) = self.topic_state.loop_local_saved_env.last_mut() {
            saved.insert(key, Some(current));
        }
    }
}

impl Interpreter {
    /// [`Interpreter::is_var_dynamic`] asked of the scope `env` instead of the
    /// running one: a plain lexical's mark is the one of the declaration
    /// `env` resolves the name to (a caller's frame for `CALLER::`, a frame
    /// of the dynamic chain for `DYNAMIC::`).
    // Cost: as `is_var_dynamic`.
    pub(crate) fn is_var_dynamic_in(&self, env: &crate::env::Env, name: &str) -> bool {
        let bare = crate::runtime::runtime_var_meta::normalize_var_meta_name(name);
        if matches!(bare, "_" | "/" | "!") || bare.starts_with('*') {
            return self.is_var_dynamic(name);
        }
        env_declares_plain_dynamic(env, bare)
    }
}
