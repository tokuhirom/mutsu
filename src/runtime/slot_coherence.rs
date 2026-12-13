//! The dual-store reconciliation log (ADR-21711 E3, `frame` subsystem).
//!
//! `locals` (slots) and `env` (names) are both stores today. These fields
//! record by-name `env` writes that have not yet reached the slot of the frame
//! that owns the variable, and the call sites that drain them into slots
//! (docs/vm-single-store.md, class R2 and Slice F). They are not arguments of
//! one call: several outlive the call that produced them on purpose. Each
//! field leaves when the single-store work makes it unnecessary.

use crate::symbol::Symbol;
use crate::value::Value;

#[derive(Default)]
pub(crate) struct SlotCoherence {
    /// When `Some`, a *carrier* (EVAL / interpreter fallback) is running and
    /// every by-name env write through `set_env_with_main_alias` logs its name
    /// here. On carrier return, exactly these names are written back into the
    /// caller's slots (`writeback_carrier_writes`). See docs/vm-single-store.md
    /// Slice B.
    pub(crate) carrier_writes: Option<std::collections::HashSet<String>>,
    /// Pending env updates from regex code blocks, to be synced to VM locals.
    pub(crate) pending_local_updates: Vec<(String, Value)>,
    /// Slice F (env<->locals coherence): the caller-variable *source* names that
    /// the most recent compiled-function return wrote back via an `is rw` /
    /// `is raw` / aliased-container parameter (`apply_rw_bindings_to_env`). The
    /// writeback mutates the caller's variable in `env` by name; the call-site op
    /// (which holds the caller's `code`) drains this list and writes each value
    /// straight through to the caller's local slot, so the slot stays coherent
    /// without the reverse `sync_locals_from_env` pull.
    pub(crate) pending_rw_writeback_sources: Vec<String>,
    /// `rw-arg writeback source name -> caller local slot`, captured at arg-binding
    /// time (clobber-safe: before the callee body runs) from
    /// `pending_call_arg_source_slots`. The value also records the call-frame depth
    /// that owns the slot. The rw writeback drain (`apply_pending_rw_writeback`)
    /// prefers this slot over the by-name resolution only at that depth, so a
    /// nested frame with a same-named local cannot consume the pending writeback.
    pub(crate) pending_rw_writeback_slots: crate::runtime::rw_writeback_slots::RwWritebackSlots,
    /// Like `pending_rw_writeback_sources` but for writes that target a *caller
    /// frame's* lexical by name (`callframe(d).my.<$x> = v` / `$CALLER::x = v`).
    /// These differ in two ways: (1) the target slot lives several frames up, not
    /// in the immediate caller, so a source unmatched at one call site must be
    /// RETAINED (not dropped) until it reaches the frame that owns the slot — an
    /// intervening *deeper* call (the writer making another call before returning)
    /// must not consume it; (2) the value is read from env at drain time, same as
    /// the rw list. Drained at the same call sites, with retain-on-miss semantics.
    ///
    /// A **set**, not a list: the entries are an unordered pending-work set (each
    /// names a distinct variable, so no two of them target the same slot and the
    /// drain order cannot matter), every producer already deduplicated against it
    /// before pushing, and retain-on-miss means it is long-lived — after loading a
    /// handful of modules it holds hundreds of names that no frame will ever own
    /// (enum values, constants, exported symbols; see
    /// `apply_pending_caller_var_writeback_slow`). A `Vec` made both the
    /// dedup-on-insert and the drain linear in that accumulated size.
    pub(crate) pending_caller_var_writeback: rustc_hash::FxHashSet<Symbol>,
    /// The subset of [`Self::pending_caller_var_writeback`] that came from a write
    /// whose TARGET NAME was resolved at RUN TIME — `$::($n) = v`, `::('$x') = v`,
    /// an assignment inside an `EVAL`'d snippet. Only these names are carried
    /// across a frame boundary by `propagate_pending_caller_writes`.
    ///
    /// Kept separate on purpose: the main list is fed by many long-standing
    /// mechanisms (an `is rw` writeback whose slot is not in this frame, a Proxy
    /// STORE, a `$CALLER::x` write, the shared-var lane), and replaying *those*
    /// into every intervening caller env is far too blunt — it broke a
    /// `given $in { when IO::Handle {...} }` dispatch in the bundled Text::CSV by
    /// carrying an unrelated frame's `in` upward. A runtime-name write is exactly
    /// the case the compile-time filters cannot see, so it is the only one that
    /// needs the extra hop.
    ///
    /// Entries are dropped by `apply_pending_caller_var_writeback` at the same
    /// moment the main list drops them: when a frame that actually owns the slot
    /// has absorbed the value.
    pub(crate) pending_runtime_name_writes: Vec<String>,
    pub(crate) pending_alias_bind_names: Vec<(String, String)>,
}
