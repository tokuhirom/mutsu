//! The `GetLocal` env cell-adoption probe (ADR-0097 §15).
//!
//! A slot can hold a plain value while this frame's env overlay holds a
//! `ContainerRef` or `Proxy` under the same symbol. The slow `GetLocal` chain
//! adopts that container into the slot. ADR-0097 §15 makes the divergence an
//! invariant violation — every site that installs an overlay cell installs it
//! into the slot too — so the fast path, which never runs this probe, asserts
//! in debug builds that the probe would have found nothing.

use super::*;

impl Interpreter {
    /// The container the cell-adoption probe would copy into slot `idx`, if
    /// any: a `ContainerRef` or `Proxy` in this frame's own env overlay under
    /// the slot's symbol, while the slot holds neither.
    ///
    /// Overlay-only lookup (`overlay_get`/`overlay_get_sym`), NOT `get`/`get_sym`:
    /// this frame's own local slot must never adopt a same-named ANCESTOR call
    /// frame's container. `call_compiled_function_positional_light` (and the
    /// other scoped-env call paths) chain the callee's env as a *scoped child*
    /// of the live caller env for perf (no per-call flatten/clone); when a
    /// recursive call's own by-name env mirror is skipped for this param
    /// (`needs_env_sync` false — the common case for a plain scalar param only
    /// ever read via its slot), a plain `get`/`get_sym` here falls through the
    /// parent chain and can find the CALLER's own same-named variable instead —
    /// e.g. a recursive `sub rec($n) { my @v = ($n,); ... rec($n - 1) ... }`
    /// where the trailing-comma list literal boxes `$n`'s slot into a shared
    /// `ContainerRef` (so `@v`'s element aliases `$n`'s container) and mirrors
    /// it into env: the callee's fresh `$n = 0` binding got silently replaced
    /// by the caller's own boxed `$n` cell (still holding `1`), which never
    /// decremented — a Raku-level infinite recursion that overflowed the
    /// native Rust stack. `overlay_get`/`overlay_get_sym` read only this
    /// frame's own overlay (a plain function/method body runs under a single
    /// env tier — nested blocks do not push their own `scoped_child`), so an
    /// ancestor frame's container can never be picked up here.
    ///
    /// Type objects and complex values (packages, arrays, hashes, subs,
    /// instances, a lazy `Match`) are never replaced.
    // Cost: O(1) — one overlay hash probe.
    pub(super) fn local_cell_adoption_target(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> Option<Value> {
        // A slot frame has no overlay of its own: the one on top is its
        // caller's (ADR-18393 D1), whose same-named variable is not this slot's
        // -- the very confusion described above. No name lookup starts in a
        // slot frame, so there is nothing to adopt.
        if code.slot_frame_body {
            return None;
        }
        let slot = &self.locals[idx];
        if slot.is_container_ref()
            || slot.is_proxy_value()
            // A lazy Match counts as an Instance here — probed by tag so this
            // per-GetLocal check cannot materialize it.
            || slot.is_lazy_match_value()
            // Tag probes (ADR-22594): the same five views, no decode.
            || slot.is_package_value()
            || slot.is_array_view_value()
            || slot.is_hash_view_value()
            || slot.is_sub_value()
            || slot.is_instance_view_value()
        {
            return None;
        }
        // Probe via the pre-interned Symbol (this read runs on every slow
        // GetLocal — a by-name lookup would re-intern per read).
        let sym = match code.locals_sym.get(idx) {
            Some(sym) => *sym,
            None => Symbol::intern(code.locals.get(idx).map(|s| s.as_str()).unwrap_or("")),
        };
        let env_hit = self.env().overlay_get_sym(sym)?;
        if !(env_hit.is_container_ref() || env_hit.is_proxy_value()) {
            return None;
        }
        match env_hit.view() {
            ValueView::ContainerRef(arc) => Some(Value::container_ref(arc.clone())),
            ValueView::Proxy { .. } => Some(env_hit.clone()),
            _ => None,
        }
    }

    /// Restore the env/slot invariant for slot `idx` after a by-name write
    /// stored a plain value into it: if this frame's overlay still holds a
    /// container for the slot's symbol, the slot takes that container. This
    /// is the adoption the slow `GetLocal` chain used to perform on the next
    /// read, moved to the (rarer) write so the fast read never needs it.
    // Cost: O(1) — one overlay hash probe.
    pub(crate) fn adopt_overlay_container(&mut self, code: &CompiledCode, idx: usize) {
        if let Some(container) = self.local_cell_adoption_target(code, idx) {
            self.locals[idx] = container;
        }
    }

    /// Whether the name `source`, which `alias` is recorded as bound to, may
    /// denote another variable than the one whose container `alias` holds:
    /// `{ my $v = 5; $q := $v }; my $r := $q` beside an outer `$v`. The slot of
    /// a variable out of scope can still hold its container, so a name with
    /// several slots never vouches for one.
    // Cost: O(1) with a compiler slot, else O(l), l = the chunk's locals.
    pub(super) fn alias_outlives_its_source(
        &self,
        code: &CompiledCode,
        alias_slot: Option<u32>,
        alias: &str,
        source: &str,
    ) -> bool {
        let Some(slot) = bind_source_local_slot(code, alias_slot, alias) else {
            return false;
        };
        let held = &self.locals[slot];
        let slots = code.local_slots_of(Symbol::intern(source));
        held.is_container_ref()
            && match slots {
                [] => false,
                [only] => !self
                    .locals
                    .get(*only as usize)
                    .is_some_and(|v| v.same_binding(held)),
                _ => true,
            }
    }

    /// Whether `container`, found by the name of slot `idx`, is the container
    /// of another variable of that name in this chunk: another slot of the
    /// name holds it, and slot `idx` does not.
    // Cost: O(s), s = the chunk's slots of the name.
    pub(super) fn container_of_shadowed_slot(
        &self,
        code: &CompiledCode,
        idx: usize,
        container: &Value,
    ) -> bool {
        let Some(&sym) = code.locals_sym.get(idx) else {
            return false;
        };
        let slots = code.local_slots_of(sym);
        slots.len() > 1
            && slots.iter().any(|&other| {
                other as usize != idx
                    && self
                        .locals
                        .get(other as usize)
                        .is_some_and(|v| v.is_container_ref() && v.same_binding(container))
            })
            && !self
                .locals
                .get(idx)
                .is_some_and(|v| v.same_binding(container))
    }

    /// The container (a `ContainerRef` or `Proxy`) env holds under slot
    /// `idx`'s name that a store into the slot may treat as the slot's own
    /// variable. A local that something reads by name (`needs_env_sync`)
    /// mirrors itself into env, so the whole chain answers for it. A
    /// slot-only local has no env entry of its own: only this frame's
    /// overlay can hold its cell (one an `EVAL`'d closure boxed), and a hit
    /// further up the chain is an outer same-named variable --
    /// `sub a($n is copy) { $n = 7 }` under a captured `my $n` wrote that
    /// outer `$n`.
    // Cost: O(1) -- one overlay probe, or the env chain walk of `get_for`; on
    // a container also O(s), s = the chunk's slots of the name.
    pub(super) fn own_env_container_for_store(
        &self,
        code: &CompiledCode,
        idx: usize,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> Option<Value> {
        let hit = if code.needs_env_sync.get(idx).copied().unwrap_or(true) {
            self.env().get_for(name, name_sym)
        } else {
            match name_sym {
                Some(sym) => self.env().overlay_get_sym(sym),
                None => self.env().overlay_get(name),
            }
        }?;
        // Most hits are plain values: answer them from the tag (ADR-22594).
        if !(hit.is_container_ref() || hit.is_proxy_value()) {
            return None;
        }
        // The container of another variable of the name in this chunk (an
        // enclosing scope's, whose slot holds it) is not this one's.
        if self.container_of_shadowed_slot(code, idx, hit) {
            return None;
        }
        match hit.view() {
            ValueView::ContainerRef(arc) => Some(Value::container_ref(arc.clone())),
            ValueView::Proxy { .. } => Some(hit.clone()),
            _ => None,
        }
    }
}

/// The slot a `:=` source named `name` lives in. The compiler's own
/// resolution (`varref_slot`, `u32::MAX` meaning "not a local here") wins
/// whenever it names a slot called `name`: under shadow slots two slots
/// share a name, and the by-name fallback (the last such slot) can be a
/// sibling block's dead variable rather than the visible one, which left
/// the visible slot without the cell its env entry names.
// Cost: O(1) with a compiler slot, else O(l), l = the chunk's locals.
pub(super) fn bind_source_local_slot(
    code: &CompiledCode,
    compiled_slot: Option<u32>,
    name: &str,
) -> Option<usize> {
    compiled_slot
        .map(|s| s as usize)
        .filter(|&s| code.locals.get(s).is_some_and(|n| n == name))
        .or_else(|| {
            // A slot of a nested block that hides the variable of an enclosing
            // scope is not that variable.
            let nested = |slot: usize| code.hiding_block_slots.contains(&(slot as u32));
            (0..code.locals.len())
                .rev()
                .find(|&slot| code.locals[slot] == name && !nested(slot))
        })
}

/// Whether the bind source `name` is a private aggregate attribute
/// (`@!x` / `%!x`) this frame addresses through its attribute slot
/// (ADR-18356 D2). Such a source's container is `self`'s attribute, which
/// the source read has just refreshed into the slot: it is never found by
/// name in the env chain. A callee's env is a scoped child of its
/// caller's, so a by-name probe there answers the CALLER's binding of the
/// same spelling -- another invocant's attribute when the caller is a
/// method of the same class that bound it (`my @p := @!p` in both).
// Cost: O(l), l = the chunk's locals (the by-name slot fallback).
pub(super) fn bind_source_is_attr_slot(
    code: &CompiledCode,
    compiled_slot: Option<u32>,
    name: &str,
) -> bool {
    bind_source_local_slot(code, compiled_slot, name)
        .is_some_and(|idx| code.is_private_aggregate_attr_slot(idx))
}
