//! A bare block's exit re-syncs `:=` alias targets with the frame's locals.
//!
//! A local with a sigilless alias (`my $a := $_`) that the block modified must
//! propagate its current value to the alias target in env, so the two stay in
//! sync. Only a local whose alias key is in some env can have one, and those
//! keys are the ones `alias_key_log` holds, so the exit visits their slots
//! instead of asking every local of the frame (#9170).

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

impl Interpreter {
    // Cost: O(min(a, A) + s * o), a = alias keys ever bound in the process, A =
    // alias keys this chunk's slots carry, s = slots carrying one of them, o =
    // the block's own slots;
    // O(1) for a program that never bound one.
    pub(super) fn sync_block_exit_alias_targets(
        &mut self,
        code: &CompiledCode,
        block_end: usize,
        owned_slots: &rustc_hash::FxHashSet<usize>,
    ) {
        if !crate::env::sigilless_meta_keys_possible() {
            return;
        }
        let mut slots: Vec<u32> = Vec::new();
        // Walk the shorter side. The process-wide log grows with every alias
        // any loaded code ever bound, so walking it alone made each block exit
        // of every chunk scale with the whole program (#9170); this chunk's
        // own alias keys are usually a handful. A key of the chunk that was
        // never an env key is skipped by the latch, and one it lets through
        // by a hash collision finds no env entry below and syncs nothing.
        let (chunk_keys, groups) = code.alias_slot_groups();
        if chunk_keys < crate::alias_key_log::len() {
            for (alias, group) in groups {
                if crate::symbol::maybe_env_key(alias) {
                    slots.extend_from_slice(group);
                }
            }
        } else {
            crate::alias_key_log::for_each(|alias| {
                debug_assert!(
                    crate::symbol::maybe_env_key(alias),
                    "a logged alias key has been an env key"
                );
                slots.extend_from_slice(code.alias_slots_of(alias));
            });
        }
        if slots.is_empty() {
            return;
        }
        // Slot order, as the per-local scan this replaces visited them: two
        // locals aliasing one target must write it in the same order.
        slots.sort_unstable();
        slots.dedup();
        for slot in slots {
            let idx = slot as usize;
            // A local declared after this block's end has not been declared yet
            // on this pass: its alias is left over from the previous iteration
            // of an enclosing loop, and writing its stale value back would undo
            // the target's new binding (`for @a -> $b { ENTER {...}; my $x :=
            // $b; ... }` re-read `$b` as its first value).
            if code.first_decl_ip(idx).is_some_and(|ip| ip >= block_end) {
                continue;
            }
            // Likewise a local of a `for` loop body that has finished by the
            // time this block exits: a later loop that binds a same-named
            // alias (`my $x := $b` again) must not have the dead one's stale
            // slot written over its target (#15459).
            if code.decl_scope_closed_at(idx, block_end) {
                continue;
            }
            // The variable of a block that ends here or has ended (its slot is
            // `Nil` then), or one that hides the alias of an enclosing scope,
            // is not the alias, though it is spelled alike
            // (`my $v := $x; { my $v = 2 }`).
            if owned_slots.contains(&idx)
                || self.locals[idx].is_nil()
                || code.hiding_block_slots.contains(&slot)
            {
                continue;
            }
            // The record is of the block's own variable of this name, which
            // the block bound: the enclosing one is bound elsewhere
            // (`my $x := $y; { my $x := $q }` gave `$q` the container of `$y`).
            if owned_slots
                .iter()
                .any(|&own| code.locals_sym.get(own) == code.locals_sym.get(idx))
            {
                continue;
            }
            // A `state` variable shares the container it is bound to with the
            // target, so a store through it needs no copy. Its slot can also
            // hold something else: what an earlier call left, before its
            // declaration runs, or what a block that has ended bound it to.
            if self.locals[idx].is_container_ref() && code.state_key_for_slot(idx).is_some() {
                continue;
            }
            let Some(alias_key) = code.alias_sym(idx) else {
                continue;
            };
            if let Some(ValueView::Str(target)) = self
                .env()
                .get_sym(alias_key)
                .cloned()
                .as_ref()
                .map(Value::view)
            {
                // The target's name can denote an enclosing variable by now
                // (`{ my $v = 5; $q := $v }` beside an outer `$v`).
                if self.alias_outlives_its_source(
                    code,
                    Some(slot),
                    &code.locals[idx],
                    target.as_str(),
                ) {
                    continue;
                }
                let local_val = self.locals[idx].clone();
                let differs = self
                    .env()
                    .get(target.as_str())
                    .is_some_and(|env_val| &local_val != env_val);
                if differs {
                    self.env_mut().insert(target.to_string(), local_val);
                }
            }
        }
    }
}
