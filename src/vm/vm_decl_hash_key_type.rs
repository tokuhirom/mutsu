//! The key type an object-hash declaration (`my %h{Int}`) gives its hash.
//!
//! A key type has no name-keyed record (#21148, ADR-0097 slice 2): it is a
//! fact of the hash (`HashData::key_type`), so the declaration tags the hash
//! its slot holds before the declaration's own store reads it back.
use super::*;

impl Interpreter {
    /// Tag the hash an object-hash declaration (`my %h{Int}`) starts with by
    /// its key type. The key type has no name-keyed record (#21148): the
    /// declaration's own store (`SetLocalDecl`) and every later one read it
    /// off the hash the slot holds, so the slot must hold a tagged hash before
    /// that store runs, which also writes the env binding from it. A
    /// declaration with no slot tags its env binding instead.
    // Cost: O(n), n = entries of the hash the variable already holds (the
    // `.WHICH` re-key of `tag_container_metadata`); O(1) for a fresh one.
    pub(super) fn seed_decl_hash_key_type(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        name: &str,
        constraint: &str,
    ) {
        let parts = Interpreter::container_constraint_parts(name, constraint);
        if parts.key_type.is_none() {
            return;
        }
        let info = parts.into_owned();
        let slot = ip
            .checked_sub(1)
            .and_then(|previous| match code.ops.get(previous) {
                Some(OpCode::SetVarDynamic {
                    name_idx: preceding_name,
                    local_slot: Some(slot),
                    ..
                }) if *preceding_name == name_idx => Some(*slot as usize),
                _ => None,
            })
            .or_else(|| guarded_state_slot(code, ip))
            .or_else(|| self.find_local_slot(code, name))
            .filter(|&slot| slot < self.locals.len());
        // A slot that holds no hash yet starts a fresh one: an env lookup by
        // name would find a caller's or an outer scope's same-named hash. A
        // cell in the slot is written through only when it is the one a
        // hoisted sub seeded for this declaration (#9911); any other cell
        // belongs to another variable, and the slot leaves it. The
        // declaration's own store writes the env binding from the slot.
        let current = match slot {
            Some(slot) => {
                let held = self.locals[slot].clone();
                let own_cell = match held.view() {
                    ValueView::ContainerRef(cell) => self.lexicals.is_hoist_pending_cell(&cell),
                    _ => true,
                };
                Some(held)
                    .filter(|v| {
                        own_cell && matches!(v.deref_container().view(), ValueView::Hash(..))
                    })
                    .unwrap_or_else(|| Value::hash(crate::value::HashData::default()))
            }
            None => match self.env().get(name) {
                Some(v) if matches!(v.deref_container().view(), ValueView::Hash(..)) => v.clone(),
                _ => return,
            },
        };
        let tagged = match current.view() {
            ValueView::ContainerRef(cell) => {
                let inner = cell.load();
                let tagged = self.tag_container_metadata(inner, info);
                *cell.lock().unwrap_or_else(|e| e.into_inner()) = tagged;
                current.clone()
            }
            _ => self.tag_container_metadata(current, info),
        };
        match slot {
            Some(slot) => {
                // The store of an `our` declaration, whose slot only stands
                // for the package variable, asks the binding by name.
                if !code.declares_slot(slot) {
                    self.set_env_with_main_alias(name, tagged.clone());
                }
                self.locals[slot] = tagged;
            }
            None => self.set_env_with_main_alias(name, tagged),
        }
    }
}

/// The slot of the `state` variable whose type the op at `ip` declares, when
/// its guard follows: another variable of the name may have a slot of its own.
// Cost: O(1).
fn guarded_state_slot(code: &CompiledCode, ip: usize) -> Option<usize> {
    let Some(OpCode::StateVarInitGuard(_, init)) = code.ops.get(ip + 1) else {
        return None;
    };
    match code.ops.get(*init as usize) {
        Some(OpCode::StateVarInit(slot, _)) => Some(*slot as usize),
        _ => None,
    }
}
