//! Lazily-built indexes over a chunk's `ops` that used to be answered by a
//! linear scan of the whole chunk on every query (#9173):
//!
//! - the `Label` table: `goto LABEL` / a labelled-loop control exception looked
//!   its target up by scanning every op, and every `run_inner` / `run_reuse`
//!   entry re-validated label uniqueness by scanning every op again (the
//!   latter once per `map`/`grep` callback iteration);
//! - the `StateVarInit` positions: resetting / syncing the `state` locals of a
//!   range scanned the range once per state local, O(t * b);
//! - the declaration facts of every `BlockScope` / `BlockLocalScope` range
//!   ([`BlockRangeFacts`]): each entry scanned the block's ops for the slots it
//!   declares and the topic binders it holds, O(b) per execution (#9170).
//!
//! Both are pure functions of `ops` and the constant pool, so they are built
//! once per chunk, on first use. Each index records the `ops.len()` it was
//! built from; a chunk whose op vector changed length since (a runtime-patched
//! chunk) is answered by the old linear scan instead, so a stale index can
//! never be consulted.

use crate::opcode::{CompiledCode, OpCode};
use crate::symbol::Symbol;
use rustc_hash::FxHashMap;

fn label_name(code: &CompiledCode, idx: u32) -> &str {
    code.constants[idx as usize].as_str().unwrap_or("")
}

#[derive(Clone, Debug, Default)]
pub struct OpScanIndex {
    /// `ops.len()` when this index was built.
    ops_len: usize,
    /// Label name -> the ip just past its FIRST `Label` op (what the linear
    /// `find_map` scan returned).
    label_targets: FxHashMap<String, usize>,
    /// The first label name declared twice, if any (`X::Redeclaration`).
    duplicate_label: Option<String>,
    /// Parallel to `CompiledCode::state_locals`: the ips of every
    /// `StateVarInit` op whose `(slot, key)` matches that entry, ascending.
    state_init_ips: Vec<Box<[usize]>>,
    /// Every `(ip, index into state_locals)` pair of `state_init_ips`, ordered
    /// by ip, so the state locals initialised in a range are a binary search
    /// plus the matches rather than a walk over all of `state_locals`.
    state_inits_by_ip: Box<[(usize, u32)]>,
    /// The variables of `ENTER` and `NEXT` phasers' blocks, by their index into
    /// `state_locals`: almost always none.
    phaser_states: Box<[(u32, PhaserState)]>,
    /// `slot` -> the key of the FIRST `state_locals` entry for it, as
    /// `publish_state_local` looks it up on every write to a local.
    state_key_by_slot: FxHashMap<usize, Symbol>,
    /// The ip of each `BlockScope` / `BlockLocalScope` op -> the facts of the
    /// range it scopes.
    block_facts: FxHashMap<usize, BlockRangeFacts>,
    /// `slot` -> the ip of its FIRST declaring op (`SetLocalDecl`).
    first_decl_ip: FxHashMap<usize, usize>,
    /// The slots of the chunk's constants.
    constant_slots: rustc_hash::FxHashSet<usize>,
    /// Every `BlockOnceExpr` op as `(its ip, its slot)`, ascending.
    block_onces: Box<[(usize, u32)]>,
    /// Every `ForLoop`, `BlockLocalScope` and `TryCatch` op as `(its ip,
    /// body_end)`: the body is `ip + 1 .. body_end`, a scope of its own that
    /// ends with the op.
    scoped_bodies: Box<[(usize, usize)]>,
}

/// Where the body of `op` ends, for an op whose body is a scope of its own that
/// runs as part of the chunk and has no exit of `BlockScope`'s kind.
// Cost: O(1).
fn scoped_body_end(op: &OpCode) -> Option<usize> {
    match op {
        OpCode::ForLoop(spec) => Some(spec.body_end as usize),
        OpCode::BlockLocalScope { body_end, .. } | OpCode::TryCatch { body_end, .. } => {
            Some(*body_end as usize)
        }
        _ => None,
    }
}

/// What a scope's exit cleanup needs to know about the ops of the scoped range:
/// pure functions of those ops (and the constant pool), so computed once per
/// chunk rather than by a scan on every entry.
#[derive(Clone, Debug, Default)]
pub struct BlockRangeFacts {
    /// The slots the range's own declarations (`SetLocalDecl`, a block-scoped
    /// `DeclareOurScalar`) own.
    pub owned_slots: rustc_hash::FxHashSet<usize>,
    /// The slots of the variables the range declares by a bind (`my $x := …`),
    /// which has no `SetLocalDecl`.
    pub bound_slots: rustc_hash::FxHashSet<usize>,
    /// The slots of the range's `state` declarations (`StateVarInit`).
    pub state_slots: rustc_hash::FxHashSet<usize>,
    /// Whether the range binds a topic of its own: an opcode that can leave
    /// `$_` pointing at something the block chose, or a `$_ := ...` rebinding
    /// (`MarkRebindContext`). A plain `$_ = ...` assignment is not one, and
    /// neither is a `for` or a `given` in the range: it gives the topic back
    /// when it ends, so what its body does to its own topic says nothing about
    /// the block's.
    pub binds_own_topic: bool,
    /// Whether the range registers a declaration (`RegisterDecl`: a `sub`,
    /// `proto`, class, role or token). A branch scope that does must take the
    /// routine registry back on exit, or the branch's `sub` outlives it.
    pub declares_routines: bool,
    /// The variables the range declares, each with whether a declaration of it
    /// may mark it readonly (`my $x := 3`).
    pub declared_names: Vec<(Symbol, bool)>,
}

/// The slots of the constants that `ops` declare: the store by name
/// (`SetGlobalRaw`) follows the read of the slot.
// Cost: O(p), p = ops.
fn constant_slots_in(ops: &[OpCode]) -> rustc_hash::FxHashSet<usize> {
    let constant = |pair: &[OpCode]| match pair {
        [
            OpCode::GetLocal(slot),
            OpCode::SetGlobalRaw { constant: true, .. },
        ] => Some(*slot as usize),
        _ => None,
    };
    ops.windows(2).filter_map(constant).collect()
}

impl BlockRangeFacts {
    // Cost: O(d), d = names noted so far.
    fn note_declared(&mut self, name: Symbol, marks: bool) {
        match self.declared_names.iter_mut().find(|(n, _)| *n == name) {
            Some((_, marked)) => *marked |= marks,
            None => self.declared_names.push((name, marks)),
        }
    }

    // Cost: O(b), b = ops in `[start, end)`.
    pub fn scan(code: &CompiledCode, start: usize, end: usize) -> Self {
        let ops = &code.ops[start..end.min(code.ops.len()).max(start)];
        let mut facts = Self::default();
        // Where the innermost construct with a topic of its own ends.
        let mut own_topic_until = 0;
        for (ip, op) in (start..).zip(ops) {
            match op {
                OpCode::SetVarDynamic {
                    name_idx,
                    bind_declaration,
                    local_slot,
                    ..
                } => {
                    facts.note_declared(code.const_sym(*name_idx), *bind_declaration);
                    if let (true, Some(slot)) = (*bind_declaration, local_slot) {
                        facts.bound_slots.insert(*slot as usize);
                    }
                }
                OpCode::MarkVarReadonly(name_idx, ..) => {
                    facts.note_declared(code.const_sym(*name_idx), true);
                }
                OpCode::SetLocalDecl { slot, .. } | OpCode::DeclareOurScalar { slot, .. } => {
                    facts.owned_slots.insert(*slot as usize);
                }
                OpCode::StateVarInit(slot, _) => {
                    facts.state_slots.insert(*slot as usize);
                }
                OpCode::SetTopic
                | OpCode::SaveTopic
                | OpCode::RestoreTopic
                | OpCode::EnterPointyTopic
                | OpCode::ExitPointyTopic
                | OpCode::MarkRebindContext { topic: true } => {
                    facts.binds_own_topic |= ip >= own_topic_until;
                }
                OpCode::ForLoop(spec) => {
                    own_topic_until = own_topic_until.max(spec.body_end as usize);
                }
                OpCode::Given { body_end, .. } | OpCode::DoGivenExpr { body_end, .. } => {
                    own_topic_until = own_topic_until.max(*body_end as usize);
                }
                OpCode::RegisterDecl(_) => facts.declares_routines = true,
                _ => {}
            }
        }
        facts
    }
}

/// The phaser whose block a `state` variable belongs to, for the two whose
/// block is not cloned each time it runs.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PhaserState {
    /// Nothing starts it afresh.
    Enter,
    /// Each run of the loop starts it afresh.
    Next,
}

impl PhaserState {
    /// The phaser that `key` names (`compile_session::phaser_state_key`).
    // Cost: O(n), n = length of the key.
    fn of_key(key: Symbol) -> Option<Self> {
        let (_, site) = key.as_str().rsplit_once('@')?;
        match site.split('/').nth(1)? {
            "enter" => Some(Self::Enter),
            "next" => Some(Self::Next),
            _ => None,
        }
    }
}

impl OpScanIndex {
    fn build(code: &CompiledCode) -> Self {
        let mut label_targets: FxHashMap<String, usize> = FxHashMap::default();
        let mut duplicate_label = None;
        let mut state_slots: FxHashMap<(usize, Symbol), usize> = FxHashMap::default();
        for (i, (slot, key)) in code.state_locals.iter().enumerate() {
            state_slots.entry((*slot, *key)).or_insert(i);
        }
        let mut state_init_ips: Vec<Vec<usize>> = vec![Vec::new(); code.state_locals.len()];
        let mut block_facts: FxHashMap<usize, BlockRangeFacts> = FxHashMap::default();
        let mut first_decl_ip: FxHashMap<usize, usize> = FxHashMap::default();
        let mut scoped_bodies: Vec<(usize, usize)> = Vec::new();
        let mut block_onces: Vec<(usize, u32)> = Vec::new();
        for (ip, op) in code.ops.iter().enumerate() {
            if let Some(body_end) = scoped_body_end(op) {
                scoped_bodies.push((ip, body_end));
            }
            match op {
                OpCode::BlockOnceExpr { slot, .. } => block_onces.push((ip, *slot)),
                OpCode::SetLocalDecl { slot, .. } => {
                    first_decl_ip.entry(*slot as usize).or_insert(ip);
                }
                // A `my $x := ...` declaration has no `SetLocalDecl`: the bind
                // stores through `SetLocal`, after this marker.
                OpCode::SetVarDynamic {
                    local_slot: Some(slot),
                    bind_declaration: true,
                    ..
                } => {
                    first_decl_ip.entry(*slot as usize).or_insert(ip);
                }
                OpCode::BlockScope { end, .. } => {
                    block_facts.insert(ip, BlockRangeFacts::scan(code, ip + 1, *end as usize));
                }
                OpCode::BlockLocalScope { body_end, .. } => {
                    block_facts.insert(ip, BlockRangeFacts::scan(code, ip + 1, *body_end as usize));
                }
                OpCode::Label(name_idx) => {
                    let name = label_name(code, *name_idx);
                    if label_targets.contains_key(name) {
                        if duplicate_label.is_none() {
                            duplicate_label = Some(name.to_string());
                        }
                    } else {
                        label_targets.insert(name.to_string(), ip + 1);
                    }
                }
                OpCode::StateVarInit(s, k) if !state_slots.is_empty() => {
                    if let Some(&i) = state_slots.get(&(*s as usize, *k)) {
                        state_init_ips[i].push(ip);
                    }
                }
                _ => {}
            }
        }
        // Several `state_locals` entries may share one `(slot, key)`; each must
        // see the same init ips, as the per-entry scan did.
        for (i, (slot, key)) in code.state_locals.iter().enumerate() {
            let first = state_slots[&(*slot, *key)];
            if first != i {
                state_init_ips[i] = state_init_ips[first].clone();
            }
        }
        let mut state_inits_by_ip: Vec<(usize, u32)> = state_init_ips
            .iter()
            .enumerate()
            .flat_map(|(i, ips)| ips.iter().map(move |&ip| (ip, i as u32)))
            .collect();
        state_inits_by_ip.sort_unstable();
        let mut state_key_by_slot: FxHashMap<usize, Symbol> = FxHashMap::default();
        for (slot, key) in &code.state_locals {
            state_key_by_slot.entry(*slot).or_insert(*key);
        }
        Self {
            ops_len: code.ops.len(),
            label_targets,
            duplicate_label,
            state_key_by_slot,
            state_inits_by_ip: state_inits_by_ip.into_boxed_slice(),
            phaser_states: (0u32..)
                .zip(&code.state_locals)
                .filter_map(|(i, (_, key))| Some((i, PhaserState::of_key(*key)?)))
                .collect(),
            block_onces: block_onces.into_boxed_slice(),
            state_init_ips: state_init_ips
                .into_iter()
                .map(Vec::into_boxed_slice)
                .collect(),
            block_facts,
            first_decl_ip,
            constant_slots: constant_slots_in(&code.ops),
            scoped_bodies: scoped_bodies.into_boxed_slice(),
        }
    }
}

impl CompiledCode {
    /// The chunk's op-scan index, or `None` when `ops` changed length since it
    /// was built (the caller then falls back to a linear scan).
    fn op_scan_index(&self) -> Option<&OpScanIndex> {
        let idx = self.op_scan_index.get_or_init(|| OpScanIndex::build(self));
        (idx.ops_len == self.ops.len()).then_some(idx)
    }

    /// The ip just past the first `Label` op named `label`.
    // Cost: O(1) amortized (one O(p) index build per chunk, p = ops).
    pub fn label_target(&self, label: &str) -> Option<usize> {
        match self.op_scan_index() {
            Some(idx) => idx.label_targets.get(label).copied(),
            None => self.ops.iter().enumerate().find_map(|(i, op)| match op {
                OpCode::Label(name_idx) if label_name(self, *name_idx) == label => Some(i + 1),
                _ => None,
            }),
        }
    }

    /// The first label declared twice in this chunk, if any.
    // Cost: O(1) amortized (one O(p) index build per chunk, p = ops).
    pub fn duplicate_label(&self) -> Option<String> {
        match self.op_scan_index() {
            Some(idx) => idx.duplicate_label.clone(),
            None => OpScanIndex::build(self).duplicate_label,
        }
    }

    /// The ip of the first declaring op (`SetLocalDecl`, or the `SetVarDynamic`
    /// of a `my $x := ...` bind) of `slot`, if the chunk declares it.
    // Cost: O(1) amortized (one O(p) index build per chunk); a stale index
    // scans the ops, O(p).
    pub fn first_decl_ip(&self, slot: usize) -> Option<usize> {
        match self.op_scan_index() {
            Some(idx) => idx.first_decl_ip.get(&slot).copied(),
            None => self.ops.iter().position(|op| match op {
                OpCode::SetLocalDecl { slot: s, .. } => *s as usize == slot,
                OpCode::SetVarDynamic {
                    local_slot: Some(s),
                    bind_declaration: true,
                    ..
                } => *s as usize == slot,
                _ => false,
            }),
        }
    }

    /// Whether `slot` is the slot of a constant that the chunk declares.
    // Cost: O(1) amortized (one O(p) index build per chunk); a stale index
    // scans the ops, O(p).
    pub fn is_constant_slot(&self, slot: usize) -> bool {
        match self.op_scan_index() {
            Some(idx) => idx.constant_slots.contains(&slot),
            None => constant_slots_in(&self.ops).contains(&slot),
        }
    }

    /// Whether `slot`'s declaration sits in the body of a `for` loop, an `if`,
    /// a `once` or a `try` that is over by the time execution reaches `at`, the
    /// end of a block: a slot of a finished body is out of scope, whatever
    /// same-named alias is bound in the env now.
    // Cost: O(l), l = such bodies of the chunk (an O(p) scan of the ops
    // for a stale index).
    pub fn decl_scope_closed_at(&self, slot: usize, at: usize) -> bool {
        let Some(decl) = self.first_decl_ip(slot) else {
            return false;
        };
        let closed = |op_ip: usize, body_end: usize| {
            op_ip < decl && decl < body_end && !(op_ip < at && at <= body_end)
        };
        match self.op_scan_index() {
            Some(idx) => idx
                .scoped_bodies
                .iter()
                .any(|&(op_ip, body_end)| closed(op_ip, body_end)),
            None => {
                self.ops.iter().enumerate().any(|(ip, op)| {
                    scoped_body_end(op).is_some_and(|body_end| closed(ip, body_end))
                })
            }
        }
    }

    /// The declaration facts of the range scoped by the `BlockScope` /
    /// `BlockLocalScope` op at `op_ip`, which covers `[op_ip + 1, end)`.
    // Cost: O(1) amortized (built with the chunk's index, O(sum of the scoped
    // ranges) once); a stale index rescans the range, O(b).
    pub fn block_range_facts(
        &self,
        op_ip: usize,
        end: usize,
    ) -> std::borrow::Cow<'_, BlockRangeFacts> {
        match self
            .op_scan_index()
            .and_then(|idx| idx.block_facts.get(&op_ip))
        {
            Some(facts) => std::borrow::Cow::Borrowed(facts),
            None => std::borrow::Cow::Owned(BlockRangeFacts::scan(self, op_ip + 1, end)),
        }
    }

    /// The slot of the enclosing variable that the declaration in `slot`
    /// shadows, when that variable has a slot of this chunk too.
    // Cost: O(log s), s = shadowing declarations of the chunk.
    pub fn shadowed_slot(&self, slot: u32) -> Option<u32> {
        self.shadowed_slots
            .binary_search_by_key(&slot, |&(declared, _)| declared)
            .ok()
            .map(|at| self.shadowed_slots[at].1)
    }

    /// The key of the first `state_locals` entry for `slot`: what a write to a
    /// local publishes under (`publish_state_local`). A hash probe instead of
    /// a walk over every state local of the chunk on every local write (#11347).
    /// A chunk with only a few state locals (the common case) walks them:
    /// a handful of compares costs less than the index's validity check and
    /// hash (#7573).
    // Cost: O(1) amortized (one O(p) index build per chunk); a stale index
    // walks `state_locals`, O(t); at most `FEW_STATE_LOCALS` compares below it.
    pub fn state_key_for_slot(&self, slot: usize) -> Option<Symbol> {
        const FEW_STATE_LOCALS: usize = 8;
        if self.state_locals.len() <= FEW_STATE_LOCALS {
            return self
                .state_locals
                .iter()
                .find(|(s, _)| *s == slot)
                .map(|(_, k)| *k);
        }
        match self.op_scan_index() {
            Some(idx) => idx.state_key_by_slot.get(&slot).copied(),
            None => self
                .state_locals
                .iter()
                .find(|(s, _)| *s == slot)
                .map(|(_, k)| *k),
        }
    }

    /// Call `f` once with the index into `state_locals` of every entry that has
    /// a `StateVarInit` op in `[start, end)`, in ascending order of the first
    /// such op. What a loop's per-iteration state sync and its entry reset
    /// need, without a test per state local of the whole chunk (#11347).
    // Cost: O(log p + m), p = StateVarInit ops of the chunk, m = those in the
    // range (O(m^2) only to drop an entry initialised twice in the range).
    pub fn for_each_state_local_in_range(
        &self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize),
    ) {
        let Some(idx) = self.op_scan_index() else {
            for i in 0..self.state_locals.len() {
                if self.state_local_init_in_range(i, start, end) {
                    f(i);
                }
            }
            return;
        };
        let pairs = &idx.state_inits_by_ip;
        let lo = pairs.partition_point(|&(ip, _)| ip < start);
        let hi = lo + pairs[lo..].partition_point(|&(ip, _)| ip < end);
        for p in lo..hi {
            let i = pairs[p].1;
            if pairs[lo..p].iter().all(|&(_, earlier)| earlier != i) {
                f(i as usize);
            }
        }
    }

    /// Whether the `i`-th `state_locals` entry is a variable of an `ENTER` or
    /// a `NEXT` phaser's block, and which. Such a variable outlives the scope
    /// its slot belongs to: what the slot holds after that is not its value.
    // Cost: O(s), s = such variables of the chunk, almost always none; O(n), n =
    // length of the key, with a stale index.
    pub fn phaser_state(&self, i: usize) -> Option<PhaserState> {
        match self.op_scan_index() {
            Some(idx) => idx
                .phaser_states
                .iter()
                .find(|(at, _)| *at as usize == i)
                .map(|(_, kind)| *kind),
            None => PhaserState::of_key(self.state_locals[i].1),
        }
    }

    /// Whether `key` names a `state` variable of an `ENTER` phaser's block,
    /// which all clones of the code share.
    // Cost: O(s), s = the phaser variables of the chunk, almost always none;
    // O(n), n = length of the key, with a stale index.
    pub fn is_enter_state(&self, key: Symbol) -> bool {
        match self.op_scan_index() {
            Some(idx) => idx.phaser_states.iter().any(|(at, kind)| {
                *kind == PhaserState::Enter && self.state_locals[*at as usize].1 == key
            }),
            None => PhaserState::of_key(key) == Some(PhaserState::Enter),
        }
    }

    /// The `state` variables a frame loads into its slots on entry and stores on
    /// exit: all but those of [`Self::phaser_state`], which live in the store.
    // Cost: O(t * s), t = state locals, s = those of phasers, almost always none.
    pub fn frame_state_locals(&self) -> impl Iterator<Item = &(usize, Symbol)> {
        self.state_locals
            .iter()
            .enumerate()
            .filter(|(i, _)| self.phaser_state(*i).is_none())
            .map(|(_, entry)| entry)
    }

    /// The slots of the `once` sites (`BlockOnceExpr`) in `[start, end)`.
    // Cost: O(log s + m), s = such sites of the chunk, m = those in the range;
    // O(1) in a chunk without a `once`.
    pub fn for_each_block_once_in_range(&self, start: usize, end: usize, mut f: impl FnMut(u32)) {
        if !self.has_once {
            return;
        }
        if let Some(idx) = self.op_scan_index() {
            let sites = &idx.block_onces;
            let lo = sites.partition_point(|&(ip, _)| ip < start);
            sites[lo..]
                .iter()
                .take_while(|&&(ip, _)| ip < end)
                .for_each(|&(_, slot)| f(slot));
            return;
        }
        for op in &self.ops[start.min(self.ops.len())..end.min(self.ops.len())] {
            if let OpCode::BlockOnceExpr { slot, .. } = op {
                f(*slot);
            }
        }
    }

    /// Whether entering a block of this chunk may have a `state` variable or a
    /// `once` to start afresh.
    // Cost: O(1).
    #[inline]
    pub fn has_block_state(&self) -> bool {
        !self.state_locals.is_empty() || self.has_once
    }

    /// Whether the `i`-th `state_locals` entry has a `StateVarInit` op in
    /// `[start, end)`.
    // Cost: O(log k), k = init ops of that state local (almost always 1).
    pub fn state_local_init_in_range(&self, i: usize, start: usize, end: usize) -> bool {
        if let Some(idx) = self.op_scan_index()
            && let Some(ips) = idx.state_init_ips.get(i)
        {
            let first_at_or_after = ips.partition_point(|&ip| ip < start);
            return ips.get(first_at_or_after).is_some_and(|&ip| ip < end);
        }
        let Some(&(slot, key)) = self.state_locals.get(i) else {
            return false;
        };
        self.ops[start..end].iter().any(|op| {
            matches!(op, OpCode::StateVarInit(s, k)
                if *s as usize == slot && *k == key)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::Value;

    fn label(code: &mut CompiledCode, name: &str) {
        let idx = code.constants.len() as u32;
        code.constants.push(Value::str(name.to_string()));
        code.ops.push(OpCode::Label(idx));
    }

    #[test]
    fn label_targets_and_duplicates() {
        let mut code = CompiledCode::new();
        code.ops.push(OpCode::Pop);
        label(&mut code, "A");
        label(&mut code, "B");
        label(&mut code, "A");
        assert_eq!(code.label_target("A"), Some(2));
        assert_eq!(code.label_target("B"), Some(3));
        assert_eq!(code.label_target("C"), None);
        assert_eq!(code.duplicate_label().as_deref(), Some("A"));
    }

    #[test]
    fn state_init_ranges() {
        let mut code = CompiledCode::new();
        let k = crate::sym!("$x@1");
        code.state_locals.push((0, k));
        code.ops.push(OpCode::Pop);
        code.ops.push(OpCode::StateVarInit(0, k));
        code.ops.push(OpCode::Pop);
        assert!(code.state_local_init_in_range(0, 0, 3));
        assert!(code.state_local_init_in_range(0, 1, 2));
        assert!(!code.state_local_init_in_range(0, 2, 3));
        assert!(!code.state_local_init_in_range(0, 0, 1));
    }

    #[test]
    fn state_locals_in_range_are_listed_once_in_order() {
        let mut code = CompiledCode::new();
        let (a, b, c) = (
            crate::sym!("$a@1"),
            crate::sym!("$b@1"),
            crate::sym!("$c@1"),
        );
        code.state_locals.push((0, a));
        code.state_locals.push((1, b));
        code.state_locals.push((2, c));
        code.ops.push(OpCode::StateVarInit(0, a)); // 0
        code.ops.push(OpCode::Pop); // 1
        code.ops.push(OpCode::StateVarInit(1, b)); // 2
        code.ops.push(OpCode::StateVarInit(2, c)); // 3
        code.ops.push(OpCode::StateVarInit(1, b)); // 4: initialised twice
        let in_range = |start, end| {
            let mut seen = Vec::new();
            code.for_each_state_local_in_range(start, end, |i| seen.push(i));
            seen
        };
        assert_eq!(in_range(0, 5), vec![0, 1, 2]);
        assert_eq!(in_range(2, 5), vec![1, 2]);
        assert_eq!(in_range(1, 2), Vec::<usize>::new());
        assert_eq!(in_range(4, 5), vec![1]);
    }

    #[test]
    fn block_range_facts_are_indexed() {
        let mut code = CompiledCode::new();
        code.ops.push(OpCode::BlockLocalScope {
            body_end: 3,
            succeed_boundary: false,
        });
        code.ops.push(OpCode::StateVarInit(4, crate::sym!("$n@1")));
        code.ops.push(OpCode::SetTopic);
        code.ops.push(OpCode::Pop);
        let facts = code.block_range_facts(0, 3);
        assert!(facts.state_slots.contains(&4));
        assert!(facts.owned_slots.is_empty());
        assert!(facts.binds_own_topic);
        assert!(matches!(facts, std::borrow::Cow::Borrowed(_)));
        // An ip that holds no scope op is answered by a scan of the range.
        let scanned = code.block_range_facts(2, 4);
        assert!(!scanned.binds_own_topic);
        assert!(matches!(scanned, std::borrow::Cow::Owned(_)));
    }

    #[test]
    fn stale_index_falls_back_to_scan() {
        let mut code = CompiledCode::new();
        label(&mut code, "A");
        assert_eq!(code.label_target("B"), None);
        label(&mut code, "B");
        assert_eq!(code.label_target("B"), Some(2));
    }
}
