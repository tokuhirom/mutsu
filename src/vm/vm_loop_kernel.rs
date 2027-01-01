//! Loop kernels: the entry point the loop drivers call (ADR-19288 D5).
//!
//! At an iteration boundary of a counted `for` over an int `Range` or of a
//! `while`, the driver asks `Interpreter::try_loop_kernel` to run the rest of
//! the loop natively. The kernel reads every slot the loop carries (each must
//! hold a plain `Int` or `Num`), runs whole iterations over machine words, and
//! writes the slots back through the ordinary store. If an iteration cannot
//! finish natively, the slots are written back as they were when that
//! iteration began and the driver continues generically from it, so nothing is
//! resumed mid-iteration and the rerun sees exactly the state the kernel saw.

use super::vm_loop_kernel_compile::{LOOP_POLL_EVERY, LoopCtx};
use super::vm_loop_kernel_types::{LoopShape, NumMethod, carried_slots, num_method_call};
use super::vm_loop_kernel_typing::type_region;
use super::*;
use crate::opcode::kernel_slot::{LoopKernelInfo, LoopSite, SlotKind};

/// Loop entries before a site that is not already known hot is compiled.
const LOOP_ENTRY_THRESHOLD: u32 = 16;

/// The iterations after which a running loop is hot.
// Cost: O(1).
#[cfg(feature = "jit")]
pub(super) fn hot_iterations() -> u32 {
    if crate::opcode::spec_profile::eager() {
        1
    } else {
        256
    }
}

/// The most slots a loop kernel carries in and out.
const MAX_CARRIED: usize = 24;

/// The most declarations a loop kernel's body makes.
const MAX_DECLS: usize = 24;

/// The most lanes of scalar-replaced objects a loop kernel's body
/// declares, written back at exit after the declarations.
const MAX_VIRT_LANES: usize = 16;

/// Where the deferred attribute writes' words start in the kernel's buffer
/// (ADR-9291 §A1.3), after every other word.
pub(super) const DEFER_BASE: usize = 2 + 2 * MAX_CARRIED + 2 * MAX_DECLS + MAX_VIRT_LANES;

/// The most arrays a loop kernel's body subscripts.
const MAX_ELEMS: usize = super::vm_kernel_elem::ELEM_VIEWS;

/// The counter range of a `for` kernel: the first counter value, the end and
/// its inclusivity, and for a list loop the items the counter indexes.
#[derive(Clone, Copy, Default)]
pub(super) struct KernelRange<'a> {
    pub(super) start: i64,
    pub(super) end: i64,
    pub(super) inclusive: bool,
    pub(super) list: Option<&'a [i64]>,
    pub(super) items: Option<&'a [Value]>,
}

/// What a loop kernel did.
pub(super) enum LoopOutcome {
    /// Nothing ran; the driver continues as if it had not asked.
    Declined,
    /// The loop finished: no iterations are left. For a `for`, the counter at
    /// the end: past the last iteration, or still on the one that ran `last`.
    Done(i64),
    /// The kernel stopped at the start of an iteration it could not finish:
    /// the driver reruns that iteration generically. For a `for`, the
    /// counter value of that iteration; then how many more iterations run
    /// generically before the loop goes back into its kernel.
    Bailed(i64, u32),
}

static LOOP_KERNEL_COMPILES: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
static LOOP_KERNEL_ENTRIES: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
static LOOP_KERNEL_BAILS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// The `MUTSU_VM_STATS` line for loop kernels.
pub(crate) fn stats_line() -> String {
    use std::sync::atomic::Ordering::Relaxed;
    format!(
        "[mutsu vm-stats] loop-kernel: compiles={} entries={} bails={}",
        LOOP_KERNEL_COMPILES.load(Relaxed),
        LOOP_KERNEL_ENTRIES.load(Relaxed),
        LOOP_KERNEL_BAILS.load(Relaxed)
    )
}

/// Iterations a kernel must complete between two bails for the loop to go
/// straight back into it (ADR-18034 D5).
const GOOD_RUN: u64 = 16;
/// The longest wait after a bail, in iterations.
const MAX_WAIT: u32 = 4096;

/// Entries in a row without a kernel after which a loop is taken for none.
const SETTLED_DECLINES: u32 = 32;

/// Whether this start of a loop that is no kernel asks again all the same: one
/// in 61 of this thread's, a prime so that every loop of a nest gets its turn.
// Cost: O(1).
fn asks_again() -> bool {
    thread_local! {
        static STARTS: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
    }
    STARTS.with(|starts| {
        let n = (starts.get() + 1) % 61;
        starts.set(n);
        n == 0
    })
}

/// Record a run of the kernel of the loop at `ip`: `iterations` completed, and
/// whether it bailed. The count and the wait belong to the site, not to one run
/// of the loop: a loop of one to three iterations that starts again and again
/// would otherwise forget them, and bail at every start.
// Cost: O(s), s = loop sites of the code; one lock.
fn note_run(code: &CompiledCode, ip: usize, iterations: u64, bailed: bool) {
    let Ok(mut sites) = code.jit.loop_kernels.sites.lock() else {
        return;
    };
    let Some(site) = sites.iter_mut().find(|s| s.ip == ip as u32) else {
        return;
    };
    site.good = site.good.saturating_add(iterations);
    if bailed {
        site.wait = if site.good >= GOOD_RUN {
            0
        } else {
            (site.wait * 2).clamp(GOOD_RUN as u32, MAX_WAIT)
        };
        site.good = 0;
        site.skip = site.wait;
    }
}

/// How many iterations the loop at `ip`, which just bailed, runs generically
/// after the bailed one before it goes back into its kernel.
// Cost: as `note_run`.
fn loop_wait(code: &CompiledCode, ip: usize) -> u32 {
    let sites = code.jit.loop_kernels.sites.lock();
    sites
        .ok()
        .and_then(|sites| sites.iter().find(|s| s.ip == ip as u32).map(|s| s.wait))
        .unwrap_or(MAX_WAIT)
}

/// Make the kernel of the loop at `ip` bail instead of making the call at
/// `call_ip` (ADR-18034 D4). `false` when no jump goes around the call.
// Cost: O(n * b), n = ops in the region, b = its bail points.
fn bar_call(code: &CompiledCode, ip: usize, shape: &LoopShape, call_ip: u32) -> bool {
    let around = carried_slots(code, shape).is_some_and(|(_, bails)| {
        super::vm_loop_kernel_branch::branch_of(code, shape, &bails, call_ip as usize).is_some()
    });
    let Ok(mut sites) = code.jit.loop_kernels.sites.lock() else {
        return false;
    };
    let site = sites.iter_mut().find(|s| s.ip == ip as u32);
    match site {
        Some(site) if around && !site.barred.contains(&call_ip) => {
            site.barred.push(call_ip);
            site.variants.clear();
            true
        }
        _ => false,
    }
}

impl Interpreter {
    /// Run the rest of the loop at `ip` (`shape`) natively; for a `for`,
    /// `range` is the counter value to start at, the end and its inclusivity
    /// (and a list loop's items).
    /// `hot` says the driver already knows the loop is long, `fresh` that this
    /// is the start of the loop.
    // Cost: O(c) entry and exit work plus the native run, c = carried slots;
    // O(n) once per site, n = ops in the region.
    pub(super) fn try_loop_kernel(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        shape: LoopShape,
        range: Option<KernelRange<'_>>,
        (hot, fresh): (bool, bool),
        compiled_fns: &CompiledFns,
    ) -> Result<LoopOutcome, RuntimeError> {
        if !super::vm_kernel::kernels_enabled()
            || super::vm_jit::user_infix_declared()
            // `state` variables are synced per iteration by the drivers.
            || !code.state_locals.is_empty()
            // The program is exiting, which the drivers unwind.
            || self.control.is_halted()
            // `@a.push($v)` in the body would skip the wrapper.
            || self.types.has_any_wrap_chains()
                && self.types.registry().method_sym_ever_wrapped(crate::sym!("push"))
        {
            return Ok(LoopOutcome::Declined);
        }
        if fresh && code.jit.loop_kernels.is_settled(ip as u32) && !asks_again() {
            return Ok(LoopOutcome::Declined);
        }
        // The site: its carried slots, decided once.
        let (carried_slots_list, elems, obj_sites, str_appended, str_assigned, val_slots) = {
            let Ok(mut sites) = code.jit.loop_kernels.sites.lock() else {
                return Ok(LoopOutcome::Declined);
            };
            let k = match sites.iter().position(|s| s.ip == ip as u32) {
                Some(k) => k,
                None => {
                    let region = carried_slots(code, &shape)
                        .map(|r| r.0)
                        .filter(|(c, e, ..)| c.len() <= MAX_CARRIED && e.len() <= MAX_ELEMS);
                    let (carried, elems, obj_sites, vals) = match region {
                        Some((c, e, o, v, _)) => (Some(c.into()), e.into(), o.into(), v.into()),
                        None => (
                            None,
                            Vec::new().into(),
                            Vec::new().into(),
                            Vec::new().into(),
                        ),
                    };
                    let (appended, assigned) = super::vm_loop_kernel_strv::str_roles(code, &shape);
                    sites.push(LoopSite {
                        ip: ip as u32,
                        entries: 0,
                        good: 0,
                        declined: 0,
                        wait: 0,
                        skip: 0,
                        barred: Vec::new(),
                        carried,
                        elems,
                        obj_sites,
                        str_appended: appended.into(),
                        str_assigned: assigned.into(),
                        val_slots: vals,
                        names: crate::local_read_names::NameMask::of(
                            code.locals
                                .iter()
                                .map(|name| name.as_str())
                                .chain(code.upvalue_syms.iter().map(|name| name.as_str())),
                        ),
                        variants: Vec::new(),
                    });
                    // Another loop may have settled the bit the two share.
                    let never = sites.last().is_some_and(|site| site.carried.is_none());
                    code.jit.loop_kernels.settle(&sites, ip as u32, never);
                    sites.len() - 1
                }
            };
            let site = &mut sites[k];
            // A variable of this code whose value may live outside its slot.
            if site.names.any_possible() {
                return Ok(LoopOutcome::Declined);
            }
            let Some(carried) = site.carried.clone() else {
                return Ok(LoopOutcome::Declined);
            };
            site.entries = site.entries.saturating_add(1);
            if fresh && site.skip > 0 {
                site.skip -= 1;
                return Ok(LoopOutcome::Declined);
            }
            if !hot
                && site.entries < LOOP_ENTRY_THRESHOLD
                && site.variants.is_empty()
                && !crate::opcode::spec_profile::eager()
            {
                return Ok(LoopOutcome::Declined);
            }
            (
                carried,
                site.elems.clone(),
                site.obj_sites.clone(),
                site.str_appended.clone(),
                site.str_assigned.clone(),
                site.val_slots.clone(),
            )
        };
        // An `nqp::create` value-slot store needs its class to make a plain
        // instance now (ADR-9291 D10).
        if !val_slots.is_empty() && !self.val_creates_ok(code, &shape.segments()) {
            return Ok(LoopOutcome::Declined);
        }
        // The carried slots' current values, each a plain Int or Num. Fixed
        // arrays: a kernel entry allocates nothing.
        let n = carried_slots_list.len();
        let mut carried = [(0u32, SlotKind::Int); MAX_CARRIED];
        // A `Rat` takes two words (numerator, denominator; ADR-22521 D1).
        let mut words = [(0u64, 0u64); MAX_CARRIED];
        // The `Str` value slots' lanes (ADR-22513), moved into the run's
        // context below.
        let mut strv = super::vm_kernel_strv::StrLanes::EMPTY;
        for (i, &slot) in carried_slots_list.iter().enumerate() {
            self.exec_get_local_op(code, slot)?;
            let Some(v) = self.stack.pop() else {
                return Ok(LoopOutcome::Declined);
            };
            // A value slot (ADR-9291 D9): its lane takes whatever it holds.
            if val_slots.contains(&slot) && self.val_slot_ok(code, slot, &v) {
                if strv.push_slot(v.clone()).is_none() {
                    return Ok(LoopOutcome::Declined);
                }
                (carried[i], words[i]) = ((slot, SlotKind::Val), (0, 0));
                continue;
            }
            (carried[i], words[i]) = match v.view() {
                ValueView::Int(x) => ((slot, SlotKind::Int), (x as u64, 0)),
                ValueView::Num(f) => ((slot, SlotKind::Num), (f.to_bits(), 0)),
                ValueView::Rat(nu, de) if de > 0 && super::vm_loop_kernel_rat::rat_enabled() => {
                    ((slot, SlotKind::Rat), (nu as u64, de as u64))
                }
                // A `Str` the region may only append to (the typing pass
                // declines any other use): its word is the byte length.
                ValueView::Str(s)
                    if str_appended.contains(&slot) && self.kernel_str_slot_ok(code, slot) =>
                {
                    ((slot, SlotKind::StrLen), (s.len() as u64, 0))
                }
                // Any other `Str` is a value lane (ADR-22513 D1).
                ValueView::Str(_)
                    if !str_appended.contains(&slot)
                        && self.strv_slot_ok(code, slot, &v, str_assigned.contains(&slot)) =>
                {
                    if strv.push_slot(v.clone()).is_none() {
                        return Ok(LoopOutcome::Declined);
                    }
                    ((slot, SlotKind::Str), (0, 0))
                }
                // An `nqp::hash()` storage only constant-key nqp hash ops may
                // use (ADR-9291 K4): the kernel holds no word for it.
                ValueView::Hash(_)
                    if !obj_sites.is_empty()
                        && super::vm_loop_kernel_nqp_hash::kernel_nqp_hash_ok(&v) =>
                {
                    ((slot, SlotKind::Obj), (0, 0))
                }
                // A plain instance only an inlined call may read (ADR-22416
                // D1): the kernel holds no word for it.
                ValueView::Instance { .. }
                    if !obj_sites.is_empty() && v.plain_instance_class().is_some() =>
                {
                    ((slot, SlotKind::Obj), (0, 0))
                }
                _ => return Ok(LoopOutcome::Declined),
            };
        }
        let carried = &carried[..n];
        // The calls on carried objects, resolved now as their sites would
        // answer them (ADR-22416 D4, D5).
        let Some((objs, obj_guard, ctor_memos)) = self.loop_objs(code, &obj_sites, carried) else {
            return Ok(LoopOutcome::Declined);
        };
        // The arrays and hashes the body subscripts: each still served by its
        // element lane; a read one with the shape and element kind its reads
        // compile for; a stored one reachable through no other element name;
        // and no store at all next to a grid read (a row has no identity of
        // its own to compare).
        use super::vm_loop_kernel_types::ElemShape;
        let mut elem_reads = [(0u32, ElemShape::Array, SlotKind::Int); MAX_ELEMS];
        let mut elem_stores = [(0u32, false); MAX_ELEMS];
        let mut node_ids = [0usize; MAX_ELEMS];
        let (mut nr, mut ns) = (0, 0);
        // While other threads exist, an array the region reads is read
        // through the run's store table under its guard, not through a view
        // (ADR-23783 D3).
        let shared = crate::value::container_lock::multi_mutator_threads_live();
        let read_shape = if shared {
            ElemShape::Live
        } else {
            ElemShape::Array
        };
        if elems.iter().any(|e| !e.hash) {
            self.settle_plain_array_subscript();
        }
        for (i, e) in elems.iter().enumerate() {
            use super::vm_kernel_elem::{
                kernel_elem_entry_ok, kernel_elem_kind_hint, kernel_elem_node_id,
            };
            use super::vm_kernel_hash::{
                kernel_elem2_kind_hint, kernel_hash_entry_ok, kernel_hash_kind_hint,
                kernel_hash_node_id,
            };
            let (ok, id) = if e.hash {
                (
                    kernel_hash_entry_ok(self, code, e.slot, e.name_idx, e.store),
                    kernel_hash_node_id(self, e.slot),
                )
            } else {
                if let Some(word) = self.locals.get(e.slot as usize) {
                    super::vm_element_cell::settle_array_cells(word);
                }
                (
                    kernel_elem_entry_ok(self, code, e.slot, e.name_idx, e.store),
                    kernel_elem_node_id(self, e.slot),
                )
            };
            let Some(id) = id.filter(|_| ok) else {
                return Ok(LoopOutcome::Declined);
            };
            if e.store {
                elem_stores[ns] = (e.slot, e.hash);
                ns += 1;
            }
            if e.live {
                // Read through the stored node (`Em::elem_read_live`).
                let Some(kind) = kernel_elem_kind_hint(self, e.slot) else {
                    return Ok(LoopOutcome::Declined);
                };
                elem_reads[nr] = (e.slot, ElemShape::Live, kind);
                nr += 1;
            } else if !e.store {
                let shaped = if e.hash {
                    kernel_hash_kind_hint(self, e.slot).map(|k| (ElemShape::Hash, k))
                } else {
                    kernel_elem_kind_hint(self, e.slot)
                        .map(|k| (read_shape, k))
                        .or_else(|| {
                            kernel_elem2_kind_hint(self, e.slot).map(|k| (ElemShape::Grid, k))
                        })
                };
                let Some((shape, kind)) = shaped else {
                    return Ok(LoopOutcome::Declined);
                };
                elem_reads[nr] = (e.slot, shape, kind);
                nr += 1;
            }
            node_ids[i] = id;
        }
        for (i, e) in elems.iter().enumerate() {
            if e.store && (0..elems.len()).any(|j| j != i && node_ids[j] == node_ids[i]) {
                return Ok(LoopOutcome::Declined);
            }
        }
        if ns > 0 && elem_reads[..nr].iter().any(|r| r.1 == ElemShape::Grid) {
            return Ok(LoopOutcome::Declined);
        }
        let (elem_reads, elem_stores) = (&elem_reads[..nr], &elem_stores[..ns]);
        let Some(info) =
            self.loop_kernel_variant(code, ip, &shape, carried, (elem_reads, elem_stores), &objs)
        else {
            return Ok(LoopOutcome::Declined);
        };
        // The kernel computes the calls it was compiled with; they must be the
        // ones the sites answer now (ADR-22416 D5).
        if info.objs != objs || (!objs.is_empty() && !self.loop_obj_entry_ok()) {
            return Ok(LoopOutcome::Declined);
        }
        // The kernel reads view `k` as `elem_reads[k]`'s, with no slot check
        // of its own (`Em::elem_read`).
        if !info
            .elem_read_slots
            .iter()
            .copied()
            .eq(elem_reads.iter().map(|r| r.0))
        {
            return Ok(LoopOutcome::Declined);
        }
        // A readonly check that fails raises on the generic path, at its op.
        for &(modify, name_idx) in info.readonly_checks.iter() {
            let r = if modify {
                self.exec_check_read_only_modify_op(code, name_idx)
            } else {
                self.exec_check_read_only_op(code, name_idx)
            };
            if r.is_err() {
                return Ok(LoopOutcome::Declined);
            }
        }
        // A user type may have taken the name of a built-in one since.
        if !self.kernel_types_plain(code, &info.type_consts, &info.param_types) {
            return Ok(LoopOutcome::Declined);
        }
        // A `~` over `Str` lanes is the plain-operand branch of `infix:<~>`.
        if info.str_concat && !self.strv_concat_ok() {
            return Ok(LoopOutcome::Declined);
        }
        // `eq` / `ne` and `.chars` over `Str` lanes are the built-in ones.
        if info.str_cmp && !self.strv_cmp_ok() {
            return Ok(LoopOutcome::Declined);
        }
        for &site_ip in info.str_chars_sites.iter() {
            if !self.strv_chars_site_ok(code, site_ip as usize) {
                return Ok(LoopOutcome::Declined);
            }
        }
        // A captured array's element read answers through the core subscript
        // only while these hold; each changes only when code runs, and a
        // kernel runs none, so they are asked once here (`vm_kernel_upvalue`).
        if info.upvalue_index_reads && !super::vm_kernel_upvalue::upvalue_index_entry_ok(self) {
            return Ok(LoopOutcome::Declined);
        }
        // A free-variable read whose slot is still empty (the loop is the
        // call's first reader) takes its binding now, as the op's first read
        // would; one that stays empty makes its helper decline.
        for &site_ip in info.lex_free_sites.iter() {
            if !self.lex_free_prefill(code, site_ip as usize)? {
                return Ok(LoopOutcome::Declined);
            }
        }
        // Each `.Num` site must reach the built-in method: the method lane
        // answers it (no augment, wrap or user `find_method`), with a Num.
        for &(site_ip, kind) in info.num_sites.iter() {
            if !self.num_site_is_builtin(code, site_ip as usize, kind) {
                return Ok(LoopOutcome::Declined);
            }
        }
        // Each `@a.elems` site must reach the built-in row, answering the
        // length the kernel reads from the array's view.
        for &site_ip in info.elems_sites.iter() {
            if !self.elems_site_is_builtin(code, site_ip as usize) {
                return Ok(LoopOutcome::Declined);
            }
        }
        // Each sub call must reach a sub kernel, as the generic call would.
        let mut callees = [0usize; super::vm_loop_kernel_compile::MAX_CALLS];
        for (k, &(call_ip, arity)) in info.calls.iter().enumerate() {
            let Some(entry) = self.loop_callee(code, call_ip as usize, arity, compiled_fns) else {
                // A loop this far in has warmed the calls its iterations make:
                // one that still reaches no kernel is rare, or never will.
                if hot && !fresh && bar_call(code, ip, &shape, call_ip) {
                    return self.try_loop_kernel(
                        code,
                        ip,
                        shape,
                        range,
                        (hot, fresh),
                        compiled_fns,
                    );
                }
                return Ok(LoopOutcome::Declined);
            };
            callees[k] = entry;
        }
        let mut buf = [0u64; DEFER_BASE + 2 * super::vm_loop_kernel_nqp_commit::MAX_DEFERRED];
        let KernelRange {
            start,
            end,
            inclusive,
            list,
            items,
        } = range.unwrap_or_default();
        buf[0] = start as u64;
        // The carried words, one after another (`word_offsets`'s layout).
        let mut at = 2;
        for (&(_, kind), &(w0, w1)) in carried.iter().zip(&words[..n]) {
            buf[at] = w0;
            if kind == SlotKind::Rat {
                buf[at + 1] = w1;
            }
            at += super::vm_loop_kernel_compile::words(kind);
        }
        // The arrays the region only reads, resolved once for the run.
        let mut elem_views = [super::vm_kernel_elem::ElemView::EMPTY; MAX_ELEMS];
        for (view, &(slot, shape, _)) in elem_views.iter_mut().zip(elem_reads.iter()) {
            if shape == ElemShape::Array {
                let Some(v) = super::vm_kernel_elem::kernel_elem_view(self, slot) else {
                    return Ok(LoopOutcome::Declined);
                };
                *view = v;
            }
        }
        // The arrays the region stores into, and the ones it reads through the
        // table, resolved once for the run; the handles live on this frame
        // until the run returns.
        let table_slots =
            elem_stores
                .iter()
                .filter(|s| !s.1)
                .map(|s| s.0)
                .chain(elem_reads.iter().filter_map(|r| {
                    (r.1 == ElemShape::Live && !elem_stores.iter().any(|s| s.0 == r.0))
                        .then_some(r.0)
                }));
        // A by-name store is the shared in-range store of a captured array,
        // which exists only while other threads do.
        if !shared && !info.named_stores.is_empty() {
            return Ok(LoopOutcome::Declined);
        }
        let unset = Value::NIL;
        let mut named = [(0u32, &unset); MAX_ELEMS];
        for (i, &name_idx) in info.named_stores.iter().enumerate() {
            // A package-qualified `@Pkg::name` persists through the package
            // store, which this store is blind to.
            if crate::qualified::is_package_array(code.const_sym(name_idx))
                || self.env_shows_another(code, name_idx)
            {
                return Ok(LoopOutcome::Declined);
            }
            match (
                named.get_mut(i),
                self.shared_store_root(code, name_idx, None),
            ) {
                (Some(entry), Some(root)) => *entry = (name_idx, root),
                _ => return Ok(LoopOutcome::Declined),
            }
        }
        let named = named[..info.named_stores.len()].iter().copied();
        let Some(mut stores) =
            super::vm_kernel_elem_store::StoreTable::resolve(self, table_slots, named)
        else {
            return Ok(LoopOutcome::Declined);
        };
        let poll_every = if info.quiet && stores.allow_stretches() {
            super::vm_kernel_elem_store::STRETCH_ITERATIONS
        } else {
            LOOP_POLL_EVERY
        };
        // The region's free scalars, each a word the kernel loads. Only an
        // attribute store of an inlined call could reach one's storage.
        let free_copies = super::vm_loop_kernel_free_read::FreeCopies::default();
        let free_words = self.free_read_words(&info.free_reads, &free_copies, info.objs.is_empty());
        let mut ctx = LoopCtx {
            poll: poll_every,
            inclusive: inclusive as u32,
            end,
            kctx: super::vm_kernel::fresh_kernel_ctx(),
            callees,
            interp: self as *mut Interpreter,
            code: code as *const CompiledCode,
            list: list.map_or(std::ptr::null(), <[i64]>::as_ptr),
            items: items.map_or(std::ptr::null(), <[Value]>::as_ptr),
            elem_views,
            elem_stores: stores,
            poll_every,
            str_held: super::vm_kernel_str::HeldStr::NONE,
            obj_guard,
            strv,
            objs: &info.objs,
            binds_done: 0,
            undo: super::vm_loop_kernel_undo::UndoLog::EMPTY,
            free_words,
        };
        LOOP_KERNEL_ENTRIES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        // SAFETY: `info.entry` is a finalized loop kernel compiled for this
        // region with exactly these carried slots (`vm_loop_kernel_compile`),
        // whose signature is `extern "C" fn(*mut LoopCtx, *mut u64) -> u32`;
        // `buf` holds the `2 + carried + decls` words it reads and writes, and
        // both pointers outlive the call. The JIT module lives for the process.
        // `ctx.interp` and `ctx.code` come from `self` and `code`, which are
        // not used here until the call returns: the element helpers the
        // kernel calls are the only users of either during the run.
        let status = unsafe {
            let f = std::mem::transmute::<usize, extern "C" fn(*mut LoopCtx, *mut u64) -> u32>(
                info.entry,
            );
            f(&mut ctx, buf.as_mut_ptr())
        };
        if status != 0 {
            ctx.undo
                .undo(self, &mut ctx.elem_stores, items.unwrap_or_default());
        }
        ctx.elem_stores.release();
        // A `Str` buffer the run still holds goes back into its slot before
        // anything reads the slot (the bail's rollback included).
        ctx.str_held.put_back(self);
        let iterations = buf[1];
        note_run(code, ip, iterations, status != 0);
        // The carried slots back, through the ordinary store, where they moved.
        let mut at = 2;
        let mut str_lane = 0;
        for (i, &(slot, kind)) in info.carried.iter().enumerate() {
            let w = buf[at];
            let w1 = if kind == SlotKind::Rat {
                buf[at + 1]
            } else {
                0
            };
            at += super::vm_loop_kernel_compile::words(kind);
            if matches!(kind, SlotKind::Str | SlotKind::Val) {
                self.strv_writeback(code, slot, &mut ctx.strv, str_lane, status != 0)?;
                str_lane += 1;
                continue;
            }
            if kind == SlotKind::StrLen {
                // Appended where it stands; a bail cuts the bailed
                // iteration's appends off again.
                if status != 0 {
                    self.kernel_str_rollback(slot, w);
                }
                continue;
            }
            if (w, w1) == words[i] {
                continue;
            }
            self.stack.push(match kind {
                SlotKind::Num => Value::num(f64::from_bits(w)),
                SlotKind::Rat => crate::value::make_rat(w as i64, w1 as i64),
                _ => Value::int(w as i64),
            });
            self.exec_set_local_op(code, slot)?;
            self.publish_state_local(code, slot);
        }
        self.nqp_deferred_writeback(code, &info.objs, &buf)?;
        if status != 0 {
            LOOP_KERNEL_BAILS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            // An `nqp::create` object is the bailed iteration's starting
            // state too: the last completed iteration's (ADR-9291 K3).
            if iterations > 0 && !info.objs.nqp_virts.is_empty() {
                let decl_words: usize = info
                    .decls
                    .iter()
                    .map(|d| super::vm_loop_kernel_compile::words(d.2))
                    .sum();
                self.nqp_virt_writeback(code, &info, &buf[at + decl_words..])?;
            }
            return Ok(LoopOutcome::Bailed(buf[0] as i64, loop_wait(code, ip)));
        }
        // The declarations as the last iteration left them; a condition that
        // failed at once made its own all the same.
        for &(decl_ip, slot, kind) in info.decls.iter() {
            let w = buf[at];
            let w1 = if kind == SlotKind::Rat {
                buf[at + 1]
            } else {
                0
            };
            at += super::vm_loop_kernel_compile::words(kind);
            let in_condition = shape.in_condition(decl_ip as usize);
            if iterations == 0 && !in_condition {
                continue;
            }
            // The condition's variables are the enclosing scope's: the loop's
            // exit does not take them back (`loop_cond_active`).
            let was_condition =
                std::mem::replace(&mut self.topic_state.loop_cond_active, in_condition);
            let declared = self.kernel_declare(code, decl_ip as usize);
            self.topic_state.loop_cond_active = was_condition;
            declared?;
            // A declaration is an `Int`, a `Num` or a `Rat`
            // (`SetLocalDecl`'s value kind), never an append-only `Str`.
            self.stack.push(match kind {
                SlotKind::Num => Value::num(f64::from_bits(w)),
                SlotKind::Rat => crate::value::make_rat(w as i64, w1 as i64),
                _ => Value::int(w as i64),
            });
            self.explicit_initializer_context().set(true);
            self.vardecl_context().set(true);
            self.decl_typechecked_context().set(false);
            self.exec_set_local_op(code, slot)?;
            self.publish_state_local(code, slot);
        }
        if iterations > 0 {
            // Each scalar-replaced object, built once from its lanes.
            self.loop_virt_writeback(code, &info, &ctor_memos, &buf[at..])?;
            self.nqp_virt_writeback(code, &info, &buf[at..])?;
            loan_env!(self, run_pending_instance_destroys())?;
        }
        Ok(LoopOutcome::Done(buf[0] as i64))
    }

    /// The compiled variant of the site at `ip` for these carried kinds,
    /// compiling it on first use. `None` when the region declines.
    fn loop_kernel_variant(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        shape: &LoopShape,
        carried: &[(u32, SlotKind)],
        (elem_reads, elem_stores): (&[super::vm_loop_kernel_types::ElemRead], &[(u32, bool)]),
        objs: &crate::opcode::kernel_slot::ObjPrograms,
    ) -> Option<std::sync::Arc<LoopKernelInfo>> {
        let mut sites = code.jit.loop_kernels.sites.lock().ok()?;
        let site = sites.iter_mut().find(|s| s.ip == ip as u32)?;
        use super::vm_loop_kernel_types::{carried_code, elem_code};
        // A list loop and a counted loop at the same `ForLoop` (one iterable
        // a Range, another time a list) compile to different code.
        let list_marker = match shape {
            LoopShape::Range {
                list: super::vm_loop_kernel_types::ListKind::Int,
                ..
            } => Some(u8::MAX),
            LoopShape::Range {
                list: super::vm_loop_kernel_types::ListKind::Str,
                ..
            } => Some(u8::MAX - 1),
            _ => None,
        };
        let key = || {
            list_marker
                .into_iter()
                .chain(carried.iter().map(|c| carried_code(c.1)))
                .chain(elem_reads.iter().map(|r| elem_code(r.1, r.2)))
        };
        if let Some((_, v)) = site
            .variants
            .iter()
            .find(|(k, _)| k.iter().copied().eq(key()))
        {
            let found = v.clone();
            let was_settled = site.declined >= SETTLED_DECLINES;
            site.declined = match found {
                Some(_) => 0,
                None => site.declined.saturating_add(1),
            };
            let settled = site.declined >= SETTLED_DECLINES;
            if settled != was_settled {
                code.jit.loop_kernels.settle(&sites, ip as u32, settled);
            }
            return found;
        }
        let kinds: Box<[u8]> = key().collect();
        // A few kind signatures per site at most; past that, stop compiling.
        if site.variants.len() >= 4 {
            return None;
        }
        let compiled = type_region(
            code,
            shape,
            carried,
            elem_reads,
            elem_stores,
            objs,
            &site.barred,
        )
        .filter(|typed| {
            typed.decls.len() <= MAX_DECLS
                && typed
                    .virt_decls
                    .iter()
                    .map(|d| typed.virt_lanes[&d.1].len())
                    .sum::<usize>()
                    <= MAX_VIRT_LANES
        })
        .and_then(|typed| {
            let entry =
                super::vm_loop_kernel_compile::compile(code, shape, carried, elem_reads, &typed)?;
            Some(std::sync::Arc::new(LoopKernelInfo {
                entry,
                carried: carried.to_vec().into_boxed_slice(),
                decls: typed
                    .decls
                    .iter()
                    .map(|&(dip, slot)| (dip, slot, typed.slot_kind[&slot]))
                    .collect(),
                readonly_checks: typed.readonly_checks.clone().into_boxed_slice(),
                type_consts: typed.type_consts.clone().into_boxed_slice(),
                param_types: typed.param_types.clone().into_boxed_slice(),
                num_sites: typed.num_sites.clone().into_boxed_slice(),
                elems_sites: typed.elems_sites.clone().into_boxed_slice(),
                calls: typed.calls.clone().into_boxed_slice(),
                elem_read_slots: elem_reads.iter().map(|r| r.0).collect(),
                upvalue_index_reads: typed.upvalue_index_reads,
                named_stores: typed.named_stores.clone().into_boxed_slice(),
                quiet: super::vm_loop_kernel_elems::region_is_quiet(
                    code,
                    shape,
                    carried,
                    elem_reads,
                    elem_stores,
                    &typed,
                ),
                lex_free_sites: typed.lex_free_sites.clone().into_boxed_slice(),
                free_reads: typed.free_reads.clone().into_boxed_slice(),
                objs: objs.clone(),
                virt_decls: typed
                    .virt_decls
                    .iter()
                    .map(|&(dip, slot)| (dip, slot, typed.virt_lanes[&slot].clone().into()))
                    .collect(),
                str_concat: typed.strv.concat,
                str_cmp: typed.strv.cmp,
                str_chars_sites: typed.strv.chars_sites.clone().into_boxed_slice(),
            }))
        });
        if compiled.is_some() {
            LOOP_KERNEL_COMPILES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        }
        site.variants.push((kinds, compiled.clone()));
        if compiled.is_some() && std::mem::take(&mut site.declined) >= SETTLED_DECLINES {
            code.jit.loop_kernels.settle(&sites, ip as u32, false);
        }
        compiled
    }

    /// The sub kernel the call at `ip` reaches, as the generic call would.
    // Cost: O(1), one call-site probe; the callee's kernel compiles once.
    fn loop_callee(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        arity: u8,
        compiled_fns: &CompiledFns,
    ) -> Option<usize> {
        match code.ops[ip] {
            OpCode::CallOnCodeVar {
                local_slot: Some(slot),
                arg_sources_idx,
                ..
            } => self.code_var_site_kernel(code, slot, arg_sources_idx, arity as usize),
            OpCode::CallFunc {
                name_idx,
                arg_sources_idx,
                ..
            } => {
                let (cf, name_sym, pkg_sym) =
                    self.light_cache_callee(code, name_idx, arg_sources_idx, compiled_fns)?;
                self.kernel_for_call(&cf, name_sym, pkg_sym, arity as usize, true)
                    .map(|kernel| kernel.entry)
            }
            _ => None,
        }
    }

    /// Whether the `.Num` call at `ip` on a receiver of `kind` is answered by
    /// the built-in method: the method-site lane (which refuses an augmented,
    /// wrapped or `find_method`-intercepted call) answers a sample receiver
    /// with the Num the kernel would compute.
    // Cost: O(1), one lane probe.
    fn num_site_is_builtin(&mut self, code: &CompiledCode, ip: usize, kind: SlotKind) -> bool {
        let Some((name_idx, target, method)) = num_method_call(code, &code.ops[ip]) else {
            return false;
        };
        let (sample, expect) = match kind {
            SlotKind::Int => (Value::int(7), method.apply(7.0)),
            SlotKind::Num => (Value::num(7.5), method.apply(7.5)),
            // `.numerator` / `.denominator` answer an `Int` (ADR-22521 D2).
            SlotKind::Rat => {
                let want = match method {
                    NumMethod::Numerator => 3,
                    NumMethod::Denominator => 7,
                    _ => return false,
                };
                self.stack.push(crate::value::make_rat(3, 7));
                let answer = self.site_lane_answer(code, ip, name_idx, 0, target);
                self.stack.pop();
                return matches!(answer.map(|a| a.result),
                    Some(Ok(v)) if matches!(v.view(), ValueView::Int(x) if x == want));
            }
            SlotKind::StrLen | SlotKind::Obj | SlotKind::Str | SlotKind::Val => return false,
        };
        self.stack.push(sample);
        let answer = self.site_lane_answer(code, ip, name_idx, 0, target);
        self.stack.pop();
        matches!(answer.map(|a| a.result), Some(Ok(v)) if matches!(v.view(), ValueView::Num(f) if f == expect))
    }
}
