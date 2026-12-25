//! JIT method-site arms (ADR-19537 S2/S3): a `CallMethod`/`CallMethodMut`
//! site in JIT code whose site cache (`vm_method_site_ic`) answered with a
//! planned call that carries a method kernel calls the kernel straight from
//! the native code, in front of the generic site path.
//!
//! The generic helper (`vm_jit_helpers::call_method_mut`) re-enters
//! `exec_call_method_mut_site`, which decodes the site's shape, arms the site
//! for recording, hashes `(chunk, ip, class)` into the site table, clones the
//! entry and only then reaches the same kernel lane. A hot leaf call spent
//! about as much there as in the kernel.
//!
//! # Why an arm answers what the site would
//!
//! An arm is a snapshot, taken when the chunk is compiled, of the site-table
//! entries for that site that were current then (`method_site_ic_kernel_entries`):
//! at most [`MAX_ARM_CLASSES`] receiver classes, each with its plan and the
//! registry generations it was installed under. A call replays an entry only
//! when the site table would have replayed it:
//!
//! * the receiver is an ordinary instance of the entry's class;
//! * the process-wide gates the site cache re-tests on every hit hold
//!   (`method_site_ic_gates_clear`), the method is not wrapped, and both
//!   registry generations are the entry's;
//! * then it runs the site cache's own kernel lane
//!   (`try_method_site_ic_kernel`), which makes every per-call check the
//!   lane makes and leaves the stack untouched when it declines.
//!
//! Anything else -- another class, a moved generation, a declined lane --
//! runs the generic helper's path from the unchanged stack, so a stale arm
//! is never wrong, only slower. No code is patched and no deoptimization is
//! needed: the guard comes before any effect of the call (ADR-19537 §3).
//!
//! # The direct path (ADR-19537 §D2a)
//!
//! Most of what the lane re-asks per call cannot change between two calls
//! unless something rare happens:
//!
//! * the plan's static admission (lean, not private, no container
//!   parameter, no `*%h`, the arity) is a function of the plan;
//! * whether the method was ever wrapped is a function of the registry, so
//!   it holds as long as both registry generations are the entry's;
//! * the process-wide latches (a user `^find_method`, a user infix
//!   operator, a wrapped routine, a rebound `&return`, a dirty shared
//!   variable, one of the frame's names marked in `local_read_names`, a lexical operator
//!   scope) only move through `crate::spec_gate::note_change`.
//!
//! So the arm decides the first two when it is built, and reads the spec
//! gate epoch before it finds the latches clear ([`Interpreter::folded_gates_clear`]). A
//! call whose entry passed and whose epoch is unchanged checks only the
//! per-interpreter flags, the two generations and the per-call argument
//! checks, then runs the kernel with its process gates already proved
//! ([`Interpreter::try_method_kernel_folded`]). Its result is a plain
//! `Int`/`Num`/`Str`, which HLL-izing leaves alone. Debug builds re-ask the
//! folded latches on every direct call, so a latch that moves without
//! recording the change fails the test suite.
//!
//! # Threads (ADR-12814)
//!
//! An arm is immutable once built and leaked, so every thread running the
//! chunk reads the same words; `JitSiteArm` is `Send + Sync` (asserted
//! below). A thread whose registry generations differ simply misses.

use super::vm_method_site_ic::{KernelSiteEntry, site_shape};
use super::*;

/// The most receiver classes one arm answers for; a site with more stays on
/// the generic path.
const MAX_ARM_CLASSES: usize = 4;

/// One site's arm: the call shape and the entries it may replay.
#[derive(Debug)]
pub(super) struct JitSiteArm {
    pub(super) method: Symbol,
    pub(super) arity: usize,
    entries: Vec<ArmEntry>,
    /// The spec gate epoch read before the folded latches were found clear
    /// when the arm was built; `None` when one of them was set, so no entry
    /// takes the direct path.
    gate_epoch: Option<u64>,
}

/// A site-table entry an arm replays.
#[derive(Debug)]
struct ArmEntry {
    site: KernelSiteEntry,
    /// The entry's plan passes the kernel lane's static admission and the
    /// method was not wrapped under the entry's registry generations: the
    /// direct path may run it.
    direct: bool,
}

/// Whether the slots of `site`'s frame are all its reads have to look at: none
/// of its names is an atomic variable or a twigil-less attribute
/// (`crate::local_read_names`). Marking a name moves the spec gate epoch, so
/// the answer holds for an arm as long as its epoch is current.
// Cost: O(1) (at most 16 loads).
fn site_reads_its_slots(site: &KernelSiteEntry) -> bool {
    if site.plan.slot_frame {
        !site.plan.slot_atomic_names.any_possible()
    } else {
        // Only a slot frame's plan holds its names.
        !crate::local_read_names::any()
    }
}

const _: fn() = || {
    fn send_sync<T: Send + Sync>() {}
    send_sync::<JitSiteArm>();
};

/// Whether arms are built at all: `MUTSU_JIT_SPEC=off` compiles every site
/// to the generic helper, so a test can compare the two.
// Cost: O(1).
fn spec_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var("MUTSU_JIT_SPEC").map_or(true, |v| v != "off"))
}

impl Interpreter {
    /// The arms for the method sites of `code.ops[start..end]`, by op index:
    /// the helper the emitted code calls ([`call_method_arm`] or
    /// `call_scalar_row_arm`) and the address of the leaked arm it passes.
    // Cost: O(t + n), t = site-table entries, n = ops in the range; once per
    // JIT compilation.
    pub(super) fn jit_site_arms(
        &self,
        code: &CompiledCode,
        start: usize,
        end: usize,
    ) -> super::vm_jit_compile::SiteArms {
        let mut arms = rustc_hash::FxHashMap::default();
        if !spec_enabled() {
            return arms;
        }
        // Read before the latches are asked (`crate::spec_gate`'s contract).
        let epoch = crate::spec_gate::snapshot_epoch();
        let gate_epoch = self.folded_gates_clear().then_some(epoch);
        let mut by_ip: rustc_hash::FxHashMap<u32, Vec<KernelSiteEntry>> =
            rustc_hash::FxHashMap::default();
        for entry in self.method_site_ic_kernel_entries(code, start, end) {
            by_ip.entry(entry.ip).or_default().push(entry);
        }
        for (ip, entries) in by_ip {
            let ip = ip as usize;
            if entries.len() > MAX_ARM_CLASSES {
                continue;
            }
            let Some((method, arity, _)) = site_shape(code, ip) else {
                continue;
            };
            // Out-of-band named arguments are materialized by the generic
            // site path before anything reads the arguments.
            if matches!(
                code.ops[ip],
                OpCode::CallMethodMut {
                    named_spec_idx: Some(_),
                    ..
                }
            ) {
                continue;
            }
            let entries = entries
                .into_iter()
                .map(|site| ArmEntry {
                    direct: self.types.direct_entry_ok(&site, method, arity)
                        && site_reads_its_slots(&site),
                    site,
                })
                .collect();
            let arm: &'static JitSiteArm = Box::leak(Box::new(JitSiteArm {
                method,
                arity,
                entries,
                gate_epoch,
            }));
            arms.insert(
                ip,
                (
                    call_method_arm as *const () as usize,
                    arm as *const JitSiteArm as usize,
                ),
            );
        }
        // A site the kernel arms left alone may still answer a pure scalar
        // row (`vm_jit_scalar_row_arm`).
        for ip in start..end.min(code.ops.len()) {
            if !arms.contains_key(&ip)
                && let Some(arm) = self.jit_scalar_row_arm(code, ip)
            {
                arms.insert(
                    ip,
                    (
                        super::vm_jit_scalar_row_arm::call_scalar_row_arm as *const () as usize,
                        arm,
                    ),
                );
            }
        }
        arms
    }

    /// The process-wide latches the direct path folds into the spec gate
    /// epoch, asked one by one: every per-call check of the lane, the slot
    /// frame entry and the kernel that reads process state rather than this
    /// interpreter's own flags. Each one's clear-to-set transition records
    /// `crate::spec_gate::note_change`.
    // Cost: O(1), two of them a lock-free snapshot read.
    fn folded_gates_clear(&self) -> bool {
        !crate::runtime::find_method_intercept::any_user_find_method()
            && super::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0
            && !crate::env::return_rebound_possible()
            && !self.threads.shared_vars_dirty_any()
            && !self.dispatch.compiled_bodies_miss_a_wrap()
            && self.dispatch.lexical_operator_scopes.is_empty()
    }

    /// The per-call half of the direct path's guard for `site`: this
    /// interpreter's own flags the lane and the slot frame ask, kernels on,
    /// and both registry generations the entry's.
    // Cost: O(1).
    #[inline]
    fn direct_entry_current(&self, site: &KernelSiteEntry) -> bool {
        !self.accessor_ref().get()
            // Lexical, as `method_site_ic_gates_clear` (#22988).
            && !self.module.lexical_fatal_mode
            && !self.rw_return_context
            && self.lexicals.var_bindings.is_empty()
            && super::vm_method_kernel_run::kernels_on()
            && self.types.registry().method_generation == site.method_generation
            && self.types.registry_write_generation() == site.write_generation
    }

    /// Run `site`'s kernel for the call at `code.ops[ip]` on the direct path:
    /// the per-call argument checks of the lane, then the kernel with its
    /// process gates proved. `None`: an argument check failed or the kernel
    /// bailed, and nothing was changed.
    // Cost: O(a + k), a = arguments, k = kernel ops.
    fn run_direct_arm(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        target_idx: usize,
        site: &KernelSiteEntry,
    ) -> Option<()> {
        debug_assert!(
            self.folded_gates_clear() && site_reads_its_slots(site),
            "a latch folded into the spec gate epoch was set without crate::spec_gate::note_change"
        );
        // Lent out for the attempt, as in `try_method_site_ic_kernel`.
        let stack = std::mem::take(&mut self.stack);
        let value = self.direct_arm_value(site, &stack[target_idx..]);
        self.stack = stack;
        let value = value?;
        // As a site-cache hit does: no armed site outlives this call.
        self.caches.method_site_ic_site = None;
        self.finish_method_site_ic_kernel(code, ip, target_idx, value);
        Some(())
    }

    /// The direct path's answer for `site` on `operands` (the receiver, then
    /// the arguments), wherever the caller keeps them: the operand stack
    /// ([`Self::run_direct_arm`]) or the borrowed local slots
    /// (`vm_jit_borrowed_arm`). The per-call argument checks of the lane,
    /// then the kernel with its process gates proved. `None`: a check failed
    /// or the kernel bailed, and nothing was changed.
    // Cost: O(a + k), a = arguments, k = kernel ops.
    pub(super) fn direct_arm_value(
        &mut self,
        site: &KernelSiteEntry,
        operands: &[Value],
    ) -> Option<Value> {
        let plan = &site.plan;
        let (Some(kernel), Some(body)) = (&plan.kernel, plan.kernel_body.as_deref()) else {
            return None;
        };
        let (target, args) = operands.split_first()?;
        if !args
            .iter()
            .zip(site.arg_keys.iter())
            .all(|(arg, key)| super::vm_method_site_ic_kernel::direct_arg_keyed(arg, *key))
        {
            return None;
        }
        let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
        if super::vm_method_call_attrs::CallAttrs::Cell(&attributes).has_alias_meta()
            || (!args.is_empty() && !self.lean_args_ok(&plan.def, args))
        {
            return None;
        }
        self.try_method_kernel_folded(kernel, body, target, args)
    }

    /// The entry of `arm` the direct path may run for a receiver of class
    /// `class` right now: the arm has one for that class, it passed the
    /// static admission, the spec gate epoch is the arm's and this
    /// interpreter's flags and registry generations are the entry's.
    // Cost: O(c), c = arm classes (at most MAX_ARM_CLASSES).
    #[inline]
    pub(super) fn direct_arm_entry<'a>(
        &self,
        arm: &'a JitSiteArm,
        class: Symbol,
    ) -> Option<&'a KernelSiteEntry> {
        let entry = arm.entries.iter().find(|e| e.site.class == class)?;
        (entry.direct
            && arm.gate_epoch == Some(crate::spec_gate::epoch())
            && self.direct_entry_current(&entry.site))
        .then_some(&entry.site)
    }

    /// Replay `arm` for the call at `code.ops[ip]`. `Some(hllize)`: the call
    /// was answered, and `hllize` says whether its result still needs the
    /// call site's HLL-izing (the direct path's never does). `None`: no
    /// entry applies or the kernel declined, and nothing was changed.
    // Cost: O(c + a + k), c = arm classes (at most MAX_ARM_CLASSES), a =
    // arguments, k = kernel ops.
    fn try_jit_site_arm(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        arm: &JitSiteArm,
    ) -> Option<bool> {
        let target_idx = self.stack.len().checked_sub(arm.arity + 1)?;
        let target = &self.stack[target_idx];
        if let Some(class) = target.plain_instance_class()
            && let Some(site) = self.direct_arm_entry(arm, class)
        {
            // A declined direct attempt changed nothing; the generic path
            // runs the kernel lane again, which costs a retry, never a
            // different answer.
            return self
                .run_direct_arm(code, ip, target_idx, site)
                .map(|()| false);
        }
        if !target.is_instance_value() {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let entry = &arm
            .entries
            .iter()
            .find(|e| e.site.class == class_name)?
            .site;
        // A plan kept for a compiled body that is not (or no longer) a ready
        // leaf: the generic path, before any gate is read.
        if entry.plan.kernel.is_none() && !entry.plan.spec.leaf_ready() {
            return None;
        }
        if !self.method_site_ic_gates_clear() {
            return None;
        }
        {
            let registry = self.types.registry();
            if registry.method_generation != entry.method_generation {
                return None;
            }
        }
        if self.types.method_wrapped_on(class_name, arm.method) {
            return None;
        }
        if self.types.registry_write_generation() != entry.write_generation {
            return None;
        }
        // As a site-cache hit does: no armed site outlives this call.
        self.caches.method_site_ic_site = None;
        self.try_method_site_ic_kernel(code, ip, arm.arity, &entry.arg_keys, &entry.plan)
            .map(|()| true)
    }
}

/// `OpCode::CallMethod`/`CallMethodMut` at a site with an arm: the arm, then
/// the generic site path of `call_method`/`call_method_mut`.
pub(super) unsafe extern "C" fn call_method_arm(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    arm: *const JitSiteArm,
) -> u32 {
    // SAFETY: the JIT passes the live interpreter it was entered from, the
    // chunk it compiled, and the address of an arm `jit_site_arms` leaked
    // for this chunk: it is never freed or written after it was built.
    let (interp, code, arm) = unsafe { (&mut *interp, &*code, &*arm) };
    super::vm_jit_helpers::panic_boundary(|| {
        let ip = op_idx as usize;
        let (r, hllize) = match interp.try_jit_site_arm(code, ip, arm) {
            Some(hllize) => (Ok(()), hllize),
            None if matches!(code.ops[ip], OpCode::CallMethod { .. }) => {
                (interp.exec_call_method_site(code, ip), true)
            }
            None => (interp.exec_call_method_mut_site(code, ip), true),
        };
        // As the generic helpers do: method call sites HLL-ize the result
        // (a kernel's plain `Int`/`Num`/`Str` is left as it is).
        if r.is_ok() && hllize {
            interp.hllize_method_return();
        }
        super::vm_jit_helpers::call_site_status(interp, code, r)
    })
}

impl crate::runtime::type_state::TypeState {
    /// Whether `site`, an entry for a call of `method` with `arity`
    /// arguments, may take the direct path: its plan passes the kernel
    /// lane's static checks (`try_method_site_ic_kernel`), and the method is
    /// not wrapped under the registry the entry is current for (the site
    /// tables only hand out current entries, and a wrap moves a generation).
    // Cost: O(1).
    fn direct_entry_ok(&self, site: &KernelSiteEntry, method: Symbol, arity: usize) -> bool {
        let plan = &site.plan;
        plan.kernel.is_some()
            && plan.kernel_body.is_some()
            // A guarded plan replays only past its guard.
            && plan.where_guard.is_none()
            && !plan.per_call_args
            && plan.lean
            && !plan.private
            && !plan.container_params
            && !plan.named_slurpy
            && site.arg_keys.len() == arity
            && !self.method_wrapped_on(site.class, method)
    }
}
