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
    method: Symbol,
    arity: usize,
    entries: Vec<KernelSiteEntry>,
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
    /// The arms for the method sites of `code.ops[start..end]`, by op index,
    /// as the address of a leaked [`JitSiteArm`] the emitted code passes to
    /// [`call_method_arm`].
    // Cost: O(t), t = site-table entries; once per JIT compilation.
    pub(super) fn jit_site_arms(
        &self,
        code: &CompiledCode,
        start: usize,
        end: usize,
    ) -> rustc_hash::FxHashMap<usize, usize> {
        let mut arms = rustc_hash::FxHashMap::default();
        if !spec_enabled() {
            return arms;
        }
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
            let arm: &'static JitSiteArm = Box::leak(Box::new(JitSiteArm {
                method,
                arity,
                entries,
            }));
            arms.insert(ip, arm as *const JitSiteArm as usize);
        }
        arms
    }

    /// Replay `arm` for the call at `code.ops[ip]`. `None`: no entry applies
    /// or the kernel declined, and nothing was changed.
    // Cost: O(c + a + k), c = arm classes (at most MAX_ARM_CLASSES), a =
    // arguments, k = kernel ops.
    fn try_jit_site_arm(&mut self, code: &CompiledCode, ip: usize, arm: &JitSiteArm) -> Option<()> {
        let target_idx = self.stack.len().checked_sub(arm.arity + 1)?;
        let target = &self.stack[target_idx];
        if !target.is_instance_value() {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let entry = arm.entries.iter().find(|e| e.class == class_name)?;
        if !self.method_site_ic_gates_clear() {
            return None;
        }
        {
            let registry = self.registry();
            if registry.method_generation != entry.method_generation
                || registry.method_name_ever_wrapped(arm.method.as_str())
            {
                return None;
            }
        }
        if self.registry_write_generation() != entry.write_generation {
            return None;
        }
        // As a site-cache hit does: no armed site outlives this call.
        self.caches.method_site_ic_site = None;
        self.try_method_site_ic_kernel(code, ip, arm.arity, &entry.arg_keys, &entry.plan)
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
        let r = if interp.try_jit_site_arm(code, ip, arm).is_some() {
            Ok(())
        } else if matches!(code.ops[ip], OpCode::CallMethod { .. }) {
            interp.exec_call_method_site(code, ip)
        } else {
            interp.exec_call_method_mut_site(code, ip)
        };
        // As the generic helpers do: method call sites HLL-ize the result.
        if r.is_ok() {
            interp.hllize_method_return();
        }
        super::vm_jit_helpers::call_site_status(interp, code, r)
    })
}
