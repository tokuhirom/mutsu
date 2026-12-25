//! A construction phase step (`BUILD`/`TWEAK`) run as a method kernel with
//! buffered attribute stores (ADR-22710).
//!
//! `submethod TWEAK() { $!rank = 1 + ($!right ?? $!right.rank !! 0) }`
//! reads attributes of the object under construction, calls their generated
//! accessors, computes, and stores attributes. On the lean frame
//! (`vm_phase_step_lean`) that costs a frame plus the interpreter's site
//! protocol for every accessor call and store, several times the work itself.
//! A method kernel (`vm_method_kernel`, ADR-19537 D3) evaluates exactly those
//! reads and that arithmetic without a frame. A phase step's kernel adds one
//! op, the attribute store (`KOp::AttrStore`).
//!
//! # Why a kernel run is the step
//!
//! The stores are buffered (`StoreBuf`); a read of a slot the body has
//! already stored sees the buffered value, as the frame would see its own
//! store. Nothing is written until the whole body has run. Then every
//! buffered value is checked against its attribute's declaration and the
//! attribute-site layout under one write lock, and all of them are stored, or
//! none ([`crate::value::InstanceAttrs::store_slots_checked`]). So a kernel
//! that cannot finish leaves the object exactly as it was, and the step runs
//! on the lean frame from the start (ADR-22710 D3).
//!
//! The store is the one `vm_attr_store_lane` makes for `$!x = <inert
//! scalar>`, asked under the same conditions: the site's `(layout, slot)`
//! cache, the layout's store kind accepting the value as is, no user `subset`
//! for a typed declaration, a plain scalar slot (no bound or promoted cell),
//! and the program-wide store latches clear. A step's frame is fresh, so the
//! frame-local conditions that lane also asks (a bound slice, a readonly
//! marker on the slot) cannot hold.
//!
//! The step runs no user code: generated accessors through the accessor lane,
//! built-in operators, and the truth tests of objects whose classes declare
//! no `Bool`/`defined`. It cannot throw (anything that would throw bails), so
//! nothing can observe the missing frame (ADR-22710 D5). Its value is a
//! kernel value, never a `Failure`, and the construction ignores it.
//!
//! `MUTSU_PHASE_KERNEL=off` turns phase-step kernels off (ADR-22710 D6).

use super::vm_method_kernel::{KERNEL_STACK, MAX_BAIL_STREAK, MethodKernel};
use super::vm_method_kernel_object::StoreBuf;
use super::vm_method_kernel_run::kernels_on;
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// A phase step's kernel and the compiled code its attribute sites live in
/// (the step's own, which its lean frame runs and so warms).
#[derive(Debug)]
pub(crate) struct PhaseStepKernel {
    kernel: MethodKernel,
    code: std::sync::Arc<CompiledCode>,
}

/// Whether phase-step kernels are on (`MUTSU_PHASE_KERNEL=off` turns them
/// off), read once per process.
// Cost: O(1) after the first call.
fn phase_kernels_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("MUTSU_PHASE_KERNEL").is_none_or(|v| v != "off"))
}

impl Interpreter {
    /// The kernel for the pinned phase-step candidate `def` of the class
    /// `owner` whose lean plan was admitted, or `None` when the step has
    /// parameters besides the implicit invocant and `*%_`, or its body is no
    /// kernel body that stores (ADR-22710 D1). Decided once per construction
    /// plan.
    // Cost: O(n), n = body ops.
    pub(crate) fn phase_step_kernel_plan(
        &self,
        owner: Symbol,
        def: &crate::runtime::MethodDef,
    ) -> Option<std::sync::Arc<PhaseStepKernel>> {
        if !phase_kernels_enabled() || def.return_type.is_some() {
            return None;
        }
        let cc = def.compiled_code.as_ref()?;
        if !cc.our_locals.is_empty() {
            return None;
        }
        let shape_ok = def.param_defs.iter().all(|pd| {
            (pd.is_invocant && pd.implicit_invocant)
                || (pd.slurpy && pd.name == "%_" && pd.type_constraint.is_none())
        });
        if !shape_ok {
            return None;
        }
        let kernel = MethodKernel::compile_phase_step(def, cc, owner)?;
        Some(std::sync::Arc::new(PhaseStepKernel {
            kernel,
            code: std::sync::Arc::clone(cc),
        }))
    }

    /// Run the phase step's kernel against the object under construction
    /// `inv`. `true`: the step ran and its stores are committed. `false`:
    /// nothing changed, and the caller runs the step on its frame.
    // Cost: O(n + s), n = kernel ops, s = stores.
    pub(crate) fn run_phase_step_kernel(&mut self, pk: &PhaseStepKernel, inv: &Value) -> bool {
        let kernel = &pk.kernel;
        if kernel.disabled.load(Relaxed)
            || !kernels_on()
            || super::vm_jit::USER_INFIX_DECLS.load(Relaxed) != 0
            || self.dispatch.compiled_bodies_miss_a_wrap()
            || !self.mark_ctx.store_flags_clear()
            || !self.coherence.pending_alias_bind_names.is_empty()
            || self.module.lexical_fatal_mode
        {
            return false;
        }
        let mut buf = StoreBuf::new();
        let ran = self
            .run_phase_kernel_body(kernel, &pk.code, inv, &mut buf)
            .is_some()
            && self.commit_phase_stores(&pk.code, inv, buf);
        if ran {
            kernel.bail_streak.store(0, Relaxed);
        } else if kernel.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_BAIL_STREAK {
            kernel.disabled.store(true, Relaxed);
        }
        ran
    }

    /// Whether `max` (`is_max`) or `min` called by its bare name in the body
    /// of `kernel` reaches the core routine (`KOp::MaxMin`): no lexical
    /// `&max` anywhere in the process (`my sub max`, an import), no routine,
    /// `multi` candidate or `proto` of that name in the kernel's class
    /// package, its enclosing packages or `GLOBAL`, and no call-site cache
    /// bypass for the name. The registry half is proved once per version of
    /// the routine tables.
    // Cost: O(1) once proved for the current version; a new version costs
    // O(p) probes, p = enclosing packages, plus one candidate scan.
    pub(super) fn kernel_core_minmax_ok(&mut self, kernel: &MethodKernel, is_max: bool) -> bool {
        let (name, amp) = if is_max {
            (crate::sym!("max"), crate::sym!("&max"))
        } else {
            (crate::sym!("min"), crate::sym!("&min"))
        };
        if crate::symbol::maybe_env_key(amp) || self.name_caches_skipped(name) {
            return false;
        }
        let version = self.types.routines().functions_version().wrapping_add(1);
        if kernel.minmax_proved.load(Relaxed) == version {
            return true;
        }
        let mut packages: Vec<Symbol> = crate::qualified::package_ancestors(kernel.owner).collect();
        packages.push(crate::sym!("GLOBAL"));
        let name_str = name.as_str();
        let routines = self.types.routines();
        let declared = packages.iter().any(|pkg| {
            routines.has_declared_function(pkg.as_str(), name_str)
                || routines.has_proto(pkg.as_str(), name_str)
        }) || routines.has_multi_candidates(None, &packages, name_str);
        drop(routines);
        if declared {
            return false;
        }
        kernel.minmax_proved.store(version, Relaxed);
        true
    }

    /// The kernel's evaluation, its stores going to `buf`.
    // Cost: O(n), n = kernel ops.
    fn run_phase_kernel_body(
        &mut self,
        kernel: &MethodKernel,
        body: &CompiledCode,
        inv: &Value,
        buf: &mut StoreBuf,
    ) -> Option<()> {
        if kernel.concats
            && (crate::runtime::find_method_intercept::any_user_find_method()
                || self.plain_infix_override("infix:<~>"))
        {
            return None;
        }
        let run = (0, false);
        match kernel.stack_need {
            0..=4 => self.run_method_kernel_on::<4>(kernel, body, inv, &[], run, Some(buf)),
            5..=8 => self.run_method_kernel_on::<8>(kernel, body, inv, &[], run, Some(buf)),
            _ => self.run_method_kernel_on::<KERNEL_STACK>(kernel, body, inv, &[], run, Some(buf)),
        }
        .map(|_| ())
    }

    /// Store every buffered value into `inv`'s attributes as one step, or
    /// none (ADR-22710 D3). `false`: nothing was stored.
    // Cost: O(s), s = stores.
    fn commit_phase_stores(&mut self, code: &CompiledCode, inv: &Value, buf: StoreBuf) -> bool {
        let Some(attributes) = Self::self_instance_attrs(inv) else {
            return false;
        };
        let words = code.attr_site_words();
        let mut layout = None;
        let mut items = Vec::with_capacity(buf.len);
        for (idx, value) in buf.items.into_iter().take(buf.len) {
            let Some((layout_id, slot)) = code.attr_sites.cached(words, idx as usize) else {
                return false;
            };
            if *layout.get_or_insert(layout_id) != layout_id
                || code
                    .locals
                    .get(idx as usize)
                    .is_none_or(|name| crate::runtime::atomic_names::atomic_name_possible(name))
            {
                return false;
            }
            items.push((slot, value.into_value()));
        }
        let Some(layout_id) = layout else {
            return false;
        };
        // A user `subset` can redirect a constraint's name (`subset Int of
        // ...`), which the layout's store kind cannot see.
        let allow_typed = self.types.registry().subsets.is_empty();
        match attributes.store_slots_checked(layout_id, items, allow_typed) {
            Ok(keys) => {
                for key in keys {
                    self.types.record_build_attr_write(&attributes, key);
                }
                true
            }
            Err(_) => false,
        }
    }
}

impl MethodKernel {
    /// The kernel of the construction phase step `def` (`BUILD`/`TWEAK`) of
    /// the class `owner`, run over the step's own compiled code `cc` (whose
    /// attribute-site caches its frame warms): [`Self::compile`] plus
    /// attribute stores (ADR-22710 D1/D2). `None` when an op is outside the
    /// list or the kernel stores nothing.
    // Cost: O(n), n = ops, once per construction plan.
    pub(crate) fn compile_phase_step(
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        owner: Symbol,
    ) -> Option<Self> {
        Self::compile_with(def, cc, cc, owner, true, (usize::MAX, &mut 0)).filter(|k| k.stores)
    }
}
