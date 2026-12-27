//! A frame's running loop goes on in a specialized body (#24087): the loop
//! of a routine that is entered too seldom to settle, or of the mainline.
//!
//! The body is the loop's own ops, compiled as a routine's are
//! (`vm_spec_body`), and starts at an iteration's boundary. The frame's plain
//! scalars that the loop names are the run's first locals: copied in at the
//! start and written back when the loop ends, stops or dies. A variable that
//! lives in a cell is read through the cell.

use super::vm_spec_body::SpecBody;
use super::vm_spec_body_finish::SpecRegion;
use super::vm_spec_exec::{RunEnd, SpecRun};
use super::vm_spec_run::SpecStores;
use super::vm_spec_target::SpecTarget;
use super::*;
use std::sync::atomic::{AtomicU32, Ordering::Relaxed};

/// A loop compiled so often, as types were declared, stays in its frame.
const MAX_COMPILES: u32 = 8;

/// The longest wait after a stop, in iterations, as a power of two.
const MAX_WAIT_LOG2: u32 = 10;

/// What became of the loop.
pub(super) enum Osr {
    Declined,
    /// The loop has ended.
    Done,
    /// The loop op continues it from the parked state, and may try again
    /// `wait` iterations later.
    Again {
        wait: u32,
    },
}

/// The local slots op `op` names.
// Cost: O(1).
pub(super) fn named_slots(op: &OpCode) -> [Option<u32>; 2] {
    match op {
        OpCode::GetLocal(s)
        | OpCode::SetLocal(s)
        | OpCode::PostIncrement(_, Some(s))
        | OpCode::PreIncrement(_, Some(s))
        | OpCode::PostDecrement(_, Some(s))
        | OpCode::PreDecrement(_, Some(s))
        | OpCode::StrEqLocalConst { slot: s, .. } => [Some(*s), None],
        OpCode::StrCmpLocals { left, right, .. } => [Some(*left), Some(*right)],
        _ => [None, None],
    }
}

impl Interpreter {
    /// The region of the loop at `at..end` of the running frame; `None` when
    /// it names a variable that a run could not hold.
    // Cost: O(n * s), n = the code's ops, s = slots named.
    fn spec_region(&self, code: &CompiledCode, (at, end): (usize, usize)) -> Option<SpecRegion> {
        let ops = code.ops.get(at + 1..end)?;
        let declares = |ops: &[OpCode], slot: u32| {
            ops.iter().any(|op| {
                matches!(op, OpCode::SetVarDynamic { local_slot: Some(s), bind_declaration: false, .. }
                    if *s == slot)
            })
        };
        let mut region = SpecRegion::new(true, (at, end));
        for slot in ops.iter().flat_map(named_slots).flatten() {
            if region.held.iter().any(|(s, _)| *s == slot)
                || region.cells.contains(&slot)
                || declares(ops, slot)
            {
                continue;
            }
            let v = self.locals.get(slot as usize)?;
            if v.is_container_ref() {
                region.cells.push(slot);
            } else {
                let own = declares(&code.ops, slot);
                if self.region_scalar_ok(code, slot, own).is_none() {
                    if super::vm_spec_tier::spec_tier_why() {
                        let name = code.locals.get(slot as usize);
                        eprintln!("[mutsu spec-tier] running loop at op {at}: names {name:?}");
                    }
                    return None;
                }
                region.held.push((slot, own));
            }
        }
        Some(region)
    }

    /// The frame's scalar in `slot` can be a local of a run: nothing else
    /// reads or writes it by name (`own`, a `my` of this code), or nothing
    /// can write it at all.
    // Cost: O(1) expected.
    fn region_scalar_ok(&self, code: &CompiledCode, slot: u32, own: bool) -> Option<()> {
        let idx = slot as usize;
        let name = code.locals.get(idx)?;
        if !super::vm_spec_body_shape::plain_scalar_name(name) {
            return None;
        }
        if own {
            (code.scalar_lives_in_slot(idx)
                && self.env_free_name_checks(code, name, idx, (false, false)))
            .then_some(())
        } else {
            let sym = code.locals_sym.get(idx).copied()?;
            self.check_readonly_for_modify_sym(name, sym)
                .is_err()
                .then_some(())
        }
    }

    /// Go on with the loop at `at..end` of the running frame in its compiled
    /// body, from an iteration's boundary; `hot` compiles it.
    // Cost: O(n) for the compile, once; the iterations run.
    pub(super) fn try_loop_osr(
        &mut self,
        code: &CompiledCode,
        (at, end): (usize, usize),
        hot: bool,
        compiled_fns: &CompiledFns,
    ) -> Result<Osr, RuntimeError> {
        // A lazy `gather` waits for the loop's boundary, or a task may park in
        // the loop: the frame's loop can do either.
        if !super::vm_spec_tier::spec_tier_enabled()
            || self.async_state.gather_suspend_pending
            || !self.async_state.task_park.active.is_empty()
        {
            return Ok(Osr::Declined);
        }
        let Some(site) = self.loop_site(code, (at, end), hot) else {
            return Ok(Osr::Declined);
        };
        let Some(entry) = &site.body else {
            return Ok(Osr::Declined);
        };
        let (region, spec, def) = (&entry.region, &entry.spec, &entry.def);
        if spec.disabled.load(Relaxed)
            || !self.spec_process_gates_ok(&entry.atomic_names)
            || !region.held.iter().all(|&(slot, own)| {
                self.locals
                    .get(slot as usize)
                    .is_some_and(|v| !v.is_container_ref())
                    && self.region_scalar_ok(code, slot, own).is_some()
            })
        {
            return Ok(Osr::Declined);
        }
        let args: Vec<Value> = region
            .held
            .iter()
            .map(|(slot, _)| self.locals[*slot as usize].clone())
            .collect();
        let upvalues: Vec<Option<Value>> = region
            .cells
            .iter()
            .map(|slot| {
                self.locals
                    .get(*slot as usize)
                    .filter(|v| v.is_container_ref())
                    .cloned()
            })
            .collect();
        let run = SpecRun {
            spec,
            target: SpecTarget {
                def,
                owner: entry.package,
                receiver: false,
                closure: false,
            },
            cc: code,
            body: code,
            fns: Some(compiled_fns),
            receiver: &Value::NIL,
            args: &args,
            upvalues: &upvalues,
            frame: None,
            light: None,
        };
        match self.run_spec_body(&run, &mut SpecStores::new()) {
            RunEnd::Stop(resume) => {
                super::vm_spec_tier::record_entry();
                self.forget_earlier_iteration(code, region, &resume);
                let to = super::vm_spec_run::apply_spec_resume(self, code, Some(resume));
                if to >= end {
                    site.stops.store(0, Relaxed);
                    return Ok(Osr::Done);
                }
                let stops = site.stops.fetch_add(1, Relaxed);
                Ok(Osr::Again {
                    wait: 1 << stops.min(MAX_WAIT_LOG2),
                })
            }
            RunEnd::Err(e) => Err(e),
            RunEnd::Bail | RunEnd::Value(_) => {
                if spec.bail_streak.fetch_add(1, Relaxed) + 1
                    >= super::vm_spec_body::MAX_SPEC_BAIL_STREAK
                {
                    spec.disabled.store(true, Relaxed);
                }
                Ok(Osr::Declined)
            }
        }
    }

    /// The variables the run declared are fresh ones: what an iteration in
    /// the frame left in env under their names (the cell of a shared array, a
    /// type constraint) goes, as their declaration ops would have it.
    // Cost: O(k * h), k = the run's locals, h = held ones.
    fn forget_earlier_iteration(
        &mut self,
        code: &CompiledCode,
        region: &SpecRegion,
        resume: &super::vm_spec_run::SpecResume,
    ) {
        for (slot, _) in &resume.locals {
            let idx = *slot as usize;
            if region.held.iter().any(|(held, _)| held == slot) {
                continue;
            }
            // (`$!` has no slot, and an array or a hash declares itself.)
            let Some(name) = code.locals.get(idx) else {
                continue;
            };
            if !super::vm_spec_body_shape::plain_scalar_name(name) {
                continue;
            }
            self.drop_outlived_env_cell(code, idx);
            self.vm_set_var_type_constraint_for(name, code.locals_sym.get(idx).copied(), None);
        }
    }

    /// The site of the loop at `at..end` of `code`. A `hot` loop compiles one
    /// when it has none, or one of an older type registry.
    // Cost: O(l), l = the code's loops with a site; O(n) for the compile, n =
    // the loop's ops.
    fn loop_site(
        &self,
        code: &CompiledCode,
        (at, end): (usize, usize),
        hot: bool,
    ) -> Option<Arc<LoopSite>> {
        let ip = u32::try_from(at).ok()?;
        let generation = self.types.registry_write_generation();
        let held = code.jit.loop_bodies.get(ip);
        let held = held.and_then(|site| site.downcast::<LoopSite>().ok());
        let compiles = held.as_ref().map_or(0, |site| site.compiles);
        match held {
            Some(site) if site.generation == generation => return Some(site),
            _ if !hot || compiles >= MAX_COMPILES => return None,
            _ => {}
        }
        let body = self.compile_loop_region(code, (at, end));
        if super::vm_spec_tier::spec_tier_why() {
            let done = if body.is_some() {
                "compiled"
            } else {
                "declined"
            };
            eprintln!("[mutsu spec-tier] running loop at op {at}: {done}");
        }
        let site = Arc::new(LoopSite {
            generation,
            compiles: compiles + 1,
            stops: AtomicU32::new(0),
            body,
        });
        code.jit.loop_bodies.put(ip, site.clone());
        Some(site)
    }

    // Cost: O(n), n = the loop's ops.
    fn compile_loop_region(&self, code: &CompiledCode, range: (usize, usize)) -> Option<LoopEntry> {
        let region = self.spec_region(code, range)?;
        let def = super::vm_spec_sub::tier_def(Arc::default(), Arc::default());
        let package = self.current_package_sym();
        let spec = SpecBody::compile_region(
            SpecTarget {
                def: &def,
                owner: package,
                receiver: false,
                closure: false,
            },
            code,
            &region,
        )?;
        Some(LoopEntry {
            region,
            spec,
            def,
            package,
            atomic_names: super::vm_method_slot_frame::slot_frame_atomic_names(code),
        })
    }
}

/// What a loop op of a chunk has compiled (`JitCodeState::loop_bodies`).
struct LoopSite {
    /// The registry write generation it was compiled under.
    generation: u64,
    /// Compiles of this loop, this one included.
    compiles: u32,
    /// Runs in a row that stopped before the loop's end.
    stops: AtomicU32,
    /// `None`: the loop is outside the tier.
    body: Option<LoopEntry>,
}

struct LoopEntry {
    region: SpecRegion,
    spec: SpecBody,
    def: crate::runtime::MethodDef,
    package: Symbol,
    atomic_names: crate::local_read_names::NameMask,
}
