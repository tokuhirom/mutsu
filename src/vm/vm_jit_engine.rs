//! The process-wide Cranelift engines the bytecode JIT compiles into.
//!
//! There are two, differing only in how hard Cranelift works (#19631):
//!
//! - [`Tier::Speed`]: `opt_level=speed` with the backtracking register
//!   allocator. Every native kernel (ADR-19288) and every chunk smaller than
//!   [`fast_tier_min_ops`] compile here: they are small, and Tier B's inline
//!   integer and stack paths gain from the optimizer.
//! - [`Tier::Fast`]: `opt_level=none` with the single-pass allocator. A large
//!   chunk is almost all helper-shim calls, which the optimizer cannot
//!   improve, and compiling one in the speed tier cost ~120k instructions per
//!   op -- ~32M for JSON::Fast's 267-op `jsonify` body, more than a short run
//!   ever gets back.
//!
//! Both tiers lower the same IR, so a chunk means the same in either; only
//! compile time and code quality differ.
//!
//! A small routine body the call counter makes hot (`vm_jit::try_enter`)
//! starts in the fast tier as well, and compiles again in the speed tier once
//! it has been called `MUTSU_JIT_UPGRADE_THRESHOLD` times (default 10,000).
//! The speed tier spent ~4.5M instructions on a 9-op body, which a routine
//! called a few thousand times never earns back (#19693).

use cranelift_codegen::settings::{self, Configurable};
use cranelift_jit::{JITBuilder, JITModule};
use std::sync::Mutex;

/// Which engine a compilation goes to.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Tier {
    Speed,
    Fast,
    Kernel,
}

/// One process-wide JIT module. Compiled code lives for the process lifetime
/// (entries are cached in `CompiledCode::jit.entry` as raw function
/// pointers), so the module is created once and never dropped.
pub(super) struct Engine {
    pub(super) module: JITModule,
    pub(super) fn_counter: u64,
}

// SAFETY: `JITModule` is only manipulated under its engine's mutex; the
// finalized code memory it owns is immutable after `finalize_definitions`
// and is executed (not mutated) from any thread, which is sound regardless
// of which thread performed the compilation.
unsafe impl Send for Engine {}

static SPEED: Mutex<Option<Engine>> = Mutex::new(None);
static FAST: Mutex<Option<Engine>> = Mutex::new(None);
static KERNEL: Mutex<Option<Engine>> = Mutex::new(None);

/// The op count from which a chunk compiles in [`Tier::Fast`]; tunable with
/// `MUTSU_JIT_FAST_TIER_OPS` (`0` sends everything to the fast tier, a huge
/// value nothing).
// Cost: O(1) (one `OnceLock` read after the first call).
pub(super) fn fast_tier_min_ops() -> usize {
    static MIN: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *MIN.get_or_init(|| {
        std::env::var("MUTSU_JIT_FAST_TIER_OPS")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(DEFAULT_FAST_TIER_MIN_OPS)
    })
}

/// See [`fast_tier_min_ops`]. Chosen from the compiled ranges of the bench
/// suite: hot loop bodies and small routines stay below it.
const DEFAULT_FAST_TIER_MIN_OPS: usize = 128;

/// The tier a range of `ops` opcodes compiles in.
// Cost: O(1).
pub(super) fn tier_for(ops: usize) -> Tier {
    if ops >= fast_tier_min_ops() {
        Tier::Fast
    } else {
        Tier::Speed
    }
}

/// Run `f` with `tier`'s engine, created on first use. `None` when the
/// engine cannot be created on this host or its mutex is poisoned.
// Cost: O(1) plus `f`; the first call per tier builds the ISA.
pub(super) fn with_tier<R>(tier: Tier, f: impl FnOnce(&mut Engine) -> Option<R>) -> Option<R> {
    let lock = match tier {
        Tier::Speed => &SPEED,
        Tier::Fast => &FAST,
        Tier::Kernel => &KERNEL,
    };
    let mut guard = lock.lock().ok()?;
    if guard.is_none() {
        *guard = Some(new_engine(tier)?);
    }
    f(guard.as_mut()?)
}

fn new_engine(tier: Tier) -> Option<Engine> {
    let mut flags = settings::builder();
    match tier {
        Tier::Speed => flags.set("opt_level", "speed").ok()?,
        Tier::Fast => {
            flags.set("opt_level", "none").ok()?;
            flags.set("regalloc_algorithm", "single_pass").ok()?;
        }
        Tier::Kernel => flags.set("opt_level", "none").ok()?,
    }
    // ADR-19368: Cranelift's verifier is a development aid; it runs in
    // debug builds and under `MUTSU_JIT_VERIFY=1`, not in release builds.
    flags
        .set(
            "enable_verifier",
            if super::vm_jit_verify::verifier_enabled() {
                "true"
            } else {
                "false"
            },
        )
        .ok()?;
    let isa = cranelift_native::builder()
        .ok()?
        .finish(settings::Flags::new(flags))
        .ok()?;
    let builder = JITBuilder::with_isa(isa, cranelift_module::default_libcall_names());
    Some(Engine {
        module: JITModule::new(builder),
        fn_counter: 0,
    })
}
