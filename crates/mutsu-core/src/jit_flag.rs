//! Whether the JIT is on for this process (ADR-0004 J5's default, `MUTSU_JIT`,
//! `--profile-jit`). Below the VM (ADR-22524 D2): the profiler's options and
//! report read and set it; the JIT itself is the VM's (`vm::vm_jit`).

/// `--profile-jit=on|off`, which ADR-0106 D6 keeps as an explicit A/B knob:
/// the profiled program is the program, so the JIT stays in whatever state the
/// run would have had unless a flag says otherwise. `0` = nothing said,
/// `1` = off, `2` = on. Set from the CLI before the first `jit_enabled()` call,
/// which is why a plain relaxed store is enough: nothing reads it until the
/// option list has been parsed.
static CLI_OVERRIDE: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);

/// Force the JIT on or off for this process, overriding `MUTSU_JIT`.
pub fn set_cli_override(on: bool) {
    CLI_OVERRIDE.store(if on { 2 } else { 1 }, std::sync::atomic::Ordering::Relaxed);
}

/// True when the JIT is switched on for this process. **Default ON** since
/// the ADR-0004 J5 gates passed (2026-07-13): gc-stress × jit-stress green,
/// startup budget unchanged, and every bench-CI `+jit` series at or ahead of
/// the interpreter — `MUTSU_JIT=off` is the explicit opt-out (interpreter
/// baselines, debugging the JIT itself).
///
/// Resolved once from `MUTSU_JIT` (`off`/`0` = off; `on`/`1` = on; an
/// unrecognized value warns once and keeps the default on). Unlike
/// `gc_enabled()` there is no `cfg!(test)` exception: JIT state is
/// per-`CompiledCode` (plus a `Mutex`-guarded engine), so parallel in-process
/// unit tests cannot cross-talk through it.
#[cfg(feature = "jit")]
#[inline]
pub fn jit_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(
        || match CLI_OVERRIDE.load(std::sync::atomic::Ordering::Relaxed) {
            1 => false,
            2 => true,
            _ => jit_enabled_from_env(),
        },
    )
}

/// A JIT this build has no code for is off, whatever the flag said. The CLI
/// warns when `--profile-jit=on` is asked of such a build; here it is simply
/// the truth the report header prints.
#[cfg(not(feature = "jit"))]
#[inline]
pub fn jit_enabled() -> bool {
    false
}

#[cfg(feature = "jit")]
fn jit_enabled_from_env() -> bool {
    match std::env::var("MUTSU_JIT").ok().as_deref() {
        Some(v) if v == "0" || v.eq_ignore_ascii_case("off") => false,
        Some(v) if v == "1" || v.eq_ignore_ascii_case("on") => true,
        None => true,
        Some(other) => {
            eprintln!("[mutsu jit] warning: unrecognized MUTSU_JIT={other:?}, defaulting to on");
            true
        }
    }
}

/// Process-wide count of the user-declared infix operators that
/// might take two plain core values (`sub infix:<+>($a, $b)`, an operator an
/// `EXPORT` hook handed over, a `proto infix:<+>`). A `multi` with a parameter
/// of a user class is not one of them (`Interpreter::note_infix_decl`). The
/// Tier B inline `Add` fast path (vm_jit_tier_b.rs) loads this word and
/// requires it to be zero: a per-interpreter `user_declared_infix_ops` set
/// can only be non-empty after some registration bumped this counter, so
/// zero proves no override exists anywhere and nonzero conservatively routes
/// every inline fast path through the helper (which re-checks precisely).
/// Save/restore sites that shrink a set leave the counter high, which only
/// costs speed, never correctness; it goes down only for a declaration that
/// was counted before its parameter types were known
/// (`Interpreter::settle_infix_decls`).
// Process flag: a compiled `$a + $b` names no routine it could ask, and an
// operator of a new name does not raise it.
pub static USER_INFIX_DECLS: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);

/// Whether a user operator may answer for one compiled code runs by itself.
/// See [`USER_INFIX_DECLS`].
// Cost: O(1), one relaxed load.
#[inline(always)]
pub fn user_infix_declared() -> bool {
    USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) != 0
}

/// The count of every user-declared infix operator, those that take only
/// instances of user classes included. For an elision an operator of any
/// signature could observe.
pub static ANY_USER_INFIX_DECLS: std::sync::atomic::AtomicU32 =
    std::sync::atomic::AtomicU32::new(0);
