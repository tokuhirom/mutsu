//! JIT entry point and hotness tracking (ADR-0004 layer 4, phase J1).
//!
//! Method JIT on Cranelift: a `CompiledCode` chunk whose opcodes all belong to
//! the supported Tier A set is translated, once hot, into a native function
//! that calls the interpreter's opcode helpers in sequence (subroutine
//! threading) with branches lowered to native control flow. A chunk containing
//! any unsupported opcode is marked bailout and stays on the interpreter
//! forever — no guards, no deopt, no OSR (ADR-0004 §2.3).
//!
//! **On by default** since the ADR-0004 J5 gates passed (2026-07-13):
//! compiled in under the `jit` cargo feature, disabled at runtime with
//! `MUTSU_JIT=off` (threshold tunable via `MUTSU_JIT_THRESHOLD`).

use super::*;

/// Status codes returned by JIT-compiled bodies and fallible opcode helpers.
/// `ERR` means the `RuntimeError` (including the `&return` signal and `fail`)
/// is parked in `Interpreter::jit_error`; `HALT` means `exit`-style halt with
/// no error (the caller loop re-checks `is_halted()`); `PANIC` means a Rust
/// panic raised by interpreter machinery inside a shim was caught at the
/// shim's `extern "C"` edge (unwinding through it would abort the process)
/// with its payload parked in [`PARKED_PANIC`] — the entry wrapper resumes
/// the unwind on the Rust side of the native frame.
#[cfg(feature = "jit")]
pub(crate) const JIT_STATUS_OK: u32 = 0;
#[cfg(feature = "jit")]
pub(crate) const JIT_STATUS_ERR: u32 = 1;
#[cfg(feature = "jit")]
pub(crate) const JIT_STATUS_HALT: u32 = 2;
#[cfg(feature = "jit")]
pub(crate) const JIT_STATUS_PANIC: u32 = 3;
/// Returned only by the `LexImportCall` / `LexImportBuiltinOp` shims, never by a body: the op ran the
/// op at `ip + 1` itself (an imported routine's call), so the generated code
/// continues at `ip + 2`. The emitted code for that op consumes it.
#[cfg(feature = "jit")]
pub(crate) const JIT_STATUS_SKIP: u32 = 4;
/// Returned only by the `JumpIfNotNil` condition shim: the branch is taken. Its
/// other results are `JIT_STATUS_OK` (fall through) and the error statuses,
/// because a `Proxy` operand's FETCH can throw. The emitted branch consumes it.
#[cfg(feature = "jit")]
pub(crate) const JIT_STATUS_TAKEN: u32 = 5;

#[cfg(feature = "jit")]
thread_local! {
    /// Panic payload parked by a shim's `panic_boundary` until the JIT entry
    /// wrapper on the same thread resumes it. Thread-local (not an
    /// `Interpreter` field) because the payload type is neither `Clone` nor
    /// meaningful to carry across `clone_for_thread`; native calls are
    /// synchronous on the parking thread, and a nested JIT entry re-raises
    /// before any outer shim can park again, so one slot suffices.
    static PARKED_PANIC: std::cell::RefCell<Option<Box<dyn std::any::Any + Send>>> =
        const { std::cell::RefCell::new(None) };
}

/// Park a caught panic payload for [`resume_parked_panic`] (shim side).
#[cfg(feature = "jit")]
pub(super) fn park_panic(payload: Box<dyn std::any::Any + Send>) {
    PARKED_PANIC.with(|slot| *slot.borrow_mut() = Some(payload));
}

/// Resume the unwind a shim parked under [`JIT_STATUS_PANIC`]. Called on the
/// Rust side of the native frame, so the panic propagates to the same
/// run-loop / worker `catch_unwind` boundaries as interpreted execution.
#[cfg(feature = "jit")]
pub(super) fn resume_parked_panic() -> ! {
    let payload = PARKED_PANIC
        .with(|slot| slot.borrow_mut().take())
        .expect("JIT returned panic status without a parked payload");
    std::panic::resume_unwind(payload)
}

/// `CompiledCode::jit.entry` sentinel: the chunk was scanned and rejected
/// (contains an unsupported opcode); never retry. `0` means cold/counting;
/// any other value is the native entry pointer.
#[cfg(feature = "jit")]
pub(crate) const JIT_ENTRY_BAILOUT: u64 = 1;

/// Process-wide, monotonic count of user-declared infix operator
/// registrations (`sub infix:<+> ...` and module-exported infix ops). The
/// Tier B inline `Add` fast path (vm_jit_tier_b.rs) loads this word and
/// requires it to be zero: a per-interpreter `user_declared_infix_ops` set
/// can only be non-empty after some registration bumped this counter, so
/// zero proves no override exists anywhere and nonzero conservatively routes
/// every inline fast path through the helper (which re-checks precisely).
/// Never decremented — save/restore sites that shrink a set leave the
/// counter high, which only costs speed, never correctness.
pub(crate) static USER_INFIX_DECLS: std::sync::atomic::AtomicU32 =
    std::sync::atomic::AtomicU32::new(0);

/// Record one user infix-operator registration (see `USER_INFIX_DECLS`).
#[inline]
pub(crate) fn note_user_infix_decl() {
    USER_INFIX_DECLS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    crate::spec_gate::note_change();
}

/// Process-wide, monotonic count of `$CALLER::x := ...` variable-binding
/// aliases ever created (`Interpreter::var_bindings` inserts). Zero proves
/// `resolve_binding` is a no-op everywhere, letting the Tier B inline
/// `GetLocal` fast path skip it; never decremented.
pub(crate) static CALLER_VAR_BINDS: std::sync::atomic::AtomicU32 =
    std::sync::atomic::AtomicU32::new(0);

/// Record one caller-variable binding registration (see `CALLER_VAR_BINDS`).
#[inline]
pub(crate) fn note_caller_var_binding() {
    CALLER_VAR_BINDS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    note_local_read_spoiler();
}

/// Process-wide, monotonic count of events that spoil the Tier B inline
/// `GetLocal` fast path (ADR-0004 J4d). Zero proves that every probe the
/// interpreter's `exec_get_local_op` arm runs *before* it reaches the slot is
/// a no-op everywhere, so the inline read may go straight from the slot word
/// to the stack:
///
/// - a `$CALLER::x := ...` alias was registered ([`CALLER_VAR_BINDS`]) —
///   `resolve_binding` could answer;
/// - an atomic variable was registered (`Interpreter::mark_atomic_var_seen`) —
///   the atomic-read branch could fire;
/// - a sigilless attribute alias was materialized
///   (`Interpreter::sigilless_attrs_active`) — the alias table must be
///   consulted;
///
/// A packed `ContainerRef` cell or `Proxy` used to be a source too, for
/// the env cell-adoption probe. They are not any more (ADR-0097 §15): the
/// probe can only find a container the slot does not hold, and every site
/// that installs one into an env overlay installs it into the slot too —
/// asserted on every fast read in debug builds.
///
/// **One counter, not three latches.** Each input is already monotonic and is
/// never cleared, so their OR *is* a counter that every source bumps — and the
/// emitted form is what makes the difference: four loads, three `or`s and a
/// test were 12 of the 48 instructions one inline local read cost on
/// `bench-fib` ([#7737](https://github.com/tokuhirom/mutsu/issues/7737)),
/// against four for a single load and test. Folding in the two
/// *per-interpreter* flags makes the latch conservative across interpreters —
/// one interpreter using sigilless attributes routes every interpreter's
/// inline read through the shim — which can only cost speed, exactly like the
/// process-global counters above. Never decremented.
pub(crate) static LOCAL_READ_SPOILERS: std::sync::atomic::AtomicU32 =
    std::sync::atomic::AtomicU32::new(0);

/// [`LOCAL_READ_SPOILERS`] without the atomic-variable source: the spoilers
/// that apply to EVERY variable whatever its name. An atomic variable is a
/// per-name fact (`Interpreter::atomic_name_possible`), so the interpreter's own
/// `GetLocal` fast path asks this counter plus the name, and only the JIT's
/// emitted code (which cannot ask a name) reads the total.
pub(crate) static NAME_INDEPENDENT_LOCAL_READ_SPOILERS: std::sync::atomic::AtomicU32 =
    std::sync::atomic::AtomicU32::new(0);

/// Record one Tier B local-read spoiler that applies to every variable (see
/// [`LOCAL_READ_SPOILERS`]).
#[inline]
pub(crate) fn note_local_read_spoiler() {
    LOCAL_READ_SPOILERS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    NAME_INDEPENDENT_LOCAL_READ_SPOILERS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    crate::spec_gate::note_change();
}

/// Record that an atomic variable was registered: a Tier B spoiler for the
/// emitted inline read, but not for the interpreter's per-name fast path (see
/// [`NAME_INDEPENDENT_LOCAL_READ_SPOILERS`]).
#[inline]
pub(crate) fn note_atomic_local_read_spoiler() {
    LOCAL_READ_SPOILERS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    crate::spec_gate::note_change();
}

/// Whether no local-read spoiler has ever been recorded (see
/// [`LOCAL_READ_SPOILERS`]).
#[inline(always)]
pub(crate) fn local_read_unspoiled() -> bool {
    LOCAL_READ_SPOILERS.load(std::sync::atomic::Ordering::Relaxed) == 0
}

/// Whether no spoiler that applies to every variable has ever been recorded:
/// the dynamic half of the interpreter's own `GetLocal` fast path (#8332) when
/// an atomic variable exists somewhere and the slot's name has to be asked
/// (`Interpreter::atomic_name_possible`). The static half is
/// [`crate::opcode::CompiledCode::local_read_plain`].
#[inline(always)]
pub(crate) fn local_read_unspoiled_by_any_name() -> bool {
    NAME_INDEPENDENT_LOCAL_READ_SPOILERS.load(std::sync::atomic::Ordering::Relaxed) == 0
}

/// Native entry signature: `(interp, code, compiled_fns) -> status`.
#[cfg(feature = "jit")]
pub(crate) type JitEntryFn =
    unsafe extern "C" fn(*mut Interpreter, *const CompiledCode, *const CompiledFns) -> u32;

/// `--profile-jit=on|off`, which ADR-0106 D6 keeps as an explicit A/B knob:
/// the profiled program is the program, so the JIT stays in whatever state the
/// run would have had unless a flag says otherwise. `0` = nothing said,
/// `1` = off, `2` = on. Set from the CLI before the first `jit_enabled()` call,
/// which is why a plain relaxed store is enough: nothing reads it until the
/// option list has been parsed.
static CLI_OVERRIDE: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);

/// Force the JIT on or off for this process, overriding `MUTSU_JIT`.
pub(crate) fn set_cli_override(on: bool) {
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
pub(crate) fn jit_enabled() -> bool {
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
pub(crate) fn jit_enabled() -> bool {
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

/// Call-count threshold before a chunk is considered hot and compiled.
#[cfg(feature = "jit")]
pub(super) fn jit_threshold() -> u32 {
    static THRESHOLD: std::sync::OnceLock<u32> = std::sync::OnceLock::new();
    *THRESHOLD.get_or_init(|| {
        std::env::var("MUTSU_JIT_THRESHOLD")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(100)
    })
}

/// Run the native body `f` of `code`. The only place native code is entered:
/// like `Interpreter::exec_one`, it takes the `DispatchPolls` of the entry,
/// which only `DispatchPolls::enter(code)` builds, so no native body runs
/// without reporting its code (ADR-18012 S1's code watch).
// Cost: O(1) plus the native body.
#[cfg(feature = "jit")]
#[inline(always)]
fn call_native(
    f: JitEntryFn,
    interp: &mut Interpreter,
    code: &CompiledCode,
    compiled_fns: &CompiledFns,
    _polls: crate::vm::vm_poll::DispatchPolls,
) -> u32 {
    // SAFETY: `f` is a finalized entry of the leaked JIT module compiled for
    // `code` (see `try_enter`); its ABI takes the interpreter, the chunk and
    // its functions, all valid and unaliased for the duration of the call.
    unsafe { f(interp, code, compiled_fns) }
}

/// Try to run a function body natively. Returns `None` when the body must run
/// on the interpreter (JIT off / still cold / bailout chunk); `Some(result)`
/// when the whole body ran natively — the result has the same shape as the
/// interpreter's body loop outcome (`Err` carries explicit return / fail /
/// error exactly like `exec_one`), so the caller threads it through the same
/// match arms.
#[cfg(feature = "jit")]
pub(crate) fn try_enter(
    interp: &mut Interpreter,
    code: &CompiledCode,
    compiled_fns: &CompiledFns,
    polls: crate::vm::vm_poll::DispatchPolls,
) -> Option<Result<(), RuntimeError>> {
    use std::sync::atomic::Ordering;
    if !jit_enabled() {
        return None;
    }
    let entry = code.jit.entry.load(Ordering::Acquire);
    let f: JitEntryFn = if entry == 0 {
        let calls = code.jit.calls.fetch_add(1, Ordering::Relaxed) + 1;
        if calls < jit_threshold() {
            return None;
        }
        match super::vm_jit_compile::compile_chunk(
            code,
            &interp.jit_site_arms(code, 0, code.ops.len()),
        ) {
            Some(f) => {
                code.jit.entry.store(f as usize as u64, Ordering::Release);
                crate::vm::vm_stats::record_jit_compile();
                f
            }
            None => {
                code.jit.entry.store(JIT_ENTRY_BAILOUT, Ordering::Release);
                return None;
            }
        }
    } else if entry == JIT_ENTRY_BAILOUT {
        return None;
    } else {
        // The entry word only ever transitions 0 -> fn-pointer (never back),
        // and the pointee is a finalized function in the leaked JIT module,
        // so reconstructing the pointer from the atomic is sound.
        unsafe { std::mem::transmute::<usize, JitEntryFn>(entry as usize) }
    };
    crate::vm::vm_stats::record_jit_entry();
    // The native body (and the frames it enters) leaves `current_code` at its
    // own chunk, which may be dropped once this returns; hand the caller's
    // address back so Rust code after the call never reads a dangling frame.
    let caller_code = interp.current_code;
    interp.current_code = code as *const CompiledCode as usize;
    let status = call_native(f, interp, code, compiled_fns, polls);
    interp.current_code = caller_code;
    #[cfg(feature = "alloc-stats")]
    crate::alloc_stats::clear_current_line();
    match status {
        JIT_STATUS_ERR => {
            let e = interp
                .jit_error
                .take()
                .expect("JIT returned error status without a parked error");
            Some(Err(e))
        }
        JIT_STATUS_PANIC => resume_parked_panic(),
        // OK (fell off the end; result on the stack) or HALT (the caller
        // loop re-checks `is_halted()` right after this step).
        _ => Some(Ok(())),
    }
}

/// Range flavor of [`try_enter`] (ADR-0004 J4b hot-loop entry): run the
/// opcode sub-range `[start, end)` — a compound loop's body or condition —
/// natively once it is hot. `None` means the range must run on the
/// interpreter (JIT off / cold / bailout); `Some(result)` has the exact
/// shape of `run_range`'s interpreter-loop outcome for a body that never
/// resumes in place (the caller re-enters the interpreter for the two
/// resumable signals, goto and warn).
#[cfg(feature = "jit")]
pub(crate) fn try_enter_range(
    interp: &mut Interpreter,
    code: &CompiledCode,
    start: usize,
    end: usize,
    compiled_fns: &CompiledFns,
    entry_poll: bool,
) -> Option<Result<(), RuntimeError>> {
    use std::sync::atomic::Ordering;
    if !jit_enabled() || start >= end || end > code.ops.len() {
        return None;
    }
    // Settled-range fast path (ADR-0004 J4d): a range whose entry word is
    // final is published in the lock-free `range_cache`, so the steady state
    // of a hot loop pays a couple of atomic loads here instead of the mutex +
    // linear scan below (which profiled at ~12% of a hot numeric loop).
    let cache_key = (((start as u64) << 32) | end as u64).wrapping_add(1);
    let mut entry = 0u64;
    for (k, e) in &code.jit.range_cache {
        // Acquire pairs with the publishing store: a visible key implies the
        // entry word (stored before the key) is visible too.
        if k.load(Ordering::Acquire) == cache_key {
            entry = e.load(Ordering::Relaxed);
            break;
        }
    }
    if entry == JIT_ENTRY_BAILOUT {
        return None;
    }
    let f: JitEntryFn = if entry != 0 {
        // Same soundness argument as `try_enter`: 0 -> fn-pointer only.
        unsafe { std::mem::transmute::<usize, JitEntryFn>(entry as usize) }
    } else {
        let st = {
            let mut ranges = code.jit.ranges.lock().unwrap();
            let key = (start as u32, end as u32);
            match ranges.iter().find(|(k, _)| *k == key) {
                Some((_, s)) => s.clone(),
                None => {
                    let s = std::sync::Arc::new(crate::opcode::JitRangeState::default());
                    ranges.push((key, s.clone()));
                    s
                }
            }
        };
        let entry = st.entry.load(Ordering::Acquire);
        if entry == 0 {
            let calls = st.calls.fetch_add(1, Ordering::Relaxed) + 1;
            if calls < jit_threshold() {
                return None;
            }
            match super::vm_jit_compile::compile_range(
                code,
                start,
                end,
                &interp.jit_site_arms(code, start, end),
            ) {
                Some(f) => {
                    st.entry.store(f as usize as u64, Ordering::Release);
                    crate::vm::vm_stats::record_jit_compile();
                    publish_range_entry(code, cache_key, f as usize as u64);
                    f
                }
                None => {
                    st.entry.store(JIT_ENTRY_BAILOUT, Ordering::Release);
                    publish_range_entry(code, cache_key, JIT_ENTRY_BAILOUT);
                    return None;
                }
            }
        } else if entry == JIT_ENTRY_BAILOUT {
            publish_range_entry(code, cache_key, JIT_ENTRY_BAILOUT);
            return None;
        } else {
            publish_range_entry(code, cache_key, entry);
            // Same soundness argument as `try_enter`: 0 -> fn-pointer only.
            unsafe { std::mem::transmute::<usize, JitEntryFn>(entry as usize) }
        }
    };
    Some(enter_settled_range(
        interp,
        code,
        f,
        start,
        compiled_fns,
        entry_poll,
    ))
}

/// The settled entry of the range `[start, end)`, read from the lock-free
/// `range_cache` only: `Some(Ok(f))` once it compiled, `Some(Err(()))` once
/// it settled as a bailout, `None` while it is still cold (or settled but
/// not published). A loop driver resolves its body once with this and then
/// runs each iteration through [`enter_settled_range`], skipping
/// [`try_enter_range`]'s per-call lookup.
// Cost: O(1), a scan of the 4-slot cache.
#[cfg(feature = "jit")]
pub(crate) fn settled_range_entry(
    code: &CompiledCode,
    start: usize,
    end: usize,
) -> Option<Result<JitEntryFn, ()>> {
    use std::sync::atomic::Ordering;
    if !jit_enabled() {
        return Some(Err(()));
    }
    let cache_key = (((start as u64) << 32) | end as u64).wrapping_add(1);
    for (k, e) in &code.jit.range_cache {
        if k.load(Ordering::Acquire) == cache_key {
            return match e.load(Ordering::Relaxed) {
                0 => None,
                JIT_ENTRY_BAILOUT => Some(Err(())),
                // Same soundness argument as `try_enter`: 0 -> fn-pointer only.
                entry => Some(Ok(unsafe {
                    std::mem::transmute::<usize, JitEntryFn>(entry as usize)
                })),
            };
        }
    }
    None
}

/// Run the compiled range entry `f` of `code` (whose range starts at
/// `start`) once: the entry poll, the call, and the status mapped to
/// `run_range`'s outcome shape (see [`try_enter_range`]).
// Cost: O(1) plus the native body.
#[cfg(feature = "jit")]
pub(crate) fn enter_settled_range(
    interp: &mut Interpreter,
    code: &CompiledCode,
    f: JitEntryFn,
    start: usize,
    compiled_fns: &CompiledFns,
    entry_poll: bool,
) -> Result<(), RuntimeError> {
    crate::vm::vm_stats::record_jit_entry();
    // A native body polls only its own backedges, so the enclosing compound
    // loop's per-iteration poll lands here, before each native body run —
    // the same entry poll `run_range_from` takes for an interpreted body
    // (`vm_poll::DispatchPolls`; skipped for a loop's condition/step range).
    let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
    if polls.due(entry_poll) {
        crate::vm::vm_poll::poll_code(
            crate::gc::SafepointKind::Backedge,
            start as u32,
            code,
            interp,
            entry_poll,
        );
    }
    // The native body (and the frames it enters) leaves `current_code` at its
    // own chunk, which may be dropped once this returns; hand the caller's
    // address back so Rust code after the call never reads a dangling frame.
    let caller_code = interp.current_code;
    interp.current_code = code as *const CompiledCode as usize;
    let status = call_native(f, interp, code, compiled_fns, polls);
    interp.current_code = caller_code;
    match status {
        JIT_STATUS_ERR => {
            let e = interp
                .jit_error
                .take()
                .expect("JIT returned error status without a parked error");
            Err(e)
        }
        JIT_STATUS_PANIC => resume_parked_panic(),
        _ => Ok(()),
    }
}

/// Publish a settled range entry (compiled fn pointer or `JIT_ENTRY_BAILOUT`)
/// into the chunk's lock-free `range_cache`. Slot claiming is serialized by
/// taking the `ranges` mutex; the entry word is stored *before* the key is
/// released so a reader that acquires the key always sees the entry. A full
/// cache (more settled ranges than slots) or an already-published key is
/// fine — the range just keeps resolving through the mutex path.
#[cfg(feature = "jit")]
fn publish_range_entry(code: &CompiledCode, cache_key: u64, entry: u64) {
    use std::sync::atomic::Ordering;
    let _guard = code.jit.ranges.lock().unwrap();
    for (k, e) in &code.jit.range_cache {
        let cur = k.load(Ordering::Relaxed);
        if cur == cache_key {
            return; // another thread already published it
        }
        if cur == 0 {
            e.store(entry, Ordering::Relaxed);
            k.store(cache_key, Ordering::Release);
            return;
        }
    }
}

/// JIT-less builds: never enters native code.
#[cfg(not(feature = "jit"))]
#[inline(always)]
pub(crate) fn try_enter(
    _interp: &mut Interpreter,
    _code: &CompiledCode,
    _compiled_fns: &CompiledFns,
    _polls: crate::vm::vm_poll::DispatchPolls,
) -> Option<Result<(), RuntimeError>> {
    None
}
