//! Crash reports for fatal signals.
//!
//! When mutsu dies of SIGSEGV (or another fatal signal) all a CI log shows is
//! `Wstat: 11 (Signal: SEGV)`, which leaves the two basic questions unanswered:
//! *which* process faulted — the interpreter running the `.t` file, or a
//! subprocess it spawned — and *where*. A crash rare enough that it appears
//! once in several dozen CI runs has to yield its evidence the one time it
//! fires; there is no second chance to attach a debugger.
//!
//! [`install`] therefore registers a handler for the fatal signals that writes
//! a per-process report and then lets the signal through, so the wait status
//! and any core-dump behaviour are exactly what they are today.
//!
//! Besides the backtraces the report carries the faulting thread's registers,
//! the first stack words at `sp` and the `/proc/self/maps` lines those
//! addresses fall in (`context.rs`). A call through a bad function pointer
//! leaves `pc` at the bad address, where no unwinder can start; the caller is
//! then only in `[sp]` (x86-64) or `lr` (aarch64). Resolve such an address
//! offline as `addr - map_start + map_offset` against the mapped file.
//!
//! By default the report goes to **stderr** and no file is written: the
//! shipped binary must not drop files into whatever directory a user runs it
//! from (#11219). When `MUTSU_CRASH_DIR` is set, the report goes to a fresh
//! `$MUTSU_CRASH_DIR/<pid>.txt` instead (`<pid>-<n>.txt` if that name is
//! taken; directory 0700, file 0600, `O_EXCL|O_NOFOLLOW`) and stderr gets one
//! line naming that path.
//!
//! # Cost
//!
//! A handful of syscalls plus a small allocation at startup, and nothing at all
//! until a crash. In particular `$MUTSU_CRASH_DIR` is **not** created at
//! startup — it is created from inside the handler — so an ordinary run leaves
//! no trace even there.
//!
//! # Limitations
//!
//! The handler is only partly async-signal-safe, deliberately. Everything down
//! to and including the raw backtrace uses nothing but `write`/`mkdir`/`open`
//! and a fixed stack buffer, so it lands even if the fault happened inside the
//! allocator. The *symbolized* backtrace at the end calls
//! [`std::backtrace::Backtrace::force_capture`], which allocates and takes
//! locks; it is guarded by an `alarm(10)` so a wedged handler still dies, and
//! it is written last so a deadlock there cannot cost us the parts that matter.
//! Symbolication quality is poor in the release build on purpose —
//! `[profile.release]` sets `debug = false` — but the raw frame addresses can
//! still be resolved offline with `addr2line -f -e target/release/mutsu`.
//!
//! The *alternate signal stack* is per-thread, and it is not optional: the
//! handler needs more room than the 8 KiB `SIGSTKSZ` stack `std` gives every
//! thread it spawns, so on a thread that keeps `std`'s it overflows and faults
//! a second time — fatally and silently. Every thread mutsu spawns therefore
//! takes `install_thread_alt_stack` in
//! `builtins_system::spawn_registered_thread`. A thread mutsu does *not* spawn
//! (a dependency's own worker) still gets no report; there is no portable hook
//! for that, and mutsu has no such threads today.
//!
//! A relative `MUTSU_CRASH_DIR` is resolved against the process's **startup**
//! working directory, so a later `chdir` cannot move it — but a process that
//! *starts* elsewhere (a subprocess spawned with `:cwd`, or one inheriting a
//! parent's `chdir`) resolves it under that directory instead. A harness that
//! collects reports from one place must therefore export an absolute
//! `MUTSU_CRASH_DIR`, which every descendant inherits; CI does exactly that.
//!
//! This is instrumentation, not a fix: it buys nothing until the next crash,
//! and then it buys an answer instead of another dead end.

#[cfg(all(unix, feature = "native"))]
mod context;
#[cfg(all(unix, feature = "native"))]
mod handler;
#[cfg(all(unix, feature = "native"))]
mod report;

/// Install the fatal-signal handler and an alternate signal stack for the
/// calling thread.
///
/// Idempotent for the process-wide part; the alternate stack is per-thread and
/// this entry point never gives it back, so call it only from a thread that
/// lives as long as the process. Worker threads take
/// `install_thread_alt_stack` instead, whose guard frees the stack on exit.
///
/// Disabled entirely by `MUTSU_CRASH_REPORT=0`. Reports are written to stderr,
/// or to a file under `$MUTSU_CRASH_DIR` when that is set.
pub fn install() {
    #[cfg(all(unix, feature = "native"))]
    handler::install();
}

/// Give the calling thread the larger alternate signal stack the handler needs,
/// for as long as the returned guard lives.
///
/// The signal *disposition* is process-wide and [`install`] has already set it,
/// so a worker thread needs only this half. It is not optional: Rust gives every
/// thread it spawns an 8 KiB `SIGSTKSZ` alternate stack, which the handler
/// overflows — faulting a second time, fatally and silently, so the crash that
/// most needs a report is the one that leaves none. Every thread mutsu spawns
/// takes this guard in `builtins_system::spawn_registered_thread`.
///
/// Dropping the guard restores the previous alternate stack and frees ours, so
/// a finished worker leaves nothing behind.
#[cfg(all(unix, feature = "native"))]
pub(crate) fn install_thread_alt_stack() -> Option<handler::AltStack> {
    handler::install_thread_alt_stack()
}

/// No-op stand-in for the builds with no signal handling (wasm, non-unix).
///
/// Returns `Option<()>` rather than `()` so the caller's `let _alt_stack = ...`
/// guard binding reads the same on every platform (a unit binding is a lint).
#[cfg(not(all(unix, feature = "native")))]
pub(crate) fn install_thread_alt_stack() -> Option<()> {
    None
}

/// Remember that the calling thread runs the program on a stack of `size`
/// bytes that starts here, so that the report of a fault just below it says
/// that the stack ran out. `std` knows only the stacks it made itself.
#[cfg(all(feature = "native", not(target_arch = "wasm32")))]
pub(crate) fn note_program_stack(size: usize) {
    #[cfg(unix)]
    handler::note_program_stack(size);
    #[cfg(not(unix))]
    let _ = size;
}

/// Deliberately crash when `MUTSU_CRASH_SELFTEST` asks for it, so the report
/// pipeline itself can be tested end to end (`tests/crash_report.rs`).
///
/// `segv` dereferences a null pointer (a real fault, with a real `si_addr`),
/// `abort` calls `abort()`. The `-thread` variants do the same thing on a
/// worker spawned exactly the way `start` blocks and Supply taps are, which is
/// what pins the per-thread half of the mechanism. `overflow` runs out of stack.
pub fn selftest_if_requested() {
    #[cfg(all(unix, feature = "native"))]
    handler::selftest_if_requested();
}
