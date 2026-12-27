//! Installing the fatal-signal handler, and what that handler does before it
//! hands the signal back to whoever owned it.

use std::ffi::c_int;
use std::sync::OnceLock;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

/// The signals a crash report is written for. SIGABRT is included because a
/// Rust double-panic and `std`'s stack-overflow reporter both land there.
pub(super) const FATAL: [c_int; 5] = [
    libc::SIGSEGV,
    libc::SIGBUS,
    libc::SIGILL,
    libc::SIGFPE,
    libc::SIGABRT,
];

/// Alternate signal stack size. Larger than the platform `SIGSTKSZ` (8-16 KiB)
/// because a stack-overflow SIGSEGV leaves no room anywhere else and the
/// symbolized backtrace is stack-hungry.
const ALT_STACK_SIZE: usize = 256 * 1024;

/// Report directory: absolute, with no trailing slash, or `None` to report on
/// stderr only. Resolved at install time because a Raku program may `chdir`
/// before it crashes.
pub(super) static REPORT_DIR: OnceLock<Option<Box<[u8]>>> = OnceLock::new();
/// Pre-rendered `version:`/`cwd:`/`argv:` lines. Reading them needs
/// allocation, which the handler must not do before the report has landed.
pub(super) static PREAMBLE: OnceLock<Box<[u8]>> = OnceLock::new();

/// Previous disposition of each signal in [`FATAL`], so the signal ends up
/// wherever it would have gone without us — in particular `std`'s
/// stack-overflow reporter, which owns SIGSEGV before we do.
struct OldActions([libc::sigaction; FATAL.len()]);
// SAFETY: published once through `OnceLock` before any handler reads it, and
// never mutated afterwards.
unsafe impl Send for OldActions {}
unsafe impl Sync for OldActions {}
static OLD_ACTIONS: OnceLock<OldActions> = OnceLock::new();

/// Selftest only (`MUTSU_CRASH_SELFTEST_STALL_SYMBOLIZE=1`): make the
/// symbolized backtrace hang so the timeout path can be tested. Read at
/// install time because the handler must not touch the environment.
pub(super) static STALL_SYMBOLIZE: AtomicBool = AtomicBool::new(false);

static INSTALLED: AtomicBool = AtomicBool::new(false);
static IN_HANDLER: AtomicBool = AtomicBool::new(false);

/// The lowest address of the program's stack, give or take a frame
/// ([`note_program_stack`]); 0 when unknown.
static PROGRAM_STACK_END: AtomicUsize = AtomicUsize::new(0);

pub(super) fn note_program_stack(size: usize) {
    let here = 0u8;
    let top = std::hint::black_box(&here) as *const u8 as usize;
    PROGRAM_STACK_END.store(top.saturating_sub(size), Ordering::Relaxed);
}

/// Whether a fault at `addr` is the program's stack running out: it grows
/// down into the inaccessible page below it.
pub(super) fn is_stack_overflow(addr: usize) -> bool {
    const NEAR: usize = 64 * 1024;
    let end = PROGRAM_STACK_END.load(Ordering::Relaxed);
    end != 0 && addr.abs_diff(end) <= NEAR
}

pub(super) fn install() {
    if std::env::var("MUTSU_CRASH_REPORT").as_deref() == Ok("0") {
        return;
    }
    // Per-thread: every caller gets its own alternate stack. The main thread's
    // is never given back, so the previous one is dropped on the floor.
    std::mem::forget(install_alt_stack());
    if INSTALLED.swap(true, Ordering::SeqCst) {
        return;
    }
    REPORT_DIR.get_or_init(report_dir);
    PREAMBLE.get_or_init(preamble);
    if std::env::var("MUTSU_CRASH_SELFTEST_STALL_SYMBOLIZE").as_deref() == Ok("1") {
        STALL_SYMBOLIZE.store(true, Ordering::Relaxed);
        super::report::SYMBOLIZE_TIMEOUT_SECS.store(1, Ordering::Relaxed);
    }
    // SAFETY: `sa` is a zeroed sigaction carrying a valid handler, and each
    // `old[i]` is a live, writable `sigaction`.
    let old = unsafe {
        let mut old: [libc::sigaction; FATAL.len()] = std::mem::zeroed();
        let mut sa: libc::sigaction = std::mem::zeroed();
        sa.sa_sigaction = handler as *const () as usize;
        sa.sa_flags = libc::SA_SIGINFO | libc::SA_ONSTACK;
        libc::sigemptyset(&mut sa.sa_mask);
        for (i, &sig) in FATAL.iter().enumerate() {
            libc::sigaction(sig, &sa, &mut old[i]);
        }
        old
    };
    // A crash inside this window falls back to SIG_DFL, which is still the
    // right exit status — only `std`'s stack-overflow message would be lost.
    let _ = OLD_ACTIONS.set(OldActions(old));
}

/// Give the calling thread a large alternate stack, so the handler still has
/// somewhere to run when the fault *is* the stack running out — and, just as
/// importantly, so it has room to run *at all*.
///
/// Rust's runtime already installs an alternate stack on every thread it
/// spawns, but it is `SIGSTKSZ`-sized (8 KiB on glibc/x86-64), sized for
/// `std`'s own guard-page check. Our handler needs more than that (a 4 KiB
/// path buffer, a 2 KiB header buffer and the raw-backtrace frames), so on a
/// thread that keeps `std`'s stack the handler *overflows it and faults again*
/// — silently, since a second fault inside the handler is fatal. That is
/// exactly why a SIGSEGV on a worker thread used to leave no report at all
/// (`todo/deep/procasync-stress-segv.md` §8.2, candidate 2).
///
/// Returns the stack this one replaced, wrapped in a guard: dropping it frees
/// our stack and puts the previous one back, so a short-lived thread does not
/// leak. Leak it with `std::mem::forget` for a thread that lives as long as
/// the process.
#[must_use = "dropping the guard immediately gives the alternate stack back"]
fn install_alt_stack() -> AltStack {
    let mut stack = Vec::<u8>::with_capacity(ALT_STACK_SIZE);
    let ptr = stack.as_mut_ptr();
    // `with_capacity` promises *at least* this many bytes, so the guard has to
    // free the allocation with the capacity that was actually handed out: a
    // `from_raw_parts` pinned to ALT_STACK_SIZE would be a layout mismatch the
    // moment `RawVec` rounds a request up.
    let capacity = stack.capacity();
    std::mem::forget(stack); // owned by the returned guard from here on
    // SAFETY: `ptr` owns ALT_STACK_SIZE bytes, kept alive by the guard.
    let previous = unsafe {
        let ss = libc::stack_t {
            ss_sp: ptr.cast(),
            ss_flags: 0,
            ss_size: ALT_STACK_SIZE,
        };
        let mut old: libc::stack_t = std::mem::zeroed();
        libc::sigaltstack(&ss, &mut old);
        old
    };
    AltStack {
        ptr,
        capacity,
        previous,
    }
}

/// Owns one thread's alternate signal stack; see [`install_alt_stack`].
pub struct AltStack {
    ptr: *mut u8,
    capacity: usize,
    previous: libc::stack_t,
}

impl Drop for AltStack {
    fn drop(&mut self) {
        // Restore first, so nothing is running on the memory we free next.
        // A thread only reaches here on its own normal exit, never from inside
        // the handler.
        // SAFETY: `previous` is what `sigaltstack` handed back at install
        // time, and `ptr` is the allocation made there.
        unsafe {
            libc::sigaltstack(&self.previous, std::ptr::null_mut());
            drop(Vec::from_raw_parts(self.ptr, 0, self.capacity));
        }
    }
}

/// Give the calling thread its own alternate signal stack for as long as the
/// guard lives. Unlike [`install`] this installs no handler — the disposition
/// is process-wide and already set by the main thread — so it is exactly the
/// per-thread half, and cheap enough to run on every worker mutsu spawns.
pub(super) fn install_thread_alt_stack() -> Option<AltStack> {
    if std::env::var("MUTSU_CRASH_REPORT").as_deref() == Ok("0") {
        return None;
    }
    Some(install_alt_stack())
}

/// The report directory: `$MUTSU_CRASH_DIR` made absolute, or `None` when it
/// is unset or empty, in which case the report goes to stderr only.
///
/// There is deliberately no default directory. A default resolved against the
/// working directory (the old `tmp/crash`) made the shipped binary litter a
/// `tmp/crash/<pid>.txt` — carrying the argv, so possibly `-e` program text —
/// into whatever directory a user happened to run it from (#11219). Harnesses
/// that collect reports (CI, `scripts/report-crash-reports.sh`) export an
/// absolute `MUTSU_CRASH_DIR`.
fn report_dir() -> Option<Box<[u8]>> {
    resolve_report_dir(std::env::var_os("MUTSU_CRASH_DIR"))
}

fn resolve_report_dir(var: Option<std::ffi::OsString>) -> Option<Box<[u8]>> {
    let dir = std::path::PathBuf::from(var.filter(|v| !v.is_empty())?);
    let abs = if dir.is_absolute() {
        dir
    } else {
        // Resolved now, against the startup cwd, because a Raku program may
        // `chdir` before it crashes. No cwd means no sensible place: stderr.
        std::env::current_dir().ok()?.join(dir)
    };
    let mut bytes = std::os::unix::ffi::OsStrExt::as_bytes(abs.as_os_str()).to_vec();
    while bytes.len() > 1 && bytes.last() == Some(&b'/') {
        bytes.pop();
    }
    Some(bytes.into_boxed_slice())
}

fn preamble() -> Box<[u8]> {
    let mut out = Vec::new();
    out.extend_from_slice(b"version: ");
    out.extend_from_slice(env!("CARGO_PKG_VERSION").as_bytes());
    out.push(b'\n');
    out.extend_from_slice(b"cwd: ");
    if let Ok(cwd) = std::env::current_dir() {
        out.extend_from_slice(std::os::unix::ffi::OsStrExt::as_bytes(cwd.as_os_str()));
    }
    out.push(b'\n');
    // argv is half the point of the report: it is what distinguishes the
    // interpreter running the `.t` file from a subprocess `is_run` spawned.
    out.extend_from_slice(b"argv:");
    for arg in std::env::args_os() {
        out.push(b' ');
        out.extend_from_slice(std::os::unix::ffi::OsStrExt::as_bytes(arg.as_os_str()));
    }
    out.push(b'\n');
    out.into_boxed_slice()
}

extern "C" fn handler(sig: c_int, info: *mut libc::siginfo_t, ctx: *mut libc::c_void) {
    // Exactly one report per process. A fault *inside* the handler must not
    // loop, and a second thread faulting concurrently must not interleave its
    // writes into the same file — both go straight to the hand-off so the
    // process still dies with the right status. (A second thread's hand-off
    // can kill the process while the first is still writing; that costs at
    // most the tail of the report, which is why the fields that matter are
    // written first.)
    if !IN_HANDLER.swap(true, Ordering::SeqCst) {
        // SAFETY: `info` and `ctx` are the kernel-supplied siginfo and
        // ucontext for `sig` (the handler is installed with SA_SIGINFO).
        unsafe { super::report::write_report(sig, info, ctx) };
    }
    // SAFETY: `info` is the kernel-supplied siginfo for `sig`.
    hand_off(sig, unsafe { super::report::si_code(info) });
}

/// Put the previous disposition back and let the signal through, so the exit
/// status, `std`'s stack-overflow message and core-dump behaviour are all
/// unchanged by our presence.
///
/// For a genuine hardware fault (`si_code > 0`) that means *returning*: the
/// faulting instruction re-executes and faults again, and the restored handler
/// then sees the true `si_addr`. Re-raising instead would hand it an
/// `SI_TKILL` siginfo with a null address, which is exactly what makes `std`'s
/// guard-page check miss a stack overflow and swallow its "has overflowed its
/// stack" message. A signal that was *sent* to us (`kill`, `raise`, `abort`)
/// has no instruction to re-execute, so that one really does have to be
/// re-raised.
fn hand_off(sig: c_int, si_code: c_int) {
    // SAFETY: restoring a sigaction we saved, then unblocking and raising the
    // very signal we are handling.
    unsafe {
        match (OLD_ACTIONS.get(), FATAL.iter().position(|&s| s == sig)) {
            (Some(old), Some(i)) => {
                libc::sigaction(sig, &old.0[i], std::ptr::null_mut());
            }
            _ => {
                libc::signal(sig, libc::SIG_DFL);
            }
        }
        if si_code > 0 {
            return;
        }
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&mut set);
        libc::sigaddset(&mut set, sig);
        libc::pthread_sigmask(libc::SIG_UNBLOCK, &set, std::ptr::null_mut());
        libc::raise(sig);
    }
}

pub(super) fn selftest_if_requested() {
    match std::env::var("MUTSU_CRASH_SELFTEST").as_deref() {
        Ok("segv") => crash_segv(),
        Ok("abort") => std::process::abort(),
        // A call through a function pointer into non-executable heap memory:
        // the shape of #16811, where only the return address at `[sp]` (or
        // `lr`) can name the caller.
        Ok("jump") => crash_jump(),
        Ok("overflow") => {
            std::hint::black_box(crash_overflow(1));
        }
        // The same two faults, but on a worker spawned exactly the way a
        // `start` block or a Supply tap is. That is the half the mechanism
        // silently lacked: the handler is process-wide, so it *ran* on such a
        // thread, then overflowed `std`'s 8 KiB alternate stack and died
        // without writing anything. Faulting here goes through the real
        // `spawn_user_thread` path, so the test proves the production spawn
        // installs the stack — not merely that a stack can be installed.
        Ok("segv-thread") => {
            let _ =
                crate::runtime::builtins_system::spawn_user_thread("selftest", crash_segv).join();
        }
        Ok("abort-thread") => {
            let _ = crate::runtime::builtins_system::spawn_user_thread("selftest", || {
                std::process::abort()
            })
            .join();
        }
        _ => {}
    }
}

/// Recurse past the end of the stack, past every guard of the interpreter.
#[inline(never)]
fn crash_overflow(depth: usize) -> usize {
    let pad = [depth; 2048];
    if depth == 0 {
        return 0;
    }
    crash_overflow(std::hint::black_box(depth + 1)) + std::hint::black_box(&pad)[0]
}

/// Call into a heap buffer, which is mapped without execute permission, so
/// the fault's `pc` is the heap address and the caller is only on the stack.
#[inline(never)]
fn crash_jump() {
    let code: &'static mut [u8] = Box::leak(vec![0xc3u8; 64].into_boxed_slice());
    // SAFETY: none -- deliberately calling a non-executable address so the
    // process faults; the selftest exists to produce exactly this crash.
    let f: extern "C" fn() = unsafe { std::mem::transmute(code.as_mut_ptr()) };
    f();
}

/// A real fault, so the report's `si_addr` is a real fault address.
fn crash_segv() {
    // SAFETY: none — deliberately dereferencing null.
    unsafe { std::ptr::null_mut::<u8>().write_volatile(1) };
}

#[cfg(test)]
mod tests {
    use super::resolve_report_dir;
    use std::ffi::OsString;

    #[test]
    fn no_report_dir_by_default() {
        // Unset or empty: stderr only, never a directory under the cwd.
        assert_eq!(resolve_report_dir(None), None);
        assert_eq!(resolve_report_dir(Some(OsString::new())), None);
    }

    #[test]
    fn an_absolute_report_dir_is_kept_without_trailing_slashes() {
        assert_eq!(
            resolve_report_dir(Some(OsString::from("/var/crash//"))).as_deref(),
            Some(&b"/var/crash"[..])
        );
    }

    #[test]
    fn a_relative_report_dir_is_resolved_against_the_cwd() {
        let cwd = std::env::current_dir().unwrap();
        let want = cwd.join("reports");
        assert_eq!(
            resolve_report_dir(Some(OsString::from("reports"))).as_deref(),
            Some(std::os::unix::ffi::OsStrExt::as_bytes(want.as_os_str()))
        );
    }
}
