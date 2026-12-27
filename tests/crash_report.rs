//! End-to-end coverage for the fatal-signal crash report (`src/crash_report.rs`).
//!
//! The point of the feature is that the *one* time a rare SIGSEGV fires on CI
//! it leaves evidence behind, so the pipeline has to be exercised for real: the
//! binary is made to fault via `MUTSU_CRASH_SELFTEST`, and these tests assert
//! both halves of the contract — a report file naming the signal, fault
//! address, pid and argv, and a wait status unchanged from what the crash would
//! have produced on its own.

#![cfg(unix)]

use std::os::unix::process::ExitStatusExt;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Run mutsu with the selftest crash requested, reporting into a private
/// directory. Returns (terminating signal, report directory).
fn run_crashing(selftest: &str, name: &str, extra_env: &[(&str, &str)]) -> (Option<i32>, PathBuf) {
    let dir =
        std::env::temp_dir().join(format!("mutsu-crash-test-{}-{}", name, std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_mutsu"));
    // The sentinel argument proves the report's argv line identifies *this*
    // process, which is the question a bare `Wstat: 11` cannot answer.
    cmd.args(["-e", "say 'sentinel-marker'"]);
    cmd.env("MUTSU_CRASH_SELFTEST", selftest);
    cmd.env("MUTSU_CRASH_DIR", &dir);
    for (k, v) in extra_env {
        cmd.env(k, v);
    }
    let status = cmd.output().expect("failed to spawn mutsu").status;
    (status.signal(), dir)
}

/// The single report the run left behind.
fn read_report(dir: &Path) -> String {
    let mut entries: Vec<PathBuf> = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("no crash report directory {}: {e}", dir.display()))
        .map(|e| e.expect("readdir").path())
        .collect();
    assert_eq!(entries.len(), 1, "expected one report, got {entries:?}");
    std::fs::read_to_string(entries.pop().unwrap()).expect("failed to read crash report")
}

fn field<'a>(report: &'a str, key: &str) -> &'a str {
    report
        .lines()
        .find_map(|l| l.strip_prefix(key))
        .unwrap_or_else(|| panic!("no {key:?} line in report:\n{report}"))
        .trim()
}

#[test]
fn segv_writes_a_report_and_keeps_the_wait_status() {
    let (signal, dir) = run_crashing("segv", "segv", &[]);
    assert_eq!(
        signal,
        Some(libc::SIGSEGV),
        "process must still die of SIGSEGV"
    );

    let report = read_report(&dir);
    assert_eq!(field(&report, "signal:"), "11 (SIGSEGV)");
    // The selftest dereferences null, so this distinguishes a null deref from
    // a garbage pointer exactly as it must for a real crash.
    assert_eq!(field(&report, "fault-addr:"), "0x0000000000000000");

    // pid must name the process that actually faulted, and the file is named
    // after it.
    let pid = field(&report, "pid:");
    assert!(
        dir.join(format!("{pid}.txt")).exists(),
        "report file should be named after the pid, got {pid}"
    );
    assert_ne!(field(&report, "ppid:"), pid);

    // argv is what answers "which process was this?" — the parent running the
    // .t file, or a subprocess it spawned.
    assert!(
        field(&report, "argv:").contains("sentinel-marker"),
        "argv line should carry this process's arguments:\n{report}"
    );
    assert!(!field(&report, "thread:").is_empty());
    assert!(field(&report, "version:").starts_with(char::is_numeric));
    assert!(report.contains("--- backtrace (raw) ---"));

    let _ = std::fs::remove_dir_all(&dir);
}

/// A call through a bad function pointer (#16811: a pool thread inside
/// `ffi_call` jumped to a heap address) leaves `pc` at the bad address, where
/// no unwinder can start. The report must still name the caller: the return
/// address the call left at `[sp]` (x86-64) or in `lr` (aarch64), and the
/// mapping it falls in.
#[cfg(all(
    target_os = "linux",
    target_env = "gnu",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
#[test]
fn a_jump_to_a_bad_address_reports_registers_and_the_caller() {
    let (signal, dir) = run_crashing("jump", "jump", &[]);
    assert_eq!(signal, Some(libc::SIGSEGV));
    let report = read_report(&dir);
    let fault = field(&report, "fault-addr:").to_string();
    let pc_key = if cfg!(target_arch = "x86_64") {
        "rip:"
    } else {
        "pc:"
    };
    // The faulting pc is the heap address that was called.
    assert_eq!(
        field(&report, pc_key),
        fault,
        "pc is the bad target:\n{report}"
    );
    assert!(report.contains("--- stack (from sp) ---"), "{report}");
    assert!(field(&report, "[sp+0]:").starts_with("0x"), "{report}");
    // Among the mappings listed for pc, lr and the stack words is the mutsu
    // binary itself: the caller (`crash_jump`) is in it.
    let maps = report
        .split("--- mappings of pc, lr and the stack words ---\n")
        .nth(1)
        .unwrap_or_else(|| panic!("no mappings section:\n{report}"));
    let maps = maps.split("--- backtrace").next().unwrap_or("");
    let exe = std::fs::canonicalize(env!("CARGO_BIN_EXE_mutsu")).unwrap();
    assert!(
        maps.lines().any(|l| l.ends_with(exe.to_str().unwrap())
            && l.split_whitespace().nth(1).is_some_and(|p| p.contains('x'))),
        "the caller's executable mapping is listed:\n{report}"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn abort_is_reported_too() {
    let (signal, dir) = run_crashing("abort", "abort", &[]);
    assert_eq!(signal, Some(libc::SIGABRT));
    let report = read_report(&dir);
    assert_eq!(field(&report, "signal:"), "6 (SIGABRT)");
    // `abort()` sends the signal, so there is no fault address to report and
    // the siginfo union holds the sender's pid instead — say so rather than
    // printing it as if it were an address.
    assert_eq!(
        field(&report, "fault-addr:"),
        "n/a (signal was sent, not a fault)"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// A symbolized backtrace that outlives its alarm (a debug binary on a loaded
/// box took over 10s) must still leave the crash's own signal as the wait
/// status, not SIGALRM's, with everything before the backtrace on disk.
#[test]
fn a_symbolize_timeout_keeps_the_crash_signal() {
    let (signal, dir) = run_crashing(
        "segv-thread",
        "segv-stall",
        &[("MUTSU_CRASH_SELFTEST_STALL_SYMBOLIZE", "1")],
    );
    assert_eq!(signal, Some(libc::SIGSEGV));
    let report = read_report(&dir);
    assert_eq!(field(&report, "signal:"), "11 (SIGSEGV)");
    assert!(report.contains("--- backtrace (raw) ---"));
    let _ = std::fs::remove_dir_all(&dir);
}

/// The half that used to be missing: a fatal signal on a *worker* thread.
///
/// The handler's disposition is process-wide, so it always ran on such a
/// thread — and then overflowed the 8 KiB `SIGSTKSZ` alternate stack `std`
/// installs, faulting a second time and dying with nothing written. Three CI
/// recurrences of `roast/integration/advent2014-day05.t` each cost a red run
/// and yielded no backtrace for exactly this reason
/// (`todo/deep/procasync-stress-segv.md` §8.2).
///
/// The selftest faults on a thread spawned through the production
/// `spawn_user_thread` path, so this asserts the real spawn installs the
/// larger stack, not merely that one can be installed.
#[test]
fn a_segv_on_a_worker_thread_is_reported() {
    let (signal, dir) = run_crashing("segv-thread", "segv-thread", &[]);
    assert_eq!(signal, Some(libc::SIGSEGV));

    let report = read_report(&dir);
    assert_eq!(field(&report, "signal:"), "11 (SIGSEGV)");
    assert_eq!(field(&report, "fault-addr:"), "0x0000000000000000");
    // The `thread:` field is what makes a worker crash actionable at all: it
    // says which subsystem died. It must NOT be the main thread here.
    assert_eq!(field(&report, "thread:"), "selftest");
    // ... and the tid must be the worker's, not the process's.
    assert_ne!(field(&report, "tid:"), field(&report, "pid:"));
    assert!(report.contains("--- backtrace (raw) ---"));

    let _ = std::fs::remove_dir_all(&dir);
}

/// The sent-signal counterpart, so both hand-off paths (`si_code > 0` returns
/// and re-faults; `si_code <= 0` re-raises) are covered off the main thread.
#[test]
fn an_abort_on_a_worker_thread_is_reported() {
    let (signal, dir) = run_crashing("abort-thread", "abort-thread", &[]);
    assert_eq!(signal, Some(libc::SIGABRT));
    let report = read_report(&dir);
    assert_eq!(field(&report, "signal:"), "6 (SIGABRT)");
    assert_eq!(field(&report, "thread:"), "selftest");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn reporting_can_be_switched_off() {
    let (signal, dir) = run_crashing("segv", "off", &[("MUTSU_CRASH_REPORT", "0")]);
    // The crash itself must be completely unaffected by the opt-out.
    assert_eq!(signal, Some(libc::SIGSEGV));
    assert!(
        !dir.exists(),
        "MUTSU_CRASH_REPORT=0 must not even create the report directory"
    );
}

/// A process that starts in some other directory must still report into an
/// absolute `MUTSU_CRASH_DIR`.
///
/// This is the property CI depends on. A relative `MUTSU_CRASH_DIR` is
/// resolved against each process's startup working directory, so a subprocess
/// spawned with `:cwd` — or one inheriting a parent's `chdir` — would otherwise
/// drop its report somewhere the collection step never looks, and the crash of
/// a subprocess is exactly the case this whole feature exists to attribute.
#[test]
fn an_absolute_report_dir_survives_a_different_working_directory() {
    let base = std::env::temp_dir().join(format!("mutsu-crash-test-cwd-{}", std::process::id()));
    let elsewhere = base.join("elsewhere");
    let reports = base.join("reports");
    let _ = std::fs::remove_dir_all(&base);
    std::fs::create_dir_all(&elsewhere).expect("failed to create working directory");

    let status = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", "say 'sentinel-marker'"])
        .current_dir(&elsewhere)
        .env("MUTSU_CRASH_SELFTEST", "segv")
        .env("MUTSU_CRASH_DIR", &reports)
        .output()
        .expect("failed to spawn mutsu")
        .status;
    assert_eq!(status.signal(), Some(libc::SIGSEGV));

    let report = read_report(&reports);
    assert_eq!(field(&report, "signal:"), "11 (SIGSEGV)");
    // cwd is recorded too, so a report found here still says where it ran.
    assert!(
        field(&report, "cwd:").contains("elsewhere"),
        "cwd line should record the process's own working directory:\n{report}"
    );
    assert!(
        !elsewhere.join("tmp").exists(),
        "an absolute MUTSU_CRASH_DIR must not also write under the cwd"
    );

    let _ = std::fs::remove_dir_all(&base);
}

/// An ordinary, non-crashing run must leave no trace: the report directory is
/// created from inside the handler, never at startup.
#[test]
fn a_clean_run_creates_no_report_directory() {
    let dir = std::env::temp_dir().join(format!("mutsu-crash-test-clean-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    let out = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", "say 42"])
        .env("MUTSU_CRASH_DIR", &dir)
        .output()
        .expect("failed to spawn mutsu");
    assert!(out.status.success());
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "42");
    assert!(
        !dir.exists(),
        "a clean run must not create {}",
        dir.display()
    );
}

/// Without `MUTSU_CRASH_DIR` the report goes to stderr and *nothing* is written
/// anywhere: the shipped binary used to drop `tmp/crash/<pid>.txt` into
/// whatever directory a user ran it from (#11219).
#[test]
fn by_default_the_report_goes_to_stderr_and_no_file_is_written() {
    let cwd = std::env::temp_dir().join(format!("mutsu-crash-test-default-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&cwd);
    std::fs::create_dir_all(&cwd).expect("failed to create working directory");

    let out = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", "say 'sentinel-marker'"])
        .current_dir(&cwd)
        .env("MUTSU_CRASH_SELFTEST", "segv")
        .env_remove("MUTSU_CRASH_DIR")
        .output()
        .expect("failed to spawn mutsu");
    assert_eq!(out.status.signal(), Some(libc::SIGSEGV));

    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(field(&stderr, "signal:"), "11 (SIGSEGV)");
    assert!(
        field(&stderr, "argv:").contains("sentinel-marker"),
        "stderr should carry the report:\n{stderr}"
    );
    assert!(stderr.contains("--- backtrace (raw) ---"));
    let left: Vec<_> = std::fs::read_dir(&cwd)
        .expect("readdir")
        .map(|e| e.expect("readdir").path())
        .collect();
    assert!(
        left.is_empty(),
        "a crash must leave nothing in the cwd: {left:?}"
    );

    let _ = std::fs::remove_dir_all(&cwd);
}

/// With `MUTSU_CRASH_DIR` the report is a private file, and stderr says where.
#[test]
fn a_report_file_is_private_and_announced_on_stderr() {
    use std::os::unix::fs::PermissionsExt;
    let dir = std::env::temp_dir().join(format!("mutsu-crash-test-private-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    let out = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", "say 'sentinel-marker'"])
        .env("MUTSU_CRASH_SELFTEST", "segv")
        .env("MUTSU_CRASH_DIR", &dir)
        .output()
        .expect("failed to spawn mutsu");
    assert_eq!(out.status.signal(), Some(libc::SIGSEGV));

    let report = read_report(&dir);
    let file = dir.join(format!("{}.txt", field(&report, "pid:")));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains(&format!("crash report: {}", file.display())),
        "stderr should name the report file:\n{stderr}"
    );
    assert!(
        !stderr.contains("--- backtrace (raw) ---"),
        "the report itself belongs in the file, not on stderr:\n{stderr}"
    );
    let mode = |p: &Path| std::fs::metadata(p).unwrap().permissions().mode() & 0o777;
    assert_eq!(mode(&file), 0o600);
    assert_eq!(mode(&dir), 0o700);

    let _ = std::fs::remove_dir_all(&dir);
}

/// The program runs on a stack that `std` did not make, so only the report can
/// say that a fault was that stack running out.
#[test]
fn a_stack_overflow_is_named() {
    let (signal, dir) = run_crashing("overflow", "overflow", &[]);
    assert_eq!(signal, Some(libc::SIGSEGV));

    let report = read_report(&dir);
    let fault = field(&report, "fault-addr:");
    assert!(
        fault.ends_with("(the program's stack overflowed)"),
        "{fault}"
    );
    assert_eq!(field(&report, "tid:"), field(&report, "pid:"));

    let _ = std::fs::remove_dir_all(&dir);
}
