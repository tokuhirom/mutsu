//! The C ABI of mutsu (ADR-20336): `include/mutsu.h` is the contract, and
//! this crate implements it on top of [`mutsu::embed`] and nothing else.
//!
//! Every exported function catches panics (`guard` / `guard_interp`), so a
//! bug in mutsu never unwinds into the host; a panic during a call poisons
//! that interpreter. Values cross as owned copies ([`MutsuValue`]).
//!
//! With `MutsuConfig.stack_size` set, the interpreter lives on a thread of
//! its own ([`Worker`]). A call sends it a job and waits, delivering the
//! job's output to the host's callback on the host's own thread as it
//! arrives.

#![allow(clippy::missing_safety_doc)] // mutsu.h documents every contract.

use std::ffi::{CStr, CString, c_char, c_int, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::mpsc::{Receiver, Sender, channel};
use std::sync::{Arc, Mutex, MutexGuard};

use mutsu::embed::{Error, ErrorKind, Raku, RakuValue};

/// `MUTSU_ABI_VERSION` of `mutsu.h`.
pub const MUTSU_ABI_VERSION: u32 = 1;

pub const MUTSU_OK: c_int = 0;
pub const MUTSU_ERROR: c_int = 1;
pub const MUTSU_FATAL: c_int = 2;

const ERROR_NONE: c_int = 0;
const ERROR_COMPILE: c_int = 1;
const ERROR_RUNTIME: c_int = 2;
const ERROR_FATAL: c_int = 3;

/// The host's output function (`MutsuOutputFn`).
pub type MutsuOutputFn = Option<
    unsafe extern "C" fn(text: *const c_char, len: usize, is_err: c_int, userdata: *mut c_void),
>;

/// `MutsuConfig` of `mutsu.h`. Read field by field, only as far as `size`
/// reaches ([`config_field`]).
#[repr(C)]
pub struct MutsuConfig {
    pub size: u32,
    pub stack_size: usize,
    pub lib_paths: *const *const c_char,
    pub bundle_dir: *const c_char,
    pub precompile_modules: c_int,
    pub args: *const *const c_char,
    pub program_name: *const c_char,
}

// ---------------------------------------------------------------------------
// Output

/// Where output goes: the host's function, or the per-call buffers that
/// `mutsu_last_stdout` / `mutsu_last_stderr` read.
#[derive(Default)]
struct OutState {
    callback: Option<HostCallback>,
    stdout: Vec<u8>,
    stderr: Vec<u8>,
}

#[derive(Clone, Copy)]
struct HostCallback {
    func: unsafe extern "C" fn(*const c_char, usize, c_int, *mut c_void),
    userdata: *mut c_void,
}

// SAFETY: the callback and its userdata are only ever called on the thread
// that is inside a call into this interpreter (mutsu.h: one thread at a
// time). They are moved, never shared concurrently.
unsafe impl Send for HostCallback {}

type Shared = Arc<Mutex<OutState>>;

fn lock(shared: &Shared) -> MutexGuard<'_, OutState> {
    shared.lock().unwrap_or_else(|e| e.into_inner())
}

/// Hand `text` to the host's function, or buffer it.
fn deliver(shared: &Shared, text: &str, is_err: bool) {
    let callback = {
        let mut state = lock(shared);
        match state.callback {
            Some(callback) => callback,
            None => {
                let buf = if is_err {
                    &mut state.stderr
                } else {
                    &mut state.stdout
                };
                buf.extend_from_slice(text.as_bytes());
                return;
            }
        }
    };
    // The lock is released: the host may call back into mutsu_last_* .
    // SAFETY: the host gave us this function and promised it is callable
    // with these arguments (mutsu.h, MutsuOutputFn).
    unsafe {
        (callback.func)(
            text.as_ptr().cast(),
            text.len(),
            c_int::from(is_err),
            callback.userdata,
        )
    };
}

// ---------------------------------------------------------------------------
// The interpreter, here or on its own thread

type Job = Box<dyn FnOnce(&mut Raku) + Send>;

enum Event {
    Output(String, bool),
    Done,
}

/// An interpreter on a thread with the stack the host asked for.
struct Worker {
    jobs: Option<Sender<Job>>,
    events: Receiver<Event>,
    thread: Option<std::thread::JoinHandle<()>>,
}

impl Worker {
    /// Build the interpreter on a new thread with `stack` bytes of stack.
    fn start(builder: mutsu::embed::RakuBuilder, stack: usize) -> Option<Self> {
        let (jobs_tx, jobs_rx) = channel::<Job>();
        let (events_tx, events_rx) = channel::<Event>();
        let (ready_tx, ready_rx) = channel::<bool>();
        let thread = std::thread::Builder::new()
            .name("mutsu".into())
            .stack_size(stack)
            .spawn(move || {
                let output = events_tx.clone();
                let built = catch_unwind(AssertUnwindSafe(|| {
                    builder
                        .thread_stack_size(stack)
                        .output(move |text, is_err| {
                            let _ = output.send(Event::Output(text.to_string(), is_err));
                        })
                        .build()
                }));
                let Ok(mut raku) = built else {
                    let _ = ready_tx.send(false);
                    return;
                };
                let _ = ready_tx.send(true);
                while let Ok(job) = jobs_rx.recv() {
                    // A panicking job drops its reply sender, which the caller
                    // sees; the thread then stops serving the poisoned
                    // interpreter.
                    let ok = catch_unwind(AssertUnwindSafe(|| job(&mut raku))).is_ok();
                    let _ = events_tx.send(Event::Done);
                    if !ok {
                        return;
                    }
                }
            })
            .ok()?;
        if ready_rx.recv() != Ok(true) {
            let _ = thread.join();
            return None;
        }
        Some(Worker {
            jobs: Some(jobs_tx),
            events: events_rx,
            thread: Some(thread),
        })
    }

    /// Run `f` on the worker, delivering its output as it comes. `None` when
    /// the worker panicked or is gone.
    fn run<R: Send + 'static>(
        &mut self,
        shared: &Shared,
        f: impl FnOnce(&mut Raku) -> R + Send + 'static,
    ) -> Option<R> {
        let (reply_tx, reply_rx) = channel::<R>();
        let job: Job = Box::new(move |raku| {
            let _ = reply_tx.send(f(raku));
        });
        self.jobs.as_ref()?.send(job).ok()?;
        loop {
            match self.events.recv() {
                Ok(Event::Output(text, is_err)) => deliver(shared, &text, is_err),
                Ok(Event::Done) => break,
                Err(_) => return None,
            }
        }
        reply_rx.recv().ok()
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        self.jobs.take();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

enum Engine {
    Here(Box<Raku>),
    Thread(Worker),
}

/// The last call's error, as C strings.
struct LastError {
    kind: c_int,
    message: CString,
    type_name: Option<CString>,
    line: c_int,
    column: c_int,
}

/// `MutsuInterp` of `mutsu.h`.
pub struct MutsuInterp {
    engine: Engine,
    shared: Shared,
    poisoned: bool,
    last_error: Option<LastError>,
}

impl MutsuInterp {
    /// Run `f` on the interpreter. `None` when it panicked (the interpreter is
    /// poisoned from then on).
    fn with<R: Send + 'static>(
        &mut self,
        f: impl FnOnce(&mut Raku) -> R + Send + 'static,
    ) -> Option<R> {
        let result = match &mut self.engine {
            Engine::Here(raku) => catch_unwind(AssertUnwindSafe(|| f(raku))).ok(),
            Engine::Thread(worker) => worker.run(&self.shared, f),
        };
        if result.is_none() {
            self.poisoned = true;
        }
        result
    }

    /// Start a call: clear the last call's error and collected output.
    fn begin(&mut self) {
        self.last_error = None;
        let mut state = lock(&self.shared);
        state.stdout.clear();
        state.stderr.clear();
    }

    fn fail_fatal(&mut self, message: &str) -> c_int {
        self.last_error = Some(LastError {
            kind: ERROR_FATAL,
            message: c_string(message),
            type_name: None,
            line: -1,
            column: -1,
        });
        MUTSU_FATAL
    }

    fn fail(&mut self, err: &Error) -> c_int {
        self.last_error = Some(LastError {
            kind: match err.kind() {
                ErrorKind::Compile => ERROR_COMPILE,
                _ => ERROR_RUNTIME,
            },
            message: c_string(err.message()),
            type_name: err.type_name().map(c_string),
            line: err.line().map_or(-1, |n| c_int::try_from(n).unwrap_or(-1)),
            column: err
                .column()
                .map_or(-1, |n| c_int::try_from(n).unwrap_or(-1)),
        });
        MUTSU_ERROR
    }
}

/// A C string of `s`, with any NUL replaced, so it is never cut short.
fn c_string(s: &str) -> CString {
    CString::new(s.replace('\0', "\u{FFFD}")).unwrap_or_default()
}

/// `s` as UTF-8, or `None` for NULL or invalid UTF-8.
unsafe fn str_arg<'a>(s: *const c_char) -> Option<&'a str> {
    if s.is_null() {
        return None;
    }
    // SAFETY: the host passes a NUL-terminated string (mutsu.h).
    unsafe { CStr::from_ptr(s) }.to_str().ok()
}

/// A NULL-terminated array of strings.
unsafe fn str_array(arr: *const *const c_char) -> Option<Vec<String>> {
    let mut out = Vec::new();
    if arr.is_null() {
        return Some(out);
    }
    let mut i = 0;
    loop {
        // SAFETY: the array is NULL-terminated (mutsu.h).
        let item = unsafe { *arr.add(i) };
        if item.is_null() {
            return Some(out);
        }
        out.push(unsafe { str_arg(item) }?.to_string());
        i += 1;
    }
}

/// Run an exported function's body, turning a panic into `fallback`.
fn guard<R>(fallback: R, f: impl FnOnce() -> R) -> R {
    catch_unwind(AssertUnwindSafe(f)).unwrap_or(fallback)
}

/// Run a call on `interp`: NULL and poisoned interpreters get MUTSU_FATAL,
/// and the last call's state is cleared first.
unsafe fn guard_interp(
    interp: *mut MutsuInterp,
    f: impl FnOnce(&mut MutsuInterp) -> c_int,
) -> c_int {
    // SAFETY: the host passes an interpreter from mutsu_new, used from one
    // thread at a time (mutsu.h).
    let Some(interp) = (unsafe { interp.as_mut() }) else {
        return MUTSU_FATAL;
    };
    if interp.poisoned {
        return interp.fail_fatal("this interpreter panicked earlier and can no longer be used");
    }
    interp.begin();
    let status = catch_unwind(AssertUnwindSafe(|| f(&mut *interp)));
    match status {
        Ok(status) => status,
        Err(_) => {
            interp.poisoned = true;
            interp.fail_fatal("mutsu panicked")
        }
    }
}

/// Store `value` in `*out`, if `out` is not NULL.
unsafe fn put(out: *mut *mut MutsuValue, value: Option<RakuValue>) {
    if !out.is_null() {
        let ptr = value.map_or(std::ptr::null_mut(), |v| {
            Box::into_raw(Box::new(MutsuValue::from_raku(v)))
        });
        // SAFETY: `out` is a valid pointer (mutsu.h).
        unsafe { *out = ptr };
    }
}

/// Finish a call that returns a value.
unsafe fn finish_value(
    interp: &mut MutsuInterp,
    out: *mut *mut MutsuValue,
    result: Option<Result<RakuValue, Error>>,
) -> c_int {
    match result {
        Some(Ok(value)) => {
            unsafe { put(out, Some(value)) };
            MUTSU_OK
        }
        Some(Err(err)) => interp.fail(&err),
        None => interp.fail_fatal("mutsu panicked"),
    }
}

/// Clear `*out` first, so that every failure leaves it NULL.
unsafe fn clear_out(out: *mut *mut MutsuValue) {
    unsafe { put(out, None) };
}

// ---------------------------------------------------------------------------
// Lifetime

/// Read `config.$field` if the host's `size` covers it, else the default.
macro_rules! config_field {
    ($config:expr, $field:ident, $default:expr) => {{
        let end =
            std::mem::offset_of!(MutsuConfig, $field) + std::mem::size_of_val(&$config.$field);
        if ($config.size as usize) >= end {
            $config.$field
        } else {
            $default
        }
    }};
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_new(config: *const MutsuConfig) -> *mut MutsuInterp {
    guard(std::ptr::null_mut(), || {
        let mut builder = Raku::builder();
        let mut stack = 0;
        // SAFETY: a non-NULL config points to at least `size` bytes (mutsu.h).
        if let Some(config) = unsafe { config.as_ref() } {
            stack = config_field!(config, stack_size, 0);
            let Some(libs) =
                (unsafe { str_array(config_field!(config, lib_paths, std::ptr::null())) })
            else {
                return std::ptr::null_mut();
            };
            for lib in libs {
                builder = builder.lib_path(lib);
            }
            let bundle = config_field!(config, bundle_dir, std::ptr::null());
            if !bundle.is_null() {
                let Some(dir) = (unsafe { str_arg(bundle) }) else {
                    return std::ptr::null_mut();
                };
                builder = builder.bundle_dir(dir);
            }
            builder = builder.precompile_modules(config_field!(config, precompile_modules, 0) != 0);
            let Some(args) = (unsafe { str_array(config_field!(config, args, std::ptr::null())) })
            else {
                return std::ptr::null_mut();
            };
            builder = builder.args(args);
            let name = config_field!(config, program_name, std::ptr::null());
            if !name.is_null() {
                let Some(name) = (unsafe { str_arg(name) }) else {
                    return std::ptr::null_mut();
                };
                builder = builder.program_name(name);
            }
        }
        let shared: Shared = Arc::default();
        let engine = if stack > 0 {
            match Worker::start(builder, stack) {
                Some(worker) => Engine::Thread(worker),
                None => return std::ptr::null_mut(),
            }
        } else {
            let sink = Arc::clone(&shared);
            Engine::Here(Box::new(
                builder
                    .output(move |text, is_err| deliver(&sink, text, is_err))
                    .build(),
            ))
        };
        Box::into_raw(Box::new(MutsuInterp {
            engine,
            shared,
            poisoned: false,
            last_error: None,
        }))
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_free(interp: *mut MutsuInterp) {
    guard((), || {
        if !interp.is_null() {
            // SAFETY: `interp` came from mutsu_new and is freed once (mutsu.h).
            drop(unsafe { Box::from_raw(interp) });
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_version() -> *const c_char {
    concat!(env!("CARGO_PKG_VERSION"), "\0").as_ptr().cast()
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_abi_version() -> u32 {
    MUTSU_ABI_VERSION
}

// ---------------------------------------------------------------------------
// Running code

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_eval(
    interp: *mut MutsuInterp,
    src: *const c_char,
    out: *mut *mut MutsuValue,
) -> c_int {
    unsafe { clear_out(out) };
    unsafe {
        guard_interp(interp, |interp| {
            let Some(src) = str_arg(src) else {
                return interp.fail_fatal("src is NULL or not UTF-8");
            };
            let src = src.to_string();
            let result = interp.with(move |raku| raku.eval(&src));
            finish_value(interp, out, result)
        })
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_eval_file(
    interp: *mut MutsuInterp,
    path: *const c_char,
    out: *mut *mut MutsuValue,
) -> c_int {
    unsafe { clear_out(out) };
    unsafe {
        guard_interp(interp, |interp| {
            let Some(path) = str_arg(path) else {
                return interp.fail_fatal("path is NULL or not UTF-8");
            };
            let source = match std::fs::read_to_string(path) {
                Ok(source) => source,
                Err(err) => {
                    interp.last_error = Some(LastError {
                        kind: ERROR_COMPILE,
                        message: c_string(&format!("cannot read {path}: {err}")),
                        type_name: None,
                        line: -1,
                        column: -1,
                    });
                    return MUTSU_ERROR;
                }
            };
            let path = path.to_string();
            let result = interp.with(move |raku| {
                raku.set_program_name(path);
                raku.eval(&source)
            });
            finish_value(interp, out, result)
        })
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_run(
    interp: *mut MutsuInterp,
    src: *const c_char,
    file_name: *const c_char,
    exit_code: *mut c_int,
) -> c_int {
    if !exit_code.is_null() {
        // SAFETY: a valid pointer (mutsu.h).
        unsafe { *exit_code = 0 };
    }
    unsafe {
        guard_interp(interp, |interp| {
            let Some(src) = str_arg(src) else {
                return interp.fail_fatal("src is NULL or not UTF-8");
            };
            let name = if file_name.is_null() {
                None
            } else {
                match str_arg(file_name) {
                    Some(name) => Some(name.to_string()),
                    None => return interp.fail_fatal("file_name is not UTF-8"),
                }
            };
            let src = src.to_string();
            let result = interp.with(move |raku| {
                if let Some(name) = name {
                    raku.set_program_name(name);
                }
                raku.run(&src)
            });
            match result {
                Some(Ok(output)) => {
                    if !exit_code.is_null() {
                        *exit_code = output.exit_code;
                    }
                    MUTSU_OK
                }
                Some(Err(err)) => {
                    if !exit_code.is_null() {
                        *exit_code = 1;
                    }
                    interp.fail(&err)
                }
                None => interp.fail_fatal("mutsu panicked"),
            }
        })
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_call(
    interp: *mut MutsuInterp,
    name: *const c_char,
    args: *const *const MutsuValue,
    n: usize,
    out: *mut *mut MutsuValue,
) -> c_int {
    unsafe { clear_out(out) };
    unsafe {
        guard_interp(interp, |interp| {
            let Some(name) = str_arg(name) else {
                return interp.fail_fatal("name is NULL or not UTF-8");
            };
            if args.is_null() && n > 0 {
                return interp.fail_fatal("args is NULL");
            }
            let mut values = Vec::with_capacity(n);
            for i in 0..n {
                let Some(arg) = (*args.add(i)).as_ref() else {
                    return interp.fail_fatal("an argument is NULL");
                };
                values.push(arg.to_raku());
            }
            let name = name.to_string();
            let result = interp.with(move |raku| raku.call(&name, &values));
            finish_value(interp, out, result)
        })
    }
}

// ---------------------------------------------------------------------------
// Output and input

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_set_output(
    interp: *mut MutsuInterp,
    func: MutsuOutputFn,
    userdata: *mut c_void,
) {
    guard((), || {
        // SAFETY: as in guard_interp.
        if let Some(interp) = unsafe { interp.as_mut() } {
            lock(&interp.shared).callback = func.map(|func| HostCallback { func, userdata });
        }
    })
}

unsafe fn last_output(interp: *mut MutsuInterp, len: *mut usize, is_err: bool) -> *const c_char {
    guard(std::ptr::null(), || {
        // SAFETY: as in guard_interp.
        let Some(interp) = (unsafe { interp.as_mut() }) else {
            return std::ptr::null();
        };
        let state = lock(&interp.shared);
        let buf = if is_err { &state.stderr } else { &state.stdout };
        if !len.is_null() {
            // SAFETY: a valid pointer (mutsu.h).
            unsafe { *len = buf.len() };
        }
        // The buffer is only changed by the next call on this interpreter,
        // so the pointer stays valid until then (mutsu.h: borrowed).
        buf.as_ptr().cast()
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_stdout(
    interp: *mut MutsuInterp,
    len: *mut usize,
) -> *const c_char {
    unsafe { last_output(interp, len, false) }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_stderr(
    interp: *mut MutsuInterp,
    len: *mut usize,
) -> *const c_char {
    unsafe { last_output(interp, len, true) }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_set_input(
    interp: *mut MutsuInterp,
    text: *const c_char,
    len: usize,
) -> c_int {
    unsafe {
        guard_interp(interp, |interp| {
            if text.is_null() && len > 0 {
                return interp.fail_fatal("text is NULL");
            }
            let bytes = if len == 0 {
                &[][..]
            } else {
                std::slice::from_raw_parts(text.cast::<u8>(), len)
            };
            let Ok(text) = std::str::from_utf8(bytes) else {
                return interp.fail_fatal("text is not UTF-8");
            };
            let text = text.to_string();
            match interp.with(move |raku| raku.set_input(text)) {
                Some(()) => MUTSU_OK,
                None => interp.fail_fatal("mutsu panicked"),
            }
        })
    }
}

// ---------------------------------------------------------------------------
// Errors

unsafe fn last_error<'a>(interp: *mut MutsuInterp) -> Option<&'a LastError> {
    // SAFETY: as in guard_interp.
    unsafe { interp.as_ref() }?.last_error.as_ref()
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_error(interp: *mut MutsuInterp) -> *const c_char {
    guard(std::ptr::null(), || {
        unsafe { last_error(interp) }.map_or(std::ptr::null(), |e| e.message.as_ptr())
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_error_kind(interp: *mut MutsuInterp) -> c_int {
    guard(ERROR_NONE, || {
        unsafe { last_error(interp) }.map_or(ERROR_NONE, |e| e.kind)
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_error_type(interp: *mut MutsuInterp) -> *const c_char {
    guard(std::ptr::null(), || {
        unsafe { last_error(interp) }
            .and_then(|e| e.type_name.as_ref())
            .map_or(std::ptr::null(), |t| t.as_ptr())
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_error_line(interp: *mut MutsuInterp) -> c_int {
    guard(-1, || unsafe { last_error(interp) }.map_or(-1, |e| e.line))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_last_error_column(interp: *mut MutsuInterp) -> c_int {
    guard(-1, || {
        unsafe { last_error(interp) }.map_or(-1, |e| e.column)
    })
}

// ---------------------------------------------------------------------------
// Values

/// `MutsuValue` of `mutsu.h`: a [`RakuValue`] laid out for C access. Lists
/// and hashes hold their elements as `MutsuValue`s so a borrowed element is a
/// plain pointer into its parent; strings keep a trailing NUL.
pub struct MutsuValue(Inner);

enum Inner {
    Nil,
    Bool(bool),
    Int(i64),
    BigInt(CString),
    Num(f64),
    Rat(i64, i64),
    /// The text, then a NUL that is not part of it.
    Str(Vec<u8>),
    List(Vec<MutsuValue>),
    /// Sorted by key; each key carries a trailing NUL that is not part of it.
    Hash(Vec<(Vec<u8>, MutsuValue)>),
    Other {
        type_name: CString,
        raku: String,
    },
}

fn nul_terminated(s: String) -> Vec<u8> {
    let mut bytes = s.into_bytes();
    bytes.push(0);
    bytes
}

fn without_nul(bytes: &[u8]) -> &[u8] {
    &bytes[..bytes.len() - 1]
}

impl MutsuValue {
    fn from_raku(value: RakuValue) -> Self {
        MutsuValue(match value {
            RakuValue::Nil => Inner::Nil,
            RakuValue::Bool(b) => Inner::Bool(b),
            RakuValue::Int(n) => Inner::Int(n),
            RakuValue::BigInt(digits) => Inner::BigInt(c_string(&digits)),
            RakuValue::Num(n) => Inner::Num(n),
            RakuValue::Rat {
                numerator,
                denominator,
            } => Inner::Rat(numerator, denominator),
            RakuValue::Str(s) => Inner::Str(nul_terminated(s)),
            RakuValue::List(items) => Inner::List(items.into_iter().map(Self::from_raku).collect()),
            RakuValue::Hash(map) => Inner::Hash(
                map.into_iter()
                    .map(|(k, v)| (nul_terminated(k), Self::from_raku(v)))
                    .collect(),
            ),
            RakuValue::Other { type_name, raku } => Inner::Other {
                type_name: c_string(&type_name),
                raku,
            },
        })
    }

    fn to_raku(&self) -> RakuValue {
        match &self.0 {
            Inner::Nil => RakuValue::Nil,
            Inner::Bool(b) => RakuValue::Bool(*b),
            Inner::Int(n) => RakuValue::Int(*n),
            Inner::BigInt(digits) => RakuValue::BigInt(digits.to_string_lossy().into_owned()),
            Inner::Num(n) => RakuValue::Num(*n),
            Inner::Rat(n, d) => RakuValue::Rat {
                numerator: *n,
                denominator: *d,
            },
            Inner::Str(bytes) => {
                RakuValue::Str(String::from_utf8_lossy(without_nul(bytes)).into_owned())
            }
            Inner::List(items) => RakuValue::List(items.iter().map(Self::to_raku).collect()),
            Inner::Hash(pairs) => RakuValue::Hash(
                pairs
                    .iter()
                    .map(|(k, v)| {
                        (
                            String::from_utf8_lossy(without_nul(k)).into_owned(),
                            v.to_raku(),
                        )
                    })
                    .collect(),
            ),
            Inner::Other { type_name, raku } => RakuValue::Other {
                type_name: type_name.to_string_lossy().into_owned(),
                raku: raku.clone(),
            },
        }
    }

    fn kind(&self) -> c_int {
        match self.0 {
            Inner::Nil => 0,
            Inner::Bool(_) => 1,
            Inner::Int(_) => 2,
            Inner::BigInt(_) => 3,
            Inner::Num(_) => 4,
            Inner::Rat(..) => 5,
            Inner::Str(_) => 6,
            Inner::List(_) => 7,
            Inner::Hash(_) => 8,
            Inner::Other { .. } => 9,
        }
    }
}

/// The value at `v`, if `v` is not NULL.
unsafe fn value<'a>(v: *const MutsuValue) -> Option<&'a MutsuValue> {
    // SAFETY: the host passes a value from this library (mutsu.h).
    unsafe { v.as_ref() }
}

fn boxed(inner: Inner) -> *mut MutsuValue {
    Box::into_raw(Box::new(MutsuValue(inner)))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_kind(v: *const MutsuValue) -> c_int {
    guard(-1, || unsafe { value(v) }.map_or(-1, MutsuValue::kind))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_bool(v: *const MutsuValue) -> c_int {
    guard(0, || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Bool(b))) => c_int::from(*b),
        _ => 0,
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_int(v: *const MutsuValue) -> i64 {
    guard(0, || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Int(n))) => *n,
        _ => 0,
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_num(v: *const MutsuValue) -> f64 {
    guard(0.0, || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Num(n))) => *n,
        _ => 0.0,
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_rat(
    v: *const MutsuValue,
    numerator: *mut i64,
    denominator: *mut i64,
) -> c_int {
    guard(0, || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Rat(n, d))) => {
            // SAFETY: valid or NULL pointers (mutsu.h).
            unsafe {
                if !numerator.is_null() {
                    *numerator = *n;
                }
                if !denominator.is_null() {
                    *denominator = *d;
                }
            }
            1
        }
        _ => 0,
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_str(v: *const MutsuValue, len: *mut usize) -> *const c_char {
    guard(std::ptr::null(), || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Str(bytes))) => {
            if !len.is_null() {
                // SAFETY: a valid pointer (mutsu.h).
                unsafe { *len = bytes.len() - 1 };
            }
            bytes.as_ptr().cast()
        }
        _ => std::ptr::null(),
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_bigint(v: *const MutsuValue) -> *const c_char {
    guard(std::ptr::null(), || match unsafe { value(v) } {
        Some(MutsuValue(Inner::BigInt(digits))) => digits.as_ptr(),
        _ => std::ptr::null(),
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_list_len(v: *const MutsuValue) -> usize {
    guard(0, || match unsafe { value(v) } {
        Some(MutsuValue(Inner::List(items))) => items.len(),
        _ => 0,
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_list_at(v: *const MutsuValue, i: usize) -> *const MutsuValue {
    guard(std::ptr::null(), || match unsafe { value(v) } {
        Some(MutsuValue(Inner::List(items))) => items
            .get(i)
            .map_or(std::ptr::null(), |item| item as *const MutsuValue),
        _ => std::ptr::null(),
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_hash_len(v: *const MutsuValue) -> usize {
    guard(0, || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Hash(pairs))) => pairs.len(),
        _ => 0,
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_hash_key_at(
    v: *const MutsuValue,
    i: usize,
    len: *mut usize,
) -> *const c_char {
    guard(std::ptr::null(), || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Hash(pairs))) => match pairs.get(i) {
            Some((key, _)) => {
                if !len.is_null() {
                    // SAFETY: a valid pointer (mutsu.h).
                    unsafe { *len = key.len() - 1 };
                }
                key.as_ptr().cast()
            }
            None => std::ptr::null(),
        },
        _ => std::ptr::null(),
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_hash_value_at(
    v: *const MutsuValue,
    i: usize,
) -> *const MutsuValue {
    guard(std::ptr::null(), || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Hash(pairs))) => pairs
            .get(i)
            .map_or(std::ptr::null(), |(_, value)| value as *const MutsuValue),
        _ => std::ptr::null(),
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_other_type(v: *const MutsuValue) -> *const c_char {
    guard(std::ptr::null(), || match unsafe { value(v) } {
        Some(MutsuValue(Inner::Other { type_name, .. })) => type_name.as_ptr(),
        _ => std::ptr::null(),
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_raku(
    interp: *mut MutsuInterp,
    v: *const MutsuValue,
    out: *mut *mut MutsuValue,
) -> c_int {
    unsafe { clear_out(out) };
    unsafe {
        guard_interp(interp, |interp| {
            let Some(v) = value(v) else {
                return interp.fail_fatal("value is NULL");
            };
            // An Other value already carries its .raku; it cannot go back in.
            if let Inner::Other { raku, .. } = &v.0 {
                put(out, Some(RakuValue::Str(raku.clone())));
                return MUTSU_OK;
            }
            let v = v.to_raku();
            let result = interp.with(move |raku| raku.raku(&v).map(RakuValue::Str));
            finish_value(interp, out, result)
        })
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_value_new_nil() -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || boxed(Inner::Nil))
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_value_new_bool(b: c_int) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || boxed(Inner::Bool(b != 0)))
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_value_new_int(n: i64) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || boxed(Inner::Int(n)))
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_new_bigint(digits: *const c_char) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || {
        let Some(digits) = (unsafe { str_arg(digits) }) else {
            return std::ptr::null_mut();
        };
        let body = digits.strip_prefix('-').unwrap_or(digits);
        if body.is_empty() || !body.bytes().all(|b| b.is_ascii_digit()) {
            return std::ptr::null_mut();
        }
        boxed(Inner::BigInt(c_string(digits)))
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_value_new_num(n: f64) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || boxed(Inner::Num(n)))
}

#[unsafe(no_mangle)]
pub extern "C" fn mutsu_value_new_rat(numerator: i64, denominator: i64) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || {
        if denominator == 0 {
            return std::ptr::null_mut();
        }
        boxed(Inner::Rat(numerator, denominator))
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_new_str(text: *const c_char, len: usize) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || {
        if text.is_null() && len > 0 {
            return std::ptr::null_mut();
        }
        let bytes = if len == 0 {
            &[][..]
        } else {
            // SAFETY: `text` holds `len` bytes (mutsu.h).
            unsafe { std::slice::from_raw_parts(text.cast::<u8>(), len) }
        };
        match std::str::from_utf8(bytes) {
            Ok(s) => boxed(Inner::Str(nul_terminated(s.to_string()))),
            Err(_) => std::ptr::null_mut(),
        }
    })
}

/// Take ownership of `n` values at `items`; `None` if any is NULL (then none
/// is taken).
unsafe fn take_values(items: *const *mut MutsuValue, n: usize) -> Option<Vec<MutsuValue>> {
    if n == 0 {
        return Some(Vec::new());
    }
    if items.is_null() {
        return None;
    }
    // SAFETY: `items` holds `n` pointers (mutsu.h).
    let ptrs = unsafe { std::slice::from_raw_parts(items, n) };
    if ptrs.iter().any(|p| p.is_null()) {
        return None;
    }
    // SAFETY: each pointer came from this library and is handed over.
    Some(ptrs.iter().map(|&p| *unsafe { Box::from_raw(p) }).collect())
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_new_list(
    items: *const *mut MutsuValue,
    n: usize,
) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || {
        match unsafe { take_values(items, n) } {
            Some(values) => boxed(Inner::List(values)),
            None => std::ptr::null_mut(),
        }
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_new_hash(
    keys: *const *const c_char,
    values: *const *mut MutsuValue,
    n: usize,
) -> *mut MutsuValue {
    guard(std::ptr::null_mut(), || {
        let mut names = Vec::with_capacity(n);
        if n > 0 && keys.is_null() {
            return std::ptr::null_mut();
        }
        for i in 0..n {
            // SAFETY: `keys` holds `n` pointers (mutsu.h).
            let Some(key) = (unsafe { str_arg(*keys.add(i)) }) else {
                return std::ptr::null_mut();
            };
            names.push(key.to_string());
        }
        let Some(values) = (unsafe { take_values(values, n) }) else {
            return std::ptr::null_mut();
        };
        // One entry per key, the last one winning, in sorted order, as a
        // Raku hash and `RakuValue::Hash` have it.
        let map: std::collections::BTreeMap<String, MutsuValue> =
            names.into_iter().zip(values).collect();
        boxed(Inner::Hash(
            map.into_iter()
                .map(|(k, v)| (nul_terminated(k), v))
                .collect(),
        ))
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn mutsu_value_free(v: *mut MutsuValue) {
    guard((), || {
        if !v.is_null() {
            // SAFETY: an owned value from this library, freed once (mutsu.h).
            drop(unsafe { Box::from_raw(v) });
        }
    })
}
