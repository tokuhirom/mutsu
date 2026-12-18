use std::sync::{Arc, Mutex};

/// Read guard for the shared [`OutputSink`]; a [`ReentrantReadGuard`] keyed by
/// the `"output_sink"` lock name (PR-B lift — same playbook as `io_handles`).
///
/// [`ReentrantReadGuard`]: crate::runtime::lock_reentry::ReentrantReadGuard
pub(crate) type OutputSinkReadGuard<'a> =
    crate::runtime::lock_reentry::ReentrantReadGuard<'a, OutputSink>;

/// Write guard for the shared [`OutputSink`]; a [`ReentrantWriteGuard`] keyed by
/// the `"output_sink"` lock name.
///
/// [`ReentrantWriteGuard`]: crate::runtime::lock_reentry::ReentrantWriteGuard
pub(crate) type OutputSinkWriteGuard<'a> =
    crate::runtime::lock_reentry::ReentrantWriteGuard<'a, OutputSink>;

/// Program output-sink state, extracted from [`Interpreter`](super::Interpreter)
/// so its ownership can later move to the VM (③後段/④ — see
/// `docs/vm-output-ownership.md`). Mirrors the `TapState` extraction pattern:
/// the fields live in one struct now (PR-A, a plain `Interpreter` field), to be
/// lifted into an `Arc<RwLock<OutputSink>>` shared handle (PR-B) and reached
/// from the VM for native Stdout/Stderr output dispatch (PR-C).
///
/// `emit` / `emit_stderr` carry the full write decision (immediate real-stdout
/// flush vs. the in-memory buffer vs. a thread clone's shared buffer). The TAP
/// "is a subtest in progress" gate is passed in as `subtest_active` rather than
/// pulling the whole TAP state machine in here.
pub(crate) struct OutputSink {
    /// Accumulated stdout, returned by `run()` / `take_output` when output is
    /// buffered (i.e. not flushed immediately to the real stdout).
    pub(crate) output: String,
    /// Accumulated stderr.
    pub(crate) stderr_output: String,
    /// Whether any output was emitted since the last `clear` (useful when
    /// `immediate_stdout` bypasses the buffer).
    pub(crate) output_emitted: bool,
    /// When true, stdout is flushed to the real stdout immediately (CLI / REPL /
    /// Proc::Async children); otherwise it accumulates in `output`.
    pub(crate) immediate_stdout: bool,
    /// True in a thread clone, whose output interleaves through
    /// `shared_thread_output` to preserve chronological order across promises.
    pub(crate) is_thread_clone: bool,
    /// Shared real-time stdout buffer used by thread clones.
    pub(crate) shared_thread_output: Option<Arc<Mutex<String>>>,
    /// Shared real-time stderr buffer used by thread clones.
    pub(crate) shared_thread_stderr: Option<Arc<Mutex<String>>>,
    /// What the last `say`/`put`/`print`/`note` got back from a USER output
    /// handle's own `print` (`$*OUT = $object`): the routine answers that value,
    /// as `$*OUT.print(...)` is its tail in Rakudo. `None` for a real handle.
    pub(crate) last_handle_result: Option<crate::value::Value>,
    /// An embedder's output callback (`mutsu::embed::RakuBuilder::output`):
    /// when set, the main interpreter hands every stdout and stderr write to
    /// it (`true` marks stderr) instead of buffering or printing it. A thread
    /// clone never holds it: its output reaches the callback when the main
    /// interpreter drains the shared buffers, so the callback only ever runs
    /// on the thread that drives the interpreter.
    pub(crate) callback: Option<OutputCallback>,
}

/// The type of [`OutputSink::callback`].
pub type OutputCallback = Arc<Mutex<dyn FnMut(&str, bool) + Send>>;

impl OutputSink {
    pub(crate) fn new() -> Self {
        OutputSink {
            output: String::new(),
            stderr_output: String::new(),
            output_emitted: false,
            immediate_stdout: false,
            is_thread_clone: false,
            shared_thread_output: None,
            shared_thread_stderr: None,
            last_handle_result: None,
            callback: None,
        }
    }

    /// Hand `text` to the embedder's callback, if there is one. Returns
    /// whether it took the text.
    // Cost: O(1) plus the callback.
    pub(crate) fn hand_to_callback(&self, text: &str, is_err: bool) -> bool {
        match self.callback.as_ref() {
            Some(callback) => {
                let mut callback = callback.lock().unwrap_or_else(|e| e.into_inner());
                (*callback)(text, is_err);
                true
            }
            None => false,
        }
    }

    /// Emit `text` to stdout. `subtest_active` is whether a TAP subtest is in
    /// progress (it suppresses the immediate real-stdout flush). Behavior is
    /// identical to the former `Interpreter::emit_output` body.
    pub(crate) fn emit(&mut self, text: &str) {
        self.output_emitted = true;
        if self.hand_to_callback(text, false) {
            return;
        }
        // On wasm the process stdout goes nowhere the page can read: the
        // playground shows what this sink buffers and hands back. So the
        // immediate-flush path (used by `Thread.start` workers, which want
        // real-time chronological output natively) must not bypass the buffer,
        // or a thread's `say` would simply vanish.
        if self.immediate_stdout && !cfg!(target_arch = "wasm32") {
            use std::io::Write;
            let _ = std::io::stdout().write_all(text.as_bytes());
            let _ = std::io::stdout().flush();
        } else if self.is_thread_clone && self.shared_thread_output.is_some() {
            // Thread clones write to the shared buffer so concurrent output is
            // interleaved in real chronological order (not grouped per-promise).
            self.shared_thread_output
                .as_ref()
                .unwrap()
                .lock()
                .unwrap()
                .push_str(text);
        } else {
            self.output.push_str(text);
        }
    }

    /// Emit `text` to stderr. Mirrors the `IoHandleTarget::Stderr` branch of
    /// `write_to_handle_value_trying` (no `output_emitted` flag, no Stdout-style
    /// thread-clone interleaving — stderr buffers per interpreter).
    pub(crate) fn emit_stderr(&mut self, text: &str) {
        if self.hand_to_callback(text, true) {
            return;
        }
        // Buffered on wasm for the same reason as `emit`.
        if self.immediate_stdout && !cfg!(target_arch = "wasm32") {
            use std::io::Write;
            let _ = std::io::stderr().write_all(text.as_bytes());
            let _ = std::io::stderr().flush();
        } else {
            self.stderr_output.push_str(text);
        }
    }
}
