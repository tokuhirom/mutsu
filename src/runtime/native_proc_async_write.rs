//! What `Proc::Async.write` / `.print` / `.say` / `.put` answer.
//!
//! The returned Promise is kept with the number of bytes once they are in the
//! child's stdin pipe
//! and broken when they could not be written, as Rakudo does: a child that
//! closed its stdin early (`head -1`, `grep -q`) breaks it with `broken pipe`,
//! and a child that has already been reaped with `Cannot write to process
//! that has already terminated`. A producer feeding a child chunk by chunk
//! (Rakuish's `in-chunks`) learns from that broken Promise that it can stop;
//! a Promise kept regardless had it generate its whole stream into nothing.
//!
//! A write never waits for the child: what does not fit into the pipe is left
//! to a writer thread, which takes the writes of one child in their order, and
//! the Promise stays planned until then. `close-stdin` goes the same way, so it
//! follows the writes before it (rakudo cancels those instead).
use super::native_methods::{ProcStdinSink, proc_stdin_map};
use crate::value::{SharedPromise, Value};
use std::collections::{HashMap, VecDeque};
use std::io::Write;
use std::sync::{Arc, Mutex, MutexGuard, OnceLock};

type Sink = Arc<Mutex<Option<ProcStdinSink>>>;

/// What a child's writer thread has to do next.
enum Job {
    /// Write `bytes`, the rest of a write of `total`, and resolve the promise.
    Write {
        bytes: Vec<u8>,
        total: usize,
        promise: SharedPromise,
    },
    Close,
}

/// The jobs of the children whose writer thread is running, by the address of
/// the sink, which that thread keeps alive.
// Cost: O(1).
fn backlogs() -> MutexGuard<'static, HashMap<usize, VecDeque<Job>>> {
    static MAP: OnceLock<Mutex<HashMap<usize, VecDeque<Job>>>> = OnceLock::new();
    MAP.get_or_init(Mutex::default)
        .lock()
        .unwrap_or_else(|e| e.into_inner())
}

// Cost: O(1).
fn sink_of(pid: u32) -> Option<Sink> {
    proc_stdin_map()
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(&pid)
        .cloned()
}

// Cost: O(1).
fn sink_key(sink: &Sink) -> usize {
    Arc::as_ptr(sink) as usize
}

/// Write `bytes` to the stdin of the child `pid` and return the Promise the
/// write method answers.
// Cost: O(n), n = bytes.len(); one registry lookup, O(1).
pub(super) fn write_child_stdin(pid: u32, bytes: &[u8]) -> Value {
    let promise = SharedPromise::new();
    let answer = Value::promise(promise.clone());
    // The `proc-wait` thread drops the entry once the child is reaped.
    let Some(sink) = sink_of(pid) else {
        let message = "Cannot write to process that has already terminated".to_string();
        settle(&promise, Err(message));
        return answer;
    };
    let mut backlogs = backlogs();
    if let Some(backlog) = backlogs.get_mut(&sink_key(&sink)) {
        backlog.push_back(Job::Write {
            bytes: bytes.to_vec(),
            total: bytes.len(),
            promise,
        });
        return answer;
    }
    match with_sink(&sink, |stdin| write_what_fits(stdin, bytes)) {
        Ok(written) if written < bytes.len() => {
            let rest = Job::Write {
                bytes: bytes[written..].to_vec(),
                total: bytes.len(),
                promise,
            };
            backlogs.insert(sink_key(&sink), VecDeque::from([rest]));
            drop(backlogs);
            start_writer(sink);
        }
        outcome => {
            drop(backlogs);
            settle(&promise, outcome);
        }
    }
    answer
}

/// `.close-stdin` of the child `pid`: at once, or after the writes that still
/// wait for it.
// Cost: O(1).
pub(super) fn close_child_stdin(pid: u32) {
    let Some(sink) = sink_of(pid) else {
        return;
    };
    let mut backlogs = backlogs();
    if let Some(backlog) = backlogs.get_mut(&sink_key(&sink)) {
        backlog.push_back(Job::Close);
        return;
    }
    close(&sink);
}

// Cost: O(1).
fn close(sink: &Sink) {
    // Dropping the handle closes it.
    *sink.lock().unwrap_or_else(|e| e.into_inner()) = None;
}

/// Run `write` on the open handle of `sink`, with its error as the message of
/// the promise.
// Cost: that of `write`.
fn with_sink(
    sink: &Sink,
    write: impl FnOnce(&mut ProcStdinSink) -> std::io::Result<usize>,
) -> Result<usize, String> {
    match *sink.lock().unwrap_or_else(|e| e.into_inner()) {
        Some(ref mut stdin) => write(stdin).map_err(|e| write_error_message(&e)),
        // `close-stdin` already ran; the bytes have nowhere to go.
        None => Err("Cannot write to process after close-stdin".to_string()),
    }
}

/// Write as much of `bytes` as the pipe has room for, and say how much that
/// was. A pseudo-terminal takes all of it.
// Cost: O(n), n = bytes.len().
fn write_what_fits(stdin: &mut ProcStdinSink, bytes: &[u8]) -> std::io::Result<usize> {
    let mut written = 0;
    #[cfg(all(unix, feature = "native"))]
    if let ProcStdinSink::Pipe(pipe) = stdin {
        use std::os::fd::AsRawFd;
        let fd = pipe.as_raw_fd();
        // A pipe that polls as writable takes `PIPE_BUF` bytes without waiting.
        for piece in bytes.chunks(libc::PIPE_BUF) {
            let mut poll = libc::pollfd {
                fd,
                events: libc::POLLOUT,
                revents: 0,
            };
            // SAFETY: one valid `pollfd` on the stack, and a timeout of zero.
            if unsafe { libc::poll(&mut poll, 1, 0) } == 0 {
                return Ok(written);
            }
            pipe.write_all(piece)?;
            written += piece.len();
        }
        return Ok(written);
    }
    stdin.write_all(bytes)?;
    stdin.flush()?;
    written += bytes.len();
    Ok(written)
}

/// Have a thread of its own work off the backlog of `sink`.
// Cost: O(1) here; the thread O(n), n = the bytes that wait.
fn start_writer(sink: Sink) {
    let key = sink_key(&sink);
    // It resolves promises, so it is a registered GC mutator; the writes, which
    // can wait for as long as the child lives, are quiescent.
    let spawned = crate::runtime::builtins_system::try_spawn_gc_helper_thread(
        "proc-write",
        move || {
            loop {
                let job = {
                    let mut backlogs = backlogs();
                    let job = backlogs.get_mut(&key).and_then(VecDeque::pop_front);
                    if job.is_none() {
                        backlogs.remove(&key);
                    }
                    job
                };
                match job {
                    None => return,
                    Some(Job::Close) => close(&sink),
                    Some(Job::Write {
                        bytes,
                        total,
                        promise,
                    }) => {
                        let outcome = crate::gc::block_quiescent(|| {
                            with_sink(&sink, |stdin| {
                                stdin.write_all(&bytes)?;
                                stdin.flush()?;
                                Ok(total)
                            })
                        });
                        settle(&promise, outcome);
                    }
                }
            }
        },
    );
    if spawned.is_err() {
        // No thread to be had (#9401): nothing will write these.
        let jobs = backlogs().remove(&key).unwrap_or_default();
        for job in jobs {
            if let Job::Write { promise, .. } = job {
                settle(&promise, Err("resource temporarily unavailable".to_string()));
            }
        }
    }
}

/// Keep `promise` with the count of the bytes written, or break it.
// Cost: O(s), s = its subscribers.
fn settle(promise: &SharedPromise, outcome: Result<usize, String>) {
    match outcome {
        Ok(written) => promise.keep(Value::int(written as i64), String::new(), String::new()),
        Err(message) => promise.break_with(Value::str(message), String::new(), String::new()),
    }
}

/// The message Rakudo (libuv) breaks a failed stdin write with: the lowercase
/// `uv_strerror` text, `broken pipe` for a reader that went away.
fn write_error_message(e: &std::io::Error) -> String {
    if e.kind() == std::io::ErrorKind::BrokenPipe {
        "broken pipe".to_string()
    } else {
        e.to_string()
    }
}
