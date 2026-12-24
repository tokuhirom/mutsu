//! Line-at-a-time reads of a live `run(..., :out)` pipe (`$proc.out.get`)
//! while the child still runs.
//!
//! A child that answers a line and then waits on its stdin (Red's lock-holder
//! test helper: `say "locked"; $*IN.get`) must hand that line to the parent
//! before it exits; reading the pipe to its end first deadlocks both. The
//! bytes read past the line stay buffered here and are prepended when the
//! pipe is later slurped (`finalize`).

use super::builtins_system::live_proc_map;
use std::collections::HashMap;
use std::io::Read;
use std::sync::{Mutex, OnceLock};

/// Read-ahead bytes per live pipe, keyed by `(pid, is_stderr)`.
type PendingMap = Mutex<HashMap<(i64, bool), Vec<u8>>>;

/// Bytes read from a live pipe beyond the lines `get` handed out, keyed by
/// `(pid, is_stderr)`.
fn pending_map() -> &'static PendingMap {
    static MAP: OnceLock<PendingMap> = OnceLock::new();
    MAP.get_or_init(|| Mutex::new(HashMap::new()))
}

/// The bytes of the live pipe `(pid, is_stderr)` that a `get` read ahead and
/// did not hand out; they precede whatever the pipe still holds.
// Cost: O(1).
pub(crate) fn take_pending(pid: i64, is_stderr: bool) -> Vec<u8> {
    pending_map()
        .lock()
        .ok()
        .and_then(|mut map| map.remove(&(pid, is_stderr)))
        .unwrap_or_default()
}

/// The next line of the live pipe `(pid, is_stderr)`, its `\n` included:
/// `None` when the process is no longer live (the caller reads its finalized
/// output), or `Some(None)` at the end of the pipe.
// Cost: O(l), l = bytes read up to the line's end (one 4 KiB read at a time),
// plus the wait for the child to write them.
pub(crate) fn read_line(pid: i64, is_stderr: bool) -> Option<Option<Vec<u8>>> {
    read_until(pid, is_stderr, |pending, at_eof| {
        let end = match pending.iter().position(|b| *b == b'\n') {
            Some(newline) => newline + 1,
            None if at_eof => pending.len(),
            None => return None,
        };
        Some((end > 0).then(|| take_front(pending, end)))
    })
}

/// Up to `count` bytes of the live pipe; `None` as for [`read_line`].
// Cost: O(count), plus the wait for the child to write them.
pub(crate) fn read_bytes(pid: i64, is_stderr: bool, count: usize) -> Option<Vec<u8>> {
    read_until(pid, is_stderr, |pending, at_eof| {
        (at_eof || pending.len() >= count).then(|| {
            let end = count.min(pending.len());
            take_front(pending, end)
        })
    })
}

/// Whether the live pipe ended, which is known only once the child wrote
/// something more or closed it; `None` as for [`read_line`].
// Cost: O(1), plus that wait.
pub(crate) fn at_end(pid: i64, is_stderr: bool) -> Option<bool> {
    read_until(pid, is_stderr, |pending, at_eof| {
        (at_eof || !pending.is_empty()).then_some(pending.is_empty())
    })
}

/// Split the first `end` bytes off `buf`.
// Cost: O(n), n = bytes in `buf`.
fn take_front(buf: &mut Vec<u8>, end: usize) -> Vec<u8> {
    let rest = buf.split_off(end);
    std::mem::replace(buf, rest)
}

/// Read the live pipe until `step` answers from the bytes read so far; it
/// must answer once it is told that the pipe ended.
// Cost: O(b) for the bytes read, plus `step` once per 4 KiB read.
fn read_until<T>(
    pid: i64,
    is_stderr: bool,
    mut step: impl FnMut(&mut Vec<u8>, bool) -> Option<T>,
) -> Option<T> {
    // The pipe end leaves the shared state while it is read, so no lock is
    // held across the blocking read.
    let (mut out, mut err) = {
        let mut map = live_proc_map().lock().ok()?;
        let state = map.get_mut(&pid)?;
        if is_stderr && state.capture_err {
            (None, state.child.stderr.take())
        } else if !is_stderr && state.capture_out {
            (state.child.stdout.take(), None)
        } else {
            return None;
        }
    };
    let mut pending = take_pending(pid, is_stderr);
    let mut at_eof = false;
    let answer = loop {
        let answer = step(&mut pending, at_eof);
        if answer.is_some() || at_eof {
            break answer;
        }
        let mut chunk = [0u8; 4096];
        let read = match (out.as_mut(), err.as_mut()) {
            (Some(stdout), _) => crate::runtime::exit_aware_read::ExitAware(stdout).read(&mut chunk),
            (_, Some(stderr)) => crate::runtime::exit_aware_read::ExitAware(stderr).read(&mut chunk),
            _ => Ok(0),
        };
        match read {
            Ok(0) | Err(_) => at_eof = true,
            Ok(n) => pending.extend_from_slice(&chunk[..n]),
        }
    };
    if let Ok(mut map) = live_proc_map().lock()
        && let Some(state) = map.get_mut(&pid)
    {
        if out.is_some() {
            state.child.stdout = out.take();
        }
        if err.is_some() {
            state.child.stderr = err.take();
        }
    }
    if !pending.is_empty()
        && let Ok(mut map) = pending_map().lock()
    {
        map.insert((pid, is_stderr), pending);
    }
    answer
}
