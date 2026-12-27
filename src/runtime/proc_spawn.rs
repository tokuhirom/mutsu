//! The process half shared by `Proc::Async.start` (`native_proc_async`) and
//! `nqp::spawnprocasync` (`nqp_ops_proc`, ADR-11502 §2.4.3): building and
//! spawning the child, and the read loop of one of its output pipes. What
//! each caller does with a chunk (decode it into a Supply, or push a `Buf`
//! onto a scheduler queue) stays with the caller.

use std::fs::File;
use std::io::Read;
use std::process::{Child, Command, Stdio};

/// What a child is spawned with.
pub(crate) struct ProcSpawn {
    pub(crate) program: String,
    pub(crate) args: Vec<String>,
    /// What the child sees as its own name (`argv[0]`); `None` is `program`.
    /// Only Unix can give another one.
    #[cfg_attr(not(unix), allow(dead_code))]
    pub(crate) arg0: Option<String>,
    /// The child's working directory; `None` (or empty) keeps the parent's.
    pub(crate) cwd: Option<String>,
    /// The child's whole environment; `None` inherits the OS environment.
    pub(crate) env: Option<Vec<(String, String)>>,
    pub(crate) stdin: ProcStdin,
    pub(crate) stdout: ProcOutput,
    pub(crate) stderr: ProcOutput,
}

/// What the child's stdin is.
pub(crate) enum ProcStdin {
    /// The parent's stdin.
    Inherit,
    /// A pipe the parent writes.
    Piped,
    /// Closed: the child reads end of file at once.
    Null,
    /// An open file, or the read end of a pipe.
    File(File),
}

/// What one of the child's output streams is.
pub(crate) enum ProcOutput {
    /// The parent's own stream.
    Inherit,
    /// A pipe the parent reads.
    Piped,
    /// An open file, which the child writes itself.
    File(File),
}

impl ProcOutput {
    /// A pipe if the parent reads the stream, else the parent's own.
    // Cost: O(1).
    pub(crate) fn piped_if(piped: bool) -> Self {
        if piped {
            ProcOutput::Piped
        } else {
            ProcOutput::Inherit
        }
    }

    // Cost: O(1) (a dup(2) for a file).
    fn stdio(&self) -> std::io::Result<Stdio> {
        Ok(match self {
            ProcOutput::Inherit => Stdio::inherit(),
            ProcOutput::Piped => Stdio::piped(),
            ProcOutput::File(file) => Stdio::from(file.try_clone()?),
        })
    }
}

impl ProcSpawn {
    /// Spawn the child.
    // Cost: O(a + e), a = arguments, e = environment entries (plus the
    // fork/exec).
    pub(crate) fn spawn(&self) -> std::io::Result<Child> {
        self.command()?.spawn()
    }

    /// Spawn the child behind a new pseudo-terminal of `size` (its stdio is
    /// the slave, the stdin/stdout settings above do not apply); answers the
    /// child and the master side (`proc_pty`).
    // Cost: as `spawn`, plus the pty's syscalls.
    pub(crate) fn spawn_with_pty(
        &self,
        size: crate::runtime::proc_pty::PtySize,
    ) -> std::io::Result<(Child, std::fs::File)> {
        crate::runtime::proc_pty::spawn_with_pty(self.command()?, size)
    }

    /// The command for the child, before it is spawned.
    // Cost: O(a + e), as `spawn`.
    fn command(&self) -> std::io::Result<Command> {
        let mut cmd = Command::new(&self.program);
        cmd.args(&self.args)
            .stdout(self.stdout.stdio()?)
            .stderr(self.stderr.stdio()?);
        #[cfg(unix)]
        if let Some(arg0) = &self.arg0 {
            use std::os::unix::process::CommandExt;
            cmd.arg0(arg0);
        }
        match &self.stdin {
            ProcStdin::Inherit => {}
            ProcStdin::Piped => {
                cmd.stdin(Stdio::piped());
            }
            ProcStdin::Null => {
                cmd.stdin(Stdio::null());
            }
            ProcStdin::File(file) => {
                cmd.stdin(Stdio::from(file.try_clone()?));
            }
        }
        if let Some(dir) = self.cwd.as_deref().filter(|dir| !dir.is_empty()) {
            cmd.current_dir(dir);
        }
        if let Some(env) = &self.env {
            cmd.env_clear();
            cmd.envs(env.iter().map(|(k, v)| (k, v)));
        }
        Ok(cmd)
    }
}

/// Read `reader` to its end, handing each chunk to `on_chunk`; the blocking
/// read is GC-quiescent. Stops early when `on_chunk` answers `false`, or when
/// a read times out (a socket with a read timeout) and `stop` answers `true`.
/// Answers the read error that ended the stream, if any. Shared by the
/// process pipes and the `nqp::asyncreadbytes` socket reader.
// Cost: O(n), n = bytes read.
pub(crate) fn pump_pipe<R: Read>(
    mut reader: R,
    stop: impl Fn() -> bool,
    mut on_chunk: impl FnMut(&[u8]) -> bool,
) -> Option<std::io::Error> {
    let mut buf = [0u8; 4096];
    loop {
        match crate::gc::block_quiescent(|| reader.read(&mut buf)) {
            Ok(0) => return None,
            Ok(n) => {
                if !on_chunk(&buf[..n]) {
                    return None;
                }
            }
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {}
            Err(e)
                if matches!(
                    e.kind(),
                    std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
                ) =>
            {
                if stop() {
                    return None;
                }
            }
            Err(e) => return Some(e),
        }
    }
}
