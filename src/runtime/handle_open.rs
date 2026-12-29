//! Handle positioning (seek/tell/eof), per-handle settings (chomp, nl-out,
//! out-buffer, encoding, native descriptor), open-flag parsing, and file open.
use super::*;

impl IoHandleState {
    /// `.tell` — current byte offset (file position, or bytes written for
    /// non-file targets).
    pub(crate) fn tell(&mut self) -> Result<i64, RuntimeError> {
        if self.closed {
            return Err(RuntimeError::io_closed("tell"));
        }
        self.flush_buffer()?;
        match self.target {
            IoHandleTarget::File => {
                let file = self
                    .file
                    .as_mut()
                    .ok_or_else(|| RuntimeError::new("IO::Handle is not attached to a file"))?;
                let pos = file.stream_position().map_err(|err| {
                    RuntimeError::new(format!("Failed to query position: {}", err))
                })?;
                Ok(pos as i64)
            }
            _ => Ok(self.bytes_written),
        }
    }

    /// `.eof` — whether the read position is at end of file.
    pub(crate) fn eof(&mut self) -> Result<bool, RuntimeError> {
        if self.closed {
            return Err(RuntimeError::io_closed("eof"));
        }
        self.flush_buffer()?;
        match self.target {
            IoHandleTarget::File => {
                let file = self
                    .file
                    .as_mut()
                    .ok_or_else(|| RuntimeError::new("IO::Handle is not attached to a file"))?;
                let pos = file.stream_position().map_err(|err| {
                    RuntimeError::new(format!("Failed to query position: {}", err))
                })?;
                let end = file
                    .metadata()
                    .map_err(|err| RuntimeError::new(format!("Failed to stat file: {}", err)))?
                    .len();
                // Raku semantics: a freshly opened file where pos == 0 and the
                // reported size is 0 returns False for .eof until a read or seek
                // has been performed (handles truly empty files and /proc
                // virtual files that report size 0).
                if pos == 0 && end == 0 && !self.read_attempted {
                    return Ok(false);
                }
                Ok(pos >= end)
            }
            // stdin is not seekable, so there is no position to compare: Rakudo
            // reports `.eof` from the decoder having hit end-of-stream, which
            // only happens once a read came back empty.
            IoHandleTarget::Stdin => Ok(self.stream_hit_eof),
            // Nothing was ever read from it, so it has not reached an end.
            IoHandleTarget::Stdout | IoHandleTarget::Stderr => Ok(false),
            _ => Err(RuntimeError::new("Handle not readable")),
        }
    }

    /// `.seek($offset, $whence)` — reposition the file cursor. `mode`: 0 = from
    /// beginning, 1 = from current, 2 = from end. Returns the new position.
    pub(crate) fn seek(&mut self, pos: i64, mode: i32) -> Result<i64, RuntimeError> {
        if self.closed {
            return Err(RuntimeError::io_closed("seek"));
        }
        self.start_reading()?;
        let file = self
            .file
            .as_mut()
            .ok_or_else(|| RuntimeError::new("IO::Handle is not attached to a file"))?;
        let seek_from = match mode {
            1 => SeekFrom::Current(pos),
            2 => SeekFrom::End(pos),
            _ => {
                if pos < 0 {
                    return Err(seek_failed(libc_einval()));
                }
                SeekFrom::Start(pos as u64)
            }
        };
        if mode == 1 || mode == 2 {
            let current = file
                .stream_position()
                .map_err(|err| seek_failed(err.raw_os_error().unwrap_or(0)))?;
            let target_pos = match mode {
                1 => current as i64 + pos,
                2 => {
                    let end = file
                        .seek(SeekFrom::End(0))
                        .map_err(|err| seek_failed(err.raw_os_error().unwrap_or(0)))?;
                    file.seek(SeekFrom::Start(current))
                        .map_err(|err| seek_failed(err.raw_os_error().unwrap_or(0)))?;
                    end as i64 + pos
                }
                _ => unreachable!(),
            };
            if target_pos < 0 {
                return Err(seek_failed(libc_einval()));
            }
        }
        let new_pos = file
            .seek(seek_from)
            .map_err(|err| seek_failed(err.raw_os_error().unwrap_or(0)))?;
        self.pending_words.clear();
        Ok(new_pos as i64)
    }

    /// `.close` — flush + close a file handle. Returns false if already closed.
    pub(crate) fn close(&mut self) -> Result<bool, RuntimeError> {
        if self.closed {
            return Ok(false);
        }
        if matches!(self.target, IoHandleTarget::File) {
            self.flush_buffer()?;
            if let Some(file) = self.file.as_mut() {
                file.flush()
                    .map_err(|err| RuntimeError::new(format!("Failed to flush handle: {}", err)))?;
            }
        }
        self.closed = true;
        self.file = None;
        self.seq_reader = None;
        Ok(true)
    }

    /// `.opened` — whether the handle is still open.
    pub(crate) fn is_opened(&self) -> bool {
        !self.closed
    }

    /// `.t` — whether the handle is attached to a TTY.
    pub(crate) fn is_tty(&self) -> bool {
        use std::io::IsTerminal;
        match self.target {
            IoHandleTarget::Stdin => std::io::stdin().is_terminal(),
            IoHandleTarget::Stdout => std::io::stdout().is_terminal(),
            IoHandleTarget::Stderr => std::io::stderr().is_terminal(),
            IoHandleTarget::File => self.file.as_ref().is_some_and(|f| f.is_terminal()),
            _ => false,
        }
    }

    /// `.chomp` getter/setter — auto-chomp on line reads. `set` carries the new
    /// truthy value when called as a setter; returns the resulting setting.
    pub(crate) fn chomp_setting(&mut self, set: Option<bool>) -> bool {
        if let Some(v) = set {
            self.line_chomp = v;
        }
        self.line_chomp
    }

    /// `.nl-out` getter/setter — the output line terminator. Returns the
    /// resulting terminator string.
    pub(crate) fn nl_out_setting(&mut self, set: Option<String>) -> String {
        if let Some(v) = set {
            self.nl_out = v;
        }
        self.nl_out.clone()
    }

    /// `.out-buffer` getter/setter — output buffer capacity. When `set` is
    /// `Some(cap)` the pending buffer is flushed first and the capacity is
    /// replaced (a `None` capacity means every write goes straight through).
    /// Returns the resulting capacity; a file without one reports 1, as in
    /// Rakudo, and the standard streams 0.
    pub(crate) fn out_buffer_setting(
        &mut self,
        set: Option<Option<usize>>,
    ) -> Result<usize, RuntimeError> {
        if let Some(cap) = set {
            self.flush_buffer()?;
            self.out_buffer_capacity = cap;
        }
        let unset = usize::from(self.target == IoHandleTarget::File);
        Ok(self.out_buffer_capacity.unwrap_or(unset))
    }

    /// `.encoding` getter/setter — the handle's character encoding (`"bin"` for
    /// binary mode). On set, returns the *previous* encoding; on get, the
    /// current one (mirrors the interpreter's `set_handle_encoding`).
    pub(crate) fn encoding_setting(&mut self, set: Option<String>) -> String {
        match set {
            Some(enc) => {
                self.bin = enc == "bin";
                std::mem::replace(&mut self.encoding, enc)
            }
            None => self.encoding.clone(),
        }
    }

    /// `.native-descriptor` — the underlying OS file descriptor. Std streams map
    /// to 0/1/2; file handles report their real `fd` on Unix.
    pub(crate) fn native_descriptor(&self) -> Result<i64, RuntimeError> {
        match self.target {
            IoHandleTarget::Stdin => Ok(0),
            IoHandleTarget::Stdout => Ok(1),
            IoHandleTarget::Stderr => Ok(2),
            _ => {
                #[cfg(unix)]
                {
                    if let Some(ref file) = self.file {
                        use std::os::unix::io::AsRawFd;
                        Ok(file.as_raw_fd() as i64)
                    } else {
                        Err(RuntimeError::new(
                            "native-descriptor: handle has no file descriptor",
                        ))
                    }
                }
                #[cfg(not(unix))]
                {
                    Err(RuntimeError::new(
                        "native-descriptor: not supported on this platform",
                    ))
                }
            }
        }
    }

    /// The local TCP port of a socket handle (a listener or a connected
    /// stream) — `nqp::getport`. `None` for any other kind of handle.
    // Cost: O(1) plus one `getsockname(2)`.
    pub(crate) fn local_port(&self) -> Option<u16> {
        let addr = match (&self.listener, &self.socket) {
            (Some(SocketListener::Tcp(l)), _) => l.local_addr(),
            (_, Some(SocketStream::Tcp(s))) => s.local_addr(),
            _ => return None,
        };
        addr.ok().map(|a| a.port())
    }

    /// The raw OS file descriptor backing this handle, if any. Used by `.lock` /
    /// `.unlock` to place fcntl advisory record locks directly on the fd.
    #[cfg(unix)]
    pub(crate) fn raw_fd(&self) -> Option<i32> {
        use std::os::unix::io::AsRawFd;
        self.file.as_ref().map(|f| f.as_raw_fd())
    }
}

impl Interpreter {
    pub(super) fn seek_handle_value(
        &mut self,
        handle_value: &Value,
        pos: i64,
        mode: i32,
    ) -> Result<i64, RuntimeError> {
        self.with_handle_mut(handle_value, |state| state.seek(pos, mode))
    }

    pub(super) fn tell_handle_value(&mut self, handle_value: &Value) -> Result<i64, RuntimeError> {
        self.with_handle_mut(handle_value, |state| state.tell())
    }

    /// `.lock(:$shared, :$non-blocking)` — place an advisory fcntl record lock
    /// on the underlying fd. A shared (`F_RDLCK`) lock requires the fd to be open
    /// for reading; an exclusive (`F_WRLCK`) lock requires it open for writing,
    /// so locking in the wrong mode yields `EBADF` (the kernel enforces it). On
    /// success returns `True`; on failure (would-block in non-blocking mode, or a
    /// mode mismatch) returns a `Failure` carrying `X::IO::Lock`, matching Raku.
    pub(super) fn lock_handle_value(
        &mut self,
        handle_value: &Value,
        shared: bool,
        non_blocking: bool,
    ) -> Result<Value, RuntimeError> {
        // Pull the raw fd out under a confined borrow, then do the (possibly
        // blocking) fcntl outside the handle table guard.
        #[cfg(unix)]
        {
            let (fd, mode) =
                self.with_handle_mut(handle_value, |state| Ok((state.raw_fd(), state.mode)))?;
            let refusal = |reason: &str| {
                let blocking = if non_blocking { "non-blocking" } else { "blocking" };
                let kind = if shared { "shared" } else { "exclusive" };
                let lock_type = format!("{blocking}, {kind}");
                let attrs = [
                    ("message", format!("Could not obtain {lock_type} lock: {reason}")),
                    ("lock-type", lock_type),
                    ("os-error", reason.to_string()),
                ];
                super::native_io::io_exception_failure_with("X::IO::Lock", attrs)
            };
            // The mode is known here; the kernel would only say `EBADF`.
            if shared && matches!(mode, IoHandleMode::Write | IoHandleMode::Append) {
                return Ok(refusal(
                    "Cannot create a shared lock on a write-only filehandle",
                ));
            }
            if !shared && mode == IoHandleMode::Read {
                return Ok(refusal(
                    "Cannot create a non-shared lock on a read-only filehandle",
                ));
            }
            let Some(fd) = fd else {
                return Ok(refusal("the handle has no file descriptor"));
            };
            let mut fl: libc::flock = unsafe { std::mem::zeroed() };
            fl.l_type = if shared { libc::F_RDLCK } else { libc::F_WRLCK } as libc::c_short;
            fl.l_whence = libc::SEEK_SET as libc::c_short;
            fl.l_start = 0;
            fl.l_len = 0;
            let cmd = if non_blocking {
                libc::F_SETLK
            } else {
                libc::F_SETLKW
            };
            loop {
                let ret = unsafe { libc::fcntl(fd, cmd, &fl) };
                if ret != -1 {
                    return Ok(Value::TRUE);
                }
                let err = std::io::Error::last_os_error();
                // A blocking lock interrupted by a signal must be retried.
                if err.raw_os_error() == Some(libc::EINTR) {
                    continue;
                }
                return Ok(refusal(&format!(
                    "Failed to lock filehandle: {}",
                    err.raw_os_error().unwrap_or(0)
                )));
            }
        }
        #[cfg(not(unix))]
        {
            let _ = (handle_value, shared, non_blocking);
            Err(RuntimeError::new("lock: not supported on this platform"))
        }
    }

    /// `.unlock` — release any advisory record lock held on the handle. Always
    /// returns `True`; releasing an absent lock is a no-op.
    pub(super) fn unlock_handle_value(
        &mut self,
        handle_value: &Value,
    ) -> Result<Value, RuntimeError> {
        #[cfg(unix)]
        {
            let fd = self
                .with_handle_mut_opt(handle_value, |state| Ok(state.raw_fd()))?
                .flatten();
            if let Some(fd) = fd {
                let mut fl: libc::flock = unsafe { std::mem::zeroed() };
                fl.l_type = libc::F_UNLCK as libc::c_short;
                fl.l_whence = libc::SEEK_SET as libc::c_short;
                fl.l_start = 0;
                fl.l_len = 0;
                unsafe { libc::fcntl(fd, libc::F_SETLK, &fl) };
            }
        }
        #[cfg(not(unix))]
        let _ = handle_value;
        Ok(Value::TRUE)
    }


    pub(super) fn handle_eof_value(&mut self, handle_value: &Value) -> Result<bool, RuntimeError> {
        self.with_handle_mut(handle_value, |state| state.eof())
    }

    pub(super) fn set_handle_encoding(
        &mut self,
        handle_value: &Value,
        encoding: Option<String>,
    ) -> Result<String, RuntimeError> {
        self.with_handle_mut(handle_value, |state| Ok(state.encoding_setting(encoding)))
    }

    /// The `Failure` of an open whose `:mode` names no mode, if `args` has one.
    // Cost: O(a), a = arguments.
    pub(super) fn unknown_open_mode(args: &[Value]) -> Option<Value> {
        args.iter().find_map(|arg| match arg.view() {
            ValueView::Pair(name, mode) if name == "mode" && !mode.is_nil() => {
                let mode = mode.to_string_value();
                (!matches!(mode.as_str(), "ro" | "wo" | "rw"))
                    .then(|| RuntimeError::adhoc_failure(&format!("Unknown mode '{mode}'")))
            }
            _ => None,
        })
    }

    #[allow(clippy::type_complexity)]
    pub(super) fn parse_io_flags_values(
        &self,
        args: &[Value],
    ) -> (
        bool,
        bool,
        bool,
        bool,
        bool,
        Vec<Vec<u8>>,
        Option<usize>,
        Option<String>,
        Option<String>,
        bool,
        bool,
        bool,
    ) {
        let mut read = false;
        let mut write = false;
        let mut append = false;
        let mut bin = false;
        let mut chomp = true;
        let mut create = false;
        let mut exclusive = false;
        let mut truncate = false;
        let (mut wo_flag, mut a_flag, mut r_flag) = (false, false, false);
        let mut nl_in: Option<Vec<Vec<u8>>> = None;
        let mut out_buffer: Option<usize> = None;
        let mut nl_out: Option<String> = None;
        let mut enc: Option<String> = None;
        for arg in args {
            if let ValueView::Pair(name, value) = arg.view() {
                let truthy = value.truthy();
                match name.as_str() {
                    "r" => r_flag = truthy,
                    "w" => wo_flag = truthy,
                    // `:rw` == `:mode<rw>, :create` — unlike a bare `:mode<rw>`
                    // (== `:update`), the `:rw` flag creates the file if missing.
                    "rw" => {
                        read = truthy;
                        write = truthy;
                        if truthy {
                            create = true;
                        }
                    }
                    "a" => a_flag = truthy,
                    "append" => append = truthy,
                    // `:update` == `:mode<rw>`; `:ra` == :mode<rw>,:create,:append;
                    // `:rx` == :mode<rw>,:create,:exclusive; `:x` == :mode<wo>,
                    // :create,:exclusive (named-flag spellings of the open modes).
                    "update" => {
                        if truthy {
                            read = true;
                            write = true;
                        }
                    }
                    "ra" => {
                        if truthy {
                            read = true;
                            write = true;
                            create = true;
                            append = true;
                        }
                    }
                    "rx" => {
                        if truthy {
                            read = true;
                            write = true;
                            create = true;
                            exclusive = true;
                        }
                    }
                    "x" => {
                        if truthy {
                            write = true;
                            create = true;
                            exclusive = true;
                        }
                    }
                    "exclusive" => exclusive = truthy,
                    "truncate" => truncate = truthy,
                    "bin" => bin = truthy,
                    "chomp" => chomp = truthy,
                    "create" => create = truthy,
                    "nl-in" => nl_in = Some(crate::runtime::handle_io::parse_nl_in_value(value)),
                    "nl-out" => nl_out = Some(value.to_string_value()),
                    "out-buffer" => out_buffer = crate::runtime::handle_io::parse_out_buffer_size(value),
                    "enc" | "encoding" => {
                        enc = crate::runtime::methods_string_encoding::encoding_option(value)
                    }
                    "mode" => {
                        // :mode<ro> = read-only, :mode<wo> = write-only, :mode<rw> = read-write
                        let mode_str = value.to_string_value();
                        match mode_str.as_str() {
                            "ro" => read = true,
                            "wo" => write = true,
                            "rw" => {
                                read = true;
                                write = true;
                            }
                            _ => {}
                        }
                    }
                    _ => {}
                }
            }
        }
        // The short flags stand for a mode and its options: `:w` is
        // `:mode<wo>, :create, :truncate`, `:a` is `:mode<wo>, :create,
        // :append`, and either with `:r` is `:mode<rw>`, `:create` (and
        // `:append` for `:a`), as `:rw` and `:ra` are.
        if wo_flag || a_flag {
            write = true;
            create = true;
            read |= r_flag;
            append |= a_flag;
            truncate |= wo_flag && !read;
        }
        // `:append` alone names no mode: the handle only reads.
        if !write {
            read = true;
        }
        (
            read,
            write,
            append,
            bin,
            chomp,
            crate::runtime::handle_io::normalize_line_separators(
                nl_in.unwrap_or_else(|| self.io.default_line_separators()),
            ),
            out_buffer,
            nl_out,
            enc,
            create,
            exclusive,
            truncate,
        )
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn open_file_handle(
        &mut self,
        path: &Path,
        read: bool,
        write: bool,
        append: bool,
        bin: bool,
        line_chomp: bool,
        line_separators: Vec<Vec<u8>>,
        out_buffer_capacity: Option<usize>,
        nl_out: Option<String>,
        enc: Option<String>,
        create: bool,
        exclusive: bool,
        truncate: bool,
        display_path: Option<&Path>,
    ) -> Result<Value, RuntimeError> {
        let enc = match enc {
            Some(enc) => {
                self.require_encoding(&enc)?;
                // `.encoding` answers the registered name (`utf8` for `UTF-8`).
                Some(self.io.find_encoding(&enc).map_or(enc, |entry| entry.name.to_string()))
            }
            None => None,
        };
        // The path `-` is the process's standard stream, as in Rakudo: STDOUT to
        // write or append, STDIN to read.
        if display_path.is_some_and(|d| d.as_os_str() == "-") && !(read && write) {
            let (target, mode, name) = if write || append {
                (IoHandleTarget::Stdout, IoHandleMode::Write, "STDOUT")
            } else {
                (IoHandleTarget::Stdin, IoHandleMode::Read, "STDIN")
            };
            return Ok(self.create_handle(target, mode, Some(name.to_string())));
        }
        // Opening a directory as a file handle is an error in Raku: `IO::Handle.open`
        // checks `.d` first and fails with `X::IO::Directory`, naming the path
        // as written.
        if path.is_dir() {
            return Err(native_io::fs_errors::directory_open_error(
                &display_path.unwrap_or(path).to_string_lossy(),
            ));
        }
        // `:append` on a handle that only reads has nothing to append.
        let append = append && write;
        // `:exclusive` asks that the file be created here, so it says nothing
        // without `:create`.
        let exclusive = exclusive && create;
        // `:create`, `:exclusive` and `:truncate` apply to a reading handle too
        // (O_CREAT|O_RDONLY), and `:truncate` to an appending one. Rust's
        // `OpenOptions` rejects these, so prepare the file first and open it
        // plain.
        let needs_write_access = (create || exclusive || truncate) && !write;
        let (create, exclusive, truncate) = if needs_write_access || (append && truncate) {
            let mut pre = fs::OpenOptions::new();
            pre.write(true).truncate(truncate);
            if exclusive {
                pre.create_new(true);
            } else {
                pre.create(create);
            }
            pre.open(path)
                .map_err(|err| native_io::fs_errors::open_failed(path, &err))?;
            (false, false, false)
        } else {
            (create, exclusive, truncate)
        };
        let mut options = fs::OpenOptions::new();
        // No mode creates or empties the file on its own: a missing file opened
        // without `:create` fails, and only `:truncate` drops the old content.
        options
            .read(read)
            .write(write)
            .append(append)
            .create(create)
            .truncate(truncate);
        // :exclusive / :x — fail if the file already exists (O_EXCL). Takes
        // precedence over plain :create so `open(:create, :exclusive)` errors
        // on an existing file instead of opening it.
        if exclusive {
            options.create(false).create_new(true);
        }
        let file = options
            .open(path)
            .map_err(|err| native_io::fs_errors::open_failed(path, &err))?;
        let mode = if read && write {
            IoHandleMode::ReadWrite
        } else if append {
            IoHandleMode::Append
        } else if write {
            IoHandleMode::Write
        } else {
            IoHandleMode::Read
        };
        let mut state = IoHandleState {
            given_nl_in: None,
            target: IoHandleTarget::File,
            mode,
            path: Some(crate::runtime::io_env::stringify_path(display_path.unwrap_or(path))),
            line_separators: crate::runtime::handle_io::normalize_line_separators(line_separators),
            line_chomp,
            encoding: if bin {
                "bin".to_string()
            } else {
                enc.unwrap_or_else(|| "utf8".to_string())
            },
            file: Some(file),
            socket: None,
            listener: None,
            closed: false,
            out_buffer_capacity,
            out_buffer_pending: Vec::new(),
            bin,
            nl_out: nl_out.unwrap_or_else(|| "\n".to_string()),
            bytes_written: 0,
            read_attempted: false,
            stream_hit_eof: false,
            utf16_bom_written: false,
            utf16_detected_be: None,
            pending_words: std::collections::VecDeque::new(),
            close_on_exhaust: false,
            seq_reader: None,
            read_ahead: Vec::new(),
        };
        // For utf16 encoding in write/append mode, write BOM at start
        let enc_lower = state.encoding.to_lowercase();
        let is_utf16_no_endian = enc_lower == "utf-16" || enc_lower == "utf16";
        if is_utf16_no_endian && write {
            // For append mode, only write BOM if file is empty
            let should_write_bom = if append {
                state
                    .file
                    .as_ref()
                    .is_some_and(|f| f.metadata().is_ok_and(|m| m.len() == 0))
            } else {
                true
            };
            if should_write_bom {
                if let Some(ref mut file) = state.file {
                    use std::io::Write;
                    let bom = if cfg!(target_endian = "little") {
                        [0xFF_u8, 0xFE]
                    } else {
                        [0xFE_u8, 0xFF]
                    };
                    let _ = file.write_all(&bom);
                }
                state.utf16_bom_written = true;
            }
        }
        let id = self.io.insert_handle_state(state);
        Ok(self.make_handle_instance_with_bin(id, bin))
    }
}

/// errno of an invalid argument (a negative target position), as `lseek` reports it.
const fn libc_einval() -> i32 {
    22
}

/// MoarVM's `Failed to seek in filehandle: <errno>` (an `X::AdHoc`).
// Cost: O(1).
fn seek_failed(errno: i32) -> RuntimeError {
    RuntimeError::new(format!("Failed to seek in filehandle: {errno}"))
}
