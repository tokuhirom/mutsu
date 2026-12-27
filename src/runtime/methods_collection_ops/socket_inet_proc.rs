use super::*;
use crate::value::ValueView;

/// The line ends an `IO::Socket` takes when it is given none.
// Cost: O(1).
pub(crate) fn socket_line_separators() -> Vec<Vec<u8>> {
    vec![b"\n".to_vec(), b"\r\n".to_vec()]
}

impl Interpreter {
    /// IO::Socket::INET.new — handles both :listen (server) and client modes.
    /// The real bind/connect writes only VM-owned `io_handles` state (via
    /// `insert_handle_state`, the same shape as the already-native
    /// `IO::Path.open`), so the VM's `.new` fast path calls this directly — one
    /// implementation shared with the interpreter's `dispatch_new` arm.
    pub(crate) fn dispatch_socket_inet_new(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut host = String::new();
        let mut localhost = String::new();
        let mut port: u16 = 0;
        let mut localport: u16 = 0;
        let mut listen = false;
        let mut family: Option<i64> = None;
        let mut encoding = "utf8".to_string();
        let mut nl_out = "\n".to_string();
        let mut line_separators = socket_line_separators();

        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "host" => host = value.to_string_value(),
                    "localhost" => localhost = value.to_string_value(),
                    "port" => {
                        let raw = match value.view() {
                            ValueView::Int(i) => i,
                            ValueView::Num(f) => f as i64,
                            _ => value.to_string_value().parse::<i64>().unwrap_or(0),
                        };
                        if !(0..=65535).contains(&raw) {
                            return Err(RuntimeError::new(format!(
                                "Failed to create socket: invalid port {}",
                                raw
                            )));
                        }
                        port = raw as u16;
                    }
                    "localport" => {
                        let raw = match value.view() {
                            ValueView::Int(i) => i,
                            ValueView::Num(f) => f as i64,
                            _ => value.to_string_value().parse::<i64>().unwrap_or(0),
                        };
                        if !(0..=65535).contains(&raw) {
                            return Err(RuntimeError::new(format!(
                                "Failed to create socket: invalid port {}",
                                raw
                            )));
                        }
                        localport = raw as u16;
                    }
                    "listen" => listen = value.truthy(),
                    "encoding" => encoding = value.to_string_value(),
                    "nl-out" => nl_out = value.to_string_value(),
                    "nl-in" => {
                        line_separators = crate::runtime::handle_io::parse_nl_in_value(value);
                    }
                    "family" => {
                        family = Some(match value.view() {
                            ValueView::Int(i) => i,
                            ValueView::Enum { value: v, .. } => v.as_i64(),
                            _ => value.to_string_value().parse::<i64>().unwrap_or(0),
                        });
                    }
                    _ => {}
                }
            }
        }

        // Validate family if provided — must match a known ProtocolFamily value
        if let Some(f) = family {
            let valid_families = [0, 1, 2, 3, 4]; // PF_UNSPEC, PF_INET, PF_INET6, PF_LOCAL/PF_UNIX, PF_MAX
            if !valid_families.contains(&f) {
                return Err(RuntimeError::new(format!(
                    "Failed to create socket: unsupported family {}",
                    f
                )));
            }
        }

        // A `host:port` string is ALWAYS split, even when `:port` is also given
        // — rakudo's `IO::Socket::INET.new` splits the host and only defaults
        // the port from it (`%args<port> //= $port`), so an explicit `:port`
        // wins but the host never keeps its `:port` suffix. HTTP::UserAgent
        // passes both (`$request.host` is "localhost:8080" and `$request.port`
        // is 8080), which used to be resolved as "localhost:8080:8080".
        if !host.is_empty() {
            let (parsed_host, parsed_port) = crate::runtime::methods_collection_ops::tail_rotate::split_host_port_literal(&host);
            if let Some(p) = parsed_port {
                host = parsed_host;
                if port == 0 {
                    port = p;
                }
            }
        }
        if !localhost.is_empty() {
            let (parsed_host, parsed_port) = crate::runtime::methods_collection_ops::tail_rotate::split_host_port_literal(&localhost);
            if let Some(p) = parsed_port {
                localhost = parsed_host;
                if localport == 0 {
                    localport = p;
                }
            }
        }

        if listen {
            // Server mode: bind and listen
            #[cfg(unix)]
            if family == Some(3) {
                // PF_UNIX / PF_LOCAL
                let path = if !localhost.is_empty() {
                    localhost
                } else if !host.is_empty() {
                    host
                } else {
                    return Err(RuntimeError::new("PF_UNIX listen requires a socket path"));
                };
                let listener = std::os::unix::net::UnixListener::bind(&path).map_err(|e| {
                    RuntimeError::new(format!("Failed to bind UNIX socket '{}': {}", path, e))
                })?;
                let state = IoHandleState {
                    given_nl_in: None,
                    target: IoHandleTarget::Socket,
                    mode: IoHandleMode::ReadWrite,
                    path: Some(path.clone()),
                    line_separators: line_separators.clone(),
                    line_chomp: true,
                    encoding: encoding.clone(),
                    file: None,
                    socket: None,
                    listener: Some(SocketListener::Unix(listener)),
                    closed: false,
                    out_buffer_capacity: None,
                    out_buffer_pending: Vec::new(),
                    bin: false,
                    nl_out: nl_out.clone(),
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
                let id = self.io.insert_handle_state(state);
                let mut attrs = HashMap::new();
                attrs.insert("handle".to_string(), Value::int(id as i64));
                attrs.insert("localport".to_string(), Value::int(0i64));
                attrs.insert("localhost".to_string(), Value::str(path));
                return Ok(Value::make_instance(
                    crate::sym!("IO::Socket::INET"),
                    attrs,
                ));
            }
            let bind_addr = if localhost.is_empty() {
                format!("0.0.0.0:{}", localport)
            } else {
                format!("{}:{}", localhost, localport)
            };
            let listener = std::net::TcpListener::bind(&bind_addr).map_err(|e| {
                RuntimeError::new(format!(
                    "Could not bind socket: {}",
                    crate::runtime::tcp_core::TcpBindError::strerror(&e)
                ))
            })?;
            let actual_port = listener.local_addr().map(|a| a.port()).unwrap_or(localport);
            let state = IoHandleState {
                given_nl_in: None,
                target: IoHandleTarget::Socket,
                mode: IoHandleMode::ReadWrite,
                path: None,
                line_separators: line_separators.clone(),
                line_chomp: true,
                encoding: encoding.clone(),
                file: None,
                socket: None,
                listener: Some(SocketListener::Tcp(listener)),
                closed: false,
                out_buffer_capacity: None,
                out_buffer_pending: Vec::new(),
                bin: false,
                nl_out: nl_out.clone(),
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
            let id = self.io.insert_handle_state(state);
            let mut attrs = HashMap::new();
            attrs.insert("handle".to_string(), Value::int(id as i64));
            attrs.insert("localport".to_string(), Value::int(actual_port as i64));
            attrs.insert(
                "localhost".to_string(),
                Value::str(if localhost.is_empty() {
                    "0.0.0.0".to_string()
                } else {
                    localhost
                }),
            );
            Ok(Value::make_instance(
                crate::sym!("IO::Socket::INET"),
                attrs,
            ))
        } else {
            // Client mode: connect
            #[cfg(unix)]
            if family == Some(3) {
                // PF_UNIX / PF_LOCAL
                let path = if !host.is_empty() {
                    host
                } else {
                    return Err(RuntimeError::new("PF_UNIX connect requires a socket path"));
                };
                let stream = std::os::unix::net::UnixStream::connect(&path).map_err(|e| {
                    RuntimeError::new(format!(
                        "Failed to connect to UNIX socket '{}': {}",
                        path, e
                    ))
                })?;
                let state = IoHandleState {
                    given_nl_in: None,
                    target: IoHandleTarget::Socket,
                    mode: IoHandleMode::ReadWrite,
                    path: None,
                    line_separators: line_separators.clone(),
                    line_chomp: true,
                    encoding: encoding.clone(),
                    file: None,
                    socket: Some(SocketStream::Unix(stream)),
                    listener: None,
                    closed: false,
                    out_buffer_capacity: None,
                    out_buffer_pending: Vec::new(),
                    bin: false,
                    nl_out: nl_out.clone(),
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
                let id = self.io.insert_handle_state(state);
                let mut attrs = HashMap::new();
                attrs.insert("handle".to_string(), Value::int(id as i64));
                attrs.insert("host".to_string(), Value::str(path));
                attrs.insert("port".to_string(), Value::int(port as i64));
                return Ok(Value::make_instance(
                    crate::sym!("IO::Socket::INET"),
                    attrs,
                ));
            }
            if host.is_empty() {
                host = "127.0.0.1".to_string();
            }
            let socket = self
                .io
                .dispatch_socket_connect(&[Value::str(host), Value::int(port as i64)])?;
            self.with_handle_mut(&socket, |state| {
                state.encoding = encoding;
                state.nl_out = nl_out;
                state.line_separators = line_separators;
                Ok(())
            })?;
            Ok(socket)
        }
    }

    /// Replay the deferred `Proc::Async` taps that a settled promise stands for.
    ///
    /// The direct case is a promise whose own result is the `Proc` — that is
    /// `$proc.start`, and it is what `await $promise` / `$promise.result` see.
    /// A `Promise.allof`/`anyof` composite resolves to a plain `True`, so its
    /// components' taps would never be replayed even though awaiting the
    /// composite is exactly how `Test::Util`'s `doesn't-hang` (and any
    /// "run it, but give up after N seconds" idiom) waits for the child. Walk
    /// the registered sources and replay every one that has already settled;
    /// a still-`Planned` source has produced no `Proc` yet, and re-awaiting it
    /// here would reintroduce the hang the composite exists to avoid.
    pub(in crate::runtime) fn replay_settled_proc_taps(
        &mut self,
        promise: &crate::value::SharedPromise,
        result: &Value,
    ) {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = result.view()
            && class_name == crate::sym!("Proc")
        {
            self.replay_proc_taps(&attributes);
            return;
        }
        let Some((_, sources)) =
            super::super::native_methods::take_promise_combinator_sources(promise)
        else {
            return;
        };
        for source in sources {
            if !source.is_resolved() {
                continue;
            }
            let (source_result, _, _) = source.wait();
            self.replay_settled_proc_taps(&source, &source_result);
        }
    }

    /// Replay deferred Proc::Async taps on the main thread.
    /// Called when a Proc result is retrieved via .result or await.
    pub(in crate::runtime) fn replay_proc_taps(
        &mut self,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
    ) {
        let mut stdout_taps = match attributes.as_map().get(crate::sym!("stdout_taps")).map(Value::view) {
            Some(ValueView::Array(taps, ..)) => taps.to_vec(),
            _ => Vec::new(),
        };
        let mut stderr_taps = match attributes.as_map().get(crate::sym!("stderr_taps")).map(Value::view) {
            Some(ValueView::Array(taps, ..)) => taps.to_vec(),
            _ => Vec::new(),
        };
        if let Some(ValueView::Int(sid)) =
            attributes.as_map().get(crate::sym!("stdout_supply_id")).map(Value::view)
        {
            let live = super::super::native_methods::get_supply_taps(sid as u64);
            if !live.is_empty() {
                stdout_taps = live;
            }
        }
        if let Some(ValueView::Int(sid)) =
            attributes.as_map().get(crate::sym!("stderr_supply_id")).map(Value::view)
        {
            let live = super::super::native_methods::get_supply_taps(sid as u64);
            if !live.is_empty() {
                stderr_taps = live;
            }
        }
        let collected_stdout = match attributes.as_map().get(crate::sym!("collected_stdout")).map(Value::view) {
            Some(ValueView::Str(s)) => s.to_string(),
            _ => String::new(),
        };
        let collected_stderr = match attributes.as_map().get(crate::sym!("collected_stderr")).map(Value::view) {
            Some(ValueView::Str(s)) => s.to_string(),
            _ => String::new(),
        };
        let mut supply_taps = match attributes.as_map().get(crate::sym!("supply_taps")).map(Value::view) {
            Some(ValueView::Array(taps, ..)) => taps.to_vec(),
            _ => Vec::new(),
        };
        if let Some(ValueView::Int(sid)) = attributes.as_map().get(crate::sym!("supply_id")).map(Value::view) {
            let live = super::super::native_methods::get_supply_taps(sid as u64);
            if !live.is_empty() {
                supply_taps = live;
            }
        }
        let collected_merged = match attributes.as_map().get(crate::sym!("collected_merged")).map(Value::view) {
            Some(ValueView::Str(s)) => s.to_string(),
            _ => format!("{}{}", collected_stdout, collected_stderr),
        };

        let stdout_sid = match attributes.as_map().get(crate::sym!("stdout_supply_id")).map(Value::view) {
            Some(ValueView::Int(sid)) => Some(sid as u64),
            _ => None,
        };
        let stderr_sid = match attributes.as_map().get(crate::sym!("stderr_supply_id")).map(Value::view) {
            Some(ValueView::Int(sid)) => Some(sid as u64),
            _ => None,
        };

        let flag = |key: &str, unset: bool| attributes.as_map().get(key).map_or(unset, Value::truthy);
        let stdout_mode = (flag("stdout_bin", false), flag("stdout_nl", true));
        let stderr_mode = (flag("stderr_bin", false), flag("stderr_nl", true));
        self.replay_proc_output(stdout_sid, &stdout_taps, collected_stdout, stdout_mode);
        self.replay_proc_output(stderr_sid, &stderr_taps, collected_stderr, stderr_mode);

        let merged_sid = match attributes.as_map().get(crate::sym!("supply_id")).map(Value::view) {
            Some(ValueView::Int(sid)) => Some(sid as u64),
            _ => None,
        };
        // The merged `.Supply` now has a live channel of its own, fed by both
        // reader threads (see `native_proc_async.rs`). When a consumer took that
        // channel — the react drive loop, or a pre-`.start()` `.tap()`'s pump —
        // every chunk has already been delivered, and a `whenever` also
        // registers an ordinary tap, so replaying `collected_merged` here would
        // deliver the whole output a second time. Same recorded-fact guard the
        // per-stream `replay_proc_output` uses.
        let merged_live = merged_sid
            .map(super::super::native_methods::is_supply_live_tapped)
            .unwrap_or(false);
        let merged_first_replay = merged_sid
            .map(super::super::native_methods::mark_supply_replayed)
            .unwrap_or(true);
        if merged_live {
            return;
        }
        // Nobody took the merged channel, so this replay is the delivery path:
        // release the parked receiver rather than pinning a second copy of the
        // whole child output until the interpreter exits.
        if let Some(sid) = merged_sid {
            super::super::native_methods::discard_supply_channel(sid);
        }
        if merged_first_replay && !collected_merged.is_empty() && !supply_taps.is_empty() {
            for tap in &supply_taps {
                let _ = self.call_sub_value(
                    tap.clone(),
                    vec![Value::str(collected_merged.clone())]);
            }
        }
    }

    /// Replay one Proc::Async output stream (stdout or stderr) to its value and
    /// `quit` taps. The raw bytes captured by the reader thread are decoded with
    /// the stream's effective encoding (`get_supply_enc`); on a decode error the
    /// registered `quit =>` handlers fire, matching Rakudo's "Supply quit on
    /// encoding error" behaviour (roast S17-procasync/encoding.t).
    /// `(bin, translate_nl)` is how the stream was asked for.
    fn replay_proc_output(
        &mut self,
        sid: Option<u64>,
        value_taps: &[Value],
        fallback: String,
        (bin, translate_nl): (bool, bool),
    ) {
        use super::super::native_methods::{
            get_supply_done_taps, get_supply_enc, get_supply_quit_taps, is_supply_live_tapped, mark_supply_replayed,
            take_supply_collected_bytes,
        };
        // Replay is once-per-stream: a second `await`/`.result` on the same Proc
        // must not deliver the collected output to the taps again.
        if let Some(sid) = sid
            && !mark_supply_replayed(sid)
        {
            return;
        }
        // A tap registered before `.start` already drained this stream live, one
        // chunk at a time, and fired its `quit =>` handler inline if the stream
        // ended in a decode error — see `mark_supply_live_tapped`'s doc comment.
        // Redelivering the collected bytes here would duplicate everything the
        // live pump already sent.
        if let Some(sid) = sid
            && is_supply_live_tapped(sid)
        {
            let _ = take_supply_collected_bytes(sid);
            return;
        }
        let (text, quit_reason) = match sid {
            Some(sid) => {
                let enc = get_supply_enc(sid).unwrap_or_else(|| "utf-8".to_string());
                match take_supply_collected_bytes(sid) {
                    Some(raw) if bin => {
                        if !raw.is_empty() {
                            let chunk = super::super::native_proc_async_stream::make_buf_value(&raw);
                            for tap in value_taps {
                                let _ = self.call_sub_value(tap.clone(), vec![chunk.clone()]);
                            }
                        }
                        (String::new(), None)
                    }
                    Some(raw) => self.decode_proc_stream(&raw, &enc, translate_nl),
                    // No raw bytes captured (e.g. binary mode): use the string the
                    // reader thread already collected.
                    None => (fallback, None),
                }
            }
            None => (fallback, None),
        };
        if !text.is_empty() {
            // A tap on a `.lines` view gets the stream line by line.
            let line_modes = sid
                .map(super::super::native_methods::get_supply_tap_line_modes)
                .filter(|modes| modes.len() == value_taps.len())
                .unwrap_or_else(|| vec![None; value_taps.len()]);
            for (tap, line_mode) in value_taps.iter().zip(line_modes) {
                match line_mode {
                    Some(chomp) => {
                        for line in super::super::native_methods::split_supply_chunks_into_lines(
                            &[Value::str(text.clone())],
                            chomp,
                        ) {
                            let _ = self.call_sub_value(tap.clone(), vec![line]);
                        }
                    }
                    None => {
                        let _ = self.call_sub_value(tap.clone(), vec![Value::str(text.clone())]);
                    }
                }
            }
        }
        if let Some(sid) = sid {
            if let Some(reason) = quit_reason {
                for quit_tap in get_supply_quit_taps(sid) {
                    let _ = self.call_supply_quit_handler(quit_tap, reason.clone());
                }
            } else {
                // The stream ended cleanly: now (not at tap time) it is done.
                for done_tap in get_supply_done_taps(sid) {
                    if !done_tap.is_nil() {
                        let _ = self.call_sub_value(done_tap, Vec::new());
                    }
                }
            }
        }
    }

    /// Decode a Proc::Async output stream's raw bytes. Returns the decoded text
    /// (up to a decode error) and an optional quit reason when the stream
    /// contains bytes that are invalid for its encoding.
    // Cost: O(n), n = raw.len().
    fn decode_proc_stream(&self, raw: &[u8], enc: &str, translate_nl: bool) -> (String, Option<Value>) {
        use super::super::native_proc_async_stream::{decode_quit_reason, decode_whole};
        if let Some(codec) = crate::builtins::stream_decoder::Codec::from_label(enc) {
            return decode_whole(raw, codec, translate_nl);
        }
        match self.decode_with_encoding(raw, enc) {
            Ok(s) if translate_nl => (s.replace("\r\n", "\n"), None),
            Ok(s) => (s, None),
            Err(e) => (String::new(), Some(decode_quit_reason(e))),
        }
    }

}

impl crate::runtime::type_state::TypeState {
    /// Returns Some(class_name) if target is Promise or a Promise subclass package.
    pub(in crate::runtime) fn promise_class_name(&mut self, target: &Value) -> Option<String> {
        match target.view() {
            ValueView::Package(name) => {
                if name == crate::sym!("Promise") {
                    Some("Promise".to_string())
                } else if self
                    .class_mro(name.as_str())
                    .contains(&crate::sym!("Promise"))
                {
                    // Keep the raw (possibly ADR-0047-mangled, e.g.
                    // `Meows\u{0}<decl-id>` for a `my class`) internal storage
                    // name here, consistent with how `ValueView::Instance`
                    // stores its `class_name` — every internal comparison
                    // (`class_mro`, `isa_check`, another `.isa(Meows)` whose
                    // `Meows` argument resolves to the same mangled key) must
                    // see the same representation on both sides. Only
                    // *display* sites (`.^name`, `.WHAT`'s `Package` value)
                    // strip the mangling, via `user_facing_type_name`.
                    Some(name.resolve())
                } else {
                    None
                }
            }
            _ => None,
        }
    }
}
