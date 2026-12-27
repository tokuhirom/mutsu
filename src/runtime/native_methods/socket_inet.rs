use crate::runtime::*;
use crate::value::AttrMap;
use crate::value::ValueView;

/// The handle id an `IO::Socket::INET` receiver stands for.
// Cost: O(1).
fn inet_handle(attributes: &AttrMap) -> Result<usize, RuntimeError> {
    match attributes.get("handle").map(Value::view) {
        Some(ValueView::Int(i)) => Ok(i as usize),
        _ => Err(RuntimeError::new("IO::Socket::INET has no handle")),
    }
}

/// What a method answers on a socket that is closed, or one that listens.
// Cost: O(1).
pub(crate) fn socket_not_available() -> RuntimeError {
    RuntimeError::new("Socket not available")
}

/// Refuse any number of positional arguments but one.
// Cost: O(1).
fn one_positional(args: &[Value]) -> Result<(), RuntimeError> {
    use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
    match args.len() {
        1 => Ok(()),
        0 => Err(RuntimeError::new(too_few_positionals(2, Some(2), 1))),
        n => Err(RuntimeError::new(too_many_positionals(2, 2, n + 1))),
    }
}

/// The methods of an `IO::Socket::INET`, each the handler of one row
/// (ADR-11276 §9.158).
impl Interpreter {




    /// `write($buf)`: send the bytes.
    // Cost: O(n), n = bytes sent.
    pub(crate) fn inet_write(&mut self, attributes: &AttrMap, args: &[Value]) -> Result<Value, RuntimeError> {
        one_positional(args)?;
        let buf = &args[0];
        if !self.type_matches_value("Blob", buf) {
            return Err(self.typecheck_binding_parameter_failure("$buf", "Blob", buf));
        }
        let bytes = crate::runtime::native_methods::socket_helpers::extract_bytes(buf).unwrap_or_default();
        self.io.inet_send(inet_handle(attributes)?, &bytes)
    }

    /// `recv($limit?, :bin)`.
    // Cost: O(n), n = bytes received.
    pub(crate) fn inet_recv(&mut self, attributes: &AttrMap, args: &[Value]) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        // Check for :bin named arg
        let mut bin_mode = false;
        let mut max_chars: Option<usize> = None;
        for arg in args {
            match arg.view() {
                ValueView::Int(n) => max_chars = Some(n as usize),
                ValueView::Pair(key, value) if key.as_str() == "bin" => {
                    bin_mode = value.truthy();
                }
                _ => {}
            }
        }
        self.socket_recv(id, max_chars, bin_mode)
    
    }

    /// `read($bytes)`.
    // Cost: O(n), n = bytes read.
    pub(crate) fn inet_read(&mut self, attributes: &AttrMap, args: &[Value]) -> Result<Value, RuntimeError> {
        one_positional(args)?;
        let id = inet_handle(attributes)?;
        let nbytes = args
            .first()
            .map(|v| match v.view() {
                ValueView::Int(i) => i as usize,
                _ => 0,
            })
            .unwrap_or(0);
        self.socket_read_bytes(id, nbytes)
    
    }

    /// `print($string)` / `put($string)`: send the text, `put` with the
    /// socket's line end.
    // Cost: O(n), n = bytes sent.
    pub(crate) fn inet_print(&mut self, attributes: &AttrMap, args: &[Value], newline: bool) -> Result<Value, RuntimeError> {
        one_positional(args)?;
        let mut data = self.render_str_value_checked(&args[0])?;
        let id = inet_handle(attributes)?;
        let handle = self
            .io.io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let encoding = {
            let state = io_handles::read(&handle);
            if newline {
                data.push_str(&state.nl_out);
            }
            state.encoding.clone()
        };
        let bytes = self.encode_with_encoding(&data, &encoding)?;
        self.io.inet_send(id, &bytes)
    }

    /// `get`: the next line.
    // Cost: O(l), l = bytes of the line.
    pub(crate) fn inet_get(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        self.socket_get_line(id)
    }

    /// `lines`.
    // Cost: O(n), n = bytes read.
    pub(crate) fn inet_lines(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        self.socket_lines(id)
    }
}

impl crate::runtime::io_state::IoState {
    /// Send `bytes` over the socket with the handle `id`.
    // Cost: O(n), n = bytes.
    fn inet_send(&mut self, id: usize, bytes: &[u8]) -> Result<Value, RuntimeError> {
        use std::io::Write;
        let handle = self
            .io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let mut state = io_handles::write(&handle);
        let stream = state.socket.as_mut().ok_or_else(socket_not_available)?;
        stream.write_all(bytes).and_then(|()| stream.flush()).map_err(|e| {
            let reason = crate::runtime::native_io::fs_errors::strerror_text(&e);
            RuntimeError::new(format!("Could not send data to socket: {reason}"))
        })?;
        Ok(Value::TRUE)
    }

    /// `getpeername`: the peer address of a connected socket.
    // Cost: O(1).
    pub(crate) fn inet_getpeername(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        let handle = self
            .io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let state = io_handles::read(&handle);
        if state.closed {
            return Err(RuntimeError::new("Socket is closed"));
        }
        if let Some(ref stream) = state.socket {
            let addr = stream
                .peer_addr()
                .map_err(|e| RuntimeError::new(format!("getpeername failed: {}", e)))?;
            Ok(Value::str(addr))
        } else {
            Err(RuntimeError::new("Socket not connected"))
        }
    
    }

    /// `native-descriptor`: the number of the system's file descriptor, -1
    /// where there is none.
    // Cost: O(1).
    pub(crate) fn inet_native_descriptor(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        let handle = self
            .io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let state = io_handles::read(&handle);
        if state.closed {
            return Err(socket_not_available());
        }
        #[cfg(unix)]
        let descriptor = {
            use std::os::unix::io::AsRawFd;
            match (&state.socket, &state.listener) {
                (Some(SocketStream::Tcp(stream)), _) => stream.as_raw_fd(),
                (Some(SocketStream::Unix(stream)), _) => stream.as_raw_fd(),
                (None, Some(SocketListener::Tcp(listener))) => listener.as_raw_fd(),
                (None, Some(SocketListener::Unix(listener))) => listener.as_raw_fd(),
                (None, None) => -1,
            }
        };
        #[cfg(not(unix))]
        let descriptor = -1;
        Ok(Value::int(descriptor as i64))
    }

    /// `close`.
    // Cost: O(1).
    pub(crate) fn inet_close(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        let handle = self
            .io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let mut guard = io_handles::write(&handle);
        let state = &mut *guard;
        if std::mem::replace(&mut state.closed, true) {
            return Err(RuntimeError::new("Not connected!"));
        }
        state.socket = None;
        state.listener = None;
        Ok(Value::TRUE)
    
    }

    /// `accept`: wait for a connection and answer a socket for it.
    // Cost: O(1) plus the wait for a connection.
    pub(crate) fn inet_accept(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        // Take listener out temporarily to avoid borrow issues
        let (listener, line_separators, closed) = {
            let handle = self
                .io_handles()
                .get(id)
                .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
            let mut guard = io_handles::write(&handle);
            let state = &mut *guard;
            (
                state.listener.as_ref().and_then(|l| l.try_clone().ok()),
                state.line_separators.clone(),
                state.closed,
            )
        };
        if closed {
            return Err(socket_not_available());
        }
        let refused = |e: std::io::Error| {
            let reason = crate::runtime::native_io::fs_errors::strerror_text(&e);
            RuntimeError::new(format!("Could not accept socket connection: {reason}"))
        };
        let listener = listener
            .ok_or_else(|| RuntimeError::new("Could not accept socket connection: Invalid argument"))?;
        let stream = listener.accept().map_err(refused)?;
        // Create a new handle for the accepted connection
        let mut state = crate::runtime::methods_collection_ops::socket_handle(Some(stream), None);
        state.line_separators = line_separators;
        let new_id = self.insert_handle_state(state);
        let mut attrs = HashMap::new();
        attrs.insert("handle".to_string(), Value::int(new_id as i64));
        Ok(Value::make_instance(
            crate::sym!("IO::Socket::INET"),
            attrs,
        ))
    
    }

    /// `nl-in`: the line separators.
    // Cost: O(s), s = separators.
    pub(crate) fn inet_nl_in(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        // Getter for nl-in
        let id = inet_handle(attributes)?;
        let handle = self
            .io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let state = io_handles::read(&handle);
        let seps: Vec<Value> = state
            .line_separators
            .iter()
            .map(|s| Value::str(String::from_utf8_lossy(s).to_string()))
            .collect();
        if seps.len() == 1 {
            Ok(seps.into_iter().next().unwrap_or(Value::str_from("\n")))
        } else {
            Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(seps)),
                ArrayKind::ItemArray,
            ))
        }
    
    }

    /// `nl-out`: what `put` adds.
    // Cost: O(n), n = length of the answer.
    pub(crate) fn inet_nl_out(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        self.inet_text_setting(attributes, |state| &state.nl_out)
    }

    /// `encoding`: how text is sent and received.
    // Cost: O(n), n = length of the answer.
    pub(crate) fn inet_encoding(&mut self, attributes: &AttrMap) -> Result<Value, RuntimeError> {
        self.inet_text_setting(attributes, |state| &state.encoding)
    }

    // Cost: O(n), n = length of the answer.
    fn inet_text_setting(
        &mut self,
        attributes: &AttrMap,
        setting: fn(&IoHandleState) -> &str,
    ) -> Result<Value, RuntimeError> {
        let id = inet_handle(attributes)?;
        let handle = self
            .io_handles()
            .get(id)
            .ok_or_else(|| RuntimeError::new("Invalid socket handle"))?;
        let state = io_handles::read(&handle);
        Ok(Value::str_from(setting(&state)))
    }
}
