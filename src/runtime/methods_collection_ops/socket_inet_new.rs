//! Making an `IO::Socket::INET`: `.new`, `.connect` and `.listen`, what each
//! accepts, and the attributes the socket answers for afterwards.

use super::tail_rotate::split_host_port_literal;
use super::*;
use crate::builtin_enum_consts::PROTOCOL_FAMILY;
use crate::builtin_enum_values::BuiltinEnumValueExt;
use crate::runtime::native_io::fs_errors::strerror_text;
use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
use crate::value::ValueView;

/// `PF_UNIX`, `PF_LOCAL`.
#[cfg(unix)]
const UNIX_FAMILY: i64 = 3;

/// How long a connect may take.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);

/// The line ends an `IO::Socket` takes when it is given none.
// Cost: O(1).
fn socket_line_separators() -> Vec<Vec<u8>> {
    vec![b"\n".to_vec(), b"\r\n".to_vec()]
}

// Cost: O(1).
fn nothing_given() -> RuntimeError {
    RuntimeError::new(
        "Nothing given for new socket to connect or bind to. Invalid arguments to .new?",
    )
}

/// The text of a refused port: `shown` is how the value prints, `(Int)` when
/// there is none.
// Cost: O(1).
pub(crate) fn invalid_port(shown: &str) -> RuntimeError {
    RuntimeError::new(format!("Invalid port {shown}. Must be 0..65535"))
}

/// The port number `given`, which must be there and in range.
// Cost: O(1).
fn checked_port(given: Option<i64>) -> Result<u16, RuntimeError> {
    let Some(given) = given else {
        return Err(invalid_port("(Int)"));
    };
    u16::try_from(given).map_err(|_| invalid_port(&given.to_string()))
}

/// The addresses of `host`, those of `family` alone when it is `PF_INET` or
/// `PF_INET6`.
// Cost: O(a), a = the host's addresses, plus the name lookup.
fn resolve(host: &str, port: u16, family: i64) -> Result<Vec<std::net::SocketAddr>, RuntimeError> {
    let name = host
        .strip_prefix('[')
        .and_then(|h| h.strip_suffix(']'))
        .unwrap_or(host);
    let addrs: Vec<_> = (name, port)
        .to_socket_addrs()
        .map_err(|e| unresolved_host(name, family, &e))?
        .filter(|addr| match family {
            1 => addr.is_ipv4(),
            2 => addr.is_ipv6(),
            _ => true,
        })
        .collect();
    if addrs.is_empty() {
        return Err(RuntimeError::new(format!(
            "Failed to resolve host name '{name}' with family {family}."
        )));
    }
    Ok(addrs)
}

/// The error of a host name that has no address.
// Cost: O(n), n = length of the texts.
pub(crate) fn unresolved_host(host: &str, family: i64, error: &std::io::Error) -> RuntimeError {
    let text = strerror_text(error);
    let text = text
        .strip_prefix("failed to lookup address information: ")
        .unwrap_or(&text);
    RuntimeError::new(format!(
        "Failed to resolve host name '{host}' with family {family}.\nError: {text}"
    ))
}

/// The arguments of `IO::Socket::INET.new`.
struct InetArgs {
    host: Option<String>,
    port: Option<i64>,
    localhost: Option<String>,
    localport: Option<i64>,
    listen: bool,
    family: Value,
    backlog: Option<Value>,
    encoding: String,
    nl_out: String,
    line_separators: Vec<Vec<u8>>,
}

impl InetArgs {
    // Cost: O(1).
    fn new() -> Self {
        Self {
            host: None,
            port: None,
            localhost: None,
            localport: None,
            listen: false,
            family: PROTOCOL_FAMILY.variant_value(0),
            backlog: None,
            encoding: "utf8".to_string(),
            nl_out: "\n".to_string(),
            line_separators: socket_line_separators(),
        }
    }

    // Cost: O(1).
    fn family_number(&self) -> i64 {
        self.family.to_f64() as i64
    }

    /// The I/O handle of the socket, connected (`stream`) or `listener`.
    // Cost: O(s), s = line separators.
    fn handle(&self, stream: Option<SocketStream>, listener: Option<SocketListener>) -> IoHandleState {
        let mut state = socket_handle(stream, listener);
        state.line_separators = self.line_separators.clone();
        state.encoding = self.encoding.clone();
        state.nl_out = self.nl_out.clone();
        state
    }

    /// The attributes the socket answers for.
    // Cost: O(1).
    fn attributes(&self, handle_id: usize) -> HashMap<String, Value> {
        let mut attrs = HashMap::new();
        attrs.insert("handle".to_string(), Value::int(handle_id as i64));
        attrs.insert("family".to_string(), self.family.clone());
        if let Some(backlog) = &self.backlog {
            attrs.insert("backlog".to_string(), backlog.clone());
        }
        attrs
    }
}

/// The I/O handle of a socket with the default settings.
// Cost: O(1).
pub(crate) fn socket_handle(
    stream: Option<SocketStream>,
    listener: Option<SocketListener>,
) -> IoHandleState {
    IoHandleState {
        given_nl_in: None,
        target: IoHandleTarget::Socket,
        mode: IoHandleMode::ReadWrite,
        path: None,
        line_separators: socket_line_separators(),
        line_chomp: true,
        encoding: "utf8".to_string(),
        file: None,
        socket: stream,
        listener,
        closed: false,
        out_buffer_capacity: None,
        out_buffer_pending: Vec::new(),
        bin: false,
        nl_out: "\n".to_string(),
        bytes_written: 0,
        read_attempted: false,
        stream_hit_eof: false,
        utf16_bom_written: false,
        utf16_detected_be: None,
        pending_words: std::collections::VecDeque::new(),
        close_on_exhaust: false,
        seq_reader: None,
        read_ahead: Vec::new(),
    }
}

// Cost: O(a), a = attributes.
fn inet_socket(attrs: HashMap<String, Value>) -> Value {
    Value::make_instance(crate::sym!("IO::Socket::INET"), attrs)
}

impl Interpreter {
    /// `IO::Socket::INET.new`: a listening socket with `:listen`, otherwise one
    /// connected to `:host`. The real bind/connect writes only VM-owned
    /// `io_handles` state (via `insert_handle_state`, the same shape as the
    /// already-native `IO::Path.open`), so the VM's `.new` fast path calls this
    /// directly — one implementation shared with the interpreter's
    /// `dispatch_new` arm.
    // Cost: O(a), a = arguments, plus the name lookup and the connect.
    pub(crate) fn dispatch_socket_inet_new(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut given = self.inet_new_arguments(args)?;
        #[cfg(unix)]
        if given.family_number() == UNIX_FAMILY {
            return self.unix_socket_new(given);
        }
        // A `host:port` string is ALWAYS split, even when `:port` is also given
        // — rakudo's `IO::Socket::INET.new` splits the host and only defaults
        // the port from it (`%args<port> //= $port`), so an explicit `:port`
        // wins but the host never keeps its `:port` suffix. HTTP::UserAgent
        // passes both (`$request.host` is "localhost:8080" and `$request.port`
        // is 8080), which used to be resolved as "localhost:8080:8080".
        for (host, port) in [
            (&mut given.host, &mut given.port),
            (&mut given.localhost, &mut given.localport),
        ] {
            if let Some(name) = host
                && let (split, Some(from_host)) = split_host_port_literal(name)
            {
                *name = split;
                port.get_or_insert(from_host as i64);
            }
        }
        if given.listen {
            self.inet_new_listener(&given)
        } else {
            self.inet_new_connection(&given)
        }
    }

    /// Read the arguments of `IO::Socket::INET.new`.
    // Cost: O(a), a = arguments.
    fn inet_new_arguments(&mut self, args: &[Value]) -> Result<InetArgs, RuntimeError> {
        let mut given = InetArgs::new();
        for arg in args {
            let ValueView::Pair(key, value) = arg.view() else {
                return Err(RuntimeError::new(
                    "Default constructor for 'IO::Socket::INET' only takes named arguments",
                ));
            };
            let value = value.deref_container();
            let set = crate::runtime::types::value_is_defined(&value);
            match key.as_str() {
                // `new` is a multi over `Str :$host, Int :$port` and
                // `Str :$localhost, Int :$localport`: another type leaves no
                // candidate that opens anything.
                "host" | "localhost" if set => {
                    if !self.type_matches_value("Str", &value) {
                        return Err(nothing_given());
                    }
                    let name = Some(value.to_string_value());
                    if key.as_str() == "host" {
                        given.host = name;
                    } else {
                        given.localhost = name;
                    }
                }
                "port" | "localport" if set => {
                    if !self.type_matches_value("Int", &value) {
                        return Err(nothing_given());
                    }
                    // A number that does not fit is out of range as well.
                    let number = crate::runtime::seq_helpers::allomorph_number(&value);
                    let number = number.as_int().ok_or_else(|| invalid_port(&value.to_string_value()))?;
                    if key.as_str() == "port" {
                        given.port = Some(number);
                    } else {
                        given.localport = Some(number);
                    }
                }
                "listen" => given.listen = value.truthy(),
                "backlog" if set => given.backlog = Some(value),
                "encoding" if set => given.encoding = value.to_string_value(),
                "nl-out" if set => given.nl_out = value.to_string_value(),
                "nl-in" if set => {
                    given.line_separators = crate::runtime::handle_io::parse_nl_in_value(&value);
                }
                "family" if set => given.family = protocol_family(value)?,
                _ => {}
            }
        }
        Ok(given)
    }

    // Cost: O(1) plus the bind.
    fn inet_new_listener(&mut self, given: &InetArgs) -> Result<Value, RuntimeError> {
        let port = checked_port(given.localport)?;
        let addrs = match given.localhost.as_deref() {
            Some(host) if !host.is_empty() => resolve(host, port, given.family_number())?,
            _ => vec![(std::net::Ipv4Addr::UNSPECIFIED, port).into()],
        };
        let listener = std::net::TcpListener::bind(addrs.as_slice()).map_err(|e| {
            RuntimeError::new(format!("Could not bind socket: {}", strerror_text(&e)))
        })?;
        let port = listener.local_addr().map(|a| a.port()).unwrap_or(port);
        let state = given.handle(None, Some(SocketListener::Tcp(listener)));
        let mut attrs = given.attributes(self.io.insert_handle_state(state));
        attrs.insert("localport".to_string(), Value::int(port as i64));
        attrs.insert("listening".to_string(), Value::TRUE);
        if let Some(host) = &given.localhost {
            attrs.insert("localhost".to_string(), Value::str(host.clone()));
        }
        Ok(inet_socket(attrs))
    }

    // Cost: O(a), a = the host's addresses, plus the name lookup and the connect.
    fn inet_new_connection(&mut self, given: &InetArgs) -> Result<Value, RuntimeError> {
        let Some(host) = given.host.as_deref().filter(|host| !host.is_empty()) else {
            return Err(nothing_given());
        };
        let port = checked_port(given.port)?;
        let addrs = resolve(host, port, given.family_number())?;
        let mut connected = Err(std::io::Error::from(std::io::ErrorKind::ConnectionRefused));
        for addr in addrs {
            connected = std::net::TcpStream::connect_timeout(&addr, CONNECT_TIMEOUT);
            if connected.is_ok() {
                break;
            }
        }
        let stream = connected.map_err(|e| {
            RuntimeError::new(format!("Could not connect to socket: {}", strerror_text(&e)))
        })?;
        let state = given.handle(Some(SocketStream::Tcp(stream)), None);
        let mut attrs = given.attributes(self.io.insert_handle_state(state));
        attrs.insert("host".to_string(), Value::str(host.to_string()));
        attrs.insert("port".to_string(), Value::int(port as i64));
        Ok(inet_socket(attrs))
    }

    /// A `PF_UNIX` socket, whose host is the path of its file.
    // Cost: O(1) plus the bind or connect.
    #[cfg(unix)]
    fn unix_socket_new(&mut self, given: InetArgs) -> Result<Value, RuntimeError> {
        use std::os::unix::net::{UnixListener, UnixStream};
        let path = if given.listen {
            given.localhost.as_ref().or(given.host.as_ref())
        } else {
            given.host.as_ref()
        };
        let Some(path) = path.filter(|path| !path.is_empty()).cloned() else {
            return Err(nothing_given());
        };
        if given.listen {
            let listener = UnixListener::bind(&path).map_err(|e| {
                RuntimeError::new(format!("Could not bind socket: {}", strerror_text(&e)))
            })?;
            let mut state = given.handle(None, Some(SocketListener::Unix(listener)));
            state.path = Some(path.clone());
            let mut attrs = given.attributes(self.io.insert_handle_state(state));
            attrs.insert("localhost".to_string(), Value::str(path));
            attrs.insert("localport".to_string(), Value::int(given.localport.unwrap_or(0)));
            attrs.insert("listening".to_string(), Value::TRUE);
            return Ok(inet_socket(attrs));
        }
        let stream = UnixStream::connect(&path).map_err(|e| {
            RuntimeError::new(format!("Could not connect to socket: {}", strerror_text(&e)))
        })?;
        let state = given.handle(Some(SocketStream::Unix(stream)), None);
        let mut attrs = given.attributes(self.io.insert_handle_state(state));
        attrs.insert("host".to_string(), Value::str(path));
        attrs.insert("port".to_string(), Value::int(given.port.unwrap_or(0)));
        Ok(inet_socket(attrs))
    }

    /// `IO::Socket::INET.listen($host, $port, :family)`.
    // Cost: as `dispatch_socket_inet_new`.
    pub(crate) fn dispatch_socket_inet_listen(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut named = self.host_and_port(args, "localhost", "localport")?;
        named.push(Value::pair("listen".to_string(), Value::TRUE));
        self.dispatch_socket_inet_new(&named)
    }

    /// `IO::Socket::INET.connect($host, $port, :family)`.
    // Cost: as `dispatch_socket_inet_new`.
    pub(crate) fn dispatch_socket_inet_connect(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let named = self.host_and_port(args, "host", "port")?;
        self.dispatch_socket_inet_new(&named)
    }

    /// The arguments `(Str() $host, Int() $port, *%named)` as named ones.
    // Cost: O(a), a = arguments.
    fn host_and_port(
        &mut self,
        args: &[Value],
        host_name: &str,
        port_name: &str,
    ) -> Result<Vec<Value>, RuntimeError> {
        let (mut named, positional): (Vec<Value>, Vec<Value>) = args
            .iter()
            .cloned()
            .partition(|arg| matches!(arg.view(), ValueView::Pair(..)));
        let got = positional.len() + 1;
        let [host, port] = positional.as_slice() else {
            return Err(RuntimeError::new(if got < 3 {
                too_few_positionals(3, Some(3), got)
            } else {
                too_many_positionals(3, 3, got)
            }));
        };
        let host = self.render_str_value_checked(host)?;
        let port = if self.type_matches_value("Int", port) {
            port.clone()
        } else {
            self.call_method_with_values(port.clone(), "Int", Vec::new())?
        };
        named.push(Value::pair(host_name.to_string(), Value::str(host)));
        named.push(Value::pair(port_name.to_string(), port));
        Ok(named)
    }
}

/// The `ProtocolFamily` a `:family` argument stands for, given as one or as
/// its number.
// Cost: O(v), v = the enum's variants.
fn protocol_family(value: Value) -> Result<Value, RuntimeError> {
    if let ValueView::Enum { .. } = value.view() {
        return Ok(value);
    }
    let number = value.to_f64() as i64;
    match PROTOCOL_FAMILY.variants.iter().position(|(_, v)| *v == number) {
        Some(index) => Ok(PROTOCOL_FAMILY.variant_value(index)),
        None => {
            let failure = crate::runtime::builtins_operators_fallback::enum_no_value_failure(
                PROTOCOL_FAMILY.name,
                value,
            );
            Err(crate::builtins::method_table::scalars::numify::thrown(failure))
        }
    }
}
