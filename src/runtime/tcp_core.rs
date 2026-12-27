//! The TCP half shared by `IO::Socket::Async` (`native_methods::socket_async`,
//! `methods_collection_ops::socket_thread`) and the socket ops of the
//! Asynchronous `nqp::` family (`nqp_ops_socket`, ADR-11502 §2.4.4): binding
//! a listener, its accept loop, and an outbound connect. What happens to an
//! accepted connection (a Supply emit, or a queue push) stays with the caller.

use std::net::{SocketAddr, TcpListener, TcpStream, ToSocketAddrs};
use std::sync::atomic::AtomicBool;
use std::time::Duration;

/// Why a listener could not be bound.
pub(crate) enum TcpBindError {
    /// The host resolves to no address.
    Resolve(std::io::Error),
    Io(std::io::Error),
}

impl TcpBindError {
    /// The reason rakudo reports for a failed `IO::Socket::Async.listen`:
    /// libuv's error name in words, with the address that was bound.
    // Cost: O(1).
    pub(crate) fn async_listen_message(e: &std::io::Error, host: &str, port: u16) -> String {
        use std::io::ErrorKind;
        let reason = match e.kind() {
            ErrorKind::AddrInUse => "address already in use",
            ErrorKind::AddrNotAvailable => "address not available",
            ErrorKind::PermissionDenied => "permission denied",
            _ => return format!("Failed to bind: {}", Self::strerror(e)),
        };
        format!("{reason} (address: {host}:{port})")
    }

    /// The C library's text for an I/O error, without Rust's ` (os error N)`
    /// suffix: what `IO::Socket::INET` reports after `Could not bind socket:`.
    // Cost: O(len).
    pub(crate) fn strerror(e: &std::io::Error) -> String {
        let text = e.to_string();
        match text.rfind(" (os error ") {
            Some(pos) => text[..pos].to_string(),
            None => text,
        }
    }
}

/// Bind a listener on `host:port` (port 0: one the OS picks).
///
/// The host is resolved to ONE address and exactly that is bound.
/// `TcpListener::bind` on a `&str` walks every address the host resolves to
/// and takes the first that succeeds — and `localhost` resolves to both
/// `[::1]` and `127.0.0.1`. So re-listening on a port whose previous listener
/// was still bound to the first address quietly bound the *other* one instead
/// of reporting the conflict: two listeners for one `localhost:port`
/// coexisted, a client reached whichever its own resolution picked (so a
/// *stopped* server kept answering), and a third round finally failed with
/// EADDRINUSE once both stacks were taken. Binding a single resolved address
/// makes a genuinely-busy port a real error, which is retried briefly in case
/// a recently closed listener thread still holds it.
// Cost: O(1), plus the resolution and up to 10 bind attempts 20ms apart.
pub(crate) fn bind_tcp_listener(host: &str, port: u16) -> Result<TcpListener, TcpBindError> {
    // An IPv6 address may come in the brackets of an URL.
    let name = host.trim_start_matches('[').trim_end_matches(']');
    let bind_addr = (name, port)
        .to_socket_addrs()
        .and_then(|mut addrs| {
            addrs
                .next()
                .ok_or_else(|| std::io::Error::other("Name or service not known"))
        })
        .map_err(TcpBindError::Resolve)?;
    let mut attempt = 0;
    loop {
        match TcpListener::bind(bind_addr) {
            Ok(listener) => return Ok(listener),
            Err(e) if e.kind() == std::io::ErrorKind::AddrInUse && attempt < 9 => {
                attempt += 1;
                crate::gc::block_quiescent(|| std::thread::sleep(Duration::from_millis(20)));
            }
            Err(e) => return Err(TcpBindError::Io(e)),
        }
    }
}

/// A listener's per-connection handler: answers `false` to stop accepting.
pub(crate) type OnConn = Box<dyn FnMut(TcpStream, SocketAddr) -> bool + Send>;
/// Runs once a listener has stopped and its OS socket is closed.
pub(crate) type OnEnd = Box<dyn FnOnce(AcceptEnd) + Send>;

/// Accept connections on `listener`, handing each to `on_conn`, until `closed`
/// is raised (and [`wake_listeners`] called) or the handler stops; then drop
/// the listener and run `on_end`.
///
/// On Unix the socket reactor watches the listener (#12968), so an idle one
/// costs no thread and no wake-ups. Elsewhere a thread named `thread_name`
/// runs `accept_loop`.
// Cost: O(1) to register; O(c) over the listener's life, c = connections.
pub(crate) fn serve_listener(
    thread_name: &str,
    listener: TcpListener,
    closed: std::sync::Arc<AtomicBool>,
    on_conn: OnConn,
    on_end: OnEnd,
) -> Result<(), crate::runtime::RuntimeError> {
    #[cfg(unix)]
    {
        let _ = thread_name;
        crate::runtime::native_methods::socket_reactor::register_listener(
            listener, closed, on_conn, on_end,
        )
    }
    #[cfg(not(unix))]
    {
        let mut on_conn = on_conn;
        crate::runtime::builtins_system::try_spawn_gc_helper_thread(thread_name, move || {
            let end = accept_loop(&listener, &closed, &mut on_conn);
            #[cfg_attr(target_arch = "wasm32", allow(clippy::drop_non_drop))]
            drop(listener);
            on_end(end);
        })
        .map(|_| ())
        .map_err(crate::runtime::builtins_system::refused_thread_error)
    }
}

/// Tell the listeners [`serve_listener`] started that a close flag may have
/// been raised.
// Cost: O(1).
pub(crate) fn wake_listeners() {
    #[cfg(unix)]
    crate::runtime::native_methods::socket_reactor::wake_reactor();
}

/// How an accept loop ended.
pub(crate) enum AcceptEnd {
    /// `closed` was set and the backlog is drained.
    Closed,
    /// A fatal accept error.
    Failed,
    /// The connection handler asked to stop.
    Stopped,
}

/// Accept connections on `listener` until `closed` is set, handing each to
/// `on_conn` (which answers `false` to stop at once). The accept polls every
/// 10ms, GC-quiescently, so the flag is seen.
///
/// Once the flag is seen the backlog is drained one last time before the
/// loop ends. The OS completes the TCP handshake without this thread's help,
/// so a peer whose `connect` has already returned is an ESTABLISHED
/// connection sitting in the backlog -- dropping it because the close won the
/// poll race would lose a connection the client believes it made.
// Cost: O(c), c = connections accepted, plus one poll per 10ms.
#[cfg(not(unix))]
pub(crate) fn accept_loop(
    listener: &TcpListener,
    closed: &AtomicBool,
    mut on_conn: impl FnMut(TcpStream, SocketAddr) -> bool,
) -> AcceptEnd {
    let _ = listener.set_nonblocking(true);
    let mut draining = false;
    loop {
        if !draining && closed.load(std::sync::atomic::Ordering::SeqCst) {
            draining = true;
        }
        match listener.accept() {
            Ok((stream, peer)) => {
                if !on_conn(stream, peer) {
                    return AcceptEnd::Stopped;
                }
            }
            Err(ref e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                if draining {
                    return AcceptEnd::Closed;
                }
                crate::gc::block_quiescent(|| std::thread::sleep(Duration::from_millis(10)));
            }
            Err(_) => return AcceptEnd::Failed,
        }
    }
}

/// Open an outbound TCP connection. Every resolved address is tried in turn,
/// so a host that resolves to both IPv6 and IPv4 (`localhost` on a dual-stack
/// box) still connects when only one family has a listener.
// Cost: O(a), a = resolved addresses, each attempt bounded by 10s.
pub(crate) fn connect_tcp(host: &str, port: u16) -> std::io::Result<TcpStream> {
    let addr = format!("{host}:{port}");
    let addrs: Vec<_> = addr.to_socket_addrs()?.collect();
    let mut last_err = std::io::Error::new(
        std::io::ErrorKind::AddrNotAvailable,
        format!("no addresses found for '{addr}'"),
    );
    for sock_addr in addrs {
        match TcpStream::connect_timeout(&sock_addr, Duration::from_secs(10)) {
            Ok(s) => return Ok(s),
            Err(e) => last_err = e,
        }
    }
    Err(last_err)
}
