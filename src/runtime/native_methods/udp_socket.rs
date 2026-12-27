//! Real UDP sockets behind `IO::Socket::Async.bind-udp` / `.udp` (#20571).
//!
//! A bound socket (`bind-udp`) owns a `std::net::UdpSocket`. Its `.Supply`
//! starts a receiver thread that emits each datagram as one value: a
//! `Buf[uint8]` under `:bin`, otherwise the datagram decoded with the supply's
//! encoding. An unbound socket (`udp`) binds an ephemeral sender per address
//! family on its first `write-to` / `print-to`, as libuv does for rakudo.
//! Sockets from `std::net` are close-on-exec.

use super::SupplyEvent;
use super::supply_channel::SupplySender;
use crate::builtins::stream_decoder::{ChunkDecoder, Codec};
use crate::runtime::{Interpreter, RuntimeError};
use crate::value::Value;
use std::collections::HashMap;
use std::net::{SocketAddr, ToSocketAddrs, UdpSocket};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

/// One `IO::Socket::Async` UDP socket.
struct UdpEntry {
    /// The socket `bind-udp` bound; `None` for a `udp` sender.
    bound: Option<Arc<UdpSocket>>,
    /// Ephemeral senders of an unbound socket, at most one per family.
    senders: Vec<Arc<UdpSocket>>,
    /// Raised by `close`; receivers stop on it.
    closed: Arc<AtomicBool>,
    /// One flag per receiver thread, raised when it has dropped its socket.
    receivers: Vec<Arc<AtomicBool>>,
}

fn udp_map() -> &'static Mutex<HashMap<u64, UdpEntry>> {
    static MAP: OnceLock<Mutex<HashMap<u64, UdpEntry>>> = OnceLock::new();
    MAP.get_or_init(|| Mutex::new(HashMap::new()))
}

fn lock_map() -> std::sync::MutexGuard<'static, HashMap<u64, UdpEntry>> {
    udp_map().lock().unwrap_or_else(|e| e.into_inner())
}

/// How long a blocked receive waits before it re-checks `closed`.
const RECV_POLL: Duration = Duration::from_millis(20);

/// The largest datagram a receive accepts (the UDP maximum payload).
const MAX_DATAGRAM: usize = 65_536;

/// Bind a UDP socket on `host:port` under `id`; answers the bound port (the
/// one the OS picked for port 0).
// Cost: O(a), a = addresses `host` resolves to.
pub(crate) fn bind(id: u64, host: &str, port: u16) -> Result<u16, RuntimeError> {
    let socket = UdpSocket::bind((host, port)).map_err(|e| {
        RuntimeError::new(crate::runtime::tcp_core::TcpBindError::async_listen_message(
            &e, host, port,
        ))
    })?;
    let local_port = socket.local_addr().map(|a| a.port()).unwrap_or(port);
    lock_map().insert(
        id,
        UdpEntry {
            bound: Some(Arc::new(socket)),
            senders: Vec::new(),
            closed: Arc::new(AtomicBool::new(false)),
            receivers: Vec::new(),
        },
    );
    Ok(local_port)
}

/// Register an unbound sending socket under `id`.
// Cost: O(1).
pub(crate) fn register_unbound(id: u64) {
    lock_map().insert(
        id,
        UdpEntry {
            bound: None,
            senders: Vec::new(),
            closed: Arc::new(AtomicBool::new(false)),
            receivers: Vec::new(),
        },
    );
}

/// Send `bytes` as one datagram from socket `id` to `host:port`. A host with
/// no address is the outer error; the inner one is that the socket is closed,
/// or what the system said to the datagram.
// Cost: O(n + a), n = bytes, a = addresses `host` resolves to.
pub(crate) fn send_to(
    id: u64,
    host: &str,
    port: u16,
    bytes: &[u8],
) -> Result<Result<(), RuntimeError>, RuntimeError> {
    let addrs: Vec<SocketAddr> = (host, port)
        .to_socket_addrs()
        .map_err(|e| crate::runtime::methods_collection_ops::unresolved_host(host, 0, &e))?
        .collect();
    let socket = {
        let mut map = lock_map();
        let Some(entry) = map.get_mut(&id) else {
            return Ok(Err(super::socket_async_args::closed_socket()));
        };
        match &entry.bound {
            Some(bound) => {
                let v4 = bound.local_addr().map(|a| a.is_ipv4()).unwrap_or(true);
                let target = addrs
                    .iter()
                    .find(|a| a.is_ipv4() == v4)
                    .copied()
                    .ok_or_else(|| {
                        RuntimeError::new(format!("No address of {host} matches the socket"))
                    })?;
                (bound.clone(), target)
            }
            None => {
                let target = *addrs
                    .first()
                    .ok_or_else(|| RuntimeError::new(format!("Could not resolve {host}")))?;
                let existing = entry
                    .senders
                    .iter()
                    .find(|s| s.local_addr().is_ok_and(|a| a.is_ipv4() == target.is_ipv4()))
                    .cloned();
                let sender = match existing {
                    Some(s) => s,
                    None => {
                        let any: SocketAddr = if target.is_ipv4() {
                            (std::net::Ipv4Addr::UNSPECIFIED, 0).into()
                        } else {
                            (std::net::Ipv6Addr::UNSPECIFIED, 0).into()
                        };
                        let s = Arc::new(UdpSocket::bind(any).map_err(|e| {
                            RuntimeError::new(format!("Could not open UDP socket: {e}"))
                        })?);
                        entry.senders.push(s.clone());
                        s
                    }
                };
                (sender, target)
            }
        }
    };
    let (socket, target) = socket;
    Ok(socket
        .send_to(bytes, target)
        .map(|_| ())
        .map_err(|e| RuntimeError::new(crate::runtime::native_io::fs_errors::libuv_text(&e))))
}

/// `close`: stop the socket's receivers and release it. Waits briefly for
/// the receivers to drop their handles, so the port is free once `close`
/// returns, as in rakudo.
// Cost: O(r), r = receivers, plus up to one receive poll.
pub(crate) fn close(id: u64) {
    let Some(entry) = lock_map().remove(&id) else {
        return;
    };
    entry.closed.store(true, Ordering::SeqCst);
    drop(entry.bound);
    let deadline = std::time::Instant::now() + RECV_POLL * 5;
    crate::gc::block_quiescent(|| {
        for done in &entry.receivers {
            while !done.load(Ordering::SeqCst) && std::time::Instant::now() < deadline {
                std::thread::sleep(Duration::from_millis(1));
            }
        }
    });
}

/// What a receiver makes of each datagram.
#[derive(Clone, Copy)]
pub(crate) struct Delivery {
    /// The encoding its bytes are text in; `None` hands on the bytes.
    pub(crate) codec: Option<Codec>,
    /// Whether it comes with its sender's address (`:datagram`).
    pub(crate) with_sender: bool,
}

impl Delivery {
    /// The delivery of `.Supply(:bin, :datagram, :enc)`.
    // Cost: O(1).
    pub(crate) fn new(is_bin: bool, with_sender: bool, enc: &str) -> Self {
        Self {
            codec: (!is_bin).then(|| Codec::from_label(enc).unwrap_or(Codec::Utf8)),
            with_sender,
        }
    }
}

/// Start a receiver thread feeding socket `id`'s datagrams into `tx`.
/// `false` when the socket is not bound (a `udp` sender receives nothing).
// Cost: O(1) to start; the receives run on the thread.
pub(crate) fn start_receiver(
    id: u64,
    tx: SupplySender,
    delivery: Delivery,
) -> Result<bool, RuntimeError> {
    let (socket, closed, done) = {
        let mut map = lock_map();
        let Some(entry) = map.get_mut(&id) else {
            return Ok(false);
        };
        let Some(bound) = &entry.bound else {
            return Ok(false);
        };
        let done = Arc::new(AtomicBool::new(false));
        entry.receivers.push(done.clone());
        (bound.clone(), entry.closed.clone(), done)
    };
    socket
        .set_read_timeout(Some(RECV_POLL))
        .map_err(|e| RuntimeError::new(format!("Could not read UDP socket: {e}")))?;
    // Registered spawn: emits freshly built `Gc` values (Buf instances); the
    // blocking receive is a quiescent safe region.
    let spawned = crate::runtime::builtins_system::try_spawn_gc_helper_thread("sock-udp", {
        let done = done.clone();
        move || {
            receive_loop(&socket, &closed, &tx, delivery);
            drop(socket);
            done.store(true, Ordering::SeqCst);
        }
    });
    if let Err(e) = spawned {
        done.store(true, Ordering::SeqCst);
        return Err(crate::runtime::builtins_system::refused_thread_error(e));
    }
    Ok(true)
}

/// Receive datagrams until the socket closes or nobody listens.
// Cost: O(n) per datagram, n = its bytes, plus one poll per `RECV_POLL`.
fn receive_loop(socket: &UdpSocket, closed: &AtomicBool, tx: &SupplySender, delivery: Delivery) {
    let mut buf = vec![0u8; MAX_DATAGRAM];
    loop {
        if closed.load(Ordering::SeqCst) {
            let _ = tx.send(SupplyEvent::Done);
            return;
        }
        if tx.is_retired() {
            return;
        }
        let (n, peer) = match crate::gc::block_quiescent(|| socket.recv_from(&mut buf)) {
            Ok(received) => received,
            Err(e) if super::socket_reader::is_would_block(&e) => continue,
            Err(e) if e.kind() == std::io::ErrorKind::ConnectionRefused => continue,
            Err(e) => {
                let err = RuntimeError::new(format!("Could not receive UDP datagram: {e}"));
                let _ = tx.send(SupplyEvent::Quit(err.exception_value()));
                return;
            }
        };
        let data = match delivery.codec {
            None => Interpreter::make_buf(buf[..n].to_vec()),
            Some(codec) => {
                // Each datagram is a whole message: decode it on its own.
                let mut decoder = ChunkDecoder::new(codec, false);
                let text = decoder.feed(&buf[..n]).and_then(|mut t| {
                    t.push_str(&decoder.finish()?);
                    Ok(t)
                });
                match text {
                    Ok(t) => Value::str(t),
                    Err(e) => {
                        let _ = tx.send(SupplyEvent::Quit(e.exception_value()));
                        return;
                    }
                }
            }
        };
        let value = if delivery.with_sender {
            super::socket_datagram::make_datagram(data, peer)
        } else {
            data
        };
        if tx.send(SupplyEvent::Emit(value)).is_err() {
            return;
        }
    }
}
