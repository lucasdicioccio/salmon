//! The kit's loop: one UDP socket to the edge, boringtun for WireGuard,
//! smoltcp for TCP, and a loopback connection per accepted tunnel connection.
//!
//! Single-threaded and poll(2)-driven: it sleeps in `poll` on the UDP socket
//! and the loopback sockets, at most until the next WireGuard timer tick
//! (250 ms, as boringtun's own device ticks) or smoltcp's next deadline.
//!
//! Inbound only. The kit listens on its tunnel address for the ports in
//! `join.json` and opens nothing towards the edge but the WireGuard session:
//! a packet whose source is outside the tunnel's subnet, or that arrives from
//! anywhere but the edge's endpoint, is dropped.
//!
//! An `endpoint` that is a DNS name, not an address, is looked up again while
//! the session is stale (no handshake for `Reresolve::stale_after`), at most
//! every `Reresolve::every`, on a helper thread so the loop never blocks on
//! DNS: what `wireguard-tools`' `reresolve-dns.sh` does for kernel WireGuard.
//! When the name no longer gives the address in use, the kit sends to the new
//! one (rebinding its UDP socket if the family changed) and starts a
//! handshake there at once. A failed or empty lookup keeps the address in use.
//!
//! When boringtun gives up (no answer to its handshakes for 90 s, or no new
//! keys for 540 s), it stops sending anything, keepalives included, until it
//! is asked for a new handshake: kernel WireGuard starts one at the next
//! keepalive instead. With a keepalive, the kit asks for one at most once per
//! keepalive interval while boringtun has given up (`restart_due`), so a kit
//! comes back after an edge outage of any length without a restart.

use crate::join::{Forward, Join};
use crate::key::PrivateKey;
use crate::stack::{random_u64, PacketQueue};
use boringtun::noise::errors::WireGuardError;
use boringtun::noise::{Tunn, TunnResult};
use smoltcp::iface::{Config, Interface, SocketHandle, SocketSet};
use smoltcp::socket::tcp;
use smoltcp::wire::{HardwareAddress, IpAddress, IpCidr};
use std::io::{self, Read, Write};
use std::net::{Ipv4Addr, Shutdown, SocketAddr, TcpStream, ToSocketAddrs, UdpSocket};
use std::os::fd::AsRawFd;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{mpsc, Arc, Mutex};
use std::time::{Duration, Instant};

/// Concurrent tunnel connections; past this, new ones are refused by the
/// stack (no listener) until one ends.
pub const MAX_CONNECTIONS: usize = 256;
const SOCKET_BUFFER: usize = 64 * 1024;
const TIMER_TICK: Duration = Duration::from_millis(250);
const UPSTREAM_CONNECT: Duration = Duration::from_secs(2);
/// Unacknowledged data older than this aborts a tunnel connection (an edge
/// gone away for good); an idle connection is never timed out.
const TCP_TIMEOUT: Duration = Duration::from_secs(120);

/// Counters a caller (the log line, a test) may read while the kit runs.
#[derive(Default, Debug)]
pub struct Stats {
    /// Tunnel connections spliced to loopback.
    pub accepted: AtomicU64,
    /// Tunnel connections reset because nothing answered on loopback.
    pub refused: AtomicU64,
    /// Tunnel connections open now.
    pub open: AtomicU64,
    /// Milliseconds since the last completed handshake; `u64::MAX` for none.
    pub handshake_age_ms: AtomicU64,
    /// Datagrams sent to the edge (handshakes, keepalives, data).
    pub datagrams_out: AtomicU64,
    /// Times a lookup of the endpoint's name moved the kit to a new address.
    pub reresolved: AtomicU64,
    /// Lookups of the endpoint's name since start (the first one included).
    pub lookups: AtomicU64,
    /// The address the kit sends to now.
    pub edge: Mutex<Option<SocketAddr>>,
    /// Handshakes the kit started again after boringtun had given up.
    pub restarted: AtomicU64,
}

/// How a `host:port` endpoint is turned into addresses. The default is the
/// system's resolver (`getaddrinfo`); tests give their own.
pub type Resolver = Arc<dyn Fn(&str) -> io::Result<Vec<SocketAddr>> + Send + Sync>;

pub fn system_resolver() -> Resolver {
    Arc::new(|endpoint: &str| endpoint.to_socket_addrs().map(|a| a.collect()))
}

/// When an endpoint given by name is looked up again.
#[derive(Debug, Clone, Copy)]
pub struct Reresolve {
    /// The session is stale when its last handshake (or, with none, the
    /// start or the last move) is older than this. 135 s is
    /// `reresolve-dns.sh`'s: a live session hands shake every 120 s or so.
    pub stale_after: Duration,
    /// At most one lookup this often while stale.
    pub every: Duration,
}

impl Default for Reresolve {
    fn default() -> Reresolve {
        Reresolve { stale_after: Duration::from_secs(135), every: Duration::from_secs(30) }
    }
}

pub struct Options {
    pub resolver: Resolver,
    pub reresolve: Reresolve,
}

impl Default for Options {
    fn default() -> Options {
        Options { resolver: system_resolver(), reresolve: Reresolve::default() }
    }
}

/// Whether to start a handshake again while boringtun has given up on the
/// edge (`ConnectionExpired`), the last such start SINCE ago: with a
/// keepalive, once per keepalive interval (what kernel WireGuard does: its
/// keepalive, finding no session, starts a handshake); with none (`None` or
/// `0`), never, as nothing is sent from such a kit unless it has data, and
/// this kit opens nothing towards the edge.
pub fn restart_due(keepalive: Option<u16>, since: Duration) -> bool {
    match keepalive {
        Some(k) if k > 0 => since >= Duration::from_secs(u64::from(k)),
        _ => false,
    }
}

/// The endpoint is an address literal (`203.0.113.7:51820`,
/// `[2001:db8::1]:51820`): there is nothing to look up again.
pub fn is_literal(endpoint: &str) -> bool {
    endpoint.parse::<SocketAddr>().is_ok()
}

/// The address to move to, from a lookup's answer: none if the one in use is
/// still among them (a name with several addresses does not flap), else the
/// first of the same family, else the first.
pub fn pick(current: SocketAddr, answer: &[SocketAddr]) -> Option<SocketAddr> {
    if answer.contains(&current) {
        return None;
    }
    answer.iter().find(|a| a.is_ipv4() == current.is_ipv4()).or(answer.first()).copied()
}

struct Conn {
    handle: SocketHandle,
    upstream: Option<TcpStream>,
    to_upstream: Vec<u8>,
    to_tunnel: Vec<u8>,
    upstream_eof: bool,
    upstream_shut: bool,
    tunnel_closed: bool,
}

pub struct Kit {
    join: Join,
    tunn: Tunn,
    udp: UdpSocket,
    edge: SocketAddr,
    device: PacketQueue,
    iface: Interface,
    sockets: SocketSet<'static>,
    listeners: Vec<(Forward, Option<SocketHandle>)>,
    conns: Vec<Conn>,
    stats: Arc<Stats>,
    buf: Vec<u8>,
    out: Vec<u8>,
    last_tick: Instant,
    resolver: Resolver,
    reresolve: Reresolve,
    /// `false` for an address literal: never looked up again.
    by_name: bool,
    /// The start, or the last move to a new address.
    since: Instant,
    last_lookup: Instant,
    lookup: Option<mpsc::Receiver<io::Result<Vec<SocketAddr>>>>,
    /// The last handshake started after boringtun had given up (or the start).
    last_restart: Instant,
}

fn unspecified(edge: SocketAddr) -> SocketAddr {
    if edge.is_ipv4() {
        "0.0.0.0:0".parse().unwrap()
    } else {
        "[::]:0".parse().unwrap()
    }
}

fn bind_for(edge: SocketAddr) -> io::Result<UdpSocket> {
    let udp = UdpSocket::bind(unspecified(edge))?;
    udp.set_nonblocking(true)?;
    Ok(udp)
}

impl Kit {
    /// Resolve the edge, bind the UDP socket and send the first handshake
    /// initiation (the edge has no endpoint for a spoke until it hears one).
    pub fn new(join: Join, key: &PrivateKey) -> io::Result<Kit> {
        Kit::with_options(join, key, Options::default())
    }

    /// `new`, with the resolver and the re-resolution timings given.
    pub fn with_options(join: Join, key: &PrivateKey, options: Options) -> io::Result<Kit> {
        let by_name = !is_literal(&join.endpoint);
        let edge = match join.endpoint.parse::<SocketAddr>() {
            Ok(a) => a,
            Err(_) => (options.resolver)(&join.endpoint)?
                .first()
                .copied()
                .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, format!("{}: no address", join.endpoint)))?,
        };
        let udp = bind_for(edge)?;

        let secret = boringtun::x25519::StaticSecret::from(key.bytes());
        let peer = boringtun::x25519::PublicKey::from(join.edge_public_key);
        let tunn = Tunn::new(secret, peer, None, join.keepalive_seconds, random_u64() as u32 >> 8, None);

        let mut device = PacketQueue::default();
        let mut config = Config::new(HardwareAddress::Ip);
        config.random_seed = random_u64();
        let mut iface = Interface::new(config, &mut device, smoltcp::time::Instant::now());
        iface.update_ip_addrs(|addrs| {
            let _ = addrs.push(IpCidr::new(IpAddress::Ipv4(join.address), join.subnet.1));
        });

        let mut kit = Kit {
            listeners: join.ports.iter().map(|f| (*f, None)).collect(),
            join,
            tunn,
            udp,
            edge,
            device,
            iface,
            sockets: SocketSet::new(vec![]),
            conns: vec![],
            stats: Arc::new(Stats {
                handshake_age_ms: AtomicU64::new(u64::MAX),
                lookups: AtomicU64::new(u64::from(by_name)),
                edge: Mutex::new(Some(edge)),
                ..Default::default()
            }),
            buf: vec![0; 65536],
            out: vec![0; 65536],
            last_tick: Instant::now(),
            resolver: options.resolver,
            reresolve: options.reresolve,
            by_name,
            since: Instant::now(),
            last_lookup: Instant::now(),
            lookup: None,
            last_restart: Instant::now(),
        };
        kit.refill_listeners();
        let Kit { tunn, out, udp, edge, stats, .. } = &mut kit;
        if let TunnResult::WriteToNetwork(p) = tunn.format_handshake_initiation(out, false) {
            send(udp, *edge, p, stats);
        }
        Ok(kit)
    }

    pub fn stats(&self) -> Arc<Stats> {
        self.stats.clone()
    }

    pub fn edge(&self) -> SocketAddr {
        self.edge
    }

    /// Run until `stop` is set. Errors are only the UDP socket failing.
    pub fn run(&mut self, stop: &AtomicBool) -> io::Result<()> {
        while !stop.load(Ordering::Relaxed) {
            self.step()?;
            self.wait()?;
        }
        Ok(())
    }

    /// One pass: datagrams in, the stack, the loopback splices, packets out.
    pub fn step(&mut self) -> io::Result<()> {
        self.receive_datagrams()?;
        if self.last_tick.elapsed() >= TIMER_TICK {
            self.last_tick = Instant::now();
            self.tick();
            self.reresolve_endpoint()?;
        }
        let now = smoltcp::time::Instant::now();
        self.iface.poll_maintenance(now);
        // One packet at a time, with a fresh listener after each: a listening
        // socket takes one SYN, so two SYNs for a port in one batch would
        // otherwise see the second reset.
        loop {
            use smoltcp::iface::PollIngressSingleResult::*;
            match self.iface.poll_ingress_single(now, &mut self.device, &mut self.sockets) {
                None => break,
                PacketProcessed => {}
                SocketStateChanged => {
                    self.accept();
                    self.refill_listeners();
                }
            }
        }
        self.iface.poll_egress(now, &mut self.device, &mut self.sockets);
        self.accept();
        self.splice();
        self.iface.poll(smoltcp::time::Instant::now(), &mut self.device, &mut self.sockets);
        self.send_packets();
        self.refill_listeners();
        self.stats.open.store(self.conns.len() as u64, Ordering::Relaxed);
        let age = self.tunn.time_since_last_handshake().map_or(u64::MAX, |d| d.as_millis() as u64);
        self.stats.handshake_age_ms.store(age, Ordering::Relaxed);
        Ok(())
    }

    fn receive_datagrams(&mut self) -> io::Result<()> {
        loop {
            let (n, from) = match self.udp.recv_from(&mut self.buf) {
                Ok(x) => x,
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => return Ok(()),
                // an ICMP error for an earlier send: the edge is not there yet
                Err(e) if e.kind() == io::ErrorKind::ConnectionRefused => continue,
                Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
                Err(e) => return Err(e),
            };
            if from != self.edge {
                continue;
            }
            let Kit { tunn, udp, edge, buf, out, device, join, stats, .. } = self;
            let mut res = tunn.decapsulate(Some(edge.ip()), &buf[..n], out);
            loop {
                match res {
                    TunnResult::WriteToNetwork(p) => {
                        send(udp, *edge, p, stats);
                        // flush what boringtun queued behind the handshake
                        res = tunn.decapsulate(None, &[], out);
                    }
                    TunnResult::WriteToTunnelV4(p, src) => {
                        if join.subnet_contains(src) {
                            device.rx.push_back(p.to_vec());
                        }
                        break;
                    }
                    TunnResult::WriteToTunnelV6(..) | TunnResult::Done | TunnResult::Err(_) => break,
                }
            }
        }
    }

    /// The session's staleness: since the last handshake, or with none since
    /// the start or the last move.
    fn stale_for(&self) -> Duration {
        match self.tunn.time_since_last_handshake() {
            Some(d) => d.min(self.since.elapsed()),
            None => self.since.elapsed(),
        }
    }

    /// Start a lookup of the endpoint's name when the session is stale, and
    /// act on the answer of one that finished. Errors are only the UDP
    /// socket failing to rebind.
    fn reresolve_endpoint(&mut self) -> io::Result<()> {
        if !self.by_name {
            return Ok(());
        }
        if let Some(rx) = &self.lookup {
            match rx.try_recv() {
                Err(mpsc::TryRecvError::Empty) => return Ok(()),
                Err(mpsc::TryRecvError::Disconnected) => self.lookup = None,
                Ok(answer) => {
                    self.lookup = None;
                    self.on_answer(answer)?;
                }
            }
            return Ok(());
        }
        if self.stale_for() < self.reresolve.stale_after || self.last_lookup.elapsed() < self.reresolve.every {
            return Ok(());
        }
        self.last_lookup = Instant::now();
        self.stats.lookups.fetch_add(1, Ordering::Relaxed);
        let (tx, rx) = mpsc::channel();
        let resolver = self.resolver.clone();
        let endpoint = self.join.endpoint.clone();
        std::thread::spawn(move || {
            let _ = tx.send(resolver(&endpoint));
        });
        self.lookup = Some(rx);
        Ok(())
    }

    fn on_answer(&mut self, answer: io::Result<Vec<SocketAddr>>) -> io::Result<()> {
        let endpoint = &self.join.endpoint;
        let next = match answer {
            Err(e) => {
                eprintln!("salmon-tunnel-kit: edge {endpoint}: lookup failed ({}), still sending to {}", e.kind(), self.edge);
                return Ok(());
            }
            Ok(a) if a.is_empty() => {
                eprintln!("salmon-tunnel-kit: edge {endpoint}: lookup gave no address, still sending to {}", self.edge);
                return Ok(());
            }
            Ok(a) => match pick(self.edge, &a) {
                None => return Ok(()),
                Some(n) => n,
            },
        };
        eprintln!("salmon-tunnel-kit: edge {endpoint} now resolves to {next} (was {}): handshaking there", self.edge);
        if next.is_ipv4() != self.edge.is_ipv4() {
            self.udp = bind_for(next)?;
        }
        self.edge = next;
        self.since = Instant::now();
        self.stats.reresolved.fetch_add(1, Ordering::Relaxed);
        *self.stats.edge.lock().unwrap() = Some(next);
        let Kit { tunn, udp, edge, out, stats, .. } = self;
        if let TunnResult::WriteToNetwork(p) = tunn.format_handshake_initiation(out, true) {
            send(udp, *edge, p, stats);
        }
        Ok(())
    }

    fn tick(&mut self) {
        let Kit { tunn, udp, edge, out, stats, join, last_restart, .. } = self;
        match tunn.update_timers(out) {
            TunnResult::WriteToNetwork(p) => send(udp, *edge, p, stats),
            // boringtun has given up and stays silent until asked (see the module's header)
            TunnResult::Err(WireGuardError::ConnectionExpired) if restart_due(join.keepalive_seconds, last_restart.elapsed()) => {
                *last_restart = Instant::now();
                stats.restarted.fetch_add(1, Ordering::Relaxed);
                eprintln!("salmon-tunnel-kit: edge {}: no session and no answer to the last handshakes; handshaking again", join.endpoint);
                if let TunnResult::WriteToNetwork(p) = tunn.format_handshake_initiation(out, true) {
                    send(udp, *edge, p, stats);
                }
            }
            _ => {}
        }
    }

    fn send_packets(&mut self) {
        let Kit { tunn, udp, edge, out, device, stats, .. } = self;
        while let Some(packet) = device.tx.pop_front() {
            if let TunnResult::WriteToNetwork(p) = tunn.encapsulate(&packet, out) {
                send(udp, *edge, p, stats);
            }
        }
    }

    fn new_listener(&mut self, port: u16) -> SocketHandle {
        let mut s = tcp::Socket::new(
            tcp::SocketBuffer::new(vec![0; SOCKET_BUFFER]),
            tcp::SocketBuffer::new(vec![0; SOCKET_BUFFER]),
        );
        s.set_timeout(Some(smoltcp::time::Duration::from_millis(TCP_TIMEOUT.as_millis() as u64)));
        s.set_nagle_enabled(false);
        s.listen(port).expect("a nonzero port");
        self.sockets.add(s)
    }

    fn refill_listeners(&mut self) {
        for i in 0..self.listeners.len() {
            if self.listeners[i].1.is_none() && self.conns.len() < MAX_CONNECTIONS {
                let h = self.new_listener(self.listeners[i].0.port);
                self.listeners[i].1 = Some(h);
            }
        }
    }

    /// A listener that left `Listen` took a connection: splice it to
    /// loopback (or reset it) and put a fresh listener in its place.
    fn accept(&mut self) {
        for i in 0..self.listeners.len() {
            let (forward, Some(h)) = self.listeners[i] else { continue };
            let (port, local) = (forward.port, forward.local_port);
            let state = self.sockets.get::<tcp::Socket>(h).state();
            if state == tcp::State::Listen {
                continue;
            }
            self.listeners[i].1 = None;
            if state == tcp::State::Closed {
                self.sockets.remove(h);
                continue;
            }
            let upstream = TcpStream::connect_timeout(&SocketAddr::from((Ipv4Addr::LOCALHOST, local)), UPSTREAM_CONNECT)
                .and_then(|s| {
                    s.set_nonblocking(true)?;
                    s.set_nodelay(true)?;
                    Ok(s)
                });
            let upstream = match upstream {
                Ok(s) => {
                    self.stats.accepted.fetch_add(1, Ordering::Relaxed);
                    Some(s)
                }
                Err(e) => {
                    self.stats.refused.fetch_add(1, Ordering::Relaxed);
                    eprintln!("salmon-tunnel-kit: port {port}: nothing answers on 127.0.0.1:{local} ({}), connection reset", e.kind());
                    self.sockets.get_mut::<tcp::Socket>(h).abort();
                    None
                }
            };
            self.conns.push(Conn {
                handle: h,
                upstream,
                to_upstream: vec![],
                to_tunnel: vec![],
                upstream_eof: false,
                upstream_shut: false,
                tunnel_closed: false,
            });
        }
    }

    fn splice(&mut self) {
        let mut chunk = [0u8; 16 * 1024];
        let mut i = 0;
        while i < self.conns.len() {
            let c = &mut self.conns[i];
            let sock = self.sockets.get_mut::<tcp::Socket>(c.handle);
            let mut failed = false;
            if let Some(up) = c.upstream.as_mut() {
                // tunnel -> loopback
                loop {
                    if c.to_upstream.is_empty() && sock.can_recv() {
                        let n = sock.recv_slice(&mut chunk).unwrap_or(0);
                        c.to_upstream.extend_from_slice(&chunk[..n]);
                    }
                    if c.to_upstream.is_empty() {
                        break;
                    }
                    match up.write(&c.to_upstream) {
                        Ok(0) => {
                            failed = true;
                            break;
                        }
                        Ok(n) => {
                            c.to_upstream.drain(..n);
                        }
                        Err(e) if e.kind() == io::ErrorKind::WouldBlock => break,
                        Err(e) if e.kind() == io::ErrorKind::Interrupted => {}
                        Err(_) => {
                            failed = true;
                            break;
                        }
                    }
                }
                // the edge sent its FIN and everything before it went out: pass it on
                let peer_done = matches!(
                    sock.state(),
                    tcp::State::CloseWait | tcp::State::LastAck | tcp::State::Closing | tcp::State::TimeWait
                );
                if !failed && peer_done && !sock.can_recv() && c.to_upstream.is_empty() && !c.upstream_shut {
                    let _ = up.shutdown(Shutdown::Write);
                    c.upstream_shut = true;
                }
                // loopback -> tunnel
                while !failed {
                    if c.to_tunnel.is_empty() && !c.upstream_eof {
                        match up.read(&mut chunk) {
                            Ok(0) => c.upstream_eof = true,
                            Ok(n) => c.to_tunnel.extend_from_slice(&chunk[..n]),
                            Err(e) if e.kind() == io::ErrorKind::WouldBlock => {}
                            Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
                            Err(_) => failed = true,
                        }
                    }
                    if c.to_tunnel.is_empty() || !sock.can_send() {
                        break;
                    }
                    match sock.send_slice(&c.to_tunnel) {
                        Ok(n) if n > 0 => {
                            c.to_tunnel.drain(..n);
                        }
                        _ => break,
                    }
                }
                if !failed && c.upstream_eof && c.to_tunnel.is_empty() && !c.tunnel_closed {
                    sock.close();
                    c.tunnel_closed = true;
                }
            }
            if failed {
                sock.abort();
                c.upstream = None;
            }
            let state = sock.state();
            if matches!(state, tcp::State::Closed | tcp::State::TimeWait) {
                let handle = c.handle;
                self.conns.swap_remove(i);
                self.sockets.remove(handle);
                continue;
            }
            i += 1;
        }
    }

    /// Sleep in poll(2) until a datagram, a loopback socket, the next timer
    /// tick or smoltcp's next deadline.
    fn wait(&mut self) -> io::Result<()> {
        let mut timeout = TIMER_TICK.saturating_sub(self.last_tick.elapsed());
        if let Some(d) = self.iface.poll_delay(smoltcp::time::Instant::now(), &self.sockets) {
            timeout = timeout.min(Duration::from_micros(d.total_micros()));
        }
        if !self.device.rx.is_empty() || !self.device.tx.is_empty() {
            timeout = Duration::ZERO;
        }
        let mut fds = vec![libc::pollfd { fd: self.udp.as_raw_fd(), events: libc::POLLIN, revents: 0 }];
        for c in &self.conns {
            let Some(up) = &c.upstream else { continue };
            let mut events = 0;
            if c.to_tunnel.is_empty() && !c.upstream_eof {
                events |= libc::POLLIN;
            }
            if !c.to_upstream.is_empty() {
                events |= libc::POLLOUT;
            }
            if events != 0 {
                fds.push(libc::pollfd { fd: up.as_raw_fd(), events, revents: 0 });
            }
        }
        let ms = timeout.as_millis().min(i32::MAX as u128) as i32;
        // ms rounds down: a deadline under a millisecond away polls without sleeping
        let r = unsafe { libc::poll(fds.as_mut_ptr(), fds.len() as libc::nfds_t, ms) };
        if r < 0 {
            let e = io::Error::last_os_error();
            if e.kind() != io::ErrorKind::Interrupted {
                return Err(e);
            }
        }
        Ok(())
    }
}

/// One line for the log: never the key, never more of `join.json` than the
/// edge's endpoint.
pub fn status_line(endpoint: &str, s: &Stats) -> String {
    let age = match s.handshake_age_ms.load(Ordering::Relaxed) {
        u64::MAX => "none yet".to_string(),
        ms => format!("{}s ago", ms / 1000),
    };
    // a name: say which address it gave
    let at = match *s.edge.lock().unwrap() {
        Some(a) if !is_literal(endpoint) => format!(" ({a})"),
        _ => String::new(),
    };
    format!(
        "edge {endpoint}{at} handshake {age}; connections open {} accepted {} refused {}",
        s.open.load(Ordering::Relaxed),
        s.accepted.load(Ordering::Relaxed),
        s.refused.load(Ordering::Relaxed),
    )
}

fn send(udp: &UdpSocket, to: SocketAddr, p: &[u8], stats: &Stats) {
    // A lost datagram is WireGuard's to retry; an unreachable edge is not fatal.
    if udp.send_to(p, to).is_ok() {
        stats.datagrams_out.fetch_add(1, Ordering::Relaxed);
    }
}
