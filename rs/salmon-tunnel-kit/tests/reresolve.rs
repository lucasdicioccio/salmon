//! Endpoint re-resolution: a kit whose `endpoint` is a DNS name follows the
//! edge to a new address once the session is stale. The resolver is the
//! test's (the name is never sent to a real DNS server), the edges are
//! stand-ins on loopback UDP, and the timings are shortened.

mod common;

use common::{echo_server, echo_through, public, random_key, Edge, KIT_ADDR};
use salmon_tunnel_kit::join::Join;
use salmon_tunnel_kit::key::PrivateKey;
use salmon_tunnel_kit::kit::{is_literal, pick, Kit, Options, Reresolve, Resolver, Stats};
use smoltcp::socket::tcp;
use std::io;
use std::net::{Ipv4Addr, SocketAddr, UdpSocket};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

const NAME: &str = "edge.tun.test:51820";

/// What the test's resolver answers, and how often it was asked.
#[derive(Clone)]
struct Dns {
    answer: Arc<Mutex<io::Result<Vec<SocketAddr>>>>,
    asked: Arc<AtomicU64>,
}

impl Dns {
    fn new(a: SocketAddr) -> Dns {
        Dns { answer: Arc::new(Mutex::new(Ok(vec![a]))), asked: Arc::new(AtomicU64::new(0)) }
    }
    fn set(&self, answer: io::Result<Vec<SocketAddr>>) {
        *self.answer.lock().unwrap() = answer;
    }
    fn resolver(&self) -> Resolver {
        let d = self.clone();
        Arc::new(move |endpoint: &str| {
            assert_eq!(endpoint, NAME);
            d.asked.fetch_add(1, Ordering::Relaxed);
            match &*d.answer.lock().unwrap() {
                Ok(a) => Ok(a.clone()),
                Err(e) => Err(io::Error::new(e.kind(), "test lookup failure")),
            }
        })
    }
}

struct Running {
    stop: Arc<AtomicBool>,
    stats: Arc<Stats>,
    thread: Option<JoinHandle<()>>,
}

impl Drop for Running {
    fn drop(&mut self) {
        self.stop.store(true, Ordering::Relaxed);
        if let Some(t) = self.thread.take() {
            let _ = t.join();
        }
    }
}

fn fast() -> Reresolve {
    Reresolve { stale_after: Duration::from_millis(500), every: Duration::from_millis(100) }
}

fn start(endpoint: &str, dns: &Dns, kit_key: [u8; 32], edge_key: [u8; 32], ports: Vec<u16>) -> Running {
    let join = Join {
        endpoint: endpoint.to_string(),
        edge_public_key: public(&edge_key),
        address: KIT_ADDR,
        subnet: (Ipv4Addr::new(10, 77, 0, 0), 24),
        keepalive_seconds: Some(1),
        ports: ports.into_iter().map(salmon_tunnel_kit::join::Forward::same).collect(),
    };
    let options = Options { resolver: dns.resolver(), reresolve: fast() };
    let mut kit = Kit::with_options(join, &PrivateKey::from_bytes(kit_key), options).unwrap();
    let stop = Arc::new(AtomicBool::new(false));
    let stats = kit.stats();
    let s = stop.clone();
    let thread = std::thread::spawn(move || kit.run(&s).unwrap());
    Running { stop, stats, thread: Some(thread) }
}

/// Step `edge` for `d`, so it answers whatever the kit sends meanwhile.
fn idle(edge: &mut Edge, d: Duration) {
    let t = Instant::now();
    while t.elapsed() < d {
        edge.step();
        std::thread::sleep(Duration::from_millis(5));
    }
}

fn round_trip(edge: &mut Edge, port: u16, msg: &str) {
    let h = edge.connect(port);
    edge.until(Duration::from_secs(10), "the tunnel connection", |e| e.sock(h).state() == tcp::State::Established);
    assert_eq!(echo_through(edge, h, msg.as_bytes()), msg.as_bytes());
}

fn edge_now(s: &Stats) -> Option<SocketAddr> {
    *s.edge.lock().unwrap()
}

/// The edge moves (a new address, same key), the name follows it, and the
/// kit hands shake there and serves through it, without a restart.
fn follows_a_moved_edge(second: &str) {
    let port = echo_server();
    let (kit_key, edge_key) = (random_key(), random_key());
    let mut a = Edge::new(edge_key, public(&kit_key));
    let dns = Dns::new(a.addr());
    let kit = start(NAME, &dns, kit_key, edge_key, vec![port]);
    a.until(Duration::from_secs(10), "the handshake with the first edge", |e| e.peer_known());
    round_trip(&mut a, port, "through the first edge");

    // stale by the shortened clock, so the name is asked again, and still
    // gives the address in use: nothing moves
    idle(&mut a, Duration::from_millis(1500));
    assert!(kit.stats.lookups.load(Ordering::Relaxed) >= 3, "lookups: {}", kit.stats.lookups.load(Ordering::Relaxed));
    assert_eq!(kit.stats.reresolved.load(Ordering::Relaxed), 0);
    assert_eq!(edge_now(&kit.stats), Some(a.addr()));

    // the edge comes back elsewhere; the name now says so
    drop(a);
    let mut b = Edge::bound(edge_key, public(&kit_key), second);
    dns.set(Ok(vec![b.addr()]));
    b.until(Duration::from_secs(10), "the handshake with the moved edge", |e| e.peer_known());
    assert_eq!(kit.stats.reresolved.load(Ordering::Relaxed), 1);
    assert_eq!(edge_now(&kit.stats), Some(b.addr()));
    round_trip(&mut b, port, "through the moved edge");
}

#[test]
fn a_named_endpoint_follows_the_edge_to_a_new_address() {
    follows_a_moved_edge("127.0.0.1:0");
}

/// The name moves to an IPv6 address: the kit rebinds its UDP socket.
#[test]
fn a_named_endpoint_follows_the_edge_from_ipv4_to_ipv6() {
    if UdpSocket::bind("[::1]:0").is_err() {
        eprintln!("SKIPPED: no IPv6 loopback here");
        return;
    }
    follows_a_moved_edge("[::1]:0");
}

/// A failed or empty lookup keeps the address in use, and the tunnel with it.
#[test]
fn a_failed_lookup_keeps_the_address_in_use() {
    let port = echo_server();
    let (kit_key, edge_key) = (random_key(), random_key());
    let mut a = Edge::new(edge_key, public(&kit_key));
    let dns = Dns::new(a.addr());
    let kit = start(NAME, &dns, kit_key, edge_key, vec![port]);
    a.until(Duration::from_secs(10), "the handshake", |e| e.peer_known());
    for answer in [Err(io::Error::from(io::ErrorKind::TimedOut)), Ok(vec![])] {
        let before = dns.asked.load(Ordering::Relaxed);
        dns.set(answer);
        idle(&mut a, Duration::from_millis(1200));
        assert!(dns.asked.load(Ordering::Relaxed) > before, "the name was not asked again");
        assert_eq!(kit.stats.reresolved.load(Ordering::Relaxed), 0);
        assert_eq!(edge_now(&kit.stats), Some(a.addr()));
    }
    round_trip(&mut a, port, "still through the same edge");
}

/// An address literal is never looked up, at start or later.
#[test]
fn a_literal_endpoint_is_never_looked_up() {
    let port = echo_server();
    let (kit_key, edge_key) = (random_key(), random_key());
    let mut a = Edge::new(edge_key, public(&kit_key));
    let dns = Dns::new(a.addr());
    let kit = start(&a.addr().to_string(), &dns, kit_key, edge_key, vec![port]);
    a.until(Duration::from_secs(10), "the handshake", |e| e.peer_known());
    idle(&mut a, Duration::from_millis(1200));
    assert_eq!(dns.asked.load(Ordering::Relaxed), 0);
    assert_eq!(kit.stats.lookups.load(Ordering::Relaxed), 0);
}

#[test]
fn literals_and_the_choice_of_address() {
    assert!(is_literal("203.0.113.7:51820"));
    assert!(is_literal("[2001:db8::1]:51820"));
    assert!(!is_literal("edge.example.com:51820"));
    assert!(!is_literal("localhost:51820"));

    let v4a: SocketAddr = "192.0.2.1:51820".parse().unwrap();
    let v4b: SocketAddr = "192.0.2.2:51820".parse().unwrap();
    let v6: SocketAddr = "[2001:db8::1]:51820".parse().unwrap();
    // the address in use is still given: stay, whatever the order
    assert_eq!(pick(v4a, &[v6, v4b, v4a]), None);
    // moved: the same family first, then anything
    assert_eq!(pick(v4a, &[v6, v4b]), Some(v4b));
    assert_eq!(pick(v4a, &[v6]), Some(v6));
    assert_eq!(pick(v6, &[v4a, v4b]), Some(v4a));
}
