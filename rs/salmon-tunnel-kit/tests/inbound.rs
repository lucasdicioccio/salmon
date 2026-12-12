//! The inbound path, end to end in one process and without privileges: a
//! stand-in edge (boringtun + smoltcp on its own UDP socket, 10.77.0.1) dials
//! the kit's tunnel address over real WireGuard on 127.0.0.1, and the kit
//! splices the connection to a TCP server on 127.0.0.1.

mod common;

use common::{echo_server, echo_through, public, random_key, Edge, KIT_ADDR};
use salmon_tunnel_kit::join::{Forward, Join};
use salmon_tunnel_kit::key::PrivateKey;
use salmon_tunnel_kit::kit::{Kit, Stats};
use smoltcp::socket::tcp;
use std::net::{Ipv4Addr, TcpListener};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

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

fn start(ports: Vec<u16>, keepalive: Option<u16>) -> (Edge, Running) {
    start_forwards(ports.into_iter().map(Forward::same).collect(), keepalive)
}

fn start_forwards(ports: Vec<Forward>, keepalive: Option<u16>) -> (Edge, Running) {
    let kit_key = random_key();
    let edge_key = random_key();
    let edge = Edge::new(edge_key, public(&kit_key));
    let join = Join {
        endpoint: edge.addr().to_string(),
        edge_public_key: public(&edge_key),
        address: KIT_ADDR,
        subnet: (Ipv4Addr::new(10, 77, 0, 0), 24),
        keepalive_seconds: keepalive,
        ports,
    };
    let mut kit = Kit::new(join, &PrivateKey::from_bytes(kit_key)).unwrap();
    let stop = Arc::new(AtomicBool::new(false));
    let stats = kit.stats();
    let s = stop.clone();
    let thread = std::thread::spawn(move || kit.run(&s).unwrap());
    (edge, Running { stop, stats, thread: Some(thread) })
}

#[test]
fn a_connection_from_the_edge_reaches_loopback_and_back() {
    let port = echo_server();
    let (mut edge, kit) = start(vec![port], Some(25));
    let h = edge.connect(port);
    edge.until(Duration::from_secs(10), "the tunnel connection", |e| e.sock(h).state() == tcp::State::Established);

    // more than one socket buffer, so the splice's back-pressure is exercised
    let payload: Vec<u8> = (0..300_000u32).map(|i| (i % 251) as u8).collect();
    let got = echo_through(&mut edge, h, &payload);
    assert_eq!(got, payload);
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 1);

    // the edge closes: the FIN reaches the server, whose close comes back
    edge.sock(h).close();
    edge.until(Duration::from_secs(10), "the close to come back", |e| {
        matches!(e.sock(h).state(), tcp::State::Closed | tcp::State::TimeWait)
    });
    edge.until(Duration::from_secs(10), "the kit to drop the connection", |_| kit.stats.open.load(Ordering::Relaxed) == 0);
    assert!(kit.stats.handshake_age_ms.load(Ordering::Relaxed) < 60_000);
}

#[test]
fn concurrent_connections_on_two_ports() {
    let p1 = echo_server();
    let p2 = echo_server();
    let (mut edge, kit) = start(vec![p1, p2], Some(25));
    let hs: Vec<_> = [p1, p1, p2].iter().map(|p| edge.connect(*p)).collect();
    edge.until(Duration::from_secs(10), "three connections", |e| {
        hs.iter().all(|h| e.sock(*h).state() == tcp::State::Established)
    });
    for (i, h) in hs.iter().enumerate() {
        let msg = format!("connection {i} says hello");
        assert_eq!(echo_through(&mut edge, *h, msg.as_bytes()), msg.as_bytes());
    }
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 3);
    edge.until(Duration::from_secs(5), "the kit to count them open", |_| kit.stats.open.load(Ordering::Relaxed) == 3);
}

#[test]
fn an_undeclared_port_is_refused_by_the_stack() {
    let declared = echo_server();
    let undeclared = echo_server();
    let (mut edge, kit) = start(vec![declared], Some(25));
    let h = edge.connect(undeclared);
    edge.until(Duration::from_secs(10), "the reset", |e| e.sock(h).state() == tcp::State::Closed);
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 0);
}

#[test]
fn a_declared_port_with_nothing_on_loopback_is_reset() {
    // bind and drop, so the port is very likely free
    let port = TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port();
    let (mut edge, kit) = start(vec![port], Some(25));
    let h = edge.connect(port);
    edge.until(Duration::from_secs(10), "the reset", |e| e.sock(h).state() == tcp::State::Closed);
    assert_eq!(kit.stats.refused.load(Ordering::Relaxed), 1);
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 0);
}

/// A remapped entry: the edge dials tunnel port 8080 and the kit splices it
/// to the service's own port on loopback. The service's port is not itself
/// open on the tunnel (it is not listed), and two tunnel ports may share one
/// local port.
#[test]
fn a_remapped_port_reaches_its_local_port() {
    let local = echo_server();
    let other = echo_server();
    let forwards = vec![
        Forward { port: 8080, local_port: local },
        Forward { port: 8443, local_port: local },
        Forward::same(other),
    ];
    let (mut edge, kit) = start_forwards(forwards, Some(25));
    let hs: Vec<_> = [8080, 8443, other].iter().map(|p| edge.connect(*p)).collect();
    edge.until(Duration::from_secs(10), "three connections", |e| {
        hs.iter().all(|h| e.sock(*h).state() == tcp::State::Established)
    });
    let payload: Vec<u8> = (0..100_000u32).map(|i| (i % 241) as u8).collect();
    for h in &hs {
        assert_eq!(echo_through(&mut edge, *h, &payload), payload);
    }
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 3);

    // the local port is not on the tunnel: only what join.json lists is
    let direct = edge.connect(local);
    edge.until(Duration::from_secs(10), "the reset", |e| e.sock(direct).state() == tcp::State::Closed);
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 3);
}

#[test]
fn a_remapped_port_with_nothing_on_its_local_port_is_reset() {
    let free = TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port();
    let tunnel_side = echo_server(); // something answers on the tunnel port's own number: it must not be used
    let (mut edge, kit) = start_forwards(vec![Forward { port: tunnel_side, local_port: free }], Some(25));
    let h = edge.connect(tunnel_side);
    edge.until(Duration::from_secs(10), "the reset", |e| e.sock(h).state() == tcp::State::Closed);
    assert_eq!(kit.stats.refused.load(Ordering::Relaxed), 1);
    assert_eq!(kit.stats.accepted.load(Ordering::Relaxed), 0);
}

/// The keepalive comes from `join.json`: with 1 second the idle kit sends a
/// datagram every second; with it off, an idle kit sends nothing.
#[test]
fn keepalive_follows_join_json() {
    for (keepalive, expect_some) in [(Some(1u16), true), (None, false)] {
        let port = echo_server();
        let (mut edge, kit) = start(vec![port], keepalive);
        edge.until(Duration::from_secs(10), "the handshake", |_| {
            kit.stats.handshake_age_ms.load(Ordering::Relaxed) != u64::MAX
        });
        // let the handshake's own confirmation go by
        let settle = Instant::now();
        while settle.elapsed() < Duration::from_millis(500) {
            edge.step();
            std::thread::sleep(Duration::from_millis(5));
        }
        let before = edge.datagrams_in;
        let idle = Instant::now();
        while idle.elapsed() < Duration::from_millis(3500) {
            edge.step();
            std::thread::sleep(Duration::from_millis(5));
        }
        let idle_datagrams = edge.datagrams_in - before;
        if expect_some {
            assert!(idle_datagrams >= 2, "keepalive 1s: {idle_datagrams} datagrams in 3.5s idle");
        } else {
            assert_eq!(idle_datagrams, 0, "keepalive off: the idle kit sent {idle_datagrams} datagrams");
        }
    }
}
