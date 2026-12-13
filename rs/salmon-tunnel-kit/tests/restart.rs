//! A kit comes back after an edge outage longer than boringtun's handshake
//! retries (`REKEY_ATTEMPT_TIME`, 90 s): boringtun then stops sending
//! anything, keepalives included, until it is asked for a handshake, and the
//! kit asks once per keepalive interval (`kit::restart_due`).
//!
//! Found by the turnup's ssh pass (`Test.TunnelTurnupSshSpec`, step 9): the
//! Rust kit did not come back after the edge had been down for about five
//! minutes, until it was restarted.

mod common;

use common::{public, random_key, Edge, KIT_ADDR};
use salmon_tunnel_kit::join::{Forward, Join};
use salmon_tunnel_kit::key::PrivateKey;
use salmon_tunnel_kit::kit::{restart_due, Kit};
use std::net::{Ipv4Addr, UdpSocket};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};

#[test]
fn restart_due_once_per_keepalive_interval_and_never_without_one() {
    assert!(!restart_due(Some(25), Duration::from_secs(24)));
    assert!(restart_due(Some(25), Duration::from_secs(25)));
    assert!(restart_due(Some(1), Duration::from_secs(90)));
    assert!(!restart_due(Some(0), Duration::from_secs(3600)));
    assert!(!restart_due(None, Duration::from_secs(3600)));
}

/// About 100 s (boringtun's 90 s are constants): `cargo test -p
/// salmon-tunnel-kit --test restart -- --ignored`.
#[test]
#[ignore = "about 100 s: boringtun's REKEY_ATTEMPT_TIME is 90 s and not configurable"]
fn a_kit_comes_back_after_its_handshake_retries_gave_up() {
    // an address with no edge on it yet: the kit's handshakes go nowhere
    let addr = {
        let probe = UdpSocket::bind("127.0.0.1:0").unwrap();
        probe.local_addr().unwrap()
    };
    let kit_key = random_key();
    let edge_key = random_key();
    let join = Join {
        endpoint: addr.to_string(),
        edge_public_key: public(&edge_key),
        address: KIT_ADDR,
        subnet: (Ipv4Addr::new(10, 77, 0, 0), 24),
        keepalive_seconds: Some(1),
        ports: vec![Forward::same(9)],
    };
    let mut kit = Kit::new(join, &PrivateKey::from_bytes(kit_key)).unwrap();
    let stats = kit.stats();
    let stop = Arc::new(AtomicBool::new(false));
    let s = stop.clone();
    let thread = std::thread::spawn(move || kit.run(&s).unwrap());

    // past boringtun's 90 s of retries (counted from the kit's first handshake): it has given up
    let start = Instant::now();
    while start.elapsed() < Duration::from_secs(95) {
        if start.elapsed() < Duration::from_secs(85) {
            assert_eq!(stats.restarted.load(Ordering::Relaxed), 0, "restarted before boringtun gave up");
        }
        std::thread::sleep(Duration::from_millis(200));
    }

    // the edge comes up on that address: the kit's next attempt (every 5 s) finds it; without a
    // restart, boringtun sends nothing more and this times out
    let mut edge = Edge::bound(edge_key, public(&kit_key), &addr.to_string());
    edge.until(Duration::from_secs(20), "a handshake after the outage", |e| e.peer_known());
    assert!(stats.restarted.load(Ordering::Relaxed) >= 1);

    stop.store(true, Ordering::Relaxed);
    thread.join().unwrap();
}
