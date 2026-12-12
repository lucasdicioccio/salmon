//! The edge's side of the tunnel, for tests: boringtun + smoltcp on a UDP
//! socket, as the kernel and nginx are on the real edge.

#![allow(dead_code)]

use boringtun::noise::{Tunn, TunnResult};
use salmon_tunnel_kit::stack::{random_u64, PacketQueue};
use smoltcp::iface::{Config, Interface, SocketHandle, SocketSet};
use smoltcp::socket::tcp;
use smoltcp::wire::{HardwareAddress, IpAddress, IpCidr};
use std::io::{Read, Write};
use std::net::{Ipv4Addr, SocketAddr, TcpListener, UdpSocket};
use std::time::{Duration, Instant};

pub const KIT_ADDR: Ipv4Addr = Ipv4Addr::new(10, 77, 0, 20);
pub const EDGE_ADDR: Ipv4Addr = Ipv4Addr::new(10, 77, 0, 1);

pub fn random_key() -> [u8; 32] {
    let mut k = [0u8; 32];
    for chunk in k.chunks_mut(8) {
        chunk.copy_from_slice(&random_u64().to_ne_bytes());
    }
    k
}

pub fn public(k: &[u8; 32]) -> [u8; 32] {
    *boringtun::x25519::PublicKey::from(&boringtun::x25519::StaticSecret::from(*k)).as_bytes()
}

/// The edge's side: what the kernel and nginx do on the real edge.
pub struct Edge {
    tunn: Tunn,
    udp: UdpSocket,
    peer: Option<SocketAddr>,
    device: PacketQueue,
    iface: Interface,
    sockets: SocketSet<'static>,
    buf: Vec<u8>,
    out: Vec<u8>,
    pub datagrams_in: usize,
    last_tick: Instant,
}

impl Edge {
    pub fn new(edge_key: [u8; 32], kit_public: [u8; 32]) -> Edge {
        Edge::bound(edge_key, kit_public, "127.0.0.1:0")
    }

    pub fn bound(edge_key: [u8; 32], kit_public: [u8; 32], addr: &str) -> Edge {
        let udp = UdpSocket::bind(addr).unwrap();
        udp.set_nonblocking(true).unwrap();
        let tunn = Tunn::new(
            boringtun::x25519::StaticSecret::from(edge_key),
            boringtun::x25519::PublicKey::from(kit_public),
            None,
            None,
            7,
            None,
        );
        let mut device = PacketQueue::default();
        let mut config = Config::new(HardwareAddress::Ip);
        config.random_seed = random_u64();
        let mut iface = Interface::new(config, &mut device, smoltcp::time::Instant::now());
        iface.update_ip_addrs(|a| {
            let _ = a.push(IpCidr::new(IpAddress::Ipv4(EDGE_ADDR), 24));
        });
        Edge {
            tunn,
            udp,
            peer: None,
            device,
            iface,
            sockets: SocketSet::new(vec![]),
            buf: vec![0; 65536],
            out: vec![0; 65536],
            datagrams_in: 0,
            last_tick: Instant::now(),
        }
    }

    /// A handshake with the kit has completed.
    pub fn peer_known(&self) -> bool {
        self.tunn.time_since_last_handshake().is_some()
    }

    pub fn addr(&self) -> SocketAddr {
        self.udp.local_addr().unwrap()
    }

    pub fn step(&mut self) {
        while let Ok((n, from)) = self.udp.recv_from(&mut self.buf) {
            self.datagrams_in += 1;
            self.peer = Some(from); // roaming: the endpoint is the last one heard
            let mut res = self.tunn.decapsulate(Some(from.ip()), &self.buf[..n], &mut self.out);
            loop {
                match res {
                    TunnResult::WriteToNetwork(p) => {
                        self.udp.send_to(p, from).unwrap();
                        res = self.tunn.decapsulate(None, &[], &mut self.out);
                    }
                    TunnResult::WriteToTunnelV4(p, _) => {
                        self.device.rx.push_back(p.to_vec());
                        break;
                    }
                    _ => break,
                }
            }
        }
        if self.last_tick.elapsed() > Duration::from_millis(100) {
            self.last_tick = Instant::now();
            if let (TunnResult::WriteToNetwork(p), Some(peer)) = (self.tunn.update_timers(&mut self.out), self.peer) {
                self.udp.send_to(p, peer).unwrap();
            }
        }
        self.iface.poll(smoltcp::time::Instant::now(), &mut self.device, &mut self.sockets);
        while let Some(pkt) = self.device.tx.pop_front() {
            if let (TunnResult::WriteToNetwork(p), Some(peer)) = (self.tunn.encapsulate(&pkt, &mut self.out), self.peer) {
                self.udp.send_to(p, peer).unwrap();
            }
        }
    }

    pub fn connect(&mut self, port: u16) -> SocketHandle {
        let mut s = tcp::Socket::new(tcp::SocketBuffer::new(vec![0; 65536]), tcp::SocketBuffer::new(vec![0; 65536]));
        let local = 40000 + (random_u64() % 20000) as u16;
        s.connect(self.iface.context(), (IpAddress::Ipv4(KIT_ADDR), port), local).unwrap();
        self.sockets.add(s)
    }

    pub fn sock(&mut self, h: SocketHandle) -> &mut tcp::Socket<'static> {
        self.sockets.get_mut::<tcp::Socket>(h)
    }

    /// Step until `done` holds, or fail after `limit`.
    pub fn until(&mut self, limit: Duration, what: &str, mut done: impl FnMut(&mut Edge) -> bool) {
        let start = Instant::now();
        while !done(self) {
            assert!(start.elapsed() < limit, "timed out waiting for {what}");
            self.step();
            std::thread::sleep(Duration::from_millis(1));
        }
    }
}

/// A loopback server that echoes each connection until EOF, then closes.
pub fn echo_server() -> u16 {
    let l = TcpListener::bind("127.0.0.1:0").unwrap();
    let port = l.local_addr().unwrap().port();
    std::thread::spawn(move || {
        for c in l.incoming() {
            let Ok(mut c) = c else { return };
            std::thread::spawn(move || {
                let mut buf = [0u8; 8192];
                loop {
                    match c.read(&mut buf) {
                        Ok(0) | Err(_) => return,
                        Ok(n) => {
                            if c.write_all(&buf[..n]).is_err() {
                                return;
                            }
                        }
                    }
                }
            });
        }
    });
    port
}

/// Send `payload` on `h` and read it all back, stepping the edge.
pub fn echo_through(edge: &mut Edge, h: SocketHandle, payload: &[u8]) -> Vec<u8> {
    let mut sent = 0;
    let mut got = vec![];
    let start = Instant::now();
    while got.len() < payload.len() {
        assert!(start.elapsed() < Duration::from_secs(20), "echo stalled at {} of {} bytes", got.len(), payload.len());
        edge.step();
        let s = edge.sock(h);
        if sent < payload.len() && s.can_send() {
            sent += s.send_slice(&payload[sent..]).unwrap();
        }
        let mut buf = [0u8; 8192];
        while s.can_recv() {
            let n = s.recv_slice(&mut buf).unwrap();
            got.extend_from_slice(&buf[..n]);
        }
        std::thread::sleep(Duration::from_millis(1));
    }
    got
}
