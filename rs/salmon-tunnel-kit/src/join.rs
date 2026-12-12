//! `join.json`: what `salmon-tunnel config kit-issue` writes beside a kit's
//! key (spec `specs/self-hosted-tunnel.md`, 5.3). It holds no secret.
//!
//! ```json
//! {"version": 1,
//!  "endpoint": "edge.example.com:51820",
//!  "edge_public_key": "<base64, 32 bytes>",
//!  "address": "10.77.0.20",
//!  "subnet": "10.77.0.0/24",
//!  "keepalive_seconds": 25,
//!  "ports": [8080, {"port": 9000, "local_port": 3000}]}
//! ```
//!
//! Every key is required and an unknown key is refused, as the turnup file
//! is: a misspelt `keepalive_secnds` must not silently mean "no keepalive".
//! `keepalive_seconds: 0` turns the keepalive off (a kit with a public
//! address). The kit forwards each port in `ports` arriving on `address`
//! through the tunnel to `127.0.0.1:<same port>`; an entry
//! `{"port": P, "local_port": L}` forwards tunnel port P to `127.0.0.1:L`
//! instead (the service listens on another port than the edge dials). Both
//! keys of such an entry are required and no other is read. A tunnel port is
//! listed once; two tunnel ports may go to one local port.

use base64::Engine as _;
use serde_json::{Map, Value};
use std::net::Ipv4Addr;

/// The only `version` this kit reads.
pub const VERSION: u64 = 1;

const KEYS: [&str; 7] = [
    "version",
    "endpoint",
    "edge_public_key",
    "address",
    "subnet",
    "keepalive_seconds",
    "ports",
];

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Join {
    /// `host:port` of the edge's WireGuard listener, resolved when the kit starts;
    /// a name (not an address) is looked up again while the session is stale (`kit.rs`).
    pub endpoint: String,
    pub edge_public_key: [u8; 32],
    /// The kit's own address inside the tunnel.
    pub address: Ipv4Addr,
    /// The tunnel's subnet: the only sources the kit accepts packets from.
    pub subnet: (Ipv4Addr, u8),
    /// `None` for `0`.
    pub keepalive_seconds: Option<u16>,
    pub ports: Vec<Forward>,
}

/// One entry of `ports`: connections to `port` on the tunnel address are
/// spliced to `127.0.0.1:local_port`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Forward {
    pub port: u16,
    pub local_port: u16,
}

impl Forward {
    /// A tunnel port forwarded to the same port on loopback (a bare number in `ports`).
    pub fn same(port: u16) -> Forward {
        Forward { port, local_port: port }
    }
}

impl std::fmt::Display for Forward {
    /// `8080`, or `9000->3000` when remapped.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.port == self.local_port {
            write!(f, "{}", self.port)
        } else {
            write!(f, "{}->{}", self.port, self.local_port)
        }
    }
}

impl Join {
    pub fn subnet_contains(&self, a: Ipv4Addr) -> bool {
        let (net, len) = self.subnet;
        let mask = if len == 0 { 0 } else { u32::MAX << (32 - u32::from(len)) };
        u32::from(a) & mask == u32::from(net) & mask
    }
}

/// Parse a `join.json`, collecting every refusal rather than stopping at the
/// first (the turnup binary's `*Problems` shape).
pub fn parse(text: &str) -> Result<Join, Vec<String>> {
    let v: Value = serde_json::from_str(text).map_err(|e| vec![format!("join.json is not JSON: {e}")])?;
    let Value::Object(o) = v else {
        return Err(vec!["join.json is not a JSON object".into()]);
    };
    let mut problems = Vec::new();
    for k in o.keys() {
        if !KEYS.contains(&k.as_str()) {
            problems.push(format!("unknown key {k:?}"));
        }
    }
    match o.get("version").and_then(Value::as_u64) {
        Some(VERSION) => {}
        Some(n) => problems.push(format!("version {n} is not one this kit reads ({VERSION})")),
        None => problems.push("version: missing or not a number".into()),
    }
    let endpoint = string(&o, "endpoint", &mut problems).and_then(|s| {
        match s.rsplit_once(':') {
            Some((h, p)) if !h.is_empty() && p.parse::<u16>().is_ok_and(|p| p != 0) => Some(s),
            _ => {
                problems.push(format!("endpoint {s:?} is not host:port"));
                None
            }
        }
    });
    let edge_public_key = string(&o, "edge_public_key", &mut problems).and_then(|s| {
        match base64::engine::general_purpose::STANDARD.decode(s.trim()) {
            Ok(b) if b.len() == 32 => {
                let mut k = [0u8; 32];
                k.copy_from_slice(&b);
                Some(k)
            }
            _ => {
                problems.push("edge_public_key is not a base64 WireGuard key (32 bytes)".into());
                None
            }
        }
    });
    let address = string(&o, "address", &mut problems).and_then(|s| match s.parse::<Ipv4Addr>() {
        Ok(a) => Some(a),
        Err(_) => {
            problems.push(format!("address {s:?} is not an IPv4 address"));
            None
        }
    });
    let subnet = string(&o, "subnet", &mut problems).and_then(|s| {
        let parsed = s
            .split_once('/')
            .and_then(|(a, l)| Some((a.parse::<Ipv4Addr>().ok()?, l.parse::<u8>().ok()?)))
            .filter(|(_, l)| *l <= 32);
        if parsed.is_none() {
            problems.push(format!("subnet {s:?} is not an IPv4 CIDR"));
        }
        parsed
    });
    let keepalive_seconds = match o.get("keepalive_seconds").and_then(Value::as_u64) {
        Some(0) => Some(None),
        Some(n) if n <= u64::from(u16::MAX) => Some(Some(n as u16)),
        Some(n) => {
            problems.push(format!("keepalive_seconds {n} is out of range"));
            None
        }
        None => {
            problems.push("keepalive_seconds: missing or not a number (0 turns it off)".into());
            None
        }
    };
    let ports = match o.get("ports") {
        Some(Value::Array(xs)) if !xs.is_empty() => {
            let mut ports: Vec<Forward> = Vec::new();
            for x in xs {
                let Some(f) = forward(x, &mut problems) else { continue };
                if ports.iter().any(|p| p.port == f.port) {
                    problems.push(format!("port {} is listed twice", f.port));
                } else {
                    ports.push(f);
                }
            }
            Some(ports)
        }
        _ => {
            problems.push("ports: missing, empty or not a list".into());
            None
        }
    };
    if let (Some(a), Some((net, len))) = (address, subnet) {
        let j = Join {
            endpoint: String::new(),
            edge_public_key: [0; 32],
            address: a,
            subnet: (net, len),
            keepalive_seconds: None,
            ports: vec![],
        };
        if !j.subnet_contains(a) {
            problems.push(format!("address {a} is outside subnet {net}/{len}"));
        }
    }
    if !problems.is_empty() {
        return Err(problems);
    }
    Ok(Join {
        endpoint: endpoint.unwrap().to_string(),
        edge_public_key: edge_public_key.unwrap(),
        address: address.unwrap(),
        subnet: subnet.unwrap(),
        keepalive_seconds: keepalive_seconds.unwrap(),
        ports: ports.unwrap(),
    })
}

fn tcp_port(v: Option<&Value>) -> Option<u16> {
    v.and_then(Value::as_u64).filter(|p| (1..=65535).contains(p)).map(|p| p as u16)
}

/// One entry of `ports`: a port, or `{"port": P, "local_port": L}`.
fn forward(x: &Value, problems: &mut Vec<String>) -> Option<Forward> {
    match x {
        Value::Object(e) => {
            let before = problems.len();
            for k in e.keys() {
                if k != "port" && k != "local_port" {
                    problems.push(format!("ports: unknown key {k:?} in {x}"));
                }
            }
            let port = tcp_port(e.get("port"));
            let local_port = tcp_port(e.get("local_port"));
            if port.is_none() {
                problems.push(format!("ports: {x}: port is missing or not a TCP port"));
            }
            if local_port.is_none() {
                problems.push(format!("ports: {x}: local_port is missing or not a TCP port"));
            }
            match (port, local_port) {
                (Some(port), Some(local_port)) if problems.len() == before => Some(Forward { port, local_port }),
                _ => None,
            }
        }
        _ => match tcp_port(Some(x)) {
            Some(p) => Some(Forward::same(p)),
            None => {
                problems.push(format!("ports: {x} is not a TCP port"));
                None
            }
        },
    }
}

fn string<'a>(o: &'a Map<String, Value>, k: &str, problems: &mut Vec<String>) -> Option<&'a str> {
    match o.get(k).and_then(Value::as_str) {
        Some(s) => Some(s),
        None => {
            problems.push(format!("{k}: missing or not a string"));
            None
        }
    }
}
