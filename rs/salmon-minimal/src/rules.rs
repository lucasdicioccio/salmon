//! Which packets may pass, as data. [`crate::netlink`] writes them for the
//! kernel; [`allows`] is the same meaning in Rust, for the tests.
//!
//! IPv4 only: this kernel has no IPv6 and no raw access to the card.

use std::net::Ipv4Addr;

use crate::spec::{Network, Protocol, Spec};

/// Who the supervisor is: the only one that may talk to the status sink.
pub const ROOT: u32 = 0;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Chain {
    Input,
    Output,
}

impl Chain {
    pub const ALL: [Chain; 2] = [Chain::Input, Chain::Output];

    pub fn name(self) -> &'static str {
        match self {
            Chain::Input => "input",
            Chain::Output => "output",
        }
    }

    /// The netfilter hook: local in, local out.
    pub fn hook(self) -> u32 {
        match self {
            Chain::Input => 1,
            Chain::Output => 3,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Match {
    FromLoopback,
    ToLoopback,
    /// Part of, or an error about, a connection that was let through.
    Known,
    Protocol(Protocol),
    To(Network),
    /// The destination port. Only after a [`Match::Protocol`].
    Port(u16),
    /// The user of the socket.
    Sender(u32),
}

/// A packet for which every match holds is accepted. What no rule accepts is
/// dropped: that is the chains' policy.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Rule {
    pub chain: Chain,
    pub matches: Vec<Match>,
}

pub fn rules(spec: &Spec) -> Vec<Rule> {
    let rule = |chain, matches| Rule { chain, matches };
    let mut out = vec![
        rule(Chain::Input, vec![Match::FromLoopback]),
        rule(Chain::Input, vec![Match::Known]),
        rule(Chain::Output, vec![Match::ToLoopback]),
        rule(Chain::Output, vec![Match::Known]),
    ];
    if let Some(port) = spec.job.port {
        out.push(rule(
            Chain::Input,
            vec![Match::Protocol(Protocol::Tcp), Match::Port(port)],
        ));
    }
    let mut to = |uid, network, protocol, port| {
        out.push(rule(
            Chain::Output,
            vec![
                Match::Sender(uid),
                Match::To(network),
                Match::Protocol(protocol),
                Match::Port(port),
            ],
        ))
    };
    for o in &spec.outgoing {
        to(spec.job.uid, o.network, o.protocol, o.port);
    }
    if let Some(s) = &spec.status.sink {
        let host = Network {
            address: s.address,
            prefix: 32,
        };
        to(ROOT, host, Protocol::Tcp, s.port);
    }
    out
}

/// A packet, as far as the rules look at it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Packet {
    pub chain: Chain,
    pub loopback: bool,
    pub known: bool,
    pub protocol: Protocol,
    pub to: Ipv4Addr,
    pub port: u16,
    /// Of the sending socket; meaningless on the way in.
    pub sender: u32,
}

pub fn allows(rules: &[Rule], p: &Packet) -> bool {
    let holds = |m: &Match| match m {
        Match::FromLoopback | Match::ToLoopback => p.loopback,
        Match::Known => p.known,
        Match::Protocol(q) => p.protocol == *q,
        Match::To(n) => n.contains(p.to),
        Match::Port(q) => p.port == *q,
        Match::Sender(u) => p.sender == *u,
    };
    rules
        .iter()
        .any(|r| r.chain == p.chain && r.matches.iter().all(holds))
}
