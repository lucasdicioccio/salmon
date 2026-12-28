//! Netlink messages as bytes: attributes, the address and route of the card,
//! and the batch that replaces the packet rules. Pure; [`crate::os`] sends.

use std::net::Ipv4Addr;

use crate::rules::{Chain, Match, Rule};

const NLM_F_REQUEST: u16 = 1;
const NLM_F_ACK: u16 = 4;
const NLM_F_REPLACE: u16 = 0x100;
const NLM_F_CREATE: u16 = 0x400;
const NLM_F_APPEND: u16 = 0x800;
const NESTED: u16 = 0x8000;

pub const NLMSG_ERROR: u16 = 2;

/// One attribute: length, type, value, padding to 4 bytes.
pub fn attr(kind: u16, value: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(value.len() + 7);
    out.extend(((value.len() + 4) as u16).to_ne_bytes());
    out.extend(kind.to_ne_bytes());
    out.extend(value);
    out.resize(out.len().next_multiple_of(4), 0);
    out
}

fn nested(kind: u16, attrs: &[Vec<u8>]) -> Vec<u8> {
    attr(kind | NESTED, &attrs.concat())
}

fn text(kind: u16, s: &str) -> Vec<u8> {
    attr(kind, &[s.as_bytes(), b"\0"].concat())
}

fn be32(kind: u16, v: u32) -> Vec<u8> {
    attr(kind, &v.to_be_bytes())
}

/// One message with its header.
pub fn message(kind: u16, flags: u16, seq: u32, body: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(16 + body.len());
    out.extend(((16 + body.len()) as u32).to_ne_bytes());
    out.extend(kind.to_ne_bytes());
    out.extend(flags.to_ne_bytes());
    out.extend(seq.to_ne_bytes());
    out.extend(0u32.to_ne_bytes());
    out.extend(body);
    out.resize(out.len().next_multiple_of(4), 0);
    out
}

/// The messages in a buffer: kind, sequence number, body. Stops at the first
/// one that does not fit.
pub fn messages(mut buf: &[u8]) -> Vec<(u16, u32, Vec<u8>)> {
    let mut out = Vec::new();
    while let Some(head) = buf.get(..16) {
        let len = u32::from_ne_bytes([head[0], head[1], head[2], head[3]]) as usize;
        let Some(body) = buf.get(16..len) else { break };
        out.push((
            u16::from_ne_bytes([head[4], head[5]]),
            u32::from_ne_bytes([head[8], head[9], head[10], head[11]]),
            body.to_vec(),
        ));
        buf = buf.get(len.next_multiple_of(4)..).unwrap_or_default();
    }
    out
}

/// The errno in the body of an [`NLMSG_ERROR`]; 0 is an acknowledgement.
pub fn error_code(body: &[u8]) -> i32 {
    match body.get(..4) {
        Some(b) => i32::from_ne_bytes([b[0], b[1], b[2], b[3]]).saturating_neg(),
        None => libc::EPROTO,
    }
}

// ---- the card -------------------------------------------------------------

const RTM_NEWLINK: u16 = 16;
const RTM_NEWADDR: u16 = 20;
const RTM_NEWROUTE: u16 = 24;
const AF_INET: u8 = 2;

/// The address first, then the card up, then the default route; each to be
/// acknowledged before the next.
pub fn configure(
    index: u32,
    address: Ipv4Addr,
    prefix: u8,
    gateway: Option<Ipv4Addr>,
) -> Vec<Vec<u8>> {
    let flags = NLM_F_REQUEST | NLM_F_ACK | NLM_F_CREATE | NLM_F_REPLACE;
    let mut addr = vec![AF_INET, prefix, 0, 0];
    addr.extend(index.to_ne_bytes());
    addr.extend(attr(2, &address.octets())); // IFA_LOCAL
    addr.extend(attr(1, &address.octets())); // IFA_ADDRESS
    let mut link = vec![0u8; 4];
    link.extend(index.to_ne_bytes());
    link.extend((libc::IFF_UP as u32).to_ne_bytes()); // flags
    link.extend((libc::IFF_UP as u32).to_ne_bytes()); // which of them change
    let mut out = vec![
        message(RTM_NEWADDR, flags, 1, &addr),
        message(RTM_NEWLINK, NLM_F_REQUEST | NLM_F_ACK, 2, &link),
    ];
    if let Some(g) = gateway {
        // the main table, set at boot, everywhere, unicast
        let mut route = vec![AF_INET, 0, 0, 0, 254, 3, 0, 1, 0, 0, 0, 0];
        route.extend(attr(5, &g.octets())); // RTA_GATEWAY
        route.extend(attr(4, &index.to_ne_bytes())); // RTA_OIF
        out.push(message(RTM_NEWROUTE, flags, 3, &route));
    }
    out
}

// ---- nf_tables ------------------------------------------------------------

const NFT: u16 = 10 << 8;
const NEWTABLE: u16 = NFT;
const DELTABLE: u16 = NFT | 2;
const NEWCHAIN: u16 = NFT | 3;
const NEWRULE: u16 = NFT | 6;
const BATCH_BEGIN: u16 = 16;
const BATCH_END: u16 = 17;
const NF_ACCEPT: u32 = 1;
const NF_DROP: u32 = 0;
const REG_VERDICT: u32 = 0;
const REG: u32 = 1;

pub const TABLE: &str = "salmon";

fn nf(kind: u16, flags: u16, seq: u32, family: u8, res: u16, attrs: &[Vec<u8>]) -> Vec<u8> {
    let mut body = vec![family, 0];
    body.extend(res.to_be_bytes());
    body.extend(attrs.concat());
    message(kind, NLM_F_REQUEST | flags, seq, &body)
}

/// One transaction: whatever table there was goes, and the new one comes with
/// both chains dropping by default. The kernel applies all of it or nothing.
/// Returns the bytes and the sequence numbers that will be acknowledged.
pub fn replace_rules(rules: &[Rule]) -> (Vec<u8>, Vec<u32>) {
    let table = |kind| text(kind, TABLE);
    let mut seq = 0;
    let mut acked = Vec::new();
    let mut out = nf(BATCH_BEGIN, 0, 0, 0, NFT >> 8, &[]);
    let mut add = |kind, flags, attrs: &[Vec<u8>]| {
        seq += 1;
        acked.push(seq);
        out.extend(nf(kind, flags | NLM_F_ACK, seq, AF_INET, 0, attrs));
    };
    add(NEWTABLE, NLM_F_CREATE, &[table(1)]); // so that there is one to delete
    add(DELTABLE, 0, &[table(1)]);
    add(NEWTABLE, NLM_F_CREATE, &[table(1)]);
    for chain in Chain::ALL {
        add(
            NEWCHAIN,
            NLM_F_CREATE,
            &[
                table(1),
                text(3, chain.name()),
                nested(4, &[be32(1, chain.hook()), be32(2, 0)]), // hook, priority
                be32(5, NF_DROP),                                // policy
                text(7, "filter"),
            ],
        );
    }
    for r in rules {
        let mut exprs: Vec<Vec<u8>> = r.matches.iter().flat_map(expressions).collect();
        exprs.push(expression(
            "immediate",
            &[
                be32(1, REG_VERDICT),
                nested(2, &[nested(2, &[be32(1, NF_ACCEPT)])]),
            ],
        ));
        add(
            NEWRULE,
            NLM_F_CREATE | NLM_F_APPEND,
            &[table(1), text(2, r.chain.name()), nested(4, &exprs)],
        );
    }
    out.extend(nf(BATCH_END, 0, seq + 1, 0, NFT >> 8, &[]));
    (out, acked)
}

/// One transaction that leaves no table of ours.
pub fn no_rules() -> (Vec<u8>, Vec<u32>) {
    let mut out = nf(BATCH_BEGIN, 0, 0, 0, NFT >> 8, &[]);
    for (seq, kind, flags) in [(1, NEWTABLE, NLM_F_CREATE), (2, DELTABLE, 0)] {
        let table = [text(1, TABLE)];
        out.extend(nf(kind, flags | NLM_F_ACK, seq, AF_INET, 0, &table));
    }
    out.extend(nf(BATCH_END, 0, 3, 0, NFT >> 8, &[]));
    (out, vec![1, 2])
}

fn expression(name: &str, data: &[Vec<u8>]) -> Vec<u8> {
    nested(1, &[text(1, name), nested(2, data)])
}

fn meta(key: u32) -> Vec<u8> {
    expression("meta", &[be32(1, REG), be32(2, key)])
}

/// Bytes of a header: base 1 is the network's, 2 the transport's.
fn payload(base: u32, offset: u32, len: u32) -> Vec<u8> {
    expression(
        "payload",
        &[be32(1, REG), be32(2, base), be32(3, offset), be32(4, len)],
    )
}

fn masked(mask: &[u8]) -> Vec<u8> {
    let zeros = vec![0u8; mask.len()];
    expression(
        "bitwise",
        &[
            be32(1, REG),
            be32(2, REG),
            be32(3, mask.len() as u32),
            nested(4, &[attr(1, mask)]),
            nested(5, &[attr(1, &zeros)]),
        ],
    )
}

/// Compares the register: op 0 is equal, 1 is not equal.
fn compare(op: u32, value: &[u8]) -> Vec<u8> {
    expression(
        "cmp",
        &[be32(1, REG), be32(2, op), nested(3, &[attr(1, value)])],
    )
}

fn expressions(m: &Match) -> Vec<Vec<u8>> {
    const IIF: u32 = 4;
    const OIF: u32 = 5;
    const SKUID: u32 = 10;
    const L4PROTO: u32 = 16;
    const LOOPBACK: u32 = 1;
    match m {
        Match::FromLoopback => vec![meta(IIF), compare(0, &LOOPBACK.to_ne_bytes())],
        Match::ToLoopback => vec![meta(OIF), compare(0, &LOOPBACK.to_ne_bytes())],
        Match::Known => vec![
            expression("ct", &[be32(1, REG), be32(2, 0)]), // state
            masked(&6u32.to_ne_bytes()),                   // established | related
            compare(1, &0u32.to_ne_bytes()),
        ],
        Match::Protocol(p) => vec![meta(L4PROTO), compare(0, &[p.number()])],
        Match::To(n) => vec![
            payload(1, 16, 4),
            masked(&crate::spec::mask(n.prefix).to_be_bytes()),
            compare(0, &n.address.octets()),
        ],
        Match::Port(p) => vec![payload(2, 2, 2), compare(0, &p.to_be_bytes())],
        Match::Sender(uid) => vec![meta(SKUID), compare(0, &uid.to_ne_bytes())],
    }
}
