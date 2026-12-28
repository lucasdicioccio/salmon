//! `/etc/salmon-minimal.json`: what the image declares. Written by
//! `SreBox.MinimalImage` (salmon-ops-recipes) and read here;
//! `rs/fixtures/minimal-image.json` holds examples both sides are tested with.
//!
//! Strict, like the spawn protocol: an unknown field is refused, because a
//! field that is ignored is a protection nobody gets.

use std::net::Ipv4Addr;

use salmon_init::json::{self, Json};

pub const PATH: &str = "/etc/salmon-minimal.json";
/// Where the job finds its secrets, one file each.
pub const SECRETS_DIR: &str = "/secrets";
/// Where one of several programs finds its files.
pub const FILES_DIR: &str = "/job";
/// The job's writable space, and its working directory.
pub const SCRATCH_DIR: &str = "/tmp";
/// The least memory a job may be given.
pub const MIN_MEMORY: i64 = 4 << 20;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Spec {
    pub name: String,
    pub job: Job,
    pub outgoing: Vec<Outgoing>,
    pub status: Status,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Job {
    pub argv: Vec<String>,
    pub env: Vec<(String, String)>,
    pub uid: u32,
    pub gid: u32,
    /// The one port packets may come in to.
    pub port: Option<u16>,
    pub memory_bytes: i64,
    pub scratch_bytes: i64,
    pub processes: i64,
    /// Of one processor: 150 is one and a half.
    pub cpu_percent: Option<i64>,
    pub health: Option<Health>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Health {
    pub path: String,
    pub every_ms: i64,
    /// This many in a row and the job is started again.
    pub failures: i64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Protocol {
    Tcp,
    Udp,
}

impl Protocol {
    pub fn number(self) -> u8 {
        match self {
            Protocol::Tcp => 6,
            Protocol::Udp => 17,
        }
    }
}

/// Somewhere the job may send to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Outgoing {
    pub network: Network,
    pub protocol: Protocol,
    pub port: u16,
}

/// An IPv4 network, no bit set after the prefix.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Network {
    pub address: Ipv4Addr,
    pub prefix: u8,
}

pub fn mask(prefix: u8) -> u32 {
    if prefix == 0 {
        0
    } else {
        u32::MAX << (32 - u32::from(prefix.min(32)))
    }
}

/// `A.B.C.D/N`, whatever the bits after the prefix.
pub fn address_and_prefix(s: &str) -> Option<(Ipv4Addr, u8)> {
    let (a, p) = s.split_once('/')?;
    let prefix: u8 = p.parse().ok()?;
    if prefix > 32 || p.len() > 2 || p.starts_with('+') {
        return None;
    }
    Some((a.parse().ok()?, prefix))
}

impl Network {
    pub fn parse(s: &str) -> Option<Network> {
        let (address, prefix) = address_and_prefix(s)?;
        (u32::from(address) & !mask(prefix) == 0).then_some(Network { address, prefix })
    }

    pub fn contains(&self, a: Ipv4Addr) -> bool {
        u32::from(a) & mask(self.prefix) == u32::from(self.address)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Status {
    pub every_ms: i64,
    pub sink: Option<Sink>,
}

/// Where the supervisor (not the job) `POST`s the status, over plain HTTP.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Sink {
    pub address: Ipv4Addr,
    pub port: u16,
    pub path: String,
}

/// The fields of an object: all of `names` present, no other.
pub(crate) fn fields<'a, const N: usize>(
    j: &'a Json,
    what: &str,
    names: [&str; N],
) -> Result<[&'a Json; N], String> {
    let Json::Obj(kvs) = j else {
        return Err(format!("{what}: not an object"));
    };
    if let Some((k, _)) = kvs.iter().find(|(k, _)| !names.contains(&k.as_str())) {
        return Err(format!(
            "{what}: unknown field {}",
            salmon_init::config::echo(k)
        ));
    }
    let mut out = [j; N];
    for (slot, name) in out.iter_mut().zip(names) {
        *slot = j
            .get(name)
            .ok_or_else(|| format!("{what}: no field {name}"))?;
    }
    Ok(out)
}

fn text(j: &Json, what: &str) -> Result<String, String> {
    match j.as_str() {
        Some(s) if !s.contains('\0') => Ok(s.to_string()),
        _ => Err(format!("{what}: not a text")),
    }
}

fn within(j: &Json, what: &str, low: i64, high: i64) -> Result<i64, String> {
    match j.as_int() {
        Some(n) if (low..=high).contains(&n) => Ok(n),
        _ => Err(format!("{what}: not a whole number from {low} to {high}")),
    }
}

fn port(j: &Json, what: &str, low: i64) -> Result<u16, String> {
    within(j, what, low, 65535).map(|n| n as u16)
}

fn optional<T>(j: &Json, f: impl FnOnce(&Json) -> Result<T, String>) -> Result<Option<T>, String> {
    match j {
        Json::Null => Ok(None),
        _ => f(j).map(Some),
    }
}

/// A path that can stand in a request line.
fn url_path(j: &Json, what: &str) -> Result<String, String> {
    let s = text(j, what)?;
    if s.starts_with('/') && s.len() <= 200 && s.bytes().all(|b| (0x21..0x7f).contains(&b)) {
        Ok(s)
    } else {
        Err(format!("{what}: not a path"))
    }
}

/// `[a-z0-9-]{1,40}`: it is printed in every status.
pub fn valid_name(s: &str) -> bool {
    let fine = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-';
    (1..=40).contains(&s.len()) && s.bytes().all(fine)
}

fn name(j: &Json) -> Result<String, String> {
    let s = text(j, "name")?;
    if valid_name(&s) {
        Ok(s)
    } else {
        Err("name: a-z, 0-9 and - only, at most 40".into())
    }
}

pub fn parse(bytes: &[u8]) -> Result<Spec, String> {
    let j = json::parse(bytes)?;
    let [version, n, job, outgoing, status] = fields(
        &j,
        "the declaration",
        ["salmon-minimal", "name", "job", "outgoing", "status"],
    )?;
    if version.as_int() != Some(1) {
        return Err("salmon-minimal: only version 1 is known".into());
    }
    Ok(Spec {
        name: name(n)?,
        job: parse_job(job)?,
        outgoing: outgoing
            .as_arr()
            .ok_or("outgoing: not a list")?
            .iter()
            .map(parse_outgoing)
            .collect::<Result<_, _>>()?,
        status: parse_status(status)?,
    })
}

fn parse_job(j: &Json) -> Result<Job, String> {
    let [argv, env, uid, gid, listen, memory, scratch, processes, cpu, health] = fields(
        j,
        "job",
        [
            "argv",
            "env",
            "uid",
            "gid",
            "port",
            "memory_bytes",
            "scratch_bytes",
            "processes",
            "cpu_percent",
            "health",
        ],
    )?;
    let argv = argv
        .as_arr()
        .ok_or("argv: not a list")?
        .iter()
        .map(|a| text(a, "argv"))
        .collect::<Result<Vec<_>, _>>()?;
    if !argv.first().is_some_and(|p| p.starts_with('/')) {
        return Err("argv: the program is not an absolute path".into());
    }
    let Json::Obj(kvs) = env else {
        return Err("env: not an object".into());
    };
    let env = kvs
        .iter()
        .map(|(k, v)| {
            if k.is_empty() || k.contains(['=', '\0']) {
                return Err("env: a name that cannot be one".to_string());
            }
            Ok((k.clone(), text(v, "env")?))
        })
        .collect::<Result<Vec<_>, _>>()?;
    let memory_bytes = within(memory, "memory_bytes", MIN_MEMORY, 1 << 40)?;
    let port = optional(listen, |p| port(p, "port", 1024))?;
    let health = optional(health, |h| {
        let [path, every, failures] = fields(h, "health", ["path", "every_ms", "failures"])?;
        Ok(Health {
            path: url_path(path, "health path")?,
            every_ms: within(every, "health every_ms", 100, 3_600_000)?,
            failures: within(failures, "health failures", 1, 1000)?,
        })
    })?;
    if health.is_some() && port.is_none() {
        return Err("health: a job without a port cannot be asked".into());
    }
    Ok(Job {
        argv,
        env,
        // not root, not a system account, not "nobody"
        uid: within(uid, "uid", 1000, 65533)? as u32,
        gid: within(gid, "gid", 1000, 65533)? as u32,
        port,
        memory_bytes,
        // the scratch space is the job's memory: it must fill before the job is killed
        scratch_bytes: within(scratch, "scratch_bytes", 4096, memory_bytes / 2)?,
        processes: within(processes, "processes", 1, 32768)?,
        cpu_percent: optional(cpu, |c| within(c, "cpu_percent", 1, 102_400))?,
        health,
    })
}

fn parse_outgoing(j: &Json) -> Result<Outgoing, String> {
    let [to, protocol, p] = fields(j, "outgoing", ["to", "protocol", "port"])?;
    Ok(Outgoing {
        network: to
            .as_str()
            .and_then(Network::parse)
            .ok_or("outgoing: `to` is not an IPv4 network (A.B.C.D/N)")?,
        protocol: match protocol.as_str() {
            Some("tcp") => Protocol::Tcp,
            Some("udp") => Protocol::Udp,
            _ => return Err("outgoing: protocol is tcp or udp".into()),
        },
        port: port(p, "outgoing port", 1)?,
    })
}

fn parse_status(j: &Json) -> Result<Status, String> {
    let [every, sink] = fields(j, "status", ["every_ms", "sink"])?;
    Ok(Status {
        every_ms: within(every, "status every_ms", 1000, 86_400_000)?,
        sink: optional(sink, |s| {
            let [address, p, path] = fields(s, "sink", ["address", "port", "path"])?;
            Ok(Sink {
                address: address
                    .as_str()
                    .and_then(|a| a.parse().ok())
                    .ok_or("sink: not an IPv4 address")?,
                port: port(p, "sink port", 1)?,
                path: url_path(path, "sink path")?,
            })
        })?,
    })
}
