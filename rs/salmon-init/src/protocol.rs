//! The spawn protocol: what a supervisor (or `salmonctl`-like tool) and PID 1
//! say to each other over a `SOCK_SEQPACKET` socket.
//!
//! **Frames.** One message is one `SOCK_SEQPACKET` record: a 4-byte
//! big-endian length, then that many bytes of JSON ([`crate::json`]: integers
//! only, no floats). The length must match the record exactly and be at most
//! [`MAX_FRAME`].
//!
//! **Requests** carry an `id` (a non-negative integer the client chooses),
//! echoed as `reply` in the answer:
//!
//! | `op` | fields | answers (`state`) |
//! |---|---|---|
//! | `spawn` | `slot`, `argv`, optional `env`, `cwd`, `user`, `group`, `umask` | `started`+`pid`, `running`+`pid`, `deferred`+`until_ms`+`in_ms` |
//! | `attach` | `slot` | `running`, `deferred` or `idle` |
//! | `signal` | `slot`, `signal` | `signalled`+`pid`, `withdrawn`, `idle` |
//! | `query` | optional `slot` | `running`/`deferred`/`idle`, or `slots` (every slot) without `slot` |
//! | `reboot`, `poweroff`, `halt` | | `shutting-down` |
//!
//! An error is `{"reply": id, "error": text}`; `reply` is `null` when the
//! request was not readable enough to have an id. Unknown fields are refused
//! rather than ignored: a field PID 1 does not know (a resource limit, say)
//! silently dropped would start a service that is not the one asked for.
//!
//! **Events** have an `event` field instead of `reply`, and go to every
//! connection subscribed to the slot (`spawn` and `attach` subscribe):
//! `started` (a deferred spawn starting by itself), `spawn-failed` (one that
//! could not), and `exited` with `exited` (the code) or `signaled` (the
//! signal number).
//!
//! `until_ms` is `CLOCK_MONOTONIC` in milliseconds (the spec's "Clock"
//! section; the clock is system-wide, so the supervisor can compare it with
//! its own) and `in_ms` is how far that is from when PID 1 answered.

use std::time::Duration;

use crate::json::{self, Json};
use crate::sys::{ExitStatus, RebootCmd};

/// The largest frame, length prefix included.
pub const MAX_FRAME: usize = 64 * 1024;
/// The most `argv` or `env` entries in one spawn.
pub const MAX_ARGS: usize = 1024;

/// Slots only PID 1 starts: a spawn or a signal naming one is refused.
pub const RESERVED: [&str; 2] = [crate::config::CONSOLE, crate::config::SUPERVISOR];

/// The env var naming the fd a supervisor's channel is on.
pub const CHANNEL_ENV: &str = "SALMON_INIT_FD";
/// The fd it is on.
pub const CHANNEL_FD: i32 = 3;
/// The env var telling the supervisor PID 1's `shutdown_deadline`, in whole
/// milliseconds: how long a shutdown waits for it to stand down before
/// everyone is signalled. A role that takes every effect down at shutdown
/// sizes its budget from it (`RoleSupervisor.roleDownAtShutdown`).
pub const DEADLINE_ENV: &str = "SALMON_INIT_SHUTDOWN_DEADLINE_MS";

pub fn frame(payload: &str) -> Vec<u8> {
    let len = u32::try_from(payload.len()).unwrap_or(u32::MAX);
    let mut out = Vec::with_capacity(payload.len() + 4);
    out.extend_from_slice(&len.to_be_bytes());
    out.extend_from_slice(payload.as_bytes());
    out
}

/// The JSON bytes of one record.
pub fn unframe(record: &[u8]) -> Result<&[u8], String> {
    if record.len() > MAX_FRAME {
        return Err(format!("frame larger than {MAX_FRAME} bytes"));
    }
    let (head, body) = match (record.get(..4), record.get(4..)) {
        (Some(h), Some(b)) => (h, b),
        _ => return Err("frame shorter than its length prefix".into()),
    };
    let mut len = [0u8; 4];
    len.copy_from_slice(head);
    let len = u32::from_be_bytes(len) as usize;
    if len != body.len() {
        return Err(format!(
            "length prefix says {len} bytes, the record holds {}",
            body.len()
        ));
    }
    Ok(body)
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SpawnRequest {
    pub slot: String,
    /// `argv[0]` is an absolute path: PID 1 does not search `PATH`.
    pub argv: Vec<String>,
    /// `KEY=VALUE` entries; `None` inherits PID 1's environment.
    pub env: Option<Vec<String>>,
    /// Absolute; entered after the identity switch.
    pub cwd: Option<String>,
    pub user: Option<String>,
    /// Only with `user`: instead of the account's primary group.
    pub group: Option<String>,
    pub umask: Option<u32>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Op {
    Spawn(SpawnRequest),
    Attach {
        slot: String,
    },
    Signal {
        slot: String,
        signal: i32,
    },
    /// One slot, or every slot.
    Query {
        slot: Option<String>,
    },
    Shutdown(RebootCmd),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Request {
    pub id: u64,
    pub op: Op,
}

/// A request that could not be read: the id if it had one, and why.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Refusal {
    pub id: Option<u64>,
    pub why: String,
}

/// A slot as `query` reports it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Report {
    Running { pid: i32 },
    Deferred { until: Duration, from_now: Duration },
    Idle,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Answer {
    Started { pid: i32 },
    Report(Report),
    Signalled { pid: i32 },
    Withdrawn,
    Slots(Vec<(String, Report)>),
    ShuttingDown,
    Error(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Event {
    Started {
        slot: String,
        pid: i32,
    },
    SpawnFailed {
        slot: String,
        error: String,
    },
    Exited {
        slot: String,
        pid: i32,
        status: ExitStatus,
    },
}

fn obj(kvs: Vec<(&str, Json)>) -> Json {
    Json::Obj(kvs.into_iter().map(|(k, v)| (k.to_string(), v)).collect())
}

fn str_(s: &str) -> Json {
    Json::Str(s.to_string())
}

fn ms(d: Duration) -> Json {
    Json::Int(i64::try_from(d.as_millis()).unwrap_or(i64::MAX))
}

fn report_fields(r: &Report) -> Vec<(&'static str, Json)> {
    match r {
        Report::Running { pid } => vec![
            ("state", str_("running")),
            ("pid", Json::Int((*pid).into())),
        ],
        Report::Deferred { until, from_now } => vec![
            ("state", str_("deferred")),
            ("until_ms", ms(*until)),
            ("in_ms", ms(*from_now)),
        ],
        Report::Idle => vec![("state", str_("idle"))],
    }
}

pub fn render_reply(id: Option<u64>, a: &Answer) -> Json {
    let id = match id {
        Some(n) => Json::Int(i64::try_from(n).unwrap_or(i64::MAX)),
        None => Json::Null,
    };
    let mut kvs = vec![("reply", id)];
    match a {
        Answer::Started { pid } => {
            kvs.push(("state", str_("started")));
            kvs.push(("pid", Json::Int((*pid).into())));
        }
        Answer::Report(r) => kvs.extend(report_fields(r)),
        Answer::Signalled { pid } => {
            kvs.push(("state", str_("signalled")));
            kvs.push(("pid", Json::Int((*pid).into())));
        }
        Answer::Withdrawn => kvs.push(("state", str_("withdrawn"))),
        Answer::Slots(slots) => {
            kvs.push(("state", str_("slots")));
            kvs.push((
                "slots",
                Json::Arr(
                    slots
                        .iter()
                        .map(|(name, r)| {
                            let mut f = vec![("slot", str_(name))];
                            f.extend(report_fields(r));
                            obj(f)
                        })
                        .collect(),
                ),
            ));
        }
        Answer::ShuttingDown => kvs.push(("state", str_("shutting-down"))),
        Answer::Error(e) => kvs.push(("error", str_(e))),
    }
    obj(kvs)
}

pub fn render_event(e: &Event) -> Json {
    match e {
        Event::Started { slot, pid } => obj(vec![
            ("event", str_("started")),
            ("slot", str_(slot)),
            ("pid", Json::Int((*pid).into())),
        ]),
        Event::SpawnFailed { slot, error } => obj(vec![
            ("event", str_("spawn-failed")),
            ("slot", str_(slot)),
            ("error", str_(error)),
        ]),
        Event::Exited { slot, pid, status } => {
            let mut kvs = vec![
                ("event", str_("exited")),
                ("slot", str_(slot)),
                ("pid", Json::Int((*pid).into())),
            ];
            match status {
                ExitStatus::Exited(c) => kvs.push(("exited", Json::Int((*c).into()))),
                ExitStatus::Signaled(s) => kvs.push(("signaled", Json::Int((*s).into()))),
                ExitStatus::Other(r) => kvs.push(("wait_status", Json::Int((*r).into()))),
            }
            obj(kvs)
        }
    }
}

/// One record in, one request out.
pub fn decode_request(record: &[u8]) -> Result<Request, Refusal> {
    let nope = |why: String| Refusal { id: None, why };
    let body = unframe(record).map_err(nope)?;
    let v = json::parse(body).map_err(|e| nope(format!("bad JSON: {e}")))?;
    let Json::Obj(kvs) = &v else {
        return Err(nope("a request is a JSON object".into()));
    };
    let id = match v.get("id").and_then(Json::as_int) {
        Some(n) if n >= 0 => n as u64,
        _ => return Err(nope("no \"id\" (a non-negative integer)".into())),
    };
    let bad = |why: String| Refusal { id: Some(id), why };
    let op = v
        .get("op")
        .and_then(Json::as_str)
        .ok_or_else(|| bad("no \"op\"".into()))?;
    let allowed: &[&str] = match op {
        "spawn" => &["slot", "argv", "env", "cwd", "user", "group", "umask"],
        "attach" => &["slot"],
        "signal" => &["slot", "signal"],
        "query" => &["slot"],
        "reboot" | "poweroff" | "halt" => &[],
        other => return Err(bad(format!("unknown op {}", crate::config::echo(other)))),
    };
    for (k, _) in kvs {
        if k != "id" && k != "op" && !allowed.contains(&k.as_str()) {
            return Err(bad(format!(
                "unknown field {} for {op}",
                crate::config::echo(k)
            )));
        }
    }
    let slot = || -> Result<String, Refusal> {
        match v.get("slot") {
            Some(Json::Str(s)) if crate::config::valid_slot_name(s) => Ok(s.clone()),
            Some(_) => Err(bad("\"slot\" is not a slot name ([a-z0-9_-]{1,32})".into())),
            None => Err(bad("no \"slot\"".into())),
        }
    };
    let op = match op {
        "spawn" => Op::Spawn(spawn_fields(&v, slot()?).map_err(bad)?),
        "attach" => Op::Attach { slot: slot()? },
        "signal" => {
            let signal = match v.get("signal").and_then(Json::as_int) {
                Some(n) if (1..=64).contains(&n) => n as i32,
                _ => return Err(bad("\"signal\" is not a signal number (1-64)".into())),
            };
            Op::Signal {
                slot: slot()?,
                signal,
            }
        }
        "query" => Op::Query {
            slot: if v.get("slot").is_some() {
                Some(slot()?)
            } else {
                None
            },
        },
        "reboot" => Op::Shutdown(RebootCmd::Restart),
        "poweroff" => Op::Shutdown(RebootCmd::PowerOff),
        _ => Op::Shutdown(RebootCmd::Halt),
    };
    Ok(Request { id, op })
}

fn strings(v: &Json, field: &str) -> Result<Vec<String>, String> {
    let items = v
        .as_arr()
        .ok_or_else(|| format!("\"{field}\" is not an array"))?;
    if items.len() > MAX_ARGS {
        return Err(format!("\"{field}\" has more than {MAX_ARGS} entries"));
    }
    items
        .iter()
        .map(|i| match i.as_str() {
            Some(s) if !s.contains('\0') => Ok(s.to_string()),
            Some(_) => Err(format!("\"{field}\" holds a NUL byte")),
            None => Err(format!("\"{field}\" holds a non-string")),
        })
        .collect()
}

fn opt_str(v: &Json, field: &str) -> Result<Option<String>, String> {
    match v.get(field) {
        None => Ok(None),
        Some(Json::Str(s)) if !s.is_empty() && !s.contains('\0') => Ok(Some(s.clone())),
        Some(_) => Err(format!("\"{field}\" is not a non-empty string")),
    }
}

fn spawn_fields(v: &Json, slot: String) -> Result<SpawnRequest, String> {
    let argv = strings(v.get("argv").ok_or("no \"argv\"")?, "argv")?;
    if !argv.first().is_some_and(|p| p.starts_with('/')) {
        return Err("argv[0] must be an absolute path (PID 1 does not search PATH)".into());
    }
    let env = match v.get("env") {
        None => None,
        Some(e) => {
            let env = strings(e, "env")?;
            if let Some(bad) = env
                .iter()
                .find(|kv| !kv.contains('=') || kv.starts_with('='))
            {
                return Err(format!(
                    "env entry {} is not KEY=VALUE",
                    crate::config::echo(bad)
                ));
            }
            Some(env)
        }
    };
    let cwd = opt_str(v, "cwd")?;
    if cwd.as_ref().is_some_and(|c| !c.starts_with('/')) {
        return Err("\"cwd\" must be an absolute path".into());
    }
    let user = opt_str(v, "user")?;
    let group = opt_str(v, "group")?;
    if group.is_some() && user.is_none() {
        return Err("\"group\" without \"user\"".into());
    }
    let umask = match v.get("umask") {
        None => None,
        Some(Json::Int(n)) if (0..=0o777).contains(n) => Some(*n as u32),
        Some(_) => return Err("\"umask\" is not an integer from 0 to 511 (0o777)".into()),
    };
    Ok(SpawnRequest {
        slot,
        argv,
        env,
        cwd,
        user,
        group,
        umask,
    })
}

/// A request as a client writes it: the inverse of [`decode_request`]. PID 1
/// does not send requests; this is for the tests and for a Rust client.
pub fn render_request(r: &Request) -> Json {
    let mut kvs = vec![("id", Json::Int(i64::try_from(r.id).unwrap_or(i64::MAX)))];
    let strs = |v: &[String]| Json::Arr(v.iter().map(|s| str_(s)).collect());
    match &r.op {
        Op::Spawn(s) => {
            kvs.push(("op", str_("spawn")));
            kvs.push(("slot", str_(&s.slot)));
            kvs.push(("argv", strs(&s.argv)));
            if let Some(e) = &s.env {
                kvs.push(("env", strs(e)));
            }
            if let Some(c) = &s.cwd {
                kvs.push(("cwd", str_(c)));
            }
            if let Some(u) = &s.user {
                kvs.push(("user", str_(u)));
            }
            if let Some(g) = &s.group {
                kvs.push(("group", str_(g)));
            }
            if let Some(m) = s.umask {
                kvs.push(("umask", Json::Int(m.into())));
            }
        }
        Op::Attach { slot } => {
            kvs.push(("op", str_("attach")));
            kvs.push(("slot", str_(slot)));
        }
        Op::Signal { slot, signal } => {
            kvs.push(("op", str_("signal")));
            kvs.push(("slot", str_(slot)));
            kvs.push(("signal", Json::Int((*signal).into())));
        }
        Op::Query { slot } => {
            kvs.push(("op", str_("query")));
            if let Some(s) = slot {
                kvs.push(("slot", str_(s)));
            }
        }
        Op::Shutdown(cmd) => kvs.push((
            "op",
            str_(match cmd {
                RebootCmd::Restart | RebootCmd::DisableCad => "reboot",
                RebootCmd::PowerOff => "poweroff",
                RebootCmd::Halt => "halt",
            }),
        )),
    }
    obj(kvs)
}
