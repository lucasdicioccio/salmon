//! PID 1's own knobs: `/etc/salmon-init.conf` and `salmon_init.*` words on
//! the kernel cmdline (specs/salmon-as-init.md, "The config file").
//!
//! The format is boring on purpose: flat `key = value` lines, `#` comments,
//! and `[slot.<name>]` sections for per-slot overrides. A hand-written line
//! parser, because every parser is panic surface inside PID 1.
//!
//! ```text
//! # defaults for every slot
//! initial_delay = 100ms
//! multiplier    = 2
//! max_delay     = 30s
//! stable_after  = 10s     # ran this long => reset backoff to initial_delay
//! report_after  = 5       # quick failures in a row before shouting
//!
//! [slot.supervisor]
//! command   = /sbin/my-supervisor --init
//! max_delay = 5s
//! give_up   = never
//! shutdown_deadline = 30s # on shutdown, wait this long for it to stand down
//!
//! [slot.console]
//! command = none          # no console process: an image without a getty
//! ```
//!
//! **Nothing here can stop a boot.** A missing file is the compiled-in
//! defaults; a bad line is reported and skipped; a bad file (unreadable,
//! larger than [`MAX_BYTES`], not UTF-8, holding a NUL) is reported and
//! ignored wholesale. Values are layered: compiled-in, then the file's
//! defaults, the file's `[slot.<name>]`, the cmdline's defaults, the cmdline's
//! `salmon_init.slot.<name>.<key>`, and last `salmon_init.backoff=off`.
//!
//! Durations are a whole number and a unit (`ms`, `s`, `m`, `h`); the
//! multiplier is a whole number (`2` or `2.0`, not `1.5`): no float parsing.
//! `give_up` accepts only `never`: PID 1 defers, it never refuses, and giving
//! up is the supervisor's policy, not PID 1's.

use std::time::Duration;

use crate::backoff::Policy;
use crate::sys::Errno;

pub const CONF_PATH: &str = "/etc/salmon-init.conf";
pub const CMDLINE_PATH: &str = "/proc/cmdline";
/// A config file larger than this is ignored wholesale (it has about a dozen
/// keys; anything this big is not one).
pub const MAX_BYTES: usize = 64 * 1024;
/// The cmdline prefix PID 1 reads.
pub const PREFIX: &str = "salmon_init.";

pub const CONSOLE: &str = "console";
pub const SUPERVISOR: &str = "supervisor";

/// The supervisor's compiled-in ceiling: come back fast, never give up.
pub const SUPERVISOR_MAX_DELAY: Duration = Duration::from_secs(5);

/// How long a shutdown waits, by default, for the supervisor to stand its
/// services down (and exit) before PID 1 signals every process: the
/// shutdown's global deadline. `shutdown_deadline` under `[slot.supervisor]`
/// (or `salmon_init.slot.supervisor.shutdown_deadline=`) changes it; `0s`
/// skips the wait. The supervisor is told it in its environment
/// ([`crate::protocol::DEADLINE_ENV`]).
pub const SHUTDOWN_DEADLINE: Duration = Duration::from_secs(30);

/// Per-key overrides of a [`Policy`]; `None` leaves the value below it.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Overrides {
    pub initial_delay: Option<Duration>,
    pub multiplier: Option<u32>,
    pub max_delay: Option<Duration>,
    pub stable_after: Option<Duration>,
    pub report_after: Option<u32>,
}

impl Overrides {
    pub fn apply(&self, p: Policy) -> Policy {
        Policy {
            initial_delay: self.initial_delay.unwrap_or(p.initial_delay),
            multiplier: self.multiplier.unwrap_or(p.multiplier),
            max_delay: self.max_delay.unwrap_or(p.max_delay),
            stable_after: self.stable_after.unwrap_or(p.stable_after),
            report_after: self.report_after.unwrap_or(p.report_after),
        }
    }
}

/// What one source (the file or the cmdline) says.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Layer {
    pub defaults: Overrides,
    /// In order of first appearance; a name appears once.
    pub slots: Vec<(String, Overrides)>,
    /// `[slot.supervisor] command = ...`, split on whitespace. File only.
    pub supervisor: Option<Vec<String>>,
    /// `[slot.supervisor] shutdown_deadline = ...`.
    pub shutdown_deadline: Option<Duration>,
    /// `[slot.console] command = none`: PID 1 starts nothing on the console
    /// (it still writes its own lines there). File only.
    pub console_none: bool,
}

impl Layer {
    fn slot_mut(&mut self, name: &str) -> &mut Overrides {
        let i = match self.slots.iter().position(|(n, _)| n == name) {
            Some(i) => i,
            None => {
                self.slots.push((name.to_string(), Overrides::default()));
                self.slots.len() - 1
            }
        };
        // i is in range by construction; fall back to the defaults rather
        // than index (no panic path)
        match self.slots.get_mut(i) {
            Some((_, o)) => o,
            None => &mut self.defaults,
        }
    }

    pub fn slot(&self, name: &str) -> Overrides {
        self.slots
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, o)| *o)
            .unwrap_or_default()
    }
}

/// A line (1-based; 0 for a cmdline word) PID 1 could not use, and why.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Problem {
    pub line: usize,
    pub text: String,
}

/// What the cmdline says.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Cmdline {
    pub layer: Layer,
    /// `salmon_init.backoff=off`: every slot respawns after the compiled-in
    /// initial delay, flat, whatever the file says.
    pub backoff_off: bool,
    /// `salmon_init.conf=off`: the file is not read at all.
    pub conf_off: bool,
    /// `salmon_init.supervisor=off`: no supervisor slot, whatever the file says.
    pub supervisor_off: bool,
    /// `salmon_init.console=off`: no console process, whatever the file says.
    pub console_off: bool,
}

/// Everything PID 1 has read. Cheap to rebuild; [`Config::policy`] and
/// [`Config::supervisor`] are what the loop asks.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Config {
    pub file: Layer,
    pub cmdline: Cmdline,
}

impl Config {
    /// The compiled-in policy of a slot, before any file or cmdline.
    pub fn builtin(slot: &str) -> Policy {
        let p = Policy::default();
        if slot == SUPERVISOR {
            Policy {
                max_delay: SUPERVISOR_MAX_DELAY,
                ..p
            }
        } else {
            p
        }
    }

    pub fn policy(&self, slot: &str) -> Policy {
        let mut p = Config::builtin(slot);
        p = self.file.defaults.apply(p);
        p = self.file.slot(slot).apply(p);
        p = self.cmdline.layer.defaults.apply(p);
        p = self.cmdline.layer.slot(slot).apply(p);
        if self.cmdline.backoff_off {
            let d = Policy::default();
            p = Policy {
                initial_delay: d.initial_delay,
                multiplier: 1,
                max_delay: d.initial_delay,
                ..p
            };
        }
        p.normalized()
    }

    /// How long a shutdown waits for the supervisor to stand down: the
    /// cmdline's, else the file's, else [`SHUTDOWN_DEADLINE`].
    pub fn shutdown_deadline(&self) -> Duration {
        self.cmdline
            .layer
            .shutdown_deadline
            .or(self.file.shutdown_deadline)
            .unwrap_or(SHUTDOWN_DEADLINE)
    }

    /// Whether PID 1 keeps a process on the console (it does unless told not to).
    pub fn console(&self) -> bool {
        !(self.cmdline.console_off || self.file.console_none)
    }

    /// The supervisor's argv, if one is configured and not switched off.
    pub fn supervisor(&self) -> Option<Vec<String>> {
        if self.cmdline.supervisor_off {
            None
        } else {
            self.file.supervisor.clone()
        }
    }
}

/// The result of reading the config file.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FileRead {
    /// `ENOENT`.
    Missing,
    Failed(Errno),
    Bytes(Vec<u8>),
}

/// What became of a read file.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Loaded {
    /// No file: the compiled-in defaults.
    Missing,
    /// Ignored wholesale, for this reason.
    Bad(String),
    /// Parsed; the problems are the lines that were skipped.
    Parsed(Layer, Vec<Problem>),
}

pub fn load(read: &FileRead) -> Loaded {
    match read {
        FileRead::Missing => Loaded::Missing,
        FileRead::Failed(e) => Loaded::Bad(format!("cannot read it: {e}")),
        FileRead::Bytes(b) if b.len() > MAX_BYTES => {
            Loaded::Bad(format!("larger than {MAX_BYTES} bytes"))
        }
        FileRead::Bytes(b) if b.contains(&0) => Loaded::Bad("it holds a NUL byte".into()),
        FileRead::Bytes(b) => match std::str::from_utf8(b) {
            Ok(text) => {
                let (layer, problems) = parse_file(text);
                Loaded::Parsed(layer, problems)
            }
            Err(_) => Loaded::Bad("not UTF-8".into()),
        },
    }
}

/// At most this many characters of a bad line are echoed to the console.
const ECHO: usize = 60;

/// `s` cut to a console-safe length, control characters replaced.
pub fn echo(s: &str) -> String {
    let mut out: String = s
        .chars()
        .take(ECHO)
        .map(|c| if c.is_control() { '?' } else { c })
        .collect();
    if s.chars().count() > ECHO {
        out.push_str("...");
    }
    out
}

/// A slot name: `[a-z0-9_-]+`.
pub fn valid_slot_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 32
        && name
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_' || b == b'-')
}

/// Where the lines being read go.
enum Section {
    Defaults,
    Slot(String),
    /// After a header that could not be read: its keys are skipped.
    Bad,
}

pub fn parse_file(text: &str) -> (Layer, Vec<Problem>) {
    let mut layer = Layer::default();
    let mut problems = Vec::new();
    let mut section = Section::Defaults;
    for (i, raw) in text.lines().enumerate() {
        let n = i + 1;
        let line = raw.split('#').next().unwrap_or("").trim();
        if line.is_empty() {
            continue;
        }
        let mut problem = |text: String| problems.push(Problem { line: n, text });
        if let Some(inner) = line.strip_prefix('[') {
            section = match inner
                .strip_suffix(']')
                .map(str::trim)
                .and_then(|h| h.strip_prefix("slot."))
            {
                Some(name) if valid_slot_name(name) => Section::Slot(name.to_string()),
                _ => {
                    problem(format!(
                        "not a [slot.<name>] header (name: a-z 0-9 _ -): {}",
                        echo(line)
                    ));
                    Section::Bad
                }
            };
            continue;
        }
        let Some((key, value)) = line.split_once('=') else {
            problem(format!("not key = value: {}", echo(line)));
            continue;
        };
        let (key, value) = (key.trim(), value.trim());
        match &section {
            Section::Bad => problem(format!("{} skipped: under a bad header", echo(key))),
            Section::Defaults => {
                if key == "command" || key == SHUTDOWN_KEY {
                    problem(format!("{key} belongs under [slot.supervisor]"));
                } else if let Err(e) = set(&mut layer.defaults, key, value) {
                    problem(e);
                }
            }
            Section::Slot(name) => {
                if key == "command" {
                    if name == CONSOLE && value == NO_COMMAND {
                        layer.console_none = true;
                    } else if name == CONSOLE {
                        problem(format!("command: [slot.{CONSOLE}] takes only `{NO_COMMAND}`"));
                    } else if name != SUPERVISOR {
                        problem(format!("command: only [slot.{SUPERVISOR}] takes one"));
                    } else {
                        match parse_command(value) {
                            Ok(argv) => layer.supervisor = Some(argv),
                            Err(e) => problem(e),
                        }
                    }
                } else if key == SHUTDOWN_KEY {
                    match shutdown_deadline(name, value) {
                        Ok(d) => layer.shutdown_deadline = Some(d),
                        Err(e) => problem(e),
                    }
                } else {
                    let name = name.clone();
                    if let Err(e) = set(layer.slot_mut(&name), key, value) {
                        problem(e);
                    }
                }
            }
        }
    }
    (layer, problems)
}

/// `[slot.console] command = none`.
pub const NO_COMMAND: &str = "none";

/// The supervisor-only key naming the shutdown's deadline.
pub const SHUTDOWN_KEY: &str = "shutdown_deadline";

/// `shutdown_deadline` for slot `name`: a duration, and only the supervisor's.
fn shutdown_deadline(name: &str, value: &str) -> Result<Duration, String> {
    if name != SUPERVISOR {
        return Err(format!("{SHUTDOWN_KEY}: only [slot.{SUPERVISOR}] takes one"));
    }
    parse_duration(value).ok_or_else(|| {
        format!(
            "{SHUTDOWN_KEY}: not a duration (like 100ms, 5s, 2m, 1h): {}",
            echo(value)
        )
    })
}

/// Whitespace-separated words, the first an absolute path (`execv` does not
/// search `PATH`). No quoting.
pub fn parse_command(value: &str) -> Result<Vec<String>, String> {
    let argv: Vec<String> = value.split_ascii_whitespace().map(String::from).collect();
    match argv.first() {
        None => Err("command: empty".into()),
        Some(p) if !p.starts_with('/') => {
            Err(format!("command: not an absolute path: {}", echo(p)))
        }
        Some(_) => Ok(argv),
    }
}

/// Set one policy key.
pub fn set(o: &mut Overrides, key: &str, value: &str) -> Result<(), String> {
    let bad = |what: &str| Err(format!("{}: {what}: {}", echo(key), echo(value)));
    match key {
        "initial_delay" | "max_delay" | "stable_after" => {
            let Some(d) = parse_duration(value) else {
                return bad("not a duration (like 100ms, 5s, 2m, 1h)");
            };
            match key {
                "initial_delay" => o.initial_delay = Some(d),
                "max_delay" => o.max_delay = Some(d),
                _ => o.stable_after = Some(d),
            }
            Ok(())
        }
        "multiplier" => match parse_multiplier(value) {
            Some(m) if m >= 1 => {
                o.multiplier = Some(m);
                Ok(())
            }
            _ => bad("not a whole number of at least 1"),
        },
        "report_after" => match parse_u32(value) {
            Some(n) => {
                o.report_after = Some(n);
                Ok(())
            }
            None => bad("not a whole number"),
        },
        "give_up" => {
            if value == "never" {
                Ok(())
            } else {
                bad("PID 1 never gives up; only `never` is accepted")
            }
        }
        _ => Err(format!("unknown key: {}", echo(key))),
    }
}

fn parse_u64(s: &str) -> Option<u64> {
    if s.is_empty() || s.len() > 19 || !s.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    s.parse().ok()
}

fn parse_u32(s: &str) -> Option<u32> {
    parse_u64(s).and_then(|n| u32::try_from(n).ok())
}

/// `2`, or `2.0` / `2.00`: a whole number, no float parsing.
pub fn parse_multiplier(s: &str) -> Option<u32> {
    match s.split_once('.') {
        None => parse_u32(s),
        Some((whole, frac)) if !frac.is_empty() && frac.bytes().all(|b| b == b'0') => {
            parse_u32(whole)
        }
        Some(_) => None,
    }
}

/// `<digits><unit>`, unit one of `ms`, `s`, `m`, `h`. `None` on anything else
/// or on overflow.
pub fn parse_duration(s: &str) -> Option<Duration> {
    let split = s.find(|c: char| !c.is_ascii_digit())?;
    let (digits, unit) = s.split_at(split);
    let n = parse_u64(digits)?;
    match unit {
        "ms" => Some(Duration::from_millis(n)),
        "s" => Some(Duration::from_secs(n)),
        "m" => n.checked_mul(60).map(Duration::from_secs),
        "h" => n.checked_mul(3600).map(Duration::from_secs),
        _ => None,
    }
}

/// Render a duration the way [`parse_duration`] reads it back.
pub fn show_duration(d: Duration) -> String {
    if d.subsec_nanos() == 0 {
        format!("{}s", d.as_secs())
    } else {
        format!("{}ms", d.as_millis())
    }
}

/// The `salmon_init.*` words of a kernel cmdline. Every other word is not
/// PID 1's business and is ignored without a word.
pub fn parse_cmdline(text: &str) -> (Cmdline, Vec<Problem>) {
    let mut c = Cmdline::default();
    let mut problems = Vec::new();
    for word in text.split_ascii_whitespace() {
        let Some(rest) = word.strip_prefix(PREFIX) else {
            continue;
        };
        let mut problem = |text: String| problems.push(Problem { line: 0, text });
        let Some((key, value)) = rest.split_once('=') else {
            problem(format!("{}: not key=value", echo(word)));
            continue;
        };
        let switch = |v: &str| match v {
            "off" => Some(true),
            "on" => Some(false),
            _ => None,
        };
        match key {
            "backoff" | "conf" | "supervisor" | "console" => match switch(value) {
                Some(off) => match key {
                    "backoff" => c.backoff_off = off,
                    "conf" => c.conf_off = off,
                    "console" => c.console_off = off,
                    _ => c.supervisor_off = off,
                },
                None => problem(format!("{}: on or off", echo(word))),
            },
            _ => {
                let r = match key.strip_prefix("slot.").and_then(|k| k.split_once('.')) {
                    Some((name, k)) if valid_slot_name(name) => {
                        if k == "command" {
                            Err("command: only from the file".into())
                        } else if k == SHUTDOWN_KEY {
                            shutdown_deadline(name, value)
                                .map(|d| c.layer.shutdown_deadline = Some(d))
                        } else {
                            set(c.layer.slot_mut(name), k, value)
                        }
                    }
                    Some(_) => Err("not salmon_init.slot.<name>.<key>".into()),
                    None => set(&mut c.layer.defaults, key, value),
                };
                if let Err(e) = r {
                    problem(format!("{}: {e}", echo(word)));
                }
            }
        }
    }
    (c, problems)
}

/// One line per slot for the console: what PID 1 will use.
pub fn describe(name: &str, p: &Policy) -> String {
    format!(
        "{name}: initial_delay={} multiplier={} max_delay={} stable_after={} report_after={} give_up=never",
        show_duration(p.initial_delay),
        p.multiplier,
        show_duration(p.max_delay),
        show_duration(p.stable_after),
        p.report_after
    )
}
