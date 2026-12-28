//! The PID 1 loop: keep the console alive, reap everything, and shut down
//! when asked.
//!
//! One turn ([`Init::tick`]) is: start the console (and the supervisor, when
//! `/etc/salmon-init.conf` names one) if its backoff is over,
//! wait for a signal (never longer than [`MAX_WAIT`], so a coalesced
//! `SIGCHLD` cannot strand a zombie), act on it, reap until `waitpid` has
//! nothing more, then move a shutdown along. Shutdown is ordered first: when
//! a supervisor is running it alone gets `SIGTERM` (its process, not its
//! group) and up to the config's `shutdown_deadline` (the shutdown's global
//! deadline, [`crate::config::SHUTDOWN_DEADLINE`] by default) to stand its
//! services down in reverse dependency order, over the protocol, and exit.
//! Then, whether it did or the deadline passed, `SIGTERM`+`SIGCONT` to
//! everyone, up to [`TERM_GRACE`] for them to go, `SIGKILL`, up to
//! [`KILL_GRACE`], then `sync` and `reboot(2)`. If `reboot(2)` fails PID 1
//! says so and keeps reaping forever: it never exits.
//!
//! The spawn protocol ([`crate::protocol`]) is served from the same loop:
//! after a signal (or a ready socket) a turn drains the control sockets,
//! answers each request in order, and sends `exited` events from the reaper.
//! A spawned service is a slot started on request ([`Slot::on_request`]):
//! PID 1 applies its backoff (deferring, never refusing) but never restarts
//! it by itself; that is the supervisor's decision.

use std::time::Duration;

use crate::backoff::{Admission, Slot, SlotState};
use crate::config::{self, Config, FileRead, Layer, Loaded};
use crate::ident;
use crate::protocol::{self, Answer, Op, Report, Request, SpawnRequest};
use crate::signals::{self, Event};
use crate::sys::{Command, Conn, Io, Reaped, RebootCmd, Sys};

/// PID 1's run directory: the control socket and the service logs.
pub const RUN_DIR: &str = "/run/salmon-init";
/// The most slots started on request PID 1 keeps (the spec's "bounded timer
/// queue": every slot is one entry).
pub const MAX_SLOTS: usize = 256;
/// The most connections on the control socket at once (the supervisor's
/// channel does not count).
pub const MAX_CONNS: usize = 32;
/// The most of `/etc/passwd` or `/etc/group` PID 1 reads.
const ACCOUNTS_MAX: usize = 1024 * 1024;

/// The longest a turn waits for a signal.
pub const MAX_WAIT: Duration = Duration::from_secs(1);
/// From `SIGTERM` to `SIGKILL`.
pub const TERM_GRACE: Duration = Duration::from_secs(5);
/// From `SIGKILL` to `sync` + `reboot(2)`, whether or not everything is gone
/// (a process in uninterruptible sleep never will be).
pub const KILL_GRACE: Duration = Duration::from_secs(2);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Phase {
    Running,
    /// The supervisor (`pid`) was asked to stand its services down; nothing
    /// else has been signalled yet. Ends when it exits or at `deadline`.
    Draining {
        cmd: RebootCmd,
        pid: i32,
        deadline: Duration,
    },
    Terminating {
        cmd: RebootCmd,
        deadline: Duration,
    },
    Killing {
        cmd: RebootCmd,
        deadline: Duration,
    },
    /// `reboot(2)` failed: reap forever.
    Parked,
}

/// What a turn ended with.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Control {
    Continue,
    /// `reboot(2)` returned success. On a real machine it does not return;
    /// under `--pretend` this is where the process ends.
    Rebooted(RebootCmd),
}

/// One process PID 1 keeps running by itself: the console, and the
/// supervisor when one is configured.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Proc {
    pub name: String,
    pub cmd: Command,
    pub slot: Slot,
    /// Started by a `spawn` request rather than by PID 1 itself.
    pub on_request: bool,
}

impl Proc {
    fn program(&self) -> &str {
        self.cmd
            .argv
            .first()
            .map(String::as_str)
            .unwrap_or("<empty command>")
    }
}

/// Where PID 1 reads its knobs from. `None` is "nothing there": the
/// compiled-in defaults (the tests, and `--pretend` without `--conf`).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Sources {
    pub conf: Option<String>,
    pub cmdline: Option<String>,
    /// [`RUN_DIR`]; `None` is no control socket and no service logs.
    pub run_dir: Option<String>,
    /// `/etc/passwd` and `/etc/group`, read when a spawn names a user.
    pub passwd: Option<String>,
    pub group: Option<String>,
}

impl Sources {
    /// A real boot: `/etc/salmon-init.conf`, `/proc/cmdline`,
    /// `/run/salmon-init`, the account files.
    pub fn pid1() -> Sources {
        Sources {
            conf: Some(config::CONF_PATH.into()),
            cmdline: Some(config::CMDLINE_PATH.into()),
            run_dir: Some(RUN_DIR.into()),
            passwd: Some("/etc/passwd".into()),
            group: Some("/etc/group".into()),
        }
    }
}

/// One connection: who it is and which slots' events it gets.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Client {
    pub conn: Conn,
    pub subscribed: Vec<String>,
    /// The supervisor's channel (not counted against [`MAX_CONNS`]).
    pub channel: bool,
}

/// The most of `/proc/cmdline` PID 1 reads.
const CMDLINE_MAX: usize = 4096;

pub struct Init {
    /// The console first, then the supervisor if any.
    pub procs: Vec<Proc>,
    pub phase: Phase,
    /// The last reap pass ended on `ECHILD`.
    pub no_children: bool,
    pub config: Config,
    pub sources: Sources,
    pub clients: Vec<Client>,
}

impl Init {
    pub fn new(console: Vec<String>) -> Init {
        Init::with_sources(console, Sources::default())
    }

    pub fn with_sources(console: Vec<String>, sources: Sources) -> Init {
        Init {
            procs: vec![Proc {
                name: config::CONSOLE.into(),
                cmd: Command::argv(console),
                slot: Slot::new(Config::builtin(config::CONSOLE)),
                on_request: false,
            }],
            phase: Phase::Running,
            no_children: false,
            config: Config::default(),
            sources,
            clients: Vec::new(),
        }
    }

    pub fn proc(&self, name: &str) -> Option<&Proc> {
        self.procs.iter().find(|p| p.name == name)
    }

    /// The console's slot.
    pub fn console(&self) -> Option<&Slot> {
        self.proc(config::CONSOLE).map(|p| &p.slot)
    }

    /// The supervisor's slot, if one is configured.
    pub fn supervisor(&self) -> Option<&Slot> {
        self.proc(config::SUPERVISOR).map(|p| &p.slot)
    }

    /// Stage 0, the config, then the console straight away (it comes up
    /// before anything that can fail), then the control socket, then the
    /// supervisor.
    pub fn boot<S: Sys>(&mut self, sys: &mut S) {
        crate::stage0::run(sys);
        self.read_config(sys, true);
        let now = sys.now();
        // not due when the config says that there is no console process
        if self.procs.first().is_some_and(|p| p.slot.due(now)) {
            let _ = self.start(sys, 0, now, false);
        }
        self.open_control(sys);
        for i in 1..self.procs.len() {
            let _ = self.start(sys, i, now, false);
        }
    }

    /// The run directory, its `log/`, and the listening socket. Nothing here
    /// stops the boot: without a socket the supervisor still has its channel.
    fn open_control<S: Sys>(&mut self, sys: &mut S) {
        let Some(dir) = self.sources.run_dir.clone() else {
            return;
        };
        for (path, mode) in [(dir.clone(), 0o755), (format!("{dir}/log"), 0o750)] {
            if let Err(e) = sys.ensure_dir(&path, mode) {
                sys.log(&format!("cannot make {path}: {e}"));
            }
        }
        let path = format!("{dir}/control");
        match sys.listen(&path) {
            Ok(()) => sys.log(&format!("control socket: {path}")),
            Err(e) => sys.log(&format!(
                "!!! control socket {path}: {e}; only the supervisor's channel"
            )),
        }
    }

    pub fn tick<S: Sys>(&mut self, sys: &mut S) -> Control {
        let now = sys.now();
        if self.phase == Phase::Running {
            for i in 0..self.procs.len() {
                if self.procs.get(i).is_some_and(|p| p.slot.due(now)) {
                    let _ = self.start(sys, i, now, true);
                }
            }
        }

        let wait = self.wake_at(now).saturating_sub(now);
        if let Some(sig) = sys.wait_signal(wait) {
            self.on_signal(sys, sig);
        }

        self.serve_io(sys);
        self.reap_all(sys);
        self.advance(sys)
    }

    /// The next instant this loop has something to do without a signal.
    fn wake_at(&self, now: Duration) -> Duration {
        let mut at = now.saturating_add(MAX_WAIT);
        match self.phase {
            Phase::Running => {
                for p in &self.procs {
                    if let Some(t) = p.slot.wake_at() {
                        at = at.min(t);
                    }
                }
            }
            Phase::Draining { deadline, .. }
            | Phase::Terminating { deadline, .. }
            | Phase::Killing { deadline, .. } => {
                at = at.min(deadline);
            }
            Phase::Parked => {}
        }
        at.max(now)
    }

    /// Start slot `i`. `notify`: tell its subscribers (a start nobody is
    /// waiting on an answer for: a deferred spawn coming due).
    fn start<S: Sys>(
        &mut self,
        sys: &mut S,
        i: usize,
        now: Duration,
        notify: bool,
    ) -> Result<i32, String> {
        let Some(p) = self.procs.get_mut(i) else {
            return Err("no such slot".into());
        };
        let name = p.name.clone();
        match sys.spawn(&p.cmd) {
            Ok(spawned) => {
                let pid = spawned.pid;
                p.slot.started(pid, now);
                self.no_children = false;
                sys.log(&format!("{}: started {} (pid {pid})", p.name, p.program()));
                if let Some(conn) = spawned.channel {
                    self.clients.push(Client {
                        conn,
                        subscribed: Vec::new(),
                        channel: true,
                    });
                }
                if notify && p.on_request {
                    self.notify(sys, &protocol::Event::Started { slot: name, pid });
                }
                Ok(pid)
            }
            Err(e) => {
                let r = p.slot.failed_to_start(now);
                let on_request = p.on_request;
                let line = if p.slot.due(r.at) {
                    format!(
                        "{}: cannot start {}: {e}; retrying in {}ms",
                        p.name,
                        p.program(),
                        r.at.saturating_sub(now).as_millis()
                    )
                } else {
                    format!("{}: cannot start {}: {e}", p.name, p.program())
                };
                if r.loud && p.slot.due(r.at) {
                    sys.log(&format!("!!! {line} ({} failures in a row)", r.failures));
                } else {
                    sys.log(&line);
                }
                let error = e.to_string();
                if notify && on_request {
                    self.notify(
                        sys,
                        &protocol::Event::SpawnFailed {
                            slot: name,
                            error: error.clone(),
                        },
                    );
                }
                Err(error)
            }
        }
    }

    /// Read the cmdline (at boot only: it does not change) and the config
    /// file, and apply them. At boot nothing stops it: a bad file is the
    /// compiled-in defaults and a bad line is skipped. On a reload
    /// (`SIGHUP`) a file that cannot be read or has any bad line leaves the
    /// previous values in place; a file that is gone is the defaults again.
    pub fn read_config<S: Sys>(&mut self, sys: &mut S, boot: bool) {
        let cmdline = if boot {
            match self.sources.cmdline.as_deref() {
                None => config::Cmdline::default(),
                Some(path) => match sys.read_file(path, CMDLINE_MAX) {
                    FileRead::Bytes(b) => {
                        let (c, problems) = config::parse_cmdline(&String::from_utf8_lossy(&b));
                        for pr in problems {
                            sys.log(&format!("{path}: skipped {}", pr.text));
                        }
                        c
                    }
                    FileRead::Missing => config::Cmdline::default(),
                    FileRead::Failed(e) => {
                        sys.log(&format!("{path}: cannot read it: {e}"));
                        config::Cmdline::default()
                    }
                },
            }
        } else {
            self.config.cmdline.clone()
        };

        let file = match self.sources.conf.as_deref() {
            None => Some(Layer::default()),
            Some(path) if cmdline.conf_off => {
                sys.log(&format!("{}conf=off: not reading {path}", config::PREFIX));
                Some(Layer::default())
            }
            Some(path) => match config::load(&sys.read_file(path, config::MAX_BYTES + 1)) {
                Loaded::Missing => {
                    sys.log(&format!("{path}: none; compiled-in defaults"));
                    Some(Layer::default())
                }
                Loaded::Bad(why) => {
                    if boot {
                        sys.log(&format!("{path}: ignored ({why}); compiled-in defaults"));
                        Some(Layer::default())
                    } else {
                        sys.log(&format!(
                            "{path}: ignored ({why}); keeping the previous values"
                        ));
                        None
                    }
                }
                Loaded::Parsed(layer, problems) => {
                    let bad = problems.len();
                    for pr in problems {
                        sys.log(&format!("{path}:{}: skipped: {}", pr.line, pr.text));
                    }
                    if bad > 0 && !boot {
                        sys.log(&format!(
                            "{path}: {bad} bad line(s); keeping the previous values"
                        ));
                        None
                    } else {
                        Some(layer)
                    }
                }
            },
        };
        if let Some(file) = file {
            self.config = Config { file, cmdline };
            let now = sys.now();
            self.apply_config(sys, now);
        }
    }

    fn apply_config<S: Sys>(&mut self, sys: &mut S, now: Duration) {
        let wanted = self.config.supervisor();
        let deadline = self.config.shutdown_deadline();
        let at = self.procs.iter().position(|p| p.name == config::SUPERVISOR);
        match (wanted, at) {
            (Some(argv), None) => self.procs.push(Proc {
                name: config::SUPERVISOR.into(),
                cmd: supervisor_command(argv, deadline),
                slot: Slot::new(self.config.policy(config::SUPERVISOR)),
                on_request: false,
            }),
            (Some(argv), Some(i)) => {
                if let Some(p) = self.procs.get_mut(i) {
                    let cmd = supervisor_command(argv, deadline);
                    if p.cmd != cmd {
                        sys.log(&format!(
                            "{}: new command, used from its next start",
                            p.name
                        ));
                        p.cmd = cmd;
                    }
                    p.slot.keep_running();
                }
            }
            (None, Some(i)) => {
                if let Some(p) = self.procs.get_mut(i) {
                    sys.log(&format!(
                        "{}: no longer configured; not started again",
                        p.name
                    ));
                    p.slot.retire();
                }
            }
            (None, None) => {}
        }
        if let Some(p) = self.procs.iter_mut().find(|p| p.name == config::CONSOLE) {
            if self.config.console() {
                p.slot.keep_running();
            } else {
                sys.log("config: console: no process on it");
                p.slot.retire();
            }
        }
        for p in self.procs.iter_mut() {
            let policy = self.config.policy(&p.name);
            p.slot.set_policy(policy, now);
            sys.log(&format!(
                "config: {}",
                config::describe(&p.name, &p.slot.policy)
            ));
        }
    }

    pub fn on_signal<S: Sys>(&mut self, sys: &mut S, sig: i32) {
        match signals::event_of(sig) {
            Event::Child | Event::Ignore => {}
            Event::Reload => {
                sys.log(&format!("{}: re-reading the config", signals::name(sig)));
                self.read_config(sys, false);
            }
            Event::Shutdown(cmd) => self.shutdown(sys, cmd, &signals::name(sig)),
        }
    }

    /// Start shutting down to `cmd` (`why` is the signal or the request).
    /// With a supervisor running and a deadline above zero, it is asked to
    /// stand down first ([`Phase::Draining`]); otherwise, or if it cannot
    /// be signalled, every process is sent `SIGTERM` at once.
    pub fn shutdown<S: Sys>(&mut self, sys: &mut S, cmd: RebootCmd, why: &str) {
        match self.phase {
            Phase::Running => {
                let deadline = self.config.shutdown_deadline();
                let supervisor = self.supervisor().and_then(|s| s.pid);
                match supervisor {
                    Some(pid) if !deadline.is_zero() => {
                        match sys.signal_pid(pid, libc::SIGTERM) {
                            Ok(()) => {
                                sys.log(&format!(
                                    "{why}: {}: asking the supervisor (pid {pid}) to stand its services down; at most {}",
                                    cmd.describe(),
                                    config::show_duration(deadline)
                                ));
                                self.phase = Phase::Draining {
                                    cmd,
                                    pid,
                                    deadline: sys.now().saturating_add(deadline),
                                };
                            }
                            Err(e) => {
                                sys.log(&format!(
                                    "{why}: {}: cannot signal the supervisor (pid {pid}): {e}",
                                    cmd.describe()
                                ));
                                self.terminate(sys, cmd, why);
                            }
                        }
                    }
                    _ => self.terminate(sys, cmd, why),
                }
            }
            Phase::Draining { cmd: current, .. }
            | Phase::Terminating { cmd: current, .. }
            | Phase::Killing { cmd: current, .. } => {
                sys.log(&format!(
                    "{why}: already shutting down to {}",
                    current.describe()
                ));
            }
            Phase::Parked => {
                sys.log(&format!("{why}: reboot(2) already failed; parked"));
            }
        }
    }

    /// `SIGTERM` + `SIGCONT` to every process, then [`Phase::Terminating`].
    fn terminate<S: Sys>(&mut self, sys: &mut S, cmd: RebootCmd, why: &str) {
        sys.log(&format!(
            "{why}: {}: sending SIGTERM to every process",
            cmd.describe()
        ));
        sys.kill_everyone(libc::SIGTERM);
        sys.kill_everyone(libc::SIGCONT);
        let deadline = sys.now().saturating_add(TERM_GRACE);
        self.phase = Phase::Terminating { cmd, deadline };
    }

    pub fn reap_all<S: Sys>(&mut self, sys: &mut S) {
        loop {
            match sys.reap() {
                Reaped::Child(pid, status) => {
                    self.no_children = false;
                    let now = sys.now();
                    let running = self.phase == Phase::Running;
                    let slot = self
                        .procs
                        .iter()
                        .find(|p| p.slot.pid == Some(pid))
                        .map(|p| p.name.clone());
                    match self.procs.iter_mut().find(|p| p.slot.pid == Some(pid)) {
                        Some(p) if running => {
                            let r = p.slot.exited(now);
                            let line = if p.slot.due(r.at) {
                                format!(
                                    "{}: {} (pid {pid}) {status}; restarting in {}ms",
                                    p.name,
                                    p.program(),
                                    r.at.saturating_sub(now).as_millis()
                                )
                            } else {
                                format!("{}: {} (pid {pid}) {status}", p.name, p.program())
                            };
                            if r.loud && p.slot.due(r.at) {
                                sys.log(&format!(
                                    "!!! {line} ({} quick failures in a row)",
                                    r.failures
                                ));
                            } else {
                                sys.log(&line);
                            }
                        }
                        Some(p) => {
                            p.slot.pid = None;
                            sys.log(&format!("{}: {} (pid {pid}) {status}", p.name, p.program()));
                        }
                        None => sys.log(&format!("reaped pid {pid}: {status}")),
                    }
                    if let Some(slot) = slot {
                        self.notify(sys, &protocol::Event::Exited { slot, pid, status });
                    }
                }
                Reaped::Nothing => {
                    self.no_children = false;
                    return;
                }
                Reaped::NoChildren => {
                    self.no_children = true;
                    return;
                }
                Reaped::Failed(e) => {
                    sys.log(&format!("waitpid: {e}"));
                    return;
                }
            }
        }
    }

    fn advance<S: Sys>(&mut self, sys: &mut S) -> Control {
        let now = sys.now();
        match self.phase {
            Phase::Running | Phase::Parked => Control::Continue,
            Phase::Draining { cmd, pid, deadline } => {
                let gone = self.supervisor().is_none_or(|s| s.pid != Some(pid));
                if gone {
                    sys.log(&format!("the supervisor (pid {pid}) stood down"));
                    self.terminate(sys, cmd, "shutdown");
                } else if now >= deadline {
                    sys.log(&format!(
                        "!!! shutdown deadline: the supervisor (pid {pid}) did not stand down in time"
                    ));
                    self.terminate(sys, cmd, "shutdown");
                }
                Control::Continue
            }
            Phase::Terminating { cmd, deadline } => {
                if self.no_children {
                    self.finish(sys, cmd)
                } else if now >= deadline {
                    sys.log("grace period over: sending SIGKILL to every process");
                    sys.kill_everyone(libc::SIGKILL);
                    self.phase = Phase::Killing {
                        cmd,
                        deadline: now.saturating_add(KILL_GRACE),
                    };
                    Control::Continue
                } else {
                    Control::Continue
                }
            }
            Phase::Killing { cmd, deadline } => {
                if self.no_children {
                    self.finish(sys, cmd)
                } else if now >= deadline {
                    sys.log("processes survived SIGKILL; going ahead");
                    self.finish(sys, cmd)
                } else {
                    // anything forked or re-parented since the last round
                    sys.kill_everyone(libc::SIGKILL);
                    Control::Continue
                }
            }
        }
    }

    fn finish<S: Sys>(&mut self, sys: &mut S, cmd: RebootCmd) -> Control {
        sys.log(&format!("sync, then {}", cmd.describe()));
        sys.sync();
        match sys.reboot(cmd) {
            Ok(()) => Control::Rebooted(cmd),
            Err(e) => {
                sys.log(&format!(
                    "!!! reboot(2) to {} failed: {e}; still reaping, nothing else",
                    cmd.describe()
                ));
                self.phase = Phase::Parked;
                Control::Continue
            }
        }
    }
}

/// The supervisor's command: its argv, its channel, and PID 1's
/// `shutdown_deadline` in its environment ([`protocol::DEADLINE_ENV`]).
fn supervisor_command(argv: Vec<String>, deadline: Duration) -> Command {
    Command {
        channel: true,
        extra_env: vec![format!(
            "{}={}",
            protocol::DEADLINE_ENV,
            deadline.as_millis()
        )],
        ..Command::argv(argv)
    }
}

fn report(state: SlotState, now: Duration) -> Report {
    match state {
        SlotState::Running(pid) => Report::Running { pid },
        SlotState::Deferred { until } => Report::Deferred {
            until,
            from_now: until.saturating_sub(now),
        },
        SlotState::Idle => Report::Idle,
    }
}

/// The spawn protocol's half of the loop.
impl Init {
    /// Accept, read and answer everything the sockets have, in order.
    pub fn serve_io<S: Sys>(&mut self, sys: &mut S) {
        for io in sys.io() {
            match io {
                Io::Accepted(conn) => {
                    let open = self.clients.iter().filter(|c| !c.channel).count();
                    if open >= MAX_CONNS {
                        sys.log(&format!(
                            "control: more than {MAX_CONNS} connections; hanging up on the newest"
                        ));
                        sys.hang_up(conn);
                    } else {
                        self.clients.push(Client {
                            conn,
                            subscribed: Vec::new(),
                            channel: false,
                        });
                    }
                }
                Io::Message(conn, bytes) => {
                    if !self.clients.iter().any(|c| c.conn == conn) {
                        continue;
                    }
                    let (id, answer) = match protocol::decode_request(&bytes) {
                        Ok(req) => (Some(req.id), self.on_request(sys, conn, req)),
                        Err(r) => (r.id, Answer::Error(r.why)),
                    };
                    let reply = protocol::render_reply(id, &answer).render();
                    self.send(sys, conn, &reply);
                }
                Io::Closed(conn) => self.clients.retain(|c| c.conn != conn),
                Io::Refused(why) => sys.log(&format!("control: refused a connection: {why}")),
            }
        }
    }

    fn send<S: Sys>(&mut self, sys: &mut S, conn: Conn, json: &str) {
        if let Err(e) = sys.send(conn, &protocol::frame(json)) {
            sys.log(&format!(
                "control: hanging up on a client that is not reading ({e})"
            ));
            sys.hang_up(conn);
            self.clients.retain(|c| c.conn != conn);
        }
    }

    /// Send an event to every connection subscribed to its slot.
    fn notify<S: Sys>(&mut self, sys: &mut S, e: &protocol::Event) {
        let slot = match e {
            protocol::Event::Started { slot, .. }
            | protocol::Event::SpawnFailed { slot, .. }
            | protocol::Event::Exited { slot, .. } => slot,
        };
        let to: Vec<Conn> = self
            .clients
            .iter()
            .filter(|c| c.subscribed.iter().any(|s| s == slot))
            .map(|c| c.conn)
            .collect();
        if to.is_empty() {
            return;
        }
        let json = protocol::render_event(e).render();
        for conn in to {
            self.send(sys, conn, &json);
        }
    }

    fn subscribe(&mut self, conn: Conn, slot: &str) -> Result<(), String> {
        let Some(c) = self.clients.iter_mut().find(|c| c.conn == conn) else {
            return Ok(());
        };
        if c.subscribed.iter().any(|s| s == slot) {
            return Ok(());
        }
        if c.subscribed.len() >= MAX_SLOTS {
            return Err(format!("more than {MAX_SLOTS} subscriptions"));
        }
        c.subscribed.push(slot.to_string());
        Ok(())
    }

    /// Answer one request.
    pub fn on_request<S: Sys>(&mut self, sys: &mut S, conn: Conn, req: Request) -> Answer {
        let now = sys.now();
        match req.op {
            Op::Spawn(spawn) => self.on_spawn(sys, conn, spawn, now),
            Op::Attach { slot } => match self.subscribe(conn, &slot) {
                Ok(()) => Answer::Report(self.query(&slot, now)),
                Err(e) => Answer::Error(e),
            },
            Op::Query { slot: Some(slot) } => Answer::Report(self.query(&slot, now)),
            Op::Query { slot: None } => Answer::Slots(
                self.procs
                    .iter()
                    .map(|p| (p.name.clone(), report(p.slot.query(), now)))
                    .collect(),
            ),
            Op::Signal { slot, signal } => self.on_signal_request(sys, &slot, signal, now),
            Op::Shutdown(cmd) => {
                self.shutdown(sys, cmd, "control");
                Answer::ShuttingDown
            }
        }
    }

    fn query(&self, slot: &str, now: Duration) -> Report {
        match self.proc(slot) {
            Some(p) => report(p.slot.query(), now),
            None => Report::Idle,
        }
    }

    fn on_signal_request<S: Sys>(
        &mut self,
        sys: &mut S,
        slot: &str,
        signal: i32,
        now: Duration,
    ) -> Answer {
        if protocol::RESERVED.contains(&slot) {
            return Answer::Error(format!("{slot} is PID 1's own slot"));
        }
        let Some(p) = self.procs.iter_mut().find(|p| p.name == slot) else {
            return Answer::Report(Report::Idle);
        };
        match p.slot.query() {
            SlotState::Running(pid) => match sys.signal_group(pid, signal) {
                Ok(()) => {
                    sys.log(&format!(
                        "{slot}: {} to pid {pid}'s group",
                        signals::name(signal)
                    ));
                    Answer::Signalled { pid }
                }
                Err(e) => Answer::Error(format!("kill: {e}")),
            },
            SlotState::Deferred { .. } => {
                if p.slot.withdraw() {
                    sys.log(&format!("{slot}: deferred start withdrawn"));
                    Answer::Withdrawn
                } else {
                    Answer::Report(report(p.slot.query(), now))
                }
            }
            SlotState::Idle => Answer::Report(Report::Idle),
        }
    }

    fn on_spawn<S: Sys>(
        &mut self,
        sys: &mut S,
        conn: Conn,
        req: SpawnRequest,
        now: Duration,
    ) -> Answer {
        if self.phase != Phase::Running {
            return Answer::Error("shutting down".into());
        }
        if protocol::RESERVED.contains(&req.slot.as_str()) {
            return Answer::Error(format!("{} is PID 1's own slot", req.slot));
        }
        let identity = match &req.user {
            None => None,
            Some(user) => match self.resolve(sys, user, req.group.as_deref()) {
                Ok(i) => Some(i),
                Err(e) => return Answer::Error(e),
            },
        };
        let cmd = Command {
            argv: req.argv,
            env: req.env,
            cwd: req.cwd,
            umask: req.umask,
            identity,
            log: self
                .sources
                .run_dir
                .as_ref()
                .map(|d| format!("{d}/log/{}", req.slot)),
            channel: false,
            extra_env: Vec::new(),
        };
        let i = match self.procs.iter().position(|p| p.name == req.slot) {
            Some(i) => i,
            None => {
                if self.procs.iter().filter(|p| p.on_request).count() >= MAX_SLOTS {
                    return Answer::Error(format!("more than {MAX_SLOTS} slots"));
                }
                self.procs.push(Proc {
                    name: req.slot.clone(),
                    cmd: cmd.clone(),
                    slot: Slot::on_request(self.config.policy(&req.slot)),
                    on_request: true,
                });
                self.procs.len() - 1
            }
        };
        if let Err(e) = self.subscribe(conn, &req.slot) {
            return Answer::Error(e);
        }
        let Some(p) = self.procs.get_mut(i) else {
            return Answer::Error("no such slot".into());
        };
        // the latest request's command is the one the next start uses
        p.cmd = cmd;
        match p.slot.request(now) {
            Admission::Running(pid) => Answer::Report(Report::Running { pid }),
            Admission::Deferred { until } => {
                sys.log(&format!(
                    "{}: start deferred {}ms (backoff)",
                    req.slot,
                    until.saturating_sub(now).as_millis()
                ));
                Answer::Report(Report::Deferred {
                    until,
                    from_now: until.saturating_sub(now),
                })
            }
            Admission::Now => match self.start(sys, i, now, false) {
                Ok(pid) => Answer::Started { pid },
                Err(e) => Answer::Error(e),
            },
        }
    }

    fn resolve<S: Sys>(
        &mut self,
        sys: &mut S,
        user: &str,
        group: Option<&str>,
    ) -> Result<ident::Identity, String> {
        let mut read = |path: &Option<String>| -> Result<String, String> {
            let Some(path) = path else {
                return Err("no account files to resolve a user with".into());
            };
            match sys.read_file(path, ACCOUNTS_MAX) {
                FileRead::Bytes(b) => Ok(String::from_utf8_lossy(&b).into_owned()),
                FileRead::Missing => Ok(String::new()),
                FileRead::Failed(e) => Err(format!("{path}: {e}")),
            }
        };
        let passwd = read(&self.sources.passwd)?;
        let groups = read(&self.sources.group)?;
        ident::resolve(&passwd, &groups, user, group)
    }
}
