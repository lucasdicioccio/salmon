//! The PID 1 loop: keep the console alive, reap everything, and shut down
//! when asked.
//!
//! One turn ([`Init::tick`]) is: start the console (and the supervisor, when
//! `/etc/salmon-init.conf` names one) if its backoff is over,
//! wait for a signal (never longer than [`MAX_WAIT`], so a coalesced
//! `SIGCHLD` cannot strand a zombie), act on it, reap until `waitpid` has
//! nothing more, then move a shutdown along. Shutdown is `SIGTERM`+`SIGCONT`
//! to everyone, up to [`TERM_GRACE`] for them to go, `SIGKILL`, up to
//! [`KILL_GRACE`], then `sync` and `reboot(2)`. If `reboot(2)` fails PID 1
//! says so and keeps reaping forever: it never exits.

use std::time::Duration;

use crate::backoff::Slot;
use crate::config::{self, Config, FileRead, Layer, Loaded};
use crate::signals::{self, Event};
use crate::sys::{Command, Reaped, RebootCmd, Sys};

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
}

impl Sources {
    /// A real boot: `/etc/salmon-init.conf` and `/proc/cmdline`.
    pub fn pid1() -> Sources {
        Sources {
            conf: Some(config::CONF_PATH.into()),
            cmdline: Some(config::CMDLINE_PATH.into()),
        }
    }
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
}

impl Init {
    pub fn new(console: Vec<String>) -> Init {
        Init::with_sources(console, Sources::default())
    }

    pub fn with_sources(console: Vec<String>, sources: Sources) -> Init {
        Init {
            procs: vec![Proc {
                name: config::CONSOLE.into(),
                cmd: Command { argv: console },
                slot: Slot::new(Config::builtin(config::CONSOLE)),
            }],
            phase: Phase::Running,
            no_children: false,
            config: Config::default(),
            sources,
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
    /// before anything that can fail), then the supervisor.
    pub fn boot<S: Sys>(&mut self, sys: &mut S) {
        crate::stage0::run(sys);
        self.read_config(sys, true);
        let now = sys.now();
        for i in 0..self.procs.len() {
            self.start(sys, i, now);
        }
    }

    pub fn tick<S: Sys>(&mut self, sys: &mut S) -> Control {
        let now = sys.now();
        if self.phase == Phase::Running {
            for i in 0..self.procs.len() {
                if self.procs.get(i).is_some_and(|p| p.slot.due(now)) {
                    self.start(sys, i, now);
                }
            }
        }

        let wait = self.wake_at(now).saturating_sub(now);
        if let Some(sig) = sys.wait_signal(wait) {
            self.on_signal(sys, sig);
        }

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
            Phase::Terminating { deadline, .. } | Phase::Killing { deadline, .. } => {
                at = at.min(deadline);
            }
            Phase::Parked => {}
        }
        at.max(now)
    }

    fn start<S: Sys>(&mut self, sys: &mut S, i: usize, now: Duration) {
        let Some(p) = self.procs.get_mut(i) else {
            return;
        };
        match sys.spawn(&p.cmd) {
            Ok(pid) => {
                p.slot.started(pid, now);
                self.no_children = false;
                sys.log(&format!("{}: started {} (pid {pid})", p.name, p.program()));
            }
            Err(e) => {
                let r = p.slot.failed_to_start(now);
                let line = format!(
                    "{}: cannot start {}: {e}; retrying in {}ms",
                    p.name,
                    p.program(),
                    r.at.saturating_sub(now).as_millis()
                );
                if r.loud {
                    sys.log(&format!("!!! {line} ({} failures in a row)", r.failures));
                } else {
                    sys.log(&line);
                }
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
        let at = self.procs.iter().position(|p| p.name == config::SUPERVISOR);
        match (wanted, at) {
            (Some(argv), None) => self.procs.push(Proc {
                name: config::SUPERVISOR.into(),
                cmd: Command { argv },
                slot: Slot::new(self.config.policy(config::SUPERVISOR)),
            }),
            (Some(argv), Some(i)) => {
                if let Some(p) = self.procs.get_mut(i) {
                    if p.cmd.argv != argv {
                        sys.log(&format!(
                            "{}: new command, used from its next start",
                            p.name
                        ));
                        p.cmd = Command { argv };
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
            Event::Shutdown(cmd) => match self.phase {
                Phase::Running => {
                    sys.log(&format!(
                        "{}: {}: sending SIGTERM to every process",
                        signals::name(sig),
                        cmd.describe()
                    ));
                    sys.kill_everyone(libc::SIGTERM);
                    sys.kill_everyone(libc::SIGCONT);
                    let deadline = sys.now().saturating_add(TERM_GRACE);
                    self.phase = Phase::Terminating { cmd, deadline };
                }
                Phase::Terminating { cmd: current, .. } | Phase::Killing { cmd: current, .. } => {
                    sys.log(&format!(
                        "{}: already shutting down to {}",
                        signals::name(sig),
                        current.describe()
                    ));
                }
                Phase::Parked => {
                    sys.log(&format!(
                        "{}: reboot(2) already failed; parked",
                        signals::name(sig)
                    ));
                }
            },
        }
    }

    pub fn reap_all<S: Sys>(&mut self, sys: &mut S) {
        loop {
            match sys.reap() {
                Reaped::Child(pid, status) => {
                    self.no_children = false;
                    let now = sys.now();
                    let running = self.phase == Phase::Running;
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
