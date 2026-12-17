//! The PID 1 loop: keep the console alive, reap everything, and shut down
//! when asked.
//!
//! One turn ([`Init::tick`]) is: start the console if its backoff is over,
//! wait for a signal (never longer than [`MAX_WAIT`], so a coalesced
//! `SIGCHLD` cannot strand a zombie), act on it, reap until `waitpid` has
//! nothing more, then move a shutdown along. Shutdown is `SIGTERM`+`SIGCONT`
//! to everyone, up to [`TERM_GRACE`] for them to go, `SIGKILL`, up to
//! [`KILL_GRACE`], then `sync` and `reboot(2)`. If `reboot(2)` fails PID 1
//! says so and keeps reaping forever: it never exits.

use std::time::Duration;

use crate::backoff::{Policy, Slot};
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

pub struct Init {
    pub console: Command,
    pub slot: Slot,
    pub phase: Phase,
    /// The last reap pass ended on `ECHILD`.
    pub no_children: bool,
}

impl Init {
    pub fn new(console: Vec<String>) -> Init {
        Init::with_policy(console, Policy::default())
    }

    pub fn with_policy(console: Vec<String>, policy: Policy) -> Init {
        Init {
            console: Command { argv: console },
            slot: Slot::new(policy),
            phase: Phase::Running,
            no_children: false,
        }
    }

    /// Stage 0, then the console straight away: it comes up before anything
    /// that can fail.
    pub fn boot<S: Sys>(&mut self, sys: &mut S) {
        crate::stage0::run(sys);
        let now = sys.now();
        self.start_console(sys, now);
    }

    pub fn tick<S: Sys>(&mut self, sys: &mut S) -> Control {
        let now = sys.now();
        if self.phase == Phase::Running && self.slot.due(now) {
            self.start_console(sys, now);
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
                if let Some(t) = self.slot.wake_at() {
                    at = at.min(t);
                }
            }
            Phase::Terminating { deadline, .. } | Phase::Killing { deadline, .. } => {
                at = at.min(deadline);
            }
            Phase::Parked => {}
        }
        at.max(now)
    }

    fn start_console<S: Sys>(&mut self, sys: &mut S, now: Duration) {
        match sys.spawn(&self.console) {
            Ok(pid) => {
                self.slot.started(pid, now);
                self.no_children = false;
                sys.log(&format!("console: started {} (pid {pid})", self.program()));
            }
            Err(e) => {
                let r = self.slot.failed_to_start(now);
                sys.log(&format!(
                    "console: cannot start {}: {e}; retrying in {}ms",
                    self.program(),
                    r.at.saturating_sub(now).as_millis()
                ));
            }
        }
    }

    fn program(&self) -> &str {
        self.console
            .argv
            .first()
            .map(String::as_str)
            .unwrap_or("<empty command>")
    }

    pub fn on_signal<S: Sys>(&mut self, sys: &mut S, sig: i32) {
        match signals::event_of(sig) {
            Event::Child | Event::Ignore => {}
            Event::Reload => {
                sys.log(&format!(
                    "{}: nothing to reload in this version",
                    signals::name(sig)
                ));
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
                    if self.slot.pid == Some(pid) {
                        let now = sys.now();
                        if self.phase == Phase::Running {
                            let r = self.slot.exited(now);
                            let line = format!(
                                "console: {} (pid {pid}) {status}; restarting in {}ms",
                                self.program(),
                                r.at.saturating_sub(now).as_millis()
                            );
                            if r.loud {
                                sys.log(&format!(
                                    "!!! {line} ({} quick failures in a row)",
                                    r.failures
                                ));
                            } else {
                                sys.log(&line);
                            }
                        } else {
                            self.slot.pid = None;
                            sys.log(&format!("console: {} (pid {pid}) {status}", self.program()));
                        }
                    } else {
                        sys.log(&format!("reaped pid {pid}: {status}"));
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
