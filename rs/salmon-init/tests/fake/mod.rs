//! A recording [`Sys`]: a virtual monotonic clock, scheduled signals, and
//! children that end at a set time or when signalled. Nothing here touches
//! the machine.

#![allow(dead_code)]

use std::collections::VecDeque;
use std::time::Duration;

use salmon_init::config::FileRead;
use salmon_init::sys::{Command, Errno, ExitStatus, Mount, Reaped, RebootCmd, Sys};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Call {
    Mkdir(String),
    Mount(String),
    EnsureConsole,
    LoopbackUp,
    Reboot(RebootCmd),
    Sync,
    InstallSignals,
    Spawn(i32),
    KillEveryone(i32),
}

#[derive(Clone, Debug)]
pub struct Child {
    pub pid: i32,
    pub exits_at: Option<Duration>,
    pub status: ExitStatus,
    pub ignores_term: bool,
    pub ignores_kill: bool,
    pub console: bool,
}

#[derive(Clone, Debug, Default)]
pub struct ConsoleSpec {
    /// How long a console runs before exiting 1 by itself; `None` is forever.
    pub lifetime: Option<Duration>,
    pub ignores_term: bool,
    pub ignores_kill: bool,
    pub spawn_fails: bool,
}

#[derive(Default)]
pub struct Fake {
    pub clock: Duration,
    pub calls: Vec<(Duration, Call)>,
    pub logs: Vec<String>,
    pub already_mounted: Vec<&'static str>,
    pub mount_errno: Option<i32>,
    pub mkdir_errno: Option<i32>,
    pub cad_errno: Option<i32>,
    pub install_errno: Option<i32>,
    pub console_errno: Option<i32>,
    pub lo_errno: Option<i32>,
    pub reboot_errno: Option<i32>,
    /// (when, signal), in time order.
    pub signals: VecDeque<(Duration, i32)>,
    pub children: Vec<Child>,
    pub reaped: Vec<(i32, ExitStatus)>,
    pub next_pid: i32,
    pub console: ConsoleSpec,
    /// How a command other than the console behaves, by its argv[0].
    pub programs: Vec<(String, ConsoleSpec)>,
    /// What `read_file` answers; a path not listed is missing.
    pub files: Vec<(String, FileRead)>,
    /// argv[0] of every spawn, in order.
    pub spawned: Vec<(Duration, String)>,
}

impl Fake {
    pub fn new() -> Fake {
        Fake {
            next_pid: 100,
            ..Fake::default()
        }
    }

    pub fn at(mut self, when: Duration, sig: i32) -> Fake {
        self.signals.push_back((when, sig));
        self
    }

    /// A process that is not the console (an orphan re-parented to PID 1).
    pub fn orphan(&mut self, exits_at: Duration) -> i32 {
        let pid = self.next_pid;
        self.next_pid += 1;
        self.children.push(Child {
            pid,
            exits_at: Some(exits_at),
            status: ExitStatus::Exited(0),
            ignores_term: false,
            ignores_kill: false,
            console: false,
        });
        pid
    }

    pub fn file(mut self, path: &str, text: &str) -> Fake {
        self.files
            .push((path.to_string(), FileRead::Bytes(text.as_bytes().to_vec())));
        self
    }

    /// When `program` was spawned.
    pub fn spawns_of(&self, program: &str) -> Vec<Duration> {
        self.spawned
            .iter()
            .filter(|(_, p)| p == program)
            .map(|(t, _)| *t)
            .collect()
    }

    pub fn calls(&self) -> Vec<Call> {
        self.calls.iter().map(|(_, c)| c.clone()).collect()
    }

    pub fn spawns(&self) -> Vec<Duration> {
        self.calls
            .iter()
            .filter(|(_, c)| matches!(c, Call::Spawn(_)))
            .map(|(t, _)| *t)
            .collect()
    }

    fn record(&mut self, c: Call) {
        self.calls.push((self.clock, c));
    }

    fn err(e: Option<i32>) -> Result<(), Errno> {
        match e {
            Some(n) => Err(Errno(n)),
            None => Ok(()),
        }
    }

    fn next_exit(&self) -> Option<Duration> {
        self.children.iter().filter_map(|c| c.exits_at).min()
    }
}

impl Sys for Fake {
    fn log(&mut self, line: &str) {
        self.logs.push(line.to_string());
    }
    fn now(&mut self) -> Duration {
        self.clock
    }
    fn is_mountpoint(&mut self, path: &str) -> bool {
        self.already_mounted.contains(&path)
    }
    fn mkdir(&mut self, path: &str, _mode: u32) -> Result<(), Errno> {
        self.record(Call::Mkdir(path.to_string()));
        Fake::err(self.mkdir_errno)
    }
    fn mount(&mut self, m: &Mount) -> Result<(), Errno> {
        self.record(Call::Mount(m.target.to_string()));
        Fake::err(self.mount_errno)
    }
    fn ensure_console(&mut self) -> Result<(), Errno> {
        self.record(Call::EnsureConsole);
        Fake::err(self.console_errno)
    }
    fn loopback_up(&mut self) -> Result<(), Errno> {
        self.record(Call::LoopbackUp);
        Fake::err(self.lo_errno)
    }
    fn reboot(&mut self, cmd: RebootCmd) -> Result<(), Errno> {
        self.record(Call::Reboot(cmd));
        if cmd == RebootCmd::DisableCad {
            Fake::err(self.cad_errno)
        } else {
            Fake::err(self.reboot_errno)
        }
    }
    fn sync(&mut self) {
        self.record(Call::Sync);
    }
    fn install_signals(&mut self) -> Result<(), Errno> {
        self.record(Call::InstallSignals);
        Fake::err(self.install_errno)
    }
    fn wait_signal(&mut self, timeout: Duration) -> Option<i32> {
        let horizon = self.clock + timeout;
        let sig_at = self
            .signals
            .front()
            .map(|(t, _)| *t)
            .filter(|t| *t <= horizon);
        let exit_at = self.next_exit().filter(|t| *t <= horizon);
        match (sig_at, exit_at) {
            (Some(s), e) if e.is_none_or(|e| s <= e) => {
                self.clock = self.clock.max(s);
                self.signals.pop_front().map(|(_, sig)| sig)
            }
            (_, Some(e)) => {
                self.clock = self.clock.max(e);
                Some(libc::SIGCHLD)
            }
            _ => {
                self.clock = horizon;
                None
            }
        }
    }
    fn read_file(&mut self, path: &str, max: usize) -> FileRead {
        match self.files.iter().find(|(p, _)| p == path) {
            Some((_, FileRead::Bytes(b))) => FileRead::Bytes(b.iter().take(max).copied().collect()),
            Some((_, r)) => r.clone(),
            None => FileRead::Missing,
        }
    }
    fn spawn(&mut self, cmd: &Command) -> Result<i32, Errno> {
        let program = cmd.argv.first().cloned().unwrap_or_default();
        self.spawned.push((self.clock, program.clone()));
        let spec = self
            .programs
            .iter()
            .find(|(p, _)| *p == program)
            .map(|(_, s)| s.clone())
            .unwrap_or_else(|| self.console.clone());
        if spec.spawn_fails {
            self.record(Call::Spawn(-1));
            return Err(Errno(libc::ENOENT));
        }
        let pid = self.next_pid;
        self.next_pid += 1;
        self.record(Call::Spawn(pid));
        self.children.push(Child {
            pid,
            exits_at: spec.lifetime.map(|l| self.clock + l),
            status: ExitStatus::Exited(1),
            ignores_term: spec.ignores_term,
            ignores_kill: spec.ignores_kill,
            console: true,
        });
        Ok(pid)
    }
    fn reap(&mut self) -> Reaped {
        let now = self.clock;
        if let Some(i) = self
            .children
            .iter()
            .position(|c| c.exits_at.is_some_and(|t| t <= now))
        {
            let c = self.children.remove(i);
            self.reaped.push((c.pid, c.status));
            return Reaped::Child(c.pid, c.status);
        }
        if self.children.is_empty() {
            Reaped::NoChildren
        } else {
            Reaped::Nothing
        }
    }
    fn kill_everyone(&mut self, sig: i32) {
        self.record(Call::KillEveryone(sig));
        let now = self.clock;
        for c in self.children.iter_mut() {
            let dies = match sig {
                libc::SIGTERM => !c.ignores_term,
                libc::SIGKILL => !c.ignores_kill,
                _ => false,
            };
            if dies && c.exits_at.is_none_or(|t| t > now) {
                c.exits_at = Some(now);
                c.status = ExitStatus::Signaled(sig);
            }
        }
    }
}
