//! A recording [`Sys`]: a virtual monotonic clock, scheduled signals, and
//! children that end at a set time or when signalled. Nothing here touches
//! the machine.

#![allow(dead_code)]

use std::collections::VecDeque;
use std::time::Duration;

use salmon_init::config::FileRead;
use salmon_init::json::{self, Json};
use salmon_init::protocol;
use salmon_init::sys::{
    Command, Conn, Errno, ExitStatus, Io, Mount, Reaped, RebootCmd, SpawnError, Spawned, Step, Sys,
};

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
    pub program: String,
    /// On `SIGTERM` from [`Sys::signal_pid`], exits this long after.
    pub stands_down_in: Option<Duration>,
}

impl Child {
    /// Not a service: only spawned services are checked for overlaps.
    fn console_slot(&self) -> bool {
        !self.program.starts_with("/bin/")
    }
}

#[derive(Clone, Debug, Default)]
pub struct ConsoleSpec {
    /// How long a console runs before exiting 1 by itself; `None` is forever.
    pub lifetime: Option<Duration>,
    pub ignores_term: bool,
    pub ignores_kill: bool,
    pub spawn_fails: bool,
    /// How the process ends when it ends by itself.
    pub status: Option<ExitStatus>,
    /// On `SIGTERM` from [`Sys::signal_pid`] (the supervisor asked to stand
    /// down): exit this long after, rather than at once.
    pub stands_down_in: Option<Duration>,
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
    /// Every spawn's whole command, in order.
    pub commands: Vec<Command>,
    /// What the sockets will have, at what time, in time order.
    pub inbox: VecDeque<(Duration, Io)>,
    /// Every record sent, decoded: (when, connection, JSON).
    pub sent: Vec<(Duration, Conn, Json)>,
    pub hung_up: Vec<Conn>,
    pub listening: Vec<String>,
    pub dirs: Vec<String>,
    pub listen_errno: Option<i32>,
    /// `send` fails for these connections.
    pub deaf: Vec<Conn>,
    /// (pid, signal) of every `signal_group`.
    pub group_signals: Vec<(i32, i32)>,
    /// (when, pid, signal) of every `signal_pid`.
    pub pid_signals: Vec<(Duration, i32, i32)>,
    pub next_conn: Conn,
    /// The pid of each entry of `commands` (-1 for a failed spawn).
    pub spawn_pids: Vec<i32>,
    /// Spawns of a program while a process of it was still alive.
    pub overlaps: usize,
}

impl Fake {
    pub fn new() -> Fake {
        Fake {
            next_pid: 100,
            next_conn: 1000,
            ..Fake::default()
        }
    }

    /// A client connects at `when`; its connection number.
    pub fn connect(&mut self, when: Duration) -> Conn {
        let c = self.next_conn;
        self.next_conn += 1;
        self.push_io(when, Io::Accepted(c));
        c
    }

    /// `conn` sends `request` (a JSON text, framed here) at `when`.
    pub fn say(&mut self, when: Duration, conn: Conn, request: &str) {
        self.push_io(when, Io::Message(conn, protocol::frame(request)));
    }

    pub fn push_io(&mut self, when: Duration, io: Io) {
        let at = self
            .inbox
            .iter()
            .position(|(t, _)| *t > when)
            .unwrap_or(self.inbox.len());
        self.inbox.insert(at, (when, io));
    }

    /// Everything sent to `conn`.
    pub fn sent_to(&self, conn: Conn) -> Vec<Json> {
        self.sent
            .iter()
            .filter(|(_, c, _)| *c == conn)
            .map(|(_, _, j)| j.clone())
            .collect()
    }

    /// The reply to request `id` on `conn`.
    pub fn reply(&self, conn: Conn, id: i64) -> Option<Json> {
        self.sent_to(conn)
            .into_iter()
            .find(|j| j.get("reply").and_then(Json::as_int) == Some(id))
    }

    /// The events sent to `conn`.
    pub fn events(&self, conn: Conn) -> Vec<Json> {
        self.sent_to(conn)
            .into_iter()
            .filter(|j| j.get("event").is_some())
            .collect()
    }

    /// A process (by pid) is still alive.
    pub fn alive(&self, pid: i32) -> bool {
        self.children
            .iter()
            .any(|c| c.pid == pid && c.exits_at.is_none_or(|t| t > self.clock))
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
            program: String::new(),
            stands_down_in: None,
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

    fn next_io(&self) -> Option<Duration> {
        self.inbox.front().map(|(t, _)| *t)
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
        let io_at = self.next_io().filter(|t| *t <= horizon);
        if let Some(io) = io_at {
            if sig_at.is_none_or(|s| io < s) && exit_at.is_none_or(|e| io < e) {
                self.clock = self.clock.max(io);
                return None;
            }
        }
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
    fn spawn(&mut self, cmd: &Command) -> Result<Spawned, SpawnError> {
        let program = cmd.argv.first().cloned().unwrap_or_default();
        self.spawned.push((self.clock, program.clone()));
        self.commands.push(cmd.clone());
        let spec = self
            .programs
            .iter()
            .find(|(p, _)| *p == program)
            .map(|(_, s)| s.clone())
            .unwrap_or_else(|| self.console.clone());
        let now = self.clock;
        if self.children.iter().any(|c| {
            c.program == program && c.exits_at.is_none_or(|t| t > now) && !c.console_slot()
        }) {
            self.overlaps += 1;
        }
        if spec.spawn_fails {
            self.spawn_pids.push(-1);
            self.record(Call::Spawn(-1));
            return Err(SpawnError {
                step: Step::Exec,
                errno: Errno(libc::ENOENT),
            });
        }
        let pid = self.next_pid;
        self.next_pid += 1;
        self.spawn_pids.push(pid);
        self.record(Call::Spawn(pid));
        self.children.push(Child {
            pid,
            exits_at: spec.lifetime.map(|l| self.clock + l),
            status: spec.status.unwrap_or(ExitStatus::Exited(1)),
            ignores_term: spec.ignores_term,
            ignores_kill: spec.ignores_kill,
            console: true,
            program: program.clone(),
            stands_down_in: spec.stands_down_in,
        });
        let channel = if cmd.channel {
            let c = self.next_conn;
            self.next_conn += 1;
            Some(c)
        } else {
            None
        };
        Ok(Spawned { pid, channel })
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
    fn signal_group(&mut self, pid: i32, sig: i32) -> Result<(), Errno> {
        self.group_signals.push((pid, sig));
        let now = self.clock;
        let Some(c) = self.children.iter_mut().find(|c| c.pid == pid) else {
            return Err(Errno(libc::ESRCH));
        };
        let dies = match sig {
            libc::SIGTERM => !c.ignores_term,
            libc::SIGKILL => !c.ignores_kill,
            _ => false,
        };
        if dies && c.exits_at.is_none_or(|t| t > now) {
            c.exits_at = Some(now);
            c.status = ExitStatus::Signaled(sig);
        }
        Ok(())
    }
    fn signal_pid(&mut self, pid: i32, sig: i32) -> Result<(), Errno> {
        assert!(pid > 1, "signal_pid({pid}) would be a group or everyone");
        let now = self.clock;
        self.pid_signals.push((now, pid, sig));
        let Some(c) = self.children.iter_mut().find(|c| c.pid == pid) else {
            return Err(Errno(libc::ESRCH));
        };
        let dies_at = match sig {
            libc::SIGTERM if !c.ignores_term => Some(now + c.stands_down_in.unwrap_or_default()),
            libc::SIGKILL if !c.ignores_kill => Some(now),
            _ => None,
        };
        if let Some(at) = dies_at {
            if c.exits_at.is_none_or(|t| t > at) {
                c.exits_at = Some(at);
                c.status = if at == now {
                    ExitStatus::Signaled(sig)
                } else {
                    ExitStatus::Exited(0)
                };
            }
        }
        Ok(())
    }
    fn ensure_dir(&mut self, path: &str, _mode: u32) -> Result<(), Errno> {
        self.dirs.push(path.to_string());
        Ok(())
    }
    fn listen(&mut self, path: &str) -> Result<(), Errno> {
        self.listening.push(path.to_string());
        Fake::err(self.listen_errno)
    }
    fn io(&mut self) -> Vec<Io> {
        let mut out = Vec::new();
        while self.inbox.front().is_some_and(|(t, _)| *t <= self.clock) {
            if let Some((_, io)) = self.inbox.pop_front() {
                out.push(io);
            }
        }
        out
    }
    fn send(&mut self, conn: Conn, record: &[u8]) -> Result<(), Errno> {
        if self.deaf.contains(&conn) {
            return Err(Errno(libc::EAGAIN));
        }
        let body = protocol::unframe(record).expect("PID 1 sent a bad frame");
        let j = json::parse(body).expect("PID 1 sent bad JSON");
        self.sent.push((self.clock, conn, j));
        Ok(())
    }
    fn hang_up(&mut self, conn: Conn) {
        self.hung_up.push(conn);
    }
}
