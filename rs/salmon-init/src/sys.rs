//! The seam between PID 1's decisions and the kernel.
//!
//! Everything [`crate::init::Init`] does to the machine goes through [`Sys`]:
//! the real implementation is [`crate::host::Host`], the tests use a recording
//! fake. Nothing here allocates on a path that can fail in a way PID 1 cannot
//! report, and nothing returns a `Result` that the caller is expected to `?`
//! out of: PID 1 has nowhere to return to.

use std::fmt;
use std::time::Duration;

use crate::ident::Identity;

/// A raw `errno`, printed the way `strerror` would.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Errno(pub i32);

impl fmt::Display for Errno {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", std::io::Error::from_raw_os_error(self.0))
    }
}

/// One stage-0 mount: `mount(source, target, fstype, flags, data)`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Mount {
    pub source: &'static str,
    pub target: &'static str,
    pub fstype: &'static str,
    pub flags: u64,
    pub data: &'static str,
}

/// The commands PID 1 hands to `reboot(2)`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RebootCmd {
    /// `RB_DISABLE_CAD`: ctrl-alt-del sends `SIGINT` to PID 1 instead of
    /// rebooting on the spot.
    DisableCad,
    /// `RB_AUTOBOOT`.
    Restart,
    /// `RB_HALT_SYSTEM`.
    Halt,
    /// `RB_POWER_OFF`.
    PowerOff,
}

impl RebootCmd {
    pub fn describe(self) -> &'static str {
        match self {
            RebootCmd::DisableCad => "disable ctrl-alt-del",
            RebootCmd::Restart => "reboot",
            RebootCmd::Halt => "halt",
            RebootCmd::PowerOff => "power off",
        }
    }
}

/// How a child ended, decoded from a `waitpid` status.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ExitStatus {
    Exited(i32),
    Signaled(i32),
    /// Anything else `waitpid` can report (it is not asked for stops or
    /// continues, so this is not expected).
    Other(i32),
}

impl ExitStatus {
    /// Decode a raw `wait` status.
    pub fn from_raw(status: i32) -> ExitStatus {
        if libc::WIFEXITED(status) {
            ExitStatus::Exited(libc::WEXITSTATUS(status))
        } else if libc::WIFSIGNALED(status) {
            ExitStatus::Signaled(libc::WTERMSIG(status))
        } else {
            ExitStatus::Other(status)
        }
    }
}

impl fmt::Display for ExitStatus {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ExitStatus::Exited(c) => write!(f, "exited {c}"),
            ExitStatus::Signaled(s) => write!(f, "killed by signal {s}"),
            ExitStatus::Other(r) => write!(f, "wait status {r:#x}"),
        }
    }
}

/// One answer of `waitpid(-1, WNOHANG)`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Reaped {
    /// A child ended and is now collected.
    Child(i32, ExitStatus),
    /// Children exist, none has ended.
    Nothing,
    /// `ECHILD`: no children at all. For PID 1 this means no process is left.
    NoChildren,
    /// Any other error (not expected; `EINTR` is retried by the host).
    Failed(Errno),
}

/// What [`Sys::spawn`] runs: an absolute path and its argv (no NUL byte),
/// and how the child is set up before `exec`. Everything is resolved before
/// `fork` (names to ids, paths to C strings, files opened), so that nothing
/// between `fork` and `exec` allocates or reads a file.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Command {
    pub argv: Vec<String>,
    /// `KEY=VALUE`; `None` inherits PID 1's environment.
    pub env: Option<Vec<String>>,
    /// Entered after the identity switch.
    pub cwd: Option<String>,
    pub umask: Option<u32>,
    /// `setgroups`, `setgid`, `setuid`, in that order; `None` stays root.
    pub identity: Option<Identity>,
    /// stdin from `/dev/null`, stdout and stderr appended to this file.
    /// `None` inherits PID 1's (the console).
    pub log: Option<String>,
    /// Hand the child a connected control socket on fd
    /// [`crate::protocol::CHANNEL_FD`], named in its environment by
    /// [`crate::protocol::CHANNEL_ENV`] (the supervisor's).
    pub channel: bool,
    /// `KEY=VALUE` entries added to the environment (given or inherited),
    /// each replacing an entry of the same key: the supervisor's
    /// [`crate::protocol::DEADLINE_ENV`].
    pub extra_env: Vec<String>,
}

impl Command {
    /// Just an argv: everything else inherited (the console).
    pub fn argv(argv: Vec<String>) -> Command {
        Command {
            argv,
            ..Command::default()
        }
    }
}

/// A connection on PID 1's control socket, or the supervisor's channel. An
/// opaque number the host hands out; never reused.
pub type Conn = u64;

/// A started child.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Spawned {
    pub pid: i32,
    /// PID 1's end of the child's channel, when [`Command::channel`] asked.
    pub channel: Option<Conn>,
}

/// The step of a spawn that failed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Step {
    /// Before `fork`: an argument with a NUL byte, `/dev/null`, a socketpair,
    /// a pipe.
    Prepare,
    /// Opening the service's log file.
    Log,
    Fork,
    Setsid,
    Stdio,
    Channel,
    Setgroups,
    Setgid,
    Setuid,
    Chdir,
    Exec,
}

impl Step {
    pub const ALL: [Step; 11] = [
        Step::Prepare,
        Step::Log,
        Step::Fork,
        Step::Setsid,
        Step::Stdio,
        Step::Channel,
        Step::Setgroups,
        Step::Setgid,
        Step::Setuid,
        Step::Chdir,
        Step::Exec,
    ];

    pub fn name(self) -> &'static str {
        match self {
            Step::Prepare => "prepare",
            Step::Log => "open the log",
            Step::Fork => "fork",
            Step::Setsid => "setsid",
            Step::Stdio => "stdio",
            Step::Channel => "channel",
            Step::Setgroups => "setgroups",
            Step::Setgid => "setgid",
            Step::Setuid => "setuid",
            Step::Chdir => "chdir",
            Step::Exec => "exec",
        }
    }

    /// The byte a child writes on its error pipe.
    pub fn code(self) -> u8 {
        Step::ALL.iter().position(|s| *s == self).unwrap_or(0) as u8
    }

    pub fn of_code(b: u8) -> Step {
        Step::ALL.get(b as usize).copied().unwrap_or(Step::Exec)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SpawnError {
    pub step: Step,
    pub errno: Errno,
}

impl fmt::Display for SpawnError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.step.name(), self.errno)
    }
}

/// What the control sockets had for PID 1 since it last asked.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Io {
    /// A client connected (its credentials already checked by the host).
    Accepted(Conn),
    /// One record, as received (at most [`crate::protocol::MAX_FRAME`] + 1
    /// bytes: a longer one is cut there, and refused as too long).
    Message(Conn, Vec<u8>),
    /// The peer is gone (or the connection failed): the host has closed it.
    Closed(Conn),
    /// A connection the host refused (wrong peer uid), for the console.
    Refused(String),
}

/// Every effect PID 1 has on the machine.
pub trait Sys {
    /// Write one line to the console.
    fn log(&mut self, line: &str);
    /// `CLOCK_MONOTONIC`, never the wall clock (the spec's "Clock" section).
    fn now(&mut self) -> Duration;

    /// Read at most `max` bytes of a file (the config file, `/proc/cmdline`).
    fn read_file(&mut self, path: &str, max: usize) -> crate::config::FileRead;

    /// Is `path` already a mount point? (The stock Debian initrd moves its
    /// `/proc`, `/sys`, `/dev` and `/run` into the new root.)
    fn is_mountpoint(&mut self, path: &str) -> bool;
    fn mkdir(&mut self, path: &str, mode: u32) -> Result<(), Errno>;
    fn mount(&mut self, m: &Mount) -> Result<(), Errno>;
    /// Make sure fds 0, 1 and 2 are open, on `/dev/console` if they are not.
    fn ensure_console(&mut self) -> Result<(), Errno>;
    fn loopback_up(&mut self) -> Result<(), Errno>;
    /// `reboot(2)`. With anything but [`RebootCmd::DisableCad`] this does not
    /// return on success on a real machine.
    fn reboot(&mut self, cmd: RebootCmd) -> Result<(), Errno>;
    fn sync(&mut self);

    /// Install the handlers and block the signals PID 1 waits for.
    fn install_signals(&mut self) -> Result<(), Errno>;
    /// Wait at most `timeout` for one of those signals.
    fn wait_signal(&mut self, timeout: Duration) -> Option<i32>;

    /// `fork` + `setsid` + the [`Command`]'s set-up + `exec`, with the signal
    /// mask cleared in the child. A failure up to and including `exec` is
    /// reported here, not as an exit.
    fn spawn(&mut self, cmd: &Command) -> Result<Spawned, SpawnError>;
    /// `waitpid(-1, WNOHANG)`.
    fn reap(&mut self) -> Reaped;
    /// Signal every process but PID 1 (`kill(-1, sig)` on a real machine).
    fn kill_everyone(&mut self, sig: i32);
    /// `kill(-pid, sig)`: a spawned service leads its own process group.
    fn signal_group(&mut self, pid: i32, sig: i32) -> Result<(), Errno>;
    /// `kill(pid, sig)`: that one process, not its group (the supervisor,
    /// asked to stand down, whose own children are its business). Refused
    /// for a pid of 1 or less, which `kill(2)` reads as "everyone".
    fn signal_pid(&mut self, pid: i32, sig: i32) -> Result<(), Errno>;

    /// `mkdir`, an existing directory being fine. Unlike [`Sys::mkdir`] this
    /// is real under `--pretend` too: it is only used under the run
    /// directory, which a pretend run is given.
    fn ensure_dir(&mut self, path: &str, mode: u32) -> Result<(), Errno>;
    /// Listen on a `SOCK_SEQPACKET` unix socket at `path` (mode `0600`),
    /// replacing a stale one.
    fn listen(&mut self, path: &str) -> Result<(), Errno>;
    /// Accept, read and notice closed connections, without blocking.
    /// [`Sys::wait_signal`] also returns (with `None`) when one of these is
    /// ready.
    fn io(&mut self) -> Vec<Io>;
    /// Send one record without blocking. A peer that is not reading gets an
    /// error, and PID 1 hangs up on it rather than wait.
    fn send(&mut self, conn: Conn, record: &[u8]) -> Result<(), Errno>;
    fn hang_up(&mut self, conn: Conn);
}
