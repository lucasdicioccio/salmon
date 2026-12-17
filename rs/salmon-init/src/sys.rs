//! The seam between PID 1's decisions and the kernel.
//!
//! Everything [`crate::init::Init`] does to the machine goes through [`Sys`]:
//! the real implementation is [`crate::host::Host`], the tests use a recording
//! fake. Nothing here allocates on a path that can fail in a way PID 1 cannot
//! report, and nothing returns a `Result` that the caller is expected to `?`
//! out of: PID 1 has nowhere to return to.

use std::fmt;
use std::time::Duration;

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

/// What [`Sys::spawn`] runs: an absolute path and its argv, already checked to
/// hold no NUL byte, so that nothing between `fork` and `exec` allocates.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Command {
    pub argv: Vec<String>,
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

    /// `fork` + `setsid` + `exec`, with the signal mask cleared in the child.
    fn spawn(&mut self, cmd: &Command) -> Result<i32, Errno>;
    /// `waitpid(-1, WNOHANG)`.
    fn reap(&mut self) -> Reaped;
    /// Signal every process but PID 1 (`kill(-1, sig)` on a real machine).
    fn kill_everyone(&mut self, sig: i32);
}
