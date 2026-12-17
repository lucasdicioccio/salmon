//! What each signal means to PID 1.
//!
//! The conventions are busybox init's, which is what `kill -TERM 1`,
//! `kill -USR2 1` and the `reboot`/`halt`/`poweroff` of a busybox userland
//! send: `SIGTERM` reboots, `SIGUSR1` halts, `SIGUSR2` powers off. `SIGINT` is
//! ctrl-alt-del once `RB_DISABLE_CAD` is set, and reboots. `SIGHUP` is "re-read
//! the config" in the spec; this milestone has no config, so it is logged and
//! otherwise ignored. Every other signal has no handler and the kernel drops
//! it, which is what PID 1 wants.

use crate::sys::RebootCmd;

/// The signals PID 1 installs a handler for, blocks, and waits on.
pub const HANDLED: [i32; 6] = [
    libc::SIGCHLD,
    libc::SIGTERM,
    libc::SIGINT,
    libc::SIGUSR1,
    libc::SIGUSR2,
    libc::SIGHUP,
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Event {
    /// A child changed state: reap.
    Child,
    /// Shut the machine down, then hand this to `reboot(2)`.
    Shutdown(RebootCmd),
    /// Re-read configuration (nothing to re-read yet).
    Reload,
    /// Not a signal PID 1 acts on.
    Ignore,
}

pub fn event_of(sig: i32) -> Event {
    match sig {
        libc::SIGCHLD => Event::Child,
        libc::SIGTERM => Event::Shutdown(RebootCmd::Restart),
        libc::SIGINT => Event::Shutdown(RebootCmd::Restart),
        libc::SIGUSR1 => Event::Shutdown(RebootCmd::Halt),
        libc::SIGUSR2 => Event::Shutdown(RebootCmd::PowerOff),
        libc::SIGHUP => Event::Reload,
        _ => Event::Ignore,
    }
}

/// A short name for the console.
pub fn name(sig: i32) -> String {
    match sig {
        libc::SIGCHLD => "SIGCHLD".into(),
        libc::SIGTERM => "SIGTERM".into(),
        libc::SIGINT => "SIGINT".into(),
        libc::SIGUSR1 => "SIGUSR1".into(),
        libc::SIGUSR2 => "SIGUSR2".into(),
        libc::SIGHUP => "SIGHUP".into(),
        libc::SIGKILL => "SIGKILL".into(),
        libc::SIGCONT => "SIGCONT".into(),
        other => format!("signal {other}"),
    }
}
