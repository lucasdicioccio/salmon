//! `salmon-init`: the PID 1 of `specs/salmon-as-init.md`, milestone 1.
//!
//! A dumb init, on purpose. It does exactly what the spec puts in stage 0 and
//! nothing that a convergence engine could do instead:
//!
//! - `reboot(RB_DISABLE_CAD)`, so ctrl-alt-del arrives as `SIGINT`;
//! - an explicit handler for every signal it acts on (PID 1 has no default
//!   dispositions: a signal it has no handler for is discarded by the kernel);
//! - the mounts the engine needs to run at all (`/proc`, `/sys`, `/dev`,
//!   `/dev/pts`, `/run`), the console on fds 0-2, and `lo` up;
//! - **the** reaper: `waitpid(-1, WNOHANG)` until there is nothing left;
//! - a getty on `ttyS0`, spawned before anything that can fail and respawned
//!   with a capped backoff that never gives up;
//! - `SIGTERM` (reboot), `SIGINT` (ctrl-alt-del, reboot), `SIGUSR1` (halt) and
//!   `SIGUSR2` (power off): `SIGTERM`+`SIGCONT` to everyone, a grace period,
//!   `SIGKILL`, `sync`, `reboot(2)`.
//!
//! Milestone 2 adds PID 1's own knobs ([`config`]): `/etc/salmon-init.conf`,
//! `salmon_init.*` words on the kernel cmdline, `SIGHUP` re-reading the file,
//! per-slot backoff that defers rather than refuses, and a supervisor slot
//! (when the file names one) whose backoff is capped and never gives up.
//!
//! The spawn protocol ([`protocol`]) is the rest of milestone 2: `spawn`,
//! `attach`, `signal`, `query` and `reboot`/`poweroff`/`halt` requests, and
//! `exited` events, as length-prefixed JSON ([`json`], by hand) over
//! `SOCK_SEQPACKET`: a listening socket at `/run/salmon-init/control` and a
//! connected socketpair handed to the supervisor on fd 3. A spawned service
//! gets its own session, `/dev/null` on stdin and `/run/salmon-init/log/<slot>`
//! on stdout and stderr, and the identity named in the request ([`ident`]).
//! No convergence: that is the supervisor's. Every syscall with an effect outside the process goes through
//! [`sys::Sys`], so the boot sequence, the reaper and the shutdown dispatch
//! are tested against a recording fake ([`init::Init`] is the whole loop),
//! and `--pretend` runs the same loop on a workstation as a child subreaper
//! with mounts, `reboot(2)` and `kill(-1)` replaced by harmless stand-ins.
//!
//! PID 1 must never exit and should never panic: the library denies
//! `unwrap`/`expect`/`panic!` (clippy), and `main` still catches an unwinding
//! panic around each turn of the loop rather than let it reach the kernel.

#![deny(clippy::unwrap_used, clippy::expect_used, clippy::panic)]

pub mod backoff;
pub mod config;
pub mod host;
pub mod ident;
pub mod init;
pub mod json;
pub mod mode;
pub mod procfs;
pub mod protocol;
pub mod signals;
pub mod stage0;
pub mod sys;
