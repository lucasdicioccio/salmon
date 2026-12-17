//! Stage 0: what the engine needs in order to run at all, and nothing that
//! merely happens early (the spec's rule; `sethostname` is a seed parameter
//! and belongs in the graph).
//!
//! Nothing here can stop the boot: every step that fails is reported to the
//! console and the next one runs. A machine with no `/sys` but a getty is a
//! machine one can log into and fix.

use crate::sys::{Mount, RebootCmd, Sys};

// `c_ulong` is not `u64` on every target
#[allow(clippy::unnecessary_cast)]
pub const NOSUID: u64 = libc::MS_NOSUID as u64;
#[allow(clippy::unnecessary_cast)]
pub const NODEV: u64 = libc::MS_NODEV as u64;
#[allow(clippy::unnecessary_cast)]
pub const NOEXEC: u64 = libc::MS_NOEXEC as u64;

/// The stage-0 mounts, in order: a later one may live under an earlier one
/// (`/dev/pts` under `/dev`).
pub fn mounts() -> [Mount; 5] {
    [
        Mount {
            source: "proc",
            target: "/proc",
            fstype: "proc",
            flags: NOSUID | NODEV | NOEXEC,
            data: "",
        },
        Mount {
            source: "sysfs",
            target: "/sys",
            fstype: "sysfs",
            flags: NOSUID | NODEV | NOEXEC,
            data: "",
        },
        Mount {
            source: "devtmpfs",
            target: "/dev",
            fstype: "devtmpfs",
            flags: NOSUID,
            data: "mode=0755",
        },
        // gid 5 is `tty` on Debian, the image this boots
        Mount {
            source: "devpts",
            target: "/dev/pts",
            fstype: "devpts",
            flags: NOSUID | NOEXEC,
            data: "gid=5,mode=0620,ptmxmode=0666",
        },
        Mount {
            source: "tmpfs",
            target: "/run",
            fstype: "tmpfs",
            flags: NOSUID | NODEV,
            data: "mode=0755",
        },
    ]
}

/// Run stage 0, minus the getty (the loop owns it). Returns how many steps
/// failed, for the console line that closes the stage.
pub fn run<S: Sys>(sys: &mut S) -> usize {
    let mut failed = 0;
    if let Err(e) = sys.reboot(RebootCmd::DisableCad) {
        sys.log(&format!("stage 0: cannot disable ctrl-alt-del: {e}"));
        failed += 1;
    }
    if let Err(e) = sys.install_signals() {
        sys.log(&format!("stage 0: cannot install signal handlers: {e}"));
        failed += 1;
    }
    for m in mounts() {
        if !mount_one(sys, &m) {
            failed += 1;
        }
    }
    if let Err(e) = sys.ensure_console() {
        sys.log(&format!("stage 0: no /dev/console: {e}"));
        failed += 1;
    }
    if let Err(e) = sys.loopback_up() {
        sys.log(&format!("stage 0: cannot bring lo up: {e}"));
        failed += 1;
    }
    sys.log(&format!("stage 0 done, {failed} step(s) failed"));
    failed
}

fn mount_one<S: Sys>(sys: &mut S, m: &Mount) -> bool {
    if sys.is_mountpoint(m.target) {
        sys.log(&format!("stage 0: {} already mounted", m.target));
        return true;
    }
    if let Err(e) = sys.mkdir(m.target, 0o755) {
        if e.0 != libc::EEXIST {
            sys.log(&format!("stage 0: cannot create {}: {e}", m.target));
            return false;
        }
    }
    match sys.mount(m) {
        Ok(()) => true,
        Err(e) if e.0 == libc::EBUSY => {
            sys.log(&format!("stage 0: {} already mounted", m.target));
            true
        }
        Err(e) => {
            sys.log(&format!(
                "stage 0: cannot mount {} on {}: {e}",
                m.fstype, m.target
            ));
            false
        }
    }
}
