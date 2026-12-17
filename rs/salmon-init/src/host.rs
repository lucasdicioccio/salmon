//! [`Sys`] on Linux. The only module with `unsafe` in it.
//!
//! `pretend` swaps the effects a workstation must not have for stand-ins:
//! mounts, `mkdir`, `reboot(2)`, `sync`, the console and `lo` are logged
//! instead of done, and "every process" is this process's own children (and
//! their process groups) rather than `kill(-1)`. A pretend host also makes
//! itself a child subreaper (`PR_SET_CHILD_SUBREAPER`), so orphans below it
//! come to its reaper the way they come to PID 1.

use std::ffi::CString;
use std::io::Write;
use std::path::Path;
use std::time::Duration;

use crate::config::FileRead;
use crate::signals::HANDLED;
use crate::sys::{Command, Errno, ExitStatus, Mount, Reaped, RebootCmd, Sys};

pub struct Host {
    pretend: bool,
    /// The signals installed by [`Sys::install_signals`], to wait on.
    waited: libc::sigset_t,
}

fn errno() -> Errno {
    Errno(
        std::io::Error::last_os_error()
            .raw_os_error()
            .unwrap_or(libc::EIO),
    )
}

fn cstring(s: &str) -> Result<CString, Errno> {
    CString::new(s).map_err(|_| Errno(libc::EINVAL))
}

fn empty_set() -> libc::sigset_t {
    // SAFETY: sigemptyset initialises the set it is given.
    unsafe {
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&mut set);
        set
    }
}

/// The handler PID 1 installs so that no signal it waits on has the default
/// disposition (which the kernel would discard for PID 1). Signals are
/// blocked and collected with `sigtimedwait`, so this never actually runs
/// unless one arrives between unblocking and `exec` in a child, where doing
/// nothing is right.
extern "C" fn nothing(_: libc::c_int) {}

impl Host {
    pub fn new(pretend: bool) -> Host {
        let host = Host {
            pretend,
            waited: empty_set(),
        };
        if pretend {
            // SAFETY: prctl with integer arguments.
            let r = unsafe { libc::prctl(libc::PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0) };
            if r != 0 {
                let mut h = host;
                let e = errno();
                h.log(&format!("pretend: cannot become a child subreaper: {e}"));
                return h;
            }
        }
        host
    }

    pub fn pretend(&self) -> bool {
        self.pretend
    }

    fn own_children(&self) -> Vec<i32> {
        // SAFETY: getpid cannot fail.
        let me = unsafe { libc::getpid() };
        let mut out = Vec::new();
        let Ok(dir) = std::fs::read_dir("/proc") else {
            return out;
        };
        for entry in dir.flatten() {
            let Some(pid) = entry
                .file_name()
                .to_str()
                .and_then(|s| s.parse::<i32>().ok())
            else {
                continue;
            };
            let Ok(stat) = std::fs::read_to_string(entry.path().join("stat")) else {
                continue;
            };
            if crate::procfs::ppid_of_stat(&stat) == Some(me) {
                out.push(pid);
            }
        }
        out
    }
}

impl Sys for Host {
    fn log(&mut self, line: &str) {
        let prefix = if self.pretend {
            "salmon-init (pretend): "
        } else {
            "salmon-init: "
        };
        // one write per line; an error (no console) has nowhere to go
        let _ = std::io::stderr().write_all(format!("{prefix}{line}\n").as_bytes());
    }

    fn now(&mut self) -> Duration {
        let mut ts = libc::timespec {
            tv_sec: 0,
            tv_nsec: 0,
        };
        // SAFETY: ts is a valid timespec; CLOCK_MONOTONIC always exists.
        unsafe { libc::clock_gettime(libc::CLOCK_MONOTONIC, &mut ts) };
        Duration::new(
            ts.tv_sec.max(0) as u64,
            ts.tv_nsec.clamp(0, 999_999_999) as u32,
        )
    }

    fn read_file(&mut self, path: &str, max: usize) -> FileRead {
        use std::io::Read;
        match std::fs::File::open(path) {
            Ok(f) => {
                let mut buf = Vec::new();
                match f.take(max as u64).read_to_end(&mut buf) {
                    Ok(_) => FileRead::Bytes(buf),
                    Err(e) => FileRead::Failed(Errno(e.raw_os_error().unwrap_or(libc::EIO))),
                }
            }
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => FileRead::Missing,
            Err(e) => FileRead::Failed(Errno(e.raw_os_error().unwrap_or(libc::EIO))),
        }
    }

    fn is_mountpoint(&mut self, path: &str) -> bool {
        use std::os::unix::fs::MetadataExt;
        let p = Path::new(path);
        let parent = p.parent().unwrap_or(Path::new("/"));
        match (std::fs::metadata(p), std::fs::metadata(parent)) {
            (Ok(a), Ok(b)) => a.dev() != b.dev(),
            _ => false,
        }
    }

    fn mkdir(&mut self, path: &str, mode: u32) -> Result<(), Errno> {
        if self.pretend {
            return Ok(());
        }
        let c = cstring(path)?;
        // SAFETY: c is a valid C string.
        if unsafe { libc::mkdir(c.as_ptr(), mode as libc::mode_t) } == 0 {
            Ok(())
        } else {
            Err(errno())
        }
    }

    fn mount(&mut self, m: &Mount) -> Result<(), Errno> {
        if self.pretend {
            self.log(&format!(
                "would mount {} on {} ({})",
                m.fstype, m.target, m.data
            ));
            return Ok(());
        }
        let (src, tgt, fs, data) = (
            cstring(m.source)?,
            cstring(m.target)?,
            cstring(m.fstype)?,
            cstring(m.data)?,
        );
        // SAFETY: all pointers are valid C strings for the duration of the call.
        let r = unsafe {
            libc::mount(
                src.as_ptr(),
                tgt.as_ptr(),
                fs.as_ptr(),
                m.flags as libc::c_ulong,
                data.as_ptr() as *const libc::c_void,
            )
        };
        if r == 0 {
            Ok(())
        } else {
            Err(errno())
        }
    }

    fn ensure_console(&mut self) -> Result<(), Errno> {
        if self.pretend {
            return Ok(());
        }
        // SAFETY: fcntl F_GETFD on small integers only reads the fd table.
        let closed: Vec<i32> = (0..3)
            .filter(|&fd| unsafe { libc::fcntl(fd, libc::F_GETFD) } == -1)
            .collect();
        if closed.is_empty() {
            return Ok(());
        }
        let path = cstring("/dev/console")?;
        // SAFETY: path is a valid C string.
        let c = unsafe { libc::open(path.as_ptr(), libc::O_RDWR | libc::O_NOCTTY) };
        if c < 0 {
            return Err(errno());
        }
        for fd in closed {
            if fd != c {
                // SAFETY: both fds are valid.
                unsafe { libc::dup2(c, fd) };
            }
        }
        if c > 2 {
            // SAFETY: c is ours.
            unsafe { libc::close(c) };
        }
        Ok(())
    }

    fn loopback_up(&mut self) -> Result<(), Errno> {
        if self.pretend {
            self.log("would bring lo up");
            return Ok(());
        }
        // SAFETY: a plain socket and two ioctls on a zeroed, NUL-terminated ifreq.
        unsafe {
            let s = libc::socket(libc::AF_INET, libc::SOCK_DGRAM | libc::SOCK_CLOEXEC, 0);
            if s < 0 {
                return Err(errno());
            }
            let mut req: libc::ifreq = std::mem::zeroed();
            for (dst, src) in req.ifr_name.iter_mut().zip(b"lo\0") {
                *dst = *src as libc::c_char;
            }
            let mut result = Ok(());
            if libc::ioctl(s, libc::SIOCGIFFLAGS as _, &mut req) < 0 {
                result = Err(errno());
            } else {
                req.ifr_ifru.ifru_flags |= libc::IFF_UP as libc::c_short;
                if libc::ioctl(s, libc::SIOCSIFFLAGS as _, &mut req) < 0 {
                    result = Err(errno());
                }
            }
            libc::close(s);
            result
        }
    }

    fn reboot(&mut self, cmd: RebootCmd) -> Result<(), Errno> {
        if self.pretend {
            self.log(&format!("would reboot(2): {}", cmd.describe()));
            return Ok(());
        }
        let raw = match cmd {
            RebootCmd::DisableCad => libc::RB_DISABLE_CAD,
            RebootCmd::Restart => libc::RB_AUTOBOOT,
            RebootCmd::Halt => libc::RB_HALT_SYSTEM,
            RebootCmd::PowerOff => libc::RB_POWER_OFF,
        };
        // SAFETY: reboot(2) with a valid command. Only reached as PID 1.
        if unsafe { libc::reboot(raw) } == 0 {
            Ok(())
        } else {
            Err(errno())
        }
    }

    fn sync(&mut self) {
        if self.pretend {
            self.log("would sync");
            return;
        }
        // SAFETY: no arguments.
        unsafe { libc::sync() };
    }

    fn install_signals(&mut self) -> Result<(), Errno> {
        let mut set = empty_set();
        let mut result = Ok(());
        for sig in HANDLED {
            // SAFETY: a zeroed sigaction with a valid handler and an empty mask.
            unsafe {
                let mut act: libc::sigaction = std::mem::zeroed();
                act.sa_sigaction = nothing as extern "C" fn(libc::c_int) as libc::sighandler_t;
                libc::sigemptyset(&mut act.sa_mask);
                act.sa_flags = libc::SA_RESTART
                    | if sig == libc::SIGCHLD {
                        libc::SA_NOCLDSTOP
                    } else {
                        0
                    };
                if libc::sigaction(sig, &act, std::ptr::null_mut()) != 0 {
                    result = Err(errno());
                }
                libc::sigaddset(&mut set, sig);
            }
        }
        // SAFETY: set is initialised. PID 1 is single-threaded.
        if unsafe { libc::sigprocmask(libc::SIG_BLOCK, &set, std::ptr::null_mut()) } != 0 {
            result = Err(errno());
        }
        self.waited = set;
        result
    }

    fn wait_signal(&mut self, timeout: Duration) -> Option<i32> {
        let mut ts = libc::timespec {
            tv_sec: 0,
            tv_nsec: 0,
        };
        ts.tv_sec = timeout.as_secs().min(i32::MAX as u64) as _;
        ts.tv_nsec = timeout.subsec_nanos() as _;
        // SAFETY: the set is initialised; a null siginfo is allowed.
        let r = unsafe { libc::sigtimedwait(&self.waited, std::ptr::null_mut(), &ts) };
        if r > 0 {
            Some(r)
        } else {
            None
        }
    }

    fn spawn(&mut self, cmd: &Command) -> Result<i32, Errno> {
        // Everything the child touches is built before fork: between fork and
        // exec it only makes async-signal-safe calls.
        let argv: Vec<CString> = cmd
            .argv
            .iter()
            .map(|a| cstring(a))
            .collect::<Result<_, _>>()?;
        let Some(path) = argv.first() else {
            return Err(Errno(libc::EINVAL));
        };
        let mut ptrs: Vec<*const libc::c_char> = argv.iter().map(|a| a.as_ptr()).collect();
        ptrs.push(std::ptr::null());
        let empty = empty_set();
        // SAFETY: fork in a single-threaded process; the child only calls
        // sigprocmask, setsid, execv and _exit.
        unsafe {
            match libc::fork() {
                -1 => Err(errno()),
                0 => {
                    libc::sigprocmask(libc::SIG_SETMASK, &empty, std::ptr::null_mut());
                    libc::setsid();
                    libc::execv(path.as_ptr(), ptrs.as_ptr());
                    libc::_exit(127)
                }
                pid => Ok(pid),
            }
        }
    }

    fn reap(&mut self) -> Reaped {
        loop {
            let mut status = 0;
            // SAFETY: status is a valid out-pointer.
            let r = unsafe { libc::waitpid(-1, &mut status, libc::WNOHANG) };
            if r > 0 {
                return Reaped::Child(r, ExitStatus::from_raw(status));
            }
            if r == 0 {
                return Reaped::Nothing;
            }
            let e = errno();
            match e.0 {
                libc::EINTR => continue,
                libc::ECHILD => return Reaped::NoChildren,
                _ => return Reaped::Failed(e),
            }
        }
    }

    fn kill_everyone(&mut self, sig: i32) {
        if self.pretend {
            for pid in self.own_children() {
                // SAFETY: plain kill(2). The group first (a console started
                // with setsid leads its own), then the process itself.
                unsafe {
                    libc::kill(-pid, sig);
                    libc::kill(pid, sig);
                }
            }
            return;
        }
        // SAFETY: kill(-1) as PID 1 signals every process but itself.
        unsafe { libc::kill(-1, sig) };
    }
}
