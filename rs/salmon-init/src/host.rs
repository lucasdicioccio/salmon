//! [`Sys`] on Linux. The only module with `unsafe` in it.
//!
//! `pretend` swaps the effects a workstation must not have for stand-ins:
//! mounts, `mkdir`, `reboot(2)`, `sync`, the console and `lo` are logged
//! instead of done, and "every process" is this process's own children (and
//! their process groups) rather than `kill(-1)`. A pretend host also makes
//! itself a child subreaper (`PR_SET_CHILD_SUBREAPER`), so orphans below it
//! come to its reaper the way they come to PID 1.
//!
//! Waiting is `poll` over a `signalfd` of the blocked signals and the control
//! sockets; if the `signalfd` cannot be made it falls back to `sigtimedwait`,
//! looking at the sockets at least every [`FALLBACK_POLL`]. Every fd PID 1
//! opens is close-on-exec, and the ones a child is handed are first moved to
//! [`HIGH_FD`] or above so that `dup2` onto 0-3 cannot clobber one of them.

use std::ffi::CString;
use std::io::Write;
use std::os::fd::RawFd;
use std::path::Path;
use std::time::Duration;

use crate::config::FileRead;
use crate::protocol::{CHANNEL_ENV, CHANNEL_FD, MAX_FRAME};
use crate::signals::HANDLED;
use crate::sys::{
    Command, Conn, Errno, ExitStatus, Io, Mount, Reaped, RebootCmd, SpawnError, Spawned, Step, Sys,
};

/// fds handed to a child are moved at or above this first.
pub const HIGH_FD: RawFd = 10;
/// With no `signalfd`, how often the sockets are looked at.
pub const FALLBACK_POLL: Duration = Duration::from_millis(100);
/// The most records read from one connection per turn (fairness).
const READS_PER_TURN: usize = 64;

pub struct Host {
    pretend: bool,
    /// The signals installed by [`Sys::install_signals`], to wait on.
    waited: libc::sigset_t,
    signalfd: Option<RawFd>,
    listener: Option<RawFd>,
    conns: Vec<(Conn, RawFd)>,
    next_conn: Conn,
    buf: Vec<u8>,
}

/// Close-on-drop, for the fds a spawn opens before `fork`.
struct Fd(RawFd);

impl Drop for Fd {
    fn drop(&mut self) {
        // SAFETY: the fd is owned by this guard.
        unsafe { libc::close(self.0) };
    }
}

/// `fd` moved to [`HIGH_FD`] or above, close-on-exec.
fn high(fd: RawFd) -> Result<Fd, Errno> {
    // SAFETY: fcntl and close on an fd we own.
    unsafe {
        let h = libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, HIGH_FD);
        let e = errno();
        libc::close(fd);
        if h < 0 {
            Err(e)
        } else {
            Ok(Fd(h))
        }
    }
}

fn open_fd(path: &str, flags: i32, mode: libc::mode_t) -> Result<Fd, Errno> {
    let c = cstring(path)?;
    // SAFETY: c is a valid C string.
    let fd = unsafe { libc::open(c.as_ptr(), flags | libc::O_CLOEXEC, mode as libc::c_uint) };
    if fd < 0 {
        return Err(errno());
    }
    high(fd)
}

fn fail(step: Step) -> impl Fn(Errno) -> SpawnError {
    move |errno| SpawnError { step, errno }
}

/// In the child: report the failed step and errno on the error pipe, and
/// exit. Only `write` and `_exit`.
///
/// # Safety
/// Only between `fork` and `exec`.
unsafe fn child_fail(pipe: RawFd, step: Step) -> ! {
    let e = std::io::Error::last_os_error().raw_os_error().unwrap_or(0);
    let b = e.to_be_bytes();
    let msg = [step.code(), b[0], b[1], b[2], b[3]];
    libc::write(pipe, msg.as_ptr() as *const libc::c_void, msg.len());
    libc::_exit(127)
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

/// This process is PID 1. Checked again right before `reboot(2)` and
/// `kill(-1)`, whatever mode the host was made in.
fn is_pid1() -> bool {
    // SAFETY: getpid cannot fail.
    unsafe { libc::getpid() == 1 }
}

impl Host {
    pub fn new(pretend: bool) -> Host {
        let host = Host {
            pretend,
            waited: empty_set(),
            signalfd: None,
            listener: None,
            conns: Vec::new(),
            next_conn: 1,
            buf: vec![0u8; MAX_FRAME + 1],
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
        if !is_pid1() {
            // defence in depth: `mode::decide` already refuses to run
            // outside PID 1 without `--pretend`, but a `Host::new(false)`
            // made anywhere else (a test, a library caller) must still not
            // reboot the machine it runs on
            return Err(Errno(libc::EPERM));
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
        // SAFETY: set is initialised.
        let sfd = unsafe { libc::signalfd(-1, &set, libc::SFD_NONBLOCK | libc::SFD_CLOEXEC) };
        if sfd < 0 {
            let e = errno();
            self.log(&format!("signalfd: {e}; waiting with sigtimedwait"));
        } else {
            self.signalfd = Some(sfd);
        }
        result
    }

    fn wait_signal(&mut self, timeout: Duration) -> Option<i32> {
        let Some(sfd) = self.signalfd else {
            let timeout = if self.listener.is_some() || !self.conns.is_empty() {
                timeout.min(FALLBACK_POLL)
            } else {
                timeout
            };
            return self.sigtimedwait(timeout);
        };
        let mut fds: Vec<libc::pollfd> = Vec::with_capacity(self.conns.len() + 2);
        for fd in std::iter::once(sfd)
            .chain(self.listener)
            .chain(self.conns.iter().map(|(_, fd)| *fd))
        {
            fds.push(libc::pollfd {
                fd,
                events: libc::POLLIN,
                revents: 0,
            });
        }
        // round up: a 0.4 ms wait must not become a busy 0 ms one
        let ms = timeout.as_micros().div_ceil(1000).min(i32::MAX as u128) as libc::c_int;
        // SAFETY: fds is a valid array of its length.
        let r = unsafe { libc::poll(fds.as_mut_ptr(), fds.len() as libc::nfds_t, ms) };
        if r <= 0 || fds.first().is_none_or(|p| p.revents & libc::POLLIN == 0) {
            return None;
        }
        // SAFETY: a zeroed signalfd_siginfo is a valid buffer of its size.
        unsafe {
            let mut info: libc::signalfd_siginfo = std::mem::zeroed();
            let size = std::mem::size_of::<libc::signalfd_siginfo>();
            let n = libc::read(sfd, &mut info as *mut _ as *mut libc::c_void, size);
            if n == size as isize {
                Some(info.ssi_signo as i32)
            } else {
                None
            }
        }
    }

    fn spawn(&mut self, cmd: &Command) -> Result<Spawned, SpawnError> {
        // Everything the child touches is built before fork: between fork and
        // exec it only makes async-signal-safe calls (sigprocmask, setsid,
        // dup2, fcntl, umask, setgroups, setgid, setuid, chdir, execv(e),
        // write, _exit).
        let prep = fail(Step::Prepare);
        let argv: Vec<CString> = cmd
            .argv
            .iter()
            .map(|a| cstring(a))
            .collect::<Result<_, _>>()
            .map_err(&prep)?;
        let Some(path) = argv.first() else {
            return Err(prep(Errno(libc::EINVAL)));
        };
        let mut argv_ptrs: Vec<*const libc::c_char> = argv.iter().map(|a| a.as_ptr()).collect();
        argv_ptrs.push(std::ptr::null());

        // the environment: given, or inherited; plus the extra entries and
        // the channel's fd, each replacing an entry of the same key
        let env: Option<Vec<CString>> =
            if cmd.env.is_some() || cmd.channel || !cmd.extra_env.is_empty() {
                let mut added: Vec<String> = cmd.extra_env.clone();
                if cmd.channel {
                    added.push(format!("{CHANNEL_ENV}={CHANNEL_FD}"));
                }
                let key = |kv: &str| kv.split('=').next().unwrap_or("").to_string();
                let replaced: Vec<String> = added.iter().map(|kv| key(kv)).collect();
                let mut env: Vec<String> = match &cmd.env {
                    Some(e) => e.clone(),
                    None => std::env::vars_os()
                        .map(|(k, v)| format!("{}={}", k.to_string_lossy(), v.to_string_lossy()))
                        .collect(),
                };
                env.retain(|kv| !replaced.contains(&key(kv)));
                env.extend(added);
                Some(
                    env.iter()
                        .map(|kv| cstring(kv))
                        .collect::<Result<_, _>>()
                        .map_err(&prep)?,
                )
            } else {
                None
            };
        let mut env_ptrs: Vec<*const libc::c_char> =
            env.iter().flatten().map(|kv| kv.as_ptr()).collect();
        env_ptrs.push(std::ptr::null());

        let cwd = cmd.cwd.as_deref().map(cstring).transpose().map_err(&prep)?;
        let identity = cmd.identity.clone();
        let groups: Vec<libc::gid_t> = identity
            .iter()
            .flat_map(|i| i.groups.iter().map(|g| *g as libc::gid_t))
            .collect();

        let stdio = match &cmd.log {
            None => None,
            Some(log) => {
                let null = open_fd("/dev/null", libc::O_RDWR, 0).map_err(&prep)?;
                let out = open_fd(
                    log,
                    libc::O_WRONLY | libc::O_CREAT | libc::O_APPEND | libc::O_NOCTTY,
                    0o640,
                )
                .map_err(fail(Step::Log))?;
                Some((null, out))
            }
        };

        let channel = if cmd.channel {
            let mut sv = [0 as RawFd; 2];
            // SAFETY: sv is a valid out-array of two fds.
            let r = unsafe {
                libc::socketpair(
                    libc::AF_UNIX,
                    libc::SOCK_SEQPACKET | libc::SOCK_CLOEXEC,
                    0,
                    sv.as_mut_ptr(),
                )
            };
            if r != 0 {
                return Err(prep(errno()));
            }
            let ours = high(sv[0]).map_err(&prep)?;
            let theirs = high(sv[1]).map_err(&prep)?;
            // SAFETY: fcntl on our own fd.
            unsafe {
                let fl = libc::fcntl(ours.0, libc::F_GETFL);
                libc::fcntl(ours.0, libc::F_SETFL, fl | libc::O_NONBLOCK);
            }
            Some((ours, theirs))
        } else {
            None
        };

        let mut pipe = [0 as RawFd; 2];
        // SAFETY: pipe is a valid out-array of two fds.
        if unsafe { libc::pipe2(pipe.as_mut_ptr(), libc::O_CLOEXEC) } != 0 {
            return Err(prep(errno()));
        }
        let err_r = high(pipe[0]).map_err(&prep)?;
        let err_w = high(pipe[1]).map_err(&prep)?;

        let empty = empty_set();
        // SAFETY: fork in a single-threaded process; the child only makes the
        // async-signal-safe calls listed above, on memory built before fork.
        let pid = unsafe { libc::fork() };
        if pid == -1 {
            return Err(fail(Step::Fork)(errno()));
        }
        if pid == 0 {
            // SAFETY: the child, between fork and exec.
            unsafe {
                let w = err_w.0;
                libc::sigprocmask(libc::SIG_SETMASK, &empty, std::ptr::null_mut());
                if libc::setsid() < 0 {
                    child_fail(w, Step::Setsid);
                }
                if let Some((null, out)) = &stdio {
                    if libc::dup2(null.0, 0) < 0
                        || libc::dup2(out.0, 1) < 0
                        || libc::dup2(out.0, 2) < 0
                    {
                        child_fail(w, Step::Stdio);
                    }
                }
                if let Some((_, theirs)) = &channel {
                    // dup2 onto another fd clears close-on-exec on it
                    if libc::dup2(theirs.0, CHANNEL_FD) < 0 {
                        child_fail(w, Step::Channel);
                    }
                }
                if let Some(m) = cmd.umask {
                    libc::umask(m as libc::mode_t);
                }
                if let Some(id) = &identity {
                    if libc::setgroups(groups.len(), groups.as_ptr()) != 0 {
                        child_fail(w, Step::Setgroups);
                    }
                    if libc::setgid(id.gid as libc::gid_t) != 0 {
                        child_fail(w, Step::Setgid);
                    }
                    if libc::setuid(id.uid as libc::uid_t) != 0 {
                        child_fail(w, Step::Setuid);
                    }
                }
                if let Some(dir) = &cwd {
                    if libc::chdir(dir.as_ptr()) != 0 {
                        child_fail(w, Step::Chdir);
                    }
                }
                if env.is_some() {
                    libc::execve(path.as_ptr(), argv_ptrs.as_ptr(), env_ptrs.as_ptr());
                } else {
                    libc::execv(path.as_ptr(), argv_ptrs.as_ptr());
                }
                child_fail(w, Step::Exec)
            }
        }

        // the parent: the child's ends go; exec closes the pipe's write end
        // in the child, so EOF on it is "exec happened"
        drop(err_w);
        drop(stdio);
        let ours = channel.map(|(ours, theirs)| {
            drop(theirs);
            ours
        });
        let mut msg = [0u8; 5];
        let mut got = 0usize;
        while let Some(rest) = msg.get_mut(got..) {
            if rest.is_empty() {
                break;
            }
            // SAFETY: rest is a valid buffer of its length.
            let n =
                unsafe { libc::read(err_r.0, rest.as_mut_ptr() as *mut libc::c_void, rest.len()) };
            if n < 0 && errno().0 == libc::EINTR {
                continue;
            }
            if n <= 0 {
                break;
            }
            got += n as usize;
        }
        if got == msg.len() {
            let step = Step::of_code(msg[0]);
            let e = i32::from_be_bytes([msg[1], msg[2], msg[3], msg[4]]);
            return Err(SpawnError {
                step,
                errno: Errno(e),
            });
        }
        let channel = ours.map(|fd| {
            let conn = self.next_conn;
            self.next_conn += 1;
            self.conns.push((conn, fd.0));
            std::mem::forget(fd);
            conn
        });
        Ok(Spawned { pid, channel })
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
        if !is_pid1() {
            // as in `reboot`: kill(-1) outside PID 1 would signal every
            // process this user may signal
            self.log("refusing kill(-1): not PID 1 and not --pretend");
            return;
        }
        // SAFETY: kill(-1) as PID 1 signals every process but itself.
        unsafe { libc::kill(-1, sig) };
    }

    fn signal_group(&mut self, pid: i32, sig: i32) -> Result<(), Errno> {
        if pid <= 1 {
            return Err(Errno(libc::EINVAL));
        }
        // SAFETY: plain kill(2) of a process group.
        if unsafe { libc::kill(-pid, sig) } == 0 {
            Ok(())
        } else {
            Err(errno())
        }
    }

    fn signal_pid(&mut self, pid: i32, sig: i32) -> Result<(), Errno> {
        // 0, -1 and negative pids are groups or everyone; 1 is ourselves
        if pid <= 1 {
            return Err(Errno(libc::EINVAL));
        }
        // SAFETY: plain kill(2) of one process.
        if unsafe { libc::kill(pid, sig) } == 0 {
            Ok(())
        } else {
            Err(errno())
        }
    }

    fn ensure_dir(&mut self, path: &str, mode: u32) -> Result<(), Errno> {
        let c = cstring(path)?;
        // SAFETY: c is a valid C string.
        if unsafe { libc::mkdir(c.as_ptr(), mode as libc::mode_t) } == 0 {
            return Ok(());
        }
        let e = errno();
        if e.0 == libc::EEXIST && Path::new(path).is_dir() {
            Ok(())
        } else {
            Err(e)
        }
    }

    fn listen(&mut self, path: &str) -> Result<(), Errno> {
        let c = cstring(path)?;
        // SAFETY: a zeroed sockaddr_un filled with a path shorter than its
        // buffer; plain socket calls on our own fd.
        unsafe {
            let mut addr: libc::sockaddr_un = std::mem::zeroed();
            addr.sun_family = libc::AF_UNIX as libc::sa_family_t;
            let bytes = c.as_bytes();
            if bytes.len() >= addr.sun_path.len() {
                return Err(Errno(libc::ENAMETOOLONG));
            }
            for (d, b) in addr.sun_path.iter_mut().zip(bytes) {
                *d = *b as libc::c_char;
            }
            let fd = libc::socket(
                libc::AF_UNIX,
                libc::SOCK_SEQPACKET | libc::SOCK_CLOEXEC | libc::SOCK_NONBLOCK,
                0,
            );
            if fd < 0 {
                return Err(errno());
            }
            libc::unlink(c.as_ptr());
            let len = std::mem::size_of::<libc::sockaddr_un>() as libc::socklen_t;
            if libc::bind(fd, &addr as *const _ as *const libc::sockaddr, len) != 0
                || libc::chmod(c.as_ptr(), 0o600) != 0
                || libc::listen(fd, 16) != 0
            {
                let e = errno();
                libc::close(fd);
                return Err(e);
            }
            if let Some(old) = self.listener.replace(fd) {
                libc::close(old);
            }
        }
        Ok(())
    }

    fn io(&mut self) -> Vec<Io> {
        let mut out = Vec::new();
        if let Some(l) = self.listener {
            loop {
                // SAFETY: accept4 with null address pointers.
                let fd = unsafe {
                    libc::accept4(
                        l,
                        std::ptr::null_mut(),
                        std::ptr::null_mut(),
                        libc::SOCK_CLOEXEC | libc::SOCK_NONBLOCK,
                    )
                };
                if fd < 0 {
                    if errno().0 == libc::EINTR {
                        continue;
                    }
                    break;
                }
                // only PID 1's own user (root) may drive it; the socket's
                // mode says so too
                // SAFETY: a zeroed ucred and its size as getsockopt's buffer.
                let (ok, why) = unsafe {
                    let mut cred: libc::ucred = std::mem::zeroed();
                    let mut len = std::mem::size_of::<libc::ucred>() as libc::socklen_t;
                    let r = libc::getsockopt(
                        fd,
                        libc::SOL_SOCKET,
                        libc::SO_PEERCRED,
                        &mut cred as *mut _ as *mut libc::c_void,
                        &mut len,
                    );
                    let me = libc::geteuid();
                    (
                        r == 0 && cred.uid == me,
                        format!("pid {} uid {} (not uid {me})", cred.pid, cred.uid),
                    )
                };
                if !ok {
                    // SAFETY: fd is ours.
                    unsafe { libc::close(fd) };
                    out.push(Io::Refused(why));
                    continue;
                }
                let conn = self.next_conn;
                self.next_conn += 1;
                self.conns.push((conn, fd));
                out.push(Io::Accepted(conn));
            }
        }
        let mut closed = Vec::new();
        for &(conn, fd) in &self.conns {
            for _ in 0..READS_PER_TURN {
                // SAFETY: buf is a valid buffer of its length.
                let n = unsafe {
                    libc::recv(
                        fd,
                        self.buf.as_mut_ptr() as *mut libc::c_void,
                        self.buf.len(),
                        libc::MSG_DONTWAIT,
                    )
                };
                if n > 0 {
                    let n = (n as usize).min(self.buf.len());
                    out.push(Io::Message(
                        conn,
                        self.buf.get(..n).unwrap_or_default().to_vec(),
                    ));
                    continue;
                }
                if n < 0 {
                    match errno().0 {
                        libc::EINTR => continue,
                        libc::EAGAIN => break,
                        _ => {}
                    }
                }
                // 0 is the peer gone (a zero-length record is not a frame)
                closed.push(conn);
                break;
            }
        }
        for conn in closed {
            self.hang_up(conn);
            out.push(Io::Closed(conn));
        }
        out
    }

    fn send(&mut self, conn: Conn, record: &[u8]) -> Result<(), Errno> {
        let Some(&(_, fd)) = self.conns.iter().find(|(c, _)| *c == conn) else {
            return Err(Errno(libc::EBADF));
        };
        loop {
            // SAFETY: record is a valid buffer of its length.
            let n = unsafe {
                libc::send(
                    fd,
                    record.as_ptr() as *const libc::c_void,
                    record.len(),
                    libc::MSG_DONTWAIT | libc::MSG_NOSIGNAL,
                )
            };
            if n == record.len() as isize {
                return Ok(());
            }
            let e = errno();
            if n < 0 && e.0 == libc::EINTR {
                continue;
            }
            return Err(if n < 0 { e } else { Errno(libc::EMSGSIZE) });
        }
    }

    fn hang_up(&mut self, conn: Conn) {
        if let Some(i) = self.conns.iter().position(|(c, _)| *c == conn) {
            let (_, fd) = self.conns.remove(i);
            // SAFETY: fd is ours.
            unsafe { libc::close(fd) };
        }
    }
}

impl Host {
    fn sigtimedwait(&mut self, timeout: Duration) -> Option<i32> {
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
}
