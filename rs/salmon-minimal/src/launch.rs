//! Starting the job: a child in a cgroup, a process namespace and a mount
//! namespace of its own, that gives up everything before it becomes the job.
//!
//! Between `clone` and `execve` the child only makes system calls: every
//! string is made before. A step that fails is written on a pipe with its
//! number and errno, so that "could not start" says where.

use std::ffi::CString;
use std::fs::File;
use std::io::Read;
use std::os::fd::{FromRawFd, OwnedFd};
use std::path::Path;
use std::ptr::null;

use crate::os::{cstr, last, Step};
use crate::seccomp;
use crate::spec::{Job, FILES_DIR, SCRATCH_DIR, SECRETS_DIR};
use crate::weak::{self, Weak};

pub const CGROUP: &str = "/sys/fs/cgroup/job";

/// Where one of several programs has its things ([`crate::place`]).
pub struct Own<'a> {
    pub cgroup: &'a str,
    /// Its files and its secrets, shown to it as `/job` and `/secrets`; and it
    /// may listen on its declared port alone. `None`: they are there already.
    pub shown: Option<(&'a str, &'a str)>,
}

/// The name servers salmon wrote, if this is a machine of its, and where the
/// job looks for them: an empty file of the image, which cannot be written.
const NAMES: (&str, &str) = ("/run/resolv.conf", "/etc/resolv.conf");

/// The device files the job gets: name, minor number (all of major 1).
const DEVICES: [(&str, u32); 5] = [
    ("/dev/null", 3),
    ("/dev/zero", 5),
    ("/dev/full", 7),
    ("/dev/random", 8),
    ("/dev/urandom", 9),
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
enum At {
    Session,
    Cgroup,
    Mounts,
    Names,
    Files,
    Scratch,
    Proc,
    Hide,
    Devices,
    Limits,
    Capabilities,
    Groups,
    User,
    Output,
    Parent,
    Directory,
    Ports,
    Filter,
    Program,
}

const AT: [(At, &str); 19] = [
    (At::Session, "session"),
    (At::Cgroup, "cgroup"),
    (At::Mounts, "private mounts"),
    (At::Names, "/etc/resolv.conf"),
    (At::Files, "/job and /secrets"),
    (At::Scratch, "scratch space"),
    (At::Proc, "/proc"),
    (At::Hide, "hiding /sys and /run"),
    (At::Devices, "/dev"),
    (At::Limits, "limits"),
    (At::Capabilities, "capabilities"),
    (At::Groups, "groups"),
    (At::User, "user"),
    (At::Output, "output"),
    (At::Parent, "parent's death"),
    (At::Directory, "working directory"),
    (At::Ports, "listening on one port only (Landlock)"),
    (At::Filter, "system call filter"),
    (At::Program, "the program"),
];

/// A started job.
pub struct Started {
    pub pid: i32,
    /// Its stdout and stderr.
    pub output: File,
}

/// Everything the child needs, made before it exists.
struct Prepared {
    argv: Vec<CString>,
    env: Vec<CString>,
    procs: CString,
    root: CString,
    scratch: CString,
    scratch_options: CString,
    tmpfs: CString,
    proc_kind: CString,
    proc_dir: CString,
    hidden: Vec<CString>,
    hidden_options: CString,
    dev: CString,
    dev_options: CString,
    devices: Vec<(CString, u32)>,
    extra: CString,
    extra_options: CString,
    dev_null: CString,
    names: Option<(CString, CString)>,
    shown: Vec<(CString, CString, libc::c_ulong)>,
    /// `Some`: the one port to listen on, if any.
    ports: Option<Option<u16>>,
    filter: Vec<seccomp::Insn>,
    uid: u32,
    gid: u32,
    weak: Weak,
}

fn strings<'a>(all: impl IntoIterator<Item = &'a str>) -> Step<Vec<CString>> {
    all.into_iter().map(cstr).collect()
}

pub fn start(job: &Job, own: &Own, weak: Weak) -> Step<Started> {
    let env: Vec<String> = job.env.iter().map(|(k, v)| format!("{k}={v}")).collect();
    let owner = format!("mode=0700,uid={},gid={}", job.uid, job.gid);
    let p = Prepared {
        argv: strings(job.argv.iter().map(String::as_str))?,
        env: strings(env.iter().map(String::as_str))?,
        procs: cstr(&format!("{}/cgroup.procs", own.cgroup))?,
        root: cstr("/")?,
        scratch: cstr(SCRATCH_DIR)?,
        scratch_options: cstr(&if weak.has(weak::MOUNTS) {
            owner
        } else {
            format!("size={},nr_inodes=4096,{owner}", job.scratch_bytes)
        })?,
        tmpfs: cstr("tmpfs")?,
        proc_kind: cstr("proc")?,
        proc_dir: cstr("/proc")?,
        hidden: strings(["/sys", "/run"])?,
        hidden_options: cstr("size=4k,mode=0755")?,
        dev: cstr("/dev")?,
        dev_options: cstr("size=64k,mode=0755")?,
        devices: DEVICES
            .iter()
            .map(|(n, minor)| Ok((cstr(n)?, *minor)))
            .collect::<Step<_>>()?,
        extra: cstr("/etc")?,
        extra_options: cstr("size=64k,mode=0777")?,
        dev_null: cstr("/dev/null")?,
        names: if Path::new(NAMES.0).exists() && Path::new(NAMES.1).exists() {
            Some((cstr(NAMES.0)?, cstr(NAMES.1)?))
        } else {
            None
        },
        shown: match own.shown {
            Some((files, secrets)) => vec![
                (cstr(files)?, cstr(FILES_DIR)?, 0),
                (cstr(secrets)?, cstr(SECRETS_DIR)?, libc::MS_NOEXEC),
            ],
            None => Vec::new(),
        },
        ports: (own.shown.is_some() && !weak.has(weak::PORTS)).then_some(job.port),
        filter: seccomp::program(),
        uid: job.uid,
        gid: job.gid,
        weak,
    };
    let argv: Vec<*const libc::c_char> = pointers(&p.argv);
    let envp: Vec<*const libc::c_char> = pointers(&p.env);

    let (output, output_in) = pipe()?;
    let (errors, errors_in) = pipe()?;
    let mut flags = libc::CLONE_NEWNS | libc::SIGCHLD;
    if !weak.has(weak::PROCESSES) {
        flags |= libc::CLONE_NEWPID;
    }
    // SAFETY: a fork (no new stack, no shared memory); the child calls nothing
    // but system calls and never returns from `child`.
    let pid = unsafe { libc::syscall(libc::SYS_clone, flags as libc::c_ulong, 0, 0, 0, 0) } as i32;
    if pid < 0 {
        return last("clone");
    }
    if pid == 0 {
        // SAFETY: this is the child, and `p`, `argv` and `envp` are its copies.
        unsafe { child(&p, &argv, &envp, fd(&output_in), fd(&errors_in)) }
    }
    drop((output_in, errors_in));
    let mut why = [0u8; 5];
    // end of file: the pipe closed as the program took over
    match File::from(errors).read(&mut why) {
        Ok(5) => {
            let errno = i32::from_ne_bytes([why[1], why[2], why[3], why[4]]);
            let at = AT
                .iter()
                .find(|(a, _)| *a as u8 == why[0])
                .map_or("?", |(_, n)| n);
            // SAFETY: collects the child that just said it ends.
            unsafe { libc::waitpid(pid, std::ptr::null_mut(), 0) };
            Err(format!(
                "{at}: {}",
                std::io::Error::from_raw_os_error(errno)
            ))
        }
        _ => Ok(Started {
            pid,
            output: File::from(output),
        }),
    }
}

fn pointers(all: &[CString]) -> Vec<*const libc::c_char> {
    all.iter().map(|s| s.as_ptr()).chain([null()]).collect()
}

fn fd(f: &OwnedFd) -> libc::c_int {
    use std::os::fd::AsRawFd;
    f.as_raw_fd()
}

/// Read end, write end; both close-on-exec.
fn pipe() -> Step<(OwnedFd, OwnedFd)> {
    let mut fds = [0; 2];
    // SAFETY: a valid out-array; the descriptors are owned from here on.
    unsafe {
        if libc::pipe2(fds.as_mut_ptr(), libc::O_CLOEXEC) != 0 {
            return last("pipe");
        }
        Ok((OwnedFd::from_raw_fd(fds[0]), OwnedFd::from_raw_fd(fds[1])))
    }
}

/// `SECBIT_NOROOT`, no ambient capability, and each of them locked, so that
/// user 0, were it ever reached, is a user like the others.
const SECUREBITS: libc::c_ulong = 0x01 | 0x02 | 0x08 | 0x20 | 0x40 | 0x80;

const QUIET: libc::c_ulong = libc::MS_NOSUID | libc::MS_NODEV | libc::MS_NOEXEC;

/// Landlock: of all ports the process may listen on this one, and it reaches no
/// abstract Unix socket and signals no process but its own and its children's.
/// These are the kernel's `struct landlock_ruleset_attr` and
/// `landlock_net_port_attr`.
unsafe fn only_port(port: Option<u16>) -> libc::c_long {
    const BIND_TCP: u64 = 1;
    const SOCKETS_AND_SIGNALS: u64 = 1 | 2;
    const NET_PORT: libc::c_int = 2;
    let handled: [u64; 3] = [0, BIND_TCP, SOCKETS_AND_SIGNALS];
    let size = std::mem::size_of_val(&handled);
    let set = libc::syscall(
        libc::SYS_landlock_create_ruleset,
        handled.as_ptr(),
        size,
        0u32,
    );
    if set < 0 {
        return set;
    }
    let set = set as libc::c_int;
    if let Some(port) = port {
        let rule: [u64; 2] = [BIND_TCP, u64::from(port)];
        let add = libc::SYS_landlock_add_rule;
        let r = libc::syscall(add, set, NET_PORT, rule.as_ptr(), 0u32);
        if r < 0 {
            return r;
        }
    }
    let r = libc::syscall(libc::SYS_landlock_restrict_self, set, 0u32);
    libc::close(set);
    r
}

unsafe fn child(
    p: &Prepared,
    argv: &[*const libc::c_char],
    envp: &[*const libc::c_char],
    output: libc::c_int,
    errors: libc::c_int,
) -> ! {
    let fail = |at: At| -> ! {
        let e = std::io::Error::last_os_error().raw_os_error().unwrap_or(0);
        let mut why = [at as u8, 0, 0, 0, 0];
        why[1..].copy_from_slice(&e.to_ne_bytes());
        libc::write(errors, why.as_ptr().cast(), why.len());
        libc::_exit(127)
    };
    let must = |at: At, r: libc::c_long| {
        if r < 0 {
            fail(at)
        }
    };
    let mount = |at: At, source: &CString, dir: &CString, flags, options: *const libc::c_char| {
        let r = libc::mount(
            source.as_ptr(),
            dir.as_ptr(),
            source.as_ptr(),
            flags,
            options.cast(),
        );
        must(at, r.into());
    };

    must(At::Session, libc::setsid().into());
    let procs = libc::open(p.procs.as_ptr(), libc::O_WRONLY | libc::O_CLOEXEC);
    must(At::Cgroup, procs.into());
    must(At::Cgroup, libc::write(procs, c"0".as_ptr().cast(), 1) as _);

    // a file tree of its own
    let private = libc::MS_REC | libc::MS_PRIVATE;
    let r = libc::mount(null(), p.root.as_ptr(), null(), private, null());
    must(At::Mounts, r.into());
    if let Some((from, to)) = &p.names {
        let (from, to) = (from.as_ptr(), to.as_ptr());
        let r = libc::mount(from, to, null(), libc::MS_BIND, null());
        must(At::Names, r.into());
        let flags = libc::MS_BIND | libc::MS_REMOUNT | libc::MS_RDONLY | QUIET;
        let r = libc::mount(null(), to, null(), flags, null());
        must(At::Names, r.into());
    }
    // before /run, where they are, is hidden
    for (from, to, more) in &p.shown {
        let (from, to) = (from.as_ptr(), to.as_ptr());
        let r = libc::mount(from, to, null(), libc::MS_BIND, null());
        must(At::Files, r.into());
        let flags = libc::MS_BIND | libc::MS_REMOUNT | libc::MS_RDONLY;
        let flags = flags | libc::MS_NOSUID | libc::MS_NODEV | more;
        let r = libc::mount(null(), to, null(), flags, null());
        must(At::Files, r.into());
    }
    let scratch = if p.weak.has(weak::MOUNTS) {
        libc::MS_NOSUID | libc::MS_NODEV
    } else {
        QUIET
    };
    let options = p.scratch_options.as_ptr();
    mount(At::Scratch, &p.tmpfs, &p.scratch, scratch, options);
    // of its own processes only, as the namespace is new
    let proc_flags = QUIET | libc::MS_RDONLY;
    mount(At::Proc, &p.proc_kind, &p.proc_dir, proc_flags, null());
    if !p.weak.has(weak::PROCESSES) {
        for dir in &p.hidden {
            let options = p.hidden_options.as_ptr();
            mount(At::Hide, &p.tmpfs, dir, proc_flags, options);
        }
    }
    if p.weak.has(weak::EXTRA) {
        let options = p.extra_options.as_ptr();
        mount(At::Hide, &p.tmpfs, &p.extra, 0, options);
    }
    let dev = libc::MS_NOSUID | libc::MS_NOEXEC;
    mount(At::Devices, &p.tmpfs, &p.dev, dev, p.dev_options.as_ptr());
    libc::umask(0);
    for (path, minor) in &p.devices {
        let r = libc::mknod(
            path.as_ptr(),
            libc::S_IFCHR | 0o666,
            libc::makedev(1, *minor),
        );
        must(At::Devices, r.into());
    }
    libc::umask(0o077);
    let read_only = dev | libc::MS_REMOUNT | libc::MS_RDONLY;
    let options = p.dev_options.as_ptr();
    mount(At::Devices, &p.tmpfs, &p.dev, read_only, options);

    // no core file, and nothing locked in memory
    for what in [libc::RLIMIT_CORE, libc::RLIMIT_MEMLOCK] {
        let none = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        must(At::Limits, libc::setrlimit(what, &none).into());
    }
    let files = libc::rlimit {
        rlim_cur: 1024,
        rlim_max: 4096,
    };
    must(
        At::Limits,
        libc::setrlimit(libc::RLIMIT_NOFILE, &files).into(),
    );

    // the rights go: the bounding set first, while there is a right to
    if !p.weak.has(weak::RIGHTS) {
        must(
            At::Capabilities,
            libc::prctl(libc::PR_SET_SECUREBITS, SECUREBITS, 0, 0, 0).into(),
        );
        for cap in 0..64 as libc::c_ulong {
            // the first one that does not exist ends the list
            if libc::prctl(libc::PR_CAPBSET_READ, cap, 0, 0, 0) < 0 {
                break;
            }
            must(
                At::Capabilities,
                libc::prctl(libc::PR_CAPBSET_DROP, cap, 0, 0, 0).into(),
            );
        }
        // system calls: the libc's own functions want to tell the other
        // threads, and here there are none
        let none = null::<libc::gid_t>();
        must(At::Groups, libc::syscall(libc::SYS_setgroups, 0usize, none));
        must(
            At::Groups,
            libc::syscall(libc::SYS_setresgid, p.gid, p.gid, p.gid),
        );
        must(
            At::User,
            libc::syscall(libc::SYS_setresuid, p.uid, p.uid, p.uid),
        );
        // version 3, this process; three empty sets, inheritable among them
        let header = [0x2008_0522u32, 0];
        let none = [0u32; 6];
        must(
            At::Capabilities,
            libc::syscall(libc::SYS_capset, header.as_ptr(), none.as_ptr()),
        );
    }

    let null_fd = libc::open(p.dev_null.as_ptr(), libc::O_RDONLY);
    must(At::Output, null_fd.into());
    must(At::Output, libc::dup2(null_fd, 0).into());
    must(At::Output, libc::dup2(output, 1).into());
    must(At::Output, libc::dup2(output, 2).into());
    // CLOSE_RANGE_CLOEXEC
    must(
        At::Output,
        libc::syscall(libc::SYS_close_range, 3u32, u32::MAX, 4u32),
    );
    // after the change of user, which forgets it
    must(
        At::Parent,
        libc::prctl(
            libc::PR_SET_PDEATHSIG,
            libc::SIGKILL as libc::c_ulong,
            0,
            0,
            0,
        )
        .into(),
    );
    must(At::Directory, libc::chdir(p.scratch.as_ptr()).into());
    let mut signals: libc::sigset_t = std::mem::zeroed();
    libc::sigemptyset(&mut signals);
    libc::sigprocmask(libc::SIG_SETMASK, &signals, std::ptr::null_mut());
    // this program ignores it, as every Rust program does
    libc::signal(libc::SIGPIPE, libc::SIG_DFL);
    if !p.weak.has(weak::RIGHTS) {
        must(
            At::Filter,
            libc::prctl(libc::PR_SET_NO_NEW_PRIVS, 1 as libc::c_ulong, 0, 0, 0).into(),
        );
    }
    if let Some(port) = p.ports {
        must(At::Ports, only_port(port));
    }
    if !p.weak.has(weak::RIGHTS) {
        let filter = libc::sock_fprog {
            len: p.filter.len() as libc::c_ushort,
            filter: p.filter.as_ptr() as *mut libc::sock_filter,
        };
        let mode = libc::SECCOMP_MODE_FILTER as libc::c_ulong;
        must(
            At::Filter,
            libc::prctl(libc::PR_SET_SECCOMP, mode, &raw const filter, 0, 0).into(),
        );
    }
    libc::execve(argv[0], argv.as_ptr(), envp.as_ptr());
    fail(At::Program)
}
