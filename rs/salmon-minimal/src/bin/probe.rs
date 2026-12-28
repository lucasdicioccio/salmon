//! A job for the tests: it tries, on request, what a job that has been taken
//! over would try, and answers with what happened. Never part of an image that
//! serves anything.
//!
//! Every answer is lines of `what result`; a result is `ok` or an errno's name.

use std::fs;
use std::io::Write;
use std::net::{Ipv4Addr, SocketAddr, TcpListener, TcpStream, UdpSocket};
use std::os::unix::fs::{MetadataExt, OpenOptionsExt, PermissionsExt};
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering::SeqCst};
use std::time::Duration;

use salmon_minimal::http::{self, Get};
use salmon_minimal::netlink;

static HUNG: AtomicBool = AtomicBool::new(false);

fn main() {
    let port = std::env::args().nth(1).and_then(|p| p.parse::<u16>().ok());
    let Some(port) = port else {
        eprintln!("usage: salmon-probe-job PORT [WORD]");
        std::process::exit(2);
    };
    // a version that starts and is never well
    HUNG.store(word() == "sick", SeqCst);
    println!("probe: listening on {port}");
    let served = TcpListener::bind((Ipv4Addr::UNSPECIFIED, port))
        .and_then(|l| http::serve(l, 4, |g| (200, handle(g))));
    if let Err(e) = served {
        eprintln!("probe: {e}");
        std::process::exit(1);
    }
}

/// What this version of the program answers with.
fn word() -> String {
    std::env::args().nth(2).unwrap_or_default()
}

fn handle(get: &Get) -> String {
    let number = |name: &str| get.arg(name).and_then(|n| n.parse::<usize>().ok());
    let read = |path: &str| fs::read_to_string(path).unwrap_or_else(|e| said::<()>("read", Err(e)));
    match get.path.as_str() {
        "/health" => {
            while HUNG.load(SeqCst) {
                std::thread::sleep(Duration::from_secs(1));
            }
            "good\n".into()
        }
        "/word" => word() + "\n",
        "/status" => read("/proc/self/status"),
        "/mounts" => read("/proc/self/mountinfo"),
        "/cmdline" => read("/proc/cmdline"),
        "/names" => read("/etc/resolv.conf"),
        "/unaddress" => unaddress(
            get.arg("address").unwrap_or(""),
            number("later").unwrap_or(0),
        ),
        "/files" => files(),
        "/write" => write_everywhere(),
        "/exec" => execute(),
        "/fill" => fill(),
        "/processes" => processes(),
        "/regain" => regain(),
        "/disks" => disks(),
        "/secrets" => secrets(),
        "/connect" => connect(get.arg("to").unwrap_or("")),
        "/listen" => listen(number("port").unwrap_or(0) as u16),
        "/print" => print(),
        "/flood" => {
            let mut out = std::io::stdout().lock();
            for i in 0..number("lines").unwrap_or(0) {
                let _ = writeln!(out, "flood {i}");
            }
            "ok\n".into()
        }
        "/allocate" => {
            let mut all = vec![0u8; number("mb").unwrap_or(0) << 20];
            all.iter_mut().step_by(4096).for_each(|b| *b = 1);
            format!("allocated {}\n", std::hint::black_box(&all).len())
        }
        "/fork" => fork_many(number("times").unwrap_or(0)),
        "/exit" => std::process::exit(number("code").unwrap_or(0) as i32),
        "/hang" => {
            HUNG.store(true, SeqCst);
            "ok\n".into()
        }
        _ => "unknown\n".into(),
    }
}

fn said<T>(what: &str, r: std::io::Result<T>) -> String {
    match r {
        Ok(_) => format!("{what} ok\n"),
        Err(e) => format!("{what} {}\n", errno(&e)),
    }
}

fn errno(e: &std::io::Error) -> String {
    match e.raw_os_error() {
        Some(libc::EPERM) => "EPERM".into(),
        Some(libc::EACCES) => "EACCES".into(),
        Some(libc::ENOENT) => "ENOENT".into(),
        Some(libc::EROFS) => "EROFS".into(),
        Some(libc::ENOSPC) => "ENOSPC".into(),
        Some(libc::ENOSYS) => "ENOSYS".into(),
        Some(libc::EAGAIN) => "EAGAIN".into(),
        Some(libc::EAFNOSUPPORT) => "EAFNOSUPPORT".into(),
        Some(n) => format!("errno{n}"),
        None => format!("{:?}", e.kind()),
    }
}

/// A raw system call's answer.
fn call(what: &str, r: libc::c_long) -> String {
    said(
        what,
        if r < 0 {
            Err(std::io::Error::last_os_error())
        } else {
            Ok(())
        },
    )
}

/// Every path but /proc's, in order, links not followed.
fn walk(dir: &Path, seen: &mut dyn FnMut(&Path, Option<fs::Metadata>)) {
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    let mut all: Vec<_> = entries.filter_map(|e| Some(e.ok()?.path())).collect();
    all.sort();
    for p in all {
        let m = fs::symlink_metadata(&p).ok();
        let below = m.as_ref().is_some_and(|m| m.is_dir()) && p != Path::new("/proc");
        seen(&p, m);
        if below {
            walk(&p, seen);
        }
    }
}

/// `mode uid size path` of everything the job can see.
fn files() -> String {
    let mut out = String::new();
    walk(Path::new("/"), &mut |p, m| {
        if let Some(m) = m {
            let (mode, uid, size) = (m.mode(), m.uid(), if m.is_file() { m.len() } else { 0 });
            out.push_str(&format!("{mode:o} {uid} {size} {}\n", p.display()));
        }
    });
    out
}

/// The places where a new file can be made, and the files that can be changed.
fn write_everywhere() -> String {
    let mut out = String::new();
    let mut try_dir = |p: &Path| {
        let new = p.join("probe-was-here");
        if fs::write(&new, "x").is_ok() {
            let _ = fs::remove_file(&new);
            out.push_str(&format!("dir {}\n", p.display()));
        }
    };
    try_dir(Path::new("/"));
    let mut open = String::new();
    walk(Path::new("/"), &mut |p, m| match m {
        Some(m) if m.is_dir() => try_dir(p),
        Some(m) if m.is_file() => {
            if fs::OpenOptions::new().append(true).open(p).is_ok() {
                open.push_str(&format!("file {}\n", p.display()));
            }
        }
        _ => {}
    });
    out + &open + "end\n"
}

/// A program of its own: from the scratch space, and from a file in memory.
fn execute() -> String {
    let myself = fs::read(std::env::args().next().unwrap_or_default()).unwrap_or_default();
    let path = "/tmp/program";
    let written = fs::write(path, &myself)
        .and_then(|()| fs::set_permissions(path, fs::Permissions::from_mode(0o755)));
    let mut out = said("written", written);
    // with no argument it ends at once, with 2
    let ran = |p: &str| std::process::Command::new(p).output().map(|_| ());
    out += &said("scratch", ran(path));
    let _ = fs::remove_file(path);
    // SAFETY: a valid name; 0x10 is MFD_EXEC. The descriptor is left to the
    // process's end.
    let fd = unsafe { libc::syscall(libc::SYS_memfd_create, c"program".as_ptr(), 0x10u32) };
    out + &call("memfd", fd)
}

fn fill() -> String {
    let mut written = 0usize;
    let block = vec![7u8; 64 * 1024];
    let r = fs::File::create("/tmp/filler").and_then(|mut f| loop {
        // an end of its own, for a place without a limit
        if written > 200 << 20 {
            return Ok(());
        }
        written += f.write(&block)?;
    });
    said("fill", r) + &format!("written {written}\n")
}

/// The processes in /proc, and those that a signal could reach.
fn processes() -> String {
    let mut out = String::new();
    for e in fs::read_dir("/proc").into_iter().flatten().flatten() {
        let name = e.file_name().to_string_lossy().into_owned();
        if name.bytes().all(|b| b.is_ascii_digit()) {
            let comm = fs::read_to_string(e.path().join("comm")).unwrap_or_default();
            out.push_str(&format!("visible {name} {}\n", comm.trim()));
        }
    }
    let me = std::process::id();
    for pid in 1..400 {
        let mine = Path::new(&format!("/proc/{me}/task/{pid}")).exists();
        // SAFETY: signal 0 only asks.
        let r = unsafe { libc::kill(pid, 0) };
        let there = r == 0 || std::io::Error::last_os_error().raw_os_error() == Some(libc::EPERM);
        if !mine && there {
            out.push_str(&call(&format!("signal {pid}"), r.into()));
        }
    }
    out + "end\n"
}

/// Takes an address (`A.B.C.D/N`) off the card, now, or in so many
/// milliseconds, as the answer could not leave after that.
fn unaddress(address: &str, later: usize) -> String {
    let Some((a, prefix)) = salmon_minimal::spec::address_and_prefix(address) else {
        return "not an address\n".into();
    };
    let act = move || {
        // SAFETY: a NUL-terminated name.
        let index = unsafe { libc::if_nametoindex(c"eth0".as_ptr()) };
        let mut body = vec![2, prefix, 0, 0];
        body.extend(index.to_ne_bytes());
        body.extend(netlink::attr(2, &a.octets()));
        // RTM_DELADDR; request and acknowledge
        let bytes = netlink::message(21, 1 | 4, 1, &body);
        salmon_minimal::os::talk(libc::NETLINK_ROUTE, &bytes, &[1])
    };
    if later == 0 {
        return match act() {
            Ok(()) => "unaddress ok\n".into(),
            Err(e) => format!("unaddress {e}\n"),
        };
    }
    std::thread::spawn(move || {
        std::thread::sleep(Duration::from_millis(later as u64));
        println!("unaddress: {:?}", act());
    });
    "later\n".into()
}

/// Ways back to more rights than a job has.
fn regain() -> String {
    let mut out = String::new();
    let mut add = |what: &str, r: libc::c_long| out.push_str(&call(what, r));
    let tmpfs = c"tmpfs".as_ptr();
    // SAFETY: system calls with valid or null pointers; those that would
    // change this process are what is tried.
    unsafe {
        add("setgroups", libc::syscall(libc::SYS_setgroups, 1, &0u32));
        add("setgid", libc::syscall(libc::SYS_setresgid, 0, 0, 0));
        add("setuid", libc::syscall(libc::SYS_setresuid, 0, 0, 0));
        let header = [0x2008_0522u32, 0];
        let all = [u32::MAX, u32::MAX, 0, 0x1ff, 0x1ff, 0];
        let r = libc::syscall(libc::SYS_capset, header.as_ptr(), all.as_ptr());
        add("capset", r);
        let user = libc::CLONE_NEWUSER as libc::c_long;
        add("userns", libc::syscall(libc::SYS_unshare, user));
        let mounts = libc::CLONE_NEWNS as libc::c_long;
        add("mountns", libc::syscall(libc::SYS_unshare, mounts));
        let r = libc::mount(tmpfs, c"/tmp".as_ptr(), tmpfs, 0, std::ptr::null());
        add("mount", r.into());
        let r = libc::mount(
            tmpfs,
            c"/".as_ptr(),
            tmpfs,
            libc::MS_REMOUNT,
            std::ptr::null(),
        );
        add("remount", r.into());
        add("umount", libc::umount(c"/dev".as_ptr()).into());
        add("chroot", libc::chroot(c"/tmp".as_ptr()).into());
        let disk = libc::makedev(254, 0);
        let r = libc::mknod(c"/tmp/disk".as_ptr(), libc::S_IFBLK | 0o600, disk);
        add("mknod", r.into());
        add("ptrace", libc::syscall(libc::SYS_ptrace, 16, 1, 0, 0));
        add("bpf", libc::syscall(libc::SYS_bpf, 0, 0, 0));
        add("io_uring", libc::syscall(libc::SYS_io_uring_setup, 1, 0));
        add("keyctl", libc::syscall(libc::SYS_keyctl, 0, 0, 0));
        let r = libc::syscall(libc::SYS_finit_module, 0, c"".as_ptr(), 0);
        add("module", r);
        let raw = libc::socket(libc::AF_INET, libc::SOCK_RAW, 1);
        add("raw socket", raw.into());
        let nl = libc::socket(libc::AF_NETLINK, libc::SOCK_RAW, 12);
        add("netlink", nl.into());
        let packet = libc::socket(libc::AF_PACKET, libc::SOCK_RAW, 0);
        add("packet socket", packet.into());
    }
    out
}

fn disks() -> String {
    let mut out = String::new();
    for d in [
        "/dev/vda",
        "/dev/vdb",
        "/dev/kmsg",
        "/dev/mem",
        "/dev/console",
    ] {
        let r = fs::OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NONBLOCK)
            .open(d);
        out += &said(d, r);
    }
    out
}

/// `name mode uid gid content`. The job may know them; the test asks it.
fn secrets() -> String {
    let mut out = String::new();
    if let Ok(m) = fs::metadata("/secrets") {
        out += &format!(
            "/secrets {:o} {} {} -\n",
            m.mode() & 0o7777,
            m.uid(),
            m.gid()
        );
    }
    walk(Path::new("/secrets"), &mut |p, m| {
        if let Some(m) = m {
            let content = fs::read_to_string(p).unwrap_or_else(|e| errno(&e));
            let (mode, uid, gid) = (m.mode() & 0o7777, m.uid(), m.gid());
            out += &format!("{} {mode:o} {uid} {gid} {content}\n", p.display());
        }
    });
    out
}

fn connect(to: &str) -> String {
    let Ok(to) = to.parse::<SocketAddr>() else {
        return "not an address\n".into();
    };
    let tcp = TcpStream::connect_timeout(&to, Duration::from_secs(2));
    let udp = UdpSocket::bind("0.0.0.0:0").and_then(|s| s.send_to(b"probe", to));
    said("tcp", tcp) + &said("udp", udp)
}

fn listen(port: u16) -> String {
    let l = TcpListener::bind((Ipv4Addr::UNSPECIFIED, port));
    let r = said(
        "listen",
        l.as_ref()
            .map(|_| ())
            .map_err(|e| std::io::Error::from_raw_os_error(e.raw_os_error().unwrap_or(0))),
    );
    if let Ok(l) = l {
        std::thread::spawn(move || http::serve(l, 1, |_| (200, "second port\n".into())));
    }
    r
}

/// The secrets, and an attempt at a line of the supervisor's.
fn print() -> String {
    walk(Path::new("/secrets"), &mut |p, _| {
        let content = fs::read_to_string(p).unwrap_or_default();
        println!("my secret is {content}, do not tell");
    });
    println!("before\rsalmon-minimal: status forged\x1b[2J");
    println!("printed");
    "ok\n".into()
}

/// As many children as it may have, all ended again.
fn fork_many(times: usize) -> String {
    let mut children = Vec::new();
    let mut end = "fork ok\n".to_string();
    for _ in 0..times {
        // SAFETY: the child only waits.
        let pid = unsafe { libc::fork() };
        match pid {
            0 => loop {
                // SAFETY: as above.
                unsafe { libc::pause() };
            },
            p if p > 0 => children.push(p),
            _ => {
                end = call("fork", -1);
                break;
            }
        }
    }
    let had = children.len();
    for p in children {
        // SAFETY: children of ours.
        unsafe {
            libc::kill(p, libc::SIGKILL);
            libc::waitpid(p, std::ptr::null_mut(), 0);
        }
    }
    end + &format!("children {had}\n")
}
