//! The supervisor's side effects outside the job: mounts, netlink, cgroup.

use std::ffi::CString;
use std::fs;
use std::io;
use std::path::Path;
use std::time::Duration;

use crate::netlink;

/// What failed and why, in words fit for the console.
pub type Step<T> = Result<T, String>;

pub(crate) fn last<T>(what: &str) -> Step<T> {
    Err(format!("{what}: {}", io::Error::last_os_error()))
}

pub(crate) fn cstr(s: &str) -> Step<CString> {
    CString::new(s).map_err(|_| "a NUL byte in a path".to_string())
}

pub fn now() -> Duration {
    // SAFETY: ts is a valid out-pointer.
    unsafe {
        let mut ts: libc::timespec = std::mem::zeroed();
        libc::clock_gettime(libc::CLOCK_BOOTTIME, &mut ts);
        Duration::new(ts.tv_sec as u64, ts.tv_nsec as u32)
    }
}

pub fn mount(source: &str, target: &str, kind: &str, flags: libc::c_ulong, data: &str) -> Step<()> {
    let (s, t, k, d) = (cstr(source)?, cstr(target)?, cstr(kind)?, cstr(data)?);
    // SAFETY: four NUL-terminated strings that outlive the call.
    let r = unsafe { libc::mount(s.as_ptr(), t.as_ptr(), k.as_ptr(), flags, d.as_ptr().cast()) };
    if r == 0 {
        Ok(())
    } else {
        last(&format!("mount {target}"))
    }
}

/// If it is one; whatever still uses it keeps it until it ends.
pub fn unmount(target: &str) {
    if let Ok(t) = cstr(target) {
        // SAFETY: a NUL-terminated path.
        unsafe { libc::umount2(t.as_ptr(), libc::MNT_DETACH | libc::UMOUNT_NOFOLLOW) };
    }
}

pub fn is_mounted(target: &str) -> bool {
    fs::read_to_string("/proc/self/mountinfo")
        .is_ok_and(|m| m.lines().any(|l| l.split(' ').nth(4) == Some(target)))
}

pub fn write(path: &str, value: &str) -> Step<()> {
    fs::write(path, value).map_err(|e| format!("{path}: {e}"))
}

pub fn read_number(path: &str) -> i64 {
    fs::read_to_string(path)
        .ok()
        .and_then(|s| s.trim().parse().ok())
        .unwrap_or(0)
}

/// Bytes used and bytes there are of the file system at `path`.
pub fn usage(path: &str) -> Option<(i64, i64)> {
    let p = CString::new(path).ok()?;
    // SAFETY: a NUL-terminated path and a valid out-pointer.
    unsafe {
        let mut v: libc::statvfs = std::mem::zeroed();
        if libc::statvfs(p.as_ptr(), &mut v) != 0 {
            return None;
        }
        let size = v.f_frsize as i64;
        let (all, free) = (v.f_blocks as i64, v.f_bfree as i64);
        Some(((all - free) * size, all * size))
    }
}

// ---- netlink --------------------------------------------------------------

struct Socket(libc::c_int);

impl Drop for Socket {
    fn drop(&mut self) {
        // SAFETY: owned by this guard.
        unsafe { libc::close(self.0) };
    }
}

/// Send `bytes` and wait until each of `acks` has been acknowledged. The first
/// error ends it.
pub fn talk(protocol: libc::c_int, bytes: &[u8], acks: &[u32]) -> Step<()> {
    // SAFETY: plain system calls on a descriptor owned here, with buffers that
    // outlive them.
    unsafe {
        let s = Socket(libc::socket(
            libc::AF_NETLINK,
            libc::SOCK_RAW | libc::SOCK_CLOEXEC,
            protocol,
        ));
        if s.0 < 0 {
            return last("netlink socket");
        }
        let wait = libc::timeval {
            tv_sec: 5,
            tv_usec: 0,
        };
        libc::setsockopt(
            s.0,
            libc::SOL_SOCKET,
            libc::SO_RCVTIMEO,
            (&raw const wait).cast(),
            std::mem::size_of::<libc::timeval>() as libc::socklen_t,
        );
        let mut kernel: libc::sockaddr_nl = std::mem::zeroed();
        kernel.nl_family = libc::AF_NETLINK as libc::sa_family_t;
        let sent = libc::sendto(
            s.0,
            bytes.as_ptr().cast(),
            bytes.len(),
            0,
            (&raw const kernel).cast(),
            std::mem::size_of::<libc::sockaddr_nl>() as libc::socklen_t,
        );
        if sent != bytes.len() as isize {
            return last("netlink send");
        }
        let mut left: Vec<u32> = acks.to_vec();
        let mut buf = vec![0u8; 64 * 1024];
        while !left.is_empty() {
            let n = libc::recv(s.0, buf.as_mut_ptr().cast(), buf.len(), 0);
            if n <= 0 {
                return last("netlink answer");
            }
            for (kind, seq, body) in netlink::messages(&buf[..n as usize]) {
                if kind != netlink::NLMSG_ERROR {
                    continue;
                }
                match netlink::error_code(&body) {
                    0 => left.retain(|s| *s != seq),
                    e => {
                        return Err(format!(
                            "the kernel refused message {seq}: {}",
                            io::Error::from_raw_os_error(e)
                        ))
                    }
                }
            }
        }
        Ok(())
    }
}

pub fn load_rules(rules: &[crate::rules::Rule]) -> Step<()> {
    let (bytes, acks) = netlink::replace_rules(rules);
    talk(libc::NETLINK_NETFILTER, &bytes, &acks).map_err(|e| format!("packet rules: {e}"))
}

/// For a machine told to have none.
pub fn drop_rules() -> Step<()> {
    let (bytes, acks) = netlink::no_rules();
    talk(libc::NETLINK_NETFILTER, &bytes, &acks).map_err(|e| format!("packet rules: {e}"))
}

/// The first network card that is not the loopback: its name and index.
pub fn card() -> Step<(String, u32)> {
    let mut names: Vec<String> = fs::read_dir("/sys/class/net")
        .map_err(|e| format!("/sys/class/net: {e}"))?
        .filter_map(|e| e.ok()?.file_name().into_string().ok())
        .filter(|n| n != "lo")
        .collect();
    names.sort();
    let name = names.first().ok_or("no network card")?.clone();
    let index = read_number(&format!("/sys/class/net/{name}/ifindex"));
    Ok((name, index as u32))
}

pub fn configure_card(index: u32, m: &crate::machine::Machine) -> Step<()> {
    let steps = netlink::configure(index, m.address, m.prefix, m.gateway);
    for (i, message) in steps.iter().enumerate() {
        let what = ["address", "card up", "route"].get(i).unwrap_or(&"network");
        talk(libc::NETLINK_ROUTE, message, &[i as u32 + 1]).map_err(|e| format!("{what}: {e}"))?;
    }
    Ok(())
}

// ---- the machine disk -----------------------------------------------------

/// The one disk that starts with the magic, read whole.
pub fn machine_document() -> Step<Vec<u8>> {
    use std::io::Read;
    let mut disks: Vec<_> = fs::read_dir("/sys/block")
        .map_err(|e| format!("/sys/block: {e}"))?
        .filter_map(|e| e.ok()?.file_name().into_string().ok())
        .collect();
    disks.sort();
    for d in disks {
        let Ok(mut f) = fs::File::open(Path::new("/dev").join(&d)) else {
            continue;
        };
        let mut head = [0u8; 20];
        if f.read_exact(&mut head).is_err() {
            continue;
        }
        if let Some(len) = crate::machine::document_length(&head) {
            let mut document = vec![0u8; len?];
            f.read_exact(&mut document)
                .map_err(|e| format!("the machine disk ({d}): {e}"))?;
            return Ok(document);
        }
    }
    Err("no machine disk: attach one (it holds the address and the secrets)".into())
}
