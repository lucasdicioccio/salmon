//! The job's system call filter, for x86-64. What a server has no use for and
//! what has been the way into kernels: mounts, namespaces, bpf, io_uring,
//! keys, tracing, modules, clocks. Most of it needs a right the job does not
//! have, or is not in this kernel; the filter is the second lock.
//!
//! A list of what is refused, not of what is allowed: the image is meant for
//! programs that are not known here.

/// `struct sock_filter`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(C)]
pub struct Insn {
    pub code: u16,
    pub jt: u8,
    pub jf: u8,
    pub k: u32,
}

const LOAD: u16 = 0x20; // BPF_LD | BPF_W | BPF_ABS
const JEQ: u16 = 0x15; // BPF_JMP | BPF_JEQ | BPF_K
const JGE: u16 = 0x35;
const JSET: u16 = 0x45;
const RET: u16 = 0x06;

pub const ALLOW: u32 = 0x7fff_0000;
pub const KILL: u32 = 0x8000_0000;
/// `SECCOMP_RET_ERRNO` with the error in the low bits.
pub const fn refuse(errno: i32) -> u32 {
    0x0005_0000 | errno as u32
}

const ARCH: u32 = 0xc000_003e; // AUDIT_ARCH_X86_64
const X32: u32 = 0x4000_0000;
/// `CLONE_NEW*`: time, mount, cgroup, uts, ipc, user, pid, net.
const NAMESPACES: u32 = 0x80
    | 0x2_0000
    | 0x200_0000
    | 0x400_0000
    | 0x800_0000
    | 0x1000_0000
    | 0x2000_0000
    | 0x4000_0000;

const CLONE: u32 = 56;
const CLONE3: u32 = 435;
const SOCKET: u32 = 41;

/// Refused with `EPERM`, whatever the arguments.
pub const REFUSED: &[(&str, u32)] = &[
    ("ptrace", 101),
    ("syslog", 103),
    ("mknod", 133),
    ("personality", 135),
    ("vhangup", 153),
    ("modify_ldt", 154),
    ("pivot_root", 155),
    ("adjtimex", 159),
    ("chroot", 161),
    ("acct", 163),
    ("settimeofday", 164),
    ("mount", 165),
    ("umount2", 166),
    ("swapon", 167),
    ("swapoff", 168),
    ("reboot", 169),
    ("sethostname", 170),
    ("setdomainname", 171),
    ("iopl", 172),
    ("ioperm", 173),
    ("init_module", 175),
    ("delete_module", 176),
    ("quotactl", 179),
    ("clock_settime", 227),
    ("kexec_load", 246),
    ("add_key", 248),
    ("request_key", 249),
    ("keyctl", 250),
    ("mknodat", 259),
    ("unshare", 272),
    ("vmsplice", 278),
    ("perf_event_open", 298),
    ("name_to_handle_at", 303),
    ("open_by_handle_at", 304),
    ("clock_adjtime", 305),
    ("setns", 308),
    ("process_vm_readv", 310),
    ("process_vm_writev", 311),
    ("kcmp", 312),
    ("finit_module", 313),
    ("kexec_file_load", 320),
    ("bpf", 321),
    ("userfaultfd", 323),
    ("io_uring_setup", 425),
    ("io_uring_enter", 426),
    ("io_uring_register", 427),
    ("open_tree", 428),
    ("move_mount", 429),
    ("fsopen", 430),
    ("fsconfig", 431),
    ("fsmount", 432),
    ("fspick", 433),
    ("pidfd_getfd", 438),
    ("process_madvise", 440),
    ("mount_setattr", 442),
    ("quotactl_fd", 443),
    ("open_tree_attr", 467),
];

pub fn program() -> Vec<Insn> {
    let i = |code, jt, jf, k| Insn { code, jt, jf, k };
    let mut p = vec![
        i(LOAD, 0, 0, 4), // the architecture
        i(JEQ, 1, 0, ARCH),
        i(RET, 0, 0, KILL),
        i(LOAD, 0, 0, 0), // the call's number
        i(JGE, 0, 1, X32),
        i(RET, 0, 0, KILL),
    ];
    for (_, nr) in REFUSED {
        p.push(i(JEQ, 0, 1, *nr));
        p.push(i(RET, 0, 0, refuse(libc::EPERM)));
    }
    p.extend([
        // its flags are behind a pointer, where a filter cannot look; with
        // this answer every libc falls back to clone
        i(JEQ, 0, 1, CLONE3),
        i(RET, 0, 0, refuse(libc::ENOSYS)),
        i(JEQ, 0, 4, CLONE),
        i(LOAD, 0, 0, 16), // its flags
        i(JSET, 0, 1, NAMESPACES),
        i(RET, 0, 0, refuse(libc::EPERM)),
        i(RET, 0, 0, ALLOW),
        i(JEQ, 0, 5, SOCKET),
        i(LOAD, 0, 0, 16), // the family: unix or IPv4
        i(JEQ, 1, 0, libc::AF_UNIX as u32),
        i(JEQ, 0, 1, libc::AF_INET as u32),
        i(RET, 0, 0, ALLOW),
        i(RET, 0, 0, refuse(libc::EAFNOSUPPORT)),
        i(RET, 0, 0, ALLOW),
    ]);
    p
}

/// What the kernel would answer, for the tests: the few instructions
/// [`program`] uses, over (number, architecture, low halves of the arguments).
pub fn run(p: &[Insn], nr: u32, arch: u32, args: [u32; 6]) -> Option<u32> {
    let (mut pc, mut a) = (0usize, 0u32);
    loop {
        let x = p.get(pc)?;
        pc += 1;
        let jump = |yes: bool| usize::from(if yes { x.jt } else { x.jf });
        match x.code {
            LOAD => {
                a = match x.k {
                    0 => nr,
                    4 => arch,
                    k if k >= 16 && (k - 16) % 8 == 0 => *args.get((k as usize - 16) / 8)?,
                    _ => return None,
                }
            }
            JEQ => pc += jump(a == x.k),
            JGE => pc += jump(a >= x.k),
            JSET => pc += jump(a & x.k != 0),
            RET => return Some(x.k),
            _ => return None,
        }
    }
}
