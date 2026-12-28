//! What a test can ask the supervisor to leave out, with the `weaken` feature.
//! Without the feature [`Weak`] is always empty and nothing can fill it.

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Weak(u32);

/// `/run` and `/dev` stay as PID 1 mounted them, and the job's scratch space
/// has no size limit and may hold programs.
pub const MOUNTS: Weak = Weak(1);
/// The job keeps root, its capabilities, and no filter.
pub const RIGHTS: Weak = Weak(1 << 1);
/// The job sees every process.
pub const PROCESSES: Weak = Weak(1 << 2);
/// No packet rules.
pub const RULES: Weak = Weak(1 << 3);
/// The secrets are readable by everybody.
pub const SECRETS: Weak = Weak(1 << 4);
/// The job's output goes to the console as it is.
pub const LOGS: Weak = Weak(1 << 5);
/// No limit of memory or processes.
pub const LIMITS: Weak = Weak(1 << 6);
/// One more writable directory, over `/etc`.
pub const EXTRA: Weak = Weak(1 << 7);
/// Not a protection: the supervisor kills itself once, ten seconds in.
pub const DIES: Weak = Weak(1 << 8);

/// A program may listen on any port, and talk to any over the loopback.
pub const PORTS: Weak = Weak(1 << 9);

pub const NAMES: [(&str, Weak); 10] = [
    ("mounts", MOUNTS),
    ("rights", RIGHTS),
    ("processes", PROCESSES),
    ("rules", RULES),
    ("secrets", SECRETS),
    ("logs", LOGS),
    ("limits", LIMITS),
    ("extra", EXTRA),
    ("dies", DIES),
    ("ports", PORTS),
];

impl Weak {
    pub fn has(self, other: Weak) -> bool {
        cfg!(feature = "weaken") && self.0 & other.0 == other.0
    }

    #[cfg(feature = "weaken")]
    pub fn of_names(names: &[&str]) -> Option<Weak> {
        names.iter().try_fold(Weak(0), |acc, n| {
            NAMES
                .iter()
                .find(|(m, _)| m == n)
                .map(|(_, w)| Weak(acc.0 | w.0))
        })
    }
}
