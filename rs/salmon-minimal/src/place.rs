//! One of several programs: where its cgroup, secrets, lock, rules and status
//! are, by its name, and the look at its files before it is started. Pure;
//! `src/bin/supervisor.rs` acts.

use std::net::Ipv4Addr;

use salmon_init::json::Json;

use crate::spec::{self, Spec};

/// What the runners leave for each other and for salmon, in memory.
pub const DIR: &str = "/run/salmon-minimal";
/// Whom salmon may talk to: a line for each, `A.B.C.D:PORT`.
pub const ROOTS: &str = "/run/salmon-minimal/machine";
/// The declarations of the programs whose rules are loaded.
pub const LOADED: &str = "/run/salmon-minimal/loaded";
/// Held while the rules are written anew.
pub const LOCK: &str = "/run/salmon-minimal/rules.lock";

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Place {
    /// How its lines begin on the console.
    pub job: String,
    pub cgroup: String,
    /// Where its secrets are mounted.
    pub secrets: String,
    pub turn: String,
    /// `None`: the one program of the machine, whose files are the image's.
    pub several: Option<Several>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Several {
    pub files: String,
    pub version: String,
    /// The secrets it is given, by name.
    pub wants: Vec<String>,
    pub loaded: String,
    pub status: String,
}

impl Place {
    pub fn only() -> Place {
        Place {
            job: "job".into(),
            cgroup: crate::launch::CGROUP.into(),
            secrets: spec::SECRETS_DIR.into(),
            turn: "/run/salmon-minimal-run".into(),
            several: None,
        }
    }

    /// `None`: the name could be a path.
    pub fn of(name: &str, files: &str, version: &str, wants: &[&str]) -> Option<Place> {
        spec::valid_name(name).then(|| Place {
            job: name.into(),
            cgroup: format!("/sys/fs/cgroup/program-{name}"),
            secrets: format!("{DIR}/secrets-{name}"),
            turn: format!("{DIR}/turn-{name}"),
            several: Some(Several {
                files: files.into(),
                version: version.into(),
                wants: wants.iter().map(|w| w.to_string()).collect(),
                loaded: format!("{LOADED}/{name}"),
                status: format!("{DIR}/status-{name}"),
            }),
        })
    }
}

/// `A.B.C.D:PORT`, one a line. Anything else is an error.
pub fn addresses(text: &str) -> Result<Vec<(Ipv4Addr, u16)>, String> {
    text.lines()
        .map(|l| {
            let (a, p) = l.split_once(':').ok_or("not A.B.C.D:PORT")?;
            match (a.parse(), p.parse()) {
                (Ok(a), Ok(p)) if p != 0 => Ok((a, p)),
                _ => Err("not A.B.C.D:PORT".to_string()),
            }
        })
        .collect()
}

/// Why programs at `path` are not to be run, from a `/proc/self/mountinfo`: it
/// must be a mount of its own that nobody can write to, the file system
/// included, and that gives no right.
pub fn sealed_problem(mountinfo: &str, path: &str) -> Option<String> {
    let line = mountinfo
        .lines()
        .rfind(|l| l.split(' ').nth(4) == Some(path));
    let Some((left, right)) = line.and_then(|l| l.split_once(" - ")) else {
        return Some(format!("{path} is not a mount of its own"));
    };
    let own = left.split(' ').nth(5).unwrap_or("");
    let all = right.split(' ').next_back().unwrap_or("");
    let has = |options: &str, o: &str| options.split(',').any(|x| x == o);
    if !has(own, "ro") || !has(all, "ro") {
        return Some(format!("{path} can be written"));
    }
    ["nosuid", "nodev"]
        .iter()
        .find(|o| !has(own, o))
        .map(|o| format!("{path} is not mounted {o}"))
}

/// Why `new` cannot run beside the programs that do.
pub fn beside(new: &Spec, others: &[Spec]) -> Option<String> {
    others
        .iter()
        .filter(|o| o.name != new.name)
        .find_map(|o| crate::rules::collision(new, o))
}

/// What salmon reads: the version that runs, and the status as it is said on
/// the console.
pub fn status_file(version: &str, status: &str) -> String {
    let version = Json::Str(version.into()).render();
    format!("{{\"version\":{version},\"status\":{status}}}")
}
