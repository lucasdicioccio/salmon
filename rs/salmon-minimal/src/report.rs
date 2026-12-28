//! What leaves the machine: the job's lines, cleaned, and the status. And the
//! supervisor's look at its own mounts. Pure.

use std::time::Duration;

use salmon_init::json::Json;

use crate::machine::Secret;

/// The most of one line of the job that is passed on.
pub const MAX_LINE: usize = 1000;
/// Secrets shorter than this are not looked for: they would match by chance.
pub const MIN_REDACTED: usize = 6;
const REDACTED: &[u8] = b"[secret]";

/// `line` with every secret's bytes replaced. A help against accidents, not
/// against a job that wants to tell: that one can encode it.
pub fn redact(line: &[u8], secrets: &[Secret]) -> Vec<u8> {
    let mut longest: Vec<&[u8]> = secrets
        .iter()
        .flat_map(|s| s.bytes.split(|b| *b == b'\n' || *b == b'\r'))
        .filter(|s| s.len() >= MIN_REDACTED)
        .collect();
    longest.sort_by_key(|s| std::cmp::Reverse(s.len()));
    let mut out = Vec::with_capacity(line.len());
    let mut rest = line;
    while let Some(first) = rest.first() {
        match longest.iter().find(|s| rest.starts_with(s)) {
            Some(s) => {
                out.extend(REDACTED);
                rest = &rest[s.len()..];
            }
            None => {
                out.push(*first);
                rest = &rest[1..];
            }
        }
    }
    out
}

/// One line for the console: no control character, so that the job can forge
/// neither a line of its own nor one of ours, and not longer than [`MAX_LINE`].
pub fn clean(line: &[u8]) -> String {
    let text = String::from_utf8_lossy(line);
    let mut out: String = text
        .chars()
        .take(MAX_LINE)
        .map(|c| if c.is_control() { '?' } else { c })
        .collect();
    if text.chars().nth(MAX_LINE).is_some() {
        out.push_str("...");
    }
    out
}

/// What one runner leaves for the next: how often the job was started, and how
/// it ended last. Two lines.
pub fn write_turn(starts: u64, last_end: Option<&str>) -> String {
    let end = last_end.unwrap_or("").replace('\n', " ");
    format!("{starts}\n{end}\n")
}

/// Anything else counts as the first.
pub fn read_turn(text: &str) -> (u64, Option<String>) {
    let mut lines = text.lines();
    let Some(starts) = lines.next().and_then(|l| l.parse().ok()) else {
        return (0, None);
    };
    let end = lines.next().filter(|l| !l.is_empty());
    (starts, end.map(str::to_string))
}

/// Cuts a stream into lines; one that does not end is cut at [`Lines::MAX`].
#[derive(Default)]
pub struct Lines {
    partial: Vec<u8>,
}

impl Lines {
    /// Longer than what is printed, so that a secret across the cut of
    /// [`clean`] is still seen whole.
    pub const MAX: usize = 16 * 1024;

    pub fn push(&mut self, bytes: &[u8]) -> Vec<Vec<u8>> {
        let mut out = Vec::new();
        for b in bytes {
            if *b != b'\n' {
                self.partial.push(*b);
            }
            if *b == b'\n' || self.partial.len() >= Self::MAX {
                out.push(std::mem::take(&mut self.partial));
            }
        }
        out
    }

    pub fn finish(&mut self) -> Option<Vec<u8>> {
        (!self.partial.is_empty()).then(|| std::mem::take(&mut self.partial))
    }
}

/// How many lines may go to the console: [`Quota::BURST`] at once, then
/// [`Quota::PER_SECOND`]. The console is slow, and shared with everything else.
pub struct Quota {
    left: u32,
    at: Duration,
    pub dropped: u64,
}

impl Quota {
    pub const BURST: u32 = 200;
    pub const PER_SECOND: u32 = 50;

    pub fn new(now: Duration) -> Quota {
        Quota {
            left: Self::BURST,
            at: now,
            dropped: 0,
        }
    }

    pub fn take(&mut self, now: Duration) -> bool {
        let seconds = now.saturating_sub(self.at).as_secs();
        if seconds > 0 {
            let more = u32::try_from(seconds)
                .unwrap_or(u32::MAX)
                .saturating_mul(Self::PER_SECOND);
            self.left = self.left.saturating_add(more).min(Self::BURST);
            self.at = self.at.saturating_add(Duration::from_secs(seconds));
        }
        if self.left == 0 {
            self.dropped += 1;
            return false;
        }
        self.left -= 1;
        true
    }
}

// ---- the status -----------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum JobState {
    Running,
    /// Ended, or it could not be started; it will be tried again.
    Waiting,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HealthState {
    /// The job is not asked.
    None,
    /// Not asked yet since it started.
    Unknown,
    Good,
    Failing,
}

/// What somebody outside should see at once when it changes.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Seen {
    pub job: JobState,
    pub starts: u64,
    /// Why it ended the last time, never what it said.
    pub last_end: Option<String>,
    pub health: HealthState,
    pub oom_kills: u64,
    pub scratch_full: bool,
}

/// What is only told along the way.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Numbers {
    pub uptime_s: u64,
    pub memory_used: i64,
    pub memory_limit: i64,
    pub scratch_used: i64,
    pub scratch_limit: i64,
    pub lines_dropped: u64,
}

/// The scratch space counts as full from here.
pub fn is_full(used: i64, limit: i64) -> bool {
    limit > 0 && used >= limit - limit / 20
}

pub fn status(name: &str, boot: &str, seen: &Seen, n: &Numbers) -> String {
    let obj = |kvs: Vec<(&str, Json)>| {
        Json::Obj(kvs.into_iter().map(|(k, v)| (k.to_string(), v)).collect())
    };
    let int = |n: u64| Json::Int(i64::try_from(n).unwrap_or(i64::MAX));
    let word = |s: &str| Json::Str(s.to_string());
    obj(vec![
        ("salmon-minimal-status", Json::Int(1)),
        ("name", word(name)),
        ("boot", word(boot)),
        ("uptime_s", int(n.uptime_s)),
        (
            "job",
            obj(vec![
                (
                    "state",
                    word(match seen.job {
                        JobState::Running => "running",
                        JobState::Waiting => "waiting",
                    }),
                ),
                ("starts", int(seen.starts)),
                (
                    "last_end",
                    seen.last_end.as_deref().map_or(Json::Null, word),
                ),
                (
                    "health",
                    word(match seen.health {
                        HealthState::None => "none",
                        HealthState::Unknown => "unknown",
                        HealthState::Good => "good",
                        HealthState::Failing => "failing",
                    }),
                ),
            ]),
        ),
        (
            "memory",
            obj(vec![
                ("used", Json::Int(n.memory_used)),
                ("limit", Json::Int(n.memory_limit)),
                ("oom_kills", int(seen.oom_kills)),
            ]),
        ),
        (
            "scratch",
            obj(vec![
                ("used", Json::Int(n.scratch_used)),
                ("limit", Json::Int(n.scratch_limit)),
                ("full", Json::Bool(seen.scratch_full)),
            ]),
        ),
        ("lines_dropped", int(n.lines_dropped)),
    ])
    .render()
}

/// `oom_kill N` in a cgroup's `memory.events`.
pub fn oom_kills(memory_events: &str) -> u64 {
    memory_events
        .lines()
        .find_map(|l| l.strip_prefix("oom_kill "))
        .and_then(|n| n.trim().parse().ok())
        .unwrap_or(0)
}

// ---- mounts ---------------------------------------------------------------

/// File systems that show the kernel, not stored bytes.
const KERNEL: [&str; 4] = ["proc", "sysfs", "cgroup2", "devpts"];

/// What is wrong with a `/proc/self/mountinfo`: a root that can be written,
/// or a place that can be written and is not in memory, has no size limit, or
/// may hold programs. Empty is good; no line at all is not.
pub fn mount_problems(mountinfo: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut root = false;
    for line in mountinfo.lines() {
        let Some((left, right)) = line.split_once(" - ") else {
            out.push("a line that is not one of mountinfo".to_string());
            continue;
        };
        let left: Vec<&str> = left.split(' ').collect();
        let right: Vec<&str> = right.split(' ').collect();
        let (Some(at), Some(own), Some(kind), Some(all)) =
            (left.get(4), left.get(5), right.first(), right.last())
        else {
            out.push("a line that is not one of mountinfo".to_string());
            continue;
        };
        let has = |options: &str, o: &str| options.split(',').any(|x| x == o);
        let read_only = has(own, "ro") || has(all, "ro");
        if *at == "/" {
            root = true;
            if !read_only {
                out.push("/ can be written".to_string());
            }
        } else if !read_only && !KERNEL.contains(kind) {
            if !["tmpfs", "devtmpfs"].contains(kind) {
                out.push(format!("{at} can be written and is not in memory"));
            }
            if !has(own, "noexec") {
                out.push(format!("{at} can be written and may hold programs"));
            }
            if !all.split(',').any(|o| o.starts_with("size=")) {
                out.push(format!("{at} can be written and has no size limit"));
            }
        }
    }
    if !root {
        out.push("no root in it".to_string());
    }
    out
}
