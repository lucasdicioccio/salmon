//! The supervisor of the minimal image. See the library's documentation.
//!
//! With `run FILE` it is the runner of a machine whose supervisor is salmon
//! (`SreBox.SmallMachine`): the same, for the program FILE declares, but the
//! network is not its to set up, and it ends when the program does. Whoever
//! started it decides whether there is another.
//!
//! On a machine that follows a declaration there are several, and this is
//! started for each: `program SPEC FILES VERSION [SECRET...]`. `guard
//! [A.B.C.D:PORT...]` comes before all of them, and before the network: the
//! mounts, and rules under which salmon talks to these addresses and nobody
//! else to any. `forget NAME` takes away what a program left.

use std::io::{Read, Write};
use std::net::{Ipv4Addr, SocketAddr};
use std::path::Path;
use std::sync::atomic::{AtomicBool, AtomicI64, AtomicU64, Ordering::SeqCst};
use std::sync::{Arc, Condvar, Mutex, OnceLock};
use std::time::Duration;

use salmon_init::backoff::{Policy, Slot};
use salmon_init::sys::ExitStatus;
use salmon_minimal::launch;
use salmon_minimal::machine::{self, Machine, Secret};
use salmon_minimal::os::{self, Step};
use salmon_minimal::place::{self, Place, Several};
use salmon_minimal::report::{self, HealthState, JobState, Lines, Numbers, Quota, Seen};
use salmon_minimal::spec::{self, Health, Job, Sink, Spec};
use salmon_minimal::{http, rules, weak};

const TICK: Duration = Duration::from_millis(50);
const SAMPLE: Duration = Duration::from_millis(500);
/// From `SIGTERM` to the end of the job's cgroup, at a shutdown.
const GRACE: Duration = Duration::from_secs(3);
const ASK: Duration = Duration::from_secs(2);

/// Which program this process is for. Set once, before anything is done.
static PLACE: OnceLock<Place> = OnceLock::new();

fn place() -> &'static Place {
    PLACE.get_or_init(Place::only)
}

/// One line on the console, in one write, so that two threads do not mix.
fn say(line: &str) {
    let who = match place() {
        Place {
            several: Some(_),
            job,
            ..
        } => format!("salmon-minimal: {job}"),
        _ => "salmon-minimal".to_string(),
    };
    let _ = std::io::stderr().write_all(format!("{who}: {line}\n").as_bytes());
}

static STOP: AtomicBool = AtomicBool::new(false);

extern "C" fn on_term(_: libc::c_int) {
    STOP.store(true, SeqCst);
}

fn main() {
    let handler = on_term as extern "C" fn(libc::c_int);
    // SAFETY: the handler only stores into an atomic.
    unsafe { libc::signal(libc::SIGTERM, handler as libc::sighandler_t) };
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let booted = match args[..] {
        [] => boot(spec::PATH, None),
        ["run", path] => take_turn().and_then(|turn| boot(path, Some(turn))),
        ["program", path, files, version, ref wants @ ..] => program(path, files, version, wants),
        ["guard", ref to @ ..] => done(guard(to)),
        ["forget", name] => done(forget(name)),
        _ => Err("usage: salmon-minimal-supervisor [run FILE | program SPEC FILES VERSION [SECRET...] | guard [A.B.C.D:PORT...] | forget NAME]".into()),
    };
    match booted {
        Ok(up) => run(up),
        Err(why) => {
            say(&format!("!!! not started: {why}"));
            std::process::exit(1);
        }
    }
}

fn done(r: Step<()>) -> Step<Up> {
    r.map(|()| std::process::exit(0))
}

/// One of several.
fn program(path: &str, files: &str, version: &str, wants: &[&str]) -> Step<Up> {
    let bytes = std::fs::read(path).map_err(|e| format!("{path}: {e}"))?;
    let spec = spec::parse(&bytes).map_err(|e| format!("{path}: {e}"))?;
    let own = Place::of(&spec.name, files, version, wants).ok_or("the name could be a path")?;
    let _ = PLACE.set(own);
    let turn = take_turn()?;
    let up = boot(path, Some(turn));
    if let Err(why) = &up {
        let seen = Seen {
            job: JobState::Waiting,
            starts: 0,
            last_end: Some(format!("could not be started: {why}")),
            health: HealthState::Unknown,
            oom_kills: 0,
            scratch_full: false,
        };
        let name = &place().job;
        tell(&report::status(name, "", &seen, &Numbers::default()));
        leave();
    }
    up
}

/// Held for as long as the file is open.
fn lock(path: &str) -> Step<std::fs::File> {
    use std::os::fd::AsRawFd;
    let file = std::fs::File::create(path).map_err(|e| format!("{path}: {e}"))?;
    // SAFETY: a descriptor of this process.
    if unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX) } != 0 {
        return Err(format!("{path}: {}", std::io::Error::last_os_error()));
    }
    Ok(file)
}

/// The rules of the machine and of every program that has some, written anew,
/// after `change` to the files they are made from.
fn reload(machine: &Machine, change: impl FnOnce(&[Spec]) -> Step<()>) -> Step<usize> {
    let _held = lock(place::LOCK)?;
    let loaded = || -> Step<Vec<Spec>> {
        let dir = std::fs::read_dir(place::LOADED).map_err(|e| format!("rules: {e}"))?;
        dir.map(|e| {
            let bytes = e.and_then(|e| std::fs::read(e.path()));
            spec::parse(&bytes.map_err(|e| format!("rules: {e}"))?)
        })
        .collect()
    };
    change(&loaded()?)?;
    let text = std::fs::read_to_string(place::ROOTS)
        .map_err(|e| format!("{}: {e}; `guard` comes first", place::ROOTS))?;
    let open = machine.weak.has(weak::PORTS);
    let all = rules::several(&place::addresses(&text)?, &loaded()?, open);
    if machine.weak.has(weak::RULES) {
        say("!!! no packet rules");
        os::drop_rules()?;
        return Ok(0);
    }
    os::load_rules(&all)?;
    Ok(all.len())
}

/// For a directory that is read whole: the new file is not in it.
fn write_whole_beside(path: &str, bytes: &[u8]) -> Step<()> {
    let new = format!("{}/loading", place::DIR);
    std::fs::write(&new, bytes)
        .and_then(|()| std::fs::rename(&new, path))
        .map_err(|e| format!("{path}: {e}"))
}

fn write_whole(path: &str, bytes: &[u8]) -> Step<()> {
    let new = format!("{path}.new");
    std::fs::write(&new, bytes)
        .and_then(|()| std::fs::rename(&new, path))
        .map_err(|e| format!("{path}: {e}"))
}

fn guard(to: &[&str]) -> Step<()> {
    let text: String = to.iter().map(|a| format!("{a}\n")).collect();
    place::addresses(&text)?;
    let machine = machine::parse(&os::machine_document()?)?;
    close_mounts(&machine)?;
    harden(&machine)?;
    cgroups()?;
    std::fs::create_dir_all(place::LOADED).map_err(|e| format!("{}: {e}", place::LOADED))?;
    let n = reload(&machine, |_| write_whole(place::ROOTS, text.as_bytes()))?;
    say(&format!("packet rules of the machine in place: {n}"));
    Ok(())
}

/// The program is not running any more: no rule, no secret, no process.
fn leave() {
    let own = place();
    let Some(Several { loaded, .. }) = &own.several else {
        return;
    };
    kill_job();
    let without = os::machine_document()
        .and_then(|d| machine::parse(&d))
        .and_then(|m| {
            reload(&m, |_| {
                let _ = std::fs::remove_file(loaded);
                Ok(())
            })
        });
    if let Err(why) = without {
        say(&format!("!!! its rules are still there: {why}"));
    }
    os::unmount(&own.secrets);
    let _ = std::fs::remove_dir(&own.secrets);
}

fn forget(name: &str) -> Step<()> {
    let own = Place::of(name, "", "", &[]).ok_or("not a program's name")?;
    let own = PLACE.get_or_init(|| own);
    // whoever has the turn is running it
    let turn = lock(&own.turn)?;
    leave();
    let _ = std::fs::remove_dir(&own.cgroup);
    if let Some(s) = &own.several {
        let _ = std::fs::remove_file(&s.status);
    }
    let _ = std::fs::remove_file(&own.turn);
    drop(turn);
    Ok(())
}

struct Up {
    spec: Spec,
    machine: Machine,
    turn: Option<Turn>,
}

/// The runner's place: held for as long as it lives, as there is one cgroup
/// and one set of rules. The file remembers what the runners before it saw.
struct Turn {
    file: std::fs::File,
    starts: u64,
    last_end: Option<String>,
}

/// The console is where the lines go: what PID 1 gives a service is a file in
/// `/run`, which has no room for them. Then the one place, or none.
fn take_turn() -> Step<Turn> {
    use std::os::fd::AsRawFd;
    let path = &place().turn;
    let console = std::fs::OpenOptions::new()
        .write(true)
        .open("/dev/console")
        .map_err(|e| format!("/dev/console: {e}"))?;
    for to in [1, 2] {
        // SAFETY: two descriptors of this process.
        unsafe { libc::dup2(console.as_raw_fd(), to) };
    }
    let mut file = std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path)
        .map_err(|e| format!("{path}: {e}"))?;
    // SAFETY: a descriptor of this process.
    if unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX | libc::LOCK_NB) } != 0 {
        return Err(if place().several.is_some() {
            "it is running already".into()
        } else {
            "another program is running: this machine runs one".into()
        });
    }
    let mut text = String::new();
    file.read_to_string(&mut text)
        .map_err(|e| format!("{path}: {e}"))?;
    let (starts, last_end) = report::read_turn(&text);
    Ok(Turn {
        file,
        starts,
        last_end,
    })
}

impl Turn {
    fn remember(&mut self, seen: &Seen) {
        use std::os::unix::fs::FileExt;
        let text = report::write_turn(seen.starts, seen.last_end.as_deref());
        let _ = self.file.set_len(0);
        let _ = self.file.write_all_at(text.as_bytes(), 0);
    }
}

/// Everything before the job. In an order that matters: no address before the
/// rules, no job before either.
fn boot(path: &str, turn: Option<Turn>) -> Step<Up> {
    let bytes = std::fs::read(path).map_err(|e| format!("{path}: {e}"))?;
    let spec = spec::parse(&bytes).map_err(|e| format!("{path}: {e}"))?;
    let machine = machine::parse(&os::machine_document()?)?;
    if place().several.is_none() && machine.follows {
        return Err("the machine disk: this image has its program, and follows nothing".into());
    }
    if turn.is_none() && !machine.nameservers.is_empty() {
        return Err("the machine disk: this image has no use for nameservers".into());
    }
    if cfg!(feature = "weaken") {
        say("!!! built for tests: it can be told to leave protections out");
    }
    close_mounts(&machine)?;
    harden(&machine)?;
    if let Some(s) = &place().several {
        let mounts = std::fs::read_to_string("/proc/self/mountinfo")
            .map_err(|e| format!("/proc/self/mountinfo: {e}"))?;
        if let Some(why) = place::sealed_problem(&mounts, &s.files) {
            return Err(why);
        }
    }
    cgroup(&spec.job, &machine)?;
    secrets(&spec.job, &machine)?;

    let all = rules::rules(&spec);
    if let Some(s) = &place().several {
        let n = reload(&machine, |others| match place::beside(&spec, others) {
            Some(why) => Err(why),
            None => write_whole_beside(&s.loaded, &bytes),
        })?;
        say(&format!("packet rules in place: {n}"));
    } else if machine.weak.has(weak::RULES) {
        say("!!! no packet rules");
    } else {
        os::load_rules(&all)?;
        say(&format!("packet rules in place: {}", all.len()));
    }
    if turn.is_none() {
        let (card, index) = os::card()?;
        os::configure_card(index, &machine)?;
        say(&format!(
            "network up: {card} {}/{}",
            machine.address, machine.prefix
        ));
    }
    Ok(Up {
        spec,
        machine,
        turn,
    })
}

/// `/run` and `/dev` as PID 1 mounts them have no limit; then a look at all of
/// them, which stops the boot if one is not as it must be.
fn close_mounts(machine: &Machine) -> Step<()> {
    let quiet = libc::MS_REMOUNT | libc::MS_NOSUID | libc::MS_NOEXEC;
    if !machine.weak.has(weak::MOUNTS) {
        let run = quiet | libc::MS_NODEV;
        os::mount("tmpfs", "/run", "tmpfs", run, "size=1m,mode=0755")?;
        os::mount("devtmpfs", "/dev", "devtmpfs", quiet, "size=1m,mode=0755")?;
    }
    let mounts = std::fs::read_to_string("/proc/self/mountinfo")
        .map_err(|e| format!("/proc/self/mountinfo: {e}"))?;
    let problems = report::mount_problems(&mounts);
    if problems.is_empty() {
        say("mounts: / is read-only; what can be written is in memory, limited, and runs nothing");
        return Ok(());
    }
    let all = problems.join("; ");
    if machine.weak.has(weak::MOUNTS) {
        say(&format!("!!! mounts: {all}"));
        Ok(())
    } else {
        Err(format!("mounts: {all}"))
    }
}

fn harden(machine: &Machine) -> Step<()> {
    for (path, value) in [
        ("kernel/dmesg_restrict", "1"),
        ("kernel/kptr_restrict", "2"),
        ("net/ipv4/ip_forward", "0"),
        ("net/ipv4/conf/all/accept_redirects", "0"),
        ("net/ipv4/conf/all/send_redirects", "0"),
        ("net/ipv4/conf/all/accept_source_route", "0"),
        ("net/ipv4/conf/all/rp_filter", "1"),
    ] {
        os::write(&format!("/proc/sys/{path}"), value)?;
    }
    if !machine.weak.has(weak::MOUNTS) {
        // no program in a file that exists in memory only
        os::write("/proc/sys/vm/memfd_noexec", "2")?;
    }
    Ok(())
}

const CGROUPS: &str = "/sys/fs/cgroup";

/// `guard` does it on a machine of several programs: two runners that start at
/// once would both find it missing, and one would fail.
fn cgroups() -> Step<()> {
    if !os::is_mounted(CGROUPS) {
        let quiet = libc::MS_NOSUID | libc::MS_NODEV | libc::MS_NOEXEC;
        os::mount("cgroup2", CGROUPS, "cgroup2", quiet, "")?;
    }
    os::write(
        &format!("{CGROUPS}/cgroup.subtree_control"),
        "+memory +pids +cpu",
    )
}

fn cgroup(job: &Job, machine: &Machine) -> Step<()> {
    cgroups()?;
    let own = &place().cgroup;
    // what a supervisor before this one may have left
    if Path::new(own).exists() {
        kill_job();
    }
    if !Path::new(own).exists() {
        std::fs::create_dir(own).map_err(|e| format!("{own}: {e}"))?;
    }
    let mut limits = vec![("memory.oom.group", "1".to_string())];
    if !machine.weak.has(weak::LIMITS) {
        limits.push(("memory.max", job.memory_bytes.to_string()));
        limits.push(("pids.max", job.processes.to_string()));
    }
    if let Some(percent) = job.cpu_percent {
        limits.push(("cpu.max", format!("{} 100000", percent * 1000)));
    }
    for (file, value) in limits {
        os::write(&format!("{own}/{file}"), &value)?;
    }
    Ok(())
}

/// The secrets as files of the job's user, in memory, then read-only.
fn secrets(job: &Job, machine: &Machine) -> Step<()> {
    let quiet = libc::MS_NOSUID | libc::MS_NODEV | libc::MS_NOEXEC;
    let open = machine.weak.has(weak::SECRETS);
    let (dir_mode, mode) = if open { (0o755, 0o444) } else { (0o500, 0o400) };
    let options = format!("size=2m,mode={dir_mode:o},uid={},gid={}", job.uid, job.gid);
    let own = place();
    let dir = &own.secrets;
    let given: Vec<&Secret> = match &own.several {
        None if os::is_mounted(dir) => {
            // a supervisor before this one: the same disk, the same secrets
            return Ok(());
        }
        None => machine.secrets.iter().collect(),
        Some(s) => {
            // another version may have had others, or another user
            os::unmount(dir);
            std::fs::create_dir_all(dir).map_err(|e| format!("{dir}: {e}"))?;
            let find = |w: &String| machine.secrets.iter().find(|s| s.name == *w);
            s.wants
                .iter()
                .map(|w| find(w).ok_or_else(|| format!("secret {w}: not on the machine disk")))
                .collect::<Step<_>>()?
        }
    };
    os::mount("tmpfs", dir, "tmpfs", quiet, &options)?;
    for s in &given {
        use std::os::unix::fs::{chown, PermissionsExt};
        let path = format!("{dir}/{}", s.name);
        // the name is in the machine disk: said, as it helps, and no secret
        let err = |e: std::io::Error| format!("secret {}: {e}", s.name);
        std::fs::write(&path, &s.bytes).map_err(err)?;
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(mode)).map_err(err)?;
        chown(&path, Some(job.uid), Some(job.gid)).map_err(err)?;
    }
    let read_only = quiet | libc::MS_REMOUNT | libc::MS_RDONLY;
    os::mount("tmpfs", dir, "tmpfs", read_only, &options)?;
    say(&format!("secrets in place: {}", given.len()));
    Ok(())
}

/// Every process of the job, whatever it did to get away.
fn kill_job() {
    let _ = os::write(&format!("{}/cgroup.kill", place().cgroup), "1");
}

// ---- the job's lines ------------------------------------------------------

struct Console {
    quota: Mutex<Quota>,
    secrets: Vec<Secret>,
    raw: bool,
}

impl Console {
    fn line(&self, line: &[u8]) {
        let (pass, dropped) = match self.quota.lock() {
            Ok(mut q) => (q.take(os::now()), q.dropped),
            Err(_) => return,
        };
        if !pass {
            if dropped.is_power_of_two() {
                say(&format!("the job says too much: {dropped} line(s) dropped"));
            }
            return;
        }
        let text = if self.raw {
            String::from_utf8_lossy(line).into_owned()
        } else {
            report::clean(&report::redact(line, &self.secrets))
        };
        let _ = std::io::stderr().write_all(format!("{}: {text}\n", place().job).as_bytes());
    }

    fn follow(&self, mut from: std::fs::File) {
        let mut lines = Lines::default();
        let mut buf = [0u8; 4096];
        while let Ok(n) = from.read(&mut buf) {
            if n == 0 {
                break;
            }
            for l in lines.push(&buf[..n]) {
                self.line(&l);
            }
        }
        if let Some(l) = lines.finish() {
            self.line(&l);
        }
    }
}

// ---- health ---------------------------------------------------------------

/// Shared with the thread that asks. `start` is the job the counts are about.
#[derive(Default)]
struct Asked {
    /// 0: nothing to ask.
    start: AtomicU64,
    good: AtomicBool,
    bad_in_a_row: AtomicI64,
}

fn ask_health(asked: &Asked, port: u16, h: &Health) {
    let to = SocketAddr::from((Ipv4Addr::LOCALHOST, port));
    let request = format!(
        "GET {} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n",
        h.path
    );
    loop {
        std::thread::sleep(Duration::from_millis(h.every_ms as u64));
        let start = asked.start.load(SeqCst);
        if start == 0 {
            continue;
        }
        let good = http::ask(to, request.as_bytes(), ASK) == Ok(200);
        if asked.start.load(SeqCst) != start {
            continue; // the answer was another process's
        }
        asked.good.store(good, SeqCst);
        if good {
            asked.bad_in_a_row.store(0, SeqCst);
        } else {
            asked.bad_in_a_row.fetch_add(1, SeqCst);
        }
    }
}

// ---- the status sink ------------------------------------------------------

/// The newest status not sent yet; an older one is not worth sending.
type Newest = Arc<(Mutex<Option<String>>, Condvar)>;

fn post(newest: &Newest, sink: &Sink) {
    let mut failing = false;
    loop {
        let Ok(mut slot) = newest.0.lock() else {
            return;
        };
        let body = loop {
            match slot.take() {
                Some(b) => break b,
                None => match newest.1.wait(slot) {
                    Ok(s) => slot = s,
                    Err(_) => return,
                },
            }
        };
        let request = format!(
            "POST {} HTTP/1.1\r\nHost: {}:{}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            sink.path, sink.address, sink.port, body.len()
        );
        let r = http::ask(
            SocketAddr::from((sink.address, sink.port)),
            request.as_bytes(),
            ASK,
        );
        let ok = matches!(r, Ok(200..=299));
        if !ok && !failing {
            say(&format!(
                "the status sink does not take it: {}",
                r.map_or_else(|e| e, |code| format!("status {code}"))
            ));
        }
        if !ok {
            // again, unless there is a newer one by then
            std::thread::sleep(Duration::from_secs(1));
            if let Ok(mut slot) = newest.0.lock() {
                slot.get_or_insert(body);
            }
        }
        failing = !ok;
    }
}

// ---- the loop -------------------------------------------------------------

fn run(up: Up) -> ! {
    let Up {
        spec,
        machine,
        mut turn,
    } = up;
    let job = &spec.job;
    let weak = machine.weak;
    let console = Arc::new(Console {
        quota: Mutex::new(Quota::new(os::now())),
        secrets: machine.secrets,
        raw: weak.has(weak::LOGS),
    });
    let asked = Arc::new(Asked::default());
    if let (Some(h), Some(port)) = (job.health.clone(), job.port) {
        let asked = asked.clone();
        std::thread::spawn(move || ask_health(&asked, port, &h));
    }
    let newest: Newest = Arc::default();
    if let Some(sink) = spec.status.sink.clone() {
        let newest = newest.clone();
        std::thread::spawn(move || post(&newest, &sink));
    }
    let boot_id = std::fs::read_to_string("/proc/sys/kernel/random/boot_id").unwrap_or_default();
    let events = format!("{}/memory.events", place().cgroup);
    let oom_kills = || report::oom_kills(&std::fs::read_to_string(&events).unwrap_or_default());

    let mut slot = Slot::new(Policy {
        max_delay: Duration::from_secs(10),
        ..Policy::default()
    });
    let mut seen = Seen {
        job: JobState::Waiting,
        starts: turn.as_ref().map_or(0, |t| t.starts),
        last_end: turn.as_ref().and_then(|t| t.last_end.clone()),
        health: if job.health.is_some() {
            HealthState::Unknown
        } else {
            HealthState::None
        },
        oom_kills: 0,
        scratch_full: false,
    };
    let mut numbers = Numbers::default();
    let mut told: Option<(Seen, Duration)> = None;
    let mut sampled = Duration::ZERO;
    let mut why_killed: Option<&str> = None;
    // not the last sample's: that one may have seen the kill before the end
    let mut kills_at_start = 0;
    let every = Duration::from_millis(spec.status.every_ms as u64);
    let begun = os::now();

    loop {
        let now = os::now();
        if STOP.load(SeqCst) {
            stand_down(slot.pid);
        }
        if weak.has(weak::DIES) && now - begun > Duration::from_secs(10) {
            // once: the next supervisor finds the mark
            if std::fs::create_dir("/run/died").is_ok() {
                std::process::abort();
            }
        }
        while let Some((pid, status)) = reap() {
            if slot.pid != Some(pid) {
                continue;
            }
            asked.start.store(0, SeqCst);
            let killed_for_memory = oom_kills() > kills_at_start;
            kill_job();
            let mut end = status.to_string();
            if let Some(why) = why_killed.take() {
                end = format!("{end} ({why})");
            } else if killed_for_memory {
                end.push_str(" (out of memory)");
            }
            if let Some(turn) = &mut turn {
                say(&format!("the job (pid {pid}) {end}"));
                seen.last_end = Some(end);
                seen.job = JobState::Waiting;
                turn.remember(&seen);
                tell(&report::status(&spec.name, boot_id.trim(), &seen, &numbers));
                leave();
                std::process::exit(i32::from(status != ExitStatus::Exited(0)));
            }
            let next = slot.exited(now);
            say(&format!(
                "{}the job (pid {pid}) {end}; again in {} ms",
                if next.loud { "!!! " } else { "" },
                next.at.saturating_sub(now).as_millis()
            ));
            seen.job = JobState::Waiting;
            seen.last_end = Some(end);
            if job.health.is_some() {
                seen.health = HealthState::Unknown;
            }
            seen.scratch_full = false;
        }
        if slot.due(now) {
            kills_at_start = oom_kills();
            let own = launch::Own {
                cgroup: &place().cgroup,
                shown: place()
                    .several
                    .as_ref()
                    .map(|s| (s.files.as_str(), place().secrets.as_str())),
            };
            match launch::start(job, &own, weak) {
                Ok(started) => {
                    slot.started(started.pid, now);
                    seen.starts += 1;
                    seen.job = JobState::Running;
                    if let Some(turn) = &mut turn {
                        turn.remember(&seen);
                    }
                    say(&format!(
                        "the job is started (pid {}, start {})",
                        started.pid, seen.starts
                    ));
                    if job.health.is_some() {
                        seen.health = HealthState::Unknown;
                        asked.good.store(false, SeqCst);
                        asked.bad_in_a_row.store(0, SeqCst);
                        asked.start.store(seen.starts, SeqCst);
                    }
                    let console = console.clone();
                    std::thread::spawn(move || console.follow(started.output));
                }
                Err(why) if turn.is_some() => {
                    say(&format!("!!! the job could not be started: {why}"));
                    seen.last_end = Some(format!("could not be started: {why}"));
                    tell(&report::status(&spec.name, boot_id.trim(), &seen, &numbers));
                    leave();
                    std::process::exit(1);
                }
                Err(why) => {
                    let next = slot.failed_to_start(now);
                    let end = format!("could not be started: {why}");
                    say(&format!(
                        "!!! the job {end}; again in {} ms",
                        next.at.saturating_sub(now).as_millis()
                    ));
                    seen.last_end = Some(end);
                }
            }
        }
        if let (Some(h), Some(_), None) = (&job.health, slot.pid, why_killed) {
            let bad = asked.bad_in_a_row.load(SeqCst);
            if asked.good.load(SeqCst) {
                seen.health = HealthState::Good;
            } else if bad > 0 {
                seen.health = HealthState::Failing;
            }
            if bad >= h.failures {
                say(&format!("!!! the job fails its health check, {bad} times"));
                why_killed = Some("health check");
                kill_job();
            }
        }
        if now.saturating_sub(sampled) >= SAMPLE {
            sampled = now;
            seen.oom_kills = oom_kills();
            numbers = Numbers {
                uptime_s: now.as_secs(),
                memory_used: os::read_number(&format!("{}/memory.current", place().cgroup)),
                memory_limit: job.memory_bytes,
                scratch_used: 0,
                scratch_limit: job.scratch_bytes,
                lines_dropped: console.quota.lock().map_or(0, |q| q.dropped),
            };
            // the job's own /tmp, seen from here
            let scratch = slot
                .pid
                .and_then(|p| os::usage(&format!("/proc/{p}/root{}", spec::SCRATCH_DIR)));
            if let Some((used, limit)) = scratch {
                numbers.scratch_used = used;
                let full = report::is_full(used, limit);
                if full && !seen.scratch_full {
                    say(&format!(
                        "!!! the job's scratch space is full: {used} of {limit}"
                    ));
                }
                seen.scratch_full = full;
            }
        }
        let news = match &told {
            None => true,
            Some((before, at)) => *before != seen || now.saturating_sub(*at) >= every,
        };
        if news {
            let s = report::status(&spec.name, boot_id.trim(), &seen, &numbers);
            say(&format!("status {s}"));
            tell(&s);
            if let Ok(mut slot) = newest.0.lock() {
                *slot = Some(s);
                newest.1.notify_one();
            }
            told = Some((seen.clone(), now));
        }
        std::thread::sleep(TICK);
    }
}

/// For salmon, where it is the one that reports.
fn tell(status: &str) {
    if let Some(s) = &place().several {
        let text = place::status_file(&s.version, status);
        if let Err(why) = write_whole(&s.status, text.as_bytes()) {
            say(&why);
        }
    }
}

/// The next child that ended.
fn reap() -> Option<(i32, ExitStatus)> {
    let mut status = 0;
    // SAFETY: a valid out-pointer.
    let pid = unsafe { libc::waitpid(-1, &mut status, libc::WNOHANG) };
    (pid > 0).then(|| (pid, ExitStatus::from_raw(status)))
}

/// PID 1 is shutting down.
fn stand_down(pid: Option<i32>) -> ! {
    if let Some(pid) = pid {
        say("standing down: the job is asked to end");
        // SAFETY: a child of ours that has not been collected.
        unsafe { libc::kill(pid, libc::SIGTERM) };
        let until = os::now() + GRACE;
        while os::now() < until && reap().is_none() {
            std::thread::sleep(TICK);
        }
        kill_job();
    }
    leave();
    std::process::exit(0)
}
