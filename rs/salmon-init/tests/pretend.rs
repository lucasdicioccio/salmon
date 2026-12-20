//! The real binary, real signals, real children, under `--pretend`: a child
//! subreaper with mounts, `reboot(2)` and `kill(-1)` swapped for harmless
//! stand-ins. This is as close to PID 1 as an unprivileged test gets; it does
//! not run as PID 1 (see the module notes for what that leaves untested).

use std::fs::File;
use std::path::PathBuf;
use std::process::{Child, Command, ExitStatus};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_salmon-init");

struct Running {
    child: Child,
    log: PathBuf,
}

impl Running {
    fn start(console: &[&str]) -> Running {
        Running::start_with(&[], console)
    }

    /// `--pretend OPTS... -- CONSOLE...`
    fn start_with(opts: &[&str], console: &[&str]) -> Running {
        let log = std::env::temp_dir().join(format!(
            "salmon-init-test-{}-{}.log",
            std::process::id(),
            console.join("_").len() + console.len() * 1000 + rand_suffix()
        ));
        let file = File::create(&log).unwrap();
        let child = Command::new(BIN)
            .arg("--pretend")
            .args(opts)
            .arg("--")
            .args(console)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(file)
            .spawn()
            .unwrap();
        Running { child, log }
    }

    fn pid(&self) -> i32 {
        self.child.id() as i32
    }

    fn signal(&self, sig: i32) {
        assert_eq!(unsafe { libc::kill(self.pid(), sig) }, 0);
    }

    fn wait_exit(&mut self, within: Duration) -> Option<ExitStatus> {
        let start = Instant::now();
        while start.elapsed() < within {
            if let Some(s) = self.child.try_wait().unwrap() {
                return Some(s);
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        None
    }

    fn log(&self) -> String {
        std::fs::read_to_string(&self.log).unwrap_or_default()
    }

    /// Wait for a line containing `needle`.
    fn wait_log(&self, needle: &str, within: Duration) -> bool {
        let start = Instant::now();
        while start.elapsed() < within {
            if self.log().contains(needle) {
                return true;
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        false
    }

    /// The pids `salmon-init` logged as console starts.
    fn console_pids(&self) -> Vec<i32> {
        self.log()
            .lines()
            .filter_map(|l| l.split("(pid ").nth(1))
            .filter_map(|r| r.trim_end_matches(')').parse().ok())
            .collect()
    }
}

impl Drop for Running {
    fn drop(&mut self) {
        // leave nothing behind: a pretend power-off takes its children along
        if self.child.try_wait().ok().flatten().is_none() {
            unsafe { libc::kill(self.pid(), libc::SIGUSR2) };
            if self.wait_exit(Duration::from_secs(10)).is_none() {
                let _ = self.child.kill();
                let _ = self.child.wait();
            }
        }
        let _ = std::fs::remove_file(&self.log);
    }
}

fn rand_suffix() -> usize {
    use std::sync::atomic::{AtomicUsize, Ordering};
    static N: AtomicUsize = AtomicUsize::new(0);
    N.fetch_add(1, Ordering::SeqCst) * 1_000_000
}

fn alive(pid: i32) -> bool {
    unsafe { libc::kill(pid, 0) == 0 }
}

/// Children of `pid` that are zombies.
fn zombies_under(pid: i32) -> Vec<i32> {
    let mut out = Vec::new();
    for e in std::fs::read_dir("/proc").unwrap().flatten() {
        let Ok(stat) = std::fs::read_to_string(e.path().join("stat")) else {
            continue;
        };
        let Some(close) = stat.rfind(')') else {
            continue;
        };
        let mut f = stat[close + 1..].split_whitespace();
        let (state, ppid) = (f.next(), f.next().and_then(|p| p.parse::<i32>().ok()));
        if state == Some("Z") && ppid == Some(pid) {
            out.push(e.file_name().to_string_lossy().parse().unwrap_or(-1));
        }
    }
    out
}

#[test]
fn refuses_to_run_when_not_pid_1() {
    for args in [&[][..], &["single"][..], &["--pretend", "x"][..]] {
        let out = Command::new(BIN).args(args).output().unwrap();
        assert_eq!(out.status.code(), Some(2), "{args:?}");
        assert!(String::from_utf8_lossy(&out.stderr).contains("salmon-init:"));
    }
}

#[test]
fn reaps_orphans_then_powers_off_on_sigusr2() {
    // the subshell exits at once, so `sleep 0.3` is orphaned onto salmon-init
    let mut r = Running::start(&["/bin/sh", "-c", "(/bin/sleep 0.3 &); exec /bin/sleep 30"]);
    assert!(
        r.wait_log("reaped pid", Duration::from_secs(5)),
        "{}",
        r.log()
    );
    assert!(zombies_under(r.pid()).is_empty());
    let console = r.console_pids();
    assert_eq!(console.len(), 1, "{}", r.log());
    assert!(alive(console[0]));

    r.signal(libc::SIGUSR2);
    let status = r
        .wait_exit(Duration::from_secs(10))
        .expect("exits after a pretend power-off");
    assert!(status.success(), "{status:?}\n{}", r.log());
    let log = r.log();
    assert!(
        log.contains("SIGUSR2: power off: sending SIGTERM to every process"),
        "{log}"
    );
    assert!(log.contains("would reboot(2): power off"), "{log}");
    assert!(!log.contains("SIGKILL"), "sleep goes on SIGTERM: {log}");
    assert!(!alive(console[0]), "the console was terminated and reaped");
}

#[test]
fn a_console_ignoring_sigterm_is_killed_after_the_grace_period() {
    let mut r = Running::start(&["/bin/sh", "-c", "trap '' TERM; exec /bin/sleep 60"]);
    assert!(r.wait_log("console: started", Duration::from_secs(5)));
    let console = r.console_pids()[0];
    let start = Instant::now();
    r.signal(libc::SIGTERM);
    let status = r.wait_exit(Duration::from_secs(15)).expect("exits");
    assert!(status.success());
    assert!(
        start.elapsed() >= Duration::from_secs(4),
        "{:?}",
        start.elapsed()
    );
    let log = r.log();
    assert!(log.contains("grace period over: sending SIGKILL"), "{log}");
    assert!(log.contains("would reboot(2): reboot"), "{log}");
    assert!(!alive(console));
}

#[test]
fn a_crashing_console_is_restarted_with_backoff() {
    let mut r = Running::start(&["/bin/false"]);
    std::thread::sleep(Duration::from_millis(2_000));
    let starts = r.log().matches("console: started").count();
    // 0, 0.1, 0.3, 0.7, 1.5, (3.1) seconds
    assert!((3..=6).contains(&starts), "{starts} starts:\n{}", r.log());
    assert!(
        r.log().contains("exited 1; restarting in 400ms"),
        "{}",
        r.log()
    );
    r.signal(libc::SIGINT);
    assert!(r
        .wait_exit(Duration::from_secs(10))
        .expect("exits")
        .success());
    assert!(r.log().contains("would reboot(2): reboot"));
}

#[test]
fn sighup_without_a_conf_changes_nothing_then_sigusr1_halts() {
    let mut r = Running::start(&["/bin/sleep", "30"]);
    assert!(r.wait_log("console: started", Duration::from_secs(5)));
    r.signal(libc::SIGHUP);
    assert!(
        r.wait_log("SIGHUP: re-reading the config", Duration::from_secs(5)),
        "{}",
        r.log()
    );
    assert!(r.child.try_wait().unwrap().is_none(), "still running");
    r.signal(libc::SIGUSR1);
    assert!(r
        .wait_exit(Duration::from_secs(10))
        .expect("exits")
        .success());
    assert!(r.log().contains("would reboot(2): halt"));
}

#[test]
fn a_missing_console_binary_does_not_stop_it() {
    let mut r = Running::start(&["/nonexistent/getty"]);
    // execv fails in the child, which says so on its error pipe: a failed
    // start, not an exit; salmon-init keeps going with its backoff
    assert!(
        r.wait_log(
            "cannot start /nonexistent/getty: exec: No such file or directory (os error 2); retrying in 200ms",
            Duration::from_secs(5)
        ),
        "{}",
        r.log()
    );
    r.signal(libc::SIGUSR2);
    assert!(r
        .wait_exit(Duration::from_secs(10))
        .expect("exits")
        .success());
}

/// A scratch file removed on drop.
struct Scratch(PathBuf);

impl Scratch {
    fn new(tag: &str, text: &str) -> Scratch {
        let p = std::env::temp_dir().join(format!(
            "salmon-init-test-{}-{}-{tag}",
            std::process::id(),
            rand_suffix()
        ));
        std::fs::write(&p, text).unwrap();
        Scratch(p)
    }
    fn path(&self) -> &str {
        self.0.to_str().unwrap()
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

/// The feature's "an exit-immediately binary is rate-limited", as close to
/// PID 1 as an unprivileged test gets: a real `/bin/false` as the
/// supervisor, real fork/exec/waitpid, the real monotonic clock.
#[test]
fn an_exit_immediately_supervisor_is_rate_limited_and_never_dropped() {
    let conf = Scratch::new(
        "conf",
        "# test\n[slot.supervisor]\ncommand = /bin/false\nmax_delay = 1s\n",
    );
    let mut r = Running::start_with(&["--conf", conf.path()], &["/bin/sleep", "30"]);
    std::thread::sleep(Duration::from_millis(4_000));
    let log = r.log();
    let starts = log.matches("supervisor: started /bin/false").count();
    // 0, 0.1, 0.3, 0.7, 1.5, 2.5, 3.5, (4.5) seconds
    assert!((5..=8).contains(&starts), "{starts} starts:\n{log}");
    assert!(log.contains("restarting in 1000ms"), "{log}");
    assert!(log.contains("!!! supervisor: /bin/false"), "{log}");
    assert_eq!(log.matches("console: started").count(), 1, "{log}");
    r.signal(libc::SIGUSR2);
    assert!(r
        .wait_exit(Duration::from_secs(10))
        .expect("exits")
        .success());
}

#[test]
fn sighup_rereads_the_conf_and_a_cmdline_file_overrides_it() {
    let conf = Scratch::new("conf", "initial_delay = 2s\n");
    let cmdline = Scratch::new("cmdline", "root=vroot salmon_init.max_delay=7s quiet\n");
    let r = Running::start_with(
        &["--conf", conf.path(), "--cmdline", cmdline.path()],
        &["/bin/sleep", "30"],
    );
    assert!(
        r.wait_log(
            "config: console: initial_delay=2s multiplier=2 max_delay=7s",
            Duration::from_secs(5)
        ),
        "{}",
        r.log()
    );
    std::fs::write(&conf.0, "initial_delay = 3s\nbogus line\n").unwrap();
    r.signal(libc::SIGHUP);
    assert!(
        r.wait_log(
            "1 bad line(s); keeping the previous values",
            Duration::from_secs(5)
        ),
        "{}",
        r.log()
    );
    std::fs::write(&conf.0, "initial_delay = 3s\n").unwrap();
    r.signal(libc::SIGHUP);
    assert!(
        r.wait_log(
            "config: console: initial_delay=3s multiplier=2 max_delay=7s",
            Duration::from_secs(5)
        ),
        "{}",
        r.log()
    );
}

/// Where `needle` first appears in `log`, failing with the log if nowhere.
fn at(log: &str, needle: &str) -> usize {
    log.find(needle)
        .unwrap_or_else(|| panic!("no {needle:?} in:\n{log}"))
}

/// Ordered shutdown with a real supervisor process: on `SIGUSR2` it alone is
/// sent `SIGTERM` (its trap says so), PID 1 waits for it to exit, and only
/// then signals everyone and powers off.
#[test]
fn the_supervisor_stands_down_before_everyone_else_is_signalled() {
    let script = Scratch::new(
        "sup.sh",
        "trap 'echo sup: standing down >&2; sleep 1; echo sup: done >&2; exit 0' TERM\n\
         echo sup: up >&2\n\
         while :; do sleep 0.1; done\n",
    );
    let conf = Scratch::new(
        "conf",
        &format!("[slot.supervisor]\ncommand = /bin/sh {}\n", script.path()),
    );
    let mut r = Running::start_with(&["--conf", conf.path()], &["/bin/sleep", "30"]);
    assert!(r.wait_log("sup: up", Duration::from_secs(5)), "{}", r.log());
    r.signal(libc::SIGUSR2);
    assert!(r
        .wait_exit(Duration::from_secs(15))
        .expect("exits")
        .success());
    let log = r.log();
    let asked = at(&log, "to stand its services down; at most 30s");
    let standing = at(&log, "sup: standing down");
    let done = at(&log, "sup: done");
    let stood = at(&log, "stood down");
    let everyone = at(&log, "sending SIGTERM to every process");
    let off = at(&log, "would reboot(2): power off");
    assert!(asked < standing && standing < done && done < stood, "{log}");
    assert!(stood < everyone && everyone < off, "{log}");
    assert!(!log.contains("shutdown deadline"), "{log}");
    assert_eq!(log.matches("supervisor: started").count(), 1, "{log}");
}

/// A supervisor that ignores `SIGTERM` is waited for only until the
/// configured deadline; then everyone is signalled, and it is killed after
/// the usual grace period.
#[test]
fn a_supervisor_ignoring_sigterm_is_cut_off_at_the_shutdown_deadline() {
    let script = Scratch::new(
        "sup.sh",
        "trap '' TERM\necho sup: up >&2\nwhile :; do sleep 0.1; done\n",
    );
    let conf = Scratch::new(
        "conf",
        &format!(
            "[slot.supervisor]\ncommand = /bin/sh {}\nshutdown_deadline = 1s\n",
            script.path()
        ),
    );
    let mut r = Running::start_with(&["--conf", conf.path()], &["/bin/sleep", "30"]);
    assert!(r.wait_log("sup: up", Duration::from_secs(5)), "{}", r.log());
    let t0 = Instant::now();
    r.signal(libc::SIGTERM);
    assert!(r
        .wait_exit(Duration::from_secs(20))
        .expect("exits")
        .success());
    let took = t0.elapsed();
    let log = r.log();
    let asked = at(&log, "at most 1s");
    let cut = at(&log, "!!! shutdown deadline: the supervisor");
    let everyone = at(&log, "sending SIGTERM to every process");
    let kill = at(&log, "sending SIGKILL to every process");
    let reboot = at(&log, "would reboot(2): reboot");
    assert!(asked < cut && cut < everyone && everyone < kill && kill < reboot, "{log}");
    // 1 s of deadline, then the 5 s grace period before SIGKILL
    assert!(took >= Duration::from_secs(6), "{took:?}\n{log}");
}

/// The real host's environment for the supervisor: PID 1's
/// `shutdown_deadline` in milliseconds, next to the channel's fd.
#[test]
fn the_supervisor_sees_the_shutdown_deadline_in_its_environment() {
    let script = Scratch::new(
        "sup.sh",
        "echo \"sup: deadline=$SALMON_INIT_SHUTDOWN_DEADLINE_MS fd=$SALMON_INIT_FD\" >&2\n\
         trap 'exit 0' TERM\n\
         while :; do sleep 0.1; done\n",
    );
    let conf = Scratch::new(
        "conf",
        &format!(
            "[slot.supervisor]\ncommand = /bin/sh {}\nshutdown_deadline = 2500ms\n",
            script.path()
        ),
    );
    let mut r = Running::start_with(&["--conf", conf.path()], &["/bin/sleep", "30"]);
    assert!(
        r.wait_log("sup: deadline=2500 fd=3", Duration::from_secs(5)),
        "{}",
        r.log()
    );
    r.signal(libc::SIGUSR2);
    assert!(r
        .wait_exit(Duration::from_secs(15))
        .expect("exits")
        .success());
}
