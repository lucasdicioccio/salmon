//! The spawn protocol end to end: the real binary under `--pretend --run-dir`,
//! a real `SOCK_SEQPACKET` control socket, real children, real signals and
//! real log files. Not PID 1 (see the module notes): services are children of
//! the pretend process, which is a child subreaper.

use std::ffi::CString;
use std::fs::File;
use std::path::{Path, PathBuf};
use std::process::{Child, Command};
use std::time::{Duration, Instant};

use salmon_init::json::{self, Json};
use salmon_init::protocol::{frame, unframe};

const BIN: &str = env!("CARGO_BIN_EXE_salmon-init");

struct Running {
    child: Child,
    dir: PathBuf,
}

fn scratch() -> PathBuf {
    use std::sync::atomic::{AtomicUsize, Ordering};
    static N: AtomicUsize = AtomicUsize::new(0);
    let d = std::env::temp_dir().join(format!(
        "salmon-init-spawn-{}-{}",
        std::process::id(),
        N.fetch_add(1, Ordering::SeqCst)
    ));
    let _ = std::fs::remove_dir_all(&d);
    std::fs::create_dir_all(&d).unwrap();
    d
}

impl Running {
    fn start(extra: &[&str]) -> Running {
        let dir = scratch();
        Running::start_in(dir, extra)
    }

    fn start_in(dir: PathBuf, extra: &[&str]) -> Running {
        let run = dir.join("run");
        let log = File::create(dir.join("init.log")).unwrap();
        let child = Command::new(BIN)
            .arg("--pretend")
            .arg("--run-dir")
            .arg(&run)
            .args(extra)
            .args(["--", "/bin/sleep", "600"])
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(log)
            .spawn()
            .unwrap();
        let r = Running { child, dir };
        assert!(
            r.wait_for(|| r.socket().exists(), Duration::from_secs(5)),
            "no control socket: {}",
            r.log()
        );
        r
    }

    fn socket(&self) -> PathBuf {
        self.dir.join("run/control")
    }

    fn log(&self) -> String {
        std::fs::read_to_string(self.dir.join("init.log")).unwrap_or_default()
    }

    fn service_log(&self, slot: &str) -> String {
        std::fs::read_to_string(self.dir.join("run/log").join(slot)).unwrap_or_default()
    }

    fn wait_for(&self, mut f: impl FnMut() -> bool, within: Duration) -> bool {
        let start = Instant::now();
        while start.elapsed() < within {
            if f() {
                return true;
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        false
    }

    fn client(&self) -> Client {
        Client::connect(&self.socket())
    }
}

impl Drop for Running {
    fn drop(&mut self) {
        if self.child.try_wait().ok().flatten().is_none() {
            unsafe { libc::kill(self.child.id() as i32, libc::SIGUSR2) };
            let start = Instant::now();
            while start.elapsed() < Duration::from_secs(10) {
                if self.child.try_wait().ok().flatten().is_some() {
                    break;
                }
                std::thread::sleep(Duration::from_millis(20));
            }
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

/// A client of the control socket, with a receive timeout.
struct Client {
    fd: i32,
}

impl Client {
    fn connect(path: &Path) -> Client {
        unsafe {
            let fd = libc::socket(libc::AF_UNIX, libc::SOCK_SEQPACKET | libc::SOCK_CLOEXEC, 0);
            assert!(fd >= 0);
            let mut addr: libc::sockaddr_un = std::mem::zeroed();
            addr.sun_family = libc::AF_UNIX as libc::sa_family_t;
            let c = CString::new(path.to_str().unwrap()).unwrap();
            for (d, b) in addr.sun_path.iter_mut().zip(c.as_bytes()) {
                *d = *b as libc::c_char;
            }
            let r = libc::connect(
                fd,
                &addr as *const _ as *const libc::sockaddr,
                std::mem::size_of::<libc::sockaddr_un>() as libc::socklen_t,
            );
            assert_eq!(r, 0, "connect: {}", std::io::Error::last_os_error());
            let tv = libc::timeval {
                tv_sec: 5,
                tv_usec: 0,
            };
            libc::setsockopt(
                fd,
                libc::SOL_SOCKET,
                libc::SO_RCVTIMEO,
                &tv as *const _ as *const libc::c_void,
                std::mem::size_of::<libc::timeval>() as libc::socklen_t,
            );
            Client { fd }
        }
    }

    fn send(&self, json: &str) {
        let rec = frame(json);
        let n = unsafe { libc::send(self.fd, rec.as_ptr() as *const libc::c_void, rec.len(), 0) };
        assert_eq!(n, rec.len() as isize);
    }

    /// The next record, or `None` after the 5 s timeout.
    fn recv(&self) -> Option<Json> {
        let mut buf = vec![0u8; 70_000];
        let n = unsafe { libc::recv(self.fd, buf.as_mut_ptr() as *mut libc::c_void, buf.len(), 0) };
        if n <= 0 {
            return None;
        }
        Some(json::parse(unframe(&buf[..n as usize]).unwrap()).unwrap())
    }

    /// Send a request and return its reply (events arriving first are kept
    /// in `events`).
    fn ask(&self, json: &str, events: &mut Vec<Json>) -> Json {
        self.send(json);
        loop {
            let j = self.recv().expect("a reply within 5 s");
            if j.get("reply").is_some() {
                return j;
            }
            events.push(j);
        }
    }

    fn next_event(&self, events: &mut Vec<Json>) -> Json {
        if !events.is_empty() {
            return events.remove(0);
        }
        let j = self.recv().expect("an event within 5 s");
        assert!(j.get("event").is_some(), "{j:?}");
        j
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        unsafe { libc::close(self.fd) };
    }
}

fn state(j: &Json) -> &str {
    j.get("state").and_then(Json::as_str).unwrap_or("?")
}

fn int(j: &Json, k: &str) -> i64 {
    j.get(k).and_then(Json::as_int).unwrap_or(-1)
}

fn error(j: &Json) -> String {
    j.get("error")
        .and_then(Json::as_str)
        .unwrap_or_default()
        .to_string()
}

/// `(session id, process group)` from `/proc/<pid>/stat`.
fn session_of(pid: i64) -> Option<(i64, i64)> {
    let stat = std::fs::read_to_string(format!("/proc/{pid}/stat")).ok()?;
    let rest = &stat[stat.rfind(')')? + 1..];
    let f: Vec<&str> = rest.split_whitespace().collect();
    Some((f.get(3)?.parse().ok()?, f.get(2)?.parse().ok()?))
}

#[test]
fn a_spawned_service_logs_to_its_file_and_its_exit_is_an_event() {
    let r = Running::start(&[]);
    let c = r.client();
    let mut ev = Vec::new();
    let a = c.ask(
        r#"{"id":1,"op":"spawn","slot":"hello","argv":["/bin/sh","-c","echo out; echo err >&2; read x; echo \"stdin:$x.\"; exit 3"],"env":["X=1"]}"#,
        &mut ev,
    );
    assert_eq!(state(&a), "started", "{a:?}\n{}", r.log());
    let pid = int(&a, "pid");
    let e = c.next_event(&mut ev);
    assert_eq!(e.get("event").and_then(Json::as_str), Some("exited"));
    assert_eq!((int(&e, "pid"), int(&e, "exited")), (pid, 3));
    assert_eq!(
        r.service_log("hello"),
        "out\nerr\nstdin:.\n",
        "stdin is /dev/null"
    );
    let q = c.ask(r#"{"id":2,"op":"query","slot":"hello"}"#, &mut ev);
    assert_eq!(state(&q), "idle");
}

#[test]
fn signal_goes_to_the_services_own_process_group() {
    let r = Running::start(&[]);
    let c = r.client();
    let mut ev = Vec::new();
    let a = c.ask(
        r#"{"id":1,"op":"spawn","slot":"sleeper","argv":["/bin/sh","-c","/bin/sleep 60 & wait"]}"#,
        &mut ev,
    );
    assert_eq!(state(&a), "started", "{a:?}");
    let pid = int(&a, "pid");
    assert_eq!(
        session_of(pid),
        Some((pid, pid)),
        "setsid: its own session and group"
    );
    let q = c.ask(r#"{"id":2,"op":"query"}"#, &mut ev);
    let slots = q.get("slots").and_then(Json::as_arr).unwrap();
    assert!(slots
        .iter()
        .any(|s| s.get("slot").and_then(Json::as_str) == Some("sleeper") && state(s) == "running"));
    let s = c.ask(
        r#"{"id":3,"op":"signal","slot":"sleeper","signal":15}"#,
        &mut ev,
    );
    assert_eq!((state(&s), int(&s, "pid")), ("signalled", pid));
    let e = c.next_event(&mut ev);
    assert_eq!(int(&e, "signaled"), libc::SIGTERM as i64, "{e:?}");
    // the grandchild got the group's SIGTERM too: no sleep 60 left under it
    assert!(r.wait_for(
        || !std::fs::read_dir("/proc").unwrap().flatten().any(|p| {
            std::fs::read_to_string(p.path().join("stat"))
                .ok()
                .and_then(|st| session_of_stat(&st))
                == Some(pid)
        }),
        Duration::from_secs(5)
    ));
}

fn session_of_stat(stat: &str) -> Option<i64> {
    let rest = &stat[stat.rfind(')')? + 1..];
    rest.split_whitespace().nth(3)?.parse().ok()
}

#[test]
fn a_reconnecting_client_attaches_and_gets_the_exit() {
    let r = Running::start(&[]);
    let mut ev = Vec::new();
    let pid = {
        let first = r.client();
        let a = first.ask(
            r#"{"id":1,"op":"spawn","slot":"svc","argv":["/bin/sleep","60"]}"#,
            &mut ev,
        );
        int(&a, "pid")
        // the first client hangs up here; the service stays
    };
    let second = r.client();
    let a = second.ask(r#"{"id":1,"op":"attach","slot":"svc"}"#, &mut ev);
    assert_eq!((state(&a), int(&a, "pid")), ("running", pid));
    let again = second.ask(
        r#"{"id":2,"op":"spawn","slot":"svc","argv":["/bin/sleep","60"]}"#,
        &mut ev,
    );
    assert_eq!(
        (state(&again), int(&again, "pid")),
        ("running", pid),
        "not a second one"
    );
    unsafe { libc::kill(pid as i32, libc::SIGKILL) };
    let e = second.next_event(&mut ev);
    assert_eq!((int(&e, "pid"), int(&e, "signaled")), (pid, 9));
    // respawned within its backoff: deferred, then started by itself
    let d = second.ask(
        r#"{"id":3,"op":"spawn","slot":"svc","argv":["/bin/sleep","60"]}"#,
        &mut ev,
    );
    assert!(["deferred", "started"].contains(&state(&d)), "{d:?}");
    if state(&d) == "deferred" {
        assert!(int(&d, "in_ms") <= 100);
        let s = second.next_event(&mut ev);
        assert_eq!(
            s.get("event").and_then(Json::as_str),
            Some("started"),
            "{s:?}"
        );
    }
}

#[test]
fn failures_before_exec_are_answered_with_the_step() {
    let r = Running::start(&[]);
    let c = r.client();
    let mut ev = Vec::new();
    let a = c.ask(
        r#"{"id":1,"op":"spawn","slot":"nope","argv":["/nonexistent/binary"]}"#,
        &mut ev,
    );
    assert!(error(&a).starts_with("exec: No such file"), "{a:?}");
    let b = c.ask(
        r#"{"id":2,"op":"spawn","slot":"nodir","argv":["/bin/true"],"cwd":"/nonexistent/dir"}"#,
        &mut ev,
    );
    assert!(error(&b).starts_with("chdir: "), "{b:?}");
    if unsafe { libc::geteuid() } != 0 {
        // a user switch needs root: this run is unprivileged
        let u = c.ask(
            r#"{"id":3,"op":"spawn","slot":"asroot","argv":["/bin/true"],"user":"root"}"#,
            &mut ev,
        );
        assert!(
            error(&u).starts_with("setgroups: Operation not permitted"),
            "{u:?}"
        );
    }
    let v = c.ask(
        r#"{"id":4,"op":"spawn","slot":"ghost","argv":["/bin/true"],"user":"no-such-user-here"}"#,
        &mut ev,
    );
    assert_eq!(error(&v), "no user no-such-user-here");
    let w = c.ask(
        r#"{"id":5,"op":"spawn","slot":"console","argv":["/bin/true"]}"#,
        &mut ev,
    );
    assert!(error(&w).contains("PID 1's own slot"));
    assert!(
        ev.is_empty(),
        "no events for spawns that never started: {ev:?}"
    );
}

#[test]
fn poweroff_on_the_socket_powers_off() {
    let mut r = Running::start(&[]);
    let c = r.client();
    let mut ev = Vec::new();
    c.ask(
        r#"{"id":1,"op":"spawn","slot":"svc","argv":["/bin/sleep","60"]}"#,
        &mut ev,
    );
    let a = c.ask(r#"{"id":2,"op":"poweroff"}"#, &mut ev);
    assert_eq!(state(&a), "shutting-down");
    let start = Instant::now();
    let status = loop {
        if let Some(s) = r.child.try_wait().unwrap() {
            break s;
        }
        assert!(start.elapsed() < Duration::from_secs(10), "{}", r.log());
        std::thread::sleep(Duration::from_millis(20));
    };
    assert!(status.success());
    assert!(
        r.log().contains("control: power off: sending SIGTERM"),
        "{}",
        r.log()
    );
    assert!(r.log().contains("would reboot(2): power off"));
}

#[test]
fn the_supervisor_talks_on_fd_3() {
    // a shell supervisor: write one framed query on fd 3, read the reply
    let dir = scratch();
    let script = dir.join("sup.sh");
    let out = dir.join("reply");
    let env_out = dir.join("env");
    std::fs::write(
        &script,
        format!(
            "echo \"$SALMON_INIT_FD\" > {env}\nprintf '\\000\\000\\000\\025{{\"id\":1,\"op\":\"query\"}}' >&3\n/usr/bin/timeout 3 /bin/cat <&3 > {out}\nexec /bin/sleep 600\n",
            env = env_out.display(),
            out = out.display()
        ),
    )
    .unwrap();
    let conf = dir.join("salmon-init.conf");
    std::fs::write(
        &conf,
        format!(
            "[slot.supervisor]\ncommand = /bin/sh {}\n",
            script.display()
        ),
    )
    .unwrap();
    let r = Running::start_in(dir.clone(), &["--conf", conf.to_str().unwrap()]);
    assert!(
        r.wait_for(
            || out.exists()
                && std::fs::metadata(&out)
                    .map(|m| m.len() > 4)
                    .unwrap_or(false),
            Duration::from_secs(8)
        ),
        "no reply on fd 3: {}",
        r.log()
    );
    assert_eq!(std::fs::read_to_string(&env_out).unwrap().trim(), "3");
    let bytes = std::fs::read(&out).unwrap();
    let reply = json::parse(unframe(&bytes).unwrap()).unwrap();
    assert_eq!(state(&reply), "slots", "{reply:?}");
    let names: Vec<&str> = reply
        .get("slots")
        .and_then(Json::as_arr)
        .unwrap()
        .iter()
        .filter_map(|s| s.get("slot").and_then(Json::as_str))
        .collect();
    assert_eq!(names, ["console", "supervisor"]);
}
