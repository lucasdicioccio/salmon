//! The binary: arguments, `--check`, and the wrapper mode (the child's exit
//! status, its stdin, signals passed on). The edge here is a UDP port nobody
//! answers on: these cases are about the process, not the tunnel.

use base64::Engine as _;
use std::net::UdpSocket;
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

const KIT: &str = env!("CARGO_BIN_EXE_salmon-tunnel-kit");
const KEY_BYTES: [u8; 32] = [42u8; 32];

struct Files {
    dir: PathBuf,
    _edge: UdpSocket,
}

impl Files {
    fn new(tag: &str) -> Files {
        Files::with_endpoint(tag, |edge| edge.local_addr().unwrap().to_string())
    }

    fn with_endpoint(tag: &str, endpoint: impl Fn(&UdpSocket) -> String) -> Files {
        let dir = std::env::temp_dir().join(format!("salmon-tunnel-kit-{tag}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        // a bound socket that never answers: the kit's handshakes go nowhere
        let edge = UdpSocket::bind("127.0.0.1:0").unwrap();
        let join = serde_json::json!({
            "version": 1,
            "endpoint": endpoint(&edge),
            "edge_public_key": base64::engine::general_purpose::STANDARD.encode([1u8; 32]),
            "address": "10.77.0.20",
            "subnet": "10.77.0.0/24",
            "keepalive_seconds": 25,
            "ports": [8080]
        });
        std::fs::write(dir.join("join.json"), join.to_string()).unwrap();
        std::fs::write(dir.join("private.key"), format!("{}\n", key_b64())).unwrap();
        Files { dir, _edge: edge }
    }

    fn kit(&self) -> Command {
        let mut c = Command::new(KIT);
        c.arg("--config").arg(self.dir.join("join.json")).arg("--key-file").arg(self.dir.join("private.key"));
        c
    }
}

impl Drop for Files {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

fn key_b64() -> String {
    base64::engine::general_purpose::STANDARD.encode(KEY_BYTES)
}

fn assert_no_key(text: &str) {
    assert!(!text.contains(&key_b64()), "the private key is in the output:\n{text}");
    assert!(!text.contains(&key_b64()[..12]), "part of the private key is in the output:\n{text}");
}

#[test]
fn check_prints_the_plan_and_not_the_key() {
    let f = Files::new("check");
    let out = f.kit().arg("--check").output().unwrap();
    assert!(out.status.success());
    let text = String::from_utf8_lossy(&out.stdout).to_string() + &String::from_utf8_lossy(&out.stderr);
    assert!(text.contains("tunnel address 10.77.0.20, ports 8080 to 127.0.0.1, keepalive 25s"), "{text}");
    assert_no_key(&text);
}

#[test]
fn check_shows_a_remapped_port() {
    let f = Files::new("check-remap");
    let path = f.dir.join("join.json");
    let mut join: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
    join["ports"] = serde_json::json!([8080, {"port": 9000, "local_port": 3000}]);
    std::fs::write(&path, join.to_string()).unwrap();
    let out = f.kit().arg("--check").output().unwrap();
    let text = String::from_utf8_lossy(&out.stdout).to_string() + &String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{text}");
    assert!(text.contains("ports 8080,9000->3000 to 127.0.0.1"), "{text}");
}

#[test]
fn a_key_as_an_argument_is_refused_without_echoing_it() {
    let f = Files::new("argv");
    let out = Command::new(KIT)
        .arg("--config")
        .arg(f.dir.join("join.json"))
        .arg("--key")
        .arg(key_b64())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2));
    let text = String::from_utf8_lossy(&out.stderr).to_string();
    assert!(text.contains("is not one this kit takes (not shown)"), "{text}");
    assert_no_key(&text);
    let out = Command::new(KIT).arg("--config").arg(f.dir.join("join.json")).output().unwrap();
    assert_eq!(out.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&out.stderr).contains("--key-file is required"));
}

#[test]
fn a_bad_key_file_is_refused_without_echoing_it() {
    let f = Files::new("badkey");
    let content = format!("{} trailing-word", key_b64());
    std::fs::write(f.dir.join("private.key"), &content).unwrap();
    let out = f.kit().arg("--check").output().unwrap();
    assert_eq!(out.status.code(), Some(2));
    let text = String::from_utf8_lossy(&out.stderr).to_string();
    assert!(text.contains("more than one word"), "{text}");
    assert_no_key(&text);
    assert!(!text.contains("trailing-word"));
}

#[test]
fn wrapper_exits_with_the_service_status() {
    let f = Files::new("status");
    let out = f.kit().args(["--", "sh", "-c", "exit 3"]).output().unwrap();
    assert_eq!(out.status.code(), Some(3));
    let text = String::from_utf8_lossy(&out.stderr).to_string();
    assert!(text.contains("started: edge 127.0.0.1:"), "{text}");
    assert_no_key(&text);
}

#[test]
fn the_service_does_not_inherit_stdin() {
    let f = Files::new("stdin");
    // `cat` would wait on an inherited stdin the test keeps open
    let mut child = f
        .kit()
        .args(["--", "sh", "-c", "cat; exit 0"])
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    let _held_open = child.stdin.take().unwrap();
    let start = Instant::now();
    loop {
        if let Some(s) = child.try_wait().unwrap() {
            assert_eq!(s.code(), Some(0));
            break;
        }
        if start.elapsed() > Duration::from_secs(10) {
            let _ = child.kill();
            panic!("the service is reading the kit's stdin");
        }
        std::thread::sleep(Duration::from_millis(20));
    }
}

#[test]
fn sigterm_reaches_the_service() {
    let f = Files::new("sigterm");
    let marker = f.dir.join("got-term");
    let script = format!("trap 'touch {} ; exit 0' TERM; while :; do sleep 0.1; done", marker.display());
    let mut child = f.kit().args(["--", "sh", "-c", &script]).stderr(Stdio::null()).spawn().unwrap();
    std::thread::sleep(Duration::from_millis(500));
    unsafe { libc::kill(child.id() as libc::pid_t, libc::SIGTERM) };
    let start = Instant::now();
    let status = loop {
        if let Some(s) = child.try_wait().unwrap() {
            break s;
        }
        if start.elapsed() > Duration::from_secs(10) {
            let _ = child.kill();
            panic!("the kit did not stop on SIGTERM");
        }
        std::thread::sleep(Duration::from_millis(20));
    };
    assert_eq!(status.code(), Some(0));
    assert!(marker.exists(), "the service never saw the SIGTERM");
}

#[test]
fn sidecar_stops_on_sigterm() {
    let f = Files::new("sidecar");
    let mut child = f.kit().stderr(Stdio::piped()).spawn().unwrap();
    std::thread::sleep(Duration::from_millis(500));
    unsafe { libc::kill(child.id() as libc::pid_t, libc::SIGTERM) };
    let out = {
        let start = Instant::now();
        loop {
            if child.try_wait().unwrap().is_some() {
                break child.wait_with_output().unwrap();
            }
            if start.elapsed() > Duration::from_secs(10) {
                let _ = child.kill();
                panic!("the sidecar did not stop on SIGTERM");
            }
            std::thread::sleep(Duration::from_millis(20));
        }
    };
    assert!(out.status.success());
    let text = String::from_utf8_lossy(&out.stderr).to_string();
    assert!(text.contains("signal 15, stopping"), "{text}");
    assert_no_key(&text);
}

/// A name in `endpoint` is resolved by the system at start, and the log says
/// which address it gave (`localhost`: no DNS server is asked).
#[test]
fn a_named_endpoint_is_resolved_and_logged() {
    let f = Files::with_endpoint("named", |edge| format!("localhost:{}", edge.local_addr().unwrap().port()));
    let mut child = f.kit().stderr(Stdio::piped()).spawn().unwrap();
    std::thread::sleep(Duration::from_millis(500));
    unsafe { libc::kill(child.id() as libc::pid_t, libc::SIGTERM) };
    let start = Instant::now();
    while child.try_wait().unwrap().is_none() {
        if start.elapsed() > Duration::from_secs(10) {
            let _ = child.kill();
            panic!("the sidecar did not stop on SIGTERM");
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    let out = child.wait_with_output().unwrap();
    let text = String::from_utf8_lossy(&out.stderr).to_string();
    assert!(out.status.success(), "{text}");
    assert!(text.contains("edge localhost:") && text.contains(" resolves to "), "{text}");
    // the status line names the address beside the name
    assert!(text.contains("signal 15, stopping; edge localhost:"), "{text}");
    assert!(text.contains(" (127.0.0.1:") || text.contains(" ([::1]:"), "{text}");
    assert_no_key(&text);
}
