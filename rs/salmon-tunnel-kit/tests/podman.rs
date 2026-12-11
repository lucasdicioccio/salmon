//! Layer 2: the sidecar shape under rootless podman, with nothing privileged.
//!
//! An unmodified `nginx:alpine` container; the kit in a second container
//! sharing its network namespace (`--network container:`), with every
//! capability dropped; and a stand-in edge (this test binary again, running
//! the ignored `edge_probe` case) in a third container in the same namespace,
//! which dials the kit over WireGuard on 127.0.0.1:51820 and asks the kit's
//! tunnel address for `/`. The page must be nginx's.
//!
//! Everything stays inside the containers' namespace: no port is published
//! and nothing binds on the host. Skipped loudly without podman or without the
//! images present locally (nothing is pulled): `nginx:alpine`, and a glibc
//! image to run the two Rust binaries in (`SALMON_KIT_TEST_IMAGE`, default
//! `docker.io/library/debian:bookworm-slim`).

mod common;

use base64::Engine as _;
use common::{public, random_key, Edge, KIT_ADDR};
use smoltcp::socket::tcp;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

const KIT: &str = env!("CARGO_BIN_EXE_salmon-tunnel-kit");
const NGINX: &str = "docker.io/library/nginx:alpine";
const EDGE_PORT: u16 = 51820;

fn b64(k: &[u8; 32]) -> String {
    base64::engine::general_purpose::STANDARD.encode(k)
}

fn podman(args: &[&str]) -> std::process::Output {
    Command::new("podman").args(args).stdin(Stdio::null()).output().expect("podman runs")
}

fn image_present(image: &str) -> bool {
    podman(&["image", "exists", image]).status.success()
}

struct Containers(Vec<String>);

impl Drop for Containers {
    fn drop(&mut self) {
        for c in &self.0 {
            let _ = podman(&["rm", "-f", "-t", "0", c]);
        }
    }
}

struct Dir(PathBuf);

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[test]
fn layer2_sidecar_in_front_of_nginx() {
    let runner = std::env::var("SALMON_KIT_TEST_IMAGE").unwrap_or_else(|_| "docker.io/library/debian:bookworm-slim".into());
    if Command::new("podman").arg("--version").stdin(Stdio::null()).output().is_err() {
        eprintln!("SKIPPED layer2_sidecar_in_front_of_nginx: podman is not installed");
        return;
    }
    for image in [NGINX, runner.as_str()] {
        if !image_present(image) {
            eprintln!("SKIPPED layer2_sidecar_in_front_of_nginx: image {image} is not present locally (nothing is pulled; set SALMON_KIT_TEST_IMAGE to a local glibc image)");
            return;
        }
    }

    let dir = Dir(std::env::temp_dir().join(format!("salmon-tunnel-kit-l2-{}", std::process::id())));
    let _ = std::fs::remove_dir_all(&dir.0);
    std::fs::create_dir_all(&dir.0).unwrap();
    let kit_key = random_key();
    let edge_key = random_key();
    let join = serde_json::json!({
        "version": 1,
        "endpoint": format!("127.0.0.1:{EDGE_PORT}"),
        "edge_public_key": b64(&public(&edge_key)),
        "address": KIT_ADDR.to_string(),
        "subnet": "10.77.0.0/24",
        "keepalive_seconds": 25,
        "ports": [80]
    });
    let w = |name: &str, s: String| std::fs::write(dir.0.join(name), s).unwrap();
    w("join.json", join.to_string());
    w("private.key", b64(&kit_key) + "\n");
    w("edge.key", b64(&edge_key));
    w("kit.pub", b64(&public(&kit_key)));
    // the files are read by the containers' user, mapped from ours
    let mount = format!("{}:/run/tunnel:ro,Z", dir.0.display());

    let tag = format!("salmon-kit-l2-{}", std::process::id());
    let app = format!("{tag}-app");
    let kit = format!("{tag}-kit");
    let mut containers = Containers(vec![]);

    let out = podman(&["run", "-d", "--name", &app, NGINX]);
    assert!(out.status.success(), "nginx: {}", String::from_utf8_lossy(&out.stderr));
    containers.0.push(app.clone());

    let net = format!("container:{app}");
    let kit_mount = format!("{KIT}:/usr/local/bin/salmon-tunnel-kit:ro");
    let out = podman(&[
        "run", "-d", "--name", &kit, "--network", &net, "--cap-drop", "all",
        "--security-opt", "no-new-privileges", "--read-only",
        "-v", &kit_mount, "-v", &mount, &runner,
        "salmon-tunnel-kit", "--config", "/run/tunnel/join.json", "--key-file", "/run/tunnel/private.key",
    ]);
    assert!(out.status.success(), "kit: {}", String::from_utf8_lossy(&out.stderr));
    containers.0.push(kit.clone());

    let me = std::env::current_exe().unwrap();
    let probe_mount = format!("{}:/probe:ro", me.display());
    let edge = podman(&[
        "run", "--rm", "--network", &net, "--cap-drop", "all", "--security-opt", "no-new-privileges",
        "-e", "SALMON_KIT_EDGE_DIR=/run/tunnel", "-v", &probe_mount, "-v", &mount, &runner,
        "/probe", "--ignored", "--exact", "edge_probe", "--nocapture",
    ]);
    let edge_out = String::from_utf8_lossy(&edge.stdout).to_string() + &String::from_utf8_lossy(&edge.stderr);
    let kit_log = podman(&["logs", &kit]);
    let kit_log = String::from_utf8_lossy(&kit_log.stdout).to_string() + &String::from_utf8_lossy(&kit_log.stderr);
    assert!(edge.status.success(), "edge probe failed:\n{edge_out}\nkit log:\n{kit_log}");
    assert!(edge_out.contains("Welcome to nginx!"), "not nginx's page:\n{edge_out}\nkit log:\n{kit_log}");
    assert!(kit_log.contains("started: edge 127.0.0.1:51820"), "{kit_log}");
    assert!(!kit_log.contains(&b64(&kit_key)[..12]), "the key is in the kit's log");
}

/// The edge stand-in, run inside the shared namespace by the case above.
/// A no-op when run on its own.
#[test]
#[ignore]
fn edge_probe() {
    let Ok(dir) = std::env::var("SALMON_KIT_EDGE_DIR") else { return };
    let read = |name: &str| -> [u8; 32] {
        let s = std::fs::read_to_string(Path::new(&dir).join(name)).unwrap();
        base64::engine::general_purpose::STANDARD.decode(s.trim()).unwrap().try_into().unwrap()
    };
    let mut edge = Edge::bound(read("edge.key"), read("kit.pub"), &format!("127.0.0.1:{EDGE_PORT}"));
    // the kit started first and is retrying its handshake: wait for it
    edge.until(Duration::from_secs(30), "the kit's handshake", |e| e.peer_known());
    let h = edge.connect(80);
    edge.until(Duration::from_secs(10), "the connection", |e| e.sock(h).state() == tcp::State::Established);
    let request = b"GET / HTTP/1.0\r\nHost: blog.tun.test\r\n\r\n";
    assert_eq!(edge.sock(h).send_slice(request).unwrap(), request.len());
    let mut got = vec![];
    let start = Instant::now();
    loop {
        assert!(start.elapsed() < Duration::from_secs(20), "no complete answer: {}", String::from_utf8_lossy(&got));
        edge.step();
        let s = edge.sock(h);
        let mut buf = [0u8; 8192];
        while s.can_recv() {
            let n = s.recv_slice(&mut buf).unwrap();
            got.extend_from_slice(&buf[..n]);
        }
        if !s.may_recv() && matches!(s.state(), tcp::State::CloseWait | tcp::State::Closed | tcp::State::TimeWait | tcp::State::LastAck) {
            break;
        }
        std::thread::sleep(Duration::from_millis(2));
    }
    println!("{}", String::from_utf8_lossy(&got));
}
