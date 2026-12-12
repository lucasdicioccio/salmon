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
//!
//! The images of `docker/`, when built (locally, never pulled or pushed):
//! with `SALMON_KIT_TEST_KIT_IMAGE` set (e.g. `localhost/salmon-tunnel-kit`,
//! from `docker/Dockerfile`), the sidecar is that image as `compose.yaml`
//! runs it (its own entrypoint, every capability dropped, read-only root, no
//! new privileges, the key at `/run/secrets/tunnel_key`) instead of the host
//! build bind-mounted into the glibc image. With `SALMON_KIT_TEST_WRAPPER_IMAGE`
//! set (built from `docker/Dockerfile.wrapper`), a second case runs that one
//! image, the kit as entrypoint starting nginx as its child, and asks it for
//! the page the same way. Unset, the first case uses the host build and the
//! second is skipped loudly.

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
        // newest first: the kit is on the app's network namespace, and podman refuses
        // to remove the app while it has a dependent (that left every app running)
        for c in self.0.iter().rev() {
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
    sidecar_case("layer2_sidecar_in_front_of_nginx", serde_json::json!([80]), 80, "l2");
}

/// The same, with nginx's port 80 behind tunnel port 8080 (`{"port": 8080,
/// "local_port": 80}`): the edge dials 8080, the kit splices it to
/// `127.0.0.1:80`, and nothing listens on 8080 in the namespace.
#[test]
fn layer2_sidecar_remapped_port() {
    sidecar_case("layer2_sidecar_remapped_port", serde_json::json!([{"port": 8080, "local_port": 80}]), 8080, "l2r");
}

fn sidecar_case(case: &str, ports: serde_json::Value, dial: u16, short: &str) {
    let runner = std::env::var("SALMON_KIT_TEST_IMAGE").unwrap_or_else(|_| "docker.io/library/debian:bookworm-slim".into());
    if Command::new("podman").arg("--version").stdin(Stdio::null()).output().is_err() {
        eprintln!("SKIPPED {case}: podman is not installed");
        return;
    }
    for image in [NGINX, runner.as_str()] {
        if !image_present(image) {
            eprintln!("SKIPPED {case}: image {image} is not present locally (nothing is pulled; set SALMON_KIT_TEST_IMAGE to a local glibc image)");
            return;
        }
    }

    let kit_image = std::env::var("SALMON_KIT_TEST_KIT_IMAGE").ok();
    match kit_image.as_deref() {
        Some(image) if !image_present(image) => {
            panic!("SALMON_KIT_TEST_KIT_IMAGE={image} is not present locally (build docker/Dockerfile; nothing is pulled)")
        }
        Some(image) => eprintln!("{case}: the sidecar is the image {image}"),
        None => eprintln!("{case}: the sidecar is the host build in {runner} (SALMON_KIT_TEST_KIT_IMAGE unset)"),
    }

    let dir = Dir(std::env::temp_dir().join(format!("salmon-tunnel-kit-{short}-{}", std::process::id())));
    let _ = std::fs::remove_dir_all(&dir.0);
    std::fs::create_dir_all(&dir.0).unwrap();
    let kit_key = write_kit_files(&dir.0, ports);
    // the files are read by the containers' user, mapped from ours
    let mount = format!("{}:/run/tunnel:ro,Z", dir.0.display());

    let tag = format!("salmon-kit-{short}-{}", std::process::id());
    let app = format!("{tag}-app");
    let kit = format!("{tag}-kit");
    let mut containers = Containers(vec![]);

    let out = podman(&["run", "-d", "--name", &app, NGINX]);
    assert!(out.status.success(), "nginx: {}", String::from_utf8_lossy(&out.stderr));
    containers.0.push(app.clone());

    let net = format!("container:{app}");
    let kit_mount = format!("{KIT}:/usr/local/bin/salmon-tunnel-kit:ro");
    let key_mount = format!("{}:/run/secrets/tunnel_key:ro,Z", dir.0.join("private.key").display());
    let join_mount = format!("{}:/run/tunnel/join.json:ro,Z", dir.0.join("join.json").display());
    let mut kit_args: Vec<&str> = vec![
        "run", "-d", "--name", &kit, "--network", &net, "--cap-drop", "all",
        "--security-opt", "no-new-privileges", "--read-only",
    ];
    match kit_image.as_deref() {
        // compose.yaml's shape: the image's own entrypoint, the key as a secret's path
        Some(image) => kit_args.extend([
            "-v", &join_mount, "-v", &key_mount, image,
            "--config", "/run/tunnel/join.json", "--key-file", "/run/secrets/tunnel_key",
        ]),
        None => kit_args.extend([
            "-v", &kit_mount, "-v", &mount, &runner,
            "salmon-tunnel-kit", "--config", "/run/tunnel/join.json", "--key-file", "/run/tunnel/private.key",
        ]),
    }
    let out = podman(&kit_args);
    assert!(out.status.success(), "kit: {}", String::from_utf8_lossy(&out.stderr));
    containers.0.push(kit.clone());

    probe_through(&net, &mount, &runner, &kit, &kit_key, dial);
}

/// Run the stand-in edge in NET (a `container:` network) on the files of
/// MOUNT, and check that it got nginx's page, dialling tunnel port DIAL,
/// through the kit whose logs are those of container KIT.
fn probe_through(net: &str, mount: &str, runner: &str, kit: &str, kit_key: &[u8; 32], dial: u16) {
    let me = std::env::current_exe().unwrap();
    let probe_mount = format!("{}:/probe:ro", me.display());
    let dial_env = format!("SALMON_KIT_EDGE_DIAL={dial}");
    let edge = podman(&[
        "run", "--rm", "--network", net, "--cap-drop", "all", "--security-opt", "no-new-privileges",
        "-e", "SALMON_KIT_EDGE_DIR=/run/tunnel", "-e", &dial_env, "-v", &probe_mount, "-v", mount, runner,
        "/probe", "--ignored", "--exact", "edge_probe", "--nocapture",
    ]);
    let edge_out = String::from_utf8_lossy(&edge.stdout).to_string() + &String::from_utf8_lossy(&edge.stderr);
    let kit_log = podman(&["logs", kit]);
    let kit_log = String::from_utf8_lossy(&kit_log.stdout).to_string() + &String::from_utf8_lossy(&kit_log.stderr);
    assert!(edge.status.success(), "edge probe failed:\n{edge_out}\nkit log:\n{kit_log}");
    assert!(edge_out.contains("Welcome to nginx!"), "not nginx's page:\n{edge_out}\nkit log:\n{kit_log}");
    assert!(kit_log.contains("started: edge 127.0.0.1:51820"), "{kit_log}");
    assert!(!kit_log.contains(&b64(kit_key)[..12]), "the key is in the kit's log");
}

/// The files of one kit and its stand-in edge, in DIR: `join.json`,
/// `private.key`, `edge.key`, `kit.pub`, with PORTS as `join.json`'s `ports`.
/// Returns the kit's key.
fn write_kit_files(dir: &Path, ports: serde_json::Value) -> [u8; 32] {
    let kit_key = random_key();
    let edge_key = random_key();
    let join = serde_json::json!({
        "version": 1,
        "endpoint": format!("127.0.0.1:{EDGE_PORT}"),
        "edge_public_key": b64(&public(&edge_key)),
        "address": KIT_ADDR.to_string(),
        "subnet": "10.77.0.0/24",
        "keepalive_seconds": 25,
        "ports": ports
    });
    let w = |name: &str, s: String| std::fs::write(dir.join(name), s).unwrap();
    w("join.json", join.to_string());
    w("private.key", b64(&kit_key) + "\n");
    w("edge.key", b64(&edge_key));
    w("kit.pub", b64(&public(&kit_key)));
    kit_key
}

/// `docker/Dockerfile.wrapper`'s image: one container, the kit its
/// entrypoint and nginx its child. The stand-in edge joins its namespace.
#[test]
fn layer2_wrapper_image() {
    let Ok(wrapper) = std::env::var("SALMON_KIT_TEST_WRAPPER_IMAGE") else {
        eprintln!("SKIPPED layer2_wrapper_image: SALMON_KIT_TEST_WRAPPER_IMAGE is not set (build docker/Dockerfile.wrapper locally and name it)");
        return;
    };
    let runner = std::env::var("SALMON_KIT_TEST_IMAGE").unwrap_or_else(|_| "docker.io/library/debian:bookworm-slim".into());
    if Command::new("podman").arg("--version").stdin(Stdio::null()).output().is_err() {
        eprintln!("SKIPPED layer2_wrapper_image: podman is not installed");
        return;
    }
    for image in [wrapper.as_str(), runner.as_str()] {
        if !image_present(image) {
            eprintln!("SKIPPED layer2_wrapper_image: image {image} is not present locally (nothing is pulled)");
            return;
        }
    }
    let dir = Dir(std::env::temp_dir().join(format!("salmon-tunnel-kit-l2w-{}", std::process::id())));
    let _ = std::fs::remove_dir_all(&dir.0);
    std::fs::create_dir_all(&dir.0).unwrap();
    let kit_key = write_kit_files(&dir.0, serde_json::json!([80]));
    let mount = format!("{}:/run/tunnel:ro,Z", dir.0.display());
    let key_mount = format!("{}:/run/secrets/tunnel_key:ro,Z", dir.0.join("private.key").display());

    let app = format!("salmon-kit-l2w-{}-app", std::process::id());
    let mut containers = Containers(vec![]);
    // nginx's master needs its usual capabilities (it binds :80 and drops to `nginx`)
    let out = podman(&["run", "-d", "--name", &app, "-v", &mount, "-v", &key_mount, &wrapper]);
    assert!(out.status.success(), "wrapper: {}", String::from_utf8_lossy(&out.stderr));
    containers.0.push(app.clone());

    probe_through(&format!("container:{app}"), &mount, &runner, &app, &kit_key, 80);

    // SIGTERM goes to the kit, which passes it on to nginx and exits with its status
    let out = podman(&["stop", "-t", "20", &app]);
    assert!(out.status.success(), "stop: {}", String::from_utf8_lossy(&out.stderr));
    let code = podman(&["inspect", "-f", "{{.State.ExitCode}}", &app]);
    let code = String::from_utf8_lossy(&code.stdout).trim().to_string();
    let log = podman(&["logs", &app]);
    let log = String::from_utf8_lossy(&log.stdout).to_string() + &String::from_utf8_lossy(&log.stderr);
    assert_eq!(code, "0", "the wrapper's exit status after SIGTERM:\n{log}");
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
    let dial: u16 = std::env::var("SALMON_KIT_EDGE_DIAL").ok().and_then(|p| p.parse().ok()).unwrap_or(80);
    let h = edge.connect(dial);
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
