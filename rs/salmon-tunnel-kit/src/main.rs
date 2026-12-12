//! salmon-tunnel-kit --config join.json --key-file private.key [--check] [-- COMMAND ARGS...]
//!
//! With no COMMAND (the sidecar mode) it runs until SIGTERM/SIGINT. With a
//! COMMAND (the wrapper mode) it starts the service as its child, stdin from
//! /dev/null, passes SIGTERM/SIGINT/SIGHUP on to it, and exits with its
//! status when it exits. `--check` reads both files, says what it would do
//! and exits.

use salmon_tunnel_kit::{join, key, kit};
use std::os::unix::process::{CommandExt, ExitStatusExt};
use std::path::PathBuf;
use std::process::{Command, ExitCode, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{mpsc, Arc};
use std::time::{Duration, Instant};

const USAGE: &str = "usage: salmon-tunnel-kit --config JOIN_JSON --key-file KEY_FILE [--check] [-- COMMAND ARGS...]";
const REPORT_EVERY: Duration = Duration::from_secs(60);

struct Args {
    config: PathBuf,
    key_file: PathBuf,
    check: bool,
    command: Vec<String>,
}

fn parse_args(argv: Vec<String>) -> Result<Args, String> {
    let mut config = None;
    let mut key_file = None;
    let mut check = false;
    let mut it = argv.into_iter().enumerate();
    let mut command = vec![];
    while let Some((i, a)) = it.next() {
        match a.as_str() {
            "--config" => config = Some(it.next().ok_or("--config needs a path")?.1),
            "--key-file" => key_file = Some(it.next().ok_or("--key-file needs a path")?.1),
            "--check" => check = true,
            "-h" | "--help" => return Err(String::new()),
            "--" => {
                command = it.map(|(_, a)| a).collect();
                break;
            }
            // The argument is not echoed: a key pasted on the command line
            // must not be copied into the log as well.
            _ => return Err(format!("argument {} is not one this kit takes (not shown)", i + 1)),
        }
    }
    Ok(Args {
        config: config.ok_or("--config is required")?.into(),
        key_file: key_file.ok_or("--key-file is required (the key is only ever read from a file)")?.into(),
        check,
        command,
    })
}

fn log(msg: &str) {
    eprintln!("salmon-tunnel-kit: {msg}");
}

fn main() -> ExitCode {
    let args = match parse_args(std::env::args().skip(1).collect()) {
        Ok(a) => a,
        Err(e) => {
            if !e.is_empty() {
                log(&e);
            }
            eprintln!("{USAGE}");
            return ExitCode::from(2);
        }
    };
    let join = match std::fs::read_to_string(&args.config) {
        Err(e) => {
            log(&format!("config {}: {}", args.config.display(), e.kind()));
            return ExitCode::from(2);
        }
        Ok(text) => match join::parse(&text) {
            Ok(j) => j,
            Err(problems) => {
                for p in problems {
                    log(&format!("config {}: {p}", args.config.display()));
                }
                return ExitCode::from(2);
            }
        },
    };
    let key = match key::read(&args.key_file) {
        Ok(k) => k,
        Err(e) => {
            log(&e);
            return ExitCode::from(2);
        }
    };
    let ports: Vec<String> = join.ports.iter().map(|f| f.to_string()).collect();
    let summary = format!(
        "edge {}, tunnel address {}, ports {} to 127.0.0.1, keepalive {}, public key {}",
        join.endpoint,
        join.address,
        ports.join(","),
        join.keepalive_seconds.map_or("off".to_string(), |s| format!("{s}s")),
        key.public_base64(),
    );
    if args.check {
        println!("{summary}");
        return ExitCode::SUCCESS;
    }
    // Block the signals in every thread; one thread waits for them. The
    // child gets an empty mask back in `pre_exec`.
    let signals = signal_set();
    unsafe { libc::pthread_sigmask(libc::SIG_BLOCK, &signals, std::ptr::null_mut()) };

    let endpoint = join.endpoint.clone();
    let mut tunnel = match kit::Kit::new(join, &key) {
        Ok(k) => k,
        Err(e) => {
            log(&format!("edge {endpoint}: {e}"));
            return ExitCode::from(1);
        }
    };
    drop(key);
    if kit::is_literal(&endpoint) {
        log(&format!("started: {summary}"));
    } else {
        // a name: looked up again while the session is stale (kit.rs)
        log(&format!("started: {summary}; edge {endpoint} resolves to {}", tunnel.edge()));
    }
    let stats = tunnel.stats();
    let stop = Arc::new(AtomicBool::new(false));
    let (done_tx, done_rx) = mpsc::channel();
    {
        let stop = stop.clone();
        std::thread::spawn(move || {
            let r = tunnel.run(&stop);
            let _ = done_tx.send(r);
        });
    }

    let child = if args.command.is_empty() {
        None
    } else {
        let mut cmd = Command::new(&args.command[0]);
        cmd.args(&args.command[1..]).stdin(Stdio::null());
        unsafe {
            cmd.pre_exec(|| {
                let mut empty: libc::sigset_t = std::mem::zeroed();
                libc::sigemptyset(&mut empty);
                libc::pthread_sigmask(libc::SIG_SETMASK, &empty, std::ptr::null_mut());
                Ok(())
            });
        }
        match cmd.spawn() {
            Ok(c) => Some(c),
            Err(e) => {
                log(&format!("could not start {:?}: {e}", args.command[0]));
                return ExitCode::from(127);
            }
        }
    };
    let child_pid = child.as_ref().map(|c| c.id() as libc::pid_t);

    let (sig_tx, sig_rx) = mpsc::channel();
    std::thread::spawn(move || loop {
        let mut sig: libc::c_int = 0;
        if unsafe { libc::sigwait(&signals, &mut sig) } == 0 {
            if let Some(pid) = child_pid {
                unsafe { libc::kill(pid, sig) };
            }
            if sig_tx.send(sig).is_err() {
                return;
            }
        }
    });

    let mut child = child;
    let mut last_report = Instant::now();
    loop {
        if let Some(c) = child.as_mut() {
            if let Ok(Some(status)) = c.try_wait() {
                stop.store(true, Ordering::Relaxed);
                log(&format!("service exited ({status}); {}", kit::status_line(&endpoint, &stats)));
                let code = status.code().unwrap_or_else(|| 128 + status.signal().unwrap_or(0));
                return ExitCode::from(code as u8);
            }
        }
        if let Ok(sig) = sig_rx.try_recv() {
            if child.is_none() {
                stop.store(true, Ordering::Relaxed);
                log(&format!("signal {sig}, stopping; {}", kit::status_line(&endpoint, &stats)));
                return ExitCode::SUCCESS;
            }
            // wrapper: the child got it, and its exit ends the kit
        }
        match done_rx.recv_timeout(Duration::from_millis(100)) {
            Ok(Ok(())) | Err(mpsc::RecvTimeoutError::Timeout) => {}
            Ok(Err(e)) => {
                log(&format!("the tunnel stopped: {e}"));
                if let (Some(c), Some(pid)) = (child.as_mut(), child_pid) {
                    unsafe { libc::kill(pid, libc::SIGTERM) };
                    let _ = c.wait();
                }
                return ExitCode::from(1);
            }
            Err(mpsc::RecvTimeoutError::Disconnected) => {
                log("the tunnel thread ended");
                return ExitCode::from(1);
            }
        }
        if last_report.elapsed() >= REPORT_EVERY {
            last_report = Instant::now();
            log(&kit::status_line(&endpoint, &stats));
        }
    }
}

fn signal_set() -> libc::sigset_t {
    unsafe {
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&mut set);
        libc::sigaddset(&mut set, libc::SIGTERM);
        libc::sigaddset(&mut set, libc::SIGINT);
        libc::sigaddset(&mut set, libc::SIGHUP);
        set
    }
}
