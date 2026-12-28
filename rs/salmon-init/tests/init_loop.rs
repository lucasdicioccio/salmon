//! The PID 1 loop against the recording fake: boot order, the console's
//! respawn, the reaper, and the shutdown dispatch down to `reboot(2)`.

mod fake;

use std::time::Duration;

use fake::{Call, ConsoleSpec, Fake};
use proptest::prelude::*;
use salmon_init::config::FileRead;
use salmon_init::init::{Control, Init, Phase, Sources, KILL_GRACE, TERM_GRACE};
use salmon_init::sys::{ExitStatus, RebootCmd};

const MS: fn(u64) -> Duration = Duration::from_millis;
const S: fn(u64) -> Duration = Duration::from_secs;

fn init() -> Init {
    Init::new(vec!["/sbin/agetty".into(), "ttyS0".into()])
}

/// Boot, then tick until `reboot(2)` returns or `limit` turns have run.
fn run(fake: &mut Fake, limit: usize) -> (Init, Option<RebootCmd>) {
    let mut i = init();
    i.boot(fake);
    for _ in 0..limit {
        if let Control::Rebooted(cmd) = i.tick(fake) {
            return (i, Some(cmd));
        }
    }
    (i, None)
}

/// Tick until the virtual clock passes `until`.
fn run_until(fake: &mut Fake, until: Duration) -> Init {
    let mut i = init();
    i.boot(fake);
    while fake.clock < until {
        let _ = i.tick(fake);
    }
    i
}

#[test]
fn boot_runs_stage_zero_in_order_then_the_console() {
    let mut f = Fake::new();
    let mut i = init();
    i.boot(&mut f);
    let mut expected = vec![Call::Reboot(RebootCmd::DisableCad), Call::InstallSignals];
    for t in ["/proc", "/sys", "/dev", "/dev/pts", "/run"] {
        expected.push(Call::Mkdir(t.into()));
        expected.push(Call::Mount(t.into()));
    }
    expected.extend([Call::EnsureConsole, Call::LoopbackUp, Call::Spawn(100)]);
    assert_eq!(f.calls(), expected);
    assert_eq!(i.console().and_then(|s| s.pid), Some(100));
    assert!(f.logs.iter().any(|l| l == "stage 0 done, 0 step(s) failed"));
}

#[test]
fn mounts_already_in_place_are_left_alone() {
    let mut f = Fake::new();
    f.already_mounted = vec!["/proc", "/dev", "/run"];
    init().boot(&mut f);
    let mounted: Vec<Call> = f
        .calls()
        .into_iter()
        .filter(|c| matches!(c, Call::Mount(_)))
        .collect();
    assert_eq!(
        mounted,
        vec![Call::Mount("/sys".into()), Call::Mount("/dev/pts".into())]
    );
}

#[test]
fn eexist_and_ebusy_are_not_failures() {
    let mut f = Fake::new();
    f.mkdir_errno = Some(libc::EEXIST);
    f.mount_errno = Some(libc::EBUSY);
    init().boot(&mut f);
    assert!(
        f.logs.iter().any(|l| l == "stage 0 done, 0 step(s) failed"),
        "{:?}",
        f.logs
    );
}

#[test]
fn every_stage_zero_failure_is_reported_and_the_console_still_starts() {
    let mut f = Fake::new();
    f.cad_errno = Some(libc::EPERM);
    f.install_errno = Some(libc::EINVAL);
    f.mount_errno = Some(libc::EPERM);
    f.console_errno = Some(libc::ENOENT);
    f.lo_errno = Some(libc::ENODEV);
    let mut i = init();
    i.boot(&mut f);
    assert_eq!(f.calls().last(), Some(&Call::Spawn(100)));
    assert!(
        f.logs.iter().any(|l| l == "stage 0 done, 9 step(s) failed"),
        "{:?}",
        f.logs
    );
    assert!(f
        .logs
        .iter()
        .any(|l| l.contains("cannot mount sysfs on /sys")));
    assert!(f
        .logs
        .iter()
        .any(|l| l.contains("cannot disable ctrl-alt-del")));
    assert!(f.logs.iter().any(|l| l.contains("cannot bring lo up")));
}

#[test]
fn a_mkdir_failure_skips_that_mount_only() {
    let mut f = Fake::new();
    f.mkdir_errno = Some(libc::EROFS);
    init().boot(&mut f);
    assert!(!f.calls().iter().any(|c| matches!(c, Call::Mount(_))));
    assert_eq!(f.calls().last(), Some(&Call::Spawn(100)));
}

#[test]
fn a_crashing_console_is_respawned_with_a_capped_backoff_forever() {
    let mut f = Fake::new();
    f.console = ConsoleSpec {
        lifetime: Some(Duration::ZERO),
        ..ConsoleSpec::default()
    };
    run_until(&mut f, S(300));
    let spawns = f.spawns();
    let gaps: Vec<Duration> = spawns.windows(2).map(|w| w[1] - w[0]).collect();
    // 100ms, 200ms, ... doubling, then 30s for ever
    assert_eq!(&gaps[..5], &[MS(100), MS(200), MS(400), MS(800), MS(1600)]);
    assert!(gaps.windows(2).all(|w| w[0] <= w[1]), "{gaps:?}");
    assert!(gaps.iter().all(|g| *g <= S(30)));
    assert_eq!(*gaps.last().unwrap(), S(30));
    // never gave up: still respawning near the end of the window
    assert!(*spawns.last().unwrap() > S(260));
    assert!(
        f.logs.iter().any(|l| l.starts_with("!!! console:")),
        "the crash loop is shouted"
    );
}

#[test]
fn a_console_that_ran_long_enough_comes_back_at_the_initial_delay() {
    let mut f = Fake::new();
    f.console = ConsoleSpec {
        lifetime: Some(S(15)),
        ..ConsoleSpec::default()
    };
    run_until(&mut f, S(100));
    let spawns = f.spawns();
    assert!(spawns.len() >= 6);
    for w in spawns.windows(2) {
        assert_eq!(w[1] - w[0], S(15) + MS(100));
    }
}

#[test]
fn a_console_that_cannot_start_is_retried_forever() {
    let mut f = Fake::new();
    f.console = ConsoleSpec {
        spawn_fails: true,
        ..ConsoleSpec::default()
    };
    let i = run_until(&mut f, S(200));
    assert!(f.spawns().len() > 10);
    assert!(*f.spawns().last().unwrap() > S(150));
    assert_eq!(i.console().and_then(|s| s.pid), None);
}

#[test]
fn orphans_are_reaped_and_the_console_is_not_restarted_for_them() {
    let mut f = Fake::new();
    let a = f.orphan(MS(500));
    let b = f.orphan(S(2));
    let c = f.orphan(S(7));
    run_until(&mut f, S(10));
    let reaped: Vec<i32> = f.reaped.iter().map(|(p, _)| *p).collect();
    assert_eq!(reaped, vec![a, b, c]);
    assert_eq!(f.spawns().len(), 1);
    assert!(f
        .logs
        .iter()
        .any(|l| l == &format!("reaped pid {a}: exited 0")));
}

#[test]
fn each_shutdown_signal_maps_to_its_reboot_command() {
    for (sig, cmd) in [
        (libc::SIGTERM, RebootCmd::Restart),
        (libc::SIGINT, RebootCmd::Restart),
        (libc::SIGUSR1, RebootCmd::Halt),
        (libc::SIGUSR2, RebootCmd::PowerOff),
    ] {
        let mut f = Fake::new().at(S(3), sig);
        let (_, done) = run(&mut f, 100);
        assert_eq!(done, Some(cmd), "signal {sig}");
        let tail: Vec<Call> = f
            .calls()
            .into_iter()
            .skip_while(|c| !matches!(c, Call::KillEveryone(_)))
            .collect();
        assert_eq!(
            tail,
            vec![
                Call::KillEveryone(libc::SIGTERM),
                Call::KillEveryone(libc::SIGCONT),
                Call::Sync,
                Call::Reboot(cmd)
            ],
            "signal {sig}: everything went on SIGTERM, so no SIGKILL"
        );
        assert_eq!(
            f.spawns().len(),
            1,
            "the console is not restarted while shutting down"
        );
    }
}

#[test]
fn processes_that_ignore_sigterm_get_sigkill_after_the_grace_period() {
    let mut f = Fake::new().at(S(1), libc::SIGUSR2);
    f.console = ConsoleSpec {
        ignores_term: true,
        ..ConsoleSpec::default()
    };
    let (_, done) = run(&mut f, 100);
    assert_eq!(done, Some(RebootCmd::PowerOff));
    let when = |want: Call| f.calls.iter().find(|(_, c)| *c == want).map(|(t, _)| *t);
    let term = when(Call::KillEveryone(libc::SIGTERM)).unwrap();
    let kill = when(Call::KillEveryone(libc::SIGKILL)).unwrap();
    assert_eq!(kill - term, TERM_GRACE);
    assert!(when(Call::Sync).unwrap() >= kill);
    assert_eq!(
        f.reaped.last().map(|(_, s)| *s),
        Some(ExitStatus::Signaled(libc::SIGKILL))
    );
}

#[test]
fn processes_that_survive_sigkill_do_not_stop_the_reboot() {
    let mut f = Fake::new().at(S(1), libc::SIGTERM);
    f.console = ConsoleSpec {
        ignores_term: true,
        ignores_kill: true,
        ..ConsoleSpec::default()
    };
    let (_, done) = run(&mut f, 100);
    assert_eq!(done, Some(RebootCmd::Restart));
    let sync = f
        .calls
        .iter()
        .find(|(_, c)| *c == Call::Sync)
        .map(|(t, _)| *t)
        .unwrap();
    assert_eq!(sync, S(1) + TERM_GRACE + KILL_GRACE);
    assert!(f
        .logs
        .iter()
        .any(|l| l == "processes survived SIGKILL; going ahead"));
}

#[test]
fn a_failed_reboot_parks_pid_1_reaping_and_never_returns() {
    let mut f = Fake::new().at(S(1), libc::SIGUSR2).at(S(20), libc::SIGTERM);
    f.reboot_errno = Some(libc::EPERM);
    let orphan = f.orphan(S(30));
    let (i, done) = run(&mut f, 500);
    assert_eq!(done, None);
    assert_eq!(i.phase, Phase::Parked);
    assert!(
        f.reaped.iter().any(|(p, _)| *p == orphan),
        "still reaping after the failure"
    );
    let reboots = f
        .calls()
        .iter()
        .filter(|c| **c == Call::Reboot(RebootCmd::PowerOff))
        .count();
    assert_eq!(reboots, 1, "a later signal does not try again");
    assert!(f
        .logs
        .iter()
        .any(|l| l.contains("reboot(2) to power off failed")));
    assert_eq!(f.spawns().len(), 1, "parked: the console is not restarted");
}

#[test]
fn sighup_changes_nothing() {
    let mut f = Fake::new().at(S(1), libc::SIGHUP);
    let i = run_until(&mut f, S(5));
    assert_eq!(i.phase, Phase::Running);
    assert!(!f
        .calls()
        .iter()
        .any(|c| matches!(c, Call::KillEveryone(_) | Call::Sync)));
    assert!(f.logs.iter().any(|l| l == "SIGHUP: re-reading the config"));
}

#[test]
fn a_second_shutdown_signal_does_not_change_the_command() {
    let mut f = Fake::new().at(S(1), libc::SIGUSR1).at(S(2), libc::SIGUSR2);
    f.console = ConsoleSpec {
        ignores_term: true,
        ..ConsoleSpec::default()
    };
    let (_, done) = run(&mut f, 100);
    assert_eq!(done, Some(RebootCmd::Halt));
    let terms = f
        .calls()
        .iter()
        .filter(|c| **c == Call::KillEveryone(libc::SIGTERM))
        .count();
    assert_eq!(terms, 1);
}

#[test]
fn no_wait_is_longer_than_a_second() {
    // a lost SIGCHLD costs at most one second of zombie
    let mut f = Fake::new();
    let mut i = init();
    i.boot(&mut f);
    let mut last = f.clock;
    for _ in 0..50 {
        let _ = i.tick(&mut f);
        assert!(f.clock - last <= S(1));
        last = f.clock;
    }
}

fn shutdown_signal() -> impl Strategy<Value = (i32, RebootCmd)> {
    prop_oneof![
        Just((libc::SIGTERM, RebootCmd::Restart)),
        Just((libc::SIGINT, RebootCmd::Restart)),
        Just((libc::SIGUSR1, RebootCmd::Halt)),
        Just((libc::SIGUSR2, RebootCmd::PowerOff)),
    ]
}

proptest! {
    /// Whatever orphans come and go, and whatever the console does, a
    /// shutdown signal ends in exactly one `sync` then exactly one `reboot(2)`
    /// with its command, every orphan is reaped exactly once, and no process
    /// outlives PID 1 unless it survived SIGKILL.
    #[test]
    fn shutdown_always_reaches_reboot(
        orphans in proptest::collection::vec(0u64..20_000, 0..12),
        at in 0u64..20_000,
        (sig, cmd) in shutdown_signal(),
        lifetime in proptest::option::of(0u64..5_000),
        ignores_term in any::<bool>(),
    ) {
        let mut f = Fake::new().at(MS(at), sig);
        f.console = ConsoleSpec { lifetime: lifetime.map(MS), ignores_term, ..ConsoleSpec::default() };
        let pids: Vec<i32> = orphans.iter().map(|ms| f.orphan(MS(*ms))).collect();
        let (_, done) = run(&mut f, 10_000);
        prop_assert_eq!(done, Some(cmd));
        let calls = f.calls();
        let n = calls.len();
        prop_assert_eq!(&calls[n - 2..], &[Call::Sync, Call::Reboot(cmd)][..]);
        prop_assert_eq!(calls.iter().filter(|c| **c == Call::Sync).count(), 1);
        prop_assert!(f.children.is_empty(), "left: {:?}", f.children);
        for p in pids {
            prop_assert_eq!(f.reaped.iter().filter(|(q, _)| *q == p).count(), 1);
        }
        // nothing is spawned after the shutdown began
        let term = f.calls.iter().position(|(_, c)| *c == Call::KillEveryone(libc::SIGTERM)).unwrap();
        prop_assert!(!f.calls[term..].iter().any(|(_, c)| matches!(c, Call::Spawn(_))));
    }
}

// ---- milestone 2: the config file, the cmdline, the supervisor slot ----

const CONF: &str = "/etc/salmon-init.conf";
const CMDLINE: &str = "/proc/cmdline";
const SUP: &str = "/sbin/sup";
const GETTY: &str = "/sbin/agetty";

fn configured() -> Init {
    Init::with_sources(vec![GETTY.into(), "ttyS0".into()], Sources::pid1())
}

fn tick_until(i: &mut Init, f: &mut Fake, until: Duration) {
    while f.clock < until {
        let _ = i.tick(f);
    }
}

fn gaps(spawns: &[Duration]) -> Vec<Duration> {
    spawns.windows(2).map(|w| w[1] - w[0]).collect()
}

fn crashing() -> ConsoleSpec {
    ConsoleSpec {
        lifetime: Some(Duration::ZERO),
        ..ConsoleSpec::default()
    }
}

fn set_file(f: &mut Fake, path: &str, text: &str) {
    f.files.retain(|(p, _)| p != path);
    f.files
        .push((path.into(), FileRead::Bytes(text.as_bytes().to_vec())));
}

#[test]
fn with_no_conf_and_no_cmdline_the_boot_is_milestone_ones() {
    let mut old = Fake::new();
    init().boot(&mut old);
    let mut new = Fake::new();
    let i = {
        let mut i = configured();
        i.boot(&mut new);
        i
    };
    assert_eq!(old.calls(), new.calls());
    assert!(i.supervisor().is_none());
    assert_eq!(i.console().map(|s| s.policy), Some(Default::default()));
    assert!(new
        .logs
        .iter()
        .any(|l| l == "/etc/salmon-init.conf: none; compiled-in defaults"));
}

#[test]
fn an_exit_immediately_supervisor_is_rate_limited_capped_at_five_seconds_and_never_dropped() {
    let mut f = Fake::new().file(
        CONF,
        &format!("[slot.supervisor]\ncommand = {SUP} --init\n"),
    );
    f.programs.push((SUP.into(), crashing()));
    let mut i = configured();
    i.boot(&mut f);
    // the console first, then the supervisor
    assert_eq!(f.spawned.first().map(|(_, p)| p.as_str()), Some(GETTY));
    tick_until(&mut i, &mut f, S(120));
    let g = gaps(&f.spawns_of(SUP));
    assert_eq!(
        &g[..7],
        &[MS(100), MS(200), MS(400), MS(800), MS(1600), MS(3200), S(5)]
    );
    assert!(g.iter().all(|d| *d <= S(5) && *d >= MS(100)), "{g:?}");
    assert!(*f.spawns_of(SUP).last().unwrap() > S(110), "never gives up");
    assert!(f.logs.iter().any(|l| l.starts_with("!!! supervisor:")));
    // the console is untouched by the supervisor's crash loop
    assert_eq!(f.spawns_of(GETTY).len(), 1);
}

#[test]
fn slot_sections_override_the_defaults_for_that_slot_only() {
    let mut f = Fake::new().file(
        CONF,
        &format!("initial_delay = 1s\nmultiplier = 3\n[slot.supervisor]\ncommand = {SUP}\nmax_delay = 9s\n"),
    );
    f.programs.push((SUP.into(), crashing()));
    f.console = crashing();
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(200));
    assert_eq!(&gaps(&f.spawns_of(SUP))[..4], &[S(1), S(3), S(9), S(9)]);
    assert_eq!(
        &gaps(&f.spawns_of(GETTY))[..5],
        &[S(1), S(3), S(9), S(27), S(30)]
    );
}

#[test]
fn cmdline_backoff_off_escapes_an_enormous_ceiling() {
    let mut f = Fake::new()
        .file(
            CONF,
            &format!("initial_delay = 2h\nmax_delay = 1000h\n[slot.supervisor]\ncommand = {SUP}\n"),
        )
        .file(
            CMDLINE,
            "BOOT_IMAGE=/vmlinuz root=vroot salmon_init.backoff=off quiet",
        );
    f.programs.push((SUP.into(), crashing()));
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(3));
    let g = gaps(&f.spawns_of(SUP));
    assert!(g.len() > 20);
    assert!(g.iter().all(|d| *d == MS(100)), "{g:?}");
}

#[test]
fn cmdline_values_win_over_the_file_and_supervisor_off_drops_it() {
    let mut f = Fake::new()
        .file(
            CONF,
            &format!("max_delay = 1h\n[slot.supervisor]\ncommand = {SUP}\n"),
        )
        .file(
            CMDLINE,
            "salmon_init.max_delay=2s salmon_init.supervisor=off",
        );
    let mut i = configured();
    i.boot(&mut f);
    assert!(i.supervisor().is_none());
    assert_eq!(i.console().unwrap().policy.max_delay, S(2));
    assert!(f.spawns_of(SUP).is_empty());
}

#[test]
fn cmdline_conf_off_does_not_read_the_file() {
    let mut f = Fake::new()
        .file(CONF, &format!("[slot.supervisor]\ncommand = {SUP}\n"))
        .file(CMDLINE, "salmon_init.conf=off");
    let mut i = configured();
    i.boot(&mut f);
    assert!(i.supervisor().is_none());
    assert!(f.logs.iter().any(|l| l.contains("conf=off: not reading")));
}

#[test]
fn a_bad_file_at_boot_is_the_defaults_and_the_console_still_starts() {
    for read in [
        FileRead::Bytes(vec![0xff, 0xfe, b'\n']),
        FileRead::Bytes(vec![b'#'; salmon_init::config::MAX_BYTES + 10]),
        FileRead::Failed(salmon_init::sys::Errno(libc::EACCES)),
    ] {
        let mut f = Fake::new();
        f.files.push((CONF.into(), read));
        let mut i = configured();
        i.boot(&mut f);
        assert_eq!(f.spawns_of(GETTY).len(), 1);
        assert_eq!(i.console().map(|s| s.policy), Some(Default::default()));
        assert!(
            f.logs.iter().any(|l| l.contains("ignored (")),
            "{:?}",
            f.logs
        );
    }
}

#[test]
fn bad_lines_at_boot_are_reported_and_the_good_ones_used() {
    let mut f = Fake::new().file(CONF, "initial_delay = 1s\nwhat is this\nmultiplier = 1.5\n");
    let mut i = configured();
    i.boot(&mut f);
    let p = i.console().unwrap().policy;
    assert_eq!(p.initial_delay, S(1));
    assert_eq!(p.multiplier, 2);
    assert!(f
        .logs
        .iter()
        .any(|l| l.starts_with("/etc/salmon-init.conf:2: skipped")));
    assert!(f
        .logs
        .iter()
        .any(|l| l.starts_with("/etc/salmon-init.conf:3: skipped")));
}

#[test]
fn sighup_rereads_and_pulls_a_long_deferral_in() {
    let mut f = Fake::new().file(CONF, "initial_delay = 1h\nmax_delay = 1h\n");
    f.console = crashing();
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(9));
    assert_eq!(f.spawns_of(GETTY).len(), 1, "waiting an hour");
    set_file(&mut f, CONF, "initial_delay = 100ms\n");
    f.signals.push_back((S(10), libc::SIGHUP));
    tick_until(&mut i, &mut f, S(60));
    let spawns = f.spawns_of(GETTY);
    assert!(spawns.len() > 3, "{spawns:?}");
    assert_eq!(
        spawns[1],
        S(10) + MS(100),
        "pulled in to the new initial delay"
    );
    assert_eq!(i.console().unwrap().policy.initial_delay, MS(100));
}

#[test]
fn sighup_keeps_the_previous_values_when_the_new_file_has_a_bad_line() {
    let mut f = Fake::new().file(CONF, "initial_delay = 2s\nmultiplier = 1\n");
    f.console = crashing();
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(5));
    set_file(&mut f, CONF, "initial_delay = 100ms\nmultiplier = x\n");
    f.signals.push_back((S(6), libc::SIGHUP));
    tick_until(&mut i, &mut f, S(30));
    assert_eq!(i.console().unwrap().policy.initial_delay, S(2));
    assert!(gaps(&f.spawns_of(GETTY)).iter().all(|g| *g == S(2)));
    assert!(f
        .logs
        .iter()
        .any(|l| l.contains("1 bad line(s); keeping the previous values")));
}

#[test]
fn sighup_keeps_the_previous_values_when_the_file_cannot_be_read() {
    let mut f = Fake::new().file(CONF, "initial_delay = 2s\n");
    let mut i = configured();
    i.boot(&mut f);
    f.files.retain(|(p, _)| p != CONF);
    f.files.push((CONF.into(), FileRead::Bytes(vec![0xff])));
    i.on_signal(&mut f, libc::SIGHUP);
    assert_eq!(i.console().unwrap().policy.initial_delay, S(2));
    // a file that is gone is the defaults again
    f.files.clear();
    i.on_signal(&mut f, libc::SIGHUP);
    assert_eq!(i.console().unwrap().policy, Default::default());
}

#[test]
fn a_console_switched_off_is_never_started_and_the_supervisor_is() {
    let conf = format!("[slot.console]\ncommand = none\n[slot.supervisor]\ncommand = {SUP}\n");
    let mut f = Fake::new().file(CONF, &conf);
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(120));
    assert!(f.spawns_of(GETTY).is_empty(), "{:?}", f.spawned);
    assert_eq!(f.spawns_of(SUP).len(), 1);
    assert!(f
        .logs
        .iter()
        .any(|l| l == "config: console: no process on it"));
    // without the line it is started at the next reload
    set_file(
        &mut f,
        CONF,
        &format!("[slot.supervisor]\ncommand = {SUP}\n"),
    );
    i.on_signal(&mut f, libc::SIGHUP);
    let _ = i.tick(&mut f);
    assert_eq!(f.spawns_of(GETTY).len(), 1);
}

#[test]
fn sighup_adds_a_supervisor_and_removing_it_stops_its_restarts() {
    let mut f = Fake::new();
    f.files.push((CONF.into(), FileRead::Missing));
    f.programs.push((
        SUP.into(),
        ConsoleSpec {
            lifetime: Some(S(3)),
            ..ConsoleSpec::default()
        },
    ));
    let mut i = configured();
    i.boot(&mut f);
    set_file(
        &mut f,
        CONF,
        &format!("[slot.supervisor]\ncommand = {SUP}\n"),
    );
    f.signals.push_back((S(1), libc::SIGHUP));
    tick_until(&mut i, &mut f, S(2));
    assert_eq!(f.spawns_of(SUP).len(), 1);
    // the cmdline was read at boot only, and is kept across reloads
    set_file(&mut f, CONF, "");
    f.signals.push_back((S(3), libc::SIGHUP));
    tick_until(&mut i, &mut f, S(30));
    assert_eq!(f.spawns_of(SUP).len(), 1, "not started again once removed");
    assert!(i.supervisor().is_some_and(|s| s.pid.is_none()));
}

proptest! {
    /// Whatever the supervisor's configured ceiling and however it crashes,
    /// PID 1 keeps starting it, never more often than the initial delay and
    /// never waiting longer than the ceiling.
    #[test]
    fn the_supervisor_is_always_restarted_within_its_ceiling(max_s in 1u64..20, initial_ms in 1u64..2_000, life_ms in 0u64..3_000) {
        let mut f = Fake::new().file(
            CONF,
            &format!("initial_delay = {initial_ms}ms\n[slot.supervisor]\ncommand = {SUP}\nmax_delay = {max_s}s\n"),
        );
        f.programs.push((SUP.into(), ConsoleSpec { lifetime: Some(MS(life_ms)), ..ConsoleSpec::default() }));
        let mut i = configured();
        i.boot(&mut f);
        tick_until(&mut i, &mut f, S(120));
        let spawns = f.spawns_of(SUP);
        let ceiling = S(max_s).max(MS(initial_ms));
        for g in gaps(&spawns) {
            prop_assert!(g >= MS(initial_ms).min(ceiling));
            prop_assert!(g <= MS(life_ms) + ceiling, "gap {:?}", g);
        }
        prop_assert!(*spawns.last().unwrap() + MS(life_ms) + ceiling >= S(120) - MS(1_100));
    }
}

// ---- milestone 6: ordered shutdown, the supervisor stands down first ----

/// A supervisor that runs until signalled, and exits `stands_down_in` after
/// a `SIGTERM` to its own pid (`None`: it ignores it).
fn standing(f: &mut Fake, stands_down_in: Option<Duration>) {
    f.programs.push((
        SUP.into(),
        ConsoleSpec {
            ignores_term: stands_down_in.is_none(),
            stands_down_in,
            ..ConsoleSpec::default()
        },
    ));
}

fn sup_conf(extra: &str) -> String {
    format!("[slot.supervisor]\ncommand = {SUP}\n{extra}")
}

fn first_at(f: &Fake, want: Call) -> Option<Duration> {
    f.calls.iter().find(|(_, c)| *c == want).map(|(t, _)| *t)
}

fn run_configured(f: &mut Fake, limit: usize) -> (Init, Option<RebootCmd>) {
    let mut i = configured();
    i.boot(f);
    for _ in 0..limit {
        if let Control::Rebooted(cmd) = i.tick(f) {
            return (i, Some(cmd));
        }
    }
    (i, None)
}

#[test]
fn the_supervisor_is_asked_alone_first_and_everyone_else_waits_for_it() {
    let mut f = Fake::new()
        .file(CONF, &sup_conf(""))
        .at(S(10), libc::SIGUSR2);
    standing(&mut f, Some(S(4)));
    let (i, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::PowerOff));
    let sup = f.spawn_pids[f.spawned.iter().position(|(_, p)| p == SUP).unwrap()];
    // only its own pid, never its group: its children are its business
    assert_eq!(f.pid_signals, vec![(S(10), sup, libc::SIGTERM)]);
    assert!(f.group_signals.is_empty());
    // nobody else hears of the shutdown until it has stood down
    assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(S(14)));
    assert!(first_at(&f, Call::Sync).unwrap() >= S(14));
    assert_eq!(
        f.spawns_of(SUP).len(),
        1,
        "not restarted while standing down"
    );
    assert!(f.logs.iter().any(|l| l
        == &format!("SIGUSR2: power off: asking the supervisor (pid {sup}) to stand its services down; at most 30s")));
    assert!(f
        .logs
        .iter()
        .any(|l| l == &format!("the supervisor (pid {sup}) stood down")));
    assert!(!f.logs.iter().any(|l| l.contains("shutdown deadline")));
    assert!(matches!(
        i.phase,
        Phase::Terminating { .. } | Phase::Killing { .. }
    ));
}

#[test]
fn a_supervisor_that_does_not_stand_down_is_cut_off_at_the_deadline() {
    let mut f = Fake::new()
        .file(CONF, &sup_conf("shutdown_deadline = 3s\n"))
        .at(S(10), libc::SIGTERM);
    standing(&mut f, None);
    let (_, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::Restart));
    assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(S(13)));
    // it ignores SIGTERM: SIGKILL after the grace period, as for anyone
    assert_eq!(
        first_at(&f, Call::KillEveryone(libc::SIGKILL)),
        Some(S(13) + TERM_GRACE)
    );
    assert!(f
        .logs
        .iter()
        .any(|l| l.starts_with("!!! shutdown deadline: the supervisor")));
}

#[test]
fn a_zero_deadline_or_no_running_supervisor_is_the_old_shutdown() {
    // zero: no stand-down at all
    let mut f = Fake::new()
        .file(CONF, &sup_conf("shutdown_deadline = 0s\n"))
        .at(S(10), libc::SIGUSR2);
    standing(&mut f, Some(S(4)));
    let (_, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::PowerOff));
    assert!(f.pid_signals.is_empty());
    assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(S(10)));

    // a supervisor waiting out its backoff has no process to ask
    let mut f = Fake::new()
        .file(CONF, &sup_conf("initial_delay = 1h\n"))
        .at(S(10), libc::SIGUSR2);
    f.programs.push((SUP.into(), crashing()));
    let (_, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::PowerOff));
    assert!(f.pid_signals.is_empty());
    assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(S(10)));

    // no supervisor configured
    let mut f = Fake::new().at(S(10), libc::SIGUSR2);
    let (_, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::PowerOff));
    assert!(f.pid_signals.is_empty());
}

#[test]
fn the_cmdline_deadline_wins_over_the_file() {
    let mut f = Fake::new()
        .file(CONF, &sup_conf("shutdown_deadline = 1h\n"))
        .file(CMDLINE, "salmon_init.slot.supervisor.shutdown_deadline=2s")
        .at(S(10), libc::SIGUSR2);
    standing(&mut f, None);
    let (_, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::PowerOff));
    assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(S(12)));
}

/// The supervisor's environment entries naming PID 1's deadline, per spawn.
fn deadline_env_of_sup(f: &Fake) -> Vec<Vec<String>> {
    f.commands
        .iter()
        .filter(|c| c.argv.first().map(String::as_str) == Some(SUP))
        .map(|c| {
            c.extra_env
                .iter()
                .filter(|kv| kv.starts_with("SALMON_INIT_SHUTDOWN_DEADLINE_MS="))
                .cloned()
                .collect()
        })
        .collect()
}

#[test]
fn the_supervisor_is_told_the_deadline_in_its_environment() {
    // compiled-in: 30s
    let mut f = Fake::new().file(CONF, &sup_conf(""));
    standing(&mut f, Some(S(1)));
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(1));
    assert_eq!(
        deadline_env_of_sup(&f),
        vec![vec!["SALMON_INIT_SHUTDOWN_DEADLINE_MS=30000".to_string()]]
    );
    assert!(f
        .commands
        .iter()
        .filter(|c| c.argv.first().map(String::as_str) == Some(SUP))
        .all(|c| c.channel));
    // nobody else is told: the console's command has no extra entry
    assert!(f
        .commands
        .iter()
        .filter(|c| c.argv.first().map(String::as_str) == Some(GETTY))
        .all(|c| c.extra_env.is_empty()));

    // the file's, then the cmdline's over the file's
    let mut f = Fake::new().file(CONF, &sup_conf("shutdown_deadline = 1500ms\n"));
    standing(&mut f, Some(S(1)));
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(1));
    assert_eq!(
        deadline_env_of_sup(&f),
        vec![vec!["SALMON_INIT_SHUTDOWN_DEADLINE_MS=1500".to_string()]]
    );
    let mut f = Fake::new()
        .file(CONF, &sup_conf("shutdown_deadline = 1h\n"))
        .file(CMDLINE, "salmon_init.slot.supervisor.shutdown_deadline=0s");
    standing(&mut f, Some(S(1)));
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, S(1));
    assert_eq!(
        deadline_env_of_sup(&f),
        vec![vec!["SALMON_INIT_SHUTDOWN_DEADLINE_MS=0".to_string()]]
    );
}

#[test]
fn a_reread_deadline_is_the_supervisors_from_its_next_start() {
    let mut f = Fake::new().file(CONF, &sup_conf("shutdown_deadline = 5s\n"));
    // exits after a second, comes back after the initial delay
    f.programs.push((
        SUP.into(),
        ConsoleSpec {
            lifetime: Some(S(1)),
            ..ConsoleSpec::default()
        },
    ));
    let mut i = configured();
    i.boot(&mut f);
    tick_until(&mut i, &mut f, MS(500));
    set_file(&mut f, CONF, &sup_conf("shutdown_deadline = 7s\n"));
    f.signals.push_back((MS(600), libc::SIGHUP));
    tick_until(&mut i, &mut f, S(5));
    let seen = deadline_env_of_sup(&f);
    assert!(seen.len() >= 2, "{seen:?}");
    assert_eq!(
        seen[0],
        vec!["SALMON_INIT_SHUTDOWN_DEADLINE_MS=5000".to_string()]
    );
    assert_eq!(
        seen[1],
        vec!["SALMON_INIT_SHUTDOWN_DEADLINE_MS=7000".to_string()]
    );
    assert!(f
        .logs
        .iter()
        .any(|l| l == "supervisor: new command, used from its next start"));
}

#[test]
fn a_second_signal_while_standing_down_changes_nothing() {
    let mut f = Fake::new()
        .file(CONF, &sup_conf(""))
        .at(S(10), libc::SIGUSR1)
        .at(S(11), libc::SIGUSR2);
    standing(&mut f, Some(S(4)));
    let (_, done) = run_configured(&mut f, 1_000);
    assert_eq!(done, Some(RebootCmd::Halt));
    assert_eq!(f.pid_signals.len(), 1, "asked once");
    assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(S(14)));
    assert!(f
        .logs
        .iter()
        .any(|l| l == "SIGUSR2: already shutting down to halt"));
}

proptest! {
    /// Whatever the deadline and however long the supervisor takes (or if
    /// it never goes), everyone else is signalled exactly when the first of
    /// the two comes, the supervisor is asked exactly once and never
    /// restarted, and the shutdown ends in one `sync` then one `reboot(2)`.
    #[test]
    fn the_stand_down_ends_at_the_first_of_its_exit_and_the_deadline(
        deadline_ms in 0u64..60_000,
        takes_ms in proptest::option::of(0u64..60_000),
        at in 1u64..20_000,
        (sig, cmd) in shutdown_signal(),
    ) {
        let mut f = Fake::new()
            .file(CONF, &sup_conf(&format!("shutdown_deadline = {deadline_ms}ms\n")))
            .at(MS(at), sig);
        standing(&mut f, takes_ms.map(MS));
        let (_, done) = run_configured(&mut f, 100_000);
        prop_assert_eq!(done, Some(cmd));
        let expected = if deadline_ms == 0 {
            MS(at)
        } else {
            MS(at) + MS(takes_ms.unwrap_or(u64::MAX).min(deadline_ms))
        };
        prop_assert_eq!(first_at(&f, Call::KillEveryone(libc::SIGTERM)), Some(expected));
        prop_assert_eq!(f.pid_signals.len(), usize::from(deadline_ms > 0));
        prop_assert_eq!(f.spawns_of(SUP).len(), 1);
        let calls = f.calls();
        let n = calls.len();
        prop_assert_eq!(&calls[n - 2..], &[Call::Sync, Call::Reboot(cmd)][..]);
        prop_assert_eq!(calls.iter().filter(|c| **c == Call::Sync).count(), 1);
    }
}
