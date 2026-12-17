//! The PID 1 loop against the recording fake: boot order, the console's
//! respawn, the reaper, and the shutdown dispatch down to `reboot(2)`.

mod fake;

use std::time::Duration;

use fake::{Call, ConsoleSpec, Fake};
use proptest::prelude::*;
use salmon_init::init::{Control, Init, Phase, KILL_GRACE, TERM_GRACE};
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
    assert_eq!(i.slot.pid, Some(100));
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
    assert_eq!(i.slot.pid, None);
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
    assert!(f
        .logs
        .iter()
        .any(|l| l == "SIGHUP: nothing to reload in this version"));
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
