//! Properties of the pure parts: the respawn backoff, wait statuses, the
//! `/proc/<pid>/stat` parse, the mode decision, the signal table and the
//! mount table.

use std::time::Duration;

use proptest::prelude::*;
use salmon_init::backoff::{Policy, Slot};
use salmon_init::mode::{decide, Mode, GETTY};
use salmon_init::procfs::ppid_of_stat;
use salmon_init::signals::{event_of, Event, HANDLED};
use salmon_init::stage0::{mounts, NOSUID};
use salmon_init::sys::{ExitStatus, RebootCmd};

fn ms(n: u64) -> Duration {
    Duration::from_millis(n)
}

fn policy() -> impl Strategy<Value = Policy> {
    (0u64..2_000, 0u32..5, 0u64..120_000, 0u64..60_000, 0u32..10).prop_map(
        |(initial, multiplier, max, stable, report)| Policy {
            initial_delay: ms(initial),
            multiplier,
            max_delay: ms(max),
            stable_after: ms(stable),
            report_after: report,
        },
    )
}

proptest! {
    /// Whatever the policy and however long each run lasted, the wait before
    /// the next start is never zero (no spin) and never above the ceiling (or
    /// the initial delay, when the ceiling is set below it): the slot never
    /// gives up and never waits unboundedly.
    #[test]
    fn backoff_is_bounded_and_never_spins(p in policy(), runs in proptest::collection::vec(0u64..120_000, 1..40)) {
        let mut slot = Slot::new(p);
        let mut now = Duration::ZERO;
        let ceiling = slot.policy.max_delay;
        prop_assert!(ceiling >= slot.policy.initial_delay);
        for (i, ran) in runs.iter().enumerate() {
            prop_assert!(slot.due(now));
            slot.started(i as i32 + 2, now);
            prop_assert!(!slot.due(now));
            now += ms(*ran);
            let r = slot.exited(now);
            let wait = r.at - now;
            prop_assert!(wait > Duration::ZERO);
            prop_assert!(wait <= ceiling, "wait {:?} over {:?}", wait, ceiling);
            prop_assert!(!slot.due(r.at - Duration::from_nanos(1)));
            prop_assert!(slot.due(r.at));
            now = r.at;
        }
    }

    /// Quick failures in a row never shorten the wait; a run of at least
    /// `stable_after` brings it back to the initial delay and the count to 1.
    #[test]
    fn backoff_grows_on_quick_failures_and_resets_on_a_stable_run(p in policy(), quick in 1usize..30) {
        let mut slot = Slot::new(p);
        let stable = slot.policy.stable_after;
        prop_assume!(stable > Duration::ZERO);
        let mut now = Duration::ZERO;
        let mut last = Duration::ZERO;
        for n in 1..=quick {
            slot.started(2, now);
            let r = slot.exited(now); // ran for no time at all
            let wait = r.at - now;
            prop_assert!(wait >= last);
            prop_assert_eq!(r.failures as usize, n);
            prop_assert_eq!(r.loud, n as u32 >= slot.policy.report_after);
            last = wait;
            now = r.at;
        }
        slot.started(2, now);
        now += stable;
        let r = slot.exited(now);
        prop_assert_eq!(r.at - now, slot.policy.initial_delay);
        prop_assert_eq!(r.failures, 1);
    }

    #[test]
    fn exit_codes_decode(code in 0i32..256) {
        prop_assert_eq!(ExitStatus::from_raw(code << 8), ExitStatus::Exited(code));
    }

    #[test]
    fn deaths_by_signal_decode(sig in 1i32..65, core in any::<bool>()) {
        prop_assume!(sig != 0x7f);
        let raw = sig | if core { 0x80 } else { 0 };
        prop_assert_eq!(ExitStatus::from_raw(raw), ExitStatus::Signaled(sig));
    }

    /// The command name may hold anything but NUL, including `)` and spaces:
    /// the parent pid is still found.
    #[test]
    fn ppid_survives_any_command_name(pid in 1i32..4_194_304, ppid in 0i32..4_194_304, comm in "[^\u{0}]{0,16}", state in "[RSDZTtXI]") {
        let stat = format!("{pid} ({comm}) {state} {ppid} {pid} {pid} 0 -1 4194560 100 0 0 0 0 0");
        prop_assert_eq!(ppid_of_stat(&stat), Some(ppid));
    }

    /// As PID 1, no argv can stop the boot.
    #[test]
    fn pid_one_ignores_every_argument(args in proptest::collection::vec(".*", 0..6)) {
        prop_assert_eq!(decide(1, &args), Ok(Mode::Init));
    }

    /// Anywhere else, only `--pretend` runs.
    #[test]
    fn elsewhere_it_refuses_without_pretend(pid in 2i32..4_194_304, args in proptest::collection::vec(".*", 0..6)) {
        prop_assume!(args.first().map(String::as_str) != Some("--pretend"));
        prop_assert!(decide(pid, &args).is_err());
    }

    #[test]
    fn pretend_takes_an_absolute_console_command(pid in 2i32..4_194_304, cmd in "/[a-z/]{1,20}", rest in proptest::collection::vec("[ -~]*", 0..4)) {
        let mut args = vec!["--pretend".to_string(), "--".to_string(), cmd.clone()];
        args.extend(rest.iter().cloned());
        let mut console = vec![cmd];
        console.extend(rest);
        prop_assert_eq!(decide(pid, &args), Ok(Mode::Pretend { console, conf: None, cmdline: None, run_dir: None }));
    }

    #[test]
    fn unhandled_signals_are_ignored(sig in any::<i32>()) {
        prop_assume!(!HANDLED.contains(&sig));
        prop_assert_eq!(event_of(sig), Event::Ignore);
    }
}

#[test]
fn malformed_stat_lines_give_nothing() {
    for s in ["", "1", "1 (sh", "1 (sh) S", "1 (sh) S x", "1 (a) b) S"] {
        assert_eq!(ppid_of_stat(s), None, "{s:?}");
    }
}

#[test]
fn pretend_defaults_to_the_getty_and_rejects_relative_commands() {
    let s = |v: &[&str]| v.iter().map(|x| x.to_string()).collect::<Vec<_>>();
    assert_eq!(
        decide(42, &s(&["--pretend"])),
        Ok(Mode::Pretend {
            console: s(&GETTY),
            conf: None,
            cmdline: None,
            run_dir: None
        })
    );
    assert!(decide(42, &s(&["--pretend", "--", "sh"])).is_err());
    assert!(decide(42, &s(&["--pretend", "--"])).is_err());
    assert!(decide(42, &s(&["--pretend", "x"])).is_err());
    assert_eq!(
        decide(
            42,
            &s(&[
                "--pretend",
                "--cmdline",
                "c",
                "--conf",
                "f",
                "--",
                "/bin/sh"
            ])
        ),
        Ok(Mode::Pretend {
            console: s(&["/bin/sh"]),
            conf: Some("f".into()),
            cmdline: Some("c".into()),
            run_dir: None
        })
    );
    assert!(decide(42, &s(&["--pretend", "--conf", "a", "--conf", "b"])).is_err());
    assert!(decide(42, &s(&["--pretend", "--conf"])).is_err());
    assert_eq!(Mode::Init.console(), s(&GETTY));
}

#[test]
fn the_signal_table() {
    assert_eq!(event_of(libc::SIGCHLD), Event::Child);
    assert_eq!(event_of(libc::SIGTERM), Event::Shutdown(RebootCmd::Restart));
    assert_eq!(event_of(libc::SIGINT), Event::Shutdown(RebootCmd::Restart));
    assert_eq!(event_of(libc::SIGUSR1), Event::Shutdown(RebootCmd::Halt));
    assert_eq!(
        event_of(libc::SIGUSR2),
        Event::Shutdown(RebootCmd::PowerOff)
    );
    assert_eq!(event_of(libc::SIGHUP), Event::Reload);
    for sig in HANDLED {
        assert_ne!(event_of(sig), Event::Ignore);
    }
}

#[test]
fn the_mount_table() {
    let m = mounts();
    let targets: Vec<&str> = m.iter().map(|m| m.target).collect();
    assert_eq!(targets, ["/proc", "/sys", "/dev", "/dev/pts", "/run"]);
    let fstypes: Vec<&str> = m.iter().map(|m| m.fstype).collect();
    assert_eq!(fstypes, ["proc", "sysfs", "devtmpfs", "devpts", "tmpfs"]);
    // nothing mounted by stage 0 allows setuid binaries
    assert!(m.iter().all(|m| m.flags & NOSUID != 0));
    // every target's parent is mounted earlier or is the root
    for (i, mm) in m.iter().enumerate() {
        let parent = std::path::Path::new(mm.target)
            .parent()
            .and_then(|p| p.to_str())
            .unwrap_or("/");
        assert!(
            parent == "/" || targets[..i].contains(&parent),
            "{}",
            mm.target
        );
    }
}
