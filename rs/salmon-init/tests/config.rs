//! `/etc/salmon-init.conf`, the `salmon_init.*` cmdline words, the layering
//! of the two, and the slot's deferral: unit cases and proptest properties.

use std::time::Duration;

use proptest::prelude::*;
use salmon_init::backoff::{Admission, Policy, Slot, SlotState};
use salmon_init::config::{
    self, load, parse_cmdline, parse_duration, parse_file, parse_multiplier, show_duration, Config,
    FileRead, Layer, Loaded, Overrides,
};

fn ms(n: u64) -> Duration {
    Duration::from_millis(n)
}

fn s(n: u64) -> Duration {
    Duration::from_secs(n)
}

/// The spec's own example ("The config file"), verbatim but for the command.
const SPEC_EXAMPLE: &str = "\
# defaults for every slot
initial_delay   = 100ms
multiplier      = 2.0
max_delay       = 30s
stable_after    = 10s     # ran this long => reset backoff to initial_delay
report_after    = 5       # failures in a window before shouting to the console

[slot.supervisor]
max_delay       = 5s      # come back fast; never give up
give_up         = never
";

#[test]
fn the_spec_example_parses_with_no_problem() {
    let (layer, problems) = parse_file(SPEC_EXAMPLE);
    assert_eq!(problems, vec![]);
    let c = Config {
        file: layer,
        ..Config::default()
    };
    assert_eq!(c.policy("console"), Policy::default());
    assert_eq!(c.policy("supervisor").max_delay, s(5));
    assert_eq!(c.supervisor(), None, "no command: no supervisor slot");
}

#[test]
fn compiled_in_defaults() {
    let c = Config::default();
    assert_eq!(c.policy("console"), Policy::default());
    assert_eq!(
        c.policy("supervisor"),
        Policy {
            max_delay: s(5),
            ..Policy::default()
        }
    );
}

#[test]
fn bad_lines_are_reported_with_their_numbers_and_skipped() {
    let text = "\
initial_delay = 1s
nonsense
max_delay = 5 s
multiplier = 1.5
multiplier = 0
give_up = 3
unknown = 1
command = /bin/x
[slot.supervisor]
command = relative/path
command =
[slot.Bad Name]
max_delay = 1s
[slot.console]
command = /bin/sh
report_after = -1
[slot.console]
stable_after = 1m
";
    let (layer, problems) = parse_file(text);
    let lines: Vec<usize> = problems.iter().map(|p| p.line).collect();
    assert_eq!(lines, vec![2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 15, 16]);
    assert_eq!(layer.defaults.initial_delay, Some(s(1)));
    assert_eq!(layer.defaults.max_delay, None);
    assert_eq!(layer.supervisor, None);
    assert_eq!(layer.slot("console").stable_after, Some(s(60)));
    assert!(problems[4].text.contains("never gives up"), "{problems:?}");
}

#[test]
fn a_console_can_be_switched_off_and_nothing_else_there_can() {
    let on = Config::default();
    assert!(on.console());
    let (file, problems) = parse_file("[slot.console]\ncommand = none\n");
    assert_eq!(problems, vec![]);
    assert!(!Config {
        file,
        ..Config::default()
    }
    .console());
    for bad in ["command = /bin/sh", "command = None", "command ="] {
        let (file, problems) = parse_file(&format!("[slot.console]\n{bad}\n"));
        assert_eq!(problems.len(), 1, "{bad}");
        assert!(
            Config {
                file,
                ..Config::default()
            }
            .console(),
            "{bad}"
        );
    }
    let (file, problems) = parse_file("[slot.supervisor]\ncommand = none\n");
    assert_eq!((problems.len(), file.supervisor), (1, None));
    let (cmdline, problems) = parse_cmdline("console=ttyS0 salmon_init.console=off");
    assert_eq!(problems, vec![]);
    assert!(!Config {
        cmdline,
        ..Config::default()
    }
    .console());
}

#[test]
fn whole_file_failures() {
    assert_eq!(load(&FileRead::Missing), Loaded::Missing);
    assert!(matches!(load(&FileRead::Bytes(vec![0xc3])), Loaded::Bad(_)));
    assert!(matches!(
        load(&FileRead::Bytes(b"a = 1\0".to_vec())),
        Loaded::Bad(_)
    ));
    assert!(matches!(
        load(&FileRead::Bytes(vec![b' '; config::MAX_BYTES + 1])),
        Loaded::Bad(_)
    ));
    assert!(matches!(
        load(&FileRead::Bytes(vec![b' '; config::MAX_BYTES])),
        Loaded::Parsed(_, _)
    ));
}

#[test]
fn durations_and_multipliers() {
    assert_eq!(parse_duration("100ms"), Some(ms(100)));
    assert_eq!(parse_duration("5s"), Some(s(5)));
    assert_eq!(parse_duration("2m"), Some(s(120)));
    assert_eq!(parse_duration("1h"), Some(s(3600)));
    for bad in [
        "",
        "5",
        "s",
        "5 s",
        "-1s",
        "1.5s",
        "5sec",
        "18446744073709551615h",
        "99999999999999999999s",
    ] {
        assert_eq!(parse_duration(bad), None, "{bad}");
    }
    assert_eq!(parse_multiplier("2"), Some(2));
    assert_eq!(parse_multiplier("2.0"), Some(2));
    assert_eq!(parse_multiplier("3.000"), Some(3));
    for bad in ["1.5", "2.", ".0", "", "x", "-2"] {
        assert_eq!(parse_multiplier(bad), None, "{bad}");
    }
}

#[test]
fn the_cmdline() {
    let (c, problems) = parse_cmdline(
        "BOOT_IMAGE=/vmlinuz root=vroot console=ttyS0 salmon_init.backoff=off \
         salmon_init.initial_delay=1s salmon_init.slot.supervisor.max_delay=2s \
         salmon_init.conf=off salmon_init.supervisor=off single",
    );
    assert_eq!(problems, vec![]);
    assert!(c.backoff_off && c.conf_off && c.supervisor_off);
    assert_eq!(c.layer.defaults.initial_delay, Some(s(1)));
    assert_eq!(c.layer.slot("supervisor").max_delay, Some(s(2)));

    let (c, problems) = parse_cmdline(
        "salmon_init.backoff=maybe salmon_init.nope=1 salmon_init.slot.supervisor.command=/x \
         salmon_init.slot.X.max_delay=1s salmon_init.flag",
    );
    assert_eq!(problems.len(), 5, "{problems:?}");
    assert_eq!(c, Default::default());
}

#[test]
fn the_shutdown_deadline_is_the_supervisors_alone() {
    let (l, problems) =
        parse_file("[slot.supervisor]\ncommand = /sbin/sup\nshutdown_deadline = 45s\n");
    assert_eq!(problems, vec![]);
    assert_eq!(l.shutdown_deadline, Some(s(45)));
    let c = Config {
        file: l,
        cmdline: Default::default(),
    };
    assert_eq!(c.shutdown_deadline(), s(45));
    assert_eq!(
        Config::default().shutdown_deadline(),
        config::SHUTDOWN_DEADLINE
    );

    let (l, problems) = parse_file(
        "shutdown_deadline = 1s\n[slot.console]\nshutdown_deadline = 1s\n[slot.supervisor]\nshutdown_deadline = soon\n",
    );
    assert_eq!(
        problems.iter().map(|p| p.line).collect::<Vec<_>>(),
        vec![1, 3, 5],
        "{problems:?}"
    );
    assert_eq!(l.shutdown_deadline, None);

    let (c, problems) = parse_cmdline("salmon_init.slot.supervisor.shutdown_deadline=0s");
    assert_eq!(problems, vec![]);
    assert_eq!(c.layer.shutdown_deadline, Some(s(0)));
    let (_, problems) =
        parse_cmdline("salmon_init.slot.x.shutdown_deadline=1s salmon_init.shutdown_deadline=1s");
    assert_eq!(problems.len(), 2, "{problems:?}");
}

#[test]
fn layering_cmdline_over_file_slot_over_file_defaults() {
    let (file, _) = parse_file("initial_delay = 1s\nmax_delay = 1h\n[slot.supervisor]\nmax_delay = 2h\ncommand = /sbin/sup\n");
    let (cmdline, _) = parse_cmdline("salmon_init.max_delay=20s");
    let c = Config { file, cmdline };
    assert_eq!(c.policy("console").max_delay, s(20));
    assert_eq!(c.policy("supervisor").max_delay, s(20));
    assert_eq!(c.policy("supervisor").initial_delay, s(1));
    assert_eq!(c.supervisor(), Some(vec!["/sbin/sup".to_string()]));
}

// ---- generators ----

fn duration() -> impl Strategy<Value = Duration> {
    prop_oneof![(0u64..100_000).prop_map(ms), (0u64..100_000).prop_map(s),]
}

fn overrides() -> impl Strategy<Value = Overrides> {
    (
        proptest::option::of(duration()),
        proptest::option::of(1u32..10),
        proptest::option::of(duration()),
        proptest::option::of(duration()),
        proptest::option::of(0u32..100),
    )
        .prop_map(|(i, m, x, st, r)| Overrides {
            initial_delay: i,
            multiplier: m,
            max_delay: x,
            stable_after: st,
            report_after: r,
        })
}

fn slot_name() -> impl Strategy<Value = String> {
    "[a-z0-9_-]{1,12}"
}

fn layer() -> impl Strategy<Value = Layer> {
    (
        overrides(),
        proptest::collection::vec((slot_name(), overrides()), 0..4),
        proptest::option::of(proptest::collection::vec("[a-z0-9=._-]{1,8}", 0..4)),
        proptest::option::of(duration()),
    )
        .prop_map(|(defaults, slots, sup, deadline)| {
            let mut seen: Vec<(String, Overrides)> = Vec::new();
            for (n, o) in slots {
                if n != "supervisor" && !seen.iter().any(|(m, _)| *m == n) {
                    seen.push((n, o));
                }
            }
            let supervisor = sup.map(|rest| {
                let mut argv = vec!["/sbin/sup".to_string()];
                argv.extend(rest);
                argv
            });
            if supervisor.is_some() {
                seen.push(("supervisor".into(), Overrides::default()));
            }
            // only `[slot.supervisor]` takes one, so only with a supervisor
            let shutdown_deadline = supervisor.as_ref().and(deadline);
            Layer {
                defaults,
                slots: seen,
                supervisor,
                shutdown_deadline,
                console_none: false,
            }
        })
}

fn render_overrides(o: &Overrides, out: &mut String) {
    let mut kv = |k: &str, v: Option<String>| {
        if let Some(v) = v {
            out.push_str(&format!("  {k} =\t{v}   # a comment\n"));
        }
    };
    kv("initial_delay", o.initial_delay.map(show_duration));
    kv("multiplier", o.multiplier.map(|m| m.to_string()));
    kv("max_delay", o.max_delay.map(show_duration));
    kv("stable_after", o.stable_after.map(show_duration));
    kv("report_after", o.report_after.map(|r| r.to_string()));
}

fn render(l: &Layer) -> String {
    let mut out = String::from("# salmon-init.conf\n\n");
    render_overrides(&l.defaults, &mut out);
    for (name, o) in &l.slots {
        out.push_str(&format!("\n[slot.{name}]\n"));
        if name == "supervisor" {
            if let Some(argv) = &l.supervisor {
                out.push_str(&format!("command = {}\n", argv.join(" ")));
            }
            if let Some(d) = l.shutdown_deadline {
                out.push_str(&format!("shutdown_deadline = {}\n", show_duration(d)));
            }
        }
        render_overrides(o, &mut out);
    }
    out
}

proptest! {
    #[test]
    fn durations_round_trip(d in duration()) {
        prop_assert_eq!(parse_duration(&show_duration(d)), Some(d));
    }

    /// A rendered layer parses back to itself, with no problem.
    #[test]
    fn a_rendered_file_parses_back(l in layer()) {
        let (back, problems) = parse_file(&render(&l));
        prop_assert_eq!(problems, vec![]);
        // a slot with no key renders as a bare header, which parses as no slot
        let mut expected = l.clone();
        expected.slots.retain(|(n, o)| *o != Overrides::default() || n == "supervisor" && l.supervisor.is_some());
        let mut got = back;
        got.slots.retain(|(n, o)| *o != Overrides::default() || n == "supervisor" && got.supervisor.is_some());
        expected.slots.retain(|(n, _)| n != "supervisor");
        got.slots.retain(|(n, _)| n != "supervisor");
        prop_assert_eq!(got, expected);
    }

    /// No input can make the parser panic, every problem names a real line,
    /// and what is echoed to the console stays short and has no control
    /// character in it.
    #[test]
    fn any_text_parses_without_panic(text in "(\\PC{0,40}\n?){0,30}") {
        let (_, problems) = parse_file(&text);
        let lines = text.lines().count();
        for p in &problems {
            prop_assert!(p.line >= 1 && p.line <= lines);
            prop_assert!(p.text.chars().count() <= 200, "{}", p.text);
            prop_assert!(!p.text.chars().any(char::is_control));
        }
    }

    /// Bytes of any kind: `load` never panics.
    #[test]
    fn any_bytes_load(bytes in proptest::collection::vec(any::<u8>(), 0..400)) {
        let _ = load(&FileRead::Bytes(bytes));
    }

    /// Whatever the file and the cmdline say, the policy a slot gets is
    /// usable: never a zero delay, a ceiling at or above the initial delay,
    /// a multiplier of at least 1. With `backoff=off` it is a flat 100 ms.
    #[test]
    fn every_policy_is_usable(file in layer(), cmd in layer(), off in any::<bool>(), name in prop_oneof![Just("console".to_string()), Just("supervisor".to_string()), slot_name()]) {
        let c = Config { file, cmdline: config::Cmdline { layer: Layer { supervisor: None, ..cmd }, backoff_off: off, ..Default::default() } };
        let p = c.policy(&name);
        prop_assert!(p.initial_delay >= ms(1));
        prop_assert!(p.max_delay >= p.initial_delay);
        prop_assert!(p.multiplier >= 1);
        if off {
            prop_assert_eq!(p.initial_delay, ms(100));
            prop_assert_eq!(p.max_delay, ms(100));
            prop_assert_eq!(p.multiplier, 1);
        }
    }

    /// Words that are not `salmon_init.*` are not PID 1's business: never a
    /// problem, never an effect.
    #[test]
    fn other_cmdline_words_are_ignored(words in proptest::collection::vec("[!-~]{1,20}", 0..10)) {
        prop_assume!(words.iter().all(|w| !w.starts_with("salmon_init.")));
        let (c, problems) = parse_cmdline(&words.join(" "));
        prop_assert_eq!(c, Default::default());
        prop_assert_eq!(problems, vec![]);
    }

    /// PID 1 defers, it never refuses: whenever a request comes, it is
    /// either started now, already running, or deferred to exactly the
    /// instant the slot becomes due by itself.
    #[test]
    fn a_request_is_never_refused(runs in proptest::collection::vec((0u64..20_000, 0u64..40_000), 1..30), auto in any::<bool>()) {
        let p = Policy::default();
        let mut slot = if auto { Slot::new(p) } else { Slot::on_request(p) };
        let mut now = Duration::ZERO;
        for (pid, (ran, ask_after)) in (10..).zip(runs) {
            match slot.request(now) {
                Admission::Now => prop_assert!(slot.due(now)),
                Admission::Deferred { until } => {
                    prop_assert!(until > now);
                    prop_assert!(!slot.due(now));
                    prop_assert!(slot.due(until));
                    prop_assert_eq!(slot.query(), SlotState::Deferred { until });
                    now = until;
                }
                Admission::Running(_) => prop_assert!(false, "{}", "nothing is running"),
            }
            slot.started(pid, now);
            prop_assert_eq!(slot.request(now), Admission::Running(pid));
            now += ms(ran);
            let r = slot.exited(now);
            prop_assert!(r.at > now && r.at - now <= p.max_delay);
            if auto {
                let deferred = matches!(slot.query(), SlotState::Deferred { .. });
                prop_assert!(deferred);
            } else {
                prop_assert_eq!(slot.query(), SlotState::Idle);
                prop_assert!(!slot.due(r.at), "nobody asked again");
            }
            now += ms(ask_after);
        }
    }

    /// A reload with the same policy changes nothing; a different one never
    /// pushes a scheduled start later.
    #[test]
    fn set_policy_never_delays_a_start(a in overrides(), b in overrides(), quick in 1usize..10, at in 0u64..100_000) {
        let pa = a.apply(Policy::default());
        let pb = b.apply(Policy::default());
        let mut slot = Slot::new(pa);
        let mut now = Duration::ZERO;
        for _ in 0..quick {
            slot.started(2, now);
            let r = slot.exited(now);
            now = r.at;
        }
        // one more quick failure, and the reload comes while it waits
        slot.started(2, now);
        let r = slot.exited(now);
        let reload_at = now + ms(at).min(r.at - now);
        let before = slot.clone();
        slot.set_policy(pa, reload_at);
        prop_assert_eq!(&slot, &before);
        slot.set_policy(pb, reload_at);
        match slot.query() {
            SlotState::Deferred { until } => prop_assert!(until <= r.at),
            other => prop_assert!(false, "{:?}", other),
        }
    }
}
