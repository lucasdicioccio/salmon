//! The spawn protocol served by the whole loop, against the recording fake:
//! requests arrive on scripted connections at virtual times, children end
//! when scripted or signalled, and every record PID 1 sends is decoded.

mod fake;

use std::time::Duration;

use proptest::prelude::*;

use fake::{ConsoleSpec, Fake};
use salmon_init::config::FileRead;
use salmon_init::init::{Init, Phase, Sources, MAX_CONNS};
use salmon_init::json::Json;
use salmon_init::sys::{Conn, ExitStatus, Io, RebootCmd};

const MS: fn(u64) -> Duration = Duration::from_millis;
const S: fn(u64) -> Duration = Duration::from_secs;
const GETTY: &str = "/sbin/agetty";

fn sources() -> Sources {
    Sources {
        run_dir: Some("/run/salmon-init".into()),
        passwd: Some("/etc/passwd".into()),
        group: Some("/etc/group".into()),
        ..Sources::default()
    }
}

fn booted(mut f: Fake) -> (Init, Fake) {
    let mut i = Init::with_sources(vec![GETTY.into()], sources());
    i.boot(&mut f);
    (i, f)
}

fn run_until(i: &mut Init, f: &mut Fake, until: Duration) {
    while f.clock < until {
        i.tick(f);
    }
}

fn state(j: &Json) -> &str {
    j.get("state")
        .and_then(Json::as_str)
        .or_else(|| j.get("error").map(|_| "error"))
        .unwrap_or("?")
}

fn int(j: &Json, k: &str) -> i64 {
    j.get(k).and_then(Json::as_int).unwrap_or(-1)
}

fn spawn(id: u64, slot: &str, prog: &str) -> String {
    format!(r#"{{"id":{id},"op":"spawn","slot":"{slot}","argv":["{prog}","-x"]}}"#)
}

fn program(prog: &str, lifetime: Option<Duration>, status: ExitStatus) -> (String, ConsoleSpec) {
    (
        prog.into(),
        ConsoleSpec {
            lifetime,
            status: Some(status),
            ..ConsoleSpec::default()
        },
    )
}

#[test]
fn boot_opens_the_run_dir_and_the_control_socket_after_the_console() {
    let (_, f) = booted(Fake::new());
    assert_eq!(f.dirs, ["/run/salmon-init", "/run/salmon-init/log"]);
    assert_eq!(f.listening, ["/run/salmon-init/control"]);
    assert_eq!(f.spawns_of(GETTY).len(), 1);
}

#[test]
fn no_run_dir_no_socket() {
    let mut f = Fake::new();
    let mut i = Init::with_sources(vec![GETTY.into()], Sources::default());
    i.boot(&mut f);
    assert!(f.listening.is_empty() && f.dirs.is_empty());
}

#[test]
fn a_failed_listen_does_not_stop_the_boot() {
    let mut f = Fake::new();
    f.listen_errno = Some(libc::EADDRINUSE);
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(2));
    assert!(f.logs.iter().any(|l| l.contains("!!! control socket")));
    assert_eq!(f.spawns_of(GETTY).len(), 1);
}

#[test]
fn spawn_starts_now_and_the_exit_comes_back_as_an_event() {
    let mut f = Fake::new();
    f.programs
        .push(program("/bin/web", Some(S(3)), ExitStatus::Exited(4)));
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(7, "web", "/bin/web"));
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(5));

    let r = f.reply(c, 7).expect("a reply");
    assert_eq!(state(&r), "started");
    let pid = int(&r, "pid");
    let cmd = f.commands.last().unwrap();
    assert_eq!(cmd.argv, ["/bin/web", "-x"]);
    assert_eq!(cmd.log.as_deref(), Some("/run/salmon-init/log/web"));
    assert!(!cmd.channel);
    assert_eq!(cmd.identity, None);
    let ev = f.events(c);
    assert_eq!(ev.len(), 1, "{ev:?}");
    assert_eq!(ev[0].get("event").and_then(Json::as_str), Some("exited"));
    assert_eq!(int(&ev[0], "pid"), pid);
    assert_eq!(int(&ev[0], "exited"), 4);
    // PID 1 never restarts a spawned service by itself
    run_until(&mut i, &mut f, S(60));
    assert_eq!(f.spawns_of("/bin/web").len(), 1);
}

#[test]
fn a_quick_respawn_is_deferred_then_starts_by_itself_with_an_event() {
    let mut f = Fake::new();
    f.programs
        .push(program("/bin/web", Some(MS(10)), ExitStatus::Exited(1)));
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(1, "web", "/bin/web"));
    // right after the exit: the backoff's first step is 100 ms
    f.say(S(1) + MS(20), c, &spawn(2, "web", "/bin/web"));
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(3));

    assert_eq!(state(&f.reply(c, 1).unwrap()), "started");
    let d = f.reply(c, 2).unwrap();
    assert_eq!(state(&d), "deferred");
    assert_eq!(int(&d, "in_ms"), 90);
    assert_eq!(int(&d, "until_ms"), (S(1) + MS(110)).as_millis() as i64);
    let starts = f.spawns_of("/bin/web");
    assert_eq!(
        starts,
        [S(1), S(1) + MS(110)],
        "started at `until`, asked once"
    );
    let kinds: Vec<String> = f
        .events(c)
        .iter()
        .map(|e| {
            e.get("event")
                .and_then(Json::as_str)
                .unwrap_or("?")
                .to_string()
        })
        .collect();
    assert_eq!(kinds, ["exited", "started", "exited"]);
}

#[test]
fn spawning_a_running_slot_answers_its_pid_and_starts_nothing() {
    let mut f = Fake::new();
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(1, "web", "/bin/web"));
    f.say(S(2), c, &spawn(2, "web", "/bin/web"));
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(3));
    let pid = int(&f.reply(c, 1).unwrap(), "pid");
    let r = f.reply(c, 2).unwrap();
    assert_eq!((state(&r), int(&r, "pid")), ("running", pid));
    assert_eq!(f.spawns_of("/bin/web").len(), 1);
}

#[test]
fn a_new_connection_attaches_to_a_running_slot_and_gets_its_exit() {
    // the supervisor restarted: its old connection is gone, the service is not
    let mut f = Fake::new();
    let old = f.connect(S(1));
    f.say(S(1), old, &spawn(1, "web", "/bin/web"));
    f.push_io(S(2), Io::Closed(old));
    let new = f.connect(S(3));
    f.say(S(3), new, r#"{"id":1,"op":"attach","slot":"web"}"#);
    f.say(
        S(4),
        new,
        r#"{"id":2,"op":"signal","slot":"web","signal":15}"#,
    );
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(6));

    let pid = int(&f.reply(old, 1).unwrap(), "pid");
    let a = f.reply(new, 1).unwrap();
    assert_eq!((state(&a), int(&a, "pid")), ("running", pid));
    let s = f.reply(new, 2).unwrap();
    assert_eq!((state(&s), int(&s, "pid")), ("signalled", pid));
    assert_eq!(f.group_signals, [(pid as i32, libc::SIGTERM)]);
    let ev = f.events(new);
    assert_eq!(ev.len(), 1);
    assert_eq!(int(&ev[0], "signaled"), libc::SIGTERM as i64);
    assert!(
        f.events(old).is_empty(),
        "nothing is sent to a closed connection"
    );
}

#[test]
fn signal_withdraws_a_deferred_start() {
    let mut f = Fake::new();
    f.programs
        .push(program("/bin/web", Some(MS(10)), ExitStatus::Exited(1)));
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(1, "web", "/bin/web"));
    f.say(S(1) + MS(20), c, &spawn(2, "web", "/bin/web"));
    f.say(
        S(1) + MS(30),
        c,
        r#"{"id":3,"op":"signal","slot":"web","signal":15}"#,
    );
    f.say(S(1) + MS(40), c, r#"{"id":4,"op":"query","slot":"web"}"#);
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(5));
    assert_eq!(state(&f.reply(c, 2).unwrap()), "deferred");
    assert_eq!(state(&f.reply(c, 3).unwrap()), "withdrawn");
    assert_eq!(state(&f.reply(c, 4).unwrap()), "idle");
    assert_eq!(
        f.spawns_of("/bin/web").len(),
        1,
        "the deferred start never happened"
    );
}

#[test]
fn query_reports_every_slot_including_pid_1s_own() {
    let mut f = Fake::new().file(
        "/etc/salmon-init.conf",
        "[slot.supervisor]\ncommand = /sbin/sup\n",
    );
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(1, "web", "/bin/web"));
    f.say(S(2), c, r#"{"id":2,"op":"query"}"#);
    f.say(S(2), c, r#"{"id":3,"op":"query","slot":"nothing-here"}"#);
    let mut i = Init::with_sources(
        vec![GETTY.into()],
        Sources {
            conf: Some("/etc/salmon-init.conf".into()),
            ..sources()
        },
    );
    i.boot(&mut f);
    run_until(&mut i, &mut f, S(3));
    let q = f.reply(c, 2).unwrap();
    let slots: Vec<(String, String)> = q
        .get("slots")
        .and_then(Json::as_arr)
        .unwrap()
        .iter()
        .map(|s| {
            (
                s.get("slot").and_then(Json::as_str).unwrap().to_string(),
                state(s).to_string(),
            )
        })
        .collect();
    assert_eq!(
        slots,
        [
            ("console".to_string(), "running".to_string()),
            ("supervisor".into(), "running".into()),
            ("web".into(), "running".into())
        ]
    );
    assert_eq!(state(&f.reply(c, 3).unwrap()), "idle");
}

#[test]
fn pid_1s_own_slots_cannot_be_spawned_or_signalled() {
    let mut f = Fake::new();
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(1, "console", "/bin/sh"));
    f.say(
        S(1),
        c,
        r#"{"id":2,"op":"signal","slot":"supervisor","signal":9}"#,
    );
    f.say(S(1), c, r#"{"id":3,"op":"attach","slot":"console"}"#);
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(2));
    assert_eq!(state(&f.reply(c, 1).unwrap()), "error");
    assert_eq!(state(&f.reply(c, 2).unwrap()), "error");
    assert_eq!(state(&f.reply(c, 3).unwrap()), "running");
    assert!(f.group_signals.is_empty());
    assert_eq!(f.spawns_of("/bin/sh").len(), 0);
}

#[test]
fn the_supervisor_gets_a_channel_that_speaks_the_protocol() {
    let mut f = Fake::new().file(
        "/etc/salmon-init.conf",
        "[slot.supervisor]\ncommand = /sbin/sup --flag\n",
    );
    f.programs
        .push(program("/bin/web", Some(S(2)), ExitStatus::Exited(0)));
    let mut i = Init::with_sources(
        vec![GETTY.into()],
        Sources {
            conf: Some("/etc/salmon-init.conf".into()),
            ..sources()
        },
    );
    i.boot(&mut f);
    let sup = f
        .commands
        .iter()
        .find(|c| c.argv[0] == "/sbin/sup")
        .unwrap();
    assert!(sup.channel && sup.log.is_none());
    let chan: Conn = i.clients.iter().find(|c| c.channel).unwrap().conn;
    f.say(S(1), chan, &spawn(1, "web", "/bin/web"));
    run_until(&mut i, &mut f, S(4));
    assert_eq!(state(&f.reply(chan, 1).unwrap()), "started");
    assert_eq!(f.events(chan).len(), 1);
}

#[test]
fn users_are_resolved_from_the_account_files_before_the_spawn() {
    let mut f = Fake::new()
        .file(
            "/etc/passwd",
            "root:x:0:0::/:/bin/sh\npg:x:105:110::/:/bin/sh\n",
        )
        .file("/etc/group", "pg:x:110:\nssl:x:111:pg\n");
    let c = f.connect(S(1));
    f.say(
        S(1),
        c,
        r#"{"id":1,"op":"spawn","slot":"pg","argv":["/bin/pg"],"user":"pg","umask":63,"cwd":"/var/lib/pg","env":["A=1"]}"#,
    );
    f.say(
        S(1),
        c,
        r#"{"id":2,"op":"spawn","slot":"x","argv":["/bin/x"],"user":"nobody"}"#,
    );
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(2));
    assert_eq!(state(&f.reply(c, 1).unwrap()), "started");
    let cmd = f.commands.iter().find(|c| c.argv[0] == "/bin/pg").unwrap();
    let id = cmd.identity.as_ref().unwrap();
    assert_eq!(
        (id.uid, id.gid, id.groups.clone()),
        (105, 110, vec![110, 111])
    );
    assert_eq!(cmd.umask, Some(63));
    assert_eq!(cmd.cwd.as_deref(), Some("/var/lib/pg"));
    assert_eq!(cmd.env.as_deref(), Some(&["A=1".to_string()][..]));
    let e = f.reply(c, 2).unwrap();
    assert_eq!(
        e.get("error").and_then(Json::as_str),
        Some("no user nobody")
    );
    assert_eq!(f.spawns_of("/bin/x").len(), 0);
}

#[test]
fn an_unreadable_passwd_is_an_error_not_root() {
    let mut f = Fake::new();
    f.files.push((
        "/etc/passwd".into(),
        FileRead::Failed(salmon_init::sys::Errno(libc::EIO)),
    ));
    let c = f.connect(S(1));
    f.say(
        S(1),
        c,
        r#"{"id":1,"op":"spawn","slot":"x","argv":["/bin/x"],"user":"pg"}"#,
    );
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(2));
    assert_eq!(state(&f.reply(c, 1).unwrap()), "error");
    assert!(f.commands.iter().all(|c| c.argv[0] != "/bin/x"));
}

#[test]
fn a_failed_spawn_is_an_error_answer_and_leaves_the_slot_idle() {
    let mut f = Fake::new();
    f.programs.push((
        "/bin/missing".into(),
        ConsoleSpec {
            spawn_fails: true,
            ..ConsoleSpec::default()
        },
    ));
    let c = f.connect(S(1));
    f.say(S(1), c, &spawn(1, "m", "/bin/missing"));
    f.say(S(2), c, r#"{"id":2,"op":"query","slot":"m"}"#);
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(10));
    let e = f.reply(c, 1).unwrap();
    assert!(e
        .get("error")
        .and_then(Json::as_str)
        .unwrap()
        .starts_with("exec: "));
    assert_eq!(state(&f.reply(c, 2).unwrap()), "idle");
    assert_eq!(f.spawns_of("/bin/missing").len(), 1, "not retried by PID 1");
}

#[test]
fn bad_records_get_an_error_and_the_connection_stays() {
    let mut f = Fake::new();
    let c = f.connect(S(1));
    f.push_io(S(1), Io::Message(c, b"no prefix".to_vec()));
    f.say(S(1), c, "{\"id\":5,\"op\":\"spawn\"}");
    f.say(S(1), c, r#"{"id":6,"op":"query"}"#);
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(2));
    let sent = f.sent_to(c);
    assert_eq!(sent.len(), 3);
    assert_eq!(sent[0].get("reply"), Some(&Json::Null));
    assert_eq!(state(&sent[1]), "error");
    assert_eq!(int(&sent[1], "reply"), 5);
    assert_eq!(state(&sent[2]), "slots");
}

#[test]
fn a_client_that_is_not_reading_is_hung_up_on() {
    let mut f = Fake::new();
    f.programs
        .push(program("/bin/web", Some(S(2)), ExitStatus::Exited(0)));
    let c = f.connect(S(1));
    f.deaf.push(c);
    f.say(S(1), c, &spawn(1, "web", "/bin/web"));
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(5));
    assert_eq!(f.hung_up, [c]);
    assert!(i.clients.is_empty());
    assert_eq!(
        f.spawns_of("/bin/web").len(),
        1,
        "the request itself was served"
    );
}

#[test]
fn connections_beyond_the_cap_are_hung_up() {
    let mut f = Fake::new();
    let conns: Vec<Conn> = (0..MAX_CONNS + 2).map(|_| f.connect(S(1))).collect();
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(2));
    assert_eq!(i.clients.len(), MAX_CONNS);
    assert_eq!(f.hung_up, &conns[MAX_CONNS..]);
}

#[test]
fn poweroff_on_the_socket_shuts_down_like_sigusr2_and_spawns_are_refused_then() {
    let mut f = Fake::new();
    let c = f.connect(S(1));
    f.say(S(1), c, r#"{"id":1,"op":"poweroff"}"#);
    f.say(S(1) + MS(1), c, &spawn(2, "web", "/bin/web"));
    let (mut i, mut f) = booted(f);
    run_until(&mut i, &mut f, S(1) + MS(5));
    assert_eq!(state(&f.reply(c, 1).unwrap()), "shutting-down");
    assert_eq!(state(&f.reply(c, 2).unwrap()), "error");
    assert!(matches!(
        i.phase,
        Phase::Terminating {
            cmd: RebootCmd::PowerOff,
            ..
        }
    ));
}

// --- a property over arbitrary scripts --------------------------------------

#[derive(Clone, Debug)]
enum Step {
    Spawn(u8),
    Signal(u8),
    Attach(u8),
    Reconnect,
}

fn arb_step() -> impl Strategy<Value = Step> {
    prop_oneof![
        4 => (0u8..3).prop_map(Step::Spawn),
        2 => (0u8..3).prop_map(Step::Signal),
        1 => (0u8..3).prop_map(Step::Attach),
        1 => Just(Step::Reconnect),
    ]
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    /// Whatever the requests and lifetimes: every request is answered, a
    /// spawn while running is never refused (started, running or deferred),
    /// every `exited` event names a pid that was `started` for that slot and
    /// comes once, and a slot never has two processes at once.
    #[test]
    fn the_protocol_keeps_its_promises(
        steps in prop::collection::vec((arb_step(), 1u64..400), 1..30),
        lifetimes in prop::collection::vec(prop::option::of(10u64..600), 3),
    ) {
        let mut f = Fake::new();
        for (n, l) in lifetimes.iter().enumerate() {
            f.programs.push(program(&format!("/bin/s{n}"), l.map(MS), ExitStatus::Exited(n as i32)));
        }
        let mut conn = f.connect(MS(500));
        let mut conns = vec![conn];
        let mut t = MS(500);
        let mut asked = 0u64;
        for (id, (step, gap)) in steps.iter().enumerate() {
            t += MS(*gap);
            let id = id as u64;
            match step {
                Step::Spawn(n) => f.say(t, conn, &spawn(id, &format!("s{n}"), &format!("/bin/s{n}"))),
                Step::Signal(n) => f.say(t, conn, &format!(r#"{{"id":{id},"op":"signal","slot":"s{n}","signal":15}}"#)),
                Step::Attach(n) => f.say(t, conn, &format!(r#"{{"id":{id},"op":"attach","slot":"s{n}"}}"#)),
                Step::Reconnect => {
                    f.push_io(t, Io::Closed(conn));
                    conn = f.connect(t);
                    conns.push(conn);
                    f.say(t, conn, &format!(r#"{{"id":{id},"op":"query"}}"#));
                }
            }
            asked += 1;
        }
        let (mut i, mut f) = booted(f);
        run_until(&mut i, &mut f, t + S(5));

        let replies: Vec<Json> = conns.iter().flat_map(|c| f.sent_to(*c)).filter(|j| j.get("reply").is_some()).collect();
        prop_assert_eq!(replies.len() as u64, asked);
        for (id, (step, _)) in steps.iter().enumerate() {
            if let Step::Spawn(_) = step {
                let r = replies.iter().find(|j| int(j, "reply") == id as i64).unwrap();
                prop_assert!(["started", "running", "deferred"].contains(&state(r)), "{:?}", r);
            }
        }
        // every exit names a pid started for that slot, once per connection
        let pids_of = |slot: &str| -> Vec<i64> {
            f.commands
                .iter()
                .zip(f.spawn_pids.iter())
                .filter(|(c, _)| c.argv.first().map(String::as_str) == Some(&format!("/bin/{slot}")))
                .map(|(_, p)| *p as i64)
                .collect()
        };
        for c in &conns {
            let mut seen: Vec<(String, i64)> = Vec::new();
            for e in f.events(*c) {
                let slot = e.get("slot").and_then(Json::as_str).unwrap().to_string();
                let pid = int(&e, "pid");
                if e.get("event").and_then(Json::as_str) == Some("exited") {
                    prop_assert!(pids_of(&slot).contains(&pid), "{} {} was never started", slot, pid);
                    prop_assert!(!seen.contains(&(slot.clone(), pid)), "one exit event per process");
                    seen.push((slot, pid));
                }
            }
        }
        prop_assert_eq!(f.overlaps, 0, "a slot had two processes at once");
    }
}
