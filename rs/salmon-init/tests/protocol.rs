//! The spawn protocol's pure parts: the JSON codec, frames, requests, the
//! rendered replies and events against `rs/fixtures/init-protocol.json`
//! (which the Haskell mirror reads too), and the account files.

use std::time::Duration;

use proptest::prelude::*;

use salmon_init::ident::{self, Identity};
use salmon_init::json::{self, Json, MAX_DEPTH};
use salmon_init::protocol::{
    self, decode_request, frame, render_event, render_reply, render_request, unframe, Answer,
    Event, Op, Report, Request, SpawnRequest, MAX_FRAME,
};
use salmon_init::sys::{ExitStatus, RebootCmd};

const FIXTURE: &str = include_str!("../../fixtures/init-protocol.json");

fn fixture(key: &str) -> Vec<Json> {
    let all = json::parse(FIXTURE.as_bytes()).expect("the fixture parses");
    all.get(key)
        .and_then(Json::as_arr)
        .expect("fixture array")
        .to_vec()
}

/// Objects with their keys sorted, recursively: the fixture's key order is
/// not the wire's.
fn norm(j: &Json) -> Json {
    match j {
        Json::Arr(a) => Json::Arr(a.iter().map(norm).collect()),
        Json::Obj(kvs) => {
            let mut kvs: Vec<(String, Json)> =
                kvs.iter().map(|(k, v)| (k.clone(), norm(v))).collect();
            kvs.sort_by(|a, b| a.0.cmp(&b.0));
            Json::Obj(kvs)
        }
        other => other.clone(),
    }
}

fn record(j: &Json) -> Vec<u8> {
    frame(&j.render())
}

// --- the fixture -----------------------------------------------------------

#[test]
fn every_fixture_request_decodes_and_renders_back() {
    for r in fixture("requests") {
        let req = decode_request(&record(&r)).unwrap_or_else(|e| panic!("{r:?}: {e:?}"));
        assert_eq!(norm(&render_request(&req)), norm(&r));
    }
}

#[test]
fn the_fixture_requests_mean_what_they_say() {
    let reqs: Vec<Request> = fixture("requests")
        .iter()
        .map(|r| decode_request(&record(r)).unwrap())
        .collect();
    assert_eq!(
        reqs[1].op,
        Op::Spawn(SpawnRequest {
            slot: "pg".into(),
            argv: vec![
                "/usr/lib/postgresql/17/bin/postgres".into(),
                "-D".into(),
                "/var/lib/postgresql/17/main".into()
            ],
            env: Some(vec!["LANG=C.UTF-8".into(), "PGTZ=UTC".into()]),
            cwd: Some("/var/lib/postgresql".into()),
            user: Some("postgres".into()),
            group: Some("postgres".into()),
            umask: Some(0o077),
        })
    );
    assert_eq!(
        reqs[4].op,
        Op::Signal {
            slot: "web".into(),
            signal: 15
        }
    );
    assert_eq!(reqs[6].op, Op::Query { slot: None });
    assert_eq!(reqs[7].op, Op::Shutdown(RebootCmd::Restart));
    assert_eq!(reqs[8].op, Op::Shutdown(RebootCmd::PowerOff));
    assert_eq!(reqs[9].op, Op::Shutdown(RebootCmd::Halt));
}

#[test]
fn every_fixture_refusal_is_refused_with_the_id_when_there_is_one() {
    for r in fixture("refused") {
        let got = decode_request(&record(&r));
        let e = got.expect_err(&format!("{r:?} was accepted"));
        let id = r.get("id").and_then(Json::as_int).filter(|n| *n >= 0);
        assert_eq!(e.id, id.map(|n| n as u64), "{r:?}: {e:?}");
        assert!(!e.why.is_empty());
    }
}

#[test]
fn replies_render_as_the_fixture() {
    let ms = Duration::from_millis;
    let rendered = vec![
        render_reply(Some(1), &Answer::Started { pid: 412 }),
        render_reply(Some(1), &Answer::Report(Report::Running { pid: 412 })),
        render_reply(
            Some(2),
            &Answer::Report(Report::Deferred {
                until: ms(93250),
                from_now: ms(3200),
            }),
        ),
        render_reply(Some(4), &Answer::Report(Report::Idle)),
        render_reply(Some(5), &Answer::Signalled { pid: 412 }),
        render_reply(Some(5), &Answer::Withdrawn),
        render_reply(
            Some(7),
            &Answer::Slots(vec![
                ("console".into(), Report::Running { pid: 2 }),
                (
                    "supervisor".into(),
                    Report::Deferred {
                        until: ms(5100),
                        from_now: ms(0),
                    },
                ),
                ("web".into(), Report::Idle),
            ]),
        ),
        render_reply(Some(8), &Answer::ShuttingDown),
        render_reply(Some(3), &Answer::Error("no user app".into())),
        render_reply(None, &Answer::Error("bad JSON: unexpected end".into())),
    ];
    let want = fixture("replies");
    assert_eq!(rendered.len(), want.len());
    for (got, want) in rendered.iter().zip(&want) {
        assert_eq!(norm(got), norm(want));
    }
}

#[test]
fn events_render_as_the_fixture() {
    let rendered = [
        render_event(&Event::Started {
            slot: "pg".into(),
            pid: 977,
        }),
        render_event(&Event::SpawnFailed {
            slot: "pg".into(),
            error: "setuid: Operation not permitted (os error 1)".into(),
        }),
        render_event(&Event::Exited {
            slot: "web".into(),
            pid: 412,
            status: ExitStatus::Exited(0),
        }),
        render_event(&Event::Exited {
            slot: "web".into(),
            pid: 413,
            status: ExitStatus::Signaled(9),
        }),
        render_event(&Event::Exited {
            slot: "web".into(),
            pid: 414,
            status: ExitStatus::Other(4991),
        }),
    ];
    let want = fixture("events");
    assert_eq!(rendered.len(), want.len());
    for (got, want) in rendered.iter().zip(&want) {
        assert_eq!(norm(got), norm(want));
    }
}

// --- frames and JSON ---------------------------------------------------------

#[test]
fn frames_must_match_their_record() {
    assert_eq!(unframe(&frame("{}")).unwrap(), b"{}");
    assert!(unframe(b"").is_err());
    assert!(unframe(b"\0\0\0").is_err());
    let mut long = frame("{}");
    long.push(b' ');
    assert!(unframe(&long).is_err(), "a byte past the length");
    let mut short = frame("{} ");
    short.pop();
    assert!(unframe(&short).is_err(), "a byte short");
    let big = vec![b' '; MAX_FRAME];
    assert!(unframe(&frame(std::str::from_utf8(&big).unwrap())).is_err());
}

#[test]
fn json_is_strict() {
    for bad in [
        "",
        "1.5",
        "1e3",
        "01",
        "-",
        "[1,]",
        "{\"a\":1,}",
        "{\"a\":1,\"a\":2}",
        "\"\u{1}\"",
        "\"\\ud800\"",
        "nul",
        "[] []",
        "{a:1}",
        "\"\\x\"",
    ] {
        assert!(json::parse(bad.as_bytes()).is_err(), "{bad:?}");
    }
    assert_eq!(
        json::parse(b" {\"a\" : [1, -2, true, false, null, \"\\u00e9\\ud83d\\ude00\\n\"]} ")
            .unwrap(),
        Json::Obj(vec![(
            "a".into(),
            Json::Arr(vec![
                Json::Int(1),
                Json::Int(-2),
                Json::Bool(true),
                Json::Bool(false),
                Json::Null,
                Json::Str("é😀\n".into())
            ])
        )])
    );
    let deep = format!("{}{}", "[".repeat(MAX_DEPTH + 2), "]".repeat(MAX_DEPTH + 2));
    assert!(json::parse(deep.as_bytes()).is_err());
    assert!(json::parse(b"9223372036854775808").is_err());
    assert_eq!(
        json::parse(b"-9223372036854775808").unwrap(),
        Json::Int(i64::MIN)
    );
}

fn arb_json() -> impl Strategy<Value = Json> {
    let leaf = prop_oneof![
        Just(Json::Null),
        any::<bool>().prop_map(Json::Bool),
        any::<i64>().prop_map(Json::Int),
        any::<String>().prop_map(Json::Str),
    ];
    leaf.prop_recursive(4, 32, 6, |inner| {
        prop_oneof![
            prop::collection::vec(inner.clone(), 0..6).prop_map(Json::Arr),
            prop::collection::btree_map(any::<String>(), inner, 0..6)
                .prop_map(|m| Json::Obj(m.into_iter().collect())),
        ]
    })
}

fn arb_slot() -> impl Strategy<Value = String> {
    "[a-z0-9_-]{1,32}"
}

fn arb_op() -> impl Strategy<Value = Op> {
    let text = "[^\u{0}]{1,20}";
    let spawn = (
        arb_slot(),
        "/[^\u{0}]{0,30}",
        prop::collection::vec("[^\u{0}]{0,20}", 0..5),
        prop::option::of(prop::collection::vec("[A-Z_]{1,8}=[^\u{0}]{0,10}", 0..4)),
        prop::option::of("/[^\u{0}]{0,20}"),
        prop::option::of((text, prop::option::of(text))),
        prop::option::of(0u32..=0o777),
    )
        .prop_map(|(slot, prog, args, env, cwd, who, umask)| {
            let mut argv = vec![prog];
            argv.extend(args);
            let (user, group) = match who {
                Some((u, g)) => (Some(u), g),
                None => (None, None),
            };
            Op::Spawn(SpawnRequest {
                slot,
                argv,
                env,
                cwd,
                user,
                group,
                umask,
            })
        });
    prop_oneof![
        spawn,
        arb_slot().prop_map(|slot| Op::Attach { slot }),
        (arb_slot(), 1i32..=64).prop_map(|(slot, signal)| Op::Signal { slot, signal }),
        prop::option::of(arb_slot()).prop_map(|slot| Op::Query { slot }),
        prop_oneof![
            Just(RebootCmd::Restart),
            Just(RebootCmd::PowerOff),
            Just(RebootCmd::Halt)
        ]
        .prop_map(Op::Shutdown),
    ]
}

proptest! {
    #[test]
    fn json_renders_and_parses_back(j in arb_json()) {
        prop_assert_eq!(json::parse(j.render().as_bytes()), Ok(j));
    }

    #[test]
    fn json_parse_never_panics(bytes in prop::collection::vec(any::<u8>(), 0..200)) {
        let _ = json::parse(&bytes);
    }

    #[test]
    fn json_parse_never_panics_on_near_json(s in "[\\[\\]{}\":,0-9a-z\\\\ .eE+-]{0,60}") {
        let _ = json::parse(s.as_bytes());
    }

    #[test]
    fn every_request_renders_and_decodes_back(id in 0u64..=(i64::MAX as u64), op in arb_op()) {
        let r = Request { id, op };
        prop_assert_eq!(decode_request(&record(&render_request(&r))), Ok(r));
    }

    #[test]
    fn decoding_any_record_never_panics(bytes in prop::collection::vec(any::<u8>(), 0..300)) {
        let _ = decode_request(&bytes);
        let _ = decode_request(&frame(&String::from_utf8_lossy(&bytes)));
    }

    #[test]
    fn a_refusal_is_short_and_printable(bytes in prop::collection::vec(any::<u8>(), 0..300)) {
        if let Err(e) = decode_request(&frame(&String::from_utf8_lossy(&bytes))) {
            prop_assert!(e.why.chars().count() < 200, "{}", e.why);
            prop_assert!(!e.why.chars().any(|c| c.is_control()), "{:?}", e.why);
        }
    }

    #[test]
    fn replies_and_events_are_frames_of_valid_json(pid in 1i32.., code in any::<i32>(), text in any::<String>()) {
        for j in [
            render_reply(Some(1), &Answer::Started { pid }),
            render_reply(None, &Answer::Error(text.clone())),
            render_event(&Event::Exited { slot: "x".into(), pid, status: ExitStatus::Exited(code) }),
            render_event(&Event::SpawnFailed { slot: "x".into(), error: text.clone() }),
        ] {
            let rec = frame(&j.render());
            prop_assert_eq!(json::parse(unframe(&rec).unwrap()), Ok(j));
        }
    }
}

// --- account files -----------------------------------------------------------

const PASSWD: &str = "\
# a comment
root:x:0:0:root:/root:/bin/sh
+nis
postgres:x:105:110:PostgreSQL:/var/lib/postgresql:/bin/bash
app:x:1000:1000::/home/app:/bin/sh
broken:x:notanumber:1
app:x:2000:2000::/dup:/bin/sh
";

const GROUP: &str = "\
root:x:0:
postgres:x:110:
ssl-cert:x:111:postgres,app
app:x:1000:
logs:x:120: app , other
weird:x:nan:app
";

#[test]
fn accounts_resolve_like_initgroups() {
    assert_eq!(
        ident::resolve(PASSWD, GROUP, "postgres", None),
        Ok(Identity {
            user: "postgres".into(),
            uid: 105,
            gid: 110,
            groups: vec![110, 111]
        })
    );
    assert_eq!(
        ident::resolve(PASSWD, GROUP, "app", None),
        Ok(Identity {
            user: "app".into(),
            uid: 1000,
            gid: 1000,
            groups: vec![1000, 111, 120]
        }),
        "the first entry wins; members are trimmed; a bad gid is skipped"
    );
    assert_eq!(
        ident::resolve(PASSWD, GROUP, "app", Some("ssl-cert")).map(|i| (i.gid, i.groups)),
        Ok((111, vec![111, 120]))
    );
    assert!(ident::resolve(PASSWD, GROUP, "nobody", None).is_err());
    assert!(ident::resolve(PASSWD, GROUP, "broken", None).is_err());
    assert!(ident::resolve(PASSWD, GROUP, "+nis", None).is_err());
    assert!(ident::resolve(PASSWD, GROUP, "app", Some("nogroup")).is_err());
}

proptest! {
    #[test]
    fn a_rendered_account_resolves(
        user in "[a-z_][a-z0-9_-]{0,15}",
        uid in any::<u32>(),
        gid in any::<u32>(),
        extra in prop::collection::btree_set(any::<u32>(), 0..5),
    ) {
        let passwd = format!("root:x:0:0::/root:/bin/sh\n{user}:x:{uid}:{gid}::/home:/bin/sh\n");
        let mut group = String::new();
        for (i, g) in extra.iter().enumerate() {
            group.push_str(&format!("g{i}:x:{g}:root,{user}\n"));
        }
        let id = ident::resolve(&passwd, &group, &user, None).unwrap();
        prop_assert_eq!(id.uid, if user == "root" { 0 } else { uid });
        prop_assert_eq!(id.groups.first().copied(), Some(id.gid));
        for g in &extra {
            prop_assert!(id.groups.contains(g));
        }
        let mut sorted = id.groups.clone();
        sorted.sort();
        sorted.dedup();
        prop_assert_eq!(sorted.len(), id.groups.len(), "no duplicates");
    }

    #[test]
    fn account_parsing_never_panics(p in any::<String>(), g in any::<String>(), u in any::<String>()) {
        let _ = ident::resolve(&p, &g, &u, Some(&u));
    }
}

#[test]
fn protocol_constants() {
    assert_eq!(protocol::CHANNEL_FD, 3);
    assert_eq!(protocol::CHANNEL_ENV, "SALMON_INIT_FD");
}
