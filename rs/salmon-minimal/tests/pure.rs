//! The pure parts: the two documents, the packet rules, the filter of system
//! calls, what goes to the console.

use std::net::Ipv4Addr;
use std::time::Duration;

use proptest::prelude::*;
use salmon_init::json::{self, Json};
use salmon_minimal::machine::{self, base64, Secret, MAGIC};
use salmon_minimal::netlink::{attr, configure, error_code, messages, no_rules, replace_rules};
use salmon_minimal::report::{
    clean, is_full, mount_problems, oom_kills, read_turn, redact, status, write_turn, HealthState,
    JobState, Lines, Numbers, Quota, Seen, MAX_LINE, MIN_REDACTED,
};
use salmon_minimal::rules::{allows, collision, rules, several, Chain, Packet, ROOT};
use salmon_minimal::spec::{self, Network, Outgoing, Protocol, Sink, Spec, Status};
use salmon_minimal::{http, place, seccomp};

const FIXTURE: &[u8] = include_bytes!("../../fixtures/minimal-image.json");

fn fixture(key: &str) -> Vec<Json> {
    let j = json::parse(FIXTURE).unwrap();
    j.get(key).unwrap().as_arr().unwrap().to_vec()
}

fn example(i: usize) -> Spec {
    spec::parse(fixture("specs")[i].render().as_bytes()).unwrap()
}

// ---- the documents --------------------------------------------------------

#[test]
fn the_fixtures_specs_are_read() {
    let first = example(0);
    assert_eq!(first.job.argv, ["/job/standin", "8080"]);
    assert_eq!((first.job.uid, first.job.port), (10000, Some(8080)));
    let second = example(1);
    assert_eq!(second.outgoing.len(), 2);
    assert_eq!(second.job.env[0], ("TZ".into(), "UTC".into()));
    assert_eq!(second.job.cpu_percent, Some(150));
    assert_eq!(second.status.sink.unwrap().port, 9000);
    assert_eq!(example(2).job.port, None);
}

#[test]
fn the_fixtures_refusals_are_refused() {
    for (key, parse) in [
        (
            "refused_specs",
            (|b| spec::parse(b).is_ok()) as fn(&[u8]) -> bool,
        ),
        ("refused_machines", |b| machine::parse(b).is_ok()),
    ] {
        for r in fixture(key) {
            let why = r.get("why").unwrap().as_str().unwrap();
            // with the feature for tests, the one more field is known
            if cfg!(feature = "weaken") && why == "a weakening" {
                continue;
            }
            let document = r.get("document").unwrap().render();
            assert!(!parse(document.as_bytes()), "{key}: {why}");
        }
    }
}

#[test]
fn the_fixtures_machines_are_read() {
    let all = fixture("machines");
    let m = machine::parse(all[0].render().as_bytes()).unwrap();
    assert_eq!((m.address, m.prefix), (Ipv4Addr::new(10, 0, 2, 15), 24));
    assert_eq!(m.gateway, Some(Ipv4Addr::new(10, 0, 2, 2)));
    assert_eq!(m.secrets[0].bytes, b"correct horse battery");
    assert_eq!(m.secrets[1].bytes, (0..=255).collect::<Vec<u8>>());
    assert!(!format!("{m:?}").contains("horse"));
    let bare = machine::parse(all[1].render().as_bytes()).unwrap();
    assert_eq!((bare.gateway, bare.secrets.len()), (None, 0));
    assert_eq!(bare.nameservers, Vec::<Ipv4Addr>::new());
    let naming = machine::parse(all[2].render().as_bytes()).unwrap();
    let servers = [Ipv4Addr::new(10, 0, 2, 3), Ipv4Addr::new(192, 0, 2, 53)];
    assert_eq!(naming.nameservers, servers);
    // whom salmon follows is salmon's to read
    let follower = machine::parse(all[3].render().as_bytes()).unwrap();
    assert!(follower.follows && !bare.follows);
}

#[test]
fn no_rules_is_one_transaction_too() {
    let (bytes, acks) = no_rules();
    let kinds: Vec<u16> = messages(&bytes).iter().map(|(k, _, _)| *k).collect();
    assert_eq!((kinds, acks), (vec![16, 0xa00, 0xa02, 17], vec![1, 2]));
}

#[test]
fn a_machine_disk_is_known_by_its_first_bytes() {
    let head = |len: u32| [MAGIC.as_slice(), &len.to_be_bytes()].concat();
    assert_eq!(machine::document_length(&head(300)), Some(Ok(300)));
    assert!(machine::document_length(&head(u32::MAX)).unwrap().is_err());
    assert_eq!(machine::document_length(&[0; 20]), None);
    assert_eq!(machine::document_length(b""), None);
    assert!(machine::document_length(MAGIC).unwrap().is_err());
}

fn encode(bytes: &[u8]) -> String {
    const ABC: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::new();
    for c in bytes.chunks(3) {
        let n = c
            .iter()
            .chain([0, 0].iter())
            .take(3)
            .fold(0usize, |a, b| a << 8 | usize::from(*b));
        for i in 0..4 {
            out.push(if i <= c.len() {
                ABC[n >> (18 - 6 * i) & 63] as char
            } else {
                '='
            });
        }
    }
    out
}

proptest! {
    /// What a runner leaves is what the next one finds; the end is one line.
    #[test]
    fn a_turn_is_handed_on(starts in any::<u64>(), end in proptest::option::of("[ -~]{1,40}")) {
        let text = write_turn(starts, end.as_deref());
        prop_assert_eq!(read_turn(&text), (starts, end));
    }

    #[test]
    fn a_broken_turn_is_the_first(text in "[^0-9+].{0,20}") {
        prop_assert_eq!(read_turn(&text), (0, None));
    }

    #[test]
    fn base64_reads_what_was_encoded(bytes in proptest::collection::vec(any::<u8>(), 0..80)) {
        prop_assert_eq!(base64(&encode(&bytes)), Some(bytes));
    }

    /// One text per value: whatever is read is what encoding gives.
    #[test]
    fn base64_reads_nothing_else(text in "[A-Za-z0-9+/=]{0,12}") {
        if let Some(bytes) = base64(&text) {
            prop_assert_eq!(encode(&bytes), text);
        }
    }

    /// No error about the machine disk tells what is in it.
    #[test]
    fn a_broken_machine_disk_is_not_quoted(cut in 0usize..200, flip in 0usize..200) {
        let secret = "c3VwZXJzZWNyZXR2YWx1ZQ==";
        let mut d = format!(r#"{{"address":"10.0.0.2/24","gateway":null,"secrets":{{"x":"{secret}"}}}}"#).into_bytes();
        if let Some(b) = d.get_mut(flip) { *b ^= 0x11; }
        d.truncate(cut);
        if let Err(e) = machine::parse(&d) {
            prop_assert!(!e.contains("c3Vw") && !e.contains("Z0"), "{}", e);
        }
    }

    #[test]
    fn no_bytes_panic(bytes in proptest::collection::vec(any::<u8>(), 0..200)) {
        let _ = spec::parse(&bytes);
        let _ = machine::parse(&bytes);
        let _ = machine::document_length(&bytes);
        let _ = messages(&bytes);
        let _ = http::parse_get(&bytes);
        let _ = mount_problems(&String::from_utf8_lossy(&bytes));
    }
}

// ---- the packet rules -----------------------------------------------------

fn network() -> impl Strategy<Value = Network> {
    // few addresses, so that packets and networks meet
    (0u32..64, 26u8..=32).prop_map(|(a, prefix)| Network {
        address: Ipv4Addr::from((0x0a00_0000 | a) & spec::mask(prefix)),
        prefix,
    })
}

fn protocol() -> impl Strategy<Value = Protocol> {
    prop_oneof![Just(Protocol::Tcp), Just(Protocol::Udp)]
}

fn declared() -> impl Strategy<Value = Spec> {
    let out = (network(), protocol(), 1u16..5).prop_map(|(network, protocol, port)| Outgoing {
        network,
        protocol,
        port,
    });
    let sink = (0u32..64, 1u16..5).prop_map(|(a, port)| Sink {
        address: Ipv4Addr::from(0x0a00_0000 | a),
        port,
        path: "/".into(),
    });
    (
        proptest::option::of(1024u16..1028),
        proptest::collection::vec(out, 0..4),
        proptest::option::of(sink),
    )
        .prop_map(|(port, outgoing, sink)| {
            let mut s = example(2);
            s.job.port = port;
            s.outgoing = outgoing;
            s.status.sink = sink;
            s
        })
}

fn packet() -> impl Strategy<Value = Packet> {
    (
        any::<bool>(),
        any::<bool>(),
        protocol(),
        0u32..64,
        prop_oneof![1u16..5, 1024u16..1028],
        prop_oneof![Just(ROOT), Just(10000u32), Just(10001)],
    )
        .prop_map(|(input, known, protocol, a, port, sender)| Packet {
            chain: if input { Chain::Input } else { Chain::Output },
            loopback: false,
            known,
            protocol,
            to: Ipv4Addr::from(0x0a00_0000 | a),
            port,
            sender,
        })
}

proptest! {
    /// In: the job's port and nothing else. Out: the job to what is declared,
    /// the supervisor to its sink, nobody else anywhere.
    #[test]
    fn a_new_packet_passes_only_if_it_is_declared(s in declared(), p in packet()) {
        let p = Packet { known: false, ..p };
        let wanted = match p.chain {
            Chain::Input => p.protocol == Protocol::Tcp && s.job.port == Some(p.port),
            Chain::Output if p.sender == s.job.uid => s.outgoing.iter().any(|o| {
                o.network.contains(p.to) && o.protocol == p.protocol && o.port == p.port
            }),
            Chain::Output if p.sender == ROOT => s.status.sink.as_ref().is_some_and(|k| {
                p.protocol == Protocol::Tcp && (k.address, k.port) == (p.to, p.port)
            }),
            Chain::Output => false,
        };
        prop_assert_eq!(allows(&rules(&s), &p), wanted);
    }

    #[test]
    fn answers_and_the_loopback_pass(s in declared(), p in packet(), lo in any::<bool>()) {
        let p = Packet { known: !lo, loopback: lo, ..p };
        prop_assert!(allows(&rules(&s), &p));
    }

    /// The batch is well formed: every message is found again, each with a
    /// number of its own, all but the two brackets acknowledged, one message
    /// per rule after the table and the chains.
    #[test]
    fn the_batch_is_one_transaction(s in declared()) {
        let all = rules(&s);
        let (bytes, acks) = replace_rules(&all);
        prop_assert_eq!(bytes.len() % 4, 0);
        let found = messages(&bytes);
        let kinds: Vec<u16> = found.iter().map(|(k, _, _)| *k).collect();
        let mut expected = vec![16, 0xa00, 0xa02, 0xa00, 0xa03, 0xa03];
        expected.extend(all.iter().map(|_| 0xa06));
        expected.push(17);
        prop_assert_eq!(kinds, expected);
        let numbers: Vec<u32> = found[1..found.len() - 1].iter().map(|(_, s, _)| *s).collect();
        prop_assert_eq!(numbers, acks);
    }

    #[test]
    fn a_network_reads_only_without_bits_after_its_prefix(a in any::<u32>(), prefix in 0u8..=32) {
        let ip = Ipv4Addr::from(a);
        let read = Network::parse(&format!("{ip}/{prefix}"));
        prop_assert_eq!(read.is_some(), a & !spec::mask(prefix) == 0);
        if let Some(n) = read {
            prop_assert!(n.contains(ip));
        }
    }
}

#[test]
fn an_attribute_is_padded_but_does_not_count_the_padding() {
    assert_eq!(attr(7, b"ab"), [6, 0, 7, 0, b'a', b'b', 0, 0]);
    assert_eq!(attr(1, b""), [4, 0, 1, 0]);
}

/// The rule for the job's port as the `nft` program sends `meta nfproto ipv4
/// meta l4proto tcp th dport 8080 accept`: the bytes of its last expressions.
#[test]
fn the_ports_rule_byte_for_byte() {
    let (bytes, _) = replace_rules(&rules(&example(0)));
    let all = messages(&bytes);
    let rule = &all[all.len() - 2].2;
    let hex: String = rule.iter().map(|b| format!("{b:02x}")).collect();
    // payload: register 1, transport header, offset 2, length 2
    assert!(hex.contains("0c0001007061796c6f616400240002800800010000000001080002000000000208000300000000020800040000000002"), "{hex}");
    // cmp: register 1, equal, 0x1f90
    assert!(
        hex.contains("08000100636d700020000280080001000000000108000200000000000c00038006000100"),
        "{hex}"
    );
    assert!(hex.contains("060001001f900000"), "{hex}");
    // immediate: the verdict, accept
    assert!(hex.ends_with("0e000100696d6d6564696174650000001c0002800800010000000000100002800c0002800800010000000001"), "{hex}");
}

#[test]
fn the_card_gets_its_address_then_goes_up_then_the_route() {
    let ip = Ipv4Addr::new(10, 0, 2, 15);
    let steps = configure(2, ip, 24, Some(Ipv4Addr::new(10, 0, 2, 2)));
    let kinds: Vec<u16> = steps.iter().map(|m| messages(m)[0].0).collect();
    assert_eq!(kinds, [20, 16, 24]);
    assert_eq!(configure(2, ip, 24, None).len(), 2);
    let address = &messages(&steps[0])[0].2;
    assert_eq!(address[..8], [2, 24, 0, 0, 2, 0, 0, 0]);
    assert_eq!(address[8..16], [8, 0, 2, 0, 10, 0, 2, 15]);
}

#[test]
fn an_error_of_the_kernel_is_its_errno() {
    assert_eq!(error_code(&(-1i32).to_ne_bytes()), 1);
    assert_eq!(error_code(&0i32.to_ne_bytes()), 0);
    assert_ne!(error_code(b""), 0);
}

// ---- the filter -----------------------------------------------------------

const X86_64: u32 = 0xc000_003e;

fn asked(nr: u32, first: u32) -> u32 {
    seccomp::run(&seccomp::program(), nr, X86_64, [first, 0, 0, 0, 0, 0]).unwrap()
}

#[test]
fn the_filter_refuses_what_it_lists() {
    for (name, nr) in seccomp::REFUSED {
        assert_eq!(asked(*nr, 0), seccomp::refuse(libc::EPERM), "{name}");
    }
    assert_eq!(asked(435, 0), seccomp::refuse(libc::ENOSYS));
    // clone: a thread or a child, not a namespace
    assert_eq!(asked(56, 0x003d_0f00), seccomp::ALLOW);
    assert_eq!(asked(56, 0x11), seccomp::ALLOW);
    for namespace in [0x2_0000, 0x1000_0000, 0x2000_0000, 0x4000_0000] {
        assert_eq!(asked(56, 0x11 | namespace), seccomp::refuse(libc::EPERM));
    }
    // socket: unix and IPv4
    for (family, answer) in [
        (libc::AF_UNIX, seccomp::ALLOW),
        (libc::AF_INET, seccomp::ALLOW),
        (libc::AF_INET6, seccomp::refuse(libc::EAFNOSUPPORT)),
        (libc::AF_NETLINK, seccomp::refuse(libc::EAFNOSUPPORT)),
        (libc::AF_PACKET, seccomp::refuse(libc::EAFNOSUPPORT)),
    ] {
        assert_eq!(asked(41, family as u32), answer, "{family}");
    }
}

/// The numbers against the libc's, for those it has a name for.
#[cfg(target_arch = "x86_64")]
#[test]
fn the_filters_numbers_are_the_right_ones() {
    let known = [
        ("ptrace", libc::SYS_ptrace),
        ("mount", libc::SYS_mount),
        ("umount2", libc::SYS_umount2),
        ("unshare", libc::SYS_unshare),
        ("setns", libc::SYS_setns),
        ("bpf", libc::SYS_bpf),
        ("keyctl", libc::SYS_keyctl),
        ("io_uring_setup", libc::SYS_io_uring_setup),
        ("finit_module", libc::SYS_finit_module),
        ("process_vm_writev", libc::SYS_process_vm_writev),
        ("reboot", libc::SYS_reboot),
        ("open_by_handle_at", libc::SYS_open_by_handle_at),
        ("userfaultfd", libc::SYS_userfaultfd),
    ];
    for (name, nr) in known {
        let ours = seccomp::REFUSED.iter().find(|(n, _)| *n == name).unwrap().1;
        assert_eq!(i64::from(ours), nr as i64, "{name}");
    }
}

proptest! {
    /// Every number has an answer, and one that is not listed passes.
    #[test]
    fn the_filter_answers_everything(nr in 0u32..600, args in any::<[u32; 6]>()) {
        let a = seccomp::run(&seccomp::program(), nr, X86_64, args).unwrap();
        let listed = seccomp::REFUSED.iter().any(|(_, n)| *n == nr);
        if ![41, 56, 435].contains(&nr) {
            prop_assert_eq!(a != seccomp::ALLOW, listed);
        }
    }

    #[test]
    fn another_architecture_is_killed(nr in any::<u32>(), arch in any::<u32>()) {
        prop_assume!(arch != X86_64);
        let p = seccomp::program();
        prop_assert_eq!(seccomp::run(&p, nr, arch, [0; 6]), Some(seccomp::KILL));
        prop_assert_eq!(seccomp::run(&p, nr | 0x4000_0000, X86_64, [0; 6]), Some(seccomp::KILL));
    }
}

// ---- the console ----------------------------------------------------------

fn secret(bytes: &[u8]) -> Secret {
    Secret {
        name: "s".into(),
        bytes: bytes.to_vec(),
    }
}

proptest! {
    #[test]
    fn a_secret_never_passes(
        s in proptest::collection::vec(b'a'..b'e', MIN_REDACTED..12),
        t in proptest::collection::vec(b'a'..b'e', MIN_REDACTED..12),
        before in "[f-h ]{0,9}", between in "[f-h]{1,3}", after in "[f-h ]{0,9}",
    ) {
        let line = [before.as_bytes(), &s, between.as_bytes(), &t, after.as_bytes()].concat();
        let secrets = [secret(&s), secret(&[t.as_slice(), b"\n"].concat())];
        let out = redact(&line, &secrets);
        prop_assert!(!out.windows(s.len()).any(|w| w == s), "{:?}", out);
        prop_assert!(!out.windows(t.len()).any(|w| w == t), "{:?}", out);
        prop_assert!(out.starts_with(before.as_bytes()) && out.ends_with(after.as_bytes()));
        prop_assert_eq!(redact(&line, &[]), line);
    }

    /// Whatever the job writes is one short line without control characters.
    #[test]
    fn a_line_stays_a_line(bytes in proptest::collection::vec(any::<u8>(), 0..3000)) {
        let c = clean(&bytes);
        prop_assert!(!c.chars().any(char::is_control));
        prop_assert!(c.chars().count() <= MAX_LINE + 3);
    }

    /// Cut anywhere, the same lines come out.
    #[test]
    fn lines_do_not_depend_on_the_reads(text in "[ab\n]{0,60}", cut in 0usize..60) {
        let bytes = text.as_bytes();
        let (a, b) = bytes.split_at(cut.min(bytes.len()));
        let mut l = Lines::default();
        let mut got = l.push(a);
        got.extend(l.push(b));
        got.extend(l.finish());
        let mut whole: Vec<&[u8]> = bytes.split(|c| *c == b'\n').collect();
        if whole.last().is_some_and(|x| x.is_empty()) { whole.pop(); }
        prop_assert_eq!(got, whole);
    }

    /// Never more than the burst and what the time since allows.
    #[test]
    fn the_quota_holds(gaps in proptest::collection::vec(0u64..400, 0..2000)) {
        let mut q = Quota::new(Duration::ZERO);
        let (mut now, mut passed) = (Duration::ZERO, 0u64);
        for g in &gaps {
            now += Duration::from_millis(*g);
            passed += u64::from(q.take(now));
        }
        let most = u64::from(Quota::BURST) + now.as_secs() * u64::from(Quota::PER_SECOND);
        prop_assert!(passed <= most);
        prop_assert_eq!(passed + q.dropped, gaps.len() as u64);
    }
}

#[test]
fn a_line_without_an_end_is_cut() {
    let mut l = Lines::default();
    assert_eq!(l.push(&vec![b'x'; Lines::MAX + 1]).len(), 1);
    assert_eq!(l.finish(), Some(b"x".to_vec()));
}

#[test]
fn the_status_is_one_line_of_json() {
    let seen = Seen {
        job: JobState::Waiting,
        starts: 2,
        last_end: Some("killed by signal 9 (out of memory)".into()),
        health: HealthState::Unknown,
        oom_kills: 1,
        scratch_full: true,
    };
    let numbers = Numbers {
        uptime_s: 12,
        memory_used: 5,
        memory_limit: 10,
        scratch_used: 3,
        scratch_limit: 4,
        lines_dropped: 0,
    };
    let s = status("standin", "b", &seen, &numbers);
    assert!(!s.contains('\n'));
    let expected = r#"{"salmon-minimal-status":1,"name":"standin","boot":"b","uptime_s":12,"job":{"state":"waiting","starts":2,"last_end":"killed by signal 9 (out of memory)","health":"unknown"},"memory":{"used":5,"limit":10,"oom_kills":1},"scratch":{"used":3,"limit":4,"full":true},"lines_dropped":0}"#;
    assert_eq!(s, expected);
}

#[test]
fn small_readings() {
    assert_eq!(oom_kills("low 0\noom 3\noom_kill 2\noom_group_kill 1\n"), 2);
    assert_eq!(oom_kills(""), 0);
    assert!(is_full(96, 100) && !is_full(90, 100) && !is_full(0, 0));
    assert_eq!(http::status_code(b"HTTP/1.1 204"), Some(204));
    assert_eq!(http::status_code(b"SSH-2.0-Open"), None);
    let g = http::parse_get(b"GET /a?b=1&c HTTP/1.1\r\nHost: x\r\n\r\n").unwrap();
    assert_eq!(
        (g.path.as_str(), g.arg("b"), g.arg("c")),
        ("/a", Some("1"), Some(""))
    );
    assert_eq!(http::parse_get(b"POST / HTTP/1.1\r\n"), Err(405));
    assert_eq!(http::parse_get(b"\x16\x03\x01"), Err(400));
}

// ---- the mounts -----------------------------------------------------------

const GOOD: &str = "\
20 1 254:2 / / ro,relatime - squashfs /dev/root ro,errors=continue
21 20 0:5 / /proc rw,nosuid,nodev,noexec,relatime - proc proc rw
22 20 0:6 / /sys rw,nosuid,nodev,noexec,relatime - sysfs sysfs rw
23 20 0:7 / /dev rw,nosuid,noexec,relatime - devtmpfs devtmpfs rw,size=1024k,mode=755
24 23 0:8 / /dev/pts rw,nosuid,noexec,relatime - devpts devpts rw,gid=5,mode=620
25 20 0:9 / /run rw,nosuid,nodev,noexec,relatime - tmpfs tmpfs rw,size=1024k,mode=755
26 20 0:10 / /secrets ro,nosuid,nodev,noexec - tmpfs tmpfs ro,size=2048k,mode=500
";

#[test]
fn good_mounts_have_no_problem() {
    assert_eq!(mount_problems(GOOD), Vec::<String>::new());
}

#[test]
fn each_bad_mount_is_seen() {
    for (from, to) in [
        (
            "/ ro,relatime - squashfs /dev/root ro",
            "/ rw,relatime - ext4 /dev/root rw",
        ),
        ("/run rw,nosuid,nodev,noexec", "/run rw,nosuid,nodev"),
        (
            "/run rw,nosuid,nodev,noexec,relatime - tmpfs tmpfs rw,size=1024k",
            "/run rw,nosuid,nodev,noexec,relatime - tmpfs tmpfs rw",
        ),
        (
            "- tmpfs tmpfs rw,size=1024k,mode=755\n26",
            "- ext4 /dev/vdc rw,size=1\n26",
        ),
        ("/dev rw,nosuid,noexec", "/dev rw,nosuid"),
        (
            "20 1 254:2 / / ro,relatime - squashfs /dev/root ro,errors=continue\n",
            "",
        ),
        ("- proc proc rw", "proc proc rw"),
    ] {
        let bad = GOOD.replace(from, to);
        assert_ne!(bad, GOOD, "{from}");
        assert_eq!(
            mount_problems(&bad).len(),
            1,
            "{to}: {:?}",
            mount_problems(&bad)
        );
    }
}

// ---- several programs -----------------------------------------------------

/// Two programs that may be on one machine, and whom salmon talks to.
fn pair() -> impl Strategy<Value = (Spec, Spec)> {
    (declared(), declared()).prop_filter_map("they collide", |(a, mut b)| {
        b.name = "other".into();
        b.job.uid = 10001;
        b.status.sink = None;
        let a = Spec {
            status: Status {
                sink: None,
                ..a.status.clone()
            },
            ..a
        };
        collision(&a, &b).is_none().then_some((a, b))
    })
}

const REGISTRY: (Ipv4Addr, u16) = (Ipv4Addr::new(10, 0, 0, 9), 1027);

proptest! {
    /// Each program has what it declared and nothing of the other's; salmon
    /// has its two addresses.
    #[test]
    fn several_programs_have_their_own_rules((a, b) in pair(), p in packet()) {
        let p = Packet { known: false, ..p };
        let to = |s: &Spec| s.outgoing.iter().any(|o| {
            o.network.contains(p.to) && o.protocol == p.protocol && o.port == p.port
        });
        let tcp = p.protocol == Protocol::Tcp;
        let wanted = match (p.chain, p.sender) {
            (Chain::Input, _) => tcp && [a.job.port, b.job.port].contains(&Some(p.port)),
            (_, ROOT) => tcp && REGISTRY == (p.to, p.port),
            (_, 10000) => to(&a),
            (_, 10001) => to(&b),
            _ => false,
        };
        prop_assert_eq!(allows(&several(&[REGISTRY], &[a, b], false), &p), wanted);
    }

    /// On the loopback a program reaches its own port and no other, declared
    /// addresses aside; root, which asks for its health, any.
    #[test]
    fn the_loopback_is_for_ones_own_port((a, b) in pair(), p in packet()) {
        let p = Packet { chain: Chain::Output, loopback: true, known: false, to: Ipv4Addr::LOCALHOST, ..p };
        let own = |s: &Spec| (p.protocol == Protocol::Tcp && s.job.port == Some(p.port))
            || s.outgoing.iter().any(|o| {
                o.network.contains(p.to) && o.protocol == p.protocol && o.port == p.port
            });
        let wanted = match p.sender {
            ROOT => true,
            10000 => own(&a),
            10001 => own(&b),
            _ => false,
        };
        let programs = [a, b];
        prop_assert_eq!(allows(&several(&[REGISTRY], &programs, false), &p), wanted);
        prop_assert!(allows(&several(&[REGISTRY], &programs, true), &p));
    }

    #[test]
    fn answers_pass((a, b) in pair(), p in packet()) {
        let p = Packet { known: true, ..p };
        prop_assert!(allows(&several(&[], &[a, b], false), &p));
    }
}

#[test]
fn programs_that_share_a_user_or_a_port_do_not_run_together() {
    let a = example(0);
    let mut b = Spec {
        name: "b".into(),
        ..a.clone()
    };
    assert!(place::beside(&a, &[b.clone()]).is_some());
    b.job.uid += 1;
    assert!(place::beside(&a, &[b.clone()]).is_some());
    b.job.port = Some(8081);
    assert_eq!(place::beside(&a, &[b.clone()]), None);
    b.job.port = None;
    assert_eq!(place::beside(&a, &[b]), None);
    // the version before of the same program
    assert_eq!(place::beside(&a, &[a.clone()]), None);
}

const SEALED: &str = "\
40 25 0:20 / /run/salmon-programs/a/1 rw,nosuid,nodev,noexec - tmpfs tmpfs rw,size=10k
41 40 0:21 / /run/salmon-programs/a/1 ro,nosuid,nodev - tmpfs tmpfs ro,size=10k
";

#[test]
fn a_program_is_not_run_from_where_it_can_be_written() {
    let at = "/run/salmon-programs/a/1";
    assert_eq!(place::sealed_problem(SEALED, at), None);
    for (from, to) in [
        ("tmpfs ro,size", "tmpfs rw,size"),
        ("ro,nosuid,nodev - ", "rw,nosuid,nodev - "),
        ("ro,nosuid,nodev - ", "ro,nodev - "),
        ("ro,nosuid,nodev - ", "ro,nosuid - "),
    ] {
        let bad = SEALED.replace(from, to);
        assert_ne!(bad, SEALED);
        assert!(place::sealed_problem(&bad, at).is_some(), "{from}");
    }
    assert!(place::sealed_problem(SEALED, "/run/salmon-programs/a/2").is_some());
    assert!(place::sealed_problem("", at).is_some());
    // what can be run is not something to stop a boot for, once sealed
    let mounts = GOOD.to_string() + SEALED.lines().last().unwrap() + "\n";
    assert_eq!(mount_problems(&mounts), Vec::<String>::new());
}

#[test]
fn places_are_apart_and_names_are_no_paths() {
    let of = |n: &str| place::Place::of(n, "/f", "v", &["token"]);
    let (a, b) = (of("a").unwrap(), of("b").unwrap());
    assert!(a.cgroup != b.cgroup && a.secrets != b.secrets && a.turn != b.turn);
    for bad in ["", "..", "a/b", "A", "a.b"] {
        assert_eq!(of(bad), None, "{bad}");
    }
    assert_eq!(place::Place::only().cgroup, "/sys/fs/cgroup/job");
}

#[test]
fn whom_salmon_talks_to() {
    let good = place::addresses("10.0.0.9:1027\n10.0.0.8:80\n").unwrap();
    assert_eq!(good, vec![REGISTRY, (Ipv4Addr::new(10, 0, 0, 8), 80)]);
    assert_eq!(place::addresses(""), Ok(vec![]));
    for bad in ["10.0.0.9", "example.com:80", "10.0.0.9:0", "10.0.0.9:80 x"] {
        assert!(place::addresses(bad).is_err(), "{bad}");
    }
}

#[test]
fn salmon_reads_the_version_and_the_status() {
    let s = place::status_file("1 \"x\"", "{}");
    assert_eq!(s, r#"{"version":"1 \"x\"","status":{}}"#);
}
