//! `join.json` and the key file: what is read, what is refused, and that no
//! refusal or `Debug` output carries a key's bytes.

use base64::Engine as _;
use salmon_tunnel_kit::{join, key};
use std::net::Ipv4Addr;

const FIXTURE: &str = include_str!("../../fixtures/join.json");

#[test]
fn the_fixture_reads() {
    let j = join::parse(FIXTURE).unwrap();
    assert_eq!(j.endpoint, "203.0.113.7:51820");
    assert_eq!(j.address, Ipv4Addr::new(10, 77, 0, 20));
    assert_eq!(j.subnet, (Ipv4Addr::new(10, 77, 0, 0), 24));
    assert_eq!(j.keepalive_seconds, Some(25));
    assert_eq!(j.ports, vec![8080]);
    assert!(j.subnet_contains(Ipv4Addr::new(10, 77, 0, 1)));
    assert!(!j.subnet_contains(Ipv4Addr::new(10, 78, 0, 1)));
}

fn with(f: impl FnOnce(&mut serde_json::Map<String, serde_json::Value>)) -> Result<join::Join, Vec<String>> {
    let mut v: serde_json::Value = serde_json::from_str(FIXTURE).unwrap();
    f(v.as_object_mut().unwrap());
    join::parse(&v.to_string())
}

#[test]
fn keepalive_zero_is_off() {
    let j = with(|o| {
        o.insert("keepalive_seconds".into(), 0.into());
    })
    .unwrap();
    assert_eq!(j.keepalive_seconds, None);
}

#[test]
fn every_refusal_is_collected() {
    let problems = with(|o| {
        o.insert("keepalive_secnds".into(), 25.into());
        o.remove("keepalive_seconds");
        o.insert("version".into(), 2.into());
        o.insert("endpoint".into(), "edge.example.com".into());
        o.insert("edge_public_key".into(), "not-a-key".into());
        o.insert("address".into(), "10.78.0.20".into());
        o.insert("ports".into(), serde_json::json!([8080, 8080, 0, 70000]));
    })
    .unwrap_err();
    let all = problems.join("\n");
    for expected in [
        "unknown key \"keepalive_secnds\"",
        "version 2",
        "keepalive_seconds: missing",
        "endpoint \"edge.example.com\" is not host:port",
        "edge_public_key is not a base64 WireGuard key",
        "address 10.78.0.20 is outside subnet 10.77.0.0/24",
        "port 8080 is listed twice",
        "ports: 0 is not a TCP port",
        "ports: 70000 is not a TCP port",
    ] {
        assert!(all.contains(expected), "missing {expected:?} in:\n{all}");
    }
}

#[test]
fn not_json_and_empty_ports_are_refused() {
    assert!(join::parse("{").is_err());
    assert!(join::parse("[]").is_err());
    assert!(with(|o| {
        o.insert("ports".into(), serde_json::json!([]));
    })
    .is_err());
}

#[test]
fn a_wg_genkey_line_reads() {
    let raw = [7u8; 32];
    let line = format!("{}\n", base64::engine::general_purpose::STANDARD.encode(raw));
    let k = key::parse(line.as_bytes()).unwrap();
    assert_eq!(k.bytes(), raw);
    assert_eq!(format!("{k:?}"), "PrivateKey(<redacted>)");
}

#[test]
fn a_refused_key_file_is_not_echoed() {
    let good = base64::engine::general_purpose::STANDARD.encode([9u8; 32]);
    let cases = [
        format!("{good} {good}"),               // two words
        good[..20].to_string(),                 // truncated
        format!("{good}AAAA"),                  // too long
        String::new(),
    ];
    for c in cases {
        let e = key::parse(c.as_bytes()).unwrap_err();
        if !c.is_empty() {
            assert!(!e.contains(&c[..8]), "{e:?} echoes the file");
        }
        assert!(!e.contains(&good[..8]), "{e:?} echoes the key");
    }
}
