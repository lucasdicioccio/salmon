//! The machine disk: a small second disk, read once at boot, that holds what
//! differs between two machines of one image: the address and the secrets.
//!
//! It is [`MAGIC`], a 4-byte big-endian length, that many bytes of JSON, and
//! zeros up to the end of a sector. It can add no right: the ports, the
//! addresses the job may reach and its limits are in the image.
//!
//! No error here quotes what it read.

use std::net::Ipv4Addr;

use salmon_init::json::{self, Json};

use crate::spec::{address_and_prefix, fields, mask};
use crate::weak::Weak;

pub const MAGIC: &[u8; 16] = b"SALMON-MACHINE1\n";
/// The most a machine disk may hold.
pub const MAX: usize = 1 << 20;

#[derive(Clone, PartialEq, Eq)]
pub struct Machine {
    pub address: Ipv4Addr,
    pub prefix: u8,
    pub gateway: Option<Ipv4Addr>,
    pub secrets: Vec<Secret>,
    /// Whom to ask for names. Only a machine that salmon runs has a use for it.
    pub nameservers: Vec<Ipv4Addr>,
    /// It is for a machine that follows a declaration.
    pub follows: bool,
    pub weak: Weak,
}

/// Its `Debug` does not show the bytes.
#[derive(Clone, PartialEq, Eq)]
pub struct Secret {
    pub name: String,
    pub bytes: Vec<u8>,
}

impl std::fmt::Debug for Secret {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Secret({})", self.name)
    }
}

impl std::fmt::Debug for Machine {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Machine({}, {:?})", self.address, self.secrets)
    }
}

/// How long the JSON of a disk that starts with these bytes is. `None`: not a
/// machine disk.
pub fn document_length(head: &[u8]) -> Option<Result<usize, String>> {
    let rest = head.strip_prefix(MAGIC.as_slice())?;
    let len = rest
        .get(..4)
        .map(|b| b.iter().fold(0usize, |acc, x| acc << 8 | usize::from(*x)));
    Some(match len {
        Some(n) if n <= MAX => Ok(n),
        _ => Err("the machine disk says it is larger than it may be".into()),
    })
}

/// `[a-z0-9_-][a-z0-9._-]*`, at most 64: a file name that cannot be a path.
pub fn valid_secret_name(s: &str) -> bool {
    let fine = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit() || b"._-".contains(&b);
    (1..=64).contains(&s.len()) && !s.starts_with('.') && s.bytes().all(fine)
}

pub fn parse(document: &[u8]) -> Result<Machine, String> {
    // the parser's own words may quote its input
    let j = json::parse(document).map_err(|_| "the machine disk: not JSON as expected")?;
    #[cfg(feature = "weaken")]
    let (j, weak) = take_weak(j)?;
    #[cfg(not(feature = "weaken"))]
    let weak = Weak::default();
    let (j, nameservers) = take_nameservers(j)?;
    // whom salmon follows: salmon reads it and is strict about it
    let (j, follows) = match j {
        Json::Obj(kvs) => {
            let all = kvs.len();
            let rest: Vec<_> = kvs.into_iter().filter(|(k, _)| k != "follow").collect();
            let there = rest.len() < all;
            (Json::Obj(rest), there)
        }
        other => (other, false),
    };
    let [address, gateway, secrets] =
        fields(&j, "the machine disk", ["address", "gateway", "secrets"])
            .map_err(|_| "the machine disk: its fields are not address, gateway and secrets")?;
    let (address, prefix) = address
        .as_str()
        .and_then(address_and_prefix)
        .ok_or("the machine disk: address is not A.B.C.D/N")?;
    let gateway = match gateway {
        Json::Null => None,
        g => Some(
            g.as_str()
                .and_then(|g| g.parse::<Ipv4Addr>().ok())
                .filter(|g| u32::from(*g) & mask(prefix) == u32::from(address) & mask(prefix))
                .ok_or("the machine disk: gateway is not an address of the same network")?,
        ),
    };
    let Json::Obj(kvs) = secrets else {
        return Err("the machine disk: secrets is not an object".into());
    };
    let secrets = kvs
        .iter()
        .map(|(name, value)| {
            if !valid_secret_name(name) {
                return Err("the machine disk: a secret's name is not a file name".to_string());
            }
            let bytes = value
                .as_str()
                .and_then(base64)
                .ok_or("the machine disk: a secret is not base64")?;
            Ok(Secret {
                name: name.clone(),
                bytes,
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(Machine {
        address,
        prefix,
        gateway,
        secrets,
        nameservers,
        follows,
        weak,
    })
}

/// The one field that need not be there.
fn take_nameservers(j: Json) -> Result<(Json, Vec<Ipv4Addr>), String> {
    let Json::Obj(kvs) = j else {
        return Ok((j, Vec::new()));
    };
    let (named, rest): (Vec<_>, Vec<_>) = kvs.into_iter().partition(|(k, _)| k == "nameservers");
    let servers = match named.first() {
        None => Vec::new(),
        Some((_, v)) => v
            .as_arr()
            .filter(|a| (1..=3).contains(&a.len()))
            .and_then(|a| a.iter().map(|s| s.as_str()?.parse().ok()).collect())
            .ok_or("the machine disk: nameservers is not one to three addresses")?,
    };
    Ok((Json::Obj(rest), servers))
}

#[cfg(feature = "weaken")]
fn take_weak(j: Json) -> Result<(Json, Weak), String> {
    let Json::Obj(kvs) = j else {
        return Ok((j, Weak::default()));
    };
    let (weak, rest): (Vec<_>, Vec<_>) = kvs.into_iter().partition(|(k, _)| k == "weaken");
    let names: Vec<&str> = weak
        .iter()
        .flat_map(|(_, v)| v.as_arr().unwrap_or_default())
        .filter_map(Json::as_str)
        .collect();
    let w = Weak::of_names(&names).ok_or("weaken: an unknown name")?;
    Ok((Json::Obj(rest), w))
}

/// RFC 4648 with padding, nothing else.
pub fn base64(s: &str) -> Option<Vec<u8>> {
    let b = s.as_bytes();
    if b.len() % 4 != 0 {
        return None;
    }
    let digits = b.iter().rev().skip_while(|c| **c == b'=').count();
    if b.len() - digits > 2 {
        return None;
    }
    let mut out = Vec::with_capacity(b.len() / 4 * 3);
    let (mut acc, mut bits) = (0u32, 0u32);
    for c in b.iter().take(digits) {
        let v = match c {
            b'A'..=b'Z' => c - b'A',
            b'a'..=b'z' => c - b'a' + 26,
            b'0'..=b'9' => c - b'0' + 52,
            b'+' => 62,
            b'/' => 63,
            _ => return None,
        };
        acc = acc << 6 | u32::from(v);
        bits += 6;
        if bits >= 8 {
            bits -= 8;
            out.push((acc >> bits) as u8);
            acc &= (1 << bits) - 1;
        }
    }
    // the bits left over must be zero: one text per value
    (acc == 0).then_some(out)
}
