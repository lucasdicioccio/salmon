fn fnv(mut h: u64, bytes: &[u8]) -> u64 {
    for b in bytes {
        h = (h ^ *b as u64).wrapping_mul(0x100000001b3);
    }
    h
}

fn finish(z0: u64) -> u64 {
    let z1 = (z0 ^ (z0 >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
    let z2 = (z1 ^ (z1 >> 27)).wrapping_mul(0x94d049bb133111eb);
    z2 ^ (z2 >> 31)
}

const DIGITS: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";

/// The 64-bit hash of KIND, NUL, KEY as 11 base64url digits, most significant first.
pub fn hashText(kind: &str, key: &str) -> String {
    let h = finish(fnv(fnv(fnv(0xcbf29ce484222325, kind.as_bytes()), &[0]), key.as_bytes()));
    let mut out = String::with_capacity(11);
    for i in (0..11).rev() {
        out.push(DIGITS[((h >> (6 * i)) & 63) as usize] as char);
    }
    out
}

pub fn bucket(text: &str) -> i64 {
    (fnv(0xcbf29ce484222325, text.as_bytes()) >> 20) as i64 & 0x3fff_ffff
}
