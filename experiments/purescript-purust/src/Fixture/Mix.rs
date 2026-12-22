fn mix(z0: u64) -> u64 {
    let z1 = (z0 ^ (z0 >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
    let z2 = (z1 ^ (z1 >> 27)).wrapping_mul(0x94d049bb133111eb);
    z2 ^ (z2 >> 31)
}

pub fn drawT(seed: i64, layer: i64, p: i64, j: i64) -> i64 {
    let key = mix(mix((seed as u64) ^ 0x243f6a8885a308d3).wrapping_add(layer as u64))
        .wrapping_add(p as u64);
    let t = mix(key.wrapping_add((j as u64).wrapping_mul(0x9e3779b97f4a7c15))) % (j as u64);
    1 + t as i64
}

pub fn drawSalted(seed: i64, which: i64, others: i64) -> i64 {
    let salt: u64 = if which == 0 { 0x13198a2e03707344 } else { 0xa4093822299f31d0 };
    (mix((seed as u64) ^ salt) % (others as u64)) as i64
}

pub fn mulAddMod(a: i64, x: i64, b: i64, m: i64) -> i64 {
    (a * x + b).rem_euclid(m)
}
