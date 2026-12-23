use base64::Engine;
use hmac::Mac;
use sha2::Digest;
use std::io::{Read, Write};
use std::os::unix::fs::{chown, MetadataExt, OpenOptionsExt, PermissionsExt};
use std::path::Path;
use std::process::{Command, Stdio};

const B64: base64::engine::GeneralPurpose = base64::engine::general_purpose::STANDARD;

fn at(path: &str, e: std::io::Error) -> String {
    format!("{path}: {e}")
}

// Processes ------------------------------------------------------------------

pub struct Var {
    pub name: String,
    pub value: String,
}

pub struct Process {
    pub program: String,
    pub arguments: Vec<String>,
    pub set: Vec<Var>,
    pub stdin: String,
}

pub struct Finished {
    pub code: i64,
    pub out: String,
    pub err: String,
}

pub fn run(p: Process) -> Result<Finished, String> {
    let mut child = Command::new(&p.program)
        .args(&p.arguments)
        .envs(p.set.iter().map(|v| (&v.name, &v.value)))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|e| at(&p.program, e))?;
    // Fed from a thread: a child that fills its output pipe before it has
    // read its input would otherwise wait for us while we wait for it.
    let mut pipe = child.stdin.take().expect("stdin was piped");
    let text = p.stdin;
    let feeder = std::thread::spawn(move || {
        // a child that does not read its input is not a failure of ours
        let _ = pipe.write_all(text.as_bytes());
    });
    let done = child.wait_with_output().map_err(|e| at(&p.program, e))?;
    let _ = feeder.join();
    Ok(Finished {
        code: done.status.code().unwrap_or(-1) as i64,
        out: String::from_utf8_lossy(&done.stdout).into_owned(),
        err: String::from_utf8_lossy(&done.stderr).into_owned(),
    })
}

// Bytes ----------------------------------------------------------------------

pub struct Bytes(Vec<u8>);

pub fn readBytes(path: &str) -> Result<Bytes, String> {
    std::fs::read(path).map(Bytes).map_err(|e| at(path, e))
}

pub fn utf8(text: &str) -> Bytes {
    Bytes(text.as_bytes().to_vec())
}

pub fn concatBytes(a: &Bytes, b: &Bytes) -> Bytes {
    Bytes([a.0.as_slice(), b.0.as_slice()].concat())
}

pub fn byteLength(a: &Bytes) -> i64 {
    a.0.len() as i64
}

fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|b| format!("{b:02x}")).collect()
}

pub fn sha256Hex(a: &Bytes) -> String {
    hex(&sha2::Sha256::digest(&a.0))
}

pub fn sha256Short(a: &Bytes) -> String {
    let mut s = base64::engine::general_purpose::URL_SAFE.encode(sha2::Sha256::digest(&a.0));
    s.truncate(12);
    s
}

// The process itself ---------------------------------------------------------

pub fn args() -> Vec<String> {
    std::env::args().skip(1).collect()
}

pub fn readStdin() -> Result<String, String> {
    let mut text = String::new();
    std::io::stdin().read_to_string(&mut text).map_err(|e| at("stdin", e))?;
    Ok(text)
}

pub fn complain(line: &str) {
    eprintln!("{line}");
}

pub fn exit(code: i64) {
    let _ = std::io::stdout().flush();
    std::process::exit(code as i32)
}

pub fn residentPeakKb() -> i64 {
    std::fs::read_to_string("/proc/self/status")
        .unwrap_or_default()
        .lines()
        .find_map(|l| l.strip_prefix("VmHWM:")?.split_whitespace().next()?.parse().ok())
        .unwrap_or(0)
}

pub fn nowMs() -> f64 {
    static START: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
    START.get_or_init(std::time::Instant::now).elapsed().as_secs_f64() * 1000.0
}

// Files ----------------------------------------------------------------------

pub fn readText(path: &str) -> Result<String, String> {
    std::fs::read_to_string(path).map_err(|e| at(path, e))
}

pub fn exists(path: &str) -> bool {
    Path::new(path).exists()
}

pub fn isAscii(text: &str) -> bool {
    text.is_ascii()
}

pub fn createDirectories(path: &str) -> Result<(), String> {
    std::fs::create_dir_all(path).map_err(|e| at(path, e))
}

fn unless_absent(path: &str, r: std::io::Result<()>) -> Result<(), String> {
    match r {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(at(path, e)),
        _ => Ok(()),
    }
}

pub fn removeDirectoryIfPresent(path: &str) -> Result<(), String> {
    unless_absent(path, std::fs::remove_dir(path))
}

pub fn removeFileIfPresent(path: &str) -> Result<(), String> {
    unless_absent(path, std::fs::remove_file(path))
}

pub fn sameFile(a: &str, b: &str) -> bool {
    a == b
        || match (std::fs::metadata(a), std::fs::metadata(b)) {
            (Ok(x), Ok(y)) => x.dev() == y.dev() && x.ino() == y.ino(),
            _ => false,
        }
}

fn gid_of(group: &str) -> Result<u32, String> {
    let text = std::fs::read_to_string("/etc/group").map_err(|e| at("/etc/group", e))?;
    text.lines()
        .find_map(|l| {
            let mut f = l.split(':');
            (f.next()? == group).then(|| f.nth(1)?.parse().ok())?
        })
        .ok_or_else(|| format!("no group named {group}"))
}

pub fn copyOwned(source: &str, target: &str, group: &str, mode: i64) -> Result<(), String> {
    let gid = gid_of(group)?;
    let bytes = std::fs::read(source).map_err(|e| at(source, e))?;
    let temp = format!("{target}.salmon-{}", std::process::id());
    let write = || -> std::io::Result<()> {
        let mut f = std::fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .mode(0o600)
            .open(&temp)?;
        f.write_all(&bytes)?;
        chown(&temp, None, Some(gid))?;
        f.set_permissions(std::fs::Permissions::from_mode(mode as u32))?;
        f.sync_all()?;
        std::fs::rename(&temp, target)
    };
    write().map_err(|e| {
        let _ = std::fs::remove_file(&temp);
        at(target, e)
    })
}

pub fn copyIsCurrent(source: &str, target: &str, group: &str, mode: i64) -> Result<bool, String> {
    let wanted = std::fs::read(source).map_err(|e| at(source, e))?;
    let Ok(meta) = std::fs::metadata(target) else { return Ok(false) };
    Ok(meta.gid() == gid_of(group)?
        && meta.mode() & 0o7777 == mode as u32
        && std::fs::read(target).map_err(|e| at(target, e))? == wanted)
}

pub fn dropNewlines(path: &str) -> Result<(), String> {
    let bytes = std::fs::read(path).map_err(|e| at(path, e))?;
    let kept: Vec<u8> = bytes.into_iter().filter(|b| *b != b'\n').collect();
    std::fs::write(path, kept).map_err(|e| at(path, e))
}

// PostgreSQL's password verifiers --------------------------------------------

pub fn randomSalt() -> Result<String, String> {
    let mut salt = [0u8; 16];
    std::fs::File::open("/dev/urandom")
        .and_then(|mut f| f.read_exact(&mut salt))
        .map_err(|e| at("/dev/urandom", e))?;
    Ok(B64.encode(salt))
}

fn hmac256(key: &[u8], data: &[&[u8]]) -> [u8; 32] {
    let mut m = <hmac::Hmac<sha2::Sha256> as Mac>::new_from_slice(key).expect("any key length");
    data.iter().for_each(|d| m.update(d));
    m.finalize().into_bytes().into()
}

/// `STOREDKEY:SERVERKEY` (RFC 5802), for an ASCII password.
fn scram_keys(iterations: i64, salt: &[u8], password: &str) -> String {
    let mut u = hmac256(password.as_bytes(), &[salt, &[0, 0, 0, 1]]);
    let mut salted = u;
    for _ in 1..iterations {
        u = hmac256(password.as_bytes(), &[&u]);
        salted.iter_mut().zip(u).for_each(|(a, b)| *a ^= b);
    }
    let stored = sha2::Sha256::digest(hmac256(&salted, &[b"Client Key"]));
    let server = hmac256(&salted, &[b"Server Key"]);
    format!("{}:{}", B64.encode(stored), B64.encode(server))
}

pub fn scramVerifier(iterations: i64, salt: &str, password: &str) -> String {
    let raw = B64.decode(salt).unwrap_or_default();
    format!("SCRAM-SHA-256${iterations}:{salt}${}", scram_keys(iterations, &raw, password))
}

pub fn scramMatches(verifier: &str, password: &str) -> i64 {
    let told = || -> Option<bool> {
        let (params, keys) = verifier.strip_prefix("SCRAM-SHA-256$")?.split_once('$')?;
        let (iterations, salt) = params.split_once(':')?;
        let iterations: i64 = iterations.parse().ok()?;
        let salt = B64.decode(salt).ok()?;
        if !(1..=1_000_000).contains(&iterations) || !password.is_ascii() {
            return None;
        }
        Some(keys == scram_keys(iterations, &salt, password))
    };
    told().map_or(-1, |same| same as i64)
}

pub fn md5Hex(text: &str) -> String {
    hex(&md5::Md5::digest(text.as_bytes()))
}
