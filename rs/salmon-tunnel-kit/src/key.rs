//! The kit's private key: read from a file (`--key-file`), never from an
//! argument or the environment (`docker inspect` prints the environment).
//!
//! The file is what `wg genkey` writes: one base64 line of 32 bytes. No error
//! text and no `Debug` output carries the file's bytes, nor anything derived
//! from them.
//!
//! The file's mode is **not** checked, unlike `salmon-tui`'s token file: a
//! Docker or compose secret is mounted `0444` by default, and refusing it
//! would refuse the documented hand-off (spec 5.3).

use base64::Engine as _;
use std::fmt;
use std::path::Path;

pub struct PrivateKey([u8; 32]);

impl PrivateKey {
    pub fn from_bytes(b: [u8; 32]) -> PrivateKey {
        PrivateKey(b)
    }

    pub fn bytes(&self) -> [u8; 32] {
        self.0
    }

    /// The public half, base64, as `wg pubkey` prints it (it is public).
    pub fn public_base64(&self) -> String {
        let secret = boringtun::x25519::StaticSecret::from(self.0);
        let public = boringtun::x25519::PublicKey::from(&secret);
        base64::engine::general_purpose::STANDARD.encode(public.as_bytes())
    }
}

impl fmt::Debug for PrivateKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("PrivateKey(<redacted>)")
    }
}

impl Drop for PrivateKey {
    fn drop(&mut self) {
        self.0 = [0; 32];
    }
}

/// Parse the contents of a key file. The error names what is wrong, never
/// the contents.
pub fn parse(text: &[u8]) -> Result<PrivateKey, String> {
    let trimmed = std::str::from_utf8(text)
        .map_err(|_| "the key file is not text".to_string())?
        .trim();
    if trimmed.is_empty() {
        return Err("the key file is empty".into());
    }
    if trimmed.split_whitespace().count() != 1 {
        return Err("the key file holds more than one word".into());
    }
    match base64::engine::general_purpose::STANDARD.decode(trimmed) {
        Ok(b) if b.len() == 32 => {
            let mut k = [0u8; 32];
            k.copy_from_slice(&b);
            Ok(PrivateKey(k))
        }
        _ => Err("the key file is not a base64 WireGuard key (32 bytes)".into()),
    }
}

pub fn read(path: &Path) -> Result<PrivateKey, String> {
    let bytes = std::fs::read(path).map_err(|e| format!("key file {}: {}", path.display(), e.kind()))?;
    parse(&bytes).map_err(|e| format!("key file {}: {e}", path.display()))
}
