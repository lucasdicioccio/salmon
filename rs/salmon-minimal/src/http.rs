//! As much HTTP as the two jobs of this crate and the health check need: one
//! request per connection, no body, small answers.

use std::io::{Read, Write};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::Arc;
use std::time::Duration;

/// The longest request that is read.
pub const MAX_REQUEST: usize = 4096;
const TIMEOUT: Duration = Duration::from_secs(5);

/// A `GET`'s path and its query, not decoded.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Get {
    pub path: String,
    pub query: Vec<(String, String)>,
}

impl Get {
    pub fn arg(&self, name: &str) -> Option<&str> {
        self.query
            .iter()
            .find(|(k, _)| k == name)
            .map(|(_, v)| v.as_str())
    }
}

/// The request line of `head`, or the status to refuse it with.
pub fn parse_get(head: &[u8]) -> Result<Get, u16> {
    let line = head.split(|b| *b == b'\r' || *b == b'\n').next();
    let line = line
        .and_then(|l| std::str::from_utf8(l).ok())
        .ok_or(400u16)?;
    let mut words = line.split(' ');
    let (method, target, version) = (words.next(), words.next(), words.next());
    let (Some(method), Some(target), Some(version), None) = (method, target, version, words.next())
    else {
        return Err(400);
    };
    if !version.starts_with("HTTP/1.") || !target.starts_with('/') {
        return Err(400);
    }
    if method != "GET" {
        return Err(405);
    }
    let (path, query) = target.split_once('?').unwrap_or((target, ""));
    Ok(Get {
        path: path.to_string(),
        query: query
            .split('&')
            .filter(|p| !p.is_empty())
            .map(|p| p.split_once('=').unwrap_or((p, "")))
            .map(|(k, v)| (k.to_string(), v.to_string()))
            .collect(),
    })
}

pub fn answer(code: u16, body: &str) -> Vec<u8> {
    let reason = match code {
        200 => "OK",
        400 => "Bad Request",
        404 => "Not Found",
        405 => "Method Not Allowed",
        431 => "Request Header Fields Too Large",
        _ => "Unavailable",
    };
    format!(
        "HTTP/1.1 {code} {reason}\r\nContent-Type: text/plain\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
        body.len()
    )
    .into_bytes()
}

fn read_head(s: &mut TcpStream) -> Result<Vec<u8>, u16> {
    let mut head = Vec::new();
    let mut buf = [0u8; 1024];
    loop {
        match s.read(&mut buf) {
            Ok(n) if n > 0 => head.extend(&buf[..n]),
            _ => return Err(400),
        }
        if head.windows(4).any(|w| w == b"\r\n\r\n") {
            return Ok(head);
        }
        if head.len() >= MAX_REQUEST {
            return Err(431);
        }
    }
}

/// Serve with `threads` threads, each one connection at a time: what a client
/// can take from the job is bounded by that number.
pub fn serve(
    listener: TcpListener,
    threads: usize,
    handle: impl Fn(&Get) -> (u16, String) + Send + Sync + 'static,
) -> std::io::Result<()> {
    let handle = Arc::new(handle);
    let listener = Arc::new(listener);
    let mut all = Vec::new();
    for _ in 0..threads {
        let (listener, handle) = (listener.clone(), handle.clone());
        all.push(std::thread::Builder::new().spawn(move || loop {
            let Ok((mut s, _)) = listener.accept() else {
                std::thread::sleep(Duration::from_millis(50));
                continue;
            };
            let _ = s.set_read_timeout(Some(TIMEOUT));
            let _ = s.set_write_timeout(Some(TIMEOUT));
            let (code, body) = match read_head(&mut s).and_then(|h| parse_get(&h)) {
                Ok(get) => handle(&get),
                Err(code) => (code, String::new()),
            };
            let _ = s.write_all(&answer(code, &body));
        })?);
    }
    for t in all {
        let _ = t.join();
    }
    Ok(())
}

/// Send `request` and give back the status code of what comes.
pub fn ask(to: SocketAddr, request: &[u8], timeout: Duration) -> Result<u16, String> {
    let mut s = TcpStream::connect_timeout(&to, timeout).map_err(|e| e.to_string())?;
    let _ = s.set_read_timeout(Some(timeout));
    let _ = s.set_write_timeout(Some(timeout));
    s.write_all(request).map_err(|e| e.to_string())?;
    let mut head = [0u8; 12];
    s.read_exact(&mut head).map_err(|e| e.to_string())?;
    status_code(&head).ok_or_else(|| "not an answer of HTTP".to_string())
}

/// `HTTP/1.x NNN`.
pub fn status_code(head: &[u8]) -> Option<u16> {
    let rest = head.strip_prefix(b"HTTP/1.")?;
    std::str::from_utf8(rest.get(2..5)?).ok()?.parse().ok()
}
