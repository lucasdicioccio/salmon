//! The stand-in job: an HTTP server that computes something bounded and keeps
//! nothing. `GET /primes?upto=N` counts the primes up to N, with N at most
//! [`MOST`]; `GET /health` answers.
//!
//! Its port is its only argument.

use std::net::{Ipv4Addr, TcpListener};

use salmon_minimal::http::{self, Get};

/// A sieve of this many bytes, one per thread at a time.
const MOST: usize = 2_000_000;
const THREADS: usize = 4;

fn primes(upto: usize) -> usize {
    let mut composite = vec![false; upto + 1];
    let mut count = 0;
    for n in 2..=upto {
        if composite[n] {
            continue;
        }
        count += 1;
        for m in (n * n..=upto).step_by(n) {
            composite[m] = true;
        }
    }
    count
}

fn handle(get: &Get) -> (u16, String) {
    match get.path.as_str() {
        "/health" => (200, "good\n".into()),
        "/primes" => match get.arg("upto").and_then(|n| n.parse().ok()) {
            Some(n) if n <= MOST => (200, format!("{}\n", primes(n))),
            _ => (400, format!("upto: a whole number, at most {MOST}\n")),
        },
        _ => (404, String::new()),
    }
}

fn main() {
    let port = std::env::args().nth(1).and_then(|p| p.parse::<u16>().ok());
    let Some(port) = port else {
        eprintln!("usage: salmon-standin-job PORT");
        std::process::exit(2);
    };
    let served = TcpListener::bind((Ipv4Addr::UNSPECIFIED, port)).and_then(|l| {
        println!("stand-in: listening on {port}");
        http::serve(l, THREADS, handle)
    });
    if let Err(e) = served {
        eprintln!("stand-in: {e}");
        std::process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_primes() {
        assert_eq!([0, 1, 2, 10, 100, 1000].map(primes), [0, 0, 1, 4, 25, 168]);
        assert_eq!(primes(MOST), 148_933);
    }

    #[test]
    fn refuses_more_than_it_may_compute() {
        let get = |t: &str| http::parse_get(format!("GET {t} HTTP/1.1\r\n").as_bytes()).unwrap();
        assert_eq!(handle(&get("/primes?upto=100")), (200, "25\n".into()));
        assert_eq!(handle(&get("/primes?upto=2000001")).0, 400);
        assert_eq!(handle(&get("/primes?upto=-1")).0, 400);
        assert_eq!(handle(&get("/primes")).0, 400);
        assert_eq!(handle(&get("/")).0, 404);
    }
}
