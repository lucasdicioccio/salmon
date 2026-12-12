//! `salmon-tunnel-kit`: the self-hosted tunnel's join kit
//! (`specs/self-hosted-tunnel.md`, section 7).
//!
//! It joins the tunnel as one WireGuard peer of the edge, in user space
//! (boringtun for WireGuard, smoltcp for TCP/IP), so it needs no
//! `CAP_NET_ADMIN`, no `/dev/net/tun` and no kernel module. TCP connections
//! that the edge's proxy opens to the kit's tunnel address, on the ports
//! `join.json` lists, are spliced to `127.0.0.1:<port>` (or to the entry's
//! `local_port`) in the kit's own network namespace: the service's, in the
//! wrapper and sidecar modes alike.

pub mod join;
pub mod key;
pub mod kit;
pub mod stack;
