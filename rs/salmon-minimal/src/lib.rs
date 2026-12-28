//! What runs beside `salmon-init` in the image of `specs/minimal-image.md`.
//!
//! The supervisor (`src/bin/supervisor.rs`) is started by PID 1, is root, and
//! is all there is besides the job. In order: it closes the writable places
//! PID 1 left open, reads what the image declares ([`spec`]) and what the
//! machine brings ([`machine`]), loads the packet rules ([`rules`]), only then
//! gives the network card its address, and starts the job ([`launch`]) in a
//! cgroup, a process namespace and a file tree of its own, as its own user,
//! without a capability and behind a system call filter ([`seccomp`]). Then
//! it keeps the job alive and says how it is doing ([`report`]).
//!
//! Anything that fails before the job starts ends the supervisor with a line
//! on the console, and PID 1 tries again: no step is skipped.
//!
//! Where salmon is the supervisor it starts this program for each program it
//! runs (`run`, or `program` for one of several, [`place`]).
//!
//! Only [`os`] and [`launch`] have `unsafe` in them; the rest is pure.

pub mod http;
pub mod launch;
pub mod machine;
pub mod netlink;
pub mod os;
pub mod place;
pub mod report;
pub mod rules;
pub mod seccomp;
pub mod spec;
pub mod weak;
