//! The one `/proc` parse PID 1 does: the parent pid in `/proc/<pid>/stat`.
//!
//! Used only by `--pretend`, which must not `kill(-1)` a workstation and so
//! signals its own children instead. The command name sits between the first
//! `(` and the *last* `)`, and may itself hold spaces and parentheses.

/// `ppid` from the text of `/proc/<pid>/stat`.
pub fn ppid_of_stat(stat: &str) -> Option<i32> {
    let close = stat.rfind(')')?;
    let rest = stat.get(close + 1..)?;
    let mut fields = rest.split_ascii_whitespace();
    let _state = fields.next()?;
    fields.next()?.parse().ok()
}
