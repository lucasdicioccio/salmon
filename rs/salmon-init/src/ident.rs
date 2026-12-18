//! Who a spawned service runs as: account names to ids, from `/etc/passwd`
//! and `/etc/group`, by hand.
//!
//! The names are resolved in PID 1 before `fork` (nothing between `fork` and
//! `exec` may read a file or allocate), and without NSS: the image is
//! "minimal and known" (the spec), its accounts are files, and a static musl
//! binary has no NSS modules to load anyway. The supplementary groups are
//! `initgroups(3)`'s: the chosen group plus every group whose member list
//! names the user. The child then calls `setgroups`, `setgid`, `setuid`, in
//! that order (dropping the group after the user, or forgetting the
//! supplementary groups, are the classic mistakes).

/// A resolved identity, ready for `setgroups`/`setgid`/`setuid`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Identity {
    pub user: String,
    pub uid: u32,
    pub gid: u32,
    /// The supplementary groups, `gid` first, no duplicates.
    pub groups: Vec<u32>,
}

/// The most supplementary groups passed to `setgroups` (Linux's
/// `NGROUPS_MAX` is 65536; an image with more memberships than this is not
/// one salmon builds).
pub const MAX_GROUPS: usize = 1024;

/// The fields of one `passwd` or `group` line, or `None` for a blank line,
/// a comment, or a NIS `+`/`-` entry.
fn fields(line: &str) -> Option<Vec<&str>> {
    let line = line.trim_end_matches('\r');
    if line.is_empty() || line.starts_with('#') || line.starts_with('+') || line.starts_with('-') {
        return None;
    }
    Some(line.split(':').collect())
}

/// The first `passwd` entry named `user`: `(uid, gid)`.
pub fn lookup_user(passwd: &str, user: &str) -> Option<(u32, u32)> {
    passwd
        .lines()
        .filter_map(fields)
        .find_map(|f| match f.as_slice() {
            [name, _pw, uid, gid, ..] if *name == user => {
                Some((uid.parse().ok()?, gid.parse().ok()?))
            }
            _ => None,
        })
}

/// The first `group` entry named `group`: its gid.
pub fn lookup_group(groups: &str, group: &str) -> Option<u32> {
    groups
        .lines()
        .filter_map(fields)
        .find_map(|f| match f.as_slice() {
            [name, _pw, gid, ..] if *name == group => gid.parse().ok(),
            _ => None,
        })
}

/// Every gid whose member list names `user`.
pub fn memberships(groups: &str, user: &str) -> Vec<u32> {
    groups
        .lines()
        .filter_map(fields)
        .filter_map(|f| match f.as_slice() {
            [_name, _pw, gid, members, ..] if members.split(',').any(|m| m.trim() == user) => {
                gid.parse().ok()
            }
            _ => None,
        })
        .collect()
}

/// `user` (and, if given, `group` instead of the account's primary group)
/// against the two files' contents.
pub fn resolve(
    passwd: &str,
    groups: &str,
    user: &str,
    group: Option<&str>,
) -> Result<Identity, String> {
    let (uid, primary) = lookup_user(passwd, user)
        .ok_or_else(|| format!("no user {}", crate::config::echo(user)))?;
    let gid = match group {
        None => primary,
        Some(g) => {
            lookup_group(groups, g).ok_or_else(|| format!("no group {}", crate::config::echo(g)))?
        }
    };
    let mut all = vec![gid];
    for g in memberships(groups, user) {
        if !all.contains(&g) {
            all.push(g);
        }
    }
    if all.len() > MAX_GROUPS {
        return Err(format!("user {user} is in more than {MAX_GROUPS} groups"));
    }
    Ok(Identity {
        user: user.to_string(),
        uid,
        gid,
        groups: all,
    })
}
