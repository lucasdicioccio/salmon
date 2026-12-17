//! Whether to run, and how.
//!
//! As PID 1 the binary takes no arguments and parses none: the kernel passes
//! the cmdline words it does not recognise (`single`, `1`, ...) as argv, and
//! no word in it may stop a machine from booting. Anywhere else it refuses to
//! run unless asked for `--pretend`, because becoming init by accident on a
//! workstation would be memorable.

/// The getty PID 1 keeps on the serial console.
pub const GETTY: [&str; 5] = ["/sbin/agetty", "-L", "ttyS0", "115200", "vt100"];

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Mode {
    /// PID 1 on a real (virtual) machine.
    Init,
    /// A development run: a child subreaper, no mounts, no `reboot(2)`, no
    /// `kill(-1)`. `console` replaces the getty.
    Pretend { console: Vec<String> },
}

impl Mode {
    pub fn console(&self) -> Vec<String> {
        match self {
            Mode::Init => GETTY.iter().map(|s| s.to_string()).collect(),
            Mode::Pretend { console } => console.clone(),
        }
    }
}

pub const USAGE: &str = "usage: salmon-init                       (as PID 1 only; arguments are ignored)\n       salmon-init --pretend [-- CMD ARGS...]  (development: CMD replaces the getty)";

/// `pid` is `getpid()`, `args` excludes argv\[0\].
pub fn decide(pid: i32, args: &[String]) -> Result<Mode, String> {
    if pid == 1 {
        return Ok(Mode::Init);
    }
    match args.split_first() {
        Some((flag, rest)) if flag == "--pretend" => match rest.split_first() {
            None => Ok(Mode::Pretend {
                console: GETTY.iter().map(|s| s.to_string()).collect(),
            }),
            Some((dashes, cmd)) if dashes == "--" && !cmd.is_empty() => {
                // execv, not execvp: no PATH lookup between fork and exec
                if cmd.first().is_some_and(|p| p.starts_with('/')) {
                    Ok(Mode::Pretend {
                        console: cmd.to_vec(),
                    })
                } else {
                    Err(format!(
                        "the console command must be an absolute path\n{USAGE}"
                    ))
                }
            }
            _ => Err(format!("unexpected arguments after --pretend\n{USAGE}")),
        },
        _ => Err(format!(
            "refusing to run: not PID 1 (pid {pid}) and no --pretend\n{USAGE}"
        )),
    }
}
