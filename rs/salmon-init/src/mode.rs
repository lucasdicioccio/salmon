//! Whether to run, and how.
//!
//! As PID 1 the binary takes no arguments and parses none: the kernel passes
//! the cmdline words it does not recognise (`single`, `1`, ...) as argv, and
//! no word in it may stop a machine from booting. Anywhere else it refuses to
//! run unless asked for `--pretend`, because becoming init by accident on a
//! workstation would be memorable.

use crate::init::Sources;

/// The getty PID 1 keeps on the serial console.
pub const GETTY: [&str; 5] = ["/sbin/agetty", "-L", "ttyS0", "115200", "vt100"];

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Mode {
    /// PID 1 on a real (virtual) machine.
    Init,
    /// A development run: a child subreaper, no mounts, no `reboot(2)`, no
    /// `kill(-1)`. `console` replaces the getty; `conf` and `cmdline` stand
    /// for `/etc/salmon-init.conf` and `/proc/cmdline`, which a pretend run
    /// does not read (the workstation's are not its own).
    Pretend {
        console: Vec<String>,
        conf: Option<String>,
        cmdline: Option<String>,
        /// Stands for `/run/salmon-init`: with it the control socket and
        /// the service logs are real (`DIR/control`, `DIR/log/<slot>`);
        /// without it a pretend run has no control socket.
        run_dir: Option<String>,
    },
}

impl Mode {
    pub fn console(&self) -> Vec<String> {
        match self {
            Mode::Init => getty(),
            Mode::Pretend { console, .. } => console.clone(),
        }
    }

    pub fn sources(&self) -> Sources {
        match self {
            Mode::Init => Sources::pid1(),
            Mode::Pretend {
                conf,
                cmdline,
                run_dir,
                ..
            } => Sources {
                conf: conf.clone(),
                cmdline: cmdline.clone(),
                run_dir: run_dir.clone(),
                // the accounts a pretend child would really get
                ..Sources::pid1()
            },
        }
    }
}

fn getty() -> Vec<String> {
    GETTY.iter().map(|s| s.to_string()).collect()
}

pub const USAGE: &str = "usage: salmon-init                       (as PID 1 only; arguments are ignored)\n       salmon-init --pretend [--conf FILE] [--cmdline FILE] [--run-dir DIR] [-- CMD ARGS...]\n                                         (development: CMD replaces the getty, FILEs stand for\n                                          /etc/salmon-init.conf and /proc/cmdline, DIR for\n                                          /run/salmon-init)";

/// `pid` is `getpid()`, `args` excludes argv\[0\].
pub fn decide(pid: i32, args: &[String]) -> Result<Mode, String> {
    if pid == 1 {
        return Ok(Mode::Init);
    }
    let Some((flag, mut rest)) = args.split_first() else {
        return Err(refusal(pid));
    };
    if flag != "--pretend" {
        return Err(refusal(pid));
    }
    let mut conf = None;
    let mut cmdline = None;
    let mut run_dir = None;
    loop {
        match rest {
            [opt, file, more @ ..]
                if opt == "--conf" || opt == "--cmdline" || opt == "--run-dir" =>
            {
                let slot = if opt == "--conf" {
                    &mut conf
                } else if opt == "--cmdline" {
                    &mut cmdline
                } else {
                    &mut run_dir
                };
                if slot.is_some() {
                    return Err(format!("{opt} given twice\n{USAGE}"));
                }
                *slot = Some(file.clone());
                rest = more;
            }
            [] => {
                return Ok(Mode::Pretend {
                    console: getty(),
                    conf,
                    cmdline,
                    run_dir,
                })
            }
            [dashes, cmd @ ..] if dashes == "--" && !cmd.is_empty() => {
                // execv, not execvp: no PATH lookup between fork and exec
                return if cmd.first().is_some_and(|p| p.starts_with('/')) {
                    Ok(Mode::Pretend {
                        console: cmd.to_vec(),
                        conf,
                        cmdline,
                        run_dir,
                    })
                } else {
                    Err(format!(
                        "the console command must be an absolute path\n{USAGE}"
                    ))
                };
            }
            _ => return Err(format!("unexpected arguments after --pretend\n{USAGE}")),
        }
    }
}

fn refusal(pid: i32) -> String {
    format!("refusing to run: not PID 1 (pid {pid}) and no --pretend\n{USAGE}")
}
