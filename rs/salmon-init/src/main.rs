//! `salmon-init`: see the library documentation and specs/salmon-as-init.md.

use std::panic::{catch_unwind, AssertUnwindSafe};
use std::time::Duration;

use salmon_init::host::Host;
use salmon_init::init::{Control, Init, Phase};
use salmon_init::mode::{self, Mode};
use salmon_init::sys::Sys;

fn main() {
    // SAFETY: getpid cannot fail.
    let pid = unsafe { libc::getpid() };
    // lossy: as PID 1 the words are ignored anyway, and args() would panic
    let args: Vec<String> = std::env::args_os()
        .skip(1)
        .map(|a| a.to_string_lossy().into_owned())
        .collect();
    let mode = match mode::decide(pid, &args) {
        Ok(m) => m,
        Err(msg) => {
            eprintln!("salmon-init: {msg}");
            std::process::exit(2);
        }
    };
    let pretend = matches!(mode, Mode::Pretend { .. });
    let mut host = Host::new(pretend);
    let mut init = Init::with_sources(mode.console(), mode.sources());

    if catch_unwind(AssertUnwindSafe(|| init.boot(&mut host))).is_err() {
        host.log("!!! panic during stage 0; carrying on to the loop");
    }
    loop {
        match catch_unwind(AssertUnwindSafe(|| init.tick(&mut host))) {
            Ok(Control::Continue) => {}
            Ok(Control::Rebooted(cmd)) => {
                if host.pretend() {
                    host.log(&format!("done ({})", cmd.describe()));
                    std::process::exit(0);
                }
                // reboot(2) does not return on success; if it ever does,
                // PID 1 still may not exit
                host.log("!!! reboot(2) returned; parked");
                init.phase = Phase::Parked;
            }
            Err(_) => {
                // never let a panic reach the kernel, and never spin on one
                host.log("!!! panic in the main loop; carrying on");
                std::thread::sleep(Duration::from_secs(1));
            }
        }
    }
}
