//! The respawn slot: one process PID 1 keeps running, and when to start it
//! again after it ends.
//!
//! This is the spec's *PID-1 backoff*: a safety property, not a policy. It
//! never gives up (the getty, like the supervisor slot later, is the way back
//! into a broken machine); it grows the delay geometrically after quick
//! failures up to a ceiling, and resets it once a run lasted `stable_after`.
//! The defaults are the spec's compiled-in ones; `/etc/salmon-init.conf` and
//! the kernel cmdline override them per slot ([`crate::config`]). Times are
//! `CLOCK_MONOTONIC` offsets.
//!
//! **PID 1 defers, it never refuses.** A start asked for before the slot's
//! backoff is over is answered [`Admission::Deferred`] and remembered: the
//! slot becomes due at that instant and starts then, with no second request.

use std::time::Duration;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Policy {
    pub initial_delay: Duration,
    /// Integer on purpose: no float parsing or rounding in PID 1.
    pub multiplier: u32,
    pub max_delay: Duration,
    pub stable_after: Duration,
    /// Consecutive quick failures after which every further one is shouted.
    pub report_after: u32,
}

impl Default for Policy {
    fn default() -> Policy {
        Policy {
            initial_delay: Duration::from_millis(100),
            multiplier: 2,
            max_delay: Duration::from_secs(30),
            stable_after: Duration::from_secs(10),
            report_after: 5,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Slot {
    pub policy: Policy,
    /// The running process, if any.
    pub pid: Option<i32>,
    started_at: Duration,
    /// The delay the next quick failure will wait (before growing it).
    delay: Duration,
    /// Not before this instant.
    next_start: Duration,
    /// Quick failures in a row.
    pub failures: u32,
    /// Started again by PID 1 every time it ends.
    auto: bool,
    /// Should be running: always for an `auto` slot, until it ends for one
    /// started on request.
    wanted: bool,
}

/// What [`Slot::exited`] decided.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Respawn {
    pub at: Duration,
    pub failures: u32,
    /// The failure count reached the policy's `report_after`.
    pub loud: bool,
}

impl Policy {
    /// What a slot actually uses: a zero initial delay would spin, so it is at
    /// least 1 ms; a ceiling below the initial delay is the initial delay; a
    /// multiplier of 0 is 1.
    pub fn normalized(self) -> Policy {
        let initial_delay = self.initial_delay.max(Duration::from_millis(1));
        Policy {
            initial_delay,
            max_delay: self.max_delay.max(initial_delay),
            multiplier: self.multiplier.max(1),
            ..self
        }
    }
}

/// The answer to a request to start a slot's process.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Admission {
    /// Start it now.
    Now,
    /// Not yet: the slot is still backing off. The start is remembered and
    /// happens at `until` without being asked again.
    Deferred { until: Duration },
    /// It is already running.
    Running(i32),
}

/// What a slot is doing, as a `Query` would report it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SlotState {
    Running(i32),
    /// Not running, will be started at `until` (now or past: at the next turn).
    Deferred {
        until: Duration,
    },
    /// Not running and not wanted: nobody asked for it since it last ended.
    Idle,
}

impl Slot {
    /// A slot PID 1 keeps running by itself (the console, the supervisor):
    /// due now, and wanted again every time it ends.
    pub fn new(policy: Policy) -> Slot {
        let policy = policy.normalized();
        Slot {
            policy,
            pid: None,
            started_at: Duration::ZERO,
            delay: policy.initial_delay,
            next_start: Duration::ZERO,
            failures: 0,
            auto: true,
            wanted: true,
        }
    }

    /// A slot started only when asked ([`Slot::request`]): after its process
    /// ends it is idle until the next request. Its backoff still applies.
    pub fn on_request(policy: Policy) -> Slot {
        Slot {
            auto: false,
            wanted: false,
            ..Slot::new(policy)
        }
    }

    /// Wanted, nothing running, and the backoff has elapsed.
    pub fn due(&self, now: Duration) -> bool {
        self.wanted && self.pid.is_none() && now >= self.next_start
    }

    /// When the slot wants attention next, if it is waiting to start.
    pub fn wake_at(&self) -> Option<Duration> {
        if self.wanted && self.pid.is_none() {
            Some(self.next_start)
        } else {
            None
        }
    }

    /// Ask for the process to be started. Never refused: too early is
    /// [`Admission::Deferred`], and the slot then starts by itself at `until`.
    pub fn request(&mut self, now: Duration) -> Admission {
        if let Some(pid) = self.pid {
            return Admission::Running(pid);
        }
        self.wanted = true;
        if now >= self.next_start {
            Admission::Now
        } else {
            Admission::Deferred {
                until: self.next_start,
            }
        }
    }

    pub fn query(&self) -> SlotState {
        match self.pid {
            Some(pid) => SlotState::Running(pid),
            None if self.wanted => SlotState::Deferred {
                until: self.next_start,
            },
            None => SlotState::Idle,
        }
    }

    /// Stop starting it by itself (a supervisor slot whose command was
    /// removed). A running process is left alone.
    pub fn retire(&mut self) {
        self.auto = false;
        self.wanted = false;
    }

    /// Drop a deferred start of an on-request slot (a `signal` for a process
    /// that has not started yet: the caller wants it not to). Whether there
    /// was one. Never touches a slot PID 1 keeps running by itself.
    pub fn withdraw(&mut self) -> bool {
        if self.auto || self.pid.is_some() || !self.wanted {
            return false;
        }
        self.wanted = false;
        true
    }

    /// Whether PID 1 starts it again by itself every time it ends.
    pub fn is_auto(&self) -> bool {
        self.auto
    }

    /// Make an on-request or retired slot one PID 1 keeps running again.
    pub fn keep_running(&mut self) {
        self.auto = true;
        self.wanted = true;
    }

    /// Swap the policy (a re-read config). The same policy changes nothing.
    /// A different one starts the ladder again from its initial delay, and a
    /// start already scheduled is pulled in to no later than `now` plus that
    /// delay: a reload (or the cmdline escape hatch) is how a slot stuck
    /// behind an enormous ceiling comes back. The failure count is kept.
    pub fn set_policy(&mut self, policy: Policy, now: Duration) {
        let policy = policy.normalized();
        if policy == self.policy {
            return;
        }
        self.policy = policy;
        self.delay = policy.initial_delay;
        if self.pid.is_none() {
            self.next_start = self
                .next_start
                .min(now.saturating_add(policy.initial_delay));
        }
    }

    pub fn started(&mut self, pid: i32, now: Duration) {
        self.pid = Some(pid);
        self.started_at = now;
    }

    /// The process ended (or could not be started: `ran` is then zero).
    pub fn exited(&mut self, now: Duration) -> Respawn {
        let ran = now.saturating_sub(self.started_at);
        self.pid = None;
        self.wanted = self.auto;
        if ran >= self.policy.stable_after {
            self.failures = 0;
            self.delay = self.policy.initial_delay;
        }
        let wait = self.delay;
        self.failures = self.failures.saturating_add(1);
        self.delay = self
            .delay
            .saturating_mul(self.policy.multiplier)
            .min(self.policy.max_delay);
        self.next_start = now.saturating_add(wait);
        Respawn {
            at: self.next_start,
            failures: self.failures,
            loud: self.failures >= self.policy.report_after,
        }
    }

    /// [`Slot::exited`] for a spawn that failed before anything ran.
    pub fn failed_to_start(&mut self, now: Duration) -> Respawn {
        self.started_at = now;
        self.exited(now)
    }
}
