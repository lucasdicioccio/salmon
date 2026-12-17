//! The respawn slot: one process PID 1 keeps running, and when to start it
//! again after it ends.
//!
//! This is the spec's *PID-1 backoff*: a safety property, not a policy. It
//! never gives up (the getty, like the supervisor slot later, is the way back
//! into a broken machine); it grows the delay geometrically after quick
//! failures up to a ceiling, and resets it once a run lasted `stable_after`.
//! The defaults are the spec's compiled-in ones; `/etc/salmon-init.conf` is a
//! later milestone. Times are `CLOCK_MONOTONIC` offsets.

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
}

/// What [`Slot::exited`] decided.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Respawn {
    pub at: Duration,
    pub failures: u32,
    /// The failure count reached the policy's `report_after`.
    pub loud: bool,
}

impl Slot {
    /// A slot due now.
    pub fn new(policy: Policy) -> Slot {
        let policy = Policy {
            // a zero initial delay would spin; a ceiling below it is the initial
            initial_delay: policy.initial_delay.max(Duration::from_millis(1)),
            max_delay: policy
                .max_delay
                .max(policy.initial_delay.max(Duration::from_millis(1))),
            multiplier: policy.multiplier.max(1),
            ..policy
        };
        Slot {
            policy,
            pid: None,
            started_at: Duration::ZERO,
            delay: policy.initial_delay,
            next_start: Duration::ZERO,
            failures: 0,
        }
    }

    /// Nothing running, and the backoff has elapsed.
    pub fn due(&self, now: Duration) -> bool {
        self.pid.is_none() && now >= self.next_start
    }

    /// When the slot wants attention next, if it is waiting to start.
    pub fn wake_at(&self) -> Option<Duration> {
        if self.pid.is_none() {
            Some(self.next_start)
        } else {
            None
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
