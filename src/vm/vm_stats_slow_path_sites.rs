//! `MUTSU_VM_STATS` counter of the call sites that entered the by-name method
//! dispatchers (`Interpreter::call_method_with_values` and its mutating
//! counterpart), kept out of
//! `vm_stats.rs` so that file does not grow. Reported as one untruncated line:
//!
//! `slow-path-sites: N file:line/method=count …`
//!
//! It is the dynamic ranking of the by-name dispatch
//! `scripts/check-slow-path.py` bans new sites of: `scripts/slow-path-survey.sh --sites` sums
//! it over many scripts, so the sites real workloads reach are retired first
//! (#20195). The site is the caller's `Location` (`#[track_caller]`); a
//! wrapper that relays its own caller (`vm_call_method_with_values`) passes
//! that one, so the line names the code that chose the slow path.

use std::collections::HashMap;
use std::sync::{Mutex, OnceLock};

use super::vm_stats::enabled;

/// `(file, line, method)` of a by-name method dispatch's call site.
type SiteKey = (&'static str, u32, String);

fn by_key() -> &'static Mutex<HashMap<SiteKey, u64>> {
    static MAP: OnceLock<Mutex<HashMap<SiteKey, u64>>> = OnceLock::new();
    MAP.get_or_init(Default::default)
}

/// Count one by-name dispatch of `method` from `site`.
// Cost: O(1) when stats are off; one hash-map update, m = the method name's
// length, when on.
#[inline]
pub(crate) fn record(site: &'static std::panic::Location<'static>, method: &str) {
    if !enabled() {
        return;
    }
    if let Ok(mut map) = by_key().lock() {
        *map.entry((site.file(), site.line(), method.to_string()))
            .or_insert(0) += 1;
    }
}

/// Print the `slow-path-sites` line (nothing when no site was reached).
// Cost: O(s log s), s = distinct (site, method) pairs.
pub(crate) fn dump() {
    let Ok(map) = by_key().lock() else {
        return;
    };
    if map.is_empty() {
        return;
    }
    let mut entries: Vec<(&SiteKey, &u64)> = map.iter().collect();
    entries.sort();
    let all: Vec<String> = entries
        .iter()
        .map(|((file, line, method), count)| format!("{file}:{line}/{method}={count}"))
        .collect();
    eprintln!(
        "[mutsu vm-stats] slow-path-sites: {} {}",
        all.len(),
        all.join(" ")
    );
}
