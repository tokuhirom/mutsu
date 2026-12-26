//! The exit status of a `Proc`. The attributes of one started with `:in` are
//! written while its child still runs; its status is known when the child has
//! been reaped, which the runtime does.

use super::{AttrMap, Value, ValueView};
use std::sync::OnceLock;

/// Waits for the child of a pid and answers its exit code and signal.
type Reaper = fn(i64) -> Option<(i64, i64)>;

static REAPER: OnceLock<Reaper> = OnceLock::new();

/// Register how a live child is reaped. The runtime does so when it starts the
/// first one; the first registration wins.
// Cost: O(1).
pub fn set_reaper(reaper: Reaper) {
    let _ = REAPER.set(reaper);
}

/// The exit code and the signal of the `Proc` with the attributes `attrs`,
/// waiting for its child when that still runs. The code is -1 when no child
/// has run.
// Cost: O(a), a = attributes, plus the wait.
pub fn exit_status(attrs: &AttrMap) -> (i64, i64) {
    let int_attr = |key: &str, absent: i64| match attrs.get(key).map(Value::view) {
        Some(ValueView::Int(n)) => n,
        _ => absent,
    };
    let is_live = matches!(
        attrs.get("live").map(Value::view),
        Some(ValueView::Bool(true))
    );
    let reaped = is_live
        .then(|| REAPER.get().and_then(|reap| reap(int_attr("pid", -1))))
        .flatten();
    reaped.unwrap_or_else(|| (int_attr("exitcode", -1), int_attr("signal", 0)))
}
