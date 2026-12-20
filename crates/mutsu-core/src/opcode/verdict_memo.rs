//! A per-routine memo of a verdict computed from the routine's own compiled
//! shape (its signature, return spec and body flags), such as whether the
//! light named-call plan may bind it.

/// One boolean verdict, computed on first use. Cloning a routine yields an
/// empty memo: a clone may be adapted (its parameters rewritten) before it
/// is called, and must answer from its own shape.
#[derive(Debug, Default)]
pub struct VerdictMemo(std::sync::OnceLock<bool>);

impl Clone for VerdictMemo {
    // Cost: O(1).
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl VerdictMemo {
    /// The verdict, computing it with `compute` the first time.
    // Cost: O(1) after the first call, which costs `compute`.
    pub fn get_or_init(&self, compute: impl FnOnce() -> bool) -> bool {
        *self.0.get_or_init(compute)
    }
}
