//! The specialized bodies of a chunk's running loops (`vm::vm_spec_osr`),
//! carried in its `CompiledCode`'s JIT state. The runtime owns the type of a
//! body; this leaf only keeps one per loop op, erased.

use std::any::Any;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

type LoopBody = Arc<dyn Any + Send + Sync>;

/// One chunk's loop bodies, by loop op.
#[derive(Default)]
pub struct LoopBodyTable {
    /// Some loop has an entry: a chunk without one takes no lock.
    any: AtomicBool,
    bodies: Mutex<Vec<(u32, LoopBody)>>,
}

impl std::fmt::Debug for LoopBodyTable {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LoopBodyTable")
            .field("any", &self.any)
            .finish_non_exhaustive()
    }
}

impl LoopBodyTable {
    /// What was left for the loop op at `ip`.
    // Cost: O(1) for a chunk with no entry; else O(l), l = its entries.
    #[inline]
    pub fn get(&self, ip: u32) -> Option<LoopBody> {
        if !self.any.load(Ordering::Acquire) {
            return None;
        }
        let bodies = self.bodies.lock().ok()?;
        let (_, body) = bodies.iter().find(|(at, _)| *at == ip)?;
        Some(body.clone())
    }

    /// Leave `body` for the loop op at `ip`, in the place of an earlier one.
    // Cost: O(l), l = the chunk's entries.
    pub fn put(&self, ip: u32, body: LoopBody) {
        let Ok(mut bodies) = self.bodies.lock() else {
            return;
        };
        match bodies.iter_mut().find(|(at, _)| *at == ip) {
            Some((_, held)) => *held = body,
            None => bodies.push((ip, body)),
        }
        self.any.store(true, Ordering::Release);
    }
}
