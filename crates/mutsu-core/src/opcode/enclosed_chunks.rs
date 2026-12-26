//! Which chunks are written inside a chunk (#24533).

use super::CompiledCode;

impl CompiledCode {
    /// Whether the code at the address `chunk` is a closure or a routine
    /// written inside this code, at any depth.
    // Cost: O(n), n = chunks nested in this one.
    pub fn encloses_chunk(&self, chunk: usize) -> bool {
        let is_or_encloses = |code: &CompiledCode| {
            std::ptr::from_ref(code) as usize == chunk || code.encloses_chunk(chunk)
        };
        self.closure_compiled_codes
            .iter()
            .any(|code| is_or_encloses(code))
            || self
                .compiled_fns
                .iter()
                .flat_map(|fns| fns.values())
                .any(|routine| is_or_encloses(&routine.code))
    }
}
