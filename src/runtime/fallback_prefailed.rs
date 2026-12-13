//! A call whose multi resolution already raised (#20035).
//!
//! The VM's call path resolves a `multi` once to look for a compiled
//! candidate (`find_compiled_function_memo`). When that resolution raises --
//! a candidate's `where` died, the dispatch is ambiguous -- the call goes on
//! to the interpreter's fallback, which used to resolve it again, and again
//! in the OTF branch before it: a dying `where` ran three times per call,
//! where rakudo runs a dispatch once. The error is carried along instead and
//! raised where the fallback would resolve, so the branches it tries first
//! (a proto, a wrapper, a `CALL-ME`) keep their order.

use super::*;

impl Interpreter {
    /// The interpreter's call path for `name` with no resolution done yet.
    // Cost: see `call_function_fallback_with`.
    pub(crate) fn call_function_fallback(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.call_function_fallback_with(name, args, None, &crate::runtime::call_site::CallSite::none())
    }

    /// `resolve_function_with_alias`, unless this call's resolution already
    /// raised: that error is raised once, in its place.
    // Cost: O(1) with a carried error; otherwise the resolution's own cost.
    pub(super) fn resolve_with_alias_unless_failed(
        &mut self,
        name: &str,
        args: &[Value],
        prefailed: &mut Option<RuntimeError>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Resolved {
        match prefailed.take() {
            Some(e) => Err(e),
            None => self.resolve_function_with_alias(name, args, site),
        }
    }
}
