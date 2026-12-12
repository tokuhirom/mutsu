//! The static descriptor a sub-compiler gives the code it compiles
//! (ADR-21159).

use super::*;

impl Compiler {
    /// Make `child` compile a code named `name` declared inside this
    /// compiler's code: `child`'s descriptor links to this one's.
    // Cost: O(1).
    pub(super) fn nest_static_info(&self, child: &mut Compiler, name: &str) {
        child.code.static_info = Some(crate::static_code_info::StaticCodeInfo::nested(
            self.code.static_info.as_ref(),
            Symbol::intern(name),
        ));
    }
}
