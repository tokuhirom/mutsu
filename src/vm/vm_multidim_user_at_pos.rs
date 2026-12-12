//! Multi-dim subscripts on a user class with its own `AT-POS` (#21477).
//!
//! `r[1;2]` on an object whose class (or the role it puns) declares
//! `method AT-POS($p, $q?)` is `r.AT-POS(1, 2)` in rakudo, and a slice
//! dimension (`r[*;1]`) expands against the selected axis. The container
//! walker cannot see a user object's storage, so such an instance takes the
//! same `AT-POS`-driven read as a role-punned mixin
//! (`multi_dim_mixin_index_read`).

use super::*;

impl Interpreter {
    /// Whether `target` is an instance whose class declares (or composes) its
    /// own `AT-POS`.
    // Cost: O(m), m = the class's MRO (one user-method lookup).
    pub(super) fn instance_has_user_at_pos(&mut self, target: &Value) -> bool {
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method(&class_name.resolve(), "AT-POS")
            }
            _ => false,
        }
    }
}
