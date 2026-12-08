//! Whether the proto a name resolves to is the one a captured family
//! dispatcher belongs to (#20433).

use super::*;

impl Interpreter {
    /// Whether the proto `name` resolves to from here was declared in the
    /// package of one of the `captured` candidates. A family that only grew
    /// since the capture (#15925) keeps its proto; a same-named proto another
    /// module exports (the program's later `use Y` beside a module's `use X`)
    /// is another family, and a by-name call would hand the captured
    /// candidates' calls to it.
    // Cost: O(p + k), p = packages on the bare-name search path, k = captured candidates.
    pub(crate) fn live_proto_declared_with(&self, name: &str, captured: &[Value]) -> bool {
        let Some(proto) = self.resolve_proto_function_shared(name) else {
            return false;
        };
        captured
            .iter()
            .any(|c| matches!(c.view(), ValueView::Sub(d) if d.package == proto.package))
    }
}
