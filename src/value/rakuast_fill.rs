//! Filling the `RakuAST::CompUnit` a parse-time `BEGIN` took as `$*CU`
//! (ADR-20166, #20242).

use super::{Value, ValueView};

impl Value {
    /// Make `self`, a `RakuAST::CompUnit` a `BEGIN` took while the parse ran,
    /// the finished unit `full` describes. Every field but its name is
    /// replaced in the node shared by every holder, so a `BEGIN` that kept
    /// `$*CU` sees the unit's statements when its CHECK-time code runs, as
    /// rakudo fills its compunit when the parse ends. Whether `self` and
    /// `full` were nodes.
    // Cost: O(f), f = the fields of `full` (cloned shallowly).
    pub(crate) fn rakuast_fill_compunit(&self, full: &Value) -> bool {
        let ValueView::RakuAst(full) = full.view() else {
            return false;
        };
        let fields = full.fields.clone();
        let origin = full.origin.clone();
        self.0
            .with_rakuast_inplace(|node| {
                let name = node
                    .fields
                    .iter()
                    .find(|field| field.name == Some("comp-unit-name"))
                    .cloned();
                node.fields = fields;
                node.origin = origin;
                if let Some(name) = name
                    && let Some(slot) = node
                        .fields
                        .iter_mut()
                        .find(|field| field.name == Some("comp-unit-name"))
                {
                    *slot = name;
                }
            })
            .is_some()
    }
}
