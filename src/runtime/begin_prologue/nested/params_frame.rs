//! The scope a signature opens for a nested-BEGIN lift: its parameters,
//! each with the nominal type it was declared with (#20808).

use super::{Binding, BindingKind, Frame, Walker};
use crate::ast::ParamDef;

impl Walker<'_> {
    /// The scope of a signature's parameters `names`, each with the nominal
    /// type its definition in `defs` declares (#20808).
    // Cost: O(n * d), n = the names, d = the definitions.
    pub(super) fn params_frame(
        names: impl IntoIterator<Item = String>,
        defs: &[ParamDef],
    ) -> Frame {
        Frame {
            bindings: names
                .into_iter()
                .map(|name| {
                    let type_constraint = defs
                        .iter()
                        .find(|d| d.name == name)
                        .and_then(|d| d.type_constraint.clone());
                    Binding {
                        name,
                        kind: BindingKind::Param(type_constraint),
                    }
                })
                .collect(),
            ..Frame::default()
        }
    }
}
