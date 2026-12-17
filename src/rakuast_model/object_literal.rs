//! The RakuAST node of a value the parsed tree holds that no literal class
//! spells (#16888): an object a slang action embedded with
//! `RakuAST::Literal.from-value` (EEL 0.3's compiled `EEL::Definition`), which
//! reaches the tree where the parser lowered the slang's body itself (a
//! `proto` with a non-`{*}` body). Rakudo keeps such a value in a plain
//! `RakuAST::Literal`; evaluating the node answers it.

use crate::rakuast::view::{leaf_field, unsupported};
use crate::rakuast::{RakuAstClass, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::value::ItemValueExt;
use crate::value::{Value, ValueView};

/// The node of `v`, the fallback of `view::view_literal`: an object or a
/// code value is a `RakuAST::Literal` holding it, any other value is a
/// conversion gap.
// Cost: O(1).
pub(super) fn view_node(v: &Value) -> Result<RakuAstNode, ParseFailure> {
    match v.view() {
        // So is a routine or block: a parse-time `BEGIN my &f = { ... }`
        // leaves its value in the replay (ADR-20414).
        ValueView::Instance { .. } | ValueView::Sub(_) | ValueView::Routine { .. } => {
            Ok(literal(v))
        }
        // So is a regex such a `BEGIN` left (#20558); one the parser folded
        // into a literal stays a conversion gap.
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
            if crate::rakuast_model::begin_left::is_left_regex(v) =>
        {
            Ok(literal(v))
        }
        // Only the kind: a value's `Debug` form can be unbounded (a routine
        // holds its whole lexical environment).
        _ => Err(unsupported(&format!(
            "literal {}",
            crate::value::type_name::value_type_name(v)
        ))),
    }
}

/// The `RakuAST::Literal` holding `v` as it is.
// Cost: O(1).
fn literal(v: &Value) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Literal,
        fields: vec![leaf_field(None, crate::rakuast::Item::from_value(v))],
    }
}
