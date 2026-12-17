//! `RakuAST::*.new(...)` called from Raku code: the runtime's arguments
//! become items, then the frontend's [`crate::rakuast::construct_values`]
//! builds the node.

use crate::rakuast::Item;
use crate::ast::parse_failure::ParseFailure;
use crate::scope::NameScope;
use crate::value::{ItemValueExt, Value, ValueView};

/// Construction (Phase 4): build a `Item::RakuAst` from a `RakuAST::*.new(...)`
/// / `.from-identifier(...)` call. Returns `Ok(None)` when the class/method is
/// not a supported constructor yet (so normal dispatch handles it). Covers the
/// single-positional-argument constructors such as literals, names, and
/// return-type traits, plus the supported named-field constructors.
// Cost: O(n), n = arguments and contained list elements or identifier bytes.
pub(crate) fn construct(
    names: &NameScope,
    class_name: &str,
    method: &str,
    args: &[Value],
) -> Result<Option<Item>, ParseFailure> {
    let read_named = crate::value::call_args::read_named_args(args);
    let args = read_named.as_ref();
    // An array element or a bound variable arrives as its `ContainerRef` cell
    // (`Name.from-identifier(@parts.head)`); a node stores the value inside.
    let read: Vec<Value>;
    let args = if args
        .iter()
        .any(|arg| matches!(arg.view(), ValueView::ContainerRef(_)))
    {
        read = args.iter().map(Value::deref_container).collect();
        &read[..]
    } else {
        args
    };
    if class_name == "RakuAST::Pragma"
        && let Some(answer) = crate::rakuast_model::pragma_statics::call(method, args)
    {
        return Ok(Some(Item::from(answer)));
    }
    crate::rakuast::construct_values(names, class_name, method, &Item::from_values(args))
}

