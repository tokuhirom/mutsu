//! The interpreter twins of the quant hashes' `Str`, `Stringy` and `gist`
//! (ADR-11276 §9.248).
//!
//! The pure rows (`render::quant_gist`, `Mu.Str`) decline a `Set`/`Bag`/`Mix`
//! holding an object element: Rakudo renders each element through its own
//! `Str` (`Setty.Str`) or `gist` (`Baggy.Str`, `Mixy.Str`, every `.gist`),
//! which only the interpreter can call. These rows, registered behind the pure
//! ones, take that call (`Interpreter::resolve_quanthash_element_stringifiers`)
//! and decline every other receiver.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

macro_rules! text_twin {
    ($owner:literal, $name:literal) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Interp({
                // Cost: O(n log n), n = elements, plus one method call per
                // object element.
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    _args: &[Value],
                    _named: Named<'_>,
                ) -> Option<Result<Value, RuntimeError>> {
                    Interpreter::quanthash_needs_element_dispatch(target)
                        .then(|| interp.resolve_quanthash_element_stringifiers(target, $name))
                }
                handler
            }),
            flags: RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK),
            named: &[],
        }
    };
}

macro_rules! text_twins {
    ($($owner:literal),*) => {
        &[$(
            text_twin!($owner, "Str"),
            text_twin!($owner, "Stringy"),
            text_twin!($owner, "gist"),
        )*]
    };
}

pub(super) static ROWS: &[MethodRow] =
    text_twins!("Set", "SetHash", "Bag", "BagHash", "Mix", "MixHash");
