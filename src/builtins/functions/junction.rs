use crate::value::{Value, ValueView};

/// Build a `Junction` for the `any`/`all`/`one`/`none` constructors.
///
/// Pure value assembly: applies the one-arg flattening rule (a single
/// list/seq/slip/range argument is spread into the junction's elements; with
/// any other arity each argument becomes one element, a Slip argument being
/// spliced) then wraps the elements.
/// Reads no interpreter state. Shared by the VM-native dispatch
/// (`native_function`) and the interpreter's `call_function` so there is a
/// single implementation (ledger §2: builtins lowered out of the tree-walk
/// `call_function` terminal).
pub(crate) fn build_junction(name: &str, args: Vec<Value>) -> Value {
    use crate::value::JunctionKind;
    let kind = match name {
        "any" => JunctionKind::Any,
        "all" => JunctionKind::All,
        "one" => JunctionKind::One,
        _ => JunctionKind::None,
    };
    let elems = if args.len() == 1 {
        let arg = args.into_iter().next().unwrap();
        if let ValueView::Array(items, ..) = arg.view() {
            items.to_vec()
        } else if let ValueView::Seq(items)
        | ValueView::HyperSeq(items)
        | ValueView::RaceSeq(items) = arg.view()
        {
            items.to_vec()
        } else if let ValueView::Slip(items) = arg.view() {
            items.to_vec()
        } else if matches!(
            arg.view(),
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
        ) {
            crate::runtime::utils::value_to_list(&arg)
        } else {
            vec![arg]
        }
    } else {
        // A Slip argument (`Empty`, `slip(3, 4)`) is spliced into the argument
        // list, so `none(1..42, Empty)` has one eigenstate.
        let mut flat = Vec::with_capacity(args.len());
        for arg in args {
            if let ValueView::Slip(items) = arg.view() {
                flat.extend(items.iter().cloned());
            } else {
                flat.push(arg);
            }
        }
        flat
    };
    // The eigenstates are values, not the containers they came in.
    let elems = elems.into_iter().map(Value::deitemize_element).collect();
    Value::junction(kind, elems)
}
