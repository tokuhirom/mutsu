//! The `sort` listop (`sort(&by, @values)`, `sort(&by, +values)`,
//! `sort(@values)`, `sort(+values)`).

use super::*;
use crate::value::ValueView;

impl Interpreter {
    // Cost: O(n log n) comparisons, n = values sorted.
    pub(super) fn builtin_sort(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Extract named args (:k, :by) and positional args
        let mut return_k = false;
        let mut callable: Option<Value> = None;
        let mut positional: Vec<Value> = Vec::new();

        for arg in args {
            match arg.view() {
                ValueView::Pair(key, val) if key == "k" => {
                    return_k = val.truthy();
                }
                // No `sort` candidate declares `:by`: it is swallowed by
                // `*%_`, not a comparator (rakudo: `sort(:by(-*), 3, 1, 2)`
                // is `(1 2 3)`).
                ValueView::Pair(key, _) if key == "by" => {}
                _ => positional.push(arg.clone()),
            }
        }

        if let [source] = positional.as_slice()
            && let Some(sorted) =
                crate::builtins::method_table::sorted_range("sort", source, &[])
        {
            return Ok(sorted);
        }
        // A lazy/infinite source cannot be sorted: throw X::Cannot::Lazy instead
        // of materializing it (matches raku). The comparator (a Sub) is never
        // lazy, so scanning all positionals is safe.
        if let Some(source) = positional.iter().find(|arg| Self::is_lazy_for_coerce(arg)) {
            return Err(crate::builtins::method_table::lazy_refusal::for_method(
                "sort", source,
            ));
        }

        // Which candidate binds: a leading Callable is the comparator only
        // where `(&by, @values)` is the narrowest match (#20113).
        if self.sort_takes_comparator(args, &positional)? {
            callable = Some(positional.remove(0));
        }

        // `sort(+values)` applies the single-argument rule: only a lone
        // positional is flattened. With several, each is an item, so
        // `sort([10], [9,1])` orders the two arrays.
        let single = positional.len() == 1;
        let mut items: Vec<Value> = Vec::new();
        for arg in &positional {
            if !single
                && matches!(
                    arg.view(),
                    ValueView::Array(..) | ValueView::Seq(..)
                )
            {
                items.push(arg.clone());
            } else if crate::runtime::utils::is_shaped_array(arg) {
                items.extend(crate::runtime::utils::shaped_array_leaves(arg));
            } else {
                match arg.view() {
                    // A lone `Blob` or `Uni` is the list of its numbers.
                    _ if single
                        && let Some(numbers) =
                            crate::builtins::map_hash_coerce::number_string_items(arg) =>
                    {
                        items.extend(numbers);
                    }
                    ValueView::Array(elems, ..) => items.extend(elems.iter().cloned()),
                    ValueView::Seq(elems) => items.extend(elems.iter().cloned()),
                    ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. } => {
                        items.extend(Self::value_to_list(arg));
                    }
                    // A finite closure `...` sequence (already forced by
                    // `try_native_function`'s pre-dispatch reification, and
                    // already past the `is_lazy_for_coerce` guard above)
                    // flattens its cached elements like Array/Seq. Any other
                    // `LazyList` reaching here with no cache falls through to
                    // pushing itself whole, same as before.
                    ValueView::LazyList(ll) => {
                        if let Some(cached) = ll.cache.lock().unwrap().clone() {
                            items.extend(cached);
                        } else {
                            items.push(arg.clone());
                        }
                    }
                    _ => items.push(arg.clone()),
                }
            }
        }

        // Build sort args for the shared sort entry point.
        let mut sort_args: Vec<Value> = Vec::new();
        if let Some(c) = callable {
            sort_args.push(c);
        }
        // `sort(+values, :k)` is `values.sort(:k)`. A lone positional that is
        // not a list (a Range, a Hash, ...) is `values` itself, whose `sort`
        // is `Any`'s and ignores `:k` (#20219); several positionals are a List.
        let k_applies = !single
            || positional.first().is_some_and(|arg| {
                matches!(
                    arg.view(),
                    ValueView::Array(..) | ValueView::Seq(..) | ValueView::LazyList(..)
                )
            });
        if return_k && k_applies {
            sort_args.push(Value::pair("k".to_string(), Value::TRUE));
        }

        // `sort;` / `sort()` with no positional argument at all (not even an
        // empty list) is a runtime error as of Rakudo 2022.07 — distinct from
        // `sort(())`, where an empty list *was* specified and sorting it
        // legitimately yields `()`.
        if positional.is_empty() {
            return Err(RuntimeError::typed_msg(
                "X::AdHoc",
                "Must specify something to sort",
            ));
        }
        if items.is_empty() {
            return Ok(Value::array(Vec::new()));
        }

        let mut caller = crate::runtime::methods_collection_ops::sort::InterpCaller(self);
        crate::runtime::methods_collection_ops::sort::sort_value_generic(
            &mut caller,
            Value::array(items),
            &sort_args,
        )
    }

    /// Whether `sort`'s leading positional is its comparator, following which
    /// of rakudo's candidates binds the call. `(&by, @values)` is the
    /// narrowest match for a Callable followed by exactly one Positional (or
    /// a `PositionalBindFailover`, such as a `Seq`). Any other call that
    /// starts with a Callable binds `(&by, +values)` and `(+values)` equally
    /// well: rakudo's `X::Multi::Ambiguous`. A call that does not start with
    /// a Callable sorts all of its positionals (`(@values)` / `(+values)`).
    /// `args` is the whole call, named arguments included, for the message.
    // Cost: O(a) plus two type checks, a = arguments.
    fn sort_takes_comparator(
        &mut self,
        args: &[Value],
        positional: &[Value],
    ) -> Result<bool, RuntimeError> {
        let Some(first) = positional.first() else {
            return Ok(false);
        };
        if !self.type_matches_value("Callable", first) {
            return Ok(false);
        }
        if let [_, values] = positional
            && (self.type_matches_value("Positional", values)
                || self.type_matches_value("PositionalBindFailover", values))
        {
            return Ok(true);
        }
        Err(sort_ambiguous_error(args))
    }

}

/// rakudo's `X::Multi::Ambiguous` for a `sort` call that binds both
/// `(&by, +values, *%_)` and `(+values, *%_)`, naming those candidates
/// as its core setting declares them.
// Cost: O(a + c), a = arguments, c = `sort` candidates.
fn sort_ambiguous_error(args: &[Value]) -> RuntimeError {
    let tied = crate::builtins::rakudo_candidates::core_sub_candidates("sort")
        .iter()
        .filter(|c| c.signature.contains("+values"))
        .map(|c| {
            format!(
                "\n  {} from {} line {}",
                c.signature.trim_start_matches(':'),
                c.file,
                c.line
            )
        })
        .collect::<String>();
    // rakudo names each argument by its type, a named one by its pair
    // (`sort(Block, Int, :k)`).
    let profile = args
        .iter()
        .map(|arg| match arg.view() {
            ValueView::Pair(key, value) if matches!(value.view(), ValueView::Bool(_)) => {
                format!(":{}{}", if value.truthy() { "" } else { "!" }, key)
            }
            _ => super::value_type_name(arg).to_string(),
        })
        .collect::<Vec<_>>()
        .join(", ");
    let message = format!("Ambiguous call to 'sort({profile})'; these signatures all match:{tied}");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Multi::Ambiguous"),
        attrs,
    )));
    err
}
