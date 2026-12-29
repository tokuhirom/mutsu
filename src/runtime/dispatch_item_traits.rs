//! `is item` among multi candidates that are equally narrow.
//!
//! `multi f(@a is item)` ties with `multi f(@a)`, and takes any argument
//! `@a` does. When a tie holds a candidate with the trait, rakudo keeps the
//! ones each argument fits exactly: an itemized argument (`$[1, 2]`, `$x`) on
//! an `is item` parameter, any other on an `@`/`%` one without the trait.
//! No such candidate means that the call is ambiguous.

use super::*;

impl Interpreter {
    /// Whether every `@`/`%` parameter of `params` is `is item` just when its
    /// argument is itemized. A missing argument is not.
    // Cost: O(p * a), p = parameters, a = arguments.
    fn item_traits_fit(&self, params: &[&ParamDef], args: &[Value]) -> bool {
        let mut positionals = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
        params.iter().all(|param| {
            let arg = if param.named {
                let key = param.name.trim_start_matches(['@', '%', '$', '&']);
                args.iter().find_map(|arg| match arg.view() {
                    ValueView::Pair(name, value) if name == key => Some(is_item(value)),
                    _ => None,
                })
            } else {
                positionals.next().map(is_item)
            };
            !param.name.starts_with(['@', '%'])
                || param.is_variadic()
                || param.prefers_item() == arg.unwrap_or(false)
        })
    }

    /// Whether the arguments fit the `is item` parameters of `one` and not
    /// those of `other`, one of which has some.
    // Cost: O(p * a), p = parameters, a = arguments; O(p) without the trait.
    pub(super) fn item_traits_pick(
        &self,
        one: &[&ParamDef],
        other: &[&ParamDef],
        args: &[Value],
    ) -> bool {
        one.iter().chain(other).any(|param| param.prefers_item())
            && self.item_traits_fit(one, args)
            && !self.item_traits_fit(other, args)
    }

    /// Settles a tie between sub candidates by their `is item` parameters:
    /// the outcome, or `None` with `matches` cut down to the candidates that
    /// fit. A tie without the trait is left alone.
    // Cost: O(c * p * a), c = tied candidates, p = parameters, a = arguments.
    pub(super) fn settle_by_item_traits(
        &self,
        name: &str,
        args: &[Value],
        matches: &mut Vec<Arc<FunctionDef>>,
    ) -> Option<crate::runtime::dispatch::Resolved> {
        if !matches
            .iter()
            .any(|def| def.param_defs.iter().any(ParamDef::prefers_item))
        {
            return None;
        }
        let mut defaults = matches.iter().filter(|def| def.is_default);
        if let (Some(default), None) = (defaults.next(), defaults.next()) {
            return Some(Ok(Some(default.clone())));
        }
        let fitting: Vec<_> = matches
            .iter()
            .filter(|def| {
                self.item_traits_fit(&crate::runtime::dispatch::dispatch_visible_params(def), args)
            })
            .cloned()
            .collect();
        match fitting.len() {
            0 => Some(Err(self.ambiguous_multi_dispatch_error(name, args, matches))),
            1 => Some(Ok(fitting.into_iter().next())),
            _ => {
                *matches = fitting;
                None
            }
        }
    }

    /// The one of the candidates `defs`, which their types leave incomparable,
    /// whose `is item` parameters fit the arguments, if it is the only one.
    // Cost: as `settle_by_item_traits`.
    pub(super) fn only_item_fit(&self, defs: &[Arc<FunctionDef>], args: &[Value]) -> Option<usize> {
        if !defs
            .iter()
            .any(|def| def.param_defs.iter().any(ParamDef::prefers_item))
        {
            return None;
        }
        let mut fitting = (0..defs.len()).filter(|&i| {
            let params = crate::runtime::dispatch::dispatch_visible_params(&defs[i]);
            self.item_traits_fit(&params, args)
        });
        let found = fitting.next()?;
        fitting.next().is_none().then_some(found)
    }

    /// The same for method candidates, `tied` being indices into `matches`:
    /// the candidates left, and whether the call is ambiguous. Candidates of
    /// several classes are told apart by their class first.
    // Cost: as `settle_by_item_traits`.
    pub(super) fn tied_methods_by_item_traits(
        &self,
        tied: Vec<usize>,
        matches: &[(Symbol, MethodDef)],
        args: &[Value],
    ) -> (Vec<usize>, bool) {
        let has_trait = |i: &usize| matches[*i].1.param_defs.iter().any(ParamDef::prefers_item);
        let one_owner = tied.iter().all(|&i| matches[i].0 == matches[tied[0]].0);
        if tied.len() < 2 || !one_owner || !tied.iter().any(has_trait) {
            return (tied, false);
        }
        let fitting: Vec<usize> = tied
            .iter()
            .copied()
            .filter(|&i| {
                let params = super::resolution_method_rank::method_rank_params(&matches[i].1);
                self.item_traits_fit(&params, args)
            })
            .collect();
        if fitting.is_empty() {
            (tied, true)
        } else {
            (fitting, false)
        }
    }
}

/// Whether an argument is in a `Scalar`. A list or a hash says so itself; any
/// other value does by the variable it was read from, which a `VarRef` names
/// without its `$`. A sigilless name (`\\x`) does not tell what it is bound to.
// Cost: O(1).
pub(super) fn is_item(arg: &Value) -> bool {
    // An `@` parameter takes the list a `Seq` is cached into, never the `Seq`.
    if arg.unwrap_varref().with_deref(Value::is_seq_value) {
        return false;
    }
    let flagged = |value: &Value| {
        crate::runtime::utils::value_is_itemized_container(value)
            || value.instance_is_itemized()
            || value.slip_is_itemized()
            || matches!(value.view(), ValueView::LazyList(list) if list.is_itemized())
    };
    match arg.as_varref() {
        Some((name, ..)) if name.with_str(|name| name.starts_with(['@', '%'])) => false,
        Some((name, inner, _)) if name.with_str(|name| name.starts_with('\\')) => flagged(inner),
        Some((_, inner, _)) => {
            flagged(inner) || !matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(..))
        }
        None => match arg.view() {
            // The container of a `$` variable or of an element. An `@`
            // variable's holds the array itself.
            ValueView::ContainerRef(cell) => {
                let of_aggregate = cell
                    .descriptor_name()
                    .is_some_and(|name| name.with_str(|name| name.starts_with(['@', '%'])));
                !of_aggregate || flagged(&arg.deref_container())
            }
            _ => flagged(arg),
        },
    }
}
