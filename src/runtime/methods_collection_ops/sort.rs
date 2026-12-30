use super::*;
use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;
use crate::value::compare::float_order;
use super::sort_merge::{
    apply_permutation, merge_sort_indices, merge_sort_with_cmp, pure_sort, pure_sort_keys,
};

/// A value that `<=>` coerces to its *element count* (`.Numeric` = `.elems`)
/// rather than comparing structurally: aggregates and ranges. `compare_values`
/// (structural, used by `cmp`) would order these element-by-element, so the
/// inline `{ $^a <=> $^b }` fast path must coerce them to a number first —
/// matching the real spaceship operator (`exec_spaceship_op`'s numeric bridge).
fn coerces_to_numeric_length(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
            | ValueView::LazyList(_)
            | ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
    )
}

pub(crate) fn inline_numeric_cmp(a: &Value, b: &Value) -> std::cmp::Ordering {
    use crate::runtime::utils::to_float_value;
    match (a.view(), b.view()) {
        (ValueView::Int(x), ValueView::Int(y)) => x.cmp(&y),
        // `NaN <=> 1` is Nil, which no sort can use: a `NaN` goes last, as
        // `cmp` puts it.
        (ValueView::Num(x), ValueView::Num(y)) => float_order(x, y),
        (ValueView::Int(x), ValueView::Num(y)) => float_order(x as f64, y),
        (ValueView::Num(x), ValueView::Int(y)) => float_order(x, y as f64),
        // `<=>` is numeric: an Array/List/Set/…/Range operand is coerced to its
        // element count (`.Numeric`), not compared structurally. Coerce and
        // compare numerically so `sort({ $^a <=> $^b })` orders by `.elems`,
        // exactly like a standalone `$x <=> $y` (which `cmp` — structural — does
        // NOT). Scalars (Rat/BigInt/Str/…) keep the exact `compare_values` path.
        _ if coerces_to_numeric_length(a) || coerces_to_numeric_length(b) => {
            match (to_float_value(a), to_float_value(b)) {
                (Some(x), Some(y)) => float_order(x, y),
                _ => compare_values(a, b).cmp(&0),
            }
        }
        _ => compare_values(a, b).cmp(&0),
    }
}

/// The inline comparison of a `{ $^a cmp $^b }` / `{ $^a <=> $^b }` block.
/// `cmp` is the pure `cmp` (numbers numerically, strings by codepoint, as
/// the default `.sort` order), never a comparison of the stringified
/// operands: `(10, 9).sort({ $^a cmp $^b })` is `(9 10)`.
// Cost: O(1) for numbers; O(c) for strings, c = chars compared.
fn inline_cmp(is_string_cmp: bool, a: &Value, b: &Value) -> std::cmp::Ordering {
    if is_string_cmp {
        compare_values(a, b).cmp(&0)
    } else {
        inline_numeric_cmp(a, b)
    }
}

/// Whether `items` can take the inline comparison of a simple comparator
/// block: no element needs a dispatched `<=>` (a user instance's own
/// `Numeric`) or a dispatched `cmp` (a Proxy, a user `Str`).
// Cost: O(e), e = elements.
fn can_inline_cmp(caller: &mut dyn SortCaller, items: &[Value], is_string_cmp: bool) -> bool {
    if is_string_cmp {
        !items.iter().any(|v| caller.needs_dispatched_cmp(v))
    } else {
        can_inline_numeric_cmp(items)
    }
}

/// The one expression a comparator or mapper block's body consists of
/// (`SetLine` markers aside). `None` when the body runs anything else, which
/// the block's fast paths would otherwise skip (`{ say $^a; $^a cmp $^b }`).
// Cost: O(s), s = statements of the body.
fn sole_body_expr(body: &[Stmt]) -> Option<&Expr> {
    let mut found = None;
    for stmt in body {
        match stmt {
            Stmt::SetLine(..) => {}
            Stmt::Expr(e) if found.is_none() => found = Some(e),
            _ => return None,
        }
    }
    found
}

/// User instances need the real `<=>` dispatch: their numeric value may come
/// from a user-defined `Numeric`/`Real` method. The inline comparator only has
/// the value representation, so it cannot perform that method dispatch.
///
/// A plain scalar wrapped in a `ContainerRef` (an ordinary `.grep`/`.map`
/// rw-alias element, or a `:=`-bound array slot) is not itself the problem:
/// `inline_numeric_cmp`'s fallback arm already compares through the cell via
/// `compare_values`. Blocking on the outer `ContainerRef` shape rather than on
/// what it holds made *every* array with even one aliased element (e.g. any
/// array that had been `.grep`/`.map`-ed over beforehand, which promotes the
/// matching elements' cells) fall back to the full per-comparison `<=>`
/// dispatch for the whole sort -- an 8.5x instruction-count regression on
/// `benchmarks/bench-array.raku` (#8586's fix, measured post-hoc). Deref
/// through the cell chain before checking, so only a container that actually
/// holds a user `Instance` forces the slow dispatch path.
///
/// A string is a number here only if its text is one, and an undefined value
/// warns: the operator itself sees to both.
// Cost: O(e), e = elements.
fn can_inline_numeric_cmp(items: &[Value]) -> bool {
    items
        .iter()
        .all(|value| {
            value.with_deref(|inner| {
                !matches!(
                    inner.view(),
                    ValueView::Instance { .. }
                        | ValueView::Str(_)
                        | ValueView::Package(_)
                        | ValueView::Nil
                )
            })
        })
}

/// Whether a call of `data` does no more than its body says: no declared
/// return type checks the answer, and `.assuming` has given no argument.
// Cost: O(1) expected.
fn source_tells_the_call(data: &crate::value::SubData) -> bool {
    data.assumed_positional.is_empty()
        && data.assumed_named.is_empty()
        && !crate::runtime::resolution_map_grep::sub_declares_return(data)
}

/// Whether the block `data` answers its one argument: `{ $_ }`, `-> $x { $x }`.
// Cost: O(s), s = the block's top-level statements.
pub(crate) fn is_identity_block(data: &crate::value::SubData) -> bool {
    let argument = match data.params.as_slice() {
        [] => "_",
        [only] => only.as_str(),
        _ => return false,
    };
    matches!(sole_body_expr(&data.body), Some(Expr::Var(name)) if name == argument)
}

/// Whether no parameter of `data` states what it accepts.
// Cost: O(p), p = parameters.
pub(crate) fn parameters_take_anything(data: &crate::value::SubData) -> bool {
    source_tells_the_call(data) && data.param_defs.iter().all(|pd| {
        pd.type_constraint.is_none()
            && pd.where_constraint.is_none()
            && pd.sub_signature.is_none()
            && pd.literal_value.is_none()
    })
}

/// Whether every parameter of `data` accepts each of `items`, as far as that
/// shows without a bind: the shortcuts that read a block's source instead of
/// calling it must not order what the call would refuse. `Int` and the like
/// are asked of the values; any other constraint is left to the call.
// Cost: O(p) for untyped parameters, else O(p * e), p = parameters, e = items.
fn parameters_take_all(data: &crate::value::SubData, items: &[Value]) -> bool {
    source_tells_the_call(data) && data.param_defs.iter().all(|pd| {
        pd.where_constraint.is_none()
            && pd.sub_signature.is_none()
            && pd.literal_value.is_none()
            && match pd.type_constraint.as_deref() {
                None => true,
                Some(name @ ("Int" | "Num" | "Rat" | "Str")) => items
                    .iter()
                    .all(|item| crate::runtime::utils::value_type_name(&item.deref_container()) == name),
                Some(_) => false,
            }
    })
}

/// Detect simple comparison patterns in sort blocks and return an inline comparator.
/// Handles `{ $^a <=> $^b }`, `{ $^b <=> $^a }`, `{ $^a cmp $^b }`, `{ $^b cmp $^a }`,
/// and also negated (reversed) variants.
/// Returns Some((reverse, is_string_cmp)) if the block is a simple two-var comparison.
/// Detect simple mapper blocks like `{ .method }` (method call on $_ with no args).
/// Returns Some(method_name) if detected.
pub(crate) fn detect_simple_mapper_block(data: &crate::value::SubData) -> Option<String> {
    let body = &data.body;
    let expr = sole_body_expr(body)?;
    match expr {
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            ..
        } if args.is_empty() => {
            if matches!(target.as_ref(), Expr::Var(v) if v == "_") {
                return Some(name.to_string());
            }
            if let Some(p) = data.params.first()
                && matches!(target.as_ref(), Expr::Var(v) if v == p)
            {
                return Some(name.to_string());
            }
            None
        }
        _ => None,
    }
}

/// Whether the block's compiled body really applies the builtin `cmp` / `<=>`
/// opcode. The comparator fast paths read the block's SOURCE shape, which a
/// lexical `&infix:<cmp>` (a parameter or a `my &infix:<cmp>`) overrides: the
/// compiler then emits a call of that binding instead (#16967). A block with
/// no compiled body is taken as written.
// Cost: O(n), n = opcodes of the block's body.
fn compiled_block_applies_builtin_cmp(data: &crate::value::SubData) -> bool {
    use crate::opcode::OpCode;
    data.compiled_code.as_ref().is_none_or(|code| {
        code.ops
            .iter()
            .any(|op| matches!(op, OpCode::Cmp | OpCode::Spaceship))
    })
}

/// Detect `{ $^a.method <=> $^b.method }` or `{ $^a.method cmp $^b.method }` patterns.
/// Returns Some((method_name, reverse, is_string_cmp)) if detected.
fn detect_method_cmp_block(data: &crate::value::SubData) -> Option<(String, bool, bool)> {
    if data.params.len() < 2 {
        return None;
    }
    // A block inside a `use`-block may see imported candidates of `cmp` or
    // `<=>` (ADR-8751 stage 2): it runs as written.
    if data
        .compiled_code
        .as_ref()
        .is_some_and(|code| !code.lexical_import_chains.is_empty())
    {
        return None;
    }
    if !compiled_block_applies_builtin_cmp(data) {
        return None;
    }
    let body = &data.body;
    let expr = sole_body_expr(body)?;
    match expr {
        Expr::Binary { left, op, right, .. } => {
            let is_string_cmp = matches!(op, TokenKind::Ident(s) if s == "cmp");
            let is_numeric_cmp = matches!(op, TokenKind::LtEqGt);
            if !is_string_cmp && !is_numeric_cmp {
                return None;
            }
            let param_a = &data.params[0];
            let param_b = &data.params[1];
            // Extract method calls on both sides
            let (left_var, left_method) = match left.as_ref() {
                Expr::MethodCall {
                    target,
                    name,
                    args,
                    modifier: None,
                    ..
                } if args.is_empty() => {
                    if let Expr::Var(v) = target.as_ref() {
                        Some((v.as_str(), name.to_string()))
                    } else {
                        None
                    }
                }
                _ => None,
            }?;
            let (right_var, right_method) = match right.as_ref() {
                Expr::MethodCall {
                    target,
                    name,
                    args,
                    modifier: None,
                    ..
                } if args.is_empty() => {
                    if let Expr::Var(v) = target.as_ref() {
                        Some((v.as_str(), name.to_string()))
                    } else {
                        None
                    }
                }
                _ => None,
            }?;
            if left_method != right_method {
                return None;
            }
            // { $^a.method <=> $^b.method } — normal order
            if left_var == param_a && right_var == param_b {
                return Some((left_method, false, is_string_cmp));
            }
            // { $^b.method <=> $^a.method } — reversed
            if left_var == param_b && right_var == param_a {
                return Some((left_method, true, is_string_cmp));
            }
            None
        }
        _ => None,
    }
}

/// Engine-agnostic callback interface for the shared sort orchestration.
///
/// `.sort` orchestration (arity detection, merge sort, Schwartzian transform,
/// simple-comparator inlining, `:k` index mode) lives once in
/// [`sort_items_generic`] / [`sort_indices_generic`]. The two engines — the
/// tree-walking `Interpreter` and the bytecode `VM` — only differ in *how they
/// invoke a user callable / method*, which they supply through this trait. This
/// is what lets the VM run `@a.sort({ $^a.foo <=> $^b.foo })` natively (via
/// `vm_call_on_value`) instead of falling back to the interpreter, while keeping
/// a single sort implementation (no duplicate orchestration).
pub(crate) trait SortCaller {
    /// Call a callable (Sub / Routine / WhateverCode) with positional `args`.
    fn call_callable(&mut self, callable: &Value, args: Vec<Value>)
    -> Result<Value, RuntimeError>;
    /// What the 0-arg method `name` answers for every item (Schwartzian key
    /// extraction).
    fn method_keys(&mut self, items: &[Value], name: &str) -> Result<Vec<Value>, RuntimeError>;
    /// Resolve the arity of the sort callable (0 = none, 1 = mapper, >=2 =
    /// comparator). Delegates to the single shared `Interpreter::sort_callable_arity`.
    fn callable_arity(&self, callable: Option<&Value>) -> Result<usize, RuntimeError>;
    /// Extract every Schwartzian key in ONE batch, or `Ok(None)` to fall back
    /// to a [`Self::call_callable`] per element. See [`sort_keys_batched`].
    fn map_keys(
        &mut self,
        callable: &Value,
        items: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError>;
    /// Whether the default order must dispatch `cmp` instead of using the pure
    /// [`compare_values`]: user stringifiers need method dispatch, and a Proxy
    /// needs `FETCH` before its value can be compared.
    fn needs_dispatched_cmp(&mut self, item: &Value) -> bool;
    /// The default order through the dispatched `infix:<cmp>`.
    fn dispatched_cmp(&mut self, a: &Value, b: &Value)
    -> Result<std::cmp::Ordering, RuntimeError>;
}

/// The first error a comparison raised during a sort. The merge sorts take an
/// infallible comparator, so a failing comparison records its error here and
/// answers `Equal`; every later comparison answers `Equal` without calling
/// user code again, and the sort returns the error once it unwinds. A
/// comparator that dies therefore ends the sort, as in rakudo (#20094).
#[derive(Default)]
struct FirstError(Option<RuntimeError>);

impl FirstError {
    /// Whether an earlier comparison already failed.
    // Cost: O(1).
    fn failed(&self) -> bool {
        self.0.is_some()
    }

    /// The ordering of a comparison's result, recording its error.
    // Cost: O(1).
    fn ordering(
        &mut self,
        result: Result<std::cmp::Ordering, RuntimeError>,
    ) -> std::cmp::Ordering {
        result.unwrap_or_else(|err| {
            self.0.get_or_insert(err);
            std::cmp::Ordering::Equal
        })
    }

    /// `Ok(value)`, or the recorded error.
    // Cost: O(1).
    fn into_result<T>(self, value: T) -> Result<T, RuntimeError> {
        match self.0 {
            Some(err) => Err(err),
            None => Ok(value),
        }
    }
}

/// Every key of `items`: the batched map when `caller` offers one, else one
/// `call_callable` per element. The first failing key ends the extraction.
// Cost: O(e) calls, e = elements.
fn extract_keys(
    caller: &mut dyn SortCaller,
    callable: &Value,
    items: &[Value],
) -> Result<Vec<Value>, RuntimeError> {
    if let Some(keys) = caller.map_keys(callable, items)? {
        return Ok(keys);
    }
    items
        .iter()
        .map(|item| caller.call_callable(callable, vec![item.clone()]))
        .collect()
}

/// Whether a `.map` of a key block with this body runs what calls of the
/// block run, as far as the body shows: a `.map` runs `FIRST`, `NEXT` and
/// `LAST` phasers, and flattens the Slip of a `|...` or of an `if` that is
/// false, after which the block would have to run again.
// Cost: O(s), s = the body's top-level statements.
fn maps_one_to_one(body: &[Stmt]) -> bool {
    use crate::ast::PhaserKind;
    !body.iter().any(|stmt| {
        matches!(
            stmt,
            Stmt::Phaser {
                kind: PhaserKind::First | PhaserKind::Next | PhaserKind::Last,
                ..
            }
        )
    }) && !match body.last() {
        Some(Stmt::If { else_branch, .. }) => else_branch.is_empty(),
        Some(Stmt::Expr(Expr::Grouped(inner))) => {
            matches!(&**inner, Expr::DoStmt(stmt) if matches!(&**stmt, Stmt::If { .. }))
        }
        Some(Stmt::Expr(Expr::Unary { op, .. })) => matches!(op, TokenKind::Pipe),
        _ => false,
    }
}

/// Extract all sort keys with a single `.map` over `items`.
///
/// A 1-arity sort callable is a *key extractor*, so key extraction is exactly a
/// `.map` with the same callable — and `eval_map_over_items` compiles the block
/// body once and rebinds only the param/topic per iteration, where
/// `call_callable` pays the whole closure-call machinery
/// (`call_compiled_closure_with_topic`: a scoped env child, the captured-env
/// merge, per-instance state lookups, an exit writeback diff) on *every*
/// element. That is the same ~8x gap that made the native array `.map` loop
/// slower than the shared one (see `docs/vm-decoupling.md` Step 6).
///
/// Returns `None` — meaning "use the per-element loop" — whenever the batch
/// form would not faithfully stand in for it:
///
/// - a non-`Sub` callable, which `eval_map_over_items` treats as a smartmatch
///   pattern rather than a mapper;
/// - a declared return type, which the map loop does not check;
/// - a result that is not a concrete list of exactly `items.len()` values (a
///   key extractor returning a `Slip` is flattened by the map loop, and a
///   deferred/lazy map result is not a key vector at all);
///
/// A `Pair` element is passed as a positional value, as `call_callable` does.
///
/// An error from the key extractor ends the sort: it is returned, as rakudo's
/// `.sort` dies with it (#20094).
// Cost: O(e) runs of the block, e = elements.
pub(crate) fn sort_keys_batched(
    interp: &mut Interpreter,
    callable: &Value,
    items: &[Value],
) -> Result<Option<Vec<Value>>, RuntimeError> {
    if items.is_empty() {
        return Ok(Some(Vec::new()));
    }
    let ValueView::Sub(data) = callable.view() else {
        return Ok(None);
    };
    if crate::runtime::resolution_map_grep::sub_declares_return(&data)
        || !maps_one_to_one(&data.body)
    {
        return Ok(None);
    }
    let items_for_map = items
        .iter()
        .map(crate::runtime::utils::pair_as_positional)
        .collect();
    let mapped = interp.eval_map_over_items(Some(callable.clone()), items_for_map)?;
    let keys = match mapped.view() {
        ValueView::Array(mapped_items, _) => mapped_items.to_vec(),
        ValueView::Seq(mapped_items) => mapped_items.to_vec(),
        _ => return Ok(None),
    };
    Ok((keys.len() == items.len()).then_some(keys))
}

/// The [`SortCaller`]: every `.sort` (the `Any`/`Map`/`Seq` rows'
/// `dispatch_sort_method`) calls the user's comparator, mapper and key methods
/// through it.
pub(crate) struct InterpCaller<'a>(pub(crate) &'a mut Interpreter);

impl SortCaller for InterpCaller<'_> {
    fn call_callable(
        &mut self,
        callable: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A block that only computes with its arguments runs without a frame,
        // on their values (an element may have been left in a container).
        if let Some(key) = self
            .0
            .try_native_call_closure_light_container(callable, &args)
        {
            return Ok(crate::runtime::callback_containers::kept_result(callable, key?));
        }
        // Hash iteration yields `Pair` elements; bind them positionally so
        // a comparator/mapper block sees `$^a`/`$_` (not a named argument that
        // leaves the block with zero positionals). See `pair_as_positional`.
        let args = args
            .iter()
            .map(crate::runtime::utils::pair_as_positional)
            .collect();
        // Two keys are extracted before they are compared.
        let key = self.0.vm_call_on_value(callable.clone(), args, None)?;
        Ok(crate::runtime::callback_containers::kept_result(callable, key))
    }

    // Cost: O(e) calls, e = elements.
    fn method_keys(&mut self, items: &[Value], name: &str) -> Result<Vec<Value>, RuntimeError> {
        // Schwartzian key extraction (`.sort(*.elems)`/`{ .elems }`,
        // `{ $^a.foo <=> $^b.foo }`) reads an item as a plain value: a
        // `ContainerRef`-wrapped element (e.g. an inner `@component` pushed
        // into an outer array, which itemizes it into a shared cell) must be
        // transparent here exactly as it is for every other read path
        // (`.map`, a hyper method call, a plain `for` loop). Dispatched on the
        // cell itself, a generic fallback answered it as a single opaque value
        // (`.elems == 1` for every element regardless of its real size), so
        // the Schwartzian sort compared all keys equal and left the input
        // order untouched (#9009).
        let method = crate::vm::KeyMethod::new(name);
        items
            .iter()
            .map(|item| {
                let item = item.deref_container();
                self.0.key_method_value(&method, &item).unwrap_or_else(|| {
                    self.0
                        .try_compiled_method_or_interpret(item, name, vec![])
                })
            })
            .collect()
    }

    fn callable_arity(&self, callable: Option<&Value>) -> Result<usize, RuntimeError> {
        self.0.sort_callable_arity(callable)
    }

    fn map_keys(
        &mut self,
        callable: &Value,
        items: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        sort_keys_batched(self.0, callable, items)
    }

    fn needs_dispatched_cmp(&mut self, item: &Value) -> bool {
        let item = item.deref_container();
        // An undefined element is compared as `""` with a warning, and `Mu` not
        // at all (`Interpreter::cmp_value`).
        item.is_proxy_value()
            || item.is_package_value()
            || item.is_nil()
            || self.0.needs_dispatched_order(&item)
    }

    fn dispatched_cmp(
        &mut self,
        a: &Value,
        b: &Value,
    ) -> Result<std::cmp::Ordering, RuntimeError> {
        dispatched_cmp_ordering(self.0, a, b)
    }
}

/// `a cmp b` through [`Interpreter::cmp_value`], for a default-order sort
/// whose elements need interpreter dispatch (a user `Str`, a Proxy). An error
/// from the `Str` or `FETCH` it runs is returned (#20094).
// Cost: O(1) plus the dispatched `cmp`.
pub(crate) fn dispatched_cmp_ordering(
    interp: &mut Interpreter,
    a: &Value,
    b: &Value,
) -> Result<std::cmp::Ordering, RuntimeError> {
    let result = interp.cmp_sort_elements(a, b)?;
    Ok(sort_result_to_ordering(&result))
}

/// Map a comparator block's return value to an `Ordering`.
pub(crate) fn sort_result_to_ordering(result: &Value) -> std::cmp::Ordering {
    // A block hands back the container of its last statement (#17094), so a
    // comparator ending in `$r` returns `$r`'s cell: read the value in it, not
    // the cell, or every comparison looked "equal" (Template::Jinja2's
    // `sort(attribute=...)`).
    if result.is_container_ref() {
        return sort_result_to_ordering(&result.deref_container());
    }
    match result.view() {
        ValueView::Int(n) => n.cmp(&0),
        // Bool comparators: True means "swap" (a > b), False means "don't swap".
        ValueView::Bool(true) => std::cmp::Ordering::Greater,
        ValueView::Bool(false) => std::cmp::Ordering::Less,
        ValueView::Enum {
            enum_type, value, ..
        } if enum_type == crate::sym!("Order") => value.as_i64().cmp(&0),
        _ => std::cmp::Ordering::Equal,
    }
}

/// Reorder `items` in place by `keys` (Schwartzian transform), preserving
/// stability via an index sort.
fn schwartzian_by_keys(
    caller: &mut dyn SortCaller,
    items: &mut [Value],
    keys: &[Value],
) -> Result<(), RuntimeError> {
    let mut indices: Vec<usize> = (0..items.len()).collect();
    sort_perm_by_keys(caller, &mut indices, keys)?;
    apply_permutation(items, &indices);
    Ok(())
}

/// Sort the indices `perm` by the `cmp` order of their `keys`: the pure one,
/// unless a key is an object only a dispatched `cmp` can order.
// Cost: O(e log e) comparisons, e = keys.
fn sort_perm_by_keys(
    caller: &mut dyn SortCaller,
    perm: &mut [usize],
    keys: &[Value],
) -> Result<(), RuntimeError> {
    if !keys.iter().any(|key| caller.needs_dispatched_cmp(key)) {
        if keys.iter().all(|key| key.as_int().is_some()) {
            perm.sort_by_key(|&i| keys[i].as_int());
        } else {
            perm.sort_by(|&i, &j| compare_values(&keys[i], &keys[j]).cmp(&0));
        }
        return Ok(());
    }
    let mut failure = FirstError::default();
    perm.sort_by(|&i, &j| {
        if failure.failed() {
            return std::cmp::Ordering::Equal;
        }
        let result = caller.dispatched_cmp(&keys[i], &keys[j]);
        failure.ordering(result)
    });
    failure.into_result(())
}

/// Cost: O(e log e) comparisons, e = elements. A 1-arity key extractor runs
/// exactly e times (Schwartzian transform over precomputed keys, as in Rakudo);
/// a 2-arity comparator runs O(e log e) times (stable merge sort, which also
/// copies O(e log e) Values across its levels); `{ $^a <=> $^b }`-shaped blocks
/// are compared inline with no call.
///
/// Shared `.sort` orchestration. `arity` is the resolved callable arity (0 = no
/// callable, 1 = mapper, >=2 = comparator). User callables / methods are invoked
/// through `caller`, so the same logic runs under both engines.
pub(crate) fn sort_items_generic(
    caller: &mut dyn SortCaller,
    items: &mut [Value],
    callable: Option<&Value>,
    arity: usize,
) -> Result<(), RuntimeError> {
    // Nothing to order: the callable does not run.
    if items.len() < 2 {
        return Ok(());
    }
    match callable {
        Some(c) if arity >= 2 => {
            if let ValueView::Sub(data) = c.view()
                && parameters_take_all(&data, items)
            {
                // `{ $^a <=> $^b }` and friends: compare inline, no call at all.
                if let Some((reverse, is_string_cmp)) = detect_simple_cmp_block(&data)
                    && can_inline_cmp(caller, items, is_string_cmp)
                {
                    // All plain Ints (`<=>`) or all plain Strs (`cmp`): a total
                    // order no user code observes, so an adaptive stable sort.
                    if let Some(keys) = pure_sort_keys(items, !is_string_cmp) {
                        pure_sort(items, keys, reverse);
                        return Ok(());
                    }
                    merge_sort_with_cmp(items, &mut |a: &Value, b: &Value| {
                        let (l, r) = if reverse { (b, a) } else { (a, b) };
                        inline_cmp(is_string_cmp, l, r)
                    });
                    return Ok(());
                }
                // `{ $^a.method <=> $^b.method }`: Schwartzian over the keys.
                if let Some((method_name, reverse, is_string_cmp)) = detect_method_cmp_block(&data)
                    && let keys = caller.method_keys(items, &method_name)?
                    && can_inline_cmp(caller, &keys, is_string_cmp)
                {
                    let mut indices: Vec<usize> = (0..items.len()).collect();
                    indices.sort_by(|&i, &j| {
                        let (l, r) = if reverse { (j, i) } else { (i, j) };
                        inline_cmp(is_string_cmp, &keys[l], &keys[r])
                    });
                    apply_permutation(items, &indices);
                    return Ok(());
                }
            }
            // General comparator (Sub / Routine): merge sort calling it per
            // pair, until a call fails.
            let c = c.clone();
            let mut failure = FirstError::default();
            merge_sort_with_cmp(items, &mut |a: &Value, b: &Value| {
                if failure.failed() {
                    return std::cmp::Ordering::Equal;
                }
                let result = caller
                    .call_callable(&c, vec![a.clone(), b.clone()])
                    .map(|r| sort_result_to_ordering(&r));
                failure.ordering(result)
            });
            failure.into_result(())
        }
        Some(c) => {
            // arity <= 1: mapper. `{ .method }` is a Schwartzian over a 0-arg
            // method; any other 1-arity callable is a Schwartzian over the block.
            let keys = if let ValueView::Sub(data) = c.view()
                && parameters_take_all(&data, items)
                && let Some(method_name) = detect_simple_mapper_block(&data)
            {
                caller.method_keys(items, &method_name)?
            } else {
                // One batched `.map` over the items when that is faithful, else
                // a call per element. See `sort_keys_batched`.
                extract_keys(caller, c, items)?
            };
            schwartzian_by_keys(caller, items, &keys)
        }
        // Default order: the pure `cmp`, unless an element stringifies
        // through its own `Str`/`Stringy`, which only a dispatched `cmp` sees.
        None if items.iter().any(|v| caller.needs_dispatched_cmp(v)) => {
            let mut failure = FirstError::default();
            merge_sort_with_cmp(items, &mut |a: &Value, b: &Value| {
                if failure.failed() {
                    return std::cmp::Ordering::Equal;
                }
                let result = caller.dispatched_cmp(a, b);
                failure.ordering(result)
            });
            failure.into_result(())
        }
        None => {
            crate::value::compare::sort_by_default_order(items);
            Ok(())
        }
    }
}

/// Like [`sort_items_generic`] but returns the original indices in sorted order
/// (the `:k` adverb).
// Cost: as `sort_items_generic`.
pub(crate) fn sort_indices_generic(
    caller: &mut dyn SortCaller,
    items: &[Value],
    callable: Option<&Value>,
    arity: usize,
) -> Result<Vec<Value>, RuntimeError> {
    let mut perm: Vec<usize> = (0..items.len()).collect();
    let indices = |perm: Vec<usize>| perm.into_iter().map(|i| Value::int(i as i64)).collect();
    // Nothing to order: the callable does not run.
    if perm.len() < 2 {
        return Ok(indices(perm));
    }
    match callable {
        Some(c) if arity >= 2 => {
            if let ValueView::Sub(data) = c.view()
                && parameters_take_all(&data, items)
            {
                if let Some((reverse, is_string_cmp)) = detect_simple_cmp_block(&data)
                    && can_inline_cmp(caller, items, is_string_cmp)
                {
                    merge_sort_indices(&mut perm, items, &mut |a, b| {
                        let (l, r) = if reverse { (b, a) } else { (a, b) };
                        inline_cmp(is_string_cmp, l, r)
                    });
                    return Ok(indices(perm));
                }
                if let Some((method_name, reverse, is_string_cmp)) = detect_method_cmp_block(&data)
                    && let keys = caller.method_keys(items, &method_name)?
                    && can_inline_cmp(caller, &keys, is_string_cmp)
                {
                    perm.sort_by(|&i, &j| {
                        let (l, r) = if reverse { (j, i) } else { (i, j) };
                        inline_cmp(is_string_cmp, &keys[l], &keys[r])
                    });
                    return Ok(indices(perm));
                }
            }
            let c = c.clone();
            let mut failure = FirstError::default();
            merge_sort_indices(&mut perm, items, &mut |a, b| {
                if failure.failed() {
                    return std::cmp::Ordering::Equal;
                }
                let result = caller
                    .call_callable(&c, vec![a.clone(), b.clone()])
                    .map(|r| sort_result_to_ordering(&r));
                failure.ordering(result)
            });
            failure.into_result(())?;
        }
        Some(c) => {
            let keys = if let ValueView::Sub(data) = c.view()
                && parameters_take_all(&data, items)
                && let Some(method_name) = detect_simple_mapper_block(&data)
            {
                caller.method_keys(items, &method_name)?
            } else {
                // One batched `.map` when faithful, else a call per element.
                extract_keys(caller, c, items)?
            };
            sort_perm_by_keys(caller, &mut perm, &keys)?;
        }
        None => sort_perm_by_keys(caller, &mut perm, items)?,
    }
    Ok(indices(perm))
}

pub(crate) fn detect_simple_cmp_block(data: &crate::value::SubData) -> Option<(bool, bool)> {
    if data.params.len() < 2 {
        return None;
    }
    // A block inside a `use`-block may see imported candidates of `cmp` or
    // `<=>` (ADR-8751 stage 2): it runs as written.
    if data
        .compiled_code
        .as_ref()
        .is_some_and(|code| !code.lexical_import_chains.is_empty())
    {
        return None;
    }
    if !compiled_block_applies_builtin_cmp(data) {
        return None;
    }
    let body = &data.body;
    // Find the expression statement (skip SetLine)
    let expr = sole_body_expr(body)?;
    match expr {
        Expr::Binary { left, op, right, .. } => {
            let is_string_cmp = matches!(op, TokenKind::Ident(s) if s == "cmp");
            let is_numeric_cmp = matches!(op, TokenKind::LtEqGt);
            if !is_string_cmp && !is_numeric_cmp {
                return None;
            }
            let param_a = &data.params[0];
            let param_b = &data.params[1];
            // { $^a <=> $^b } — normal order
            if matches!(left.as_ref(), Expr::Var(v) if v == param_a)
                && matches!(right.as_ref(), Expr::Var(v) if v == param_b)
            {
                return Some((false, is_string_cmp));
            }
            // { $^b <=> $^a } — reversed
            if matches!(left.as_ref(), Expr::Var(v) if v == param_b)
                && matches!(right.as_ref(), Expr::Var(v) if v == param_a)
            {
                return Some((true, is_string_cmp));
            }
            None
        }
        _ => None,
    }
}

impl Interpreter {
    /// Resolve the arity of a `.sort` callable: 0 = none, 1 = mapper, >=2 =
    /// comparator. Rejects explicitly 0-arity named subs. Shared by both engines
    /// (the VM calls it via `self.interpreter`).
    pub(crate) fn sort_callable_arity(
        &self,
        callable: Option<&Value>,
    ) -> Result<usize, RuntimeError> {
        let Some(c) = callable else { return Ok(0) };
        match c.view() {
            ValueView::Sub(data) => {
                if data.empty_sig {
                    // Reject explicitly 0-arity named subs (e.g., `sub foo () { ... }`)
                    return Err(RuntimeError::new(
                        "sort requires a callable with at least 1 parameter".to_string(),
                    ));
                }
                // For blocks/closures, 0 params means implicit $_ (1-arity mapper).
                Ok(crate::runtime::builtins_collection_extrema::key_or_comparator_sub(&data))
            }
            ValueView::Routine { .. } => {
                let (params, param_defs) = self.callable_signature(c);
                // `sort(&join)`: a routine that takes any number compares.
                if param_defs.iter().any(|pd| pd.slurpy && !pd.name.starts_with('%')) {
                    return Ok(2);
                }
                if params.is_empty() {
                    return Err(RuntimeError::new(
                        "sort requires a callable with at least 1 parameter".to_string(),
                    ));
                }
                Ok(crate::runtime::builtins_collection_extrema::key_or_comparator(&params, &param_defs))
            }
            _ => Ok(1),
        }
    }
}

/// Cost: O(e) to copy the receiver plus `sort_items_generic`'s O(e log e).
///
/// Shared `.sort` entry point — engine-agnostic argument parsing + target-shape
/// dispatch, on top of the shared [`sort_items_generic`] / [`sort_indices_generic`]
/// orchestration. Every caller (the `sort()` builtin and the `.sort` rows'
/// `dispatch_sort_method`) passes the one [`SortCaller`], `InterpCaller`
/// (ADR-11276: the VM's former name-matching `try_native_sort` interceptor
/// and its own caller are gone).
///
/// Behavior is identical to the former `Interpreter::dispatch_sort`: `:k` selects
/// index mode, `:by` names the callable, other named args are ignored, and any
/// other arg is taken as the callable. Shaped multi-dim arrays sort over leaves;
/// non-collection targets pass through unchanged.
/// The `X::Multi::NoMatch` of a `.sort` call no candidate binds: two or more
/// positionals (`(1,2).sort(1,2)`), or one that is not `Callable`
/// (`.sort(*)`, `.sort(1)`). The candidates are rakudo's (the generated
/// `builtin_method_sigs.tsv`): `Any`'s, and the list or map type's own. A
/// `Seq` redispatches to `self.list.sort`, so rakudo names it `List`.
// Cost: O(n + c), n = arguments, c = candidate signatures.
pub(crate) fn sort_no_match(target: &Value, args: &[Value]) -> RuntimeError {
    let type_name = match crate::runtime::utils::value_type_name(target) {
        // A type object sorts the list of itself.
        "Seq" | "Package" => "List",
        other => other,
    };
    let call = crate::runtime::dispatch_proto_call::multi_call_profile("sort", args);
    let profile = call
        .strip_prefix("sort(")
        .and_then(|rest| rest.strip_suffix(')'))
        .unwrap_or("");
    crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
        "sort", type_name, true, profile, &[],
    )
}

/// Whether a positional `.sort` argument can never bind the `&by` parameter:
/// a plain data value or a `Whatever`, which is not `Callable`.
// Cost: O(1).
fn is_non_callable_sort_arg(arg: &Value) -> bool {
    matches!(
        arg.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Array(..)
            | ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Seq(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::Whatever
            | ValueView::HyperWhatever
    )
}

pub(crate) fn sort_value_generic(
    caller: &mut dyn SortCaller,
    target: Value,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    // Extract :k adverb and callable from args
    let mut return_indices = false;
    let mut callable: Option<Value> = None;
    for arg in args {
        match arg.view() {
            ValueView::Pair(key, val) if key == "k" => {
                return_indices = val.truthy();
            }
            // Every method carries an implicit `*%_`: a named argument other
            // than `:k` (`.sort(:zzz)`) is swallowed, not a comparator. That
            // includes `:by`: no `sort` candidate declares it (rakudo sorts
            // `(3,1,2).sort(:by(-*))` in the default order).
            // Only the named flavour is dropped; a positional `Pair` stays data.
            _ if arg.is_string_pair_value() => {}
            _ => {
                callable = Some(arg.clone());
            }
        }
    }

    // No `sort` candidate takes two positionals, nor one that is not
    // `Callable` (a bare `Whatever`, a number).
    let mut positionals = args.iter().filter(|arg| !arg.is_string_pair_value());
    let first = positionals.next();
    if positionals.next().is_some() || first.is_some_and(is_non_callable_sort_arg) {
        return Err(sort_no_match(&target, args));
    }
    // `:k` (the sorted indices) belongs to `List.sort` / `Seq.sort`. A
    // receiver whose `sort` is `Any`'s (a Range, a Hash, a Set, a Str, ...)
    // swallows it in that candidate's `*%_` and sorts as usual (#20219).
    if return_indices && !sort_honours_k(&target) {
        let args: Vec<Value> = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(key, _) if key == "k"))
            .cloned()
            .collect();
        return sort_value_generic(caller, target, &args);
    }
    let arity = caller.callable_arity(callable.as_ref())?;
    let callable_ref = callable.as_ref();

    match target.view() {
        ValueView::Array(items_arc, kind) => {
            // For multi-dim shaped arrays, sort over leaves
            let use_leaves = kind.is_shaped()
                && items_arc
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::Array(..)));
            if use_leaves {
                let mut leaves = crate::runtime::utils::shaped_array_leaves(&target);
                if return_indices {
                    Ok(Value::array(sort_indices_generic(
                        caller,
                        &leaves,
                        callable_ref,
                        arity,
                    )?))
                } else {
                    sort_items_generic(caller, &mut leaves, callable_ref, arity)?;
                    Ok(Value::seq(leaves))
                }
            } else if return_indices {
                Ok(Value::array(sort_indices_generic(
                    caller,
                    items_arc.as_slice(),
                    callable_ref,
                    arity,
                )?))
            } else {
                // The sorted elements become a `Seq`, not a store into the
                // receiver: sort a copy of them.
                let mut sorted = crate::value::quanthash_weights::unlinked_listing(
                    &target,
                    items_arc.as_slice(),
                )
                .unwrap_or_else(|| items_arc.as_slice().to_vec());
                sort_items_generic(caller, &mut sorted, callable_ref, arity)?;
                Ok(Value::seq(sorted))
            }
        }
        ValueView::Seq(_) | ValueView::Slip(_) => {
            let mut sorted = crate::value::quanthash_weights::value_to_plain_list(&target);
            if return_indices {
                Ok(Value::array(sort_indices_generic(
                    caller,
                    &sorted,
                    callable_ref,
                    arity,
                )?))
            } else {
                sort_items_generic(caller, &mut sorted, callable_ref, arity)?;
                Ok(Value::seq(sorted))
            }
        }
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => {
            let mut sorted = Interpreter::value_to_list(&target);
            if return_indices {
                Ok(Value::array(sort_indices_generic(
                    caller,
                    &sorted,
                    callable_ref,
                    arity,
                )?))
            } else {
                sort_items_generic(caller, &mut sorted, callable_ref, arity)?;
                Ok(Value::seq(sorted))
            }
        }
        ValueView::Hash(_) => {
            let items = target.hash_pairs().unwrap_or_default();
            sort_value_generic(caller, Value::array(items), args)
        }
        // Set/Bag/Mix sort their decomposition into `key => weight` pairs (a
        // Set yields `key => True`), with the original key type preserved so the
        // ordering and `.gist` match Raku. Without this they fell through to
        // `other => Ok(other)` and `.sort` wrongly returned the container itself.
        ValueView::Set(_, true) => {
            let items = Interpreter::value_to_list(&target);
            sort_value_generic(caller, Value::array(items), args)
        }
        ValueView::Set(s, _) => {
            let items: Vec<Value> = s
                .iter()
                .map(|k| setty_typed_pair(s.typed_key(k), k, Value::TRUE))
                .collect();
            sort_value_generic(caller, Value::array(items), args)
        }
        ValueView::Bag(b, _) => {
            let items: Vec<Value> = b
                .iter()
                .map(|(k, v)| setty_typed_pair(b.typed_key(k), k, Value::from_bigint(v.clone())))
                .collect();
            sort_value_generic(caller, Value::array(items), args)
        }
        ValueView::Mix(m, _) => {
            let items: Vec<Value> = m
                .iter()
                .map(|(k, v)| {
                    setty_typed_pair(m.typed_key(k), k, crate::value::mix_weight_to_value(v.clone()))
                })
                .collect();
            sort_value_generic(caller, Value::array(items), args)
        }
        // A Uni/NFC/NFD/NFKC/NFKD value has no itemization wrapper of its own
        // and decomposes into its codepoints -- matching Rakudo
        // (`'ba'.NFC.sort` is `(97, 98)`, not a one-element list holding the
        // whole value). Same idiom as `.map`/`.grep` (issue #8517/#8532).
        ValueView::Uni(u) => {
            let items: Vec<Value> = u
                .codepoints()
                .into_iter()
                .map(|cp| Value::int(cp as i64))
                .collect();
            sort_value_generic(caller, Value::array(items), args)
        }
        // Any non-list value sorts as a one-element list of itself: `Any.sort`
        // is `self.list.sort`, so `"cba".sort` is `("cba",).Seq`, `42.sort` is
        // `(42,).Seq`, etc. (Set/Bag/Mix/Hash and the list-ish kinds are handled
        // above.) mutsu previously returned the scalar unchanged.
        _ => Ok(Value::seq(vec![target.clone()])),
    }
}

/// Whether `target`'s `sort` is `List.sort` / `Seq.sort`, the candidates that
/// take `:k`: a list, an array or a sequence.
// Cost: O(1).
fn sort_honours_k(target: &Value) -> bool {
    matches!(
        target.view(),
        ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
    )
}

/// Build a `key => weight` pair for a Set/Bag/Mix element, preserving the
/// original key type. ADR-0021 I2: data-minted pairs default positional.
fn setty_typed_pair(typed_key: Value, _str_key: &str, weight: Value) -> Value {
    Value::value_pair(typed_key, weight)
}
