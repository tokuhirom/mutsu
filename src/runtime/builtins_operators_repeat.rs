use crate::value::HostValueExt;
use super::*;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;
use crate::value::ValueView;
use num_traits::{Signed, ToPrimitive, Zero};
use crate::core_ext::LazyListLazyPipeCtorsExt;

impl Interpreter {
    /// `'a' x 1/0`: `x` takes the `.Int` of its count, which a Rational with a
    /// zero denominator has none of. (`xx` reads it as `Inf`.)
    // Cost: O(1).
    pub(crate) fn refuse_zero_denominator_count(count: &Value) -> Result<(), RuntimeError> {
        let refused = match count.view() {
            ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d == 0,
            ValueView::BigRat(_, d) => d.is_zero(),
            _ => false,
        };
        if refused {
            return Err(RuntimeError::rational_method_divide_by_zero("Int"));
        }
        Ok(())
    }


    pub(crate) fn parse_repeat_count(value: &Value) -> Result<Option<i64>, RuntimeError> {
        // The count of `"ab" x $obj.rw-accessor` arrives as the accessor's
        // container (or hash-entry reference): read the value it holds.
        let held;
        let mut current = if value.is_container_ref()
            || matches!(value.view(), ValueView::HashEntryRef { .. })
        {
            held = value.deref_container();
            &held
        } else {
            value
        };
        while let ValueView::Mixin(inner, _) = current.view() {
            current = inner;
        }
        // A Range in a `$` counts its elements, as a bare one does.
        let current = current.descalarize();
        match current.view() {
            ValueView::Whatever => Ok(None),
            ValueView::Int(i) => Ok(Some(i)),
            ValueView::BigInt(n) => Ok(Some(n.to_i64().unwrap_or(i64::MAX))),
            ValueView::Num(f) => {
                if f.is_nan() {
                    return Err(repeat_error(
                        "X::Numeric::CannotConvert",
                        "Cannot convert NaN to Int".to_string(),
                    ));
                }
                if f.is_infinite() {
                    if f.is_sign_positive() {
                        return Ok(None);
                    }
                    return Err(repeat_error(
                        "X::Numeric::CannotConvert",
                        "Cannot convert -Inf to Int".to_string(),
                    ));
                }
                Ok(Some(f.trunc() as i64))
            }
            ValueView::Rat(n, d) => {
                if d == 0 {
                    if n > 0 {
                        return Ok(None);
                    }
                    let msg = if n < 0 {
                        "Cannot convert -Inf to Int"
                    } else {
                        "Cannot convert NaN to Int"
                    };
                    return Err(repeat_error(
                        "X::Numeric::CannotConvert",
                        msg.to_string(),
                    ));
                }
                Ok(Some(n / d))
            }
            ValueView::FatRat(n, d) => {
                if d.is_zero() {
                    if n.is_positive() {
                        return Ok(None);
                    }
                    let msg = if n.is_negative() {
                        "Cannot convert -Inf to Int"
                    } else {
                        "Cannot convert NaN to Int"
                    };
                    return Err(repeat_error(
                        "X::Numeric::CannotConvert",
                        msg.to_string(),
                    ));
                }
                Ok(Some((n / d).to_i64().unwrap_or(i64::MAX)))
            }
            ValueView::BigRat(n, d) => {
                if d.is_zero() {
                    if n.is_positive() {
                        return Ok(None);
                    }
                    let msg = if n.is_negative() {
                        "Cannot convert -Inf to Int"
                    } else {
                        "Cannot convert NaN to Int"
                    };
                    return Err(repeat_error(
                        "X::Numeric::CannotConvert",
                        msg.to_string(),
                    ));
                }
                Ok(Some((n / d).to_i64().unwrap_or(i64::MAX)))
            }
            ValueView::Str(_) => Self::parse_repeat_count(&string_repeat_count(current)?),
            ValueView::Complex(..) => {
                match crate::runtime::count_argument::complex_as_real(current, "Int")? {
                    Some(real) => Self::parse_repeat_count(&real),
                    None => Ok(Some(0)),
                }
            }
            ValueView::Array(items, ..) => Ok(Some(items.len() as i64)),
            ValueView::Seq(items) => Ok(Some(items.len() as i64)),
            ValueView::Slip(items) => Ok(Some(items.len() as i64)),
            ValueView::LazyList(ll) => Ok(Some(
                ll.cache
                    .lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .as_ref()
                    .map_or(0usize, |v| v.len()) as i64,
            )),
            // The count is numified like any other numeric operand: a Set or
            // Hash counts its elements, a Bag/Mix its total weight, a Bool or
            // enum its value, a Range its size (`'x' xx Set(<a b>)` is two
            // `x`s -- Data::Reshapers fills missing keys with
            // `$missing-value xx $allKeys`).
            ValueView::Hash(_)
            | ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Bool(_)
            | ValueView::Enum { .. }
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => Self::parse_repeat_count(
                &crate::value::radix_numeric::coerce_to_numeric(current.clone()),
            ),
            ValueView::Package(_) => Ok(Some(0)),
            // An object of a class derived from `Int`, `Num`, ... is its number.
            ValueView::Instance { .. } => {
                match crate::value::numeric_payload::numeric_subclass_payload(current) {
                    Some(number) => Self::parse_repeat_count(&number),
                    None => Ok(Some(0)),
                }
            }
            _ => Ok(Some(0)),
        }
    }

    /// Build a lazy-cached repeat list that records the repeat's *logical* element
    /// count (which may far exceed the materialized cache, or be infinite), so
    /// `.elems` / `.iterator.count-only` report the true count of `LHS xx N`
    /// without materializing N elements.
    /// The largest `xx` count that is materialized eagerly.
    pub(crate) const REPEAT_EAGER_LIMIT: usize = 1_000_000;

    /// `LHS xx COUNT` -- the single implementation behind the VM opcode, the
    /// runtime operator fallback and the `[xx]` reduction.
    ///
    /// A finite count is eager in Raku (all N elements are built, `.is-lazy`
    /// is False), so any count up to `EAGER_LIMIT` is materialized. Above
    /// that -- an astronomically large count (`42 xx 2**62`) or an infinite
    /// one (`xx *`) -- the result is a lazy `PipeAdaptor::Repeat` stage that
    /// builds each repetition only when it is pulled; no prefix is cached up
    /// front, so `(42 xx *)[10**5]` is `42` rather than `Nil` (#9159).
    // Cost: O(k * s) for a count k <= 10**6, s = Slip width (every repetition
    // built eagerly, as in Rakudo); O(1) otherwise, then O(s) per repetition
    // pulled.
    ///
    /// `fresh` says that the left side builds a new list each time it is
    /// evaluated (`(@a, 2) xx 2`). Any other operand is one container that
    /// every repetition holds (`@a xx 2` is `(@a, @a)`).
    pub(crate) fn list_repeat(
        &mut self,
        left: &Value,
        right: &Value,
        fresh: bool,
    ) -> Result<Value, RuntimeError> {
        let (count, right) = self.repeat_count(left, right)?;
        self.repeat_counted(left, &right, count, fresh)
    }

    /// The count of `left xx right`, `None` for an endless one, with the number
    /// `right` stands for.
    // Cost: O(1), plus the `.Num` of an object.
    pub(crate) fn repeat_count(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<(Option<i64>, Value), RuntimeError> {
        let defined = self.undefined_repeat_count("xx", left, right.clone())?;
        let right = &defined;
        self.read_unread_seq(right)?;
        // The count of an object is its `.Num`, which a class without a
        // number does not have.
        let counted;
        crate::runtime::count_argument::complex_as_real(right, "Num")?;
        let right = if matches!(
            right.view(),
            ValueView::Instance { .. }
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
                | ValueView::Sub(_)
                | ValueView::WeakSub(_)
                | ValueView::Routine { .. }
                | ValueView::Regex(_)
                | ValueView::RegexWithAdverbs(_)
        ) {
            let caller_code = self.current_code;
            let count = self.try_compiled_method_or_interpret(right.clone(), "Num", Vec::new());
            self.reconcile_caller_after_internal_dispatch(caller_code);
            counted = count?;
            &counted
        } else {
            right
        };
        crate::vm::vm_undefined_operands::refuse_lazy_operand(right)?;
        Ok((Self::parse_repeat_count(right)?, right.clone()))
    }

    /// [`Self::list_repeat`] with the count that [`Self::repeat_count`] gave.
    // Cost: as `list_repeat`.
    pub(crate) fn repeat_counted(
        &mut self,
        left: &Value,
        right: &Value,
        count: Option<i64>,
        fresh: bool,
    ) -> Result<Value, RuntimeError> {
        const EAGER_LIMIT: usize = Interpreter::REPEAT_EAGER_LIMIT;
        match count {
            Some(n) if n <= 0 => Ok(Value::seq(Vec::new())),
            Some(n) if (n as usize) <= EAGER_LIMIT => {
                let mut items = Vec::with_capacity(n as usize);
                // An empty Slip repeated is still empty (`|() xx 3`).
                if !is_empty_slip(left) {
                    for _ in 0..n {
                        self.repeat_lhs_into(left, fresh, &mut items)?;
                    }
                }
                // The elements of a repeated Slip may be containers; anything
                // else is repeated as a value.
                Ok(if matches!(left.view(), ValueView::Slip(_)) {
                    Value::seq(items)
                } else {
                    Value::seq_bare_values(items)
                })
            }
            _ => Ok(repeat_lazy_value(left, right, count, fresh)),
        }
    }


    /// Append one repetition of an `xx` LHS to `out`: a Slip LHS contributes
    /// its elements (an empty one a single `Nil`, which only the endless
    /// `|() xx *` pulls), and so does a callable LHS
    /// whose call yields a Slip (`Slip(1,2) xx *` is 1,2,1,2,...).
    // Cost: O(s), s = Slip width, plus one call for a callable LHS.
    pub(crate) fn repeat_lhs_into(
        &mut self,
        left: &Value,
        fresh: bool,
        out: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        if let ValueView::Slip(slip_items) = left.view() {
            if slip_items.is_empty() {
                out.push(Value::NIL);
            } else {
                out.extend(slip_items.iter().cloned());
            }
            return Ok(());
        }
        let v = self.repeat_lhs_once(left, fresh)?;
        if let ValueView::Slip(sub) = v.view() {
            out.extend(sub.iter().cloned());
        } else {
            out.push(v);
        }
        Ok(())
    }


    pub(crate) fn repeat_lhs_once(
        &mut self,
        left: &Value,
        fresh: bool,
    ) -> Result<Value, RuntimeError> {
        match left.view() {
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => {
                let saved_topic = self.env.get("_").cloned();
                let result = self.eval_call_on_value(left.clone(), Vec::new());
                match saved_topic {
                    Some(value) => {
                        self.env.insert("_".to_string(), value);
                    }
                    None => {
                        self.env.remove("_");
                    }
                }
                // A thunk yielding a Seq repeats as a List, like a plain Seq LHS.
                result.map(Value::listify_repeat_operand)
            }
            // Seq → List when used as xx LHS (Raku caches/listifies Seq on repeat)
            ValueView::Seq(_) => Ok(left.clone().listify_repeat_operand()),
            ValueView::Array(items, kind) if fresh => Ok(Value::array_with_kind(
                crate::gc::Gc::new(items.as_ref().clone()),
                kind,
            )),
            _ => Ok(left.clone()),
        }
    }

    pub(crate) fn make_x_whatevercode(&self, left: Value) -> Value {
        let mut env = crate::env::Env::new();
        env.insert(
            "__mutsu_callable_type".to_string(),
            Value::str_from("WhateverCode"),
        );
        let param = "__wc_0".to_string();
        let body = vec![Stmt::Expr(Expr::Binary {
            left: Box::new(Expr::Host(crate::ast::HostValue::new(left))),
            op: TokenKind::Ident("x".to_string()),
            right: Box::new(Expr::Var(param.clone())), form: Default::default(),
        })];
        Value::make_sub(
            Symbol::intern(&self.current_package()),
            crate::sym!("<whatevercode-x>"),
            vec![param],
            Vec::new(),
            body,
            false,
            env,
        )
    }

    /// The repeat count `x` reads from its right operand: an object counts
    /// by its `.Int` (CORE's `x` coerces the count with `.Int`), which dies
    /// for a class without one; any other value as it is. Shared by the
    /// operator and the routine form (`infix:<x>(2, $obj)`).
    // Cost: O(1) besides the `.Int` call.
    pub(crate) fn repeat_count_operand(&mut self, right: Value) -> Result<Value, RuntimeError> {
        if !matches!(right.view(), ValueView::Whatever) {
            crate::runtime::require_coercion_candidate(&right, "Int")?;
        }
        crate::vm::vm_undefined_operands::refuse_lazy_operand(&right)?;
        if !matches!(right.view(), ValueView::Instance { .. }) {
            self.read_unread_seq(&right)?;
            return Ok(right);
        }
        let caller_code = self.current_code;
        let count = self.try_compiled_method_or_interpret(right, "Int", vec![]);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        let count = count?;
        match self.failure_to_runtime_error_if_unhandled(&count) {
            Some(err) => Err(err),
            None => Ok(count),
        }
    }

    /// Read the Seq `value` that nothing has read yet (`.map`, `.grep`,
    /// `gather`, `Seq.new($iterator)`), for an operator that looks at its elements through pure code:
    /// before it is read, it holds none. A no-op for any other value.
    // Cost: O(1) for any other value, else reads the whole Seq.
    pub(crate) fn read_unread_seq(&mut self, value: &Value) -> Result<(), RuntimeError> {
        self.reify_gather_seq(value)?;
        self.reify_map_grep_seq(value)?;
        self.reify_map_grep_seq_args(std::slice::from_ref(value))
    }

    pub(crate) fn call_repeat_infix(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            if op == "xx" {
                return Err(repeat_error(
                    "Exception",
                    "xx with no args throws".to_string(),
                ));
            }
            return Ok(reduction_identity(op));
        }
        if args.len() == 1 {
            return Ok(args[0].clone());
        }

        let mut acc = args[0].clone();
        for rhs in &args[1..] {
            match op {
                "x" => {
                    if matches!(rhs.view(), ValueView::Whatever) {
                        acc = self.make_x_whatevercode(acc);
                        continue;
                    }
                    let rhs = self.undefined_repeat_count("x", &acc, rhs.clone())?;
                    let rhs = self.repeat_count_operand(rhs)?;
                    crate::runtime::Interpreter::refuse_zero_denominator_count(&rhs)?;
                    let Some(n_raw) = Self::parse_repeat_count(&rhs)? else {
                        // `'a' x Inf` is a Failure, not an exception (a lazy
                        // `Cat` would be needed to repeat without bound).
                        return Ok(RuntimeError::nyi_failure("Cat object"));
                    };
                    let n = n_raw.max(0) as usize;
                    // Infix `x` stringifies its LEFT operand via `.Str` (the
                    // right operand is a repeat count and must stay numeric,
                    // so it is NOT run through this) — mirrors
                    // `exec_string_repeat_op` / `exec_concat_op`. This is an
                    // internal redispatch with no surrounding CallMethod op,
                    // so drain any captured-outer writeback into the caller's
                    // slot.
                    let caller_code = self.current_code;
                    acc = self.coerce_stringy_operand(acc)?;
                    self.reconcile_caller_after_internal_dispatch(caller_code);
                    acc = crate::builtins::str_prim::repeat(&acc, n)?;
                }
                "xx" => {
                    acc = self.list_repeat(&acc, rhs, false)?;
                }
                _ => unreachable!(),
            }
        }
        Ok(acc)
    }
}

pub(crate) fn repeat_error(class_name: &str, message: String) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let ex = Value::make_instance(Symbol::intern(class_name), attrs);
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(ex));
    err
}

/// The lazy result of `LHS xx COUNT` for a count above the eager limit
/// (`count` is the parsed count, `None` for `*`/`Inf`).
// Cost: O(1).
pub(crate) fn repeat_lazy_value(
    left: &Value,
    right: &Value,
    count: Option<i64>,
    fresh: bool,
) -> Value {
    let mut ll = crate::value::LazyList::new_adaptor_pipe(
        Value::NIL,
        left.clone(),
        crate::value::PipeAdaptor::Repeat {
            remaining: count.map(|n| n as u64),
            fresh,
        },
    );
    // `(42 xx *).is-lazy` is True and `.elems` reports the logical
    // count; nothing else in the value records it.
    ll.elems_count = Some(repeat_logical_count(right));
    Value::lazy_list(crate::gc::Gc::new(ll))
}

// Cost: O(1).
fn is_empty_slip(value: &Value) -> bool {
    matches!(value.view(), ValueView::Slip(items) if items.is_empty())
}

/// The logical element count of `LHS xx right` when the result is lazy
/// (`right` exceeded the eager limit or is infinite). `*`/`∞`/`Inf` map to
/// `Inf`; a finite count keeps its exact (possibly big) integer value.
pub(crate) fn repeat_logical_count(right: &Value) -> Value {
    match right.view() {
        ValueView::Whatever | ValueView::HyperWhatever => Value::num(f64::INFINITY),
        ValueView::Num(n) if n.is_infinite() => Value::num(n),
        ValueView::Int(_) | ValueView::BigInt(_) => right.clone(),
        _ => {
            let f = right.to_f64();
            if f.is_infinite() {
                Value::num(f)
            } else {
                Value::int(f as i64)
            }
        }
    }
}

/// The number a string repeat count spells (`"a" x "0x2"`), or the refusal of
/// one that spells none.
// Cost: O(n), n = length of the string.
pub(crate) fn string_repeat_count(text: &Value) -> Result<Value, RuntimeError> {
    crate::runtime::utils::check_str_numeric(text)?;
    Ok(
        crate::runtime::str_numeric::parse_raku_str_to_numeric(&text.to_string_value())
            .unwrap_or_else(|| Value::int(0)),
    )
}
