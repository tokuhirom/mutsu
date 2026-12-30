//! Undefined operands of the numeric infixes: the integer ones (`Any gcd 2`),
//! and the arithmetic ones where no opcode sees them, the
//! metaoperators (`[+] Int, 1`, `Any,2 Z+ 1,1`), the routine forms and `.sum`.
//!
//! The rules are those of `$a + $b` (`coerce_numeric_bridge_pair_strict`):
//! `Mu` has no candidate, a numeric type object throws
//! `X::Numeric::Uninitialized`, `Nil` and every other type object warn and
//! count as their zero (#23106).

use crate::builtins::method_table::collections::list_aggregate;
use crate::runtime::Interpreter;
use crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed;
use crate::runtime::undefined_numeric::routine_no_match;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Whether `value` is a type object or `Nil`.
// Cost: O(1).
pub(crate) fn is_undefined_operand(value: &Value) -> bool {
    value.is_package_value() || value.is_nil()
}

/// Whether `op` is an infix that numifies its operands itself, the ones
/// [`Interpreter::numify_undefined_operands`] answers for.
// Cost: O(1).
pub(crate) fn numifies_operands(op: &str) -> bool {
    matches!(
        op,
        "+" | "-"
            | "*"
            | "/"
            | "%"
            | "**"
            | "div"
            | "mod"
            | "%%"
            | "gcd"
            | "lcm"
            | "+&"
            | "+|"
            | "+^"
            | "+<"
            | "+>"
    )
}

/// `X::Multi::NoMatch` when either operand is `Mu`, which no candidate takes.
// Cost: O(1).
pub(crate) fn refuse_mu_operand(op: &str, left: &Value, right: &Value) -> Result<(), RuntimeError> {
    let is_mu =
        |v: &Value| matches!(v.view(), ValueView::Package(name) if name == crate::sym!("Mu"));
    if is_mu(left) || is_mu(right) {
        let name = if op.contains(['<', '>']) {
            format!("infix:«{op}»")
        } else {
            format!("infix:<{op}>")
        };
        return Err(routine_no_match(&name, &[left.clone(), right.clone()]));
    }
    Ok(())
}

/// Two versions as the core candidates of a comparison take them: an instance
/// of an `is Version` class stands for the version it carries when the other
/// operand is a version too (#23459). Any other pair is handed back.
// Cost: O(1).
pub(super) fn version_operands(left: Value, right: Value) -> (Value, Value) {
    let version = |v: &Value| match v.view() {
        ValueView::Version { .. } => Some(v.clone()),
        ValueView::Instance { attributes, .. } => attributes
            .as_map()
            .get(crate::symbol::wk::version_payload())
            .cloned(),
        _ => None,
    };
    match version(&left).zip(version(&right)) {
        Some(pair) => pair,
        None => (left, right),
    }
}

impl Interpreter {
    /// The numbers `left op right` works on when an operand is undefined. A
    /// `name` is the source name of its operand, for the warning.
    // Cost: O(1), plus a user class's `Numeric` call.
    pub(crate) fn numify_undefined_operands(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
        names: [Option<String>; 2],
    ) -> Result<(Value, Value), RuntimeError> {
        refuse_mu_operand(op, &left, &right)?;
        let [left_name, right_name] = names;
        if op == "div" {
            return Ok((
                self.int_operand(left, true)?,
                self.int_operand(right, false)?,
            ));
        }
        if op == "mod" {
            return Ok((self.real_operand(left)?, self.real_operand(right)?));
        }
        // `%%` asks for `.Real`, which an enum answers through `self.new`.
        let method = if op == "%%" { "Real" } else { "Numeric" };
        if matches!(op, "+" | "-" | "*" | "/" | "%" | "**") {
            self.check_numeric_operand_pair(
                &left,
                &right,
                crate::runtime::infix_operand_coercion(op),
            )?;
        }
        Ok((
            self.numify_undefined_operand(left, method, left_name)?,
            self.numify_undefined_operand(right, method, right_name)?,
        ))
    }

    /// The operands of the integer infix `op`, with an undefined one numified.
    // Cost: O(1) for defined operands, else as `numify_undefined_operands`.
    #[inline]
    pub(super) fn defined_integer_operands(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        // Nothing below concerns two plain `Int`s (#24883).
        if left.as_int().is_some() && right.as_int().is_some() {
            return Ok((left, right));
        }
        let right = self.fetch_proxy_operand(right)?;
        let left = self.fetch_proxy_operand(left)?;
        self.require_infix_operands(op, &left, &right)?;
        refuse_lazy_operand(&left)?;
        refuse_lazy_operand(&right)?;
        let left = self.seq_operand_count(left)?;
        let right = self.seq_operand_count(right)?;
        if right.is_instance_value() && op != "div" {
            // The operator answers for text that is no number on its left
            // whatever the right operand is: the object is not asked.
            if crate::runtime::utils::str_numeric_operand_failure(&left).is_some() {
                return Ok((left, Value::int(1)));
            }
            // `.Numeric` of both operands comes before `.Int` of the left one.
            if crate::runtime::infix_operand_coercion(op) == "Numeric" {
                self.require_instance_number(&right, "Numeric")?;
            }
        }
        for operand in [&left, &right] {
            let parsed = imaginary_text(operand);
            let operand = parsed.as_ref().unwrap_or(operand);
            // `NaN` and the infinities have no `.Int`.
            if let ValueView::Num(number) = operand.view()
                && !number.is_finite()
                && !matches!(op, "%%" | "mod")
            {
                crate::vm::vm_var_ops::throw_if_failure(
                    &crate::builtins::method_table::scalars::coerce::cannot_convert_to_int_failure(
                        operand, number,
                    ),
                )?;
            }
            // The count of an endless range has none either.
            if op != "mod" && op != "%%" && crate::builtins::is_infinite_range(operand) {
                return Err(RuntimeError::cannot_convert_number(f64::INFINITY, "Int"));
            }
            // Every integer infix asks for `.Int`, `%%` and `mod` for `.Real`.
            if let ValueView::Complex(re, im) = operand.view()
                && im != 0.0
            {
                let target = if matches!(op, "%%" | "mod") {
                    "Real"
                } else {
                    "Int"
                };
                return Err(crate::builtins::methods_0arg::complex_not_real_error(
                    re, im, target, operand,
                ));
            }
        }
        let (left, right) = (numify_path_operand(left)?, numify_path_operand(right)?);
        if !is_undefined_operand(&left) && !is_undefined_operand(&right) {
            return Ok((
                self.integer_operand_of_object(op, left)?,
                self.integer_operand_of_object(op, right)?,
            ));
        }
        let names = self.numeric_operand_var_names();
        let left = self.integer_operand_of_object(op, left)?;
        let right = self.integer_operand_of_object(op, right)?;
        self.numify_undefined_operands(op, left, right, names)
    }

    /// An object operand of the integer infix `op`: the number its `.Int` or
    /// `.Real` (or `.Numeric`) is. Any other value is handed back.
    // Cost: O(1), plus an object's coercion call.
    fn integer_operand_of_object(&mut self, op: &str, value: Value) -> Result<Value, RuntimeError> {
        if !matches!(value.view(), ValueView::Instance { .. })
            || crate::builtins::native_base::numeric_subclass_payload(&value).is_some()
        {
            return Ok(value);
        }
        // `mod` keeps the type of a `Duration` and of an `Instant`.
        let value = if op == "mod" {
            let value = crate::builtins::arith::datetime_as_instant(value);
            if crate::builtins::arith::is_duration(&value)
                || crate::builtins::arith::instance_instant_value(&value).is_some()
            {
                return Ok(value);
            }
            value
        } else {
            value
        };
        let number = match crate::runtime::infix_operand_coercion(op) {
            "Numeric" => value,
            coercion => {
                let caller_code = self.current_code;
                let number = self.try_compiled_method_or_interpret(value, coercion, Vec::new());
                self.reconcile_caller_after_internal_dispatch(caller_code);
                number?
            }
        };
        self.coerce_numeric_bridge_value(number)
    }

    /// `Err` when an operand of the numeric infix `op` has no candidate for
    /// the coercion that `op` asks of it.
    // Cost: as `require_instance_number`, per operand.
    pub(super) fn require_infix_operands(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        for operand in [left, right] {
            if operand.is_numeric() && !matches!(operand.view(), ValueView::Whatever) {
                continue;
            }
            let coercion = crate::runtime::infix_operand_coercion(op);
            crate::runtime::require_infix_candidate(operand, op)?;
            if coercion != "Numeric" {
                self.require_instance_number(operand, coercion)?;
            }
            // The left operand fails first: `"abc" % Buf.new(1)` is about the
            // string.
            let fails = if matches!(op, "%" | "%%") {
                fails_as_number(operand)
            } else {
                crate::runtime::utils::str_numeric_operand_failure(operand).is_some()
            };
            if fails && !matches!(op, "div" | "mod") {
                break;
            }
        }
        Ok(())
    }

    /// The Failure of a numeric operator beside text that is no number
    /// ([`crate::runtime::utils::operand_pair_failure`]). An operator converts
    /// its left operand first, so an object there that is no number is refused
    /// before the text on the right is, and an ordering refuses an imaginary
    /// left operand before it looks at an object on the right.
    // Cost: as `operand_pair_failure`, plus `require_instance_number` beside
    // an object.
    pub(super) fn left_first_pair_failure(
        &mut self,
        left: &Value,
        right: &Value,
        coercion: &str,
    ) -> Result<Option<Value>, RuntimeError> {
        if coercion == "Real" && right.is_instance_value() {
            refuse_imaginary(left)?;
        }
        let failure = crate::runtime::utils::operand_pair_failure(left, right);
        if failure.is_some() && left.is_instance_value() {
            self.require_instance_number(left, coercion)?;
        }
        Ok(failure)
    }

    /// `$object div 0` and `$object %% 0`: the divisor is judged before the
    /// object is asked for its number, and the message shows the object's text.
    /// `None` unless `left` is an object of a user class that has no number for
    /// `op`, or any such object for `div`, and `right` counts as zero.
    // Cost: O(1) for a left operand that is no object; else the memoized probes
    // of its class, plus its `Str` when the divisor is zero.
    pub(super) fn object_by_zero_failure(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::Instance { class_name, .. } = left.view() else {
            return Ok(None);
        };
        let (named, takes_object) = match op {
            "div" => (
                "div",
                self.types
                    .user_declared_classes
                    .contains(class_name.as_str()),
            ),
            _ => (
                "infix:<%%>",
                self.require_instance_number(left, "Real").is_err(),
            ),
        };
        // Text that is no number is no zero for `%%`, which reports it.
        if !takes_object
            || matches!(right.view(), ValueView::Complex(..))
            || op != "div" && matches!(right.view(), ValueView::Str(_))
        {
            return Ok(None);
        }
        if !is_undefined_operand(right) && (right.is_instance_value() || right.to_f64() != 0.0) {
            return Ok(None);
        }
        if is_undefined_operand(right) {
            let (_, right) = self.defined_integer_operands(op, Value::int(0), right.clone())?;
            if right.to_f64() != 0.0 {
                return Ok(None);
            }
        }
        let text = self.text_of_object(left)?;
        Ok(Some(RuntimeError::divide_by_zero_failure(
            Some(text),
            Some(named),
        )))
    }

    /// `Err` when `value` is an object of a user class without `coercion`
    /// (`Real` or `Int`): `Mu` declares it for type objects only, and a
    /// `Numeric` method of the class is not consulted.
    // Cost: O(1) unless `value` is an instance; then the memoized method and
    // role probes.
    pub(crate) fn require_instance_number(
        &mut self,
        value: &Value,
        coercion: &str,
    ) -> Result<(), RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
        else {
            return Ok(());
        };
        // `Dateish` has a `Real` and an `Int`, which a derived class inherits.
        let is_dateish = {
            let attributes = attributes.as_map();
            crate::value::temporal_core::is_date(&attributes)
                || crate::value::temporal_core::is_datetime(&attributes)
        };
        if is_dateish {
            return Ok(());
        }
        let class = class_name.resolve();
        if !self.types.user_declared_classes.contains(class.as_str())
            || self.has_user_method(&class, coercion)
            || self.type_matches_value("Real", value)
            || self.type_matches_value("Numeric", value)
            || self.type_matches_value("Cool", value)
        {
            return Ok(());
        }
        Err(crate::runtime::mu_coercion_no_match_error(
            coercion,
            &crate::value::user_facing_type_name(&class),
        ))
    }

    /// The number an undefined `value` counts as: the warning, or a user
    /// class's `Numeric`. A defined value is handed back.
    // Cost: O(1), plus a user class's `Numeric` call.
    pub(crate) fn numify_undefined_operand(
        &mut self,
        value: Value,
        method: &str,
        var: Option<String>,
    ) -> Result<Value, RuntimeError> {
        if value.is_nil() {
            return self.raise_resumable_warning("Use of Nil in numeric context", Value::int(0));
        }
        let ValueView::Package(name) = value.view() else {
            return Ok(value);
        };
        let type_name = name.resolve();
        if self.has_user_method(&type_name, "Numeric") {
            let caller_code = self.current_code;
            let number = self.try_compiled_method_or_interpret(value.clone(), "Numeric", vec![]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            let number = number?;
            // A user `Numeric` may itself answer a type object.
            return Ok(if is_undefined_operand(&number) {
                Value::int(0)
            } else {
                number
            });
        }
        let zero = Self::type_object_numeric_zero(&type_name);
        if var.is_some() && !matches!(type_name.as_ref(), "Bool" | "Failure") {
            return self.warn_named_uninitialized_numeric(&type_name, var, zero);
        }
        self.numify_type_object(&type_name, method, zero)
    }

    /// The refusal of `method` on the type object of `Failure` or of a class
    /// that inherits from it: `Failure.Numeric` and `Failure.Set` are of a
    /// value.
    // Cost: O(d), d = the class's MRO depth.
    pub(crate) fn failure_type_refusal(
        &mut self,
        type_name: &str,
        method: &str,
    ) -> Option<RuntimeError> {
        let failure = crate::sym!("Failure");
        (type_name == "Failure" || self.types.class_mro(type_name).contains(&failure))
            .then(|| crate::runtime::undefined_numeric::wants_defined("Failure", type_name, method))
    }

    /// `infix:<op>(value)` / `[op] value` for an undefined `value`: its number.
    // Cost: as `numify_undefined_operand`.
    pub(crate) fn numify_lone_operand(
        &mut self,
        op: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if matches!(value.view(), ValueView::Package(name) if name == crate::sym!("Mu")) {
            return Err(routine_no_match(&format!("infix:<{op}>"), &[value]));
        }
        self.numify_undefined_operand(value, "Numeric", None)
    }

    /// An operand of `div`, which asks for `.Int`: the numeric types and `Str`
    /// declare that for their values only.
    // Cost: as `numify_undefined_operand`.
    fn int_operand(&mut self, value: Value, dividend: bool) -> Result<Value, RuntimeError> {
        if let ValueView::Package(name) = value.view() {
            match name.resolve().as_ref() {
                "Int" | "UInt" if dividend => {
                    return Err(RuntimeError::new(
                        "Can only perform big integer operations on concrete objects".to_string(),
                    ));
                }
                "Int" | "UInt" => return Ok(Value::int(0)),
                "Num" | "Rat" | "FatRat" | "Rational" | "Complex" | "Real" | "Duration"
                | "Instant" | "Str" | "Bool" => {
                    return self.try_compiled_method_or_interpret(value, "Int", Vec::new());
                }
                _ => {}
            }
        }
        self.numify_undefined_operand(value, "Int", None)
    }

    /// An operand of `mod`, which asks for `.Real` once to pick the candidate
    /// and once to compute.
    // Cost: as `numify_undefined_operand`.
    fn real_operand(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if !is_undefined_operand(&value) {
            return Ok(value);
        }
        self.numify_undefined_operand(value.clone(), "Real", None)?;
        let zero = self.numify_undefined_operand(value, "Real", None)?;
        Ok(match zero.view() {
            ValueView::Complex(re, _) => Value::num(re),
            _ => zero,
        })
    }

    /// `.sum` of a list with an element that is not a plain number, and `.sum`/`.min`/`.max`/
    /// `.minmax` of a built-in type object, which declare a defined invocant.
    /// `None` for every other call.
    // Cost: O(1) unless `method` is one of these; else O(e), e = elements.
    pub(crate) fn undefined_aggregate(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "sum" | "min" | "max" | "minmax") || !args.is_empty() {
            return None;
        }
        if let ValueView::Package(name) = target.view() {
            let name = name.resolve();
            return (name != "Mu" && Interpreter::is_builtin_type(&name)).then(|| {
                Err(make_multi_no_match_error_detailed(
                    method,
                    &crate::value::user_facing_type_name(&name),
                    false,
                    "",
                    &[],
                ))
            });
        }
        if method != "sum" {
            return None;
        }
        if let ValueView::Array(..) = target.view() {
            if !list_aggregate::has_dispatched_addend(target) {
                return None;
            }
        } else if !target.is_seq_value() && !matches!(target.view(), ValueView::Hash(_)) {
            // Any other value is the list of itself.
            return self
                .is_lone_dispatched_addend(target)
                .then(|| self.sum_with_undefined(std::slice::from_ref(target), None));
        }
        // A hash is the list of its pairs.
        let pairs = crate::runtime::utils::hashlike_receiver_as_pairs_list(target, "sum");
        let target = pairs.as_ref().unwrap_or(target);
        let mut items = crate::runtime::utils::value_to_list_for_receiver(target);
        if !items.iter().any(list_aggregate::is_dispatched_addend) {
            return None;
        }
        // A slot that was never assigned adds nothing, without a warning.
        if let ValueView::Array(data, ..) = target.view()
            && let Some(assigned) = data.initialized.as_ref()
        {
            let mut index = 0;
            items.retain(|_| {
                index += 1;
                assigned.contains(&(index - 1))
            });
        }
        // An element of a named array is named after it (`@a`).
        let owner = match target.view() {
            ValueView::Array(data, kind) if kind.is_real_array() => Some(
                data.descriptor_name
                    .as_deref()
                    .unwrap_or("element")
                    .to_string(),
            ),
            _ => None,
        };
        Some(self.sum_with_undefined(&items, owner.as_deref()))
    }

    /// Whether `.sum` of `value`, which is no list, adds that value alone by
    /// dispatch: a class with its own `sum` or its own elements answers itself.
    // Cost: O(1); O(t) for a string of t bytes.
    fn is_lone_dispatched_addend(&mut self, value: &Value) -> bool {
        // A `Channel` is the list of what it receives, a `Match` that of its
        // positional captures.
        if value.is_match_instance()
            || !list_aggregate::is_dispatched_addend(value)
            || matches!(value.view(), ValueView::Channel(_))
        {
            return false;
        }
        let ValueView::Instance { class_name, .. } = value.view() else {
            return true;
        };
        // `Any.sum` is `self.list.sum`, and a `Supply` has its own.
        class_name != crate::sym!("Supply")
            && !["sum", "list", "iterator"]
                .iter()
                .any(|name| self.has_user_method_including_role(class_name.as_str(), name))
            && !self.type_matches_value("Iterable", value)
            && !self.type_matches_value("Positional", value)
    }

    /// The routine form, `sum(@a)` / `sum(Any, 1)`.
    // Cost: O(1) unless the routine is `sum`; else O(e), e = elements.
    pub(super) fn undefined_sum_sub(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name != crate::sym!("sum") {
            return None;
        }
        if let [only] = args {
            if only.is_nil() {
                return Some(Err(make_multi_no_match_error_detailed(
                    "sum",
                    "Nil",
                    false,
                    "",
                    &[],
                )));
            }
            if let ValueView::Pair(..) = only.view() {
                return Some(Err(routine_no_match("sum", args)));
            }
            // A `Set` or `Bag` is the list of its pairs, as a hash is.
            if !matches!(only.view(), ValueView::Hash(_))
                && let Some(pairs) =
                    crate::runtime::utils::hashlike_receiver_as_pairs_list(only, "sum")
            {
                return self.undefined_aggregate(&pairs, "sum", &[]);
            }
            // An object may be a list itself (`sum_with_instance_args`).
            if list_aggregate::is_dispatched_addend(only)
                && !matches!(only.view(), ValueView::Instance { .. })
                && !only.is_package_value()
            {
                return Some(self.sum_with_undefined(args, None));
            }
            return self.undefined_aggregate(only, "sum", &[]);
        }
        // A named argument matches no candidate.
        if args
            .iter()
            .any(|arg| matches!(arg.view(), ValueView::Pair(..)))
        {
            return Some(Err(routine_no_match("sum", args)));
        }
        let addends = crate::runtime::builtins_collection_listops::slurped_elements(args);
        if !addends.iter().any(list_aggregate::is_dispatched_addend) {
            return None;
        }
        Some(self.sum_with_undefined(&addends, None))
    }

    /// Add up `items`, the elements of the array `owner` when it has a name. A
    /// list literal's element is named after its variable (`($u, 1).sum`).
    // Cost: O(e) additions, e = |items|.
    fn sum_with_undefined(
        &mut self,
        items: &[Value],
        owner: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let plus = crate::compiled_operator::InfixShape::lower("+");
        let mut total = Value::int(0);
        for element in items {
            let item = &element.deref_container();
            let named;
            let item = if item.is_package_value() {
                // As in `$total + $item`: a numeric type object throws.
                Self::unhandled_failure_error(&total)?;
                self.check_numeric_operand_pair(&total, item, "Numeric")?;
                let name = match element.view() {
                    ValueView::ContainerRef(cell) => {
                        cell.descriptor_name().map(|name| name.resolve())
                    }
                    _ => None,
                };
                let name = name.or_else(|| owner.map(str::to_string));
                named = self.warn_uninitialized_numeric(item.clone(), name)?;
                &named
            } else {
                item
            };
            // A list or range addend counts as its number of elements.
            let counted;
            let item = if item.is_range() || item.as_list_items().is_some() {
                counted =
                    self.try_compiled_method_or_interpret(item.clone(), "Numeric", Vec::new())?;
                &counted
            } else if crate::runtime::undefined_numeric::is_io_path(item) {
                counted = numify_path_operand(item.clone())?;
                &counted
            } else {
                item
            };
            // A string that is no number makes the sum a Failure, which the
            // next addend throws.
            Self::unhandled_failure_error(&total)?;
            total = self.eval_infix_leaf(plus.as_ref(), &total, item)?;
        }
        Ok(total)
    }
}

/// An `IO::Path` is `Cool`: as an operand it is its string, which must spell a
/// number. Any other value is handed back.
// Cost: O(1) for another value, else O(n), n = the path's length.
fn numify_path_operand(value: Value) -> Result<Value, RuntimeError> {
    if !crate::runtime::undefined_numeric::is_io_path(&value) {
        return Ok(value);
    }
    let text = Value::str(value.to_string_value());
    crate::runtime::utils::check_str_numeric(&text)?;
    Ok(text)
}

/// Throws for an operand that is a list which `.is-lazy`, where the operator
/// uses its number at once (`-$lazy`, `^$lazy`, `$lazy div 2`).
// Cost: O(1), plus the pipe stages of a lazy list.
pub(crate) fn refuse_lazy_operand(value: &Value) -> Result<(), RuntimeError> {
    match crate::runtime::utils::lazy_operand_failure(value) {
        Some(failure) => crate::vm::vm_var_ops::throw_if_failure(&failure),
        None => Ok(()),
    }
}

/// `Err` for a `Complex` that is no real number.
// Cost: O(1).
pub(super) fn refuse_imaginary(value: &Value) -> Result<(), RuntimeError> {
    match value.view() {
        ValueView::Complex(re, im) if im != 0.0 => Err(
            crate::builtins::methods_0arg::complex_not_real_error(re, im, "Real", value),
        ),
        _ => Ok(()),
    }
}

/// Whether `operand` is text that is no number, or a `Complex` that is no real
/// number: an operator reports that before it looks at the operand after it.
// Cost: O(n), n = length of a Str operand; O(1) otherwise.
pub(super) fn fails_as_number(operand: &Value) -> bool {
    matches!(operand.view(), ValueView::Complex(_, im) if im != 0.0)
        || crate::runtime::utils::str_numeric_operand_failure(operand).is_some()
}

/// The `Complex` a string that ends in `i` spells (`"3i"`), which an integer
/// operator refuses like the number itself, or the number of a `ComplexStr`;
/// `None` for any other operand.
// Cost: O(n), n = length of such a string; O(1) otherwise.
pub(super) fn imaginary_text(operand: &Value) -> Option<Value> {
    let text = match operand.view() {
        ValueView::Str(text) => text,
        // The number of a `ComplexStr`.
        ValueView::Mixin(number, _) if matches!(number.view(), ValueView::Complex(..)) => {
            return Some((**number).clone());
        }
        _ => return None,
    };
    let text = text.trim();
    if !text.ends_with('i') {
        return None;
    }
    crate::runtime::str_numeric::parse_raku_str_to_numeric(text)
        .filter(|number| matches!(number.view(), ValueView::Complex(..)))
}
