use super::vm_undefined_operands::is_undefined_operand;
use super::*;
use crate::runtime::undefined_numeric::routine_no_match;
use crate::token_kind::MetaAssignIdentity;
use num_traits::ToPrimitive;

/// Throws X::Str::Numeric for a string that is no number, where the operator
/// has no `Failure` to answer (`+^"ab"`, `"ab" %% 2`).
// Cost: O(c), c = chars of a string; O(1) for any other value.
pub(super) fn throw_if_not_a_number(value: &Value) -> Result<(), RuntimeError> {
    match crate::runtime::utils::str_numeric_operand_failure(value) {
        Some(failure) => crate::vm::vm_var_ops::throw_if_failure(&failure),
        None => Ok(()),
    }
}

/// The operands of a mixed `Num`/`Int` pair as two `f64`s, or `None` for any
/// other pair. `Num + Int` and its kin answer in `Num`, with the `Int` widened
/// as `arith_add` / `arith_sub` / `arith_mul` widen it (`a as f64`), so the
/// opcode fast path agrees with the general routine. Division is not served:
/// a `Num` divided by zero must still raise.
// Cost: O(1).
#[inline]
fn mixed_num_int_pair(left: &Value, right: &Value) -> Option<(f64, f64)> {
    match (left.as_num(), right.as_num()) {
        (Some(a), None) => right.as_int().map(|b| (a, b as f64)),
        (None, Some(b)) => left.as_int().map(|a| (a as f64, b)),
        _ => None,
    }
}

/// An arithmetic or comparison operand read through a container that holds a
/// plain `Int` or `Num`: a routine's parameter returned bare is its read-only
/// Scalar (#17094), and `fib($n - 1) + fib($n - 2)` must still take the
/// native fast path rather than the junction/coercion wrapper, which would
/// read through the cell to the same value. Any other content (a Proxy, a
/// junction, a list) is left for the general path.
// Cost: O(1).
#[inline]
pub(super) fn numeric_through_cell(v: Value) -> Value {
    if v.is_container_ref() {
        let inner = v.deref_container();
        if inner.as_int().is_some() || inner.as_num().is_some() {
            return inner;
        }
    }
    v
}

/// [`numeric_through_cell`] for an operand pair, after the one check the
/// common case needs: two bare `Int`s (or any pair with no container) pass
/// through untouched, so an arithmetic op's own fast path pays one tag test.
// Cost: O(1).
#[inline]
pub(super) fn numeric_pair_through_cells(left: Value, right: Value) -> (Value, Value) {
    if !left.is_container_ref() && !right.is_container_ref() {
        return (left, right);
    }
    (numeric_through_cell(left), numeric_through_cell(right))
}

/// Whether the assignment metaop must seed this LHS with the operator's
/// zero-argument value. Mirrors rakudo's `nqp::isconcrete` test: type objects
/// (and `Nil`, which resets a container to its type object) are seeded; every
/// concrete value — including a `Failure` — is left alone.
pub(super) fn is_meta_assign_undefined(v: &Value) -> bool {
    match v.view() {
        ValueView::Package(_) | ValueView::Nil => true,
        ValueView::ContainerRef(cell) => is_meta_assign_undefined(&cell.lock().unwrap()),
        // An element a slice names before it exists (`%h<a b> X*= 5`).
        ValueView::HashEntryRef { .. } => is_meta_assign_undefined(&v.hash_entry_read()),
        _ => false,
    }
}

/// Replace an undefined `$x` with the zero-argument value of the operator in
/// `$x OP= $y`, or throw for the operators that have none. `identity` is `None`
/// wherever METAOP_ASSIGN semantics do not apply (a literal `$x = $x OP $y`, or
/// an operator with no identity of its own such as `~`), in which case the
/// value passes through untouched.
pub(super) fn seed_meta_assign_identity(
    value: Value,
    identity: Option<MetaAssignIdentity>,
) -> Result<Value, RuntimeError> {
    let Some(identity) = identity else {
        return Ok(value);
    };
    if !is_meta_assign_undefined(&value) {
        return Ok(value);
    }
    match identity {
        MetaAssignIdentity::Zero => Ok(Value::int(0)),
        MetaAssignIdentity::One => Ok(Value::int(1)),
        MetaAssignIdentity::EmptyStr => Ok(Value::str(String::new())),
        MetaAssignIdentity::NoZeroArgDiv => Err(RuntimeError::no_zero_arg_meaning("infix:</>")),
        MetaAssignIdentity::NoZeroArgMod => Err(RuntimeError::no_zero_arg_meaning("infix:<%>")),
        MetaAssignIdentity::TooFewPositionals => Err(RuntimeError::new(
            "Too few positionals passed; expected 2 arguments but got 0",
        )),
        MetaAssignIdentity::NoZeroArgGcd => Err(RuntimeError::no_zero_arg_meaning("infix:<gcd>")),
        MetaAssignIdentity::NoZeroArgLcm => Err(RuntimeError::no_zero_arg_meaning("infix:<lcm>")),
        MetaAssignIdentity::AllBits => Ok(Value::int(-1)),
        MetaAssignIdentity::NoZeroArgShiftLeft => {
            Err(RuntimeError::no_zero_arg_meaning("infix:«+<»"))
        }
        MetaAssignIdentity::NoZeroArgShiftRight => {
            Err(RuntimeError::no_zero_arg_meaning("infix:«+>»"))
        }
        MetaAssignIdentity::NoZeroArgDivisible => {
            Err(RuntimeError::no_zero_arg_meaning("infix:<%%>"))
        }
        MetaAssignIdentity::NoZeroArgRepeat => Err(RuntimeError::no_zero_arg_meaning("infix:<x>")),
        MetaAssignIdentity::EmptyMinmax => {
            crate::runtime::minmax_bounds::minmax_of(std::iter::empty())
        }
        MetaAssignIdentity::NegativeInfinity => Ok(Value::num(f64::NEG_INFINITY)),
        MetaAssignIdentity::PositiveInfinity => Ok(Value::num(f64::INFINITY)),
        MetaAssignIdentity::EmptySet => Ok(Value::set(Default::default())),
        MetaAssignIdentity::EmptyBag => Ok(Value::bag(Default::default())),
        MetaAssignIdentity::EmptyList => Ok(Value::array(Vec::new())),
    }
}

/// The `Failure` of an enum value that is text and no number
/// (`enum G (p => "q"); +p`).
// Cost: O(n), n = length of the text; O(1) for any other value.
pub(super) fn text_enum_failure(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Enum { .. } => crate::runtime::utils::str_numeric_operand_failure(value),
        _ => None,
    }
}

/// Bring an integer past 64 bits back to its lowest 64, as an `int`.
// Cost: O(1); O(n) for a number past 64 bits, n = its digits.
pub(super) fn keep_64_bits(value: &mut Value) {
    let ValueView::BigInt(big) = value.view() else {
        return;
    };
    let low = big.iter_u64_digits().next().unwrap_or(0) as i64;
    let low = if big.sign() == num_bigint::Sign::Minus {
        crate::runtime::nqp_native::neg_i(low)
    } else {
        low
    };
    *value = Value::int(low);
}

impl Interpreter {
    /// Execute a compiler-proven native integer `+`, `-`, `*`, `+<` or `**`. Native
    /// declarations use machine-width registers for arithmetic: signed values
    /// wrap as `i64`, unsigned values as `u64`; `int8`/`uint8` and the other
    /// narrow declarations are narrowed later by their destination store.
    /// The arithmetic itself is `runtime::nqp_native`'s, shared with
    /// `nqp::add_i` and friends, TRIR and the JIT (ADR-0118).
    pub(super) fn exec_native_int_arithmetic_op(
        &mut self,
        op: crate::opcode::CompoundBaseOp,
        unsigned: bool,
    ) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let op_name = match op {
            crate::opcode::CompoundBaseOp::Add => "infix:<+>",
            crate::opcode::CompoundBaseOp::Sub => "infix:<->",
            crate::opcode::CompoundBaseOp::Mul => "infix:<*>",
            crate::opcode::CompoundBaseOp::BitShiftLeft => "infix:<+<>",
            crate::opcode::CompoundBaseOp::Pow => "infix:<**>",
            _ => unreachable!("only native integer +, -, *, +< and ** are emitted"),
        };
        // Native candidates remain overridable by a user-declared infix. Put
        // the operands back and use the ordinary path so its junction and
        // dispatch semantics stay unchanged.
        if self.plain_infix_override(op_name) {
            self.stack.push(left);
            self.stack.push(right);
            match op {
                crate::opcode::CompoundBaseOp::Add => self.exec_add_op()?,
                crate::opcode::CompoundBaseOp::Sub => self.exec_sub_op()?,
                crate::opcode::CompoundBaseOp::Mul => self.exec_mul_op()?,
                crate::opcode::CompoundBaseOp::BitShiftLeft => self.exec_bit_shift_left_op()?,
                crate::opcode::CompoundBaseOp::Pow => self.exec_pow_op()?,
                _ => unreachable!(),
            }
            return Ok(());
        }

        use crate::runtime::nqp_native;
        let result = if unsigned {
            let left = match left.view() {
                ValueView::Int(value) => u64::try_from(value).ok(),
                ValueView::BigInt(value) => value.to_u64(),
                _ => None,
            };
            let right = match right.view() {
                ValueView::Int(value) => u64::try_from(value).ok(),
                ValueView::BigInt(value) => value.to_u64(),
                _ => None,
            };
            match (left, right) {
                (Some(left), Some(right)) => Some(Value::int(match op {
                    crate::opcode::CompoundBaseOp::Add => nqp_native::add_u(left, right),
                    crate::opcode::CompoundBaseOp::Sub => nqp_native::sub_u(left, right),
                    crate::opcode::CompoundBaseOp::Mul => nqp_native::mul_u(left, right),
                    crate::opcode::CompoundBaseOp::BitShiftLeft => {
                        nqp_native::shl_i(left as i64, right as i64)
                    }
                    _ => unreachable!(),
                })),
                _ => None,
            }
        } else {
            // A `uint` past the `int`s is taken by its bits (`$u ** 2`).
            let left_value = match left.view() {
                ValueView::Int(value) => Some(value),
                ValueView::BigInt(value) => value.to_u64().map(|bits| bits as i64),
                _ => None,
            };
            let right_value = match right.view() {
                ValueView::Int(value) => Some(value),
                ValueView::BigInt(value) => value.to_u64().map(|bits| bits as i64),
                _ => None,
            };
            match (left_value, right_value) {
                (Some(left), Some(right)) => Some(Value::int(match op {
                    crate::opcode::CompoundBaseOp::Add => nqp_native::add_i(left, right),
                    crate::opcode::CompoundBaseOp::Sub => nqp_native::sub_i(left, right),
                    crate::opcode::CompoundBaseOp::Mul => nqp_native::mul_i(left, right),
                    crate::opcode::CompoundBaseOp::BitShiftLeft => nqp_native::shl_i(left, right),
                    crate::opcode::CompoundBaseOp::Pow => nqp_native::pow_i(left, right),
                    _ => unreachable!(),
                })),
                _ => None,
            }
        };
        if let Some(result) = result {
            self.stack.push(result);
            return Ok(());
        }

        // A value changed shape between compilation and execution. Preserve
        // the ordinary arithmetic fallback rather than silently applying a
        // native conversion to an incompatible value.
        self.stack.push(left);
        self.stack.push(right);
        match op {
            crate::opcode::CompoundBaseOp::Add => self.exec_add_op()?,
            crate::opcode::CompoundBaseOp::Sub => self.exec_sub_op()?,
            crate::opcode::CompoundBaseOp::Mul => self.exec_mul_op()?,
            crate::opcode::CompoundBaseOp::BitShiftLeft => self.exec_bit_shift_left_op()?,
            crate::opcode::CompoundBaseOp::Pow => self.exec_pow_op()?,
            _ => unreachable!(),
        }
        Ok(())
    }

    /// Whether a user-declared `sub infix:<op>` is in scope for `canon`
    /// (e.g. `"infix:<+>"`). The set is empty in the overwhelming common
    /// case, keeping tight numeric loops free of any registry lookup.
    ///
    /// Returns false when the code *currently executing* was compiled from a
    /// module file rather than the main script: user infix ops are lexically
    /// scoped to their compilation unit and must not override operators inside
    /// an imported module (e.g. Test.rakumod's `$num_of_tests_run + 1`).
    ///
    /// The question is deliberately about the executing compilation unit, NOT
    /// about how the VM got there. A dynamic "are we anywhere inside a module
    /// call" depth counter answers a different question and gets the common
    /// callback case backwards: `Test.rakumod`'s `lives-ok { $a + $b }`
    /// invokes a block that was compiled in the *main script*, so the script's
    /// own `sub infix:<+>` must still apply inside it.
    //
    // Inlined: every arithmetic and comparison op asks, and with no
    // user-declared operator anywhere both tables are empty. The probes run
    // out of line only once one of them has an entry.
    #[inline]
    pub(crate) fn user_infix_override(&self, canon: &str) -> bool {
        if self.dispatch.lexical_operator_scopes.is_empty()
            && self.dispatch.user_declared_infix_ops.is_empty()
        {
            return false;
        }
        self.user_infix_override_probe(canon)
    }

    /// [`Self::user_infix_override`] for two plain core operands (numbers,
    /// strings, or a scalar container of one): whether a user candidate could
    /// take them. A program whose operators all need an instance of a user
    /// class (`Interpreter::note_infix_decl`) answers from one load.
    // Cost: O(1), as `user_infix_override`.
    #[inline]
    pub(crate) fn plain_infix_override(&self, canon: &str) -> bool {
        super::vm_jit::user_infix_declared() && self.user_infix_override(canon)
    }

    #[inline(never)]
    fn user_infix_override_probe(&self, canon: &str) -> bool {
        // Candidates a block-scoped `use` imported, for the op running here
        // (ADR-8751 stage 2).
        if self.lexical_operator_in_scope(canon) {
            return true;
        }
        if self.dispatch.user_declared_infix_ops.is_empty() {
            return false;
        }
        let Some(files) = self.dispatch.user_declared_infix_ops.get(canon) else {
            return false;
        };
        // Empty == provenance unknown (an export, or a declaration we could
        // not attribute to a unit): visible everywhere, as before.
        files.is_empty() || self.declaring_unit_is_in_scope(files)
    }

    /// Whether any of `files` (the compilation units that declared an
    /// operator) is the unit currently executing, or an ancestor of it through
    /// the `EVAL` chain — `EVAL` compiles in its caller's lexical scope, so an
    /// operator declared in the enclosing unit is in scope inside the EVAL,
    /// while one declared by the EVAL'd code is scoped to that EVAL unit.
    ///
    /// Only reached once a user-declared infix of this name exists, so the env
    /// lookup stays off ordinary arithmetic.
    ///
    /// `current_unit` is not switched by every method-dispatch path, so the
    /// executing frame's own declaring file is the second anchor (as in
    /// `prelude_visible_here`): a method of a module that imported the
    /// operator sees it however it was called (#9944).
    // Cost: O(e + r), e = EVAL nesting depth, r = inlined block frames on top
    // of the innermost routine frame; only when the operator is declared.
    fn declaring_unit_is_in_scope(&self, files: &HashSet<Symbol>) -> bool {
        self.unit_chain_contains(self.current_unit, files)
            || self.unit_chain_contains(self.executing_unit_sym(), files)
    }

    /// METAOP_ASSIGN identity substitution (`$x OP= $y` with an undefined `$x`).
    ///
    /// Rakudo applies the base infix to the operator's zero-argument value
    /// rather than to the type object the container holds, so `my Int $a;
    /// $a += 1` is `0 + 1` and `$a *= 5` is `1 * 5`. Only a *type object* (a
    /// non-concrete value) is substituted — a `Failure` is concrete and stays
    /// on the stack so the following operator throws it, matching rakudo.
    pub(super) fn exec_meta_assign_identity_op(
        &mut self,
        identity: MetaAssignIdentity,
    ) -> Result<(), RuntimeError> {
        let Some(top) = self.stack.last_mut() else {
            return Ok(());
        };
        // `$x ,= 4`: the list holds the container of `$x`, unless that is
        // still empty.
        if identity == MetaAssignIdentity::EmptyList {
            let held = top.as_varref().map_or(&*top, |(_, held, _)| held);
            if is_meta_assign_undefined(held) {
                *top = seed_meta_assign_identity(Value::NIL, Some(identity))?;
            }
            return Ok(());
        }
        // The current value of a `Proxy` target (an `is rw` method or sub
        // returning one: `$obj.attr ~= "x"`) is what its FETCH answers. Left on
        // the stack, the operator saw the Proxy itself, so a user candidate
        // for the fetched type never matched and `~` stringified "Proxy" (Red's
        // `*.name ~= "!"` over a column).
        let target = if top.is_container_ref() {
            top.deref_container()
        } else {
            top.clone()
        };
        if target.is_proxy_value() {
            let fetched = loan_env!(self, auto_fetch_proxy(&target))?;
            if let Some(slot) = self.stack.last_mut() {
                *slot = fetched;
            }
        }
        let Some(top) = self.stack.last() else {
            return Ok(());
        };
        if !is_meta_assign_undefined(top) {
            return Ok(());
        }
        *self.stack.last_mut().unwrap() = seed_meta_assign_identity(Value::NIL, Some(identity))?;
        Ok(())
    }

    /// Resolve `$*RAT-OVERFLOW` for a binary arithmetic op and relay the
    /// answer into `make_big_rat_arith` (`src/value/mod.rs`) for exactly the
    /// duration of the guarded call, via the `RatOverflowScope` RAII guard.
    /// `make_big_rat_arith` has no `Interpreter` access (it is `src/builtins/
    /// arith/`'s single shared implementation of the Rat-overflow decision,
    /// called from a dozen sites per ADR-0117/ADR-0118), so this is a scoped
    /// relay of a value already resolved against the caller's real dynamic
    /// scope here, not a new dynamic-scoping mechanism of its own.
    ///
    /// Skips the dynamic-var lookup entirely unless an operand is already
    /// Rat/BigRat -- an Int/Num/Str/FatRat op (FatRat never degrades, so
    /// `$*RAT-OVERFLOW` cannot apply to it) pays nothing extra.
    pub(super) fn rat_overflow_scope_for(
        &self,
        left: &Value,
        right: &Value,
    ) -> crate::value::RatOverflowScope {
        self.rat_overflow_scope_where(left, right, false)
    }

    /// [`Self::rat_overflow_scope_for`] for `/`, where two Ints can make the
    /// Rat themselves: `1 / 10 ** 1005` has a denominator past 64 bits, so
    /// under `$*RAT-OVERFLOW = FatRat` it is a FatRat, not a Num (#22466).
    /// Only a BigInt operand can do that (an i64 divisor bounds the reduced
    /// denominator), so a plain Int / Int still pays nothing extra.
    pub(super) fn rat_overflow_scope_for_div(
        &self,
        left: &Value,
        right: &Value,
    ) -> crate::value::RatOverflowScope {
        self.rat_overflow_scope_where(left, right, true)
    }

    fn rat_overflow_scope_where(
        &self,
        left: &Value,
        right: &Value,
        bigint_counts: bool,
    ) -> crate::value::RatOverflowScope {
        // An operation with a `Num` operand yields a `Num`, never a Rat that
        // could overflow, so `$*RAT-OVERFLOW` is not read for it.
        if matches!(left.view(), ValueView::Num(_)) || matches!(right.view(), ValueView::Num(_)) {
            return crate::value::RatOverflowScope::set(false);
        }
        let is_big_int = |v: &Value| bigint_counts && matches!(v.view(), ValueView::BigInt(_));
        fn is_plain_rat_family(v: &Value) -> bool {
            match v.view() {
                ValueView::Rat(..) => true,
                // `ValueView::BigRat` does not expose the FatRat flag (the
                // view mirrors `Value::BigRat`'s num/den fields only), so a
                // FatRat-flagged BigRat must be excluded via `is_bigfatrat`
                // directly -- FatRat never degrades, so `$*RAT-OVERFLOW`
                // cannot apply to it.
                ValueView::BigRat(..) => !v.is_bigfatrat(),
                _ => false,
            }
        }
        let prefers_fatrat = (is_plain_rat_family(left)
            || is_plain_rat_family(right)
            || is_big_int(left)
            || is_big_int(right))
            && self.get_dynamic_var("*RAT-OVERFLOW").is_ok_and(|v| {
                matches!(v.view(), ValueView::Package(sym) if sym == crate::symbol::wk::fat_rat())
            });
        crate::value::RatOverflowScope::set(prefers_fatrat)
    }

    pub(super) fn exec_add_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // A user-declared `infix:<+>` sub can override even native Int/Num
        // addition (roast S06-operator-overloading/infix.t), so the native
        // fast paths below must be skipped whenever one is in scope.
        let has_override = self.plain_infix_override("infix:<+>");
        // Fast path: Int + Int (most common case in numeric loops)
        if !has_override
            && let Some(a) = left.as_int()
            && let Some(b) = right.as_int()
            && let Some(result) = a.checked_add(b)
        {
            self.stack.push(Value::int(result));
            return Ok(());
        }
        // Fast path: Num + Num
        if !has_override
            && let Some(a) = left.as_num()
            && let Some(b) = right.as_num()
        {
            self.stack.push(Value::num(a + b));
            return Ok(());
        }
        // Fast path: Num + Int / Int + Num, in Num.
        if !has_override && let Some((a, b)) = mixed_num_int_pair(&left, &right) {
            self.stack.push(Value::num(a + b));
            return Ok(());
        }
        // Fast path: big-integer addition. Two `Int`/`BigInt` operands can be
        // neither a junction, a temporal value, a numeric type object nor a
        // numeric-looking string, so the junction/coercion wrapper below has
        // nothing to contribute for them, and its per-op cost is not small: on
        // the growing-Fibonacci loop of
        // `news/2026-09/bigint-arith-borrowed-operands.md` it was ~180M of the
        // 560M instructions this opcode spent over 100k iterations.
        if !has_override && let Some(result) = crate::builtins::arith::big_int_add(&left, &right) {
            self.stack.push(result);
            return Ok(());
        }
        // Fast path: a plain Rat/Int pair whose result fits an i64 Rat (#19312).
        // No junction, Range instance or bridge coercion applies to it, and
        // only a result that does not fit consults `$*RAT-OVERFLOW`, so the
        // overflow scope and the wrapper below have nothing to do for it.
        if !has_override
            && let Some(result) = crate::builtins::arith::plain_rat_small(
                &left,
                &right,
                crate::builtins::arith::RatOp::Add,
            )
        {
            self.stack.push(result);
            return Ok(());
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) is read through and the op retried, so it reaches the
        // fast paths above. Checked only here, after they missed, so a bare
        // numeric pair pays nothing for it.
        if !has_override && (left.is_container_ref() || right.is_container_ref()) {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                self.stack.push(l);
                self.stack.push(r);
                return self.exec_add_op();
            }
        }
        let _rat_overflow_scope = self.rat_overflow_scope_for(&left, &right);
        if !has_override && self.core_moment_pair(&left, &right) {
            self.stack.push(crate::builtins::arith_add(left, right)?);
            return Ok(());
        }
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(result) = vm.try_user_infix("infix:<+>", &l, &r)? {
                return Ok(result);
            }
            if let Some(result) = vm.range_instance_arithmetic("+", &l, &r)? {
                return Ok(result);
            }
            if crate::builtins::arith::is_temporal_operand(&l)
                || crate::builtins::arith::is_temporal_operand(&r)
            {
                return vm.temporal_add_sub("+", l, r);
            }
            let (l, r) = match vm.coerce_numeric_bridge_pair_strict("+", l, r)? {
                Ok(pair) => pair,
                Err(failure) => return Ok(failure),
            };
            crate::builtins::arith_add(l, r)
        })?;
        self.stack.push(result);
        Ok(())
    }

    /// `+` / `-` with a `Date`, `DateTime`, `Instant` or `Duration` operand,
    /// which has candidates of its own. The other operand is numified as any
    /// operand is: a string that is no number is a Failure, a type object
    /// warns or is refused.
    // Cost: as the other operand's numification.
    pub(crate) fn temporal_add_sub(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        use super::vm_dispatch_helpers::range_beside;
        use crate::builtins::arith::{beside_operand, is_temporal_operand};
        let (left, right) = (left.into_deref(), right.into_deref());
        let (left, right) = match (is_temporal_operand(&left), is_temporal_operand(&right)) {
            (true, false) => {
                // A `Date` moves by an Int only; a Range is no Int, though its
                // count is one.
                let count = range_beside(right.clone(), &left);
                let moment = left.clone();
                let left = beside_operand(left, &right);
                match self.numify_beside_moment(op, count, (&moment, true))? {
                    Ok(right) => (left, right),
                    Err(failure) => return Ok(failure),
                }
            }
            (false, true) => {
                let count = range_beside(left.clone(), &right);
                let moment = right.clone();
                let right = beside_operand(right, &left);
                match self.numify_beside_moment(op, count, (&moment, false))? {
                    Ok(left) => (left, right),
                    Err(failure) => return Ok(failure),
                }
            }
            _ => (left, right),
        };
        if op == "+" {
            crate::builtins::arith_add(left, right)
        } else {
            Ok(crate::builtins::arith_sub(left, right))
        }
    }

    /// The operand beside a temporal one as a number, or the Failure the
    /// operator answers.
    // Cost: as the operand's numification.
    fn numify_beside_moment(
        &mut self,
        op: &str,
        operand: Value,
        (moment, moment_is_left): (&Value, bool),
    ) -> Result<Result<Value, Value>, RuntimeError> {
        use crate::builtins::arith::{
            instance_datetime_parts, instance_instant_value, is_duration,
        };
        // The bridge takes a pair: an Int is left alone in it. Beside a `Date`
        // or a `DateTime`, which are no `Real`s, a type object is not refused
        // but read as its zero, as beside a string.
        let real = is_duration(moment) || instance_instant_value(moment).is_some();
        let is_date = super::vm_comparison_order_ops::is_date_value(moment);
        if is_date && operand.package_symbol() == Some(crate::sym!("Duration")) {
            return self.warn_uninitialized_numeric(operand, None).map(Ok);
        }
        let beside = if real {
            Value::int(0)
        } else {
            Value::str("0".to_string())
        };
        let pair = self.coerce_numeric_bridge_pair_strict(op, operand, beside)?;
        // The seconds of a `Duration`, an `Instant` or a `DateTime` are finite;
        // a number minus one of them is a plain number.
        if (real || instance_datetime_parts(moment).is_some())
            && (op == "+" || op == "-" && moment_is_left)
            && let Ok((operand, _)) = &pair
            && let ValueView::Num(number) = operand.view()
            && !number.is_finite()
        {
            return Err(RuntimeError::cannot_convert_number(number, "Int"));
        }
        Ok(pair.map(|(operand, _)| operand))
    }

    pub(super) fn exec_sub_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // A user `infix:<->` overrides the native fast paths, same as `+`.
        let has_override = self.plain_infix_override("infix:<->");
        // Fast path: Int - Int
        if !has_override
            && let Some(a) = left.as_int()
            && let Some(b) = right.as_int()
            && let Some(result) = a.checked_sub(b)
        {
            self.stack.push(Value::int(result));
            return Ok(());
        }
        // Fast path: Num - Num
        if !has_override
            && let Some(a) = left.as_num()
            && let Some(b) = right.as_num()
        {
            self.stack.push(Value::num(a - b));
            return Ok(());
        }
        // Fast path: Num - Int / Int - Num, in Num.
        if !has_override && let Some((a, b)) = mixed_num_int_pair(&left, &right) {
            self.stack.push(Value::num(a - b));
            return Ok(());
        }
        // Fast path: big-integer subtraction -- see the note in `exec_add_op`.
        if !has_override && let Some(result) = crate::builtins::arith::big_int_sub(&left, &right) {
            self.stack.push(result);
            return Ok(());
        }
        // Fast path: a plain Rat/Int pair whose result fits an i64 Rat (#19312).
        // No junction, Range instance or bridge coercion applies to it, and
        // only a result that does not fit consults `$*RAT-OVERFLOW`, so the
        // overflow scope and the wrapper below have nothing to do for it.
        if !has_override
            && let Some(result) = crate::builtins::arith::plain_rat_small(
                &left,
                &right,
                crate::builtins::arith::RatOp::Sub,
            )
        {
            self.stack.push(result);
            return Ok(());
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) is read through and the op retried, so it reaches the
        // fast paths above. Checked only here, after they missed, so a bare
        // numeric pair pays nothing for it.
        if !has_override && (left.is_container_ref() || right.is_container_ref()) {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                self.stack.push(l);
                self.stack.push(r);
                return self.exec_sub_op();
            }
        }
        let _rat_overflow_scope = self.rat_overflow_scope_for(&left, &right);
        if !has_override && self.core_moment_pair(&left, &right) {
            self.stack.push(crate::builtins::arith_sub(left, right));
            return Ok(());
        }
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(result) = vm.try_user_infix("infix:<->", &l, &r)? {
                return Ok(result);
            }
            if let Some(result) = vm.range_instance_arithmetic("-", &l, &r)? {
                return Ok(result);
            }
            if crate::builtins::arith::is_temporal_operand(&l)
                || crate::builtins::arith::is_temporal_operand(&r)
            {
                return vm.temporal_add_sub("-", l, r);
            }
            let (l, r) = match vm.coerce_numeric_bridge_pair_strict("-", l, r)? {
                Ok(pair) => pair,
                Err(failure) => return Ok(failure),
            };
            Ok(crate::builtins::arith_sub(l, r))
        })?;
        self.stack.push(result);
        Ok(())
    }
    pub(super) fn exec_mul_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // A user `infix:<*>` overrides the native fast paths, same as `+`.
        let has_override = self.plain_infix_override("infix:<*>");
        // Fast path: Int * Int
        if !has_override
            && let Some(a) = left.as_int()
            && let Some(b) = right.as_int()
            && let Some(result) = a.checked_mul(b)
        {
            self.stack.push(Value::int(result));
            return Ok(());
        }
        // Fast path: Num * Num
        if !has_override
            && let Some(a) = left.as_num()
            && let Some(b) = right.as_num()
        {
            self.stack.push(Value::num(a * b));
            return Ok(());
        }
        // Fast path: Num * Int / Int * Num, in Num.
        if !has_override && let Some((a, b)) = mixed_num_int_pair(&left, &right) {
            self.stack.push(Value::num(a * b));
            return Ok(());
        }
        // Fast path: big-integer multiplication -- see the note in `exec_add_op`.
        if !has_override && let Some(result) = crate::builtins::arith::big_int_mul(&left, &right) {
            self.stack.push(result);
            return Ok(());
        }
        // Fast path: a plain Rat/Int pair whose result fits an i64 Rat (#19312).
        // No junction, Range instance or bridge coercion applies to it, and
        // only a result that does not fit consults `$*RAT-OVERFLOW`, so the
        // overflow scope and the wrapper below have nothing to do for it.
        if !has_override
            && let Some(result) = crate::builtins::arith::plain_rat_small(
                &left,
                &right,
                crate::builtins::arith::RatOp::Mul,
            )
        {
            self.stack.push(result);
            return Ok(());
        }
        // A container operand holding a plain number (a parameter returned
        // bare, #17094) is read through and the op retried, so it reaches the
        // fast paths above. Checked only here, after they missed, so a bare
        // numeric pair pays nothing for it.
        if !has_override && (left.is_container_ref() || right.is_container_ref()) {
            let (l, r) = numeric_pair_through_cells(left.clone(), right.clone());
            if !l.is_container_ref() && !r.is_container_ref() {
                self.stack.push(l);
                self.stack.push(r);
                return self.exec_mul_op();
            }
        }
        let _rat_overflow_scope = self.rat_overflow_scope_for(&left, &right);
        // Fast path: Rat * Rat or Rat * Int. Neither operand is a junction, a
        // Range instance or a value the numeric bridge would coerce, so the
        // wrapper below has nothing to do for them (#10111).
        if !has_override && crate::builtins::arith::plain_rat_pair(&left, &right).is_some() {
            self.stack.push(crate::builtins::arith_mul(left, right));
            return Ok(());
        }
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(result) = vm.try_user_infix("infix:<*>", &l, &r)? {
                return Ok(result);
            }
            if let Some(result) = vm.range_instance_arithmetic("*", &l, &r)? {
                return Ok(result);
            }
            let (l, r) = match vm.coerce_numeric_bridge_pair_strict("*", l, r)? {
                Ok(pair) => pair,
                Err(failure) => return Ok(failure),
            };
            Ok(crate::builtins::arith_mul(l, r))
        })?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_div_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let has_override = self.plain_infix_override("infix:</>");
        // Fast path: a plain Rat/Int pair whose result fits an i64 Rat (#19312).
        // No junction, Range instance or bridge coercion applies to it, and
        // only a result that does not fit consults `$*RAT-OVERFLOW`, so the
        // overflow scope and the wrapper below have nothing to do for it.
        if !has_override
            && let Some(result) = crate::builtins::arith::plain_rat_small(
                &left,
                &right,
                crate::builtins::arith::RatOp::Div,
            )
        {
            self.stack.push(result);
            return Ok(());
        }
        // Fast path: Num / Num, Num / Int, Int / Num with a non-zero divisor,
        // in Num, as `*` has. A zero divisor keeps the general path, which
        // raises the divide-by-zero error.
        if !has_override {
            let pair = match (left.as_num(), right.as_num()) {
                (Some(a), Some(b)) => Some((a, b)),
                _ => mixed_num_int_pair(&left, &right),
            };
            if let Some((a, b)) = pair
                && b != 0.0
            {
                self.stack.push(Value::num(a / b));
                return Ok(());
            }
        }
        let _rat_overflow_scope = self.rat_overflow_scope_for_div(&left, &right);
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(result) = vm.try_user_infix("infix:</>", &l, &r)? {
                return Ok(result);
            }
            if let Some(result) = vm.range_instance_arithmetic("/", &l, &r)? {
                return Ok(result);
            }
            let (l, r) = match vm.coerce_numeric_bridge_pair_strict("/", l, r)? {
                Ok(pair) => pair,
                Err(failure) => return Ok(failure),
            };
            crate::builtins::arith_div(l, r)
        })?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_mod_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // Fast path: Int % non-zero Int, as `+`/`-` have. Neither operand can
        // be a junction, a temporal value or a string to coerce, so the
        // wrapper below had nothing to do for it but cost ~1.5k instructions
        // per op (#10111). A zero divisor keeps the general path, which
        // builds the divide-by-zero Failure.
        if let Some(a) = left.as_int()
            && let Some(b) = right.as_int()
            && b != 0
            && !self.plain_infix_override("infix:<%>")
        {
            self.stack
                .push(Value::int(crate::builtins::arith::int_mod_i64(a, b)));
            return Ok(());
        }
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            // `infix:<%>` is a `multi` like every other operator, so a user
            // candidate that out-narrows the core set takes the call — this was
            // the only arithmetic opcode that never consulted one, so
            // `multi infix:<%>(P $a, P $b)` was unreachable for `P.new % P.new`.
            if let Some(result) = vm.try_user_infix("infix:<%>", &l, &r)? {
                return Ok(result);
            }
            // `Duration % Real` is a `Duration`: numeric coercion strips the
            // wrapper down to a bare number.
            let duration = Some(l.deref_container()).filter(crate::builtins::arith::is_duration);
            let (l, r) = match vm.coerce_numeric_bridge_pair_strict("%", l, r)? {
                Ok(pair) => pair,
                Err(failure) => return Ok(failure),
            };
            match duration {
                Some(duration) => {
                    crate::builtins::arith_mod(duration, crate::runtime::coerce_to_numeric(r))
                }
                None => crate::builtins::arith_mod(l, r),
            }
        })?;
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_pow_op(&mut self) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        // A user `infix:<**>` overrides the native fast path, same as `+`.
        let has_override = self.plain_infix_override("infix:<**>");
        // Fast path: Int ** small non-negative Int
        if !has_override
            && let Some(base) = left.as_int()
            && let Some(exp) = right.as_int()
            && (0..=30).contains(&exp)
        {
            let mut result: i64 = 1;
            let mut overflow = false;
            for _ in 0..exp {
                if let Some(r) = result.checked_mul(base) {
                    result = r;
                } else {
                    overflow = true;
                    break;
                }
            }
            if !overflow {
                self.stack.push(Value::int(result));
                return Ok(());
            }
        }
        // A Num base with an Int or Num exponent needs no junction, coercion
        // or Rat-overflow scope: the shared routine answers it directly.
        if !has_override
            && left.as_num().is_some()
            && (right.as_int().is_some() || right.as_num().is_some())
        {
            self.stack.push(crate::builtins::arith_pow(left, right));
            return Ok(());
        }
        let _rat_overflow_scope = self.rat_overflow_scope_for(&left, &right);
        let result = self.eval_counting_with_junctions(left, right, |vm, l, r| {
            if let Some(result) = vm.try_user_infix("infix:<**>", &l, &r)? {
                return Ok(result);
            }
            let (l, r) = match vm.coerce_numeric_bridge_pair_strict("**", l, r)? {
                Ok(pair) => pair,
                Err(failure) => return Ok(failure),
            };
            Ok(crate::builtins::arith_pow(l, r))
        })?;
        self.stack.push(result);
        Ok(())
    }

    /// Bring the answer of the `Negate` at `ip` back into 64 bits when its
    /// operand was a native integer: `-$v` is `$v` for the smallest `int`.
    // Cost: O(1); O(log n) for an answer past 64 bits, n = the native
    // operations of the chunk.
    pub(super) fn wrap_native_negation(&mut self, code: &crate::opcode::CompiledCode, ip: usize) {
        let Some(top) = self.stack.last_mut() else {
            return;
        };
        if matches!(top.view(), ValueView::BigInt(_))
            && code.native_divisions.binary_search(&(ip as u32)).is_ok()
        {
            keep_64_bits(top);
        }
    }

    pub(super) fn exec_negate_op(&mut self) -> Result<(), RuntimeError> {
        if let Some(wrapped) = self.wrapped_builtin_operator("prefix:<->") {
            let operand = self.stack.pop().unwrap_or(Value::NIL);
            let answer = self.call_sub_value(wrapped, vec![operand])?;
            self.stack.push(answer);
            return Ok(());
        }
        let val = self.stack.pop().unwrap().hllize_operand().into_deref();
        let val = self.fetch_proxy_operand(val)?;
        crate::vm::vm_undefined_operands::refuse_lazy_operand(&val)?;
        let val = self.seq_operand_count(val)?;
        if let Some(threaded) = self.thread_prefix_over_junction(&val, Self::exec_negate_op)? {
            self.stack.push(threaded);
            return Ok(());
        }
        // Type objects: `Mu` has no `prefix:<->` candidate (hard error). A class
        // with a user `Numeric` method dispatches even on the bare type object,
        // then negates. Every other type object warns and resumes with its
        // negated per-type numeric *zero* (`-Int` → 0, `-Num` → -0e0,
        // `-Complex` → 0-0i), matching rakudo — the negate twin of prefix `+`.
        if val.is_nil() {
            let zero = self.numify_undefined_operand(val, "Numeric", None)?;
            self.stack.push(crate::builtins::arith_negate(zero)?);
            return Ok(());
        }
        self.refuse_prefix_outside_any("prefix:<->", &val)?;
        if let ValueView::Package(name) = val.view() {
            let cn = name.resolve();
            if let Some(err) =
                crate::vm::vm_type_object_concreteness::io_path_numeric_concreteness_error(&cn)
            {
                return Err(err);
            }
            if self.has_user_method(&cn, "Numeric") {
                let caller_code = self.current_code;
                let result = self.try_compiled_method_or_interpret(val.clone(), "Numeric", vec![]);
                self.reconcile_caller_after_internal_dispatch(caller_code);
                if let Ok(result) = result {
                    self.stack.push(crate::builtins::arith_negate(result)?);
                    return Ok(());
                }
            }
            let neg_zero =
                crate::builtins::arith_negate(Interpreter::type_object_numeric_zero(&cn))?;
            let resumed = self.numify_type_object(&cn, "Numeric", neg_zero)?;
            self.stack.push(resumed);
            return Ok(());
        }
        // A role mixed into a string (`-("2.5" but R)`) leaves its number alone.
        let val = match val.view() {
            ValueView::Mixin(inner, mixins)
                if inner.is_str_value()
                    && crate::value::types::computes_with_inner(inner, mixins)
                    && !self.types.mixin_composes_method(&val, "Numeric") =>
            {
                inner.as_ref().clone()
            }
            _ => val,
        };
        // For strings, first coerce to numeric (preserving Rat/Complex types and
        // producing X::Str::Numeric for invalid strings), then negate the result.
        if let Some(s) = val.as_str() {
            let trimmed = s.trim();
            if trimmed.is_empty() {
                self.stack.push(Value::int(0));
                return Ok(());
            }
            if let Some(numeric) = crate::runtime::str_numeric::parse_raku_str_to_numeric(trimmed) {
                self.stack.push(crate::builtins::arith_negate(numeric)?);
            } else {
                return Err(crate::builtins::methods_0arg::str_numeric_error(s));
            }
            return Ok(());
        }
        // A bare `Whatever`/`HyperWhatever` (a curried `WhateverCode` is built
        // at parse time and never reaches here as itself) or a bare
        // `Sub`/`Block`/`Method`/... has no `.Numeric` candidate at all
        // (#9791). Checked here rather than in the shared
        // `coerce_infix_operand_numeric` bridge (used by comparisons too,
        // which must keep treating such an operand as simply unequal — see
        // the note in `coerce_numeric_bridge_pair_strict`).
        crate::runtime::require_numeric_candidate(&val)?;
        if let Some(failure) = text_enum_failure(&val) {
            crate::vm::vm_var_ops::throw_if_failure(&failure)?;
        }
        if crate::builtins::arith::is_duration(&val) {
            self.stack.push(crate::builtins::arith_negate(val)?);
            return Ok(());
        }
        let val = crate::builtins::arith::datetime_as_num(val);
        let val = self.coerce_numeric_bridge_value(val)?;
        crate::vm::vm_var_ops::throw_if_failure(&val)?;
        self.stack.push(crate::builtins::arith_negate(val)?);
        Ok(())
    }

    /// The junction of `op` applied to each value of the junction `val`, or
    /// `None` for any other operand.
    // Cost: O(1) for no junction; else one run of `op` per value.
    fn thread_prefix_over_junction(
        &mut self,
        val: &Value,
        op: fn(&mut Self) -> Result<(), RuntimeError>,
    ) -> Result<Option<Value>, RuntimeError> {
        let held;
        let val = if val.is_container_ref() {
            held = val.deref_container();
            &held
        } else {
            val
        };
        let ValueView::Junction { kind, values } = val.view() else {
            return Ok(None);
        };
        let mut results = Vec::with_capacity(values.len());
        for value in values.iter() {
            self.stack.push(value.clone());
            op(self)?;
            results.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        Ok(Some(Value::junction(kind, results)))
    }

    pub(super) fn exec_int_bit_neg_op(&mut self) -> Result<(), RuntimeError> {
        let val = self.stack.pop().unwrap().into_deref();
        if let Some(i) = val.as_int() {
            self.stack.push(Value::int(!i));
            return Ok(());
        }
        let val = self.fetch_proxy_operand(val)?;
        let mut val = self.seq_operand_count(val)?;
        if let Some(threaded) = self.thread_prefix_over_junction(&val, Self::exec_int_bit_neg_op)? {
            self.stack.push(threaded);
            return Ok(());
        }
        if is_undefined_operand(&val) {
            if matches!(val.view(), ValueView::Package(name) if name == crate::sym!("Mu")) {
                return Err(routine_no_match("prefix:<+^>", &[val]));
            }
            val = self.numify_undefined_operand(val, "Numeric", None)?;
        }
        let parsed = super::vm_undefined_operands::imaginary_text(&val);
        if let ValueView::Complex(re, im) = parsed.as_ref().unwrap_or(&val).view()
            && im != 0.0
        {
            return Err(crate::builtins::methods_0arg::complex_not_real_error(
                re, im, "Int", &val,
            ));
        }
        crate::runtime::require_numeric_candidate(&val)?;
        let val = self.coerce_numeric_bridge_value(val)?;
        crate::vm::vm_var_ops::throw_if_failure(&val)?;
        throw_if_not_a_number(&val)?;
        let negated = crate::builtins::int_bitneg(&val);
        crate::vm::vm_var_ops::throw_if_failure(&negated)?;
        self.stack.push(negated);
        Ok(())
    }

    pub(super) fn exec_bool_bit_neg_op(&mut self) {
        let val = self.stack.pop().unwrap();
        self.stack.push(Value::truth(!val.truthy()));
    }

    pub(super) fn exec_str_bit_neg_op(&mut self) {
        let val = self.stack.pop().unwrap().into_deref();
        self.stack.push(Self::str_bit_neg(&val));
    }

    /// `~^`: the bytes of a Buf inverted; rakudo has it for nothing else.
    /// The op and the prefix's core candidate (`core_prefix_op`) share it.
    // Cost: O(n), n = bytes of the operand.
    pub(crate) fn str_bit_neg(val: &Value) -> Value {
        if Self::is_buf_value(val) {
            let mut negated = Self::extract_buf_raw_bytes(val);
            for byte in &mut negated {
                *byte = !*byte;
            }
            // Determine result type: if input is utf8, result is utf8; otherwise Buf
            let result_type = if let ValueView::Instance { class_name, .. } = val.view() {
                class_name.resolve()
            } else {
                "Buf".to_string()
            };
            crate::value::value_buf::make_buf_from_raw_bytes(Symbol::intern(&result_type), negated)
        } else {
            RuntimeError::nyi_failure("prefix:<~^>")
        }
    }
}
