use super::vm_closure_dispatch::{ClosureTopic, TopicArgSite};
use super::vm_undefined_operands::{is_undefined_operand, numifies_operands};
use super::*;
use crate::value::compare::may_hold_object;

impl Interpreter {
    /// Apply the LEAF of an infix operator to two values: everything below
    /// the structural meta-operator layers that
    /// [`Interpreter::eval_infix_shape`] has already peeled off.
    ///
    /// `op` arrives decoded, so the Unicode alias fold and the `[`/`R`/`Z`/
    /// hyper-delimiter strips this used to redo on every call (and therefore on
    /// every element of a `Z`/`X`/hyper, and every step of a fold) have already
    /// happened once.
    pub(super) fn eval_infix_leaf(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        // The string comparisons, `leg`, `before`/`after`, `===`/`!==` and
        // `min`/`max` run the very function their opcode runs
        // (`vm_operator_values.rs`), so `[before] 10, 9`, `(Any,) »eq« ("",)`
        // and `$a Zmin $b` agree with the plain infix (#9447). Those bodies
        // thread junctions themselves, so this comes before the generic
        // junction split below. A user `infix:<op>` candidate for an object
        // operand still wins first, as it does for the numeric family.
        let canonical = op.canonical();
        // A user `infix:<op>` runs for `Z`, `X`, hyper and reduction steps as
        // it does for the plain infix (#23247).
        if !(self.dispatch.lexical_operator_scopes.is_empty()
            && self.dispatch.user_declared_infix_ops.is_empty())
        {
            let infix = crate::compiled_operator::infix_names(canonical).infix;
            if let Some(v) = self.try_user_infix(infix.as_str(), left, right)? {
                return Ok(v);
            }
        }
        let threads = matches!(left.view(), ValueView::Junction { .. })
            || matches!(right.view(), ValueView::Junction { .. });
        // A short-circuit operator asks a junction one question and answers an
        // operand whole; it never threads (#25255).
        if threads && let Some(chosen) = self.short_circuit_choice(canonical, left, right)? {
            return Ok(chosen);
        }
        // Nor does the item a list repetition repeats.
        let threads =
            threads && !(canonical == "xx" && !matches!(right.view(), ValueView::Junction { .. }));
        if threads && matches!(canonical, "before" | "after") {
            return self.eval_infix_with_junctions(op, left.clone(), right.clone());
        }
        if Self::is_comparison_family_op(canonical) {
            if value_needs_stringy_bridge(left)
                || value_needs_stringy_bridge(right)
                || value_needs_numeric_bridge(left)
                || value_needs_numeric_bridge(right)
            {
                let infix_name = format!("infix:<{canonical}>");
                if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                    return Ok(v);
                }
            }
            if let Some(result) = self.comparison_family_values(canonical, left, right, false) {
                return result;
            }
        }
        // The set relations (`[⊆]`, `Z∈`, `»(elem)»`) have no entry in the
        // reduction tables: run the routine their infix calls run (#13794).
        if crate::runtime::is_set_relation_op(canonical) {
            return self.call_infix_routine(canonical, &[left.clone(), right.clone()]);
        }
        // Neither do the sequence operators (`1 X^... 3`, `1 R^... 3`).
        if Self::is_sequence_infix(canonical) {
            return self.call_infix_routine(
                Self::normalize_unicode_infix(canonical),
                &[left.clone(), right.clone()],
            );
        }
        // A smartmatch (`&infix:<~~>`, `[~~]`, `Z~~`) threads by its matcher's
        // rules and answers a `Bool`, not a junction of them (#23210). A regex
        // answers its `Match`, as the plain infix does.
        if canonical == "~~" {
            return self.match_element_value(left, right);
        }
        if canonical == "!~~" {
            return Ok(Value::truth(!self.try_match_element(left, right)?));
        }
        // Thread junctions through arithmetic/comparison reduction ops
        if threads {
            return self.eval_infix_with_junctions(op, left.clone(), right.clone());
        }
        // The Unicode operator aliases (∘→o, ×→*, ÷→/, −(U+2212)→-, ≤→<=,
        // ≥→>=, ≠→!=) were folded to their ASCII forms when the spelling was
        // decoded, so `[×]`, `»×»` and `Z×` all reach the tables below under
        // the same key a plain infix does.
        let normalized_op = op.canonical();
        // An operand's own `Str` needs the interpreter, too.
        if matches!(normalized_op, "~&" | "~|" | "~^") {
            return self.str_bitwise_values(normalized_op, left.clone(), right.clone());
        }
        // `=~=` needs $*TOLERANCE (self), so the static reduction table cannot
        // host it (and its `op=` catch-all would mis-strip it to `=~`).
        if normalized_op == "=~=" || normalized_op == "\u{2245}" {
            return self.approx_eq_values(left.clone(), right.clone());
        }
        // `eqv` is the same story: the static table can only offer the pure
        // `Value::eqv`, while the operator also owns the lazy-iterable rules,
        // `Proxy` element FETCH and the Seq reify/consume protocol (the source
        // of `X::Seq::Consumed`). `[eqv] $consumed1, $consumed2` and
        // `@a Zeqv @b` must behave exactly like `$a eqv $b`.
        if normalized_op == "eqv" {
            return self.eqv_values(left.clone(), right.clone());
        }
        // The numeric-comparison family needs the full interpreter for the
        // same reason `eqv` does above: the pure `apply_reduction_op` table
        // (and the narrower Instance/ContainerRef bridge a few lines below)
        // cannot reach an Inf-valued Rat/FatRat, exact BigInt equality,
        // SetHash/Set structural comparison, or a user subclass of Int the
        // way the real operator body (`num_eq_values` etc. in
        // `vm_comparison_ops.rs` / `vm_comparison_order_ops.rs`) does.
        // `[==] @list`, `@a Z== @b` and `@a >>==<< @b` must all agree with
        // the plain `$a == $b` operator.
        //
        // A user-defined `multi sub infix:<==>` on an object operand still
        // wins first, mirroring the `reduction_op_is_numeric` bridge below —
        // `num_eq_values` et al. know nothing about user-declared candidates.
        if matches!(normalized_op, "==" | "!=" | "<" | ">" | "<=" | ">=" | "<=>") {
            if value_needs_numeric_bridge(left) || value_needs_numeric_bridge(right) {
                let infix_name = format!("infix:<{}>", normalized_op);
                if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                    return Ok(v);
                }
            }
            return match normalized_op {
                "==" => self.num_eq_values(left.clone(), right.clone()),
                "!=" => self.num_ne_values(left.clone(), right.clone()),
                "<" => self.num_lt_values(left.clone(), right.clone()),
                ">" => self.num_gt_values(left.clone(), right.clone()),
                "<=" => self.num_le_values(left.clone(), right.clone()),
                ">=" => self.num_ge_values(left.clone(), right.clone()),
                "<=>" => self.spaceship_values(left.clone(), right.clone()),
                _ => unreachable!(),
            };
        }
        // `Pair.new` decontainerizes its key: a Proxy key (`@proxies Z=> @v`)
        // is FETCHed to the value it answers, as the plain `=>` infix does.
        if normalized_op == "=>" {
            let key = self.pair_key_fetching_proxy(left.clone())?;
            return Ok(Value::value_pair(key, right.clone()));
        }
        // `cmp` warns about undefined operands and asks objects for their
        // strings, which the static table cannot.
        if normalized_op == "cmp" {
            if let Some(value) = self.try_user_infix("infix:<cmp>", left, right)? {
                return Ok(value);
            }
            let operand = |v: &Value| v.unwrap_varref().deref_container().deitemize_element();
            return self.cmp_value(operand(left), operand(right));
        }
        // Range operators are legal metaop bases (`(1,2) Z.. (5,6)`,
        // `(1,2) X..^ (5,6)`) but are not reductions — they build a Range
        // value rather than fold two operands, so they cannot live in the
        // static `apply_reduction_op` table.
        if matches!(normalized_op, ".." | "..^" | "^.." | "^..^") {
            return self.build_range_value_for_op(normalized_op, left.clone(), right.clone());
        }
        // Container identity (`=:=`/`!=:=`) between scalar-variable operands
        // needs `self` to resolve binding roots: `($a,$b) X=:= ($c,$d)` compiles
        // its operand lists ref-preserving (`WrapVarRef`), so the elements are
        // `VarRef`s carrying the source variable name. Two variables are the same
        // container only when they share a binding root (`$c := $b`); distinct
        // `my` scalars are distinct containers. Non-variable operands fall through
        // to the static value-identity path below.
        if (normalized_op == "=:=" || normalized_op == "!=:=")
            && let (Some((ln, _, _)), Some((rn, _, _))) = (left.as_varref(), right.as_varref())
        {
            let same = self.resolve_alias_root(ln.as_str()) == self.resolve_alias_root(rn.as_str());
            let result = if normalized_op == "=:=" { same } else { !same };
            return Ok(Value::truth(result));
        }
        // With List container aliasing the operand lists of `($a,$b) X=:= ($c,$d)`
        // hold shared `ContainerRef` cells (`WrapVarRef` boxes each scalar's
        // slot), so the elements arrive as cells rather than `VarRef`s. Two cells
        // are the same container only when they are the same allocation (a `:=`
        // bind shares the cell); a cell is never identical to a plain value. This
        // mirrors `capture_elem_identical` and must NOT go through
        // `values_identical` (which derefs the cell — that is `===` value
        // identity, where two uninitialized `Any` scalars would wrongly match).
        if normalized_op == "=:=" || normalized_op == "!=:=" {
            let cell_result = match (left.view(), right.view()) {
                (ValueView::ContainerRef(_), ValueView::ContainerRef(_)) => {
                    Some(Self::operands_are_one_container(left, right))
                }
                // A RakuAST node is an immutable reference object: a `my sub f is
                // raw { $*CU }` hands back the dynamic variable's cell, which is
                // the node itself, so the cell and the plain node are one thing
                // (CompUnit::Util's `scope =:= $*CU`).
                (ValueView::ContainerRef(cell), ValueView::RakuAst(node))
                | (ValueView::RakuAst(node), ValueView::ContainerRef(cell)) => Some(
                    matches!(cell.load().view(), ValueView::RakuAst(held) if std::ptr::eq(held, node) || *held == *node),
                ),
                (ValueView::ContainerRef(_), _) | (_, ValueView::ContainerRef(_)) => Some(false),
                _ => None,
            };
            if let Some(same) = cell_result {
                let result = if normalized_op == "=:=" { same } else { !same };
                return Ok(Value::truth(result));
            }
        }
        // `apply_reduction_op` is a pure function of two `Value`s, so it cannot
        // dispatch a user `Numeric`/`Bridge` method: an `Instance` operand (a
        // `Match` included) fell through its `to_num`/type-match arms to the
        // `0` default. That is why `[+] @objects` was `0` while `$a + $b`,
        // `.reduce(&infix:<+>)` and `.reduce({$^a + $^b})` all gave the right
        // answer — those three route through the operand bridge first. Give
        // the same two-step dispatch (user `infix:<op>` candidate, then the
        // numeric bridge) first refusal here for the genuinely-numeric
        // operators, mirroring how Junction operands are handled just above.
        //
        // A `ContainerRef` is in the same boat and for the same reason as
        // `coerce_numeric_bridge_value`'s decont: an aliased cell numified to
        // `0` rather than reading through to the value it holds.
        // An undefined operand warns, or is refused, exactly as in `$a + $b`.
        if numifies_operands(normalized_op)
            && (left.with_deref(is_undefined_operand) || right.with_deref(is_undefined_operand))
        {
            let (left, right) = (&left.deref_container(), &right.deref_container());
            // Taken first: a user's candidate runs operators of its own.
            let names = self.io.element_operand_names.take();
            let infix_name = format!("infix:<{normalized_op}>");
            if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                return Ok(v);
            }
            let (l, r) = self.numify_undefined_operands(
                normalized_op,
                left.clone(),
                right.clone(),
                names.map_or([None, None], |names| *names),
            )?;
            if let Some(failure) = crate::runtime::utils::operand_pair_failure(&l, &r) {
                return Ok(failure);
            }
            let (l, r) = self.coerce_numeric_bridge_pair(l, r)?;
            return Interpreter::apply_reduction_op(normalized_op, &l, &r);
        }
        // An object is ordered by its own `Str` or `Bridge`; of two equal
        // values the first one of a list is the answer.
        if matches!(normalized_op, "min" | "max" | "minmax")
            && (may_hold_object(left) || may_hold_object(right))
        {
            return match normalized_op {
                "minmax" => self.minmax_of([left, right].into_iter()),
                _ => self.min_max_values(normalized_op == "min", true, left.clone(), right.clone()),
            };
        }
        let is_arithmetic = matches!(normalized_op, "+" | "-" | "*" | "/" | "%" | "**");
        let needs_check =
            |v: &Value| value_needs_numeric_bridge(v) || is_arithmetic && may_have_no_number(v);
        if Interpreter::reduction_op_is_numeric(normalized_op)
            && (needs_check(left) || needs_check(right))
        {
            let infix_name = format!("infix:<{}>", normalized_op);
            if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                return Ok(v);
            }
            // `Date`/`Instant` operands have their own `+` and `-` candidates.
            if matches!(normalized_op, "+" | "-")
                && (crate::builtins::arith::is_temporal_operand(left)
                    || crate::builtins::arith::is_temporal_operand(right))
            {
                return self.temporal_add_sub(normalized_op, left.clone(), right.clone());
            }
            if is_arithmetic {
                return match self.coerce_numeric_bridge_pair_strict(
                    normalized_op,
                    left.clone(),
                    right.clone(),
                )? {
                    Ok((l, r)) => Interpreter::apply_reduction_op(normalized_op, &l, &r),
                    Err(failure) => Ok(failure),
                };
            }
            if let Some(failure) = crate::runtime::utils::operand_pair_failure(left, right) {
                return Ok(failure);
            }
            let (l, r) = self.coerce_numeric_bridge_pair(left.clone(), right.clone())?;
            return Interpreter::apply_reduction_op(normalized_op, &l, &r);
        }
        // Same gap, string side: the table's string arms only know `.gist`, so
        // `[~] @objects` rendered `Foo()Foo()` and `[lt]` compared those
        // renderings, while the plain `$a ~ $b` / `$a lt $b` operators dispatch
        // the operand's user `Stringy`/`Str` through `coerce_stringy_operand`.
        // As above, a user `infix:<op>` candidate wins over the coercion.
        if Interpreter::reduction_op_is_stringy(normalized_op)
            && (value_needs_stringy_bridge(left) || value_needs_stringy_bridge(right))
        {
            let infix_name = format!("infix:<{}>", normalized_op);
            if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                return Ok(v);
            }
            // An internal redispatch with no surrounding CallMethod op: drain
            // any captured-outer writeback the user stringifier recorded into
            // the caller's slot, exactly as `exec_concat_op` does.
            let caller_code = self.current_code;
            let (l, r) = if normalized_op == "~" {
                (
                    self.concat_operand(left.clone()),
                    self.concat_operand(right.clone()),
                )
            } else {
                (
                    self.coerce_stringy_operand(left.clone()),
                    self.coerce_stringy_operand(right.clone()),
                )
            };
            self.reconcile_caller_after_internal_dispatch(caller_code);
            return Interpreter::apply_reduction_op(normalized_op, &l?, &r?);
        }
        // Same gap, `x`: the table's `x` arm stringifies its LEFT operand only —
        // the right operand is a repeat COUNT and must stay numeric, so unlike
        // the symmetric string ops above it must NOT be coerced. Mirrors
        // `exec_string_repeat_op` / `call_repeat_infix`.
        if normalized_op == "x" && value_needs_stringy_bridge(left) {
            let infix_name = "infix:<x>";
            if let Some(v) = self.try_user_infix(infix_name, left, right)? {
                return Ok(v);
            }
            let caller_code = self.current_code;
            let l = self.coerce_stringy_operand(left.clone())?;
            self.reconcile_caller_after_internal_dispatch(caller_code);
            return Interpreter::apply_reduction_op(normalized_op, &l, right);
        }
        // Function composition (`o`/`∘`) builds a fresh Callable per pair
        // rather than folding two `Value`s through a static table entry, and
        // needs `self` to resolve the composed sub's parameter signature
        // (`compose_callables`) -- the same reason `eqv`/`=~=`/the numeric
        // comparisons above are special-cased instead of living in
        // `apply_reduction_op`, which is a pure function of two `Value`s.
        // Plain `infix:<o>` never reaches this leaf at all (it compiles
        // straight to `OpCode::FunctionCompose`); only a `Z`/`X`/hyper/
        // reduction meta-op routes a composition through here, and without
        // this arm it fell to `apply_reduction_op`'s catch-all
        // "Unsupported reduction operator" error (#9050).
        if normalized_op == "o" {
            return self.compose_operands(left.clone(), right.clone());
        }
        // `»but«` makes its mixins as the plain operator does.
        if normalized_op == "but" {
            self.stack.push(left.clone());
            self.stack.push(right.clone());
            let fragment = CompiledCode::default();
            self.exec_but_mixin_op(&fragment, false)?;
            return Ok(self.stack.pop().unwrap_or(Value::NIL));
        }
        // The collations read `$*COLLATION` and the operands' own `Str`.
        if matches!(normalized_op, "unicmp" | "coll") {
            let mark = self.stack.len();
            self.stack.push(left.clone());
            self.stack.push(right.clone());
            let result = match normalized_op {
                "coll" => self.exec_coll_op(),
                _ => self.exec_unicmp_op(),
            };
            let order = result.map(|()| self.stack.pop().unwrap_or(Value::NIL));
            self.stack.truncate(mark);
            return order;
        }
        // `NaN`, a Complex or an undefined value is refused as by the plain
        // operator.
        if left.as_int().is_none() || right.as_int().is_none() {
            match normalized_op {
                "%%" => return self.divisible_by_values(left.clone(), right.clone()),
                "+&" | "+|" | "+^" | "+<" | "+>" | "gcd" | "lcm" | "div" | "mod" => {
                    let (left, right) =
                        self.defined_integer_operands(normalized_op, left.clone(), right.clone())?;
                    return Interpreter::apply_reduction_op(normalized_op, &left, &right);
                }
                _ => {}
            }
        }
        self.run_lazy_set_operands(normalized_op, left, right)?;
        // Set operators have native reduction implementations, but an imported
        // module may provide a more specific overload (for example, a range
        // union/intersection that must preserve ranges instead of expanding
        // them into individual set elements). Give that candidate the same
        // dispatch opportunity as the ordinary binary set-op opcodes.
        if matches!(normalized_op, "(|)" | "∪" | "(&)" | "∩") {
            let infix_name = format!("infix:<{normalized_op}>");
            if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                return Ok(v);
            }
        }
        // The arithmetic operators evaluate to a lazy X::Str::Numeric Failure
        // on a non-numeric Str operand, like their opcodes
        // (`coerce_numeric_bridge_pair_strict`): `[+] "a", 1` and
        // `("a",) »+« (1,)` are Failures in rakudo, not the 0-coerced answer.
        // (The integer operators `+|`/`gcd`/... carry the same check in their
        // `builtins::arith` primitive, which the table below calls.)
        if matches!(normalized_op, "+" | "-" | "*" | "/" | "%" | "**")
            && let Some(failure) = crate::runtime::utils::operand_pair_failure(left, right)
        {
            return Ok(failure);
        }
        // A `Seq` operand is its element count, which a `.map` that has not
        // run yet does not know (`[+] 1, @a.map(...)`).
        if Interpreter::reduction_op_is_numeric(normalized_op) {
            self.reify_map_grep_seq(left)?;
            self.reify_map_grep_seq(right)?;
        }
        // A reduction or meta-op reaches the pure arithmetic table without
        // passing through the plain infix opcode's strict operand bridge.
        // Values without a Numeric candidate (Pair, Code and Whatever) must fail
        // here too, after a user infix candidate has had a chance to accept
        // them. Otherwise their fallback numeric conversion silently gives 0.
        if Interpreter::reduction_op_is_numeric(normalized_op)
            && let Err(err) = self.require_infix_operands(normalized_op, left, right)
        {
            let infix_name = format!("infix:<{normalized_op}>");
            if let Some(value) = self.try_user_infix(&infix_name, left, right)? {
                return Ok(value);
            }
            return Err(err);
        }
        match Interpreter::apply_reduction_op(normalized_op, left, right) {
            Ok(v) => Ok(v),
            Err(err) if err.message.starts_with("Unsupported reduction operator:") => {
                let args = vec![left.clone(), right.clone()];
                if let Some(name) = normalized_op.strip_prefix('&') {
                    let callable = loan_env!(self, resolve_code_var(name));
                    if matches!(
                        callable.view(),
                        ValueView::Sub(_)
                            | ValueView::WeakSub(_)
                            | ValueView::Routine { .. }
                            | ValueView::Instance { .. }
                    ) {
                        return self.vm_call_on_value(callable, args, None);
                    }
                } else {
                    let infix_name = format!("infix:<{}>", normalized_op);
                    if let Some(v) = self.try_user_infix(&infix_name, left, right)? {
                        return Ok(v);
                    }
                    if let Some(callable) = self.env().get(&format!("&{}", infix_name)).cloned() {
                        return self.vm_call_on_value(callable, args, None);
                    }
                    // An operator a `use` imported is bound in the unit's
                    // import set, not in the env.
                    if let Some(callable) = self.active_lexical_import_value(&infix_name) {
                        return self.vm_call_on_value(callable, args, None);
                    }
                    if let Some(callable) = self.env().get(&format!("&{}", normalized_op)).cloned()
                    {
                        return self.vm_call_on_value(callable, args, None);
                    }
                }
                Err(err)
            }
            Err(err) => Err(err),
        }
    }

    /// Coerce an Instance operand to a numeric value via its `Numeric`/`Bridge`
    /// method. Delegates to the single authoritative implementation on the
    /// interpreter (`Interpreter::coerce_infix_operand_numeric`) so the
    /// Instance->numeric bridge logic is not duplicated between the Interpreter and the
    /// interpreter. Non-Instance values (the hot Int/Num/Rat path) return early
    /// inside the helper without any method dispatch.
    pub(crate) fn coerce_numeric_bridge_value(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // A container operand is transparent to arithmetic and comparison: a
        // `ContainerRef` reaching here is an aliased cell (a Pair value that
        // captured its source variable, an `is raw` binding, a promoted element)
        // and must be read through, not coerced as an opaque object — which
        // numified to 0 and made every comparison against it wrong
        // (`(1 => $x).value <= 1` was True for `$x = 5e0`).
        let value = value.into_deref();
        // A plain gather numifies to its element count (ADR-11678).
        self.reify_gather_seq(&value)?;
        // A `.map`/`.grep` that has not run yet numifies to its element count too.
        self.reify_map_grep_seq(&value)?;
        // Slice F (compiled-method redispatch coherence): a user `Numeric`/`Bridge`
        // method run by this internal coercion can mutate a captured-outer caller
        // lexical (`my $c; method Numeric { $c++; ... }`). `call_compiled_method`
        // records that write into `pending_rw_writeback_sources`, but — unlike an
        // explicit `$obj.Numeric` call op — this internal redispatch has no
        // surrounding op to drain it, so the caller's local slot stays stale.
        // Capture the caller frame's code before the dispatch (which clobbers
        // `current_code`) and reconcile after, mirroring `say`/`note`'s `.gist`
        // closure handling. No-op when the coercion ran no user method (pending
        // list stays empty).
        let caller_code = self.current_code;
        let r = loan_env!(self, coerce_infix_operand_numeric(value));
        self.reconcile_caller_after_internal_dispatch(caller_code);
        r
    }

    pub(super) fn coerce_numeric_bridge_pair(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        // Rakudo's generic candidate for two `Real`s is
        // `multi sub infix:<+>(Real \a, Real \b) { a.Bridge + b.Bridge }`, and
        // every built-in numeric type's `Bridge` is `self.Num` (only `Num`
        // itself returns self). So as soon as ONE operand is a user object
        // doing `Real`, the OTHER operand is numified through `.Num` too, and
        // the result is a `Num` unless both sides bridge to something exact:
        // `T + T` (two `Bridge`s returning `Rat`) stays an exact `Rat`, but
        // `Rat + T` is a `Num`. Deciding this per-operand — as the plain
        // `coerce_numeric_bridge_value` does — kept `Rat + T` exact and made
        // the doc's `Temperature` sum an exact `Rat` where rakudo prints a
        // `Num`. A non-`Real` object with a user `Numeric` method is NOT part
        // of this rule: it is numified by `.Numeric` and leaves the other
        // operand alone (`F.new + 1/4` is an exact `Rat` in rakudo too).
        if let Some(pair) = self.pair_of_own_bridges(&left, &right)? {
            return Ok(pair);
        }
        let left_real = self.is_real_role_object(&left);
        let right_real = self.is_real_role_object(&right);
        let bridge_pair = left_real || right_real;
        let l = self.coerce_numeric_bridge_value(left)?;
        let r = self.coerce_numeric_bridge_value(right)?;
        if !bridge_pair {
            return Ok((l, r));
        }
        Ok((
            if left_real {
                l
            } else {
                bridge_builtin_numeric(l)
            },
            if right_real {
                r
            } else {
                bridge_builtin_numeric(r)
            },
        ))
    }

    /// The operands of `left OP right` when one is an object of a subclass of
    /// `Int`, `Num` or a rational with a `Bridge` of its own. Two numbers of
    /// one kind have a candidate that reads them as they are; any other two
    /// take the `(Real, Real)` one, which calls `Bridge` on both.
    // Cost: O(m), m = the MRO of an operand's class, plus the `Bridge` calls;
    // O(1) without an object.
    fn pair_of_own_bridges(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Option<(Value, Value)>, RuntimeError> {
        if !self.has_own_bridge(left) && !self.has_own_bridge(right) {
            return Ok(None);
        }
        match (real_kind(left), real_kind(right)) {
            (Some(left), Some(right)) if !left.shares_a_candidate(right) => {}
            _ => return Ok(None),
        }
        Ok(Some((self.bridged(left)?, self.bridged(right)?)))
    }

    /// Whether `value` is an object of a numeric subclass that overrides
    /// `Bridge`.
    // Cost: O(m), m = the MRO of its class; O(1) for anything but an object.
    fn has_own_bridge(&mut self, value: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return false;
        };
        crate::builtins::native_base::numeric_subclass_payload(value).is_some()
            && self.has_user_method(class_name.as_str(), "Bridge")
    }

    // Cost: that of the `Bridge` method; O(1) for a built-in number.
    fn bridged(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        if !self.has_own_bridge(value) {
            let number = self.coerce_numeric_bridge_value(value.clone())?;
            return Ok(bridge_builtin_numeric(number));
        }
        let caller_code = self.current_code;
        let result = self.try_compiled_method_or_interpret(value.clone(), "Bridge", vec![]);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        result
    }

    /// Ordering operators also accept a concrete object's user-defined `Real`
    /// method even when the class does not compose the `Real` role. This is the
    /// coercion path used by Rakudo's `(Real, Real)` comparison candidates;
    /// arithmetic and equality deliberately keep using the stricter
    /// `Numeric`/`Bridge` bridge above.
    pub(super) fn coerce_ordering_real_methods_pair(
        &mut self,
        left: Value,
        right: Value,
    ) -> Result<(Value, Value), RuntimeError> {
        let left = self.coerce_ordering_real_method(left)?;
        let right = self.coerce_ordering_real_method(right)?;
        self.coerce_numeric_bridge_pair(left, right)
    }

    fn coerce_ordering_real_method(&mut self, value: Value) -> Result<Value, RuntimeError> {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return Ok(value);
        };
        let class_name = class_name.resolve();
        self.require_instance_number(&value, "Real")?;
        if self.type_matches_value("Real", &value) || !self.has_user_method(&class_name, "Real") {
            return Ok(value);
        }
        let caller_code = self.current_code;
        let result = self.try_compiled_method_or_interpret(value, "Real", vec![]);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        result
    }

    /// A user-defined object that does the `Real` role — the operand that makes
    /// rakudo pick the generic `(Real, Real)` infix candidate over a built-in
    /// numeric one. Deliberately restricted to `Instance` values: the built-in
    /// numeric `Value` variants are handled by their own candidates, and so is
    /// an `Int` subclass instance, which takes the `Int` candidates.
    // Cost: O(1) for an instance of a built-in class (a catalog lookup);
    // otherwise `type_matches_value`'s.
    pub(crate) fn is_real_role_object(&mut self, value: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = value.view() else {
            return false;
        };
        // An instance of a built-in class (`Date`, `Duration`) does `Real`
        // exactly when its catalog entry says so: answer that without the
        // full type check, which re-ran on every operator call. Only while
        // the program declares neither name itself.
        let class = class_name.as_str();
        if !self.types.user_declared_classes.contains(class)
            && !self.types.user_declared_classes.contains("Real")
            && crate::builtin_types::catalog::builtin_type_info(class).is_some()
        {
            return crate::builtin_types::ancestry::builtin_type_is_a(class, "Real");
        }
        crate::builtins::native_base::numeric_subclass_payload(value).is_none()
            && !Self::is_buf_value(value)
            && value.match_str_value().is_none()
            && self.type_matches_value("Real", value)
    }

    /// Like [`Self::coerce_numeric_bridge_pair`], but a non-numeric string
    /// operand makes the whole operation evaluate to a lazy `Failure` wrapping
    /// X::Str::Numeric, returned as the inner `Err`. Used by the arithmetic
    /// operators (`+ - * / % **`, `×`, `÷`): rakudo's `"a" / "b"` is a Failure
    /// that only throws once it is sunk or used, so a module whose mainline
    /// merely *stores* such a value (WWW::HorizonsEphemerisSystem's
    /// `'AngularDegrees' / 'Seconds'`) must still load. The left operand is
    /// checked first, matching the Failure rakudo reports for `"a" + "b"`.
    /// The generic comparators (`cmp`, `before`/`after`) use the plain bridge
    /// so they keep comparing strings as strings.
    pub(super) fn coerce_numeric_bridge_pair_strict(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<Result<(Value, Value), Value>, RuntimeError> {
        // An operand still in a container (the one an `is raw` / `is rw`
        // routine returns) is its value here, as a variable's is: a
        // non-numeric string in it fails instead of reading as 0 (#20497).
        let left = if left.is_container_ref() {
            left.deref_container()
        } else {
            left
        };
        let right = if right.is_container_ref() {
            right.deref_container()
        } else {
            right
        };
        self.refuse_outside_any(op, &left, &right)?;
        // A bare concrete-numeric type object has no infix candidate in rakudo,
        // for the arithmetic ops just as for the comparisons: `Int + 1` throws
        // X::Numeric::Uninitialized. The assignment metaop (`my Int $a; $a += 1`)
        // never reaches here with an undefined LHS — `OpCode::MetaAssignIdentity`
        // has already substituted the operator's zero-argument value.
        // A bare `Whatever`/`HyperWhatever` (not curried into a WhateverCode,
        // which is built at parse time) or a bare `Sub`/`Block`/`Method`/...
        // has no `.Numeric` candidate at all (#9791). Scoped to this strict
        // (arithmetic) bridge, NOT the plain `coerce_numeric_bridge_pair`
        // comparisons also share: a chained comparison's desugaring can reuse
        // a SmartMatch-autoprimed compound Whatever operand as a later link's
        // shared value (`t/lang/operators/chained-compare-ast-node.t`'s
        // `"foo" ~~ *.chars == 3`), and that later `==` must keep its existing
        // (pre-#9791, out of this ticket's scope) type-mismatch-is-unequal
        // fallback rather than erroring on the still-uninvoked WhateverCode.
        self.require_infix_operands(op, &left, &right)?;
        self.check_numeric_operand_pair(&left, &right, "Numeric")?;
        if op == "%" {
            super::vm_undefined_operands::refuse_imaginary(&left)?;
        }
        if let Some(failure) = self.left_first_pair_failure(&left, &right, "Numeric")? {
            return Ok(Err(failure));
        }
        // Only a `Real` moves the ends of a Range: beside anything else it is
        // its count (`(1..4) + (1, 2, 3)` is 7).
        // Two Ranges are two counts (`(1..3) + (1..2)` is 5).
        let (left, right) = if left.descalarize().is_range() && right.descalarize().is_range() {
            (
                Interpreter::range_as_number(left.descalarize()),
                Interpreter::range_as_number(right.descalarize()),
            )
        } else {
            let left = range_beside(left, &right);
            let right = range_beside(right, &left);
            (left, right)
        };
        // Any other type object (`Any`, `Str`, `Complex`, ...) warns and
        // numifies to its zero (#9359).
        let left = self.warn_uninitialized_numeric_operand(left, 0)?;
        let right = self.warn_uninitialized_numeric_operand(right, 1)?;
        let left = crate::builtins::arith::datetime_as_num(left);
        let right = crate::builtins::arith::datetime_as_num(right);
        let (left, right) = self.coerce_numeric_bridge_pair(left, right)?;
        Ok(
            match crate::vm::vm_comparison_ops::failure_operand(&left, &right) {
                Some(failure) => Err(failure),
                None => Ok((left, right)),
            },
        )
    }

    /// Evaluate truthiness of a value, including dispatch to user-defined Bool methods.
    /// For Package (type objects) and Instance values, checks if the class defines
    /// a custom Bool method and calls it. Falls back to Value::truthy() otherwise.
    /// Cost: O(1) for most values; a `gather` LazyList likewise pulls one element; a not-yet-run `.map`/`.grep` Seq pulls one element
    /// (`reify_map_grep_prefix`), one callback per source element up to its first result.
    pub(crate) fn eval_truthy(&mut self, val: &Value) -> bool {
        self.eval_truthy_impl(val, &mut None)
    }

    /// [`Self::eval_truthy`], but an error a user `Bool` method raised (a
    /// `die`, a control exception such as Red's `CX::Red::Bool`) is returned
    /// instead of being swallowed: the operand's `Bool` runs inside the
    /// statement that tests it, so the error unwinds that statement, as in
    /// rakudo. A `Bool` that cannot be resolved still falls back to the
    /// value's raw truthiness.
    // Cost: as `eval_truthy`.
    pub(crate) fn eval_truthy_result(&mut self, val: &Value) -> Result<bool, RuntimeError> {
        let mut error = None;
        let truth = self.eval_truthy_impl(val, &mut error);
        match error {
            Some(e) => Err(e),
            None => Ok(truth),
        }
    }

    /// Whether `val` is a lazy Match no user `Bool` answers for: it knows its
    /// truth, and reading it through `view()` would build its capture map. A
    /// plain regex Match has no such method; a grammar's cursor may.
    // Cost: O(1), plus a method lookup for a grammar's cursor.
    pub(super) fn is_plain_lazy_match(&mut self, val: &Value) -> bool {
        val.is_lazy_match_value() && {
            let owner = val.match_dispatch_class();
            owner == "Match" || !self.has_user_method(owner, "Bool")
        }
    }

    fn eval_truthy_impl(&mut self, val: &Value, error: &mut Option<RuntimeError>) -> bool {
        if self.is_plain_lazy_match(val) {
            return val.truthy();
        }
        // A bare `Proxy` (e.g. the result of an `is rw` `AT-KEY`) is a
        // container: its truth is that of the FETCHed value, as rakudo's
        // decontainerizing `Bool` sees it. Tag-probed, one check otherwise.
        if val.is_proxy_value()
            && let Ok(fetched) = loan_env!(self, auto_fetch_proxy(val))
        {
            return self.eval_truthy_impl(&fetched, error);
        }
        // ADR-0058: `Value::truthy` cannot pull, so it reports a not-yet-run
        // `.map`/`.grep` Seq as TRUE rather than reading its still-empty seed
        // (see the `is_map_grep_source` arm there). This IS the boolean
        // chokepoint that arm defers to -- it has an `&mut Interpreter` -- so
        // pull the body's first element here and let the element count
        // decide. Without it an EMPTY result read as true: `@a.grep(* == 9)
        // ?? 't' !! 'f'` answered `t` where rakudo answers `f`, and every
        // `!...grep(...)` guard inverted. Only ONE element is pulled, as
        // Rakudo's `Bool` asks its iterator for one; the Seq keeps the rest
        // for a later read. Tag-probed, so every other value pays one relaxed
        // check.
        let _ = self.pull_for_truth(val);
        // A Bool answers from its tag, without the general view (ADR-22594).
        if let Some(b) = val.as_bool() {
            return b;
        }
        // A plain instance reads its class from the header (its arm below).
        if let Some(class_name) = val.plain_instance_class() {
            return self.instance_truthy(val, class_name, error);
        }
        match val.view() {
            // `so permutations(12)` counts them instead of making them.
            ValueView::Seq(body) if let Some(count) = body.unread_known_count() => count.truthy(),
            ValueView::Package(name) => {
                let class_name = name.as_str();
                // A role's type object boolifies through `Mu`, never through a
                // `Bool` the role declares: rakudo's role punning excepts
                // `Bool` (with `ACCEPTS`, `gist`, `raku`, `WHICH`, ...), so
                // `so R` is False whether or not `R` was punned yet. Red's
                // `if $ast.?filter` on the `Red::AST` type object depends on it.
                if self.types.registry().roles.contains_key(class_name) {
                    return val.truthy();
                }
                // No level of the type's MRO declares `Bool` -- the common
                // case, a missing element read as `Any` (#17429) -- so the
                // resolution below could only answer `None`: skip its walk.
                // `adopt_published_mixin` first, as the resolution does, so a
                // mixin type composed on another thread is seen here too.
                self.adopt_published_mixin(class_name);
                if self
                    .method_candidate_levels_sym(name, crate::sym!("Bool"))
                    .is_empty()
                {
                    return val.truthy();
                }
                // A probe: a type object's `Bool` that dies keeps the old
                // answer (below), and so does one whose resolution dies.
                if loan_env!(self, resolve_method_with_owner(class_name, "Bool", &[]))
                    .is_ok_and(|resolved| resolved.is_some())
                {
                    // Slice F: a user `Bool` method run by this internal coercion
                    // can mutate a captured-outer caller lexical; drain its
                    // writeback to the caller's slot (see coerce_numeric_bridge_value).
                    let caller_code = self.current_code;
                    let result = self.try_compiled_method_or_interpret(val.clone(), "Bool", vec![]);
                    self.reconcile_caller_after_internal_dispatch(caller_code);
                    // A type object's `Bool` that dies (a role's abstract method
                    // reached through the role itself) keeps the old answer:
                    // only an instance's own `Bool` unwinds the statement.
                    if let Ok(result) = result {
                        return result.truthy();
                    }
                }
                val.truthy()
            }
            ValueView::Instance { class_name, .. } => self.instance_truthy(val, class_name, error),
            // A `Bool` that `augment class` gave the enum of this member.
            ValueView::Enum { enum_type, .. }
                if self.class_may_declare_method(enum_type, crate::symbol::wk::bool_method()) =>
            {
                self.instance_truthy(val, enum_type, error)
            }
            // A runtime mixin (`42 but role { method Bool {...} }`) boolifies via
            // the mixed-in `Bool` method, exactly like a class with a user `Bool`.
            // Without this, `?$mixin` / `if $mixin` ignored the role's `Bool` and
            // used the base value's truthiness.
            // ...and so does a `Bool` the wrapped instance's class (or a role it
            // composes) declares: `$all but Role` with `$all`'s own `Bool`.
            ValueView::Mixin(..)
                if self.types.mixin_role_has_method(val, "Bool")
                    || self.mixin_inner_instance_declares_bool(val) =>
            {
                let caller_code = self.current_code;
                let result = self.try_compiled_method_or_interpret(val.clone(), "Bool", vec![]);
                self.reconcile_caller_after_internal_dispatch(caller_code);
                match result {
                    Ok(result) => result.truthy(),
                    Err(e) => {
                        if !e.is_method_not_found_for("Bool") {
                            *error = Some(e);
                        }
                        val.truthy()
                    }
                }
            }
            // A `gather` Seq is true iff its body yields a first element, as
            // rakudo's `Seq.Bool` asks the iterator for one. `Value::truthy`
            // cannot pull and answers true, so `so gather { }` was true. Pull
            // exactly one element; the rest stays lazy. A body that dies leaves
            // the answer at the pure approximation (true).
            // A lazy `.map`/`.grep` pipe (`(1,2,3).lazy.grep({ False })`,
            // `Seq.new($iterator).grep(...)`) is the same: its truth is whether
            // the stage yields a first element, not whether its source has one.
            // The other LazyList kinds (combinatorial `permutations`,
            // sequences) keep the pure answer.
            ValueView::LazyList(list) if list.is_true_by_first_element() => {
                match self.force_lazy_list_vm_n(&list, 1) {
                    Ok(items) => !items.is_empty(),
                    // The source itself failed: a failed channel, a supply
                    // that quit.
                    Err(e) if list.is_cat_pull() => {
                        error.get_or_insert(e);
                        false
                    }
                    Err(_) => true,
                }
            }
            // A Junction collapses through its eigenstates' own `Bool`, as
            // rakudo's `Junction.Bool` does: a user `Bool` method of an
            // eigenstate runs (Red's query ASTs explore their branches from
            // it, #17513), and the walk short-circuits exactly where rakudo
            // stops asking -- `any` at the first true, `all` at the first
            // false, `one` at the second true, `none` at the first true.
            ValueView::Junction { kind, values } => {
                let values: Vec<Value> = values.to_vec();
                let mut seen_true = 0usize;
                for value in &values {
                    value.handle_if_failure();
                    let truth = self.eval_truthy_impl(value, error);
                    if error.is_some() {
                        return false;
                    }
                    match (kind, truth) {
                        (crate::value::JunctionKind::Any, true) => return true,
                        (crate::value::JunctionKind::All, false) => return false,
                        (crate::value::JunctionKind::None, true) => return false,
                        (crate::value::JunctionKind::One, true) => {
                            seen_true += 1;
                            if seen_true > 1 {
                                return false;
                            }
                        }
                        _ => {}
                    }
                }
                match kind {
                    crate::value::JunctionKind::Any => false,
                    crate::value::JunctionKind::All | crate::value::JunctionKind::None => true,
                    crate::value::JunctionKind::One => seen_true == 1,
                }
            }
            // The IMPLICIT topic of a bare regex coerces quietly -- see
            // `quiet_topic_for_regex_match`.
            ValueView::Regex(_)
            | ValueView::RegexWithAdverbs { .. }
            | ValueView::Routine { is_regex: true, .. } => match self.regex_bool(val, true) {
                Ok(matched) => matched,
                Err(e) => {
                    error.get_or_insert(e);
                    false
                }
            },
            // A regex that a block or a routine answered in a container
            // (`so $code(/a/)`) is matched all the same.
            ValueView::ContainerRef(_) if val.deref_container().is_regex_shape() => {
                let regex = val.deref_container();
                self.eval_truthy_impl(&regex, error)
            }
            _ => val.truthy(),
        }
    }

    /// Whether the instance under a `but` mixin has a `Bool` of its own (class
    /// method, or a composed role's).
    // Cost: O(1) amortized, memoized class probes.
    fn mixin_inner_instance_declares_bool(&mut self, val: &Value) -> bool {
        let ValueView::Mixin(inner, _) = val.view() else {
            return false;
        };
        let ValueView::Instance { class_name, .. } = inner.view() else {
            return false;
        };
        let cn = class_name.resolve();
        // A probe: a resolution that dies counts as a declared `Bool`, so the
        // mixin's `Bool` call that follows resolves it again and reports it.
        !matches!(
            loan_env!(self, resolve_method_with_owner(&cn, "Bool", &[])),
            Ok(None)
        ) || crate::builtins::method_table::composed_roles::role_declares(
            self,
            &cn,
            crate::symbol::wk::bool_method(),
        )
    }

    /// Evaluate a callable's result as a grep/map predicate. A regex value
    /// that captured its defining block's `$_` (`{ /foo/ }`, see
    /// `RegexClosure::topic`) matches against that topic -- the element the
    /// block was called with, as in Rakudo. Any other regex value is a
    /// truthy result here; it is not the regex matcher supplied directly to
    /// grep, so it must not be implicitly smartmatched against the caller's
    /// topic.
    // Cost: O(1) for a plain scalar; otherwise as `eval_truthy`.
    pub(crate) fn eval_predicate_truthy(&mut self, val: &Value) -> Result<bool, RuntimeError> {
        // A lazy `Match` (`{ $_ ~~ /x/ }`) answers without its captures,
        // which the views below would build.
        if val.is_lazy_match_value() {
            return self.eval_truthy_result(val);
        }
        // A plain `Bool`, `Int`, `Num` or `Str` -- what a grep predicate
        // almost always returns -- has no Seq to pull, is no regex and has no
        // user `Bool` to dispatch to: `eval_truthy` answers it with
        // `Value::truthy` after its probes, so answer it first (#19323).
        if matches!(
            val.view(),
            ValueView::Bool(_) | ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_)
        ) {
            return Ok(val.truthy());
        }
        let _ = self.pull_for_truth(val);
        if val.is_regex_shape() {
            if val.regex_captured_topic().is_some() {
                self.regex_bool(val, true)
            } else {
                Ok(val.truthy())
            }
        } else {
            self.eval_truthy_result(val)
        }
    }

    /// The verdict of a `first` callable's result `pred` for the element
    /// `item`. A Regex result is boolified (rakudo's `first` does not
    /// smartmatch it, unlike `grep`): one that captured its literal's `$_`
    /// (6.d and later) matches that topic, and one that captured none (6.c)
    /// matches the `$_` of the code boolifying it, which inside `first` is
    /// the element (`use v6.c; <c ab>.first(-> $x { /b/ })` is `ab`, #21463).
    // Cost: O(1) for a plain scalar; a regex match otherwise.
    pub(crate) fn first_predicate_verdict(
        &mut self,
        pred: &Value,
        item: &Value,
    ) -> Result<bool, RuntimeError> {
        // One with a role mixed in has no topic, and is false.
        if pred.is_regex_shape() && pred.regex_captured_topic().is_none() {
            if self.implicit_topic_is_undefined(item) {
                return Ok(false);
            }
            let topic = self.quiet_topic_for_regex_match(item.clone());
            return self.try_match_element(&topic, pred);
        }
        self.eval_predicate_truthy(pred)
    }

    /// The verdict of a `grep` callable's result `pred` for the element `item`:
    /// a `Regex` result is matched against the element (rakudo's grep does
    /// `$result.ACCEPTS($value)`), so `.grep({ /b/ })` and
    /// `.grep(-> $x { /b/ })` keep the elements that match whatever `$_` the
    /// block sees, under every language version (#21431). Any other result is
    /// [`Self::eval_predicate_truthy`]. Only `grep` does this: `first` and the
    /// other predicate takers boolify a Regex result.
    // Cost: O(1) for a plain scalar; a regex match against `item` otherwise.
    pub(crate) fn grep_predicate_verdict(
        &mut self,
        pred: &Value,
        item: &Value,
    ) -> Result<bool, RuntimeError> {
        if Self::is_regex_like_value(pred) {
            return self.try_match_element(item, pred);
        }
        self.eval_predicate_truthy(pred)
    }

    /// Evaluate Raku definedness, honoring a user-defined `.defined` method on
    /// role-composed (`but role {...}`) mixins and on class instances. Used by
    /// `//` (`JumpIfNotNil`) so it agrees with `.defined` and `orelse`
    /// (`CallDefined`); the plain structural check ([`value_is_defined`]) can't
    /// see a role/class override, so `1 but role { method defined { False } }
    /// // "x"` wrongly kept the `1`. Scalars, `Nil`, and type objects have no
    /// override to look up and hit the cheap structural check with no method
    /// dispatch, so the hot path is unaffected.
    ///
    /// [`value_is_defined`]: crate::runtime::types::value_is_defined
    pub(crate) fn value_is_defined_dispatch(&mut self, val: &Value) -> bool {
        if let ValueView::Scalar(inner) = val.view() {
            return self.value_is_defined_dispatch(inner);
        }
        let has_override = match val.view() {
            // `.defined` on a junction asks each eigenstate and collapses.
            ValueView::Junction { .. } => {
                return crate::builtins::method_table::value_defined(val);
            }
            ValueView::Mixin(..) => self.types.mixin_role_has_method(val, "defined"),
            ValueView::Instance { class_name, .. } => {
                let cn = class_name.resolve();
                self.has_user_method(&cn, "defined")
            }
            _ => false,
        };
        if has_override {
            let caller_code = self.current_code;
            let result = self.try_compiled_method_or_interpret(val.clone(), "defined", vec![]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            if let Ok(result) = result {
                return result.truthy();
            }
        }
        crate::runtime::types::value_is_defined(val)
    }

    /// Call a plain `Sub` map block, optionally with an explicit topic
    /// (Pair elements) and/or rw-topic capture (`$_`-mutating blocks).
    ///
    /// Used by the native `.map` loop (see [`Self::call_compiled_closure_with_topic`]).
    /// The block is always a plain `Sub` here (the native map path rejects
    /// assuming/compose/Routine wrappers), so only the two `Sub` fast-paths of
    /// [`Self::vm_call_on_value`] are needed. When `capture_rw_topic` is set the
    /// block's final `$_` lands in `self.async_state.rw_map_topic_capture`.
    pub(super) fn vm_call_map_block(
        &mut self,
        block: &Value,
        args: Vec<Value>,
        explicit_topic: Option<Value>,
        capture_rw_topic: bool,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Sub(data) = block.view() else {
            return self.vm_call_on_value(block.clone(), args, None);
        };
        let empty_fns = CompiledFns::default();
        if let Some(cc) = &data.compiled_code {
            let cc = cc.clone();
            // Prefer this closure's own nested-sub table over an empty one, the
            // same way the `compiled_routine` branch below does (ADR-0019
            // C6e-3c) — otherwise a nested `sub` declared inside this block
            // cannot resolve its own `RegisterSub` bytecode when the block is
            // invoked from a foreign `compiled_fns` context.
            let fns = data.compiled_fns.as_deref().unwrap_or(&empty_fns);
            let data = data.clone();
            return self.call_compiled_closure_with_topic(
                &data,
                &cc,
                args,
                ClosureTopic::from_loop(explicit_topic, capture_rw_topic),
                fns,
            );
        }
        // A code object built from a registry routine carries that routine's own
        // bytecode, so it runs compiled without re-compiling its AST body
        // (ADR-0019 C6c). Mirrors `vm_call_on_value`. Prefer the routine's own
        // nested-sub table over an empty one (ADR-0019 C6e-3c).
        if let Some(cf) = data.compiled_routine.clone() {
            let data = data.clone();
            let fns = cf.compiled_fns.as_deref().unwrap_or(&empty_fns);
            return self.call_compiled_closure_with_topic(
                &data,
                &cf.code,
                args,
                ClosureTopic::from_loop(explicit_topic, capture_rw_topic),
                fns,
            );
        }
        // Sub without compiled_code: compile on-the-fly (mirrors vm_call_on_value).
        let (cc, own_compiled_fns) = self.caches.value_call_compiled_body(&data);
        let data = data.clone();
        let fns = if own_compiled_fns.is_empty() {
            &empty_fns
        } else {
            own_compiled_fns.as_ref()
        };
        self.call_compiled_closure_with_topic(
            &data,
            &cc,
            args,
            ClosureTopic::from_loop(explicit_topic, capture_rw_topic),
            fns,
        )
    }

    /// Whether a value call of the program-scope routine `cf` (the code
    /// object `data`) may bind `args` on the positional light path, exactly
    /// as a direct call of it would (#18083). Shared by the value-call chain
    /// and the `&code` call lane (#9912). `args` has the primers of a primed
    /// `data` in place.
    pub(super) fn value_call_light_admits(
        &self,
        data: &crate::value::SubData,
        cf: &crate::opcode::CompiledFunction,
        args: &[Value],
    ) -> bool {
        cf.code.links_frame_to_unit()
            && !cf.code.declared_in_block
                // It runs in the composition scope its code object keeps.
                && !cf.code.declared_in_role
                && !crate::vm::vm_call_state_seed::depends_on_clone(&cf.code)
                // The body resolves nothing through the env (#18083): no free
                // variable and no lexical sub. A routine declared in a block
                // or loop body reads that block's lexicals only through the
                // code object's capture (#13595), and a light frame linked to
                // the program scope would not find them.
                && cf.code.free_var_syms.is_empty()
                && cf.code.lexsub_refs.is_empty()
                && !data.env.is_activation_capture()
                // A sigilless or `is raw`/`is rw` parameter binds the caller's
                // container by a path the closure entry owns.
                && !cf.param_defs.iter().any(|pd| {
                    pd.sigilless || pd.traits.iter().any(|t| matches!(t.as_str(), "raw" | "rw"))
                })
                && !crate::vm::vm_light_aggregate_params::light_slurpy_needs_bare_args(cf)
                // The light path's arity errors word an optional tail
                // differently; a call within the signature's arity cannot
                // raise one.
                && {
                    let given = Self::positional_light_argc(args);
                    let declared =
                        cf.param_defs.iter().filter(|pd| !pd.named && !pd.is_invocant).count();
                    given == declared
                        || (given < declared
                            && cf.light_required_positionals.is_some_and(|n| n <= given))
                }
                && !args.iter().any(|a| {
                    a.is_string_pair_value()
                        // A Junction threads the call, which the closure entry does.
                        || crate::vm::vm_call_autothread::arg_is_junction(a)
                })
                && self.is_positional_light_call_eligible_where(
                    cf,
                    data.name.as_str(),
                    Self::positional_light_argc(args),
                    args,
                    None,
                    crate::vm::LightBindTrust::OnlyRoutine,
                )
    }

    /// Interpreter-native dispatch for calling a value (Sub, Routine, Junction, etc.).
    ///
    /// This avoids the interpreter's `eval_call_on_value` for common cases:
    /// - a Sub with compiled_code -> call_compiled_closure
    /// - a Sub without compiled_code -> compile on-the-fly, then call_compiled_closure
    /// - a Routine -> resolve to function name and dispatch
    /// - a Junction -> thread over values
    /// - a WeakSub -> upgrade to Sub and recurse
    ///
    /// Falls back to interpreter for Mixin (CALL-ME from roles) and Instance (CALL-ME).
    pub(crate) fn vm_call_on_value(
        &mut self,
        target: Value,
        args: Vec<Value>,
        compiled_fns: Option<&CompiledFns>,
    ) -> Result<Value, RuntimeError> {
        let site = TopicArgSite {
            bare_slurpy: std::mem::take(&mut self.dispatch.value_call_bare_args),
            ..TopicArgSite::default()
        };
        self.vm_call_on_value_at(target, args, compiled_fns, site)
    }

    /// [`Self::vm_call_on_value`] from a value-call site that knows what its
    /// arguments are; a block it reaches gets that [`TopicArgSite`].
    pub(crate) fn vm_call_on_value_at(
        &mut self,
        target: Value,
        args: Vec<Value>,
        compiled_fns: Option<&CompiledFns>,
        site: TopicArgSite,
    ) -> Result<Value, RuntimeError> {
        // Upgrade WeakSub to Sub transparently
        let target = if target.is_weak_sub_value()
            && let ValueView::WeakSub(weak) = target.view()
        {
            match weak.upgrade() {
                Some(strong) => Value::sub_value(strong),
                None => return Err(RuntimeError::new("Callable has been freed")),
            }
        } else {
            target
        };
        // Invoking a container invokes what it holds: a `&`-attribute bound
        // with `:=` (`&!v := sub () { ... }`) is read as the cell it shares.
        let target = if target.is_container_ref() {
            target.into_deref()
        } else {
            target
        };
        // So does invoking an item: `$(&f)(1)`.
        let target = target.into_descalarized();
        if let Some(result) = self.call_coercion_type(&target, &args) {
            return result;
        }
        // `(Int:D)("5")` coerces as `Int("5")` does.
        if let ValueView::Package(name) = target.view()
            && let Some(result) = self.call_definite_type(name.as_str(), &args)
        {
            return result;
        }
        // A routine a trait composed a CALL-ME role into is called through
        // that role, whichever code object of it is called (ADR-11827).
        if let Some(current) = self.routine_call_me_view(&target) {
            return self.vm_call_on_value_at(current, args, compiled_fns, site);
        }
        // The callable a method's `nextcallee` handed out runs its chain
        // without the template's own call (#12875).
        if let Some(result) = self.try_call_nextcallee_continuation(&target, &args) {
            return result;
        }

        // A CodeVar referring to an imported proto/multi is materialized as a
        // dispatcher Sub whose candidates are captured by value. Its dispatch
        // needs the same scope-aware proto resolution as callwith/nextsame;
        // otherwise a same-named core builtin (notably `skip`) wins an
        // indirect call such as `.&skip`.
        // A wrapped dispatcher runs its wrappers first (`&f.wrap` on an
        // imported proto, #20117): resolving a candidate here would call it
        // directly. `call_sub_value` runs the chain, and the wrappee it
        // reaches dispatches the candidates.
        if let Some(data) = target.as_sub()
            && data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            && self.has_wrap_chain(data)
        {
            return self.with_bare_call(site.bare_slurpy, |vm| vm.call_sub_value(target, args));
        }
        if let Some(data) = target.as_sub()
            && data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
        {
            if let Some(ValueView::Str(name)) = data
                .env
                .get_sym(crate::symbol::well_known::multi_dispatch_name())
                .map(Value::view)
            {
                // A lexically imported family is its captured candidates: the
                // proto the name reaches here may be another module's (the
                // program's `use Y` beside a module's `use X`, #20433).
                // So may a family of a module's own that a routine of it handed
                // out (#23099), which marks nothing: there the captured
                // candidates have to be the ones the name reaches.
                let own_proto = !Self::is_lexical_family_dispatcher(data)
                    && self.has_proto_cached(&name)
                    && (!self.module.operator_has_import_scope(&name)
                        || Self::captured_dispatch_candidates(data).is_none_or(|captured| {
                            captured.is_empty()
                                || self.captured_candidates_are_live_memo(&name, &captured)
                                || self.captured_candidates_are_live_subset(&name, &captured)
                        }));
                if own_proto
                    && let Some(result) = self.vm_try_run_nontrivial_proto_body(
                        &name,
                        args.clone(),
                        compiled_fns.unwrap_or(&CompiledFns::default()),
                        &crate::runtime::call_site::CallSite::none(),
                    )
                {
                    return result;
                }
                let mut proto_failed: Option<RuntimeError> = None;
                if own_proto
                    && let Some(def) = self.vm_resolve_trivial_proto_candidate(
                        &name,
                        &args,
                        &mut proto_failed,
                        &crate::runtime::CallSite::none(),
                    )
                {
                    let empty_fns = CompiledFns::default();
                    return self.compile_and_call_function_def(
                        &def,
                        args,
                        compiled_fns.unwrap_or(&empty_fns),
                    );
                }
                // The candidate resolution raised: that is the call's error,
                // raised once (#20035).
                if let Some(e) = proto_failed {
                    return Err(e);
                }
            }
            return self.with_bare_call(site.bare_slurpy, |vm| vm.call_sub_value(target, args));
        }

        // A WalkList is invoked (`$x.WALK(...)()`) by calling each candidate on
        // the original invocant, forwarding any arguments.
        if target
            .plain_instance_class()
            .is_some_and(|class_name| class_name.as_str() == "WalkList")
        {
            return self.walk_list_invoke_direct(&target, args);
        }

        // Wrap-aware dispatch: a Sub that has an active wrap chain must be
        // invoked through its wrappers. The compiled fast path below bypasses
        // the wrap chain, so route such a Sub through `call_sub_value`, which
        // dispatches the chain — or, on the callsame/callwith original-sub leg
        // (one-shot `wrap_skip_once`), runs the sub directly. A recursive
        // named call from inside the original re-enters the chain like Raku.
        if let Some(data) = target.as_sub()
            && self.has_wrap_chain(data)
        {
            return self.with_bare_call(site.bare_slurpy, |vm| vm.call_sub_value(target, args));
        }

        // Multi-method dispatcher Sub (`^find_method`/`.can` on a multi):
        // re-dispatch with args[0] as invocant instead of binding the first
        // candidate's signature (see sub_multi_method_dispatcher_name).
        if let Some(data) = target.as_sub()
            && !args.is_empty()
            && let Some(meth) = Self::sub_multi_method_dispatcher_name(data)
        {
            let mut args = args;
            let invocant = args.remove(0);
            return self.try_compiled_method_or_interpret(invocant, &meth, args);
        }

        // A declaration-time-expression thunk (ADR-0019 D2c-4's `.^attributes.build`
        // closure, marked by `is_decl_expr_thunk` — see its doc comment for
        // why `body.is_empty()` alone is NOT a safe signal here — an ordinary
        // `sub (Int $x) {}` also has an empty body). Such a chunk was
        // compiled standalone by `Compiler::compile_decl_expr` (no signature,
        // no `Return`-based call ABI), so it must run through the same
        // re-entrant `run_nested` entry `run_decl_expr` uses, not
        // `call_compiled_closure` (which expects a routine-shaped
        // `CompiledCode` and returned `Nil` for this shape). Args are
        // ignored, matching what the on-demand-compiled AST-body Sub this
        // replaces did (its body never referenced any parameter either).
        if let Some(data) = target.as_sub()
            && data.is_decl_expr_thunk
            && let Some(ref cc) = data.compiled_code
        {
            let cc = cc.clone();
            let empty_fns = CompiledFns::default();
            let fns = data
                .compiled_fns
                .as_deref()
                .or(compiled_fns)
                .unwrap_or(&empty_fns);
            // Lexical to the unit that declared it: bareword visibility
            // (`module_name_hidden_here`) follows the executing unit, not the
            // unit of whoever calls `.build`.
            let entered = self.enter_source_file(data.source_file.map(|f| f.as_str()));
            // A frame of its own: the thunk is lexical to the unit that declared
            // it, so the calling routine's frame (a module's top-level sub) must
            // not hide that unit's block-scoped imports from it.
            let caller_env = self.env().clone();
            *self.env_mut() = crate::env::Env::scoped_child(caller_env.clone());
            let result = self.run_decl_code(&cc, fns);
            *self.env_mut() = caller_env;
            self.leave_source_file(entered);
            return result;
        }

        // Fast path: Sub with compiled_code
        if let ValueView::Sub(data) = target.view()
            && let Some(ref cc) = data.compiled_code
        {
            let cc = cc.clone();
            let empty_fns = CompiledFns::default();
            // Prefer this closure's own nested-sub table over the caller's
            // ambient one (ADR-0019 C6e-3c) — mirrors the `compiled_routine`
            // branch below. A nested `sub` declared inside this block can
            // otherwise fail to resolve its own `RegisterSub` bytecode when
            // the block is invoked from a foreign `compiled_fns` context
            // (e.g. a captured block called from a different compilation
            // unit's compiled code).
            let fns = data
                .compiled_fns
                .as_deref()
                .or(compiled_fns)
                .unwrap_or(&empty_fns);
            let data = data.clone();
            return self.call_compiled_closure_at(&data, &cc, args, fns, site);
        }

        // A code object built from a registry routine (`&foo`, a `.candidates`
        // entry, the `nextcallee` candidate) carries that routine's compiled body,
        // so it dispatches as bytecode rather than re-compiling the AST body the
        // declaration copied into it (ADR-0019 C6c).
        if let ValueView::Sub(data) = target.view()
            && let Some(cf) = data.compiled_routine.clone()
        {
            let data = data.clone();
            let empty_fns = CompiledFns::default();
            // Prefer the routine's OWN nested-sub table over the caller's
            // (a detached value call's caller context has no relation to
            // this callee's nested `RegisterSub` keys — ADR-0019 C6e-3c).
            let fns = cf
                .compiled_fns
                .as_deref()
                .or(compiled_fns)
                .unwrap_or(&empty_fns);
            // A routine declared at program scope resolves its names through
            // its static link to that scope (ADR-12529), wherever it is called
            // from, so a value call can bind it exactly as a direct call
            // does: on the positional light path when its signature and these
            // arguments admit it (#18083). A nested routine reads its
            // declaring frame through the code object's captured env, which
            // only the closure path installs.
            if data.assumed_positional.is_empty()
                && data.assumed_named.is_empty()
                && self.value_call_light_admits(&data, &cf, &args)
            {
                let name_sym = data.name;
                return self.call_compiled_function_positional_light(
                    &cf,
                    &args,
                    fns,
                    (name_sym.as_str(), name_sym),
                    None,
                    &crate::runtime::call_site::CallSite::none(),
                );
            }
            // A value call is never compile-time-diagnosable: keep a binding
            // failure's runtime X::TypeCheck::Binding identity instead of
            // reclassifying it as X::TypeCheck::Argument (raku throws Binding
            // for `my &t = &typed; t("nope")`). One-shot; consumed at entry.
            self.dispatch.suppress_binding_error_enhance = true;
            return self.call_compiled_closure_at(&data, &cf.code, args, fns, site);
        }

        // Sub without compiled_code: compile on-the-fly then dispatch via Interpreter
        if let ValueView::Sub(data) = target.view()
            && !data.body.is_empty()
        {
            // Compiled once per body and signature, then reused.
            let (cc, own_compiled_fns) = self.caches.value_call_compiled_body(&data);
            let data = data.clone();
            let empty_fns = CompiledFns::default();
            let fns = if !own_compiled_fns.is_empty() {
                own_compiled_fns.as_ref()
            } else {
                compiled_fns.unwrap_or(&empty_fns)
            };
            // A value call is never compile-time-diagnosable, same reasoning as
            // the `compiled_routine` branch above: a named sub (e.g. from EVAL)
            // dispatched through a value must keep a binding failure's runtime
            // identity instead of the "will never work with declared signature"
            // wrap, which is meant for statically-resolved bare calls.
            self.dispatch.suppress_binding_error_enhance = true;
            return self.call_compiled_closure_at(&data, &cc, args, fns, site);
        }

        // Routine value dispatch (ledger §2, ③ PR-1). Resolve to a function name
        // and route through the Interpreter's unified compiled-first entry
        // (`call_function_compiled_first`): user-defined subs/multi/proto run as
        // compiled bytecode, native builtins fall through to `native_function`, and
        // only genuine carriers (EVAL/pseudo-package) reach the interpreter terminal.
        // This replaces the raw `interpreter.call_function` fallbacks; builtin
        // priority is preserved because a bare builtin Routine (e.g. `&SETTING::not`
        // -> Routine{GLOBAL, "not"}) is not a declared user function, so it skips the
        // `has_function` branches and resolves natively in compiled-first.
        if let ValueView::Routine {
            package,
            name,
            is_regex,
            ..
        } = target.view()
        {
            // A wrapped core routine runs its chain, as a call by name does.
            if !is_regex && let Some(wrapped) = self.wrapped_core_routine(package, name) {
                return self.call_sub_value(wrapped, args);
            }
            // A plain builtin operator on two operands (#15847).
            if !is_regex
                && let Some(result) = self.try_plain_infix_routine_value(package, name, &args)
            {
                return result;
            }
            if !is_regex && let Some(result) = self.call_synonym_grown_candidate(name, &args) {
                return result;
            }
            let pkg = package.resolve();
            let name_str = name.resolve();
            // Junction autothreading of a core routine or operator called as a
            // value (`&sqrt(any(4, 9))`, or `&CALLER::LEXICAL::("infix:<eq>")`
            // used by Test.rakumod's `cmp-ok`): the by-name path threads in
            // `maybe_autothread_func_call`, which this path does not reach.
            if !is_regex
                && let Some((kind, calls)) = self.core_routine_value_threads(package, name, &args)
            {
                let mut results = Vec::with_capacity(calls.len());
                for threaded in calls {
                    results.push(self.vm_call_on_value(target.clone(), threaded, compiled_fns)?);
                }
                return Ok(Value::junction(kind, results));
            }
            if !is_regex && let Some(result) = self.call_shadowed_core_routine(package, name, &args)
            {
                return result;
            }
            // A token/rule method value called with a cursor (`$meth($c)`,
            // e.g. from a custom grammar HOW's `find_method` wrapper) runs
            // the token at the cursor position and returns a Match.
            if is_regex
                && let Some(res) = self.try_call_token_method_value(
                    crate::symbol::Symbol::intern(&pkg),
                    &name_str,
                    &args,
                )
            {
                return res;
            }
            let empty_fns = CompiledFns::default();
            let fns = compiled_fns.unwrap_or(&empty_fns);
            let pkg_is_global = crate::qualified::is_global_package(package);
            if !pkg_is_global {
                let fq = crate::qualified::qualified(package, name);
                if self.has_function(fq.as_str()) {
                    return self.call_function_compiled_first(fq.as_str(), args, fns);
                }
            }
            // A method an enum has of its own (`Mon.can('key')[0]`), as in
            // `call_sub_value`.
            if !args.is_empty() && package == crate::sym!("Enumeration") {
                let invocant = args[0].clone();
                return self.try_compiled_method_or_interpret(
                    invocant,
                    &name_str,
                    args[1..].to_vec(),
                );
            }
            // A native method object of a core type (`$m.^can('pos')[0]($m)`):
            // it has no registry class and a core routine of the same name is
            // not the method, so it dispatches on its invocant (the same rule as
            // `call_sub_value`'s Routine branch).
            if !args.is_empty()
                && !pkg_is_global
                && !self.types.has_class(&pkg)
                && crate::builtin_types::catalog::builtin_type_info(&pkg).is_some()
                && (self.types.is_builtin_type_method(&pkg, &name_str)
                    || self.type_matches_value(&pkg, &args[0]))
                && (!matches!(args[0].view(), ValueView::Package(_)) || name_str != "new")
            {
                let invocant = args[0].clone();
                // A role mixed into a native value (`my %h does R`, whose `R`
                // overrides `AT-KEY`): the method object names the core type's
                // own method, so it runs on the native base and not through the
                // override that called it (`call_sub_value` does the same;
                // Hash::Util saves `%h.can('AT-KEY').head` before `does Locked`).
                if matches!(invocant.view(), ValueView::Mixin(..))
                    && let Some(result) =
                        self.mixin_base_native_entry(&invocant, &name_str, &args[1..])
                {
                    return result;
                }
                return self.try_compiled_method_or_interpret(
                    invocant,
                    &name_str,
                    args[1..].to_vec(),
                );
            }
            if self.has_declared_function_cached(&name_str)
                || self.has_proto_cached(&name_str)
                || self.has_multi_candidates(&name_str)
            {
                // A Routine whose name is also a builtin (e.g. `&SETTING::...::not`
                // resolves to Routine{GLOBAL, "not"}, accessors.rs) intentionally
                // refers to the builtin, not a user sub that shadows the name. Keep
                // builtin priority via `call_function` for those (a plain user `&not`
                // is a plain `Sub` value and never reaches this Routine branch). Otherwise
                // route user subs/multi/proto through compiled-first.
                if crate::runtime::Interpreter::is_builtin_function(&name_str) {
                    return self.vm_call_function(&name_str, args);
                }
                return self.call_function_compiled_first(&name_str, args, fns);
            }
            // Method dispatch fallback for &?ROUTINE.dispatcher()(self, ...)
            // Only use this when the package is a known class.
            if !args.is_empty() && !pkg_is_global && self.types.has_class(&pkg) {
                let invocant = args[0].clone();
                let method_args = args[1..].to_vec();
                // Route through the Interpreter's unified compiled-first dispatch (ledger §1):
                // user-defined methods run as compiled bytecode, native fall back.
                return self.try_compiled_method_or_interpret(invocant, &name_str, method_args);
            }
            let mut answer = self.call_function_compiled_first(&name_str, args, fns);
            // `fail` called through a code value (`&fail(...)`): a `CATCH` or a
            // `try` on the way out still sees it.
            if let Err(e) = &mut answer
                && name_str == "fail"
            {
                e.clear_fail_in_routine_body();
            }
            return answer;
        }

        // Junction: thread over values
        if let ValueView::Junction { kind, values } = target.view() {
            let values = values.clone();
            let mut results = Vec::with_capacity(values.len());
            for callable in values.iter() {
                results.push(self.vm_call_on_value(
                    callable.clone(),
                    args.clone(),
                    compiled_fns,
                )?);
            }
            return Ok(Value::junction(kind, results));
        }

        // Mixin wrapping a Sub/Routine: try inner callable first
        if let ValueView::Mixin(inner, mixins) = target.view() {
            let inner = inner.clone();
            let mixins = mixins.clone();
            // Check if any mixed-in role provides CALL-ME
            for key in mixins.keys() {
                if let Some(role_name) = key.strip_prefix("__mutsu_role__")
                    && self.types.role_has_method(role_name, "CALL-ME")
                {
                    // TODO: complex case -- fall back to interpreter for CALL-ME on Mixin
                    return self.try_compiled_method_or_interpret(target, "CALL-ME", args);
                }
            }
            // Delegate to inner callable
            return self.vm_call_on_value(inner.as_ref().clone(), args, compiled_fns);
        }

        // Invoking a *type object* is a coercion, not a `CALL-ME` call:
        // `Int("123")` is 123 and `Foo($x)` is `Foo.COERCE($x)` / `Foo.new($x)`.
        // The bare-name call path implements that whole protocol, but a type
        // object reached through a variable (`my $t = Int; $t("123")`, or
        // `$type($datum)` in a coercion table) landed here and died with
        // "No such method 'CALL-ME'". A type that really declares `CALL-ME`
        // keeps it — that wins over coercion.
        if let ValueView::Package(sym) = target.view()
            && !args.is_empty()
        {
            let name = sym.resolve();
            // A parameterized aggregate type (`Array[Int]`, `Hash[Str]`)
            // reached through a value coerces as the literal
            // `Array[Int](...)` does: by building the typed aggregate
            // (`$list.&(Array[Int])` in OEIS's tests).
            if Self::parse_parametric_type_name(&name).is_some()
                && !self.types.user_declared_classes.contains(&name)
                && let Some(refused) =
                    crate::runtime::type_invocation::named_coercion_error(&name, &args)
            {
                return Err(refused);
            }
            if Self::parse_parametric_type_name(&name).is_some()
                && !self.types.user_declared_classes.contains(&name)
                && let Some(result) = self.try_native_aggregate_construct_for_package(sym, &args)
            {
                return result;
            }
            // A built-in type invoked through a value on a *type object*
            // coerces it (`my $ct = Int; $ct(Any)` is `Any.Int`, 0), as
            // `$u.$ct` does; only the literal spelling `Int(Any)`, compiled
            // as a direct call, names the coercion type.
            if let [arg] = args.as_slice()
                && matches!(arg.view(), ValueView::Package(_))
                && Self::is_builtin_type(&name)
                && Self::parse_parametric_type_name(&name).is_none()
                && !self.types.class_has_method(&name, "CALL-ME")
            {
                return self.try_compiled_method_or_interpret(arg.clone(), &name, Vec::new());
            }
            if !self.types.class_has_method(&name, "CALL-ME")
                && (self.types.has_class(&name)
                    || self.types.has_role(&name)
                    || self.types.registry().enum_types.contains_key(&name)
                    || self.types.is_subset_type_name(&name)
                    || Self::is_builtin_type(&name))
            {
                return self.call_function_at(
                    &name,
                    args,
                    &crate::runtime::call_site::CallSite::of_type(),
                );
            }
        }

        // Invoking an enum *value* is the same coercion as invoking its enum
        // type: rakudo answers `Lv::TRACE` for `Lv(1)` and for `Lv::DEBUG(1)`
        // alike, and `Nil` when the enum has no such value. The type-object
        // rule above already routes `Lv(1)` to the bare-name call path; a value
        // reached through a variable landed on the `CALL-ME` fallback instead
        // and died -- `Log::Async` hands its `$level` (an enum value whenever
        // no CLI flag replaces it with a `* >= LEVEL` matcher) to a consumer
        // that calls it.
        if let ValueView::Enum { enum_type, .. } = target.view()
            && !args.is_empty()
        {
            let name = enum_type.resolve();
            if !self.types.class_has_method(&name, "CALL-ME") {
                return self.call_function_at(
                    &name,
                    args,
                    &crate::runtime::call_site::CallSite::of_type(),
                );
            }
        }

        // A Method/Submethod object invokes its own candidate without the
        // instance cascade in front of `CALL-ME` (method_object_call.rs).
        if let Some(result) = self.try_call_method_object_value(&target, &args) {
            return result;
        }

        // Instance or Package (type object): CALL-ME -- try compiled method path first
        if matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Package(_)
        ) {
            return self.try_compiled_method_or_interpret(target, "CALL-ME", args);
        }

        if let Some(result) = self.call_applied_role(&target, &args) {
            return result;
        }

        // Sub with empty body (no-op closure): call directly via interpreter's
        // call_sub_value, avoiding the eval_call_on_value indirection since we
        // already know the target is a Sub.
        if matches!(target.view(), ValueView::Sub(_)) {
            return self.vm_call_sub_value(target, args);
        }

        // Any remaining value (Int, Str, Num, ...) is not Callable. Invoking it
        // with `()` resolves the postfix-call to a `CALL-ME` method, which these
        // types do not provide, so this raises X::Method::NotFound (method
        // 'CALL-ME', typename = the value's type) — matching Raku.
        self.try_compiled_method_or_interpret(target, "CALL-ME", args)
    }

    /// Force a lazy thunk: evaluate the sub on first access, cache and return the result.
    pub(crate) fn force_lazy_thunk(
        &mut self,
        thunk_data: &std::sync::Arc<crate::value::LazyThunkData>,
    ) -> Result<Value, RuntimeError> {
        // Check cache first
        {
            let cache = thunk_data.cache.lock().unwrap();
            if let Some(ref cached) = *cache {
                return Ok(cached.clone());
            }
        }
        // Evaluate the thunk (call the sub with no args)
        let result = self.call_sub_value(thunk_data.thunk.clone(), vec![])?;
        // Cache the result
        {
            let mut cache = thunk_data.cache.lock().unwrap();
            *cache = Some(result.clone());
        }
        Ok(result)
    }

    /// Thread a reduction operator through junctions.
    pub(super) fn eval_infix_with_junctions(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Junction { kind, values } = left.view() {
            let values = values.clone();
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| self.eval_infix_with_junctions(op, v, right.clone()))
                .collect();
            return Ok(Value::junction(kind, results?));
        }
        if let ValueView::Junction { kind, values } = right.view() {
            let values = values.clone();
            let results: Result<Vec<Value>, RuntimeError> = values
                .iter()
                .cloned()
                .map(|v| self.eval_infix_with_junctions(op, left.clone(), v))
                .collect();
            return Ok(Value::junction(kind, results?));
        }
        // An eigenstate is an operand like any other: an object is asked for
        // its number, and a text that is none is refused.
        self.eval_infix_leaf(op, &left, &right)
    }

    /// [`Interpreter::run_unread_set_operands`] when `op` is a set operator.
    // Cost: as that function; O(1) for any other operator.
    fn run_lazy_set_operands(
        &mut self,
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        if crate::runtime::is_set_operator(op) || crate::runtime::utils::is_set_relation_op(op) {
            self.run_unread_set_operands(left, right)?;
        }
        Ok(())
    }
}

/// Whether `coerce_numeric_bridge_value` would do anything to this operand
/// — i.e. whether it is an object that must be numified through a method
/// (`Numeric`/`Bridge`, or a `Match`'s matched text) or a container cell
/// that must be read through first. Every other operand (the hot
/// `Int`/`Num`/`Rat` path) the bridge hands straight back.
pub(super) fn value_needs_numeric_bridge(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Instance { .. } | ValueView::ContainerRef(_) | ValueView::Package(_)
    )
}

/// The kinds of number the built-in infix candidates tell apart.
#[derive(Clone, Copy, PartialEq, Eq)]
enum RealKind {
    Int,
    Rational,
    Num,
}

impl RealKind {
    /// Whether a candidate more specific than `(Real, Real)` takes the two.
    // Cost: O(1).
    fn shares_a_candidate(self, other: Self) -> bool {
        self == other || (self != Self::Num && other != Self::Num)
    }
}

/// The kind of a number or of an object of a numeric subclass.
// Cost: O(1).
fn real_kind(value: &Value) -> Option<RealKind> {
    let payload = crate::builtins::native_base::numeric_subclass_payload(value);
    match payload.as_ref().unwrap_or(value).view() {
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => Some(RealKind::Int),
        ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..) => {
            Some(RealKind::Rational)
        }
        ValueView::Num(_) => Some(RealKind::Num),
        _ => None,
    }
}

/// Whether `value` is of a kind that arithmetic refuses: no list, text or
/// number, and no object with a coercion method of its own.
// Cost: O(1).
fn may_have_no_number(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Version { .. }
            | ValueView::Regex(_)
            | ValueView::RegexWithAdverbs { .. }
            | ValueView::Sub(_)
            | ValueView::Routine { .. }
    )
}

/// The string-context counterpart: an object whose class may define a user
/// `Stringy`/`Str`. `coerce_stringy_operand` hands every other shape back
/// untouched, so there is nothing to gain by routing them through it.
pub(super) fn value_needs_stringy_bridge(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Instance { .. } | ValueView::Package(_)
    ) || value.is_regex_shape()
}

/// `Real.Bridge` for the built-in numeric types is `self.Num`; `Num.Bridge`
/// is `self`. Anything that is not a built-in real number is handed back
/// untouched (it has already been through the operand bridge).
fn bridge_builtin_numeric(value: Value) -> Value {
    match value.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..)
        | ValueView::Bool(_) => Value::num(value.to_f64()),
        _ => value,
    }
}

/// The numeric operand `value` beside `other`: a Range is its count when
/// `other` is neither a number nor text that is one.
// Cost: O(1).
pub(super) fn range_beside(value: Value, other: &Value) -> Value {
    let is_moment = crate::builtins::arith::is_temporal_operand(other);
    let is_number = crate::vm::vm_comparison_ops::is_number(other)
        // A `Date` and a `DateTime` are no `Real`s.
        && (!is_moment
            || crate::builtins::arith::is_duration(other)
            || crate::builtins::arith::instance_instant_value(other).is_some());
    let numifies_later = !is_moment
        && matches!(
            other.descalarize().view(),
            ValueView::Str(_) | ValueView::Instance { .. }
        );
    if !value.descalarize().is_range() || is_number || numifies_later {
        return value;
    }
    Interpreter::range_as_number(value.descalarize())
}
