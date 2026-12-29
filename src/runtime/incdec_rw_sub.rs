//! `++`/`--` applied to something other than a named lvalue.
//!
//! Raku's `prefix:<++>` takes its argument `is rw`, so `++f()` is only legal
//! when `f` hands back a container: the call runs once, the compiler binds its
//! result (`compiler::expr_call_result`), and the container is stepped here. A
//! value is refused with the same `X::Multi::NoMatch` a bare `++42` raises.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, SubData, Value, ValueView};

/// The `X::Multi::NoMatch` Raku's `++`/`--` multi raises for an argument with
/// no container to write: `op` is the routine (`postfix:<++>`, ...), `arg`
/// the value passed (`None` when it is not at hand).
///
/// The message is Rakudo's `X::Multi::NoMatch.message` over the operator's
/// core candidates (`rakudo_candidates.txt`): the candidates whose parameter
/// accepts the argument, held in a fresh container, are listed in declaration
/// order as needing mutable arguments; the rest follow, sorted, as not
/// matching for other reasons.
// Cost: O(c log c), c = core candidates of `op`.
pub(crate) fn incdec_requires_mutable_error(op: &str, arg: Option<&Value>) -> RuntimeError {
    let candidates: Vec<&'static str> =
        crate::builtins::rakudo_candidates::core_sub_candidates(op)
            .iter()
            .map(|c| c.signature.strip_prefix(':').unwrap_or(c.signature))
            .collect();
    let Some(arg) = arg else {
        let mut msg = format!("Cannot resolve caller {op}(...); none of these signatures matches:");
        for cand in &candidates {
            msg.push_str("\n    ");
            msg.push_str(cand);
        }
        return crate::runtime::methods_signature_errors::make_no_match_error_with_message(msg);
    };
    let (rw, other): (Vec<&str>, Vec<&str>) = candidates
        .iter()
        .partition(|cand| first_param_accepts(cand, arg));
    let msg = format!(
        "Cannot resolve caller {op}({}); {}",
        crate::runtime::builtins_atomic_target::typed_arg_label(arg),
        crate::runtime::mutable_candidates::mutable_candidates_text(&rw, other)
    );
    crate::runtime::methods_signature_errors::make_no_match_error_with_message(msg)
}

/// Whether the first parameter of the signature gist `sig` (`(Int:D $a is rw
/// --> Int:D)`) accepts `arg` by type and definiteness. A native-typed `is rw`
/// parameter accepts any argument here: Rakudo's `Signature.ACCEPTS` of a
/// capture in a fresh `Scalar` does not unbox it, so `(int $a is rw)` is
/// listed as matching even a `Str:D`.
// Cost: O(t), t = length of the parameter's type name.
fn first_param_accepts(sig: &str, arg: &Value) -> bool {
    let Some(ty) = sig.trim_start_matches('(').split_whitespace().next() else {
        return false;
    };
    let (base, smiley) = match ty.rsplit_once(':') {
        Some((base, smiley @ ("D" | "U"))) => (base, Some(smiley)),
        _ => (ty, None),
    };
    if base.starts_with(|c: char| c.is_ascii_lowercase()) {
        return true;
    }
    let (arg_type, defined) = match arg.view() {
        ValueView::Package(name) => (name.to_string(), false),
        // An enum value is of its payload's type.
        ValueView::Enum { value, .. } => (
            crate::runtime::utils::value_type_name(&value.to_value()).to_string(),
            true,
        ),
        _ => (
            crate::runtime::utils::value_type_name(arg).to_string(),
            crate::runtime::types::value_is_defined(arg),
        ),
    };
    let definite_ok = match smiley {
        Some("D") => defined,
        Some("U") => !defined,
        _ => true,
    };
    definite_ok && Interpreter::type_matches(base, &arg_type)
}

impl Interpreter {
    /// The step of a cell that holds a machine-size `Int`, or `None` when the
    /// cell holds anything else or the result needs a bigger one: nothing was
    /// changed then.
    // Cost: O(1), plus the check of the cell's constraint.
    fn step_int_cell(
        &mut self,
        label: Option<&Value>,
        operand: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::ContainerRef(cell) = operand.view() else {
            return None;
        };
        let ValueView::Str(label) = label?.view() else {
            return None;
        };
        let current = cell.load();
        let old = current.as_int()?;
        let new = if label.contains("++") {
            old.checked_add(1)?
        } else {
            old.checked_sub(1)?
        };
        let is_prefix = label.starts_with("prefix");
        let new = Value::int(new);
        Some(
            self.coerce_container_cell_store(&cell, new.clone())
                .map(|stored| {
                    cell.store(stored);
                    if is_prefix { new } else { current }
                }),
        )
    }

    /// `__mutsu_incdec_nomatch(op_label, operand)`: `++`/`--` on an operand
    /// with no named lvalue shape (`$obj.&m(...)++`, `(EXPR)++`). Raku's
    /// operator takes the operand `is rw`, so what decides is whether the
    /// operand evaluated to a container: step through it when it did (a
    /// `Scalar` cell or a `Proxy`), raise the `X::Multi::NoMatch` otherwise.
    // Cost: O(1) plus the `.succ`/`.pred` step.
    pub(crate) fn builtin_incdec_operand(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some(operand) = args.get(1) else {
            return self.builtin_incdec_nomatch(args);
        };
        if let Some(answer) = self.step_int_cell(args.first(), operand) {
            return answer;
        }
        let label = args
            .first()
            .map(Value::to_string_value)
            .unwrap_or_default();
        let is_inc = label.contains("++");
        let is_prefix = label.starts_with("prefix");
        let step = |this: &mut Self, current: &Value| {
            if is_inc {
                this.increment_value_smart(current)
            } else {
                this.decrement_value_smart(current)
            }
        };
        if operand.is_proxy_value() {
            let current = Self::normalize_incdec_source(self.auto_fetch_proxy(operand)?);
            let new = step(self, &current)?;
            self.store_proxy_lvalue(operand, new.clone())?;
            return Ok(if is_prefix { new } else { current });
        }
        if let ValueView::ContainerRef(cell) | ValueView::ContainerView(cell) = operand.view() {
            // An attribute bound to a missing element (`$!y := %h<new>`): the
            // step creates the element.
            let place = cell.load();
            if matches!(place.view(), ValueView::HashEntryRef { .. }) {
                return self.builtin_incdec_operand(&[Value::str(label), place]);
            }
            // An attribute bound to a Proxy (`$!y := $proxy`, then `$o.y++`).
            let held = operand.deref_container();
            if held.is_proxy_value() {
                return self.builtin_incdec_operand(&[Value::str(label), held]);
            }
            // An undefined old value is the zero the step starts from, as for
            // a variable operand (`my $a; $a++` is 0): `(BEGIN { $x })++`
            // hands out the static container, which holds `Any` (#20856).
            let current = Self::normalize_incdec_source(operand.clone().deref_container());
            let new = step(self, &current)?;
            let stored = self.coerce_container_cell_store(&cell, new.clone())?;
            cell.store(stored);
            return Ok(if is_prefix { new } else { current });
        }
        // The missing entry `%h.AT-KEY("a")` answers is created by the store.
        if let ValueView::HashEntryRef { .. } = operand.view() {
            let held = operand.hash_entry_read();
            // `%h<a> := $proxy`, then `.value++ for %h`.
            if held.is_proxy_value() {
                return self.builtin_incdec_operand(&[Value::str(label), held]);
            }
            let current = Self::normalize_incdec_source(held);
            let new = step(self, &current)?;
            if let Some(stored) = self.assign_lvalue_container(operand, new.clone()) {
                stored?;
                return Ok(if is_prefix { new } else { current });
            }
        }
        self.builtin_incdec_nomatch(args)
    }
}

/// [`Interpreter::routine_is_rw_capable`] asked of a routine code object
/// rather than its `FunctionDef`. A body-less code object (ADR-0019
/// C6e-3b) answers the `return-rw` question through its
/// `compiled_routine`, so it never has to be re-resolved by its declared
/// name — which may be lexical to another unit (an EVAL) or be the very
/// `&`-variable the call went through (#10965).
// Cost: O(1) for a declared rw / raw routine or a compiled routine;
// otherwise O(b), b = body AST nodes (the `return-rw` scan).
pub(crate) fn sub_is_rw_capable(data: &SubData) -> bool {
    data.is_rw
        || data.is_raw
        // A plain Block / pointy block hands back the container its tail
        // denotes (`my &b = { $x }; b() = 7`); a `sub` decontainerizes.
        || data.is_bare_block
        || data.compiled_code.as_ref().is_some_and(|cc| !cc.is_routine)
        || data
            .compiled_routine
            .as_ref()
            .is_some_and(|cf| cf.returns_container())
        || crate::opcode::body_uses_return_rw(&data.body)
}

/// The `X::Multi::NoMatch` a core infix raises for a named argument it has no
/// parameter for: `1 + 2 :adverb` calls `infix:<+>(1, 2, :adverb)`, and none of
/// the core candidates declares a named parameter. `op` is the routine
/// (`infix:<+>`), `args` the whole argument list, named pairs included.
// Cost: O(c + a), c = core candidates of `op`, a = arguments.
pub(crate) fn core_infix_named_argument_error(op: &str, args: &[Value]) -> RuntimeError {
    let labels: Vec<String> = args
        .iter()
        .map(|arg| match arg.view() {
            ValueView::Pair(key, _) => format!(":{key}"),
            _ => crate::runtime::builtins_atomic_target::typed_arg_label(arg),
        })
        .collect();
    let mut msg = format!(
        "Cannot resolve caller {op}({}); none of these signatures matches:",
        labels.join(", ")
    );
    for cand in crate::builtins::rakudo_candidates::core_sub_candidates(op) {
        msg.push_str("\n    ");
        msg.push_str(cand.signature.strip_prefix(':').unwrap_or(cand.signature));
    }
    crate::runtime::methods_signature_errors::make_no_match_error_with_message(msg)
}
