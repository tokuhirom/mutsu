//! Whether a sunk statement call's value runs its user `sink` method
//! (`OpCode::SinkPopCall`, #11537).
//!
//! Rakudo sinks the object a call hands back. A routine that is not `is rw`
//! or `is raw` decontainerizes its implicit result, so `sub g { $x }; g;`
//! runs `$x`'s `sink`; a routine that hands back a container (`is rw`,
//! `return-rw`, `return $x`) is not sunk through. mutsu's call result carries
//! no container, so the answer comes from the callee's declaration
//! (`RoutineBodyFacts::result_is_decontainerized` and the traits), asked only
//! once the value has a user `sink` to run.

use crate::opcode::{CompiledCode, OpCode};
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

impl Interpreter {
    /// Whether the value on the stack top, the result of a statement call to
    /// the routine named by constant `name_idx`, runs its user `sink` method.
    /// `false` for a value without one, for a multi with a
    /// candidate that hands back a container and for a routine that does.
    // Cost: O(1) when the value has no user `sink` (a tag probe, then one
    // method-table lookup for an instance); otherwise O(d) for the method
    // lookup, d = MRO depth, plus one routine lookup by name; a multi adds
    // O(c) for its c candidates.
    pub(crate) fn sunk_call_result_runs_sink(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
    ) -> bool {
        let Some(value) = self.stack.last() else {
            return false;
        };
        let value = value.clone();
        // A composed aggregate's roles may supply `sink` (#21224).
        let value = Self::aggregate_current_view(&value).unwrap_or(value);
        let has_user_sink = match value.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method(class_name.as_str(), "sink")
                    || self.user_find_method_declares(&value)
            }
            _ => value.is_mixin_value() && self.types.mixin_composes_method(&value, "sink"),
        };
        if !has_user_sink {
            return false;
        }
        // An itemized aggregate came out of a `$` container (`my $r = [1, 2]
        // but R; $r`): rakudo does not sink a `Scalar` holding an `Iterable`
        // that a routine hands back, where a fresh one it `return`s is sunk
        // (#16522).
        if value_is_itemized_aggregate(&value) {
            return false;
        }
        let name = code.constants[name_idx as usize].to_string_value();
        // A routine a block's or unit's `use` bound in its lexical import set
        // (a `sub EXPORT` hook's `'&slack' => &trampoline`) is reached through
        // the `LexImportCall` that precedes the call, not the registry: its
        // declaration travels with the binding (#16331).
        if let Some(crate::opcode::OpCode::LexImportCall { chain_idx }) =
            ip.checked_sub(2).and_then(|at| code.ops.get(at))
            && let Some(chain) = code.lexical_import_chains.get(*chain_idx as usize)
            && let Some(binding) = self
                .module
                .lexical_import_binding(chain, crate::symbol::Symbol::intern(&name))
        {
            return match binding {
                crate::runtime::lexical_imports::LexicalImport::Code(callable) => {
                    match callable.view() {
                        ValueView::Sub(data) => {
                            !data.is_rw
                                && !crate::opcode::body_uses_return_rw(&data.body)
                                && if data.is_raw {
                                    crate::ast::result_decont::raw_result_is_fresh_call(&data.body)
                                } else {
                                    crate::ast::result_decont::result_is_decontainerized(
                                        &data.param_defs,
                                        &data.body,
                                    )
                                }
                        }
                        _ => false,
                    }
                }
                crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                    sinks_declared_result(&def)
                }
            };
        }
        if let Some(def) = self.resolve_function(&name) {
            return sinks_declared_result(&def);
        }
        // A multi: the candidate that ran is not known here, so the result is
        // sunk when every candidate hands back a fresh value. A mixed set (one
        // `is rw` candidate) stays unsunk, the conservative answer.
        let candidates = self.resolve_all_multi_candidates(&name);
        if !candidates.is_empty() {
            return candidates.iter().all(|def| sinks_declared_result(def));
        }
        if name == "await" {
            return true;
        }
        self.code_variable_named(code, name_idx, &name)
            .is_some_and(|callable| sinks_code_result(&callable))
    }

    /// The code object in the variable `&name` that a statement call to the
    /// constant `name_idx` ran, if it ran one.
    // Cost: one code variable lookup by name.
    fn code_variable_named(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        name: &str,
    ) -> Option<crate::value::Value> {
        self.lexical_amp_override_for_call(code, name_idx)
            .or_else(|| self.lexical_amp_var_callable(Some(code), name))
    }
}

/// Whether `value`, or the aggregate a mixin wraps, is an Array/List/Hash
/// carrying the item mark a `$` container gives it.
// Cost: O(m), m = nesting depth of mixins.
fn value_is_itemized_aggregate(value: &crate::value::Value) -> bool {
    match value.view() {
        ValueView::Mixin(inner, _) => value_is_itemized_aggregate(inner),
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Hash(_) => value.hash_is_itemized(),
        ValueView::Instance { .. } => value.instance_is_itemized(),
        _ => false,
    }
}

/// Whether a call of the code object `callable` hands its caller a fresh value
/// (not a container) that gets sunk: a block does whose last statement is a call,
/// a `sub` as a declared routine does.
// Cost: O(n), n = size of the body.
fn sinks_code_result(callable: &crate::value::Value) -> bool {
    let ValueView::Sub(data) = callable.view() else {
        return false;
    };
    if data.is_rw || data.is_raw || crate::opcode::body_uses_return_rw(&data.body) {
        return false;
    }
    if crate::runtime::utils::value_type_name(callable) == "Block" {
        return matches!(
            crate::ast::last_value_stmt(&data.body, crate::ast::TailSkip::Markers),
            Some(crate::ast::Stmt::Expr(
                crate::ast::Expr::Call { .. } | crate::ast::Expr::MethodCall { .. }
            ))
        );
    }
    crate::ast::result_decont::result_is_decontainerized(&data.param_defs, &data.body)
}

/// Whether a call of `def` hands its caller a fresh value (not a
/// container) that gets sunk.
// Cost: O(1) after the routine's body facts are computed once.
fn sinks_declared_result(def: &crate::ast::FunctionDef) -> bool {
    !def.is_rw && {
        let facts = crate::runtime::Interpreter::routine_body_facts(def);
        !facts.uses_return_rw
            && if def.is_raw {
                facts.result_is_fresh_call
            } else {
                facts.result_is_decontainerized
            }
    }
}

impl Interpreter {
    /// Whether the value a sunk statement call to `sink_call` (a
    /// `SinkPopCall`'s callee; `None` for any other sink) handed back may
    /// explode: not when the callee is a code-variable block that hands back
    /// its last statement's container, which sinks nothing inside it --
    /// except under `use fatal` (so inside a `try`), where the container is
    /// sunk too. Asked only for a value that would explode (an unhandled
    /// Failure, an unsuccessful Proc).
    // Cost: O(1) for `None` or under `use fatal`; otherwise
    // `sunk_call_result_is_block_container`'s callee lookup.
    pub(crate) fn sink_call_may_explode(
        &mut self,
        code: &CompiledCode,
        sink_call: Option<u32>,
    ) -> bool {
        match sink_call {
            None => true,
            Some(name_idx) => {
                self.module.lexical_fatal_mode
                    || (!sunk_require_is_quiet(code, name_idx)
                        && !self.sunk_call_result_is_block_container(code, name_idx))
            }
        }
    }

    /// Whether a sunk statement call to the code variable `&name` hands back
    /// the container of its last statement, so the value inside it (a stored
    /// `Failure`, an unsuccessful `Proc`) is not sunk: `my &c = { $z = f() };
    /// c();` throws nothing, where `sub s { $z = f() }; s()` does.
    // Cost: O(k) in the callee's trailing marker statements, plus one code
    // variable lookup by name.
    pub(crate) fn sunk_call_result_is_block_container(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> bool {
        let name = code.constants[name_idx as usize].to_string_value();
        let Some(callable) = self.code_variable_named(code, name_idx, &name) else {
            return false;
        };
        let ValueView::Sub(data) = callable.view() else {
            return false;
        };
        data.compiled_routine.is_none()
            && crate::runtime::utils::value_type_name(&callable) == "Block"
            && crate::ast::result_decont::block_result_is_container(&data.body)
    }

    /// The code object the call at `ip` is about to run, when the statement
    /// drops what it answers.
    // Cost: O(1).
    #[inline]
    pub(super) fn callee_of_sunk_call(
        &self,
        code: &CompiledCode,
        ip: usize,
        arity: u32,
    ) -> Option<Value> {
        if !matches!(
            code.ops.get(ip + 1),
            Some(OpCode::SinkPopKeepProxy(_, _, true))
        ) {
            return None;
        }
        let at = self.stack.len().checked_sub(arity as usize + 1)?;
        self.stack.get(at).cloned()
    }

    /// [`Self::read_sunk_block_answer`] for `&name()` as a statement.
    // Cost: O(1) unless the answer is a container; then one lookup of the code
    // variable by name, plus `read_sunk_block_answer`.
    pub(super) fn read_sunk_code_var_answer(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
    ) {
        if matches!(
            code.ops.get(ip + 1),
            Some(OpCode::SinkPopKeepProxy(_, _, true))
        ) && self.stack.last().is_some_and(Value::is_container_ref)
        {
            let name = code.constants[name_idx as usize].to_string_value();
            if let Some(callee) = self.code_variable_named(code, name_idx, &name) {
                self.read_sunk_block_answer(&callee);
            }
        }
    }

    /// `$c()` as a statement sinks the value of a variable the block hands
    /// back (#24885). An `is rw` / `is raw` routine and one that uses
    /// `return-rw` answer the container itself, which is not sunk, and neither
    /// is a readonly parameter a routine answers.
    // Cost: O(1) unless the answer is a container; then O(n), n = size of the
    // callee's body.
    pub(super) fn read_sunk_block_answer(&mut self, callee: &Value) {
        let Some(answer) = self.stack.last_mut() else {
            return;
        };
        if !matches!(answer.view(), ValueView::ContainerRef(_)) {
            return;
        }
        let callee = callee.deref_container();
        if let ValueView::Sub(data) = callee.view()
            && !data.is_rw
            && !data.is_raw
            && !crate::opcode::body_uses_return_rw(&data.body)
            && (crate::runtime::utils::value_type_name(&callee) == "Block"
                || crate::ast::result_decont::result_is_decontainerized(
                    &data.param_defs,
                    &data.body,
                ))
        {
            *answer = answer.deref_container().deitemize_element();
        }
    }
}

/// Whether the sunk call is a `require` statement, whose `Failure` (a
/// computed `require ::($n)` of a module that declares no `$n`) stays
/// quiet in sink context as rakudo's does: only using the value, or a
/// `try` (`use fatal`), throws `No such symbol` (#22572).
// Cost: O(1), one constant read.
fn sunk_require_is_quiet(code: &CompiledCode, name_idx: u32) -> bool {
    code.constants[name_idx as usize].to_string_value() == "require"
}
