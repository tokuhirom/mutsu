//! Calling the closures of the sequence operator (`...`): the generator that
//! produces the next element and the endpoint matcher that stops it.
//!
//! Both are ordinary `Callable`s, so both run through the VM's value-call
//! path ([`Interpreter::vm_call_on_value`]), which executes the closure's own
//! `compiled_code`. Neither is ever re-compiled from its AST body: doing that
//! once per element cost one `Compiler::compile` per generated element (#10119).
//!
//! How many trailing elements a closure receives is Raku's `.count` of that
//! closure ([`SeqClosureCount`]), read once per sequence.
use super::*;
use crate::value::{SeqClosureCount, SeqGeneratorShape};

impl Interpreter {
    /// Raku's `.count` of a sequence generator/endpoint closure: the number of
    /// trailing elements each call receives, or all of them for a slurpy.
    // Cost: O(p), p = the closure's parameters (one signature read, done once per sequence).
    pub(super) fn sequence_closure_count(&self, callable: &Value) -> SeqClosureCount {
        let ValueView::Sub(data) = callable.view() else {
            return SeqClosureCount::Fixed(1);
        };
        let sig = self.sub_signature_value(&data);
        match crate::value::signature::extract_sig_info(&sig)
            .map(|info| crate::runtime::methods_signature_candidates::signature_positional_count(&info))
        {
            Some(Some(n)) => SeqClosureCount::Fixed(usize::try_from(n).unwrap_or(0)),
            Some(None) => SeqClosureCount::All,
            None => SeqClosureCount::Fixed(1),
        }
    }

    /// Whether the endpoint closure matches `candidate`, the element that would
    /// follow `before` (every element so far). A closure taking more elements
    /// than exist yet is not consulted, as in Rakudo.
    // Cost: O(c) + one closure call, c = elements passed (the closure's count, or every element so far for a slurpy).
    pub(super) fn sequence_endpoint_matches(
        &mut self,
        endpoint: &Value,
        count: SeqClosureCount,
        before: &[Value],
        candidate: &Value,
    ) -> Result<bool, RuntimeError> {
        let tail = match count {
            SeqClosureCount::All => before,
            SeqClosureCount::Fixed(0) => &[],
            SeqClosureCount::Fixed(n) if before.len() + 1 < n => return Ok(false),
            SeqClosureCount::Fixed(n) => &before[before.len() + 1 - n..],
        };
        let mut args = Vec::with_capacity(tail.len() + 1);
        args.extend(tail.iter().cloned());
        if count != SeqClosureCount::Fixed(0) {
            args.push(candidate.clone());
        }
        let matched = match self.vm_call_on_value(endpoint.clone(), args, None) {
            Ok(v) => v,
            Err(e) if e.is_value_exit() => e.return_value.unwrap(),
            Err(e) => return Err(e),
        };
        Ok(matched.truthy())
    }

    /// How a sequence generator is called, decided once per sequence: a named
    /// routine (`&infix:<+>`, a user `sub`) takes its arity from every
    /// registered candidate; any other closure takes its `.count`.
    /// A routine without one, which is built in, answers its `.count` too.
    // Cost: O(f + p), f = registered functions (one scan per sequence), p = the closure's parameters.
    pub(crate) fn sequence_generator_shape(&mut self, generator: &Value) -> SeqGeneratorShape {
        let (package, name) = match generator.view() {
            ValueView::Sub(data) => (data.package.resolve(), data.name.resolve()),
            ValueView::Routine { package, name, .. } => (package.resolve(), name.resolve()),
            _ => return SeqGeneratorShape::Closure(SeqClosureCount::Fixed(1)),
        };
        self.materialize_pending_code_name(&format!("&{}", name.trim_start_matches('&')));
        if matches!(generator.view(), ValueView::Routine { .. })
            || self.types.sequence_has_registered_routine(&package, &name)
        {
            match self.types.sequence_routine_shape(&package, &name) {
                Some(shape) => shape,
                None => self.sequence_builtin_shape(generator),
            }
        } else {
            SeqGeneratorShape::Closure(self.sequence_closure_count(generator))
        }
    }

    /// How a built-in routine is called as a generator, from its `.count`.
    // Cost: O(1).
    fn sequence_builtin_shape(&mut self, generator: &Value) -> SeqGeneratorShape {
        let count = self.call_method_with_values(generator.clone(), "count", Vec::new());
        match count.ok().and_then(|n| n.as_int()) {
            Some(n) => SeqGeneratorShape::RoutineFixed(usize::try_from(n).unwrap_or(0)),
            None => SeqGeneratorShape::RoutineSlurpy { min_arity: 0 },
        }
    }

    /// Produce the next element of a closure-based sequence given the current
    /// element `history`. Returns `Ok(Some(v))` for the next value, or
    /// `Ok(None)` when the generator signalled termination (`last`, or a
    /// suppressed error).
    ///
    /// This is the single per-element step shared by the initial generation
    /// loop in `eval_sequence` and the on-demand extension of an infinite
    /// closure sequence (`Interpreter::extend_closure_sequence`).
    // Cost: O(c) + one generator call, c = elements passed (the generator's count, or the whole history for a slurpy).
    pub(crate) fn sequence_closure_step(
        &mut self,
        generator: &Value,
        history: &[Value],
        shape: SeqGeneratorShape,
        suppress_generator_error: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let routine_args = match shape {
            SeqGeneratorShape::Closure(count) => {
                // At most `count` trailing elements; fewer when the history is
                // shorter (Rakudo trims its tail to the count), so a closure
                // whose parameters are optional (`{ ++$i } ... *` with no
                // seeds) is called with what exists and a required one fails
                // in the binder.
                let tail = match count {
                    SeqClosureCount::All => history,
                    SeqClosureCount::Fixed(n) => &history[history.len().saturating_sub(n)..],
                };
                let args = tail.iter().map(crate::runtime::sequence::normalize_sequence_arg).collect();
                let result = self.vm_call_on_value(generator.clone(), args, None);
                return sequence_step_result(result, suppress_generator_error);
            }
            SeqGeneratorShape::RoutineFixed(arity) => {
                collect_sequence_args_fixed(history, arity)
            }
            SeqGeneratorShape::RoutineSlurpy { min_arity } => {
                collect_sequence_args_slurpy(history, min_arity)
            }
        };
        let result = match generator.view() {
            ValueView::Sub(data) => {
                let name = data.name.resolve();
                self.call_function(name.strip_prefix('&').unwrap_or(&name), routine_args)
            }
            _ => self.call_sub_value(generator.clone(), routine_args),
        };
        sequence_step_result(result, suppress_generator_error)
    }





}

fn sequence_step_result(
    result: Result<Value, RuntimeError>,
    suppress_generator_error: bool,
) -> Result<Option<Value>, RuntimeError> {
    // The element is the value: a block that ends in a variable hands out its
    // container, which no endpoint comparison would match.
    match result {
        Ok(v) => Ok(Some(v.into_deref())),
        Err(e) if e.is_value_exit() => Ok(e.return_value.map(Value::into_deref)),
        Err(e) if e.is_last() => Ok(None),
        Err(_e) if suppress_generator_error => Ok(None),
        Err(e) => Err(e),
    }
}

/// The last `arity` terms, or all of them while there are fewer: a routine
/// that needs more refuses the call itself.
// Cost: O(a), a = `arity`.
fn collect_sequence_args_fixed(result: &[Value], arity: usize) -> Vec<Value> {
    result[result.len().saturating_sub(arity)..]
        .iter()
        .map(crate::runtime::sequence::normalize_sequence_arg)
        .collect()
}

fn collect_sequence_args_slurpy(result: &[Value], min_arity: usize) -> Vec<Value> {
    if result.len() >= min_arity {
        return result.iter().map(crate::runtime::sequence::normalize_sequence_arg).collect();
    }
    let mut args = vec![Value::NIL; min_arity - result.len()];
    args.extend(result.iter().map(crate::runtime::sequence::normalize_sequence_arg));
    args
}

impl crate::runtime::type_state::TypeState {
    /// The arity of a named-routine generator, from every registered candidate,
    /// or `None` without one. The caller registered what was deferred under
    /// the name.
    fn sequence_routine_shape(&self, package: &str, name: &str) -> Option<SeqGeneratorShape> {
        let name = name.strip_prefix('&').unwrap_or(name);
        if name.starts_with("prefix:<") || name.starts_with("postfix:<") {
            return Some(SeqGeneratorShape::RoutineFixed(1));
        }
        if name.starts_with("infix:<") && self.sequence_has_registered_routine(package, name) {
            return Some(SeqGeneratorShape::RoutineFixed(2));
        }

        let local_prefix = format!(
            "{}/",
            crate::qualified::qualified_text(package, name).as_str()
        );
        let global_prefix = format!("GLOBAL::{name}/");
        let mut fixed_arity = 0usize;
        let mut slurpy_min: Option<usize> = None;

        for (key, def) in self.routines().functions.iter_materialized() {
            let key_s = key.resolve();
            let loose_match = key_s.contains(&format!("::{name}/"));
            if !key_s.starts_with(&local_prefix)
                && !key_s.starts_with(&global_prefix)
                && !loose_match
            {
                continue;
            }

            let mut positional_non_slurpy = 0usize;
            let mut has_slurpy = false;
            if def.param_defs.is_empty() {
                positional_non_slurpy = def.params.len();
            } else {
                for pd in def.param_defs.iter() {
                    if pd.named {
                        continue;
                    }
                    if pd.slurpy {
                        has_slurpy = true;
                    } else {
                        positional_non_slurpy += 1;
                    }
                }
            }

            if has_slurpy {
                slurpy_min = Some(match slurpy_min {
                    Some(existing) => existing.max(positional_non_slurpy),
                    None => positional_non_slurpy,
                });
            } else {
                fixed_arity = fixed_arity.max(positional_non_slurpy);
            }
        }

        if let Some(min) = slurpy_min {
            Some(SeqGeneratorShape::RoutineSlurpy { min_arity: min })
        } else if fixed_arity > 0 {
            Some(SeqGeneratorShape::RoutineFixed(fixed_arity))
        } else {
            None
        }
    }

    fn sequence_has_registered_routine(&self, package: &str, name: &str) -> bool {
        let name = name.strip_prefix('&').unwrap_or(name);
        let local_prefix = format!(
            "{}/",
            crate::qualified::qualified_text(package, name).as_str()
        );
        let global_prefix = format!("GLOBAL::{name}/");
        // Candidate keys (`name/…`): a deferred plain routine has none.
        self.routines().functions.keys_materialized().any(|key| {
            let ks = key.resolve();
            ks.starts_with(&local_prefix)
                || ks.starts_with(&global_prefix)
                || ks.contains(&format!("::{name}/"))
        })
    }
}
