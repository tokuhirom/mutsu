//! The `nqp::ctx` family over [`EvalContext`]s: `ctx`, `ctxouter`,
//! `ctxcaller`, `ctxlexpad` and the lookups other ops share (split out of
//! `repl_compiler.rs`).

use super::*;

impl Interpreter {
    /// `nqp::ctx()`: the current frame's context.
    // Cost: O(v), v = variables visible in the current frame (the env is flattened into the snapshot).
    pub(crate) fn nqp_ctx(&mut self) -> Value {
        let depth = self.caller_env_stack_depth();
        // Inside `$*CTXSAVE.ctxsave` (called by `compiler_eval` below), the
        // caller of this frame is the unit that just ran, not whatever Rust
        // frame made the call.
        let caller = match self.eval.repl_compiler.ctxsave_unit {
            // A method call made from Rust may or may not push a caller
            // frame, depending on the dispatch path it takes.
            Some((unit, call_depth)) if depth == call_depth || depth == call_depth + 1 => {
                Some(unit)
            }
            _ => None,
        };
        let caller = caller.or_else(|| {
            let env = self.last_caller_env()?.flattened();
            let id = self.eval.repl_compiler.contexts.len();
            self.eval.repl_compiler.contexts.push(EvalContext {
                env,
                unit: Some(self.current_unit),
                ..EvalContext::default()
            });
            Some(id)
        });
        let env = self.env.flattened();
        let outers = self.env.enclosing_scopes();
        let static_id = self.running_code_static_id();
        self.eval.new_eval_context(EvalContext {
            env,
            caller,
            outers,
            static_id,
            unit: Some(self.current_unit),
            ..EvalContext::default()
        })
    }


    /// A context over `env`, as `nqp::p6getouterctx` answers it for the scope a
    /// closure captured: readable with `nqp::ctxlexpad` like any `nqp::ctx`,
    /// with no known caller.
    // Cost: O(v), v = variables visible in `env` (flattened into the snapshot).
    pub(crate) fn nqp_ctx_of_env(&mut self, env: &Env) -> Value {
        self.eval.new_eval_context(EvalContext {
            env: env.flattened(),
            unit: Some(self.current_unit),
            ..EvalContext::default()
        })
    }


    /// The env snapshot of the context `ctx` names, if it names one.
    // Cost: O(1).
    pub(crate) fn nqp_ctx_env(&self, ctx: &Value) -> Option<&Env> {
        let id = crate::runtime::repl_compiler::eval_context_id(ctx)?;
        self.eval.repl_compiler.contexts.get(id).map(|c| &c.env)
    }



    /// The static descriptor id of the bytecode chunk executing now.
    // Cost: O(1).
    fn running_code_static_id(&self) -> Option<u64> {
        if self.current_code == 0 {
            return None;
        }
        // SAFETY: `current_code` is the address of the `CompiledCode` the
        // dispatch loop is executing (set at the top of every dispatch); this
        // op runs synchronously inside that dispatch, where the chunk is an
        // ancestor stack frame's and therefore alive.
        let code = unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) };
        code.static_info.as_ref().map(|info| info.id)
    }

    /// The static descriptor id recorded for the context `ctx` names.
    // Cost: O(1).
    pub(crate) fn nqp_ctx_static_id(&self, ctx: &Value) -> Option<u64> {
        let id = crate::runtime::repl_compiler::eval_context_id(ctx)?;
        self.eval.repl_compiler.contexts.get(id)?.static_id
    }
}

impl crate::runtime::eval_state::EvalState {
    /// `nqp::ctxouter($ctx)`: the context of the scope enclosing `$ctx`'s
    /// frame (a closure's creating scope, then the program scope, then the
    /// empty outermost context), or null past the outermost.
    // Cost: O(v), v = variables visible in the enclosing scope (flattened into the snapshot).
    pub(crate) fn nqp_ctxouter(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some(ctx) = args
            .first()
            .and_then(crate::runtime::repl_compiler::eval_context_id)
            .and_then(|id| self.repl_compiler.contexts.get(id))
        else {
            return Err(RuntimeError::new("ctxouter needs an MVMContext"));
        };
        if ctx.top {
            return Ok(Value::NIL);
        }
        let outer = match ctx.outers.split_first() {
            Some((first, rest)) => EvalContext {
                env: first.to_env(),
                outers: rest.to_vec(),
                unit: ctx.unit,
                ..EvalContext::default()
            },
            None => EvalContext {
                top: true,
                ..EvalContext::default()
            },
        };
        Ok(self.new_eval_context(outer))
    }

    /// `nqp::ctxcaller($ctx)`: the context `$ctx`'s frame was called from, or
    /// `Mu` when that is not known.
    // Cost: O(1).
    pub(crate) fn nqp_ctxcaller(&mut self, args: &[Value]) -> Value {
        let caller = args
            .first()
            .and_then(crate::runtime::repl_compiler::eval_context_id)
            .and_then(|id| self.repl_compiler.contexts.get(id))
            .and_then(|ctx| ctx.caller);
        match caller {
            Some(id) => {
                let mut attrs = HashMap::new();
                attrs.insert(CONTEXT_ID_ATTR.to_string(), Value::int(id as i64));
                Value::make_instance(Symbol::intern(CONTEXT_CLASS), attrs)
            }
            None => Value::package(Symbol::intern("Mu")),
        }
    }

    /// The lexical `name` (`$x` / `@a` / ...) as `ctx` holds it, or as one of
    /// its callers does when `through_callers`.
    // Cost: O(m + c), m = chars of the name, c = caller contexts walked.
    pub(crate) fn nqp_ctx_lookup(
        &self,
        ctx: Option<&Value>,
        name: &str,
        through_callers: bool,
    ) -> Option<Value> {
        let key = name.strip_prefix('$').unwrap_or(name);
        let mut id = ctx.and_then(crate::runtime::repl_compiler::eval_context_id);
        while let Some(i) = id {
            let frame = self.repl_compiler.contexts.get(i)?;
            if let Some(v) = frame.env.get(key) {
                return Some(v.clone().into_deref());
            }
            id = if through_callers { frame.caller } else { None };
        }
        None
    }

    /// `nqp::ctxlexpad($ctx)`: the context's user lexicals, as a hash keyed by
    /// their sigiled names.
    // Cost: O(v), v = variables in the context.
    pub(crate) fn nqp_ctxlexpad(&mut self, args: &[Value]) -> Value {
        let mut pad = crate::value::ValueMap::default();
        if let Some(ctx) = args
            .first()
            .and_then(crate::runtime::repl_compiler::eval_context_id)
            .and_then(|id| self.repl_compiler.contexts.get(id))
        {
            for (key, value) in ctx.env.iter() {
                key.with_str(|name| {
                    if !crate::env::is_plain_user_lexical(name) {
                        return;
                    }
                    let spelled = if name.starts_with(['@', '%', '&']) {
                        name.to_string()
                    } else {
                        format!("${name}")
                    };
                    pad.insert(spelled, value.clone());
                });
            }
        }
        Value::hash(pad)
    }
}
