//! `nqp::getcomp("Raku")` and the context protocol a persistent REPL is built
//! on (ADR-0122).
//!
//! Rakudo's own `REPL`, and the ecosystem sandboxes copied from it (CodeUnit,
//! Jupyter::Kernel, Text::CodeProcessing), all keep one session alive the
//! same way:
//!
//! ```raku
//! my $*CTXSAVE  := self;          # an object with a `ctxsave` method
//! my $*MAIN_CTX := $context;      # what the previous line left behind
//! my $value := $compiler.eval($code, :outer_ctx($context));
//! $context := $*MAIN_CTX;         # set by ctxsave, run from the unit's mainline
//!
//! method ctxsave { $*MAIN_CTX := nqp::ctxcaller(nqp::ctx); $*CTXSAVE := 0 }
//! ```
//!
//! mutsu has no first-class lexical frame, so a context here is an
//! [`EvalContext`] held in a per-interpreter side table and named from Raku by
//! a `BOOTContext` instance carrying its index. What it captures is what the
//! next line has to see:
//!
//! * `env` — the unit's final environment, taken right after its mainline ran
//!   and before `EVAL`'s rollback drops its `my` lexicals
//!   (`parse_and_eval_with_operators`). Seeding the next unit's env from it is
//!   what makes `my $a = 42` then `$a` work.
//! * `routines` / `infix_ops` — the lexical subs (operators included) the unit
//!   declared. `EVAL` rolls the routine registry back when it returns, so a
//!   later line would lose them; they are re-installed around each unit that
//!   runs in the context, and rolled back after it again, so they never leak
//!   into the host program.
//!
//! Classes and other package-scoped declarations need nothing: `EVAL` already
//! keeps those, as rakudo does.

use super::*;
use crate::runtime::repl_compiler_prelude::{REPL_CLASS_PRELUDE, REPL_COMPILER_PRELUDE};

/// Class name of the Raku-visible handle on an [`EvalContext`] (rakudo's
/// `nqp::ctx` answers a `BOOTContext` too).
const CONTEXT_CLASS: &str = "BOOTContext";
/// The file the `Perl6::Compiler` and `REPL` classes' code reports, and the
/// compilation unit it belongs to: rakudo's own, where those classes live.
const REPL_SETTING_FILE: &str = "SETTING::src/core.c/REPL.rakumod";
/// Attribute carrying the side-table index. Hidden by the `__mutsu_` prefix.
const CONTEXT_ID_ATTR: &str = "__mutsu_ctx_id";

/// One lexical context a later evaluation can be compiled inside.
#[derive(Clone, Default)]
pub(crate) struct EvalContext {
    env: Env,
    /// Where `nqp::ctxcaller` of this context leads, when known.
    caller: Option<usize>,
    /// The scopes enclosing the frame, innermost first, as they stood when
    /// `nqp::ctx` ran (what `nqp::ctxouter` walks).
    outers: Vec<crate::env::OuterScope>,
    /// The outermost context (rakudo's setting): `nqp::ctxouter` of it is null.
    top: bool,
    routines: Vec<(Symbol, Arc<FunctionDef>)>,
    infix_ops: Vec<(String, HashSet<Symbol>)>,
    /// The compilation unit the frame belongs to: a unit compiled in this
    /// context is compiled inside it, and sees what it declared and merged.
    unit: Option<Symbol>,
}

/// What one compilation unit left behind, recorded by the EVAL pipeline when
/// [`ReplCompilerState::capture_request`] is armed.
pub(crate) struct UnitCapture {
    pub(crate) env: Env,
    /// The unit's own name (`EVAL_<n>`).
    pub(crate) unit: Symbol,
    pub(crate) routines: Vec<(Symbol, Arc<FunctionDef>)>,
    pub(crate) infix_ops: Vec<(String, HashSet<Symbol>)>,
}

/// The routine table and the user-operator table, as one unit started.
type CaptureBase = (
    Arc<crate::runtime::function_table::FunctionTable>,
    Arc<HashMap<String, HashSet<Symbol>>>,
);

#[derive(Default)]
pub(crate) struct ReplCompilerState {
    // TODO: contexts are never freed. A REPL creates one per line, which is
    // fine for an interactive session, but a long-running sandbox grows
    // without bound; a weak handle (or GC-traced context values) would let
    // an unreachable context go.
    contexts: Vec<EvalContext>,
    /// Armed by `compiler_eval` for exactly the next compilation unit: the
    /// EVAL pipeline takes it just before running the unit's mainline, so an
    /// `EVAL` nested inside that mainline never sees it.
    pub(crate) capture_request: bool,
    /// `block_scope_depth` of the armed unit's body while it runs.
    capture_depth: Option<usize>,
    pub(crate) captured: Option<UnitCapture>,
    /// The routine registry and user-operator table as they stood when the
    /// unit started, which the capture diffs against.
    capture_base: Option<CaptureBase>,
    /// While `$*CTXSAVE.ctxsave` runs: the unit context it should hand back,
    /// and the `caller_env_stack` depth the call was made from.
    ctxsave_unit: Option<(usize, usize)>,
    compiler: Option<Value>,
    /// Compiler objects registered by `nqp::bindcomp` under a language other
    /// than `Raku` (whose compiler is `compiler`), for `nqp::getcomp`.
    bound_compilers: HashMap<String, Value>,
    /// The units REPL sessions ran (`runtime::repl_session_scope`).
    pub(crate) session_units: HashSet<Symbol>,
    /// The caller cells `compiler_eval` seeded into the unit it is running
    /// (#16977): run-time bindings for the callbacks the unit calls, which
    /// the unit's own undeclared-variable check does not count.
    seeded_hidden: HashSet<Symbol>,
}

impl Interpreter {
    fn new_eval_context(&mut self, ctx: EvalContext) -> Value {
        let id = self.eval.repl_compiler.contexts.len();
        self.eval.repl_compiler.contexts.push(ctx);
        let mut attrs = HashMap::new();
        attrs.insert(CONTEXT_ID_ATTR.to_string(), Value::int(id as i64));
        Value::make_instance(Symbol::intern(CONTEXT_CLASS), attrs)
    }

    fn eval_context_id(value: &Value) -> Option<usize> {
        match value.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!(CONTEXT_CLASS) => attributes
                .as_map()
                .get(CONTEXT_ID_ATTR)
                .map(|v| crate::runtime::to_int(v) as usize),
            _ => None,
        }
    }

    /// Register the `Perl6::Compiler` and `REPL` classes, once.
    pub(crate) fn ensure_repl_compiler_prelude(&mut self) -> Result<(), RuntimeError> {
        if self.has_class("Perl6::Compiler") {
            return Ok(());
        }
        // The core `REPL` class is skipped when the program declared its own
        // `REPL` (a `role REPL` in the REPL distribution): that name is theirs.
        let own_repl = self.has_class("REPL") || self.registry().roles.contains_key("REPL");
        let sources: &[&str] = if own_repl {
            &[REPL_COMPILER_PRELUDE]
        } else {
            &[REPL_COMPILER_PRELUDE, REPL_CLASS_PRELUDE]
        };
        // The classes are the setting's, as rakudo's `REPL.rakumod` is: their
        // methods belong to a unit of their own, not to whichever unit first
        // asked for a compiler. A unit `Perl6::Compiler.eval` runs is compiled
        // from inside `eval`, so what that unit declared or merged would
        // otherwise be in scope for every REPL line (#17087).
        let saved_file = self.env.get("?FILE").cloned();
        self.env
            .insert("?FILE".to_string(), Value::str_from(REPL_SETTING_FILE));
        let saved_source_file =
            crate::parser::set_parser_source_file(Some(REPL_SETTING_FILE.to_string()));
        let mut result = Ok(());
        for source in sources {
            result = crate::runtime::prelude_source::parse_prelude_source(source).and_then(
                |(stmts, _)| {
                    let saved_package = self.current_package();
                    self.set_current_package("GLOBAL".to_string());
                    let result = self.eval_block_value(&stmts);
                    self.set_current_package(saved_package);
                    result.map(|_| ())
                },
            );
            if result.is_err() {
                break;
            }
        }
        crate::parser::set_parser_source_file(saved_source_file);
        match saved_file {
            Some(file) => {
                self.env.insert("?FILE".to_string(), file);
            }
            None => {
                self.env.remove("?FILE");
            }
        }
        result
    }

    /// `nqp::bindcomp($name, $compiler)`: register `$compiler` as the
    /// compiler object of language `$name`, which `nqp::getcomp($name)` then
    /// answers. Binding `Raku` replaces the built-in compiler object. Answers
    /// `$compiler`.
    // Cost: O(n), n = chars of the name (hashed).
    pub(crate) fn nqp_bindcomp(&mut self, args: &[Value]) -> Value {
        let name = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        let compiler = args.get(1).cloned().unwrap_or(Value::NIL);
        if name == "Raku" {
            self.eval.repl_compiler.compiler = Some(compiler.clone());
        } else {
            self.eval.repl_compiler
                .bound_compilers
                .insert(name, compiler.clone());
        }
        compiler
    }

    /// `nqp::getcomp($name)`: the compiler object for `Raku`, one registered
    /// by `nqp::bindcomp`, or null (as `nqp::null` answers it) for any other
    /// language.
    // Cost: O(1) after the first call, which parses and registers the prelude once.
    pub(crate) fn nqp_getcomp(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let name = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        // rakudo registers its compiler under `Raku` alone; the old `perl6`
        // name that sandboxes still try as a fallback answers null there too.
        if name != "Raku" {
            return Ok(self
                .eval.repl_compiler
                .bound_compilers
                .get(&name)
                .cloned()
                .unwrap_or(Value::NIL));
        }
        if let Some(compiler) = &self.eval.repl_compiler.compiler {
            return Ok(compiler.clone());
        }
        self.ensure_repl_compiler_prelude()?;
        // The attributes the prelude class declares (`parsegrammar`/`parseactions`).
        let mut attrs = HashMap::new();
        attrs.insert("parsegrammar".to_string(), Value::NIL);
        attrs.insert("parseactions".to_string(), Value::NIL);
        let compiler = Value::make_instance(Symbol::intern("Perl6::Compiler"), attrs);
        self.eval.repl_compiler.compiler = Some(compiler.clone());
        Ok(compiler)
    }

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
            let env = self.caller_env_stack.last()?.flattened();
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
        self.new_eval_context(EvalContext {
            env,
            caller,
            outers,
            unit: Some(self.current_unit),
            ..EvalContext::default()
        })
    }

    /// `nqp::ctxouter($ctx)`: the context of the scope enclosing `$ctx`'s
    /// frame (a closure's creating scope, then the program scope, then the
    /// empty outermost context), or null past the outermost.
    // Cost: O(v), v = variables visible in the enclosing scope (flattened into the snapshot).
    pub(crate) fn nqp_ctxouter(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some(ctx) = args
            .first()
            .and_then(Self::eval_context_id)
            .and_then(|id| self.eval.repl_compiler.contexts.get(id))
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

    /// A context over `env`, as `nqp::p6getouterctx` answers it for the scope a
    /// closure captured: readable with `nqp::ctxlexpad` like any `nqp::ctx`,
    /// with no known caller.
    // Cost: O(v), v = variables visible in `env` (flattened into the snapshot).
    pub(crate) fn nqp_ctx_of_env(&mut self, env: &Env) -> Value {
        self.new_eval_context(EvalContext {
            env: env.flattened(),
            unit: Some(self.current_unit),
            ..EvalContext::default()
        })
    }

    /// `nqp::ctxcaller($ctx)`: the context `$ctx`'s frame was called from, or
    /// `Mu` when that is not known.
    // Cost: O(1).
    pub(crate) fn nqp_ctxcaller(&mut self, args: &[Value]) -> Value {
        let caller = args
            .first()
            .and_then(Self::eval_context_id)
            .and_then(|id| self.eval.repl_compiler.contexts.get(id))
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

    /// The env snapshot of the context `ctx` names, if it names one.
    // Cost: O(1).
    pub(crate) fn nqp_ctx_env(&self, ctx: &Value) -> Option<&Env> {
        let id = Self::eval_context_id(ctx)?;
        self.eval.repl_compiler.contexts.get(id).map(|c| &c.env)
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
        let mut id = ctx.and_then(Self::eval_context_id);
        while let Some(i) = id {
            let frame = self.eval.repl_compiler.contexts.get(i)?;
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
            .and_then(Self::eval_context_id)
            .and_then(|id| self.eval.repl_compiler.contexts.get(id))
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

    /// `__mutsu_compiler_eval($code, $outer_ctx, $ctxsave)` — the Rust half of
    /// `Perl6::Compiler.eval` (see the module docs for the protocol).
    // Cost: O(1) to recognize the name; a match costs what `compiler_eval` states.
    pub(crate) fn try_repl_compiler_builtin(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name == "__mutsu_comp_lang" {
            // `$?LANG`: see `parser::primary::var::scalar`.
            return Some(Ok(crate::runtime::slang_activation::comp_lang_instance()));
        }
        if name != "__mutsu_compiler_eval" {
            return None;
        }
        let code = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        let outer = args.get(1).and_then(Self::eval_context_id);
        let saver = args.get(2).cloned().unwrap_or(Value::NIL);
        // The compiler's `parsegrammar`: the language the unit is parsed in.
        let slangs = args
            .get(3)
            .map(crate::runtime::slang_activation::grammar_handle_activations)
            .unwrap_or_default();
        Some(self.compiler_eval(&code, outer, saver, slangs))
    }

    // Cost: O(v + r), v = variables and r = routines in the outer context (seeded into the unit, then captured from it), plus the unit's own compile and run.
    fn compiler_eval(
        &mut self,
        code: &str,
        outer: Option<usize>,
        saver: Value,
        slangs: Vec<crate::parser::SlangUseSpec>,
    ) -> Result<Value, RuntimeError> {
        let outer_ctx = outer.and_then(|id| self.eval.repl_compiler.contexts.get(id).cloned());
        // Without an outer context the unit sees the setting only, as in
        // rakudo -- not the lexicals of whichever method called `.eval`.
        let mut unit_env = outer_ctx
            .as_ref()
            .map(|ctx| ctx.env.clone())
            .unwrap_or_default();
        // ...but dynamic variables are resolved through the CALLER chain, so
        // the unit sees the caller's `$*OUT` / `$*ERR` / `$*FOO` (a REPL
        // sandbox that redirects `$*OUT` to capture a chunk's output),
        // replacing whatever stale copy the outer context captured (#16947).
        // Oldest caller first, so the nearest binding of a name wins.
        for env in self.caller_env_stack.iter().chain(std::iter::once(&self.env)) {
            let dynamics = env.filtered_flat(&|key, _| key.is_dynamic_var_env_key());
            for (key, value) in dynamics.iter() {
                unit_env.insert_sym(*key, value.clone());
            }
        }
        // A caller lexical that a closure captured is a shared cell. The unit
        // holds it too, so a callback the unit runs (a role method, which
        // writes the cell by name) reaches the cell it captured; it is
        // removed from the unit's captured scope afterwards (#16977).
        let mut seeded: Vec<(Symbol, Value)> = Vec::new();
        for (key, value) in &self.env.flattened() {
            if value.is_container_ref()
                && !key.is_dynamic_var_env_key()
                && crate::env::is_plain_user_lexical(&key.resolve())
                && !unit_env.contains_key_sym(*key)
            {
                unit_env.insert_sym(*key, value.clone());
                seeded.push((*key, value.clone()));
            }
        }
        let saved_hidden = std::mem::replace(
            &mut self.eval.repl_compiler.seeded_hidden,
            seeded.iter().map(|(key, _)| *key).collect(),
        );
        let saved_env = std::mem::replace(&mut self.env, unit_env);
        let registry_before = self.snapshot_routine_registry();
        if let Some(ctx) = &outer_ctx {
            self.install_context_routines(ctx);
        }
        let base = (
            Arc::clone(&self.routines().functions),
            Arc::clone(&self.dispatch.user_declared_infix_ops),
        );
        let saved_base = self.eval.repl_compiler.capture_base.replace(base);
        self.eval.repl_compiler.capture_request = true;
        self.eval.repl_compiler.captured = None;
        // The unit is a fresh compilation unit's mainline, whatever Raku
        // method happened to call `.eval`: its subs are the unit's own, not
        // closures local to that method.
        let saved_routine = self
            .pending_eval_context_routine
            .replace(EvalContextRoutineState::Mainline);
        // The unit is compiled inside the outer context's unit, or, with no
        // outer context, inside nothing the calling program declared.
        let parent = outer_ctx.as_ref().and_then(|ctx| ctx.unit);
        // A grammar set with `parsegrammar` from an earlier unit's `$?LANG`
        // makes the unit start in that unit's slangs.
        crate::parser::set_slang_preseed(slangs);
        let result = self.builtin_eval_repl_unit(code, parent);
        crate::parser::set_slang_preseed(Vec::new());
        self.pending_eval_context_routine = saved_routine;
        self.eval.repl_compiler.capture_request = false;
        self.eval.repl_compiler.capture_base = saved_base;
        let captured = self.eval.repl_compiler.captured.take();
        self.restore_routine_registry(registry_before);
        self.env = saved_env;
        self.eval.repl_compiler.seeded_hidden = saved_hidden;
        let value = result?;

        let Some(mut captured) = captured else {
            return Ok(value);
        };
        for (key, cell) in &seeded {
            if captured.env.get_sym(*key).is_some_and(|v| v.same_binding(cell)) {
                captured.env.remove_sym(*key);
            }
        }
        let mut routines = outer_ctx
            .as_ref()
            .map(|ctx| ctx.routines.clone())
            .unwrap_or_default();
        for (key, def) in captured.routines {
            routines.retain(|(k, _)| *k != key);
            routines.push((key, def));
        }
        let mut infix_ops = outer_ctx
            .as_ref()
            .map(|ctx| ctx.infix_ops.clone())
            .unwrap_or_default();
        infix_ops.extend(captured.infix_ops);
        let unit = self.eval.repl_compiler.contexts.len();
        self.eval.repl_compiler.contexts.push(EvalContext {
            env: captured.env,
            caller: None,
            routines,
            infix_ops,
            unit: Some(captured.unit),
            ..EvalContext::default()
        });

        // rakudo's mainline ends with `$*CTXSAVE.ctxsave` when the caller
        // armed one; that is how the unit's context gets out.
        if crate::runtime::types::value_is_defined(&saver)
            && self
                .call_method_with_values(saver.clone(), "can", vec![Value::str_from("ctxsave")])
                .is_ok_and(|can| can.truthy())
        {
            let depth = self.caller_env_stack_depth();
            let saved_unit = self.eval.repl_compiler.ctxsave_unit.replace((unit, depth));
            let saved = self.call_method_with_values(saver, "ctxsave", Vec::new());
            self.eval.repl_compiler.ctxsave_unit = saved_unit;
            saved?;
        }
        Ok(value)
    }

    /// Whether `name` is a caller cell seeded into the running
    /// `Perl6::Compiler.eval` unit, which its code does not see as declared.
    // Cost: O(1) expected; one hashed probe when a unit seeded any cell.
    pub(crate) fn repl_unit_hides(&self, name: &str) -> bool {
        !self.eval.repl_compiler.seeded_hidden.is_empty()
            && self.eval.repl_compiler.seeded_hidden.contains(&Symbol::intern(name))
    }

    /// Put an outer context's lexical routines back in scope for one unit.
    fn install_context_routines(&mut self, ctx: &EvalContext) {
        if !ctx.routines.is_empty() {
            let keys: Vec<Symbol> = ctx.routines.iter().map(|(k, _)| *k).collect();
            {
                let mut registry = self.routines_mut();
                let functions = registry.functions_mut();
                for (key, def) in &ctx.routines {
                    functions.insert(*key, def.clone());
                }
            }
            self.invalidate_fn_resolution_for_keys(keys);
        }
        if !ctx.infix_ops.is_empty() {
            let ops = std::sync::Arc::make_mut(&mut self.dispatch.user_declared_infix_ops);
            for (op, units) in &ctx.infix_ops {
                ops.entry(op.clone())
                    .or_default()
                    .extend(units.iter().copied());
            }
        }
    }

    /// Called by the EVAL pipeline right before a unit's mainline runs:
    /// consumes an armed capture request and marks the block depth the unit's
    /// own body will run at, so [`Self::capture_eval_unit_scope`] fires for
    /// this unit only and not for an `EVAL` nested inside it.
    pub(crate) fn begin_unit_capture(&mut self) {
        if std::mem::take(&mut self.eval.repl_compiler.capture_request) {
            self.eval.repl_compiler.capture_depth = Some(self.block_scope_depth);
        }
    }

    /// Called after the unit's mainline returned.
    pub(crate) fn end_unit_capture(&mut self) {
        self.eval.repl_compiler.capture_depth = None;
    }

    /// Called by `eval_block_value_inner` when a body's scope is about to be
    /// unwound -- its lexical subs rolled out of the registry, its `&name`
    /// bindings dropped. For the unit `compiler_eval` armed, that is the moment
    /// rakudo's mainline calls `ctxsave`, and what is still in scope is the
    /// unit's context: its env and the routines it added since `compiler_eval`
    /// took [`ReplCompilerState::capture_base`].
    pub(crate) fn capture_eval_unit_scope(&mut self, is_eval_unit: bool) {
        if !is_eval_unit || self.eval.repl_compiler.capture_depth != Some(self.block_scope_depth) {
            return;
        }
        self.eval.repl_compiler.capture_depth = None;
        let Some((before, infix_before)) = self.eval.repl_compiler.capture_base.clone() else {
            return;
        };
        let routines: Vec<(Symbol, Arc<FunctionDef>)> = self
            .routines()
            .functions
            .iter_materialized()
            .filter(|(key, def)| {
                before
                    .get_materialized(**key)
                    .is_none_or(|old| !Arc::ptr_eq(old, def))
            })
            .map(|(key, def)| (*key, def.clone()))
            .collect();
        let infix_ops: Vec<(String, HashSet<Symbol>)> = self
            .dispatch
            .user_declared_infix_ops
            .iter()
            .filter(|(op, units)| infix_before.get(*op) != Some(*units))
            .map(|(op, units)| (op.clone(), units.clone()))
            .collect();
        // The unit's own topic, match and error variables (and the EVAL
        // bookkeeping keys) belong to that unit's run, not to the context a
        // later unit is compiled in: a stale `$_` there was read back as the
        // next unit's value.
        let mut env = self.env.flattened();
        env.retain(|key, _| {
            key.with_str(|k| !matches!(k, "_" | "/" | "!" | "=pod" | "?FILE" | "__mutsu_in_eval"))
        });
        self.eval.repl_compiler.captured = Some(UnitCapture {
            env,
            unit: self.current_unit,
            routines,
            infix_ops,
        });
    }
}
