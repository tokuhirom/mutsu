use super::*;
use crate::value::ItemValueExt;
use crate::value::ValueView;

/// Where a REPL session's unit is compiled ([`Interpreter::builtin_eval_repl_unit`]).
#[derive(Clone, Copy)]
struct ReplUnit {
    /// The unit the session's previous line ran as, if any.
    parent: Option<Symbol>,
}

impl Interpreter {
    // Cost: O(a), a = arguments.
    pub(crate) fn builtin_make(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // `make` is `sub make(Mu \made)`: exactly one positional, no nameds.
        // A named argument reaches here as a plain `Pair` (the call site
        // turns every positional Pair into a `ValuePair`, ADR-0021), so
        // `make :s(1)` is a call with no positional at all, as in rakudo.
        let mut positional: Option<&Value> = None;
        let mut positional_count = 0usize;
        let mut first_named: Option<String> = None;
        for arg in args {
            if arg.is_string_pair_value() {
                if first_named.is_none()
                    && let ValueView::Pair(key, _) = arg.view()
                {
                    first_named = Some(key.to_string());
                }
            } else {
                positional_count += 1;
                positional.get_or_insert(arg);
            }
        }
        if positional_count != 1 {
            return Err(RuntimeError::new(format!(
                "Too {} positionals passed; expected 1 argument but got {}",
                if positional_count == 0 { "few" } else { "many" },
                positional_count
            )));
        }
        if let Some(key) = first_named {
            return Err(RuntimeError::new(format!(
                "Unexpected named argument '{key}' passed"
            )));
        }
        let value = positional.cloned().unwrap_or(Value::NIL);
        self.env
            .insert_sym(crate::symbol::wk::made(), value.clone());
        self.regex_state.action_made = Some(value.clone());
        Ok(value)
    }

    pub(super) fn builtin_made(&self) -> Result<Value, RuntimeError> {
        Ok(self
            .env
            .get_sym(crate::symbol::wk::made())
            .cloned()
            .unwrap_or(Value::NIL))
    }

    pub(crate) fn builtin_callframe(
        &self,
        args: &[Value],
        default_depth: usize,
    ) -> Result<Value, RuntimeError> {
        let mut depth = default_depth;
        let mut callsite_line: Option<i64> = None;
        let mut nblocks: usize = 0;
        for arg in args {
            match arg.view() {
                ValueView::Int(i) if i >= 0 => depth = i as usize,
                ValueView::Num(f) if f >= 0.0 => depth = f as usize,
                ValueView::Pair(k, v) if k == "__callframe_line" => {
                    if let ValueView::Int(line) = v.view() {
                        callsite_line = Some(line);
                    }
                }
                ValueView::Pair(k, v) if k == "__callframe_blocks" => {
                    if let ValueView::Int(n) = v.view() {
                        nblocks = n.max(0) as usize;
                    }
                }
                _ => {}
            }
        }
        if let Some(frame) = self.callframe_value(depth, callsite_line, nblocks) {
            return Ok(frame);
        }
        Ok(Value::NIL)
    }

    /// Implementation of `caller()` function.
    pub(crate) fn builtin_caller(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut type_filter: Option<String> = None;
        let mut skip: usize = 0;
        let mut callsite_line: Option<i64> = None;
        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k == "__callframe_line" => {
                    if let ValueView::Int(line) = v.view() {
                        callsite_line = Some(line);
                    }
                }
                ValueView::Pair(k, v) if k == "skip" => {
                    skip = match v.view() {
                        ValueView::Int(i) => i as usize,
                        _ => v.to_string_value().parse::<usize>().unwrap_or(0),
                    };
                }
                ValueView::Package(name) => {
                    type_filter = Some(name.resolve());
                }
                ValueView::Str(s) => {
                    type_filter = Some(s.to_string());
                }
                ValueView::Mixin(inner, _) => {
                    type_filter = Some(inner.to_string_value());
                }
                _ => {}
            }
        }

        let stack = &self.routine_stack;

        // Step 1: Find the current routine by walking from the top,
        // skipping block frames (is_block == true).
        // Then go one more frame up to find the caller of that routine.
        let mut caller_start_idx: Option<usize> = None;
        let mut found_routine = false;
        for i in (0..stack.len()).rev() {
            let frame = &stack[i];
            if !frame.is_block {
                if found_routine {
                    // This is the caller of the current routine
                    caller_start_idx = Some(i);
                    break;
                }
                // This is the current routine; skip it
                found_routine = true;
            }
        }

        // If no caller found in routine_stack, fall back to callframe
        if caller_start_idx.is_none() && type_filter.is_none() && skip == 0 {
            if let Some(frame) = self.callframe_value_in(1, callsite_line, 0, false) {
                return Ok(frame);
            }
            return Ok(Value::package(crate::sym!("Mu")));
        }

        let start_idx = match caller_start_idx {
            Some(idx) => idx,
            None => return Ok(Value::package(crate::sym!("Mu"))),
        };

        if let Some(ref filter) = type_filter {
            let is_any = filter == "Any" || filter == "Mu";
            let mut found = 0;
            for i in (0..=start_idx).rev() {
                let frame = &stack[i];
                if frame.is_block {
                    continue;
                }
                let matches = if is_any {
                    true
                } else if filter == "Method" {
                    frame.is_method
                } else if filter == "Sub" || filter == "SubRoutine" {
                    !frame.is_method
                } else {
                    false
                };
                if matches {
                    if found == skip {
                        // Get callsite line from the frame above this one
                        let callsite = self.get_callsite_line_for_frame(i);
                        return Ok(self.build_caller_frame(frame, callsite));
                    }
                    found += 1;
                }
            }
            return Ok(Value::package(crate::sym!("Mu")));
        }

        // No type filter: skip N non-block frames from the caller position
        let mut skipped = 0;
        for i in (0..=start_idx).rev() {
            let frame = &stack[i];
            if frame.is_block {
                continue;
            }
            if skipped == skip {
                let callsite = self.get_callsite_line_for_frame(i);
                return Ok(self.build_caller_frame(frame, callsite));
            }
            skipped += 1;
        }
        Ok(Value::package(crate::sym!("Mu")))
    }

    /// Get the call-site line for a routine frame at the given index.
    /// This is the line in the frame's code where it called the next frame.
    /// We look at the frame one index above (the callee) for this info.
    fn get_callsite_line_for_frame(&self, frame_idx: usize) -> Option<i64> {
        let stack = &self.routine_stack;
        // Walk up from frame_idx+1 to find the next non-block frame
        for f in stack.iter().skip(frame_idx + 1) {
            if !f.is_block {
                return f.line.map(|l| l as i64);
            }
        }
        // If no callee found, try the topmost frame
        if let Some(f) = stack.get(frame_idx + 1) {
            return f.line.map(|l| l as i64);
        }
        None
    }

    fn build_caller_frame(&self, frame: &RoutineFrame, callsite_line: Option<i64>) -> Value {
        let mut attrs = ValueMap::default();
        let pkg: &str = if crate::qualified::is_global_package(frame.package) {
            "Main"
        } else {
            frame.package.as_str()
        };
        let subname = format!("&{}::{}", pkg, frame.name);
        attrs.insert("subname".to_string(), Value::str(subname));
        attrs.insert("package".to_string(), Value::str(pkg.to_string()));

        let file = frame
            .file
            .map(|s| s.resolve())
            .or_else(|| self.env.get("?FILE").map(|v| v.to_string_value()))
            .unwrap_or_default();
        attrs.insert("file".to_string(), Value::str(file));

        let line = callsite_line
            .or_else(|| frame.line.map(|l| l as i64))
            .unwrap_or(0);
        attrs.insert("line".to_string(), Value::int(line));

        let subtype = if frame.is_method {
            "Method"
        } else {
            "SubRoutine"
        };
        attrs.insert("subtype".to_string(), Value::str(subtype.to_string()));

        // Search the block_stack for a Sub matching this frame's name. A
        // routine ever composed with a role (`.^mixin(Role)`, or a trait
        // handler's `$r does Role`) is a `Mixin` wrapping its `Sub` here, not
        // a bare `Sub` — see the routine composition cell (ADR-11827) — so
        // look through that wrapper the same way.
        let sub_val = self
            .block_stack
            .iter()
            .rev()
            .find(|code_frame| {
                let Some((package, name)) = code_frame.routine_identity() else {
                    return false;
                };
                let global = crate::symbol::wk::global_package();
                name == frame.name
                    && (package == frame.package
                        || (frame.package == global && package.is_empty())
                        || (package == global && frame.package.is_empty()))
            })
            .map(|code_frame| self.code_frame_value(code_frame))
            .or_else(|| self.env.get(&format!("&{}", frame.name)).cloned())
            .or_else(|| self.env.get_sym(frame.name).cloned())
            .unwrap_or(Value::NIL);
        attrs.insert("sub".to_string(), sub_val);
        attrs.insert("inline".to_string(), Value::FALSE);
        attrs.insert("annotations".to_string(), self.build_annotations(&attrs));
        // caller() returns Control::Caller type per spec
        Value::make_instance(crate::sym!("Control::Caller"), attrs)
    }

    /// Absolutify a compilation-unit name for `$?FILE`, which is always an
    /// absolute path even when the unit's own name is relative (`EVAL_0`,
    /// or a relative `:filename`). An already-absolute name is left alone.
    ///
    /// Absolutifies; it does NOT canonicalize. rakudo's `$?FILE` keeps `.` and
    /// `..` components and does not resolve symlinks (measured: invoking
    /// `raku ./tmp/sub/../x.raku` reports `<cwd>/./tmp/sub/../x.raku`), so
    /// folding them here would be a divergence, and resolving them would cost a
    /// syscall and make `$?FILE` underivable from the unit's own identity
    /// (#8719).
    pub(crate) fn absolutify_unit_name(&self, name: &str) -> String {
        let path = std::path::Path::new(name);
        if path.is_absolute() {
            return name.to_string();
        }
        // Resolve against `$*CWD` rather than the process CWD so a script that
        // has changed `$*CWD` still names its EVAL units where it thinks it is.
        let cwd = self
            .env
            .get("*CWD")
            .map(|v| v.deref_container().to_string_value())
            .filter(|s| !s.is_empty())
            .or_else(|| {
                std::env::current_dir()
                    .ok()
                    .map(|p| p.to_string_lossy().into_owned())
            });
        match cwd {
            Some(cwd) => std::path::Path::new(&cwd)
                .join(path)
                .to_string_lossy()
                .into_owned(),
            None => name.to_string(),
        }
    }

    /// Give the compile failure `e` of the unit `compile_name`, whose source is
    /// `code`, its unit's name and text for the report and the exception.
    // Cost: O(n), n = length of `code`, plus one backtrace.
    fn name_compile_failure(&mut self, e: &mut RuntimeError, compile_name: String, code: &str) {
        place_compile_failure(e, compile_name, code);
        if let Some(ValueView::Instance { attributes, .. }) =
            e.exception.as_ref().map(|exc| exc.view())
        {
            // rakudo's compile failure carries the backtrace of the `EVAL`
            // call that compiled it (under the compiler's own frames), so
            // `.backtrace` is defined; it is not a runtime one (#19242).
            if !attributes.contains_key("backtrace") {
                attributes.insert(
                    "backtrace".to_string(),
                    self.build_backtrace_value_with_runtime(false),
                );
            }
        } else if e.exception.is_none() {
            // Not built yet (a typed `X::Syntax::...: ` message): build it
            // now, with that backtrace, so every CATCH path sees one.
            let exception = e.exception_value_with_backtrace(|| {
                Some(self.build_backtrace_value_with_runtime(false))
            });
            if let ValueView::Instance { attributes, .. } = exception.view() {
                attributes.insert_if_absent("is-compile-time".to_string(), Value::TRUE);
            }
            e.exception = Some(Box::new(exception));
        }
    }

    pub(super) fn builtin_evalfile(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let path = args
            .first()
            .map(|v| v.to_string_value())
            .ok_or_else(|| RuntimeError::new("EVALFILE requires a filename"))?;
        let path_buf = self.resolve_path(&path);
        let code = fs::read_to_string(&path_buf)
            .map_err(|err| native_io::fs_errors::read_whole_failed(&path_buf, &err))?;
        let side_frames_saved = {
            let depth = self.routine_stack.len();
            let line = self.current_source_line();
            let file = self.executing_source_file_sym();
            let package = self.current_package_sym();
            self.routine_stack
                .side
                .enter_eval(depth, Symbol::intern(&path), package, line, file)
        };
        let saved_file = self.env.get("?FILE").cloned();
        self.env
            .insert("?FILE".to_string(), Value::str(path.clone()));
        let mut result = self.with_eval_through_caller(|interp| interp.eval_eval_string(&code));
        self.routine_stack.side.leave(side_frames_saved);
        if let Err(ref mut e) = result
            && e.code().is_some_and(|c| c.is_parse())
        {
            self.name_compile_failure(e, path, &code);
        }
        if let Some(prev) = saved_file {
            self.env.insert("?FILE".to_string(), prev);
        } else {
            self.env.remove("?FILE");
        }
        result
    }

    /// `EVAL` of a source string, for the rows that read a core constant at
    /// compile time (`Declaration::External::Constant.compile-time-value`),
    /// and for mutsu's own sources, which may use `nqp::` ops without the
    /// pragma.
    // Cost: O(n) in the source plus the evaluation itself.
    pub(crate) fn eval_code_string(&mut self, code: &str) -> Result<Value, RuntimeError> {
        crate::parser::nqp_ops::with_own_source(|| self.eval_eval_string(code))
    }

    /// `EVAL` of a RakuAST node, for the rows that read a node's value at
    /// compile time (`VarDeclaration::Constant.compile-time-value`).
    // Cost: O(size of the node) to lower plus the evaluation itself.
    pub(crate) fn eval_rakuast_node(&mut self, node: &Value) -> Result<Value, RuntimeError> {
        self.builtin_eval(std::slice::from_ref(node))
    }

    /// [`Self::eval_rakuast_node`] for a tree that evaluates to a closure,
    /// with `prologue` ahead of the closure's body (ADR-19959 §7.2).
    // Cost: as `builtin_eval`, plus O(p), p = prologue statements.
    pub(crate) fn eval_rakuast_closure_with_prologue(
        &mut self,
        node: &Value,
        prologue: &[Stmt],
    ) -> Result<Value, RuntimeError> {
        self.builtin_eval_in(std::slice::from_ref(node), None, prologue)
    }

    pub(crate) fn builtin_eval(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(result) = self.eval_expression_lane(args) {
            return result;
        }
        self.reify_elements_of_args(args)?;
        self.builtin_eval_in(args, None, &[])
    }

    /// `$source.EVAL`: `EVAL` called from the method's own frame.
    // Cost: as `builtin_eval`.
    pub(crate) fn builtin_eval_method(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        self.with_eval_through_caller(|interp| interp.builtin_eval(std::slice::from_ref(target)))
    }

    /// Run `eval`, whose unit is started by a routine that calls `EVAL`
    /// (`ModuleState::eval_through_caller`).
    // Cost: O(1) plus `eval`.
    pub(crate) fn with_eval_through_caller(
        &mut self,
        eval: impl FnOnce(&mut Self) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        let saved = std::mem::replace(&mut self.module.eval_through_caller, true);
        let result = eval(self);
        self.module.eval_through_caller = saved;
        // The last statement may be an `EVAL` call, which answers a container.
        result.map(|value| value.deref_container())
    }

    /// `EVAL` of a source string as a REPL session's unit
    /// (`Raku::Compiler.eval`, `runtime::repl_compiler`): not compiled inside
    /// the calling unit but inside the session's previous unit, `parent`
    /// (none for the session's first unit), in package `GLOBAL`. Rakudo gives
    /// such a unit the outer context's lexical chain only, and a session
    /// started without one a fresh `GLOBAL`, so what the program that runs
    /// the session declared or merged is not visible from it.
    // Cost: as `builtin_eval`.
    pub(crate) fn builtin_eval_repl_unit(
        &mut self,
        code: &str,
        parent: Option<Symbol>,
    ) -> Result<Value, RuntimeError> {
        self.builtin_eval_in(
            &[Value::str(code.to_string())],
            Some(ReplUnit { parent }),
            &[],
        )
    }

    // Cost: as `builtin_eval`.
    /// `prologue` goes ahead of the body of the closure a RakuAST tree
    /// evaluates to (`inject_closure_prologue`); empty for every `EVAL`.
    fn builtin_eval_in(
        &mut self,
        args: &[Value],
        repl_unit: Option<ReplUnit>,
        prologue: &[Stmt],
    ) -> Result<Value, RuntimeError> {
        // EVAL of a RakuAST node (ADR-0011 Phase 5): lower it to the internal AST
        // and run it through the existing evaluator — no new execution engine.
        if let Some(first_arg) = crate::runtime::call_helpers::positional_value(args, 0)
            && let ValueView::RakuAst(node) = first_arg.view()
        {
            // A lowered tree is an EVAL'd compilation unit: it runs through the
            // string EVAL's unit pipeline (phaser reordering, ADR-0134, and the
            // lexical isolation that keeps its `my` out of the caller, #13274).
            let _tree_eval = crate::unit_source_file::TreeEvalGuard::enter();
            // The tree calls the operators its calling scope declares, as an
            // EVAL string does.
            let mut operators = self.collect_operator_sub_names();
            // At parse time, also those the unit's code around a slang
            // production declares, which the interpreter has not run yet.
            operators.extend(crate::runtime::slang_host_inline::parse_position_operators());
            let names = crate::rakuast::frontend::lower_scope(&operators);
            // Lowering reads the unit's `use v6.x` into the current revision;
            // the calling unit's is put back afterwards.
            let caller_version = crate::parser::current_language_version();
            let lowered = crate::rakuast::lower(&names, node);
            crate::parser::set_current_language_version(&caller_version);
            let mut stmts = lowered?;
            // A whole unit (`.AST` of a program) that declares `sub MAIN` runs
            // it after its mainline, inside the unit, as rakudo does.
            if matches!(
                node.class,
                crate::rakuast::RakuAstClass::CompUnit | crate::rakuast::RakuAstClass::StatementList
            ) && stmts.iter().any(|s| {
                matches!(s, Stmt::SubDecl { name, multi: false, .. } if *name == crate::sym!("MAIN"))
            }) {
                stmts.push(Stmt::Expr(crate::ast::Expr::Call {
                    name: crate::sym!("__mutsu_dispatch_main"),
                    args: Vec::new(),
                    listop: false,
                }));
            }
            if !prologue.is_empty() {
                crate::runtime::parse_time_outer_vars::inject_closure_prologue(
                    &mut stmts, prologue,
                );
            }
            // The tree is the unit `$*CU` names while it compiles.
            let _unit = crate::unit_source_text::UnitSourceTextGuard::enter_tree(
                crate::rakuast::Item::from_value(first_arg),
            );
            // The tree's Pod belongs to EVAL; the caller's is restored afterwards.
            let docs = crate::rakuast_model::eval_docs::collect(node);
            let finish = crate::rakuast::unit_finish::read(node);
            let finish =
                matches!(finish.view(), crate::rakuast::ItemView::Str(_)).then_some(finish);
            // A parsed tree's Pod may need its source (table, comment, margin):
            // the writer cannot produce those shapes.
            let Some(pod) = crate::rakuast::origin_pod_source(node)
                .or_else(|| crate::rakuast::pod_source(node))
            else {
                let result =
                    self.eval_lowered_unit_with_docs(stmts, docs, finish.map(|i| i.to_value()));
                if result.is_ok() {
                    self.record_evaluated_package_types(node);
                }
                return result;
            };
            let previous_pod = self.env.get("=pod").cloned();
            self.env.remove("=pod");
            self.collect_pod_sources(&pod);
            let result =
                self.eval_lowered_unit_with_docs(stmts, docs, finish.map(|i| i.to_value()));
            if result.is_ok() {
                self.record_evaluated_package_types(node);
            }
            match previous_pod {
                Some(saved) => {
                    self.env.insert("=pod".to_string(), saved);
                }
                None => {
                    self.env.remove("=pod");
                }
            }
            return result;
        }
        if let Some(first_arg) = crate::runtime::call_helpers::positional_value(args, 0)
            && let ValueView::Instance { attributes, .. } = first_arg.view()
            && let Some(base) = attributes.rakuast_base()
            && let ValueView::RakuAst(node) = base.view()
        {
            let _tree_eval = crate::unit_source_file::TreeEvalGuard::enter();
            // The tree calls the operators its calling scope declares, as an
            // EVAL string does.
            let mut operators = self.collect_operator_sub_names();
            // At parse time, also those the unit's code around a slang
            // production declares, which the interpreter has not run yet.
            operators.extend(crate::runtime::slang_host_inline::parse_position_operators());
            let names = crate::rakuast::frontend::lower_scope(&operators);
            let stmts = crate::rakuast::lower(&names, node)?;
            return self.eval_lowered_unit(stmts);
        }
        // EVAL only accepts strings (and Buf), not blocks
        if let Some(first_arg) = crate::runtime::call_helpers::positional_value(args, 0) {
            match first_arg.view() {
                ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::WeakSub(_) => {
                    return Err(RuntimeError::new(
                        "EVAL() requires a string or Buf argument, not a Block",
                    ));
                }
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()) => {
                    // Buf argument: decode as UTF-8
                    if let Some(bytes) = crate::value::value_buf::buf_bytes(&attributes) {
                        let code = String::from_utf8_lossy(&bytes).to_string();
                        return self.eval_eval_string(&code);
                    }
                }
                // `EVAL($code where Blob|Cool|Callable|RakuAST::Node)`: an object
                // that is `Cool` is its text, and any other one is refused.
                ValueView::Instance { class_name, .. }
                    if self
                        .types
                        .user_declared_classes
                        .contains(class_name.as_str()) =>
                {
                    if self.type_matches_value("Cool", first_arg) {
                        let text = self.text_of_object(first_arg)?;
                        let mut args = args.to_vec();
                        if let Some(arg) = args.iter_mut().find(|arg| !arg.is_string_pair_value()) {
                            *arg = text;
                        }
                        return self.builtin_eval(&args);
                    }
                    return Err(super::utils::typecheck_binding_parameter_where(
                        "$code", first_arg,
                    ));
                }
                _ => {}
            }
        }
        let code = crate::runtime::call_helpers::positional_string(args, 0);
        // EVAL parses the source codepoints, not Str's escaped marker bytes.
        let code = crate::grapheme_break::unescape_literal_marker(&code);
        if let Some(lang) = crate::runtime::call_helpers::named_value(args, "lang") {
            let lang = lang.to_string_value();
            if !lang.eq_ignore_ascii_case("raku") && !lang.eq_ignore_ascii_case("perl6") {
                let message = format!("No compiler available for language '{}'", lang);
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("lang".to_string(), Value::str(lang));
                attrs.insert("message".to_string(), Value::str(message.clone()));
                let ex = Value::make_instance(crate::sym!("X::Eval::NoSuchLang"), attrs);
                let mut err = RuntimeError::new(message);
                err.exception = Some(Box::new(ex));
                return Err(err);
            }
        }
        // `context => $ctx` compiles in that frame's package; a Test.throws-like
        // snippet declaring Foo must not create Test::Foo.
        let context_arg = crate::runtime::call_helpers::named_value(args, "context");
        let saved_package = context_arg
            .as_ref()
            .and_then(crate::runtime::accessors_stash::eval_context_package)
            .or_else(|| repl_unit.map(|_| "GLOBAL".to_string()))
            // A method EVAL compiles under its declaring package even if
            // dispatch left the caller's package current. Keep class-body
            // EVAL in its current package (#17609).
            .or_else(|| {
                self.routine_stack
                    .last()
                    .filter(|frame| frame.is_method)
                    .map(|frame| frame.package.resolve())
            })
            .map(|pkg| {
                let saved = self.current_package();
                self.set_current_package(pkg);
                saved
            });
        // ADR-0037 §2.3: classify what the snippet's `return` should do from
        // `$ctx`'s stamped routine identity (§2.2), once, here at EVAL entry
        // -- not at the `return` itself, since the snippet runs synchronously
        // inside this call so no frame below it can disappear in between.
        // `None` (no `context` argument at all) leaves
        // `compile_block_value_opts`'s ambient classification untouched.
        let saved_context_routine = context_arg.as_ref().map(|ctx| {
            let state = self.classify_eval_context_routine(ctx);
            self.eval.context_routine.replace(state)
        });
        let check_only =
            crate::runtime::call_helpers::named_value(args, "check").is_some_and(|v| v.truthy());
        // Each EVAL is its own compilation unit with its own name: the explicit
        // `:filename` argument, or a synthesized `EVAL_<N>` (N a per-process
        // counter consumed only when a name is actually synthesized). The name
        // is what `Code.file` reports, while `$?FILE` reports it absolutified
        // against `$*CWD` -- the same as-invoked / absolute split the mainline
        // compilation unit already has.
        let explicit_name = crate::runtime::call_helpers::named_value(args, "filename")
            .map(|v| v.to_string_value());
        let synthesized = explicit_name.is_none();
        let unit_name = explicit_name.unwrap_or_else(next_eval_unit_name);
        let saved_env_file = self.env.get("?FILE").cloned();
        // Record which unit this EVAL was compiled inside. `EVAL` compiles in
        // the caller's lexical scope, so an operator declared in the enclosing
        // unit is in scope for the EVAL'd code too -- and an operator declared
        // BY the EVAL'd code is scoped to the EVAL unit alone. Operator
        // visibility (`Interpreter::user_infix_override`) walks this chain.
        let unit_sym = Symbol::intern(&unit_name);
        // `context => $ctx` moves that anchor: the snippet is compiled as if it
        // stood at `$ctx`'s frame, so it must inherit the `use` grants of the
        // compunit the context was captured from, not those of the module that
        // called EVAL (#7837). Without this the vendored `Test.rakumod`'s
        // string `throws-like` compiles the snippet inside `Test`'s own
        // compunit, where nothing the *test file* imported is visible.
        let parent_unit = match repl_unit {
            Some(ReplUnit { parent }) => parent,
            None => Some(
                context_arg
                    .as_ref()
                    .and_then(crate::runtime::accessors_stash::eval_context_unit)
                    .unwrap_or(self.current_unit),
            ),
        };
        if let Some(parent_unit) = parent_unit {
            crate::runtime::note_eval_unit_parent(unit_sym, parent_unit);
        }
        // A session's unit: its first one (no outer context), or one run in
        // the context a session unit left (`runtime::repl_session_scope`).
        if let Some(ReplUnit { parent }) = repl_unit
            && parent.is_none_or(|p| self.eval.unit_in_repl_session(p))
        {
            self.eval.repl_compiler.session_units.insert(unit_sym);
        }
        // The snippet's mainline is a `<unit>` frame of its own in a
        // backtrace, called from here (#19242). Taken before `?FILE` moves on
        // to the unit, so the call site is the caller's file.
        let side_frames_saved = {
            let depth = self.routine_stack.len();
            let line = self.current_source_line();
            let file = self.executing_source_file_sym();
            crate::runtime::experimental_pragma::inherit(file, unit_sym);
            let package = self.current_package_sym();
            self.routine_stack
                .side
                .enter_eval(depth, unit_sym, package, line, file)
        };
        let saved_unit = std::mem::replace(&mut self.current_unit, unit_sym);
        self.env
            .insert("?FILE".to_string(), Value::str(unit_name.clone()));
        // rakudo: a synthesized `EVAL_<N>` is its own `$?FILE`; only an explicit
        // relative `:filename` is joined onto `$*CWD`.
        let file_spelling = if synthesized {
            unit_name.clone()
        } else {
            self.absolutify_unit_name(&unit_name)
        };
        let saved_source_file = crate::parser::set_parser_source_file(Some(file_spelling));
        // The snippet is of the revision of the unit it stands in as well, not
        // of that of the module calling EVAL (`throws-like` of a 6.e program).
        let saved_revision = context_arg
            .as_ref()
            .and(parent_unit)
            .and_then(|unit| {
                // The program's revision is recorded under its path.
                let main = unit == crate::runtime::main_unit();
                let file = if main {
                    self.io.program_path_sym
                } else {
                    Some(unit)
                };
                crate::parser::unit_revisions::unit_language_revision(file?)
            })
            .map(|revision| {
                let saved = crate::parser::current_language_version();
                crate::parser::set_current_language_version(revision.as_str());
                saved
            });
        // A CALLER:: context carries the frame it selected, including its
        // lexical environment and slot-only locals. Keep the current env as
        // the parent so imports and runtime facilities remain available, but
        // place the selected frame's own and captured lexicals in the
        // innermost tier. File lexicals stay in the compilation-unit store;
        // copying a dynamic caller's same-named env value would shadow them
        // (#13604).
        let context_frame = context_arg
            .as_ref()
            .and_then(|ctx| self.eval_context_frame(ctx));
        let explicit_frame_context = context_frame.is_some();
        // A typed scalar whose slot baked its type keeps no by-name type
        // record (ADR-21148 stage 2), and the snippet assigns it by name: it
        // gets the record back in the snippet's tier, for this EVAL only.
        let mut context_type_records: Vec<(Symbol, String)> = Vec::new();
        let selected_lexicals: Vec<(Symbol, Value)> = context_frame
            .map(|frame| {
                let source_code = frame
                    .routine
                    .as_ref()
                    .map(|routine| routine.code)
                    .filter(|code| *code != 0)
                    .or_else(|| frame.flushed_frame.map(|(code, _)| code))
                    .map(|code| {
                        // SAFETY: the context points at a live callframe. Its
                        // routine's CompiledCode remains alive until that
                        // callframe returns.
                        unsafe { &*(code as *const crate::opcode::CompiledCode) }
                    });
                let mut selected = std::collections::HashMap::new();
                for (name, value) in frame.env.flattened_static_view().iter() {
                    if !crate::env::is_eval_context_lexical(name.as_str()) {
                        continue;
                    }
                    if source_code.is_none_or(|code| {
                        let has_declared_slot = code
                            .locals_sym
                            .iter()
                            .enumerate()
                            .any(|(slot, local)| local == name && code.declares_slot(slot));
                        let uppercase_scalar =
                            name.as_str().chars().next().is_some_and(char::is_uppercase);
                        has_declared_slot
                            || (!uppercase_scalar && code.my_declared_sym.contains(name))
                            || (code.free_var_syms.contains(name)
                                && frame
                                    .env
                                    .frame_capture_holds_name(name.as_str(), Some(*name)))
                    }) {
                        selected.insert(*name, value.clone());
                    }
                }
                if let Some(code) = source_code {
                    for (slot, local) in code.locals_sym.iter().enumerate() {
                        if selected.contains_key(local)
                            && code.declares_slot(slot)
                            && self.slot_type_record_retired(code, slot)
                            && let Some(tc) = self
                                .baked_slot_constraint(code, slot)
                                .and_then(|tc| tc.as_str().map(str::to_owned))
                        {
                            context_type_records.push((*local, tc));
                        }
                    }
                }
                selected.into_iter().collect()
            })
            .unwrap_or_default();
        let mut names: HashSet<Symbol> = selected_lexicals.iter().map(|(name, _)| *name).collect();
        let outer_lexicals = context_arg
            .as_ref()
            .map(|ctx| self.context_outer_lexicals(ctx, &names))
            .unwrap_or_default();
        for outer in &outer_lexicals {
            names.insert(outer.name);
            if let Some(tc) = &outer.scalar_type {
                context_type_records.push((outer.name, tc.clone()));
            }
        }
        let saved_context_lexicals = if explicit_frame_context {
            self.module.eval_context_lexicals.replace(names)
        } else {
            self.module.eval_context_lexicals.take()
        };
        let plain = args.len() == 1 && repl_unit.is_none();
        let run = |interp: &mut Self| {
            if check_only {
                interp.eval_eval_string_check_only(&code)
            } else {
                interp.eval_source_unit(&code, plain)
            }
        };
        // The frame behind `context` had its slot-only locals flushed for by-name
        // readers when it made the call that led here; they are visible to the
        // snippet for its duration only (#15048).
        let (context_flushed, context_frame) = context_arg
            .as_ref()
            .map(|ctx| self.eval_context_flushed(ctx))
            .unwrap_or_default();
        if let Some((code, _)) = context_frame.filter(|(code, _)| *code != 0) {
            // SAFETY: the frame's code outlives the call this EVAL runs inside,
            // see `write_back_context_flushed`.
            let code = unsafe { &*(code as *const crate::opcode::CompiledCode) };
            for (name, _) in &context_flushed {
                if let Some(slot) = code.locals_sym.iter().position(|local| local == name)
                    && self.slot_type_record_retired(code, slot)
                    && let Some(tc) = self.baked_slot_constraint(code, slot)
                    && let Some(tc) = tc.as_str()
                {
                    context_type_records.push((*name, tc.to_owned()));
                }
            }
        }
        // A variable whose declaration did record its type has the record in
        // the frame's own env, which the snippet's tier does not reach.
        if let Some(frame) = context_arg
            .as_ref()
            .and_then(|ctx| self.eval_context_frame(ctx))
        {
            for (name, _) in selected_lexicals.iter().chain(&context_flushed) {
                let key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(*name);
                if !context_type_records.iter().any(|(known, _)| known == name)
                    && let Some(record) = frame.env.get_sym(key)
                    && let Some(tc) = record.as_str()
                {
                    context_type_records.push((*name, tc.to_owned()));
                }
            }
        }
        let env_before_context = explicit_frame_context.then(|| {
            let saved = self.env.clone();
            let mut env = crate::env::Env::scoped_child(saved.clone());
            for outer in &outer_lexicals {
                env.insert_sym(outer.name, outer.value.clone());
            }
            for (sym, value) in &selected_lexicals {
                env.insert_sym(*sym, value.clone());
            }
            for (sym, value) in &context_flushed {
                env.insert_sym(*sym, value.clone());
            }
            self.env = env;
            for (sym, tc) in &context_type_records {
                self.set_var_type_constraint_decl(sym.as_str(), *sym, tc);
            }
            saved
        });
        let writebacks_before = if explicit_frame_context {
            self.coherence.pending_caller_var_writeback.clone()
        } else {
            Default::default()
        };
        let mut result = if context_arg.is_some() {
            crate::env::with_static_links_suppressed(|| run(self))
        } else {
            run(self)
        };
        if let Some(saved) = env_before_context {
            // What the snippet assigned to those names belongs to the caller's
            // variables, which live in slots.
            let mut changed = self.write_back_context_flushed(&selected_lexicals, context_frame);
            changed.extend(self.write_back_context_flushed(&context_flushed, context_frame));
            changed.extend(self.write_back_context_outers(&outer_lexicals));
            self.env = saved;
            // The snippet's writes to these names are settled. One it wrote
            // and left as it was (a refused assignment) must not make the
            // owner read the name back from an env its slot outran.
            let named = selected_lexicals
                .iter()
                .chain(&context_flushed)
                .map(|(name, _)| *name)
                .chain(outer_lexicals.iter().map(|outer| outer.name));
            for name in named {
                if !writebacks_before.contains(&name)
                    && !changed.iter().any(|(sym, _)| *sym == name)
                {
                    self.coherence.pending_caller_var_writeback.remove(&name);
                }
            }
            for (sym, value) in changed {
                self.env.insert_sym(sym, value);
            }
        }
        self.module.eval_context_lexicals = saved_context_lexicals;
        // Left before the compile-failure handling below: a snippet that
        // never compiled has no running frame of its own.
        self.routine_stack.side.leave(side_frames_saved);
        // A compile-time diagnosis (`X::Comp`/`X::Syntax::*`) raised while
        // parsing the EVAL'd string reports `.filename` matching the EVAL
        // pseudo-file (rakudo: `/EVAL/`), just like `.line` reports the line
        // within that source. Every such exception is built with `line`
        // already on its own attributes (either directly, by the builder
        // that raises it, or generically by `parser::parse_program`'s fatal
        // branch), but none of those sites know the EVAL unit's synthesized
        // name -- only this call site does. Backfill it here, once, for the
        // whole `X::Comp` family rather than at each individual raise site.
        // A diagnosis whose exception is not built yet (a typed
        // `X::Syntax::Confused: ...` message) carries the name on the error,
        // and the exception built from it later reports it.
        if let Err(ref mut e) = result
            && e.code().is_some_and(|c| c.is_parse())
        {
            // An uncaught report renders the failure against the unit that
            // failed to parse -- its name, and its text for the `------>`
            // excerpt -- not against the calling file (#18870). A failure
            // inside a module the EVAL'd code `use`d already names its own.
            // rakudo compiles the unit under its name joined onto `$*CWD`
            // (`/home/me/EVAL_0`, while `$?FILE` stays `EVAL_0`); the report
            // and the exception's `.filename` name it so. What it finds after
            // the parse is reported under the name as given.
            let compile_name = if found_after_parse(e) {
                unit_name.clone()
            } else {
                self.absolutify_unit_name(&unit_name)
            };
            self.name_compile_failure(e, compile_name, &code);
            self.refusal_as_compile_time(e);
        }
        crate::parser::set_parser_source_file(saved_source_file);
        if let Some(saved) = saved_revision {
            crate::parser::set_current_language_version(&saved);
        }
        self.current_unit = saved_unit;
        match saved_env_file {
            Some(prev) => {
                self.env.insert("?FILE".to_string(), prev);
            }
            None => {
                self.env.remove("?FILE");
            }
        }
        if let Some(saved) = saved_context_routine {
            self.eval.context_routine = saved;
        }
        if let Some(saved) = saved_package {
            self.set_current_package(saved);
        }
        result
    }

    /// Enter a REPL in the current interpreter and lexical environment.
    ///
    /// Unlike the CLI REPL, this is an ordinary core routine and therefore
    /// reads the current dynamic `$*IN`.  Each complete input unit goes through
    /// EVAL so reads and writes resolve against the caller's live lexicals.
    pub(super) fn builtin_repl(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if !args.is_empty() {
            return Err(RuntimeError::new("repl() does not take arguments"));
        }

        let input = self
            .get_dynamic_handle("$*IN")
            .or_else(|| self.default_input_handle())
            .ok_or_else(|| RuntimeError::new("No input handle available for repl()"))?;
        let mut accumulated = String::new();

        while let Some(line) = self.read_line_from_handle_value(&input)? {
            if accumulated.is_empty() {
                accumulated.push_str(&line);
            } else {
                accumulated.push('\n');
                accumulated.push_str(&line);
            }
            if crate::repl_core::is_incomplete(&accumulated) {
                continue;
            }
            if accumulated.trim().is_empty() {
                accumulated.clear();
                continue;
            }

            let value = self.builtin_eval(&[Value::str(accumulated.clone())])?;
            if !value.is_nil() {
                let text = self
                    .call_method_with_values(value.clone(), "gist", Vec::new())
                    .unwrap_or(value)
                    .to_string_value();
                self.write_to_named_handle("$*OUT", &text, true)?;
            }
            accumulated.clear();
        }

        if !accumulated.trim().is_empty() {
            return Err(RuntimeError::new("Incomplete input at end of repl()"));
        }
        Ok(Value::NIL)
    }

    /// ADR-0037 §2.3: classify `ctx`'s (an `EVAL ..., context => $ctx`
    /// argument) routine identity into what the EVAL unit's `return` should
    /// do. `Mainline` both when `ctx` carries no routine identity at all
    /// (`eval_context_routine` returns `None` — either `ctx` is not a stamped
    /// pseudo-stash, or `CALLER::` named the mainline) and when it does but
    /// no live frame matches it (checked against `Dead` below only when a key
    /// IS present, so this covers the "not a frame-derived context" case,
    /// e.g. `context => SomePackage`, exactly like a bare package name has no
    /// dynamic-scope identity of its own).
    ///
    /// Liveness is a walk of `routine_stack` comparing `package::name`
    /// against the recorded key -- sound only because ADR-0037 Slice 1 made
    /// every sub dispatch path push a routine frame; a re-entrant same-named
    /// routine is indistinguishable by that key and resolves to the
    /// innermost live frame (searched from the top of the stack down),
    /// matching `return`'s own lexical semantics.
    ///
    /// ADR-0037 Slice 4: when a live frame matches, also resolve its
    /// registration clone id (`registration_clone_id`, keyed the same way
    /// `RuntimeError::return_target` is) so the caller can bake
    /// it onto the compiled EVAL unit's `Return` and target that frame
    /// specifically. `Live(None)` for a live frame with no resolvable id
    /// (e.g. an anonymous routine, which never registers
    /// `__mutsu_callable_id`) -- falls back to the pre-Slice-4 behavior of
    /// the first routine boundary catching the signal.
    fn classify_eval_context_routine(&self, ctx: &Value) -> EvalContextRoutineState {
        let Some(key) = crate::runtime::accessors_stash::eval_context_routine(ctx) else {
            return EvalContextRoutineState::Mainline;
        };
        let live_frame = self.routine_stack.iter().rev().find(|f| {
            !f.is_block && crate::qualified::qualified(f.package, f.name).as_str() == key
        });
        match live_frame {
            Some(frame) => {
                let target_id =
                    self.registration_clone_id(frame.package.as_str(), frame.name.as_str());
                EvalContextRoutineState::Live(target_id)
            }
            None => EvalContextRoutineState::Dead,
        }
    }
}

/// [`Interpreter::name_compile_failure`] without the backtrace.
// Cost: O(n), n = length of `code`.
/// Whether rakudo finds the compile error `e` once the unit is parsed: an
/// undeclared routine, a call that will never work.
// Cost: O(n), n = length of the message.
fn found_after_parse(e: &RuntimeError) -> bool {
    let undeclared = matches!(
        e.exception.as_deref().map(Value::view),
        Some(ValueView::Instance { class_name, .. })
            if class_name.as_str() == "X::Undeclared::Symbols"
    );
    undeclared || e.message.starts_with("Calling ") && e.message.contains(" will never work with ")
}

pub(super) fn place_compile_failure(e: &mut RuntimeError, compile_name: String, code: &str) {
    // A trait is applied at BEGIN time, whose errors name the unit without its
    // folder.
    let compile_name = match (
        e.exception.as_deref().map(Value::view),
        compile_name.rsplit_once('/'),
    ) {
        (Some(ValueView::Instance { class_name, .. }), Some((_, unit)))
            if class_name.as_str() == "X::Comp::Trait::Unknown" && unit.starts_with("EVAL_") =>
        {
            unit.to_string()
        }
        _ => compile_name,
    };
    if e.source_text().is_none() {
        e.set_source_file_text(compile_name.clone(), code.to_string());
    }
    if let Some(ValueView::Instance { attributes, .. }) = e.exception.as_ref().map(|exc| exc.view())
    {
        attributes.insert_if_absent("filename".to_string(), Value::str(compile_name.clone()));
        attributes.insert_if_absent("file".to_string(), Value::str(compile_name));
        // It is a compile-time error, which `X::Comp.gist` reports as
        // `===SORRY!===` with its position (#19994).
        attributes.insert_if_absent("is-compile-time".to_string(), Value::TRUE);
        if let (Some(line), Some(column)) = (e.line(), e.column())
            && !attributes.contains_key("pre")
            && !attributes.contains_key("post")
        {
            let start = crate::runtime::type_name_place::line_offset(code, line);
            let pos = code[..start].chars().count() + column.saturating_sub(1);
            let (pre, post) = crate::source_excerpt::prepost_of_pos(code, pos);
            attributes.insert("pre".to_string(), Value::str(pre));
            attributes.insert("post".to_string(), Value::str(post));
        }
    }
}

/// The synthesized name of the next `EVAL` compilation unit: `EVAL_0`,
/// `EVAL_1`, ... The counter is per process and is consumed only when a
/// name is actually synthesized, so an `EVAL ..., :filename` call does not
/// advance it (rakudo behaves the same way).
pub(super) fn next_eval_unit_name() -> String {
    crate::unit_source_file::next_eval_unit_name()
}

/// Is this compilation-unit name a *pseudo* name rather than a path?
///
/// `-e` (and `-`, a program read from stdin) are rakudo's own spellings for
/// a unit that has no file, and mutsu adds bracketed names of its own
/// (`<unknown>`, `<repl>`). None of them denotes a location, so
/// [`Interpreter::absolutify_unit_name`] must leave them alone: rakudo
/// reports a bare `-e` for `$?FILE` under `raku -e`, not `$*CWD/-e`.
///
/// A synthesized `EVAL` unit name (`EVAL_0`) is not in this set, but the
/// EVAL path never absolutifies it either (rakudo's `$?FILE` is bare
/// `EVAL_0`); an explicit relative `:filename` is still absolutified.
pub(crate) fn is_pseudo_unit_name(name: &str) -> bool {
    name == "-e" || name == "-" || (name.starts_with('<') && name.ends_with('>'))
}
