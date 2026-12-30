//! The expression lane of string `EVAL` (ADR-23291): a source that names
//! nothing and parses to a pure expression over operators
//! (`"3e0-4e0/5e0**6!".EVAL`).
//!
//! Such a unit cannot declare, import or refer to anything but operators, so
//! none of the unit preparation the full path does for declarations, names,
//! imports, pod and phasers has anything to do. The lane parses it with the
//! same parser, compiles it with the same compiler and runs it on the same VM;
//! it only skips that preparation and the RakuAST round trip of a tree nobody
//! can see. Debug builds take both skipped routes too and assert they agree.
//!
//! A lane declines by returning `None`, before any user code has run: the full
//! path then starts over and makes the diagnosis.

use super::*;
use crate::compiler::Compiler;
use crate::opcode::{CompiledCode, CompiledFns};
use std::cell::RefCell;

thread_local! {
    /// The compiler the lane's units share (ADR-23291 D4). Taken out while a
    /// unit compiles.
    static COMPILER: RefCell<Option<Box<Compiler>>> = const { RefCell::new(None) };
}

/// What [`Interpreter::enter_lane_unit`] replaced, for `leave_lane_unit`.
struct LaneFrame {
    side_frames: usize,
    unit: Symbol,
    env_file: Option<Value>,
    in_eval: Option<Value>,
    import_chain: Option<Vec<Symbol>>,
    import_unit: Option<Symbol>,
    region: Option<Symbol>,
    capture_key: Option<std::sync::Arc<str>>,
    context_lexicals: Option<HashSet<Symbol>>,
    block_depth: usize,
    routine_depth: usize,
    dispatch_floor: Option<u64>,
    monkey_typing: bool,
}

/// Whether `src` can only hold numbers, operators, parentheses and spaces.
// Cost: O(n), n = source length.
fn is_operator_source(src: &str) -> bool {
    // Quotes, blocks, subscripts, comments and statement separators; `<>` is
    // an error of its own.
    !src.is_empty()
        && !src.bytes().any(|b| b"\"'`#\\{}[]$@;".contains(&b))
        && !src.contains("<>")
        && crate::unit_source_text::source_names_nothing(src)
}

/// Whether `name` (`postfix:<!>`) can replace a built-in operator the parser
/// does not turn into a call.
fn overrides_builtin_operator(name: &str) -> bool {
    name.starts_with("infix:") || name.starts_with("prefix:")
}

impl Interpreter {
    /// Evaluate `args` as `EVAL` does if it is one plain string the expression
    /// lane takes; `None` (nothing has run) leaves it to the full path.
    // Cost: O(n + r), n = source length, r = registered routines (their
    // operator names), plus the run; O(n) when the source does not qualify.
    pub(super) fn eval_expression_lane(
        &mut self,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let [arg] = args else { return None };
        let ValueView::Str(src) = arg.view() else {
            return None;
        };
        let src = src.trim_end();
        if self.session_hidden_type_names().is_some() {
            return None;
        }
        if !is_operator_source(src) {
            return self.eval_reads_lane(src);
        }
        self.materialize_all_pending();
        let op_names = self.collect_operator_sub_names();
        let caller_operators = self.caller_operators();
        let (user_types, _) = self.eval_world_names();
        let parsed = crate::parser::parse_program_with_operators_and_user_subs(
            src,
            &op_names,
            &caller_operators,
            &[],
            &user_types,
            &[],
        );
        // The full path parses again, and reports what the parse warns of.
        let quiet = crate::parser::take_parse_warnings()
            .into_iter()
            .next()
            .is_none();
        let Ok((stmts, None)) = parsed else {
            return None;
        };
        if !quiet
            || !crate::runtime::eval_pure_unit::is_pure_expression_unit(&stmts)
            || !crate::runtime::eval_pure_unit::calls_only_operators(&stmts)
            || self
                .check_eval_static_refutations(&stmts, Some(src))
                .is_err()
        {
            return None;
        }
        #[cfg(debug_assertions)]
        self.assert_lane_tree_agrees(&stmts, &op_names);
        // The unit runs under its own `fatal`, as in `isolated_eval_unit`.
        let fatal = std::mem::take(&mut self.module.fatal_mode);
        let lexical_fatal = std::mem::take(&mut self.module.lexical_fatal_mode);
        let ran = if op_names.iter().any(|name| overrides_builtin_operator(name))
            || crate::runtime::eval_pure_unit::calls_a_routine(&stmts)
        {
            self.run_lane_unit_in_frames(&stmts)
        } else {
            self.run_lane_unit_alone(&stmts)
        };
        self.module.fatal_mode = fatal;
        self.module.lexical_fatal_mode = lexical_fatal;
        ran
    }

    /// PROTOTYPE (ADR-23291 amendment): a unit that only reads variables and
    /// calls routines and methods.
    // Cost: O(n + r), as `eval_expression_lane`, plus the run.
    fn eval_reads_lane(&mut self, src: &str) -> Option<Result<Value, RuntimeError>> {
        if src.is_empty()
            || src.bytes().any(|b| b"{};#`\\=!&:^".contains(&b))
            || crate::unit_source_text::source_may_read_compunit(src)
        {
            return None;
        }
        self.materialize_all_pending();
        let op_names = self.collect_operator_sub_names();
        let caller_operators = self.caller_operators();
        let subs = self.collect_eval_user_sub_names();
        let terms = self.collect_eval_user_value_term_names();
        let (user_types, _) = self.eval_world_names();
        let parsed = crate::parser::parse_program_with_operators_and_user_subs(
            src, &op_names, &caller_operators, &subs, &user_types, &terms,
        );
        let quiet = crate::parser::take_parse_warnings().is_empty();
        let Ok((stmts, None)) = parsed else { return None };
        if !quiet
            || !crate::runtime::eval_pure_unit::declares_nothing(&stmts)
            || self.check_eval_reads(&stmts, false).is_err()
            || self.check_eval_static_refutations(&stmts, Some(src)).is_err()
        {
            return None;
        }
        #[cfg(debug_assertions)]
        self.assert_lane_tree_agrees(&stmts, &op_names);
        let fatal = std::mem::take(&mut self.module.fatal_mode);
        let lexical_fatal = std::mem::take(&mut self.module.lexical_fatal_mode);
        let frame = self.enter_lane_unit();
        let (code, fns) = self.compile_block_value_opts(&stmts, true);
        let through_caller = std::mem::take(&mut self.module.eval_through_caller);
        self.push_eval_caller_frames(through_caller);
        let ran = self.run_lane_code(&code, &fns);
        self.pop_eval_caller_frames(through_caller);
        self.leave_lane_unit(frame);
        self.module.fatal_mode = fatal;
        self.module.lexical_fatal_mode = lexical_fatal;
        Some(ran)
    }

    /// Run a unit that calls no user code. Nothing can see its frames while it
    /// runs, so it gets none; if it throws (or answers a `Failure`), which has
    /// had no side effect, the full path runs it again and builds the exception
    /// with its frames.
    // Cost: O(n), n = size of the unit, plus the run.
    fn run_lane_unit_alone(&mut self, stmts: &[Stmt]) -> Option<Result<Value, RuntimeError>> {
        let (code, fns) = self.compile_lane_unit(stmts)?;
        let value = self.run_lane_code(&code, &fns).ok()?;
        if matches!(value.view(), ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("Failure"))
        {
            return None;
        }
        // The unit had a name, which nobody asked for: the next one is
        // numbered after it.
        crate::unit_source_file::skip_eval_unit_name();
        Some(Ok(value))
    }

    /// Run a unit that may call user code, inside the frames an `EVAL` puts
    /// around its unit: `CALLER::`, `callframe`, `$?FILE` and a backtrace see
    /// what the full path shows them.
    // Cost: O(n), n = size of the unit, plus the run.
    fn run_lane_unit_in_frames(&mut self, stmts: &[Stmt]) -> Option<Result<Value, RuntimeError>> {
        // An operator held in a lexical (`my &postfix:<!>`) needs the caller's
        // code variables seeded into the compile.
        if self
            .eval_scope_names()
            .iter()
            .flat_map(|scope| &scope.names)
            .any(|name| name.starts_with('&') && name.contains(":<"))
        {
            return None;
        }
        // A method's `EVAL` compiles under its declaring package, as in
        // `builtin_eval_in`.
        let method_package = self
            .routine_stack
            .last()
            .filter(|frame| frame.is_method)
            .map(|frame| frame.package.resolve())
            .map(|package| {
                let saved = self.current_package();
                self.set_current_package(package);
                saved
            });
        let frame = self.enter_lane_unit();
        let compiled = self.compile_lane_unit(stmts);
        let ran = compiled.map(|(code, fns)| {
            let through_caller = std::mem::take(&mut self.module.eval_through_caller);
            self.push_eval_caller_frames(through_caller);
            let ran = self.run_lane_code(&code, &fns);
            self.pop_eval_caller_frames(through_caller);
            ran
        });
        self.leave_lane_unit(frame);
        if let Some(saved) = method_package {
            self.set_current_package(saved);
        }
        ran
    }

    // Cost: O(s), s = open import sets around the call.
    fn enter_lane_unit(&mut self) -> LaneFrame {
        let unit = Symbol::intern(&crate::unit_source_file::next_eval_unit_name());
        crate::runtime::note_eval_unit_parent(unit, self.current_unit);
        let side_frames = {
            let depth = self.routine_stack.len();
            let line = self.current_source_line();
            let file = self.executing_source_file_sym();
            crate::runtime::experimental_pragma::inherit(file, unit);
            let package = self.current_package_sym();
            self.routine_stack
                .side
                .enter_eval(depth, unit, package, line, file)
        };
        let import_chain = self.eval_call_import_chain();
        let import_unit = self.executing_unit_sym();
        let (file_key, in_eval_key) = (crate::sym!("?FILE"), crate::sym!("__mutsu_in_eval"));
        let env_file = self.env.get_sym(file_key).cloned();
        self.env.insert_sym(file_key, Value::str(unit.resolve()));
        let in_eval = self.env.get_sym(in_eval_key).cloned();
        self.env.insert_sym_noting(in_eval_key, Value::TRUE);
        LaneFrame {
            side_frames,
            unit: std::mem::replace(&mut self.current_unit, unit),
            env_file,
            in_eval,
            import_chain: self.module.eval_import_chain.replace(import_chain),
            import_unit: self.module.eval_import_unit.replace(import_unit),
            region: self.module.eval_unit_region.take(),
            capture_key: self.module.eval_unit_capture_key.take(),
            context_lexicals: self.module.eval_context_lexicals.take(),
            block_depth: std::mem::replace(
                &mut self.module.eval_unit_block_depth,
                self.block_scope_depth + 1,
            ),
            routine_depth: std::mem::replace(
                &mut self.module.eval_unit_routine_depth,
                self.routine_stack.len(),
            ),
            dispatch_floor: self
                .dispatch
                .eval_dispatch_floor
                .replace(self.dispatch.dispatch_token_counter),
            monkey_typing: std::mem::take(&mut self.module.monkey_typing),
        }
    }

    // Cost: O(1).
    fn leave_lane_unit(&mut self, frame: LaneFrame) {
        self.routine_stack.side.leave(frame.side_frames);
        self.current_unit = frame.unit;
        for (key, saved) in [
            (crate::sym!("?FILE"), frame.env_file),
            (crate::sym!("__mutsu_in_eval"), frame.in_eval),
        ] {
            match saved {
                Some(value) => {
                    self.env.insert_sym_noting(key, value);
                }
                None => {
                    self.env.remove_sym(key);
                }
            }
        }
        self.module.eval_import_chain = frame.import_chain;
        self.module.eval_import_unit = frame.import_unit;
        self.module.eval_unit_region = frame.region;
        self.module.eval_unit_capture_key = frame.capture_key;
        self.module.eval_context_lexicals = frame.context_lexicals;
        self.module.eval_unit_block_depth = frame.block_depth;
        self.module.eval_unit_routine_depth = frame.routine_depth;
        self.dispatch.eval_dispatch_floor = frame.dispatch_floor;
        self.module.monkey_typing = frame.monkey_typing;
    }

    /// Compile a lane unit with the thread's shared compiler. `None` when that
    /// compiler is in use, or the unit names a scope around it.
    // Cost: O(n), n = size of `stmts`.
    fn compile_lane_unit(&mut self, stmts: &[Stmt]) -> Option<(CompiledCode, CompiledFns)> {
        if Compiler::names_outer_scope(stmts) {
            return None;
        }
        let _unit =
            crate::unit_source_file::UnitSourceFileGuard::enter(self.current_source_file_sym());
        let mut compiler = COMPILER
            .with(|shared| shared.borrow_mut().take())
            .unwrap_or_else(|| {
                let mut compiler = Box::new(Compiler::new());
                compiler.mark_as_eval_unit();
                compiler.mark_pure_expression_unit();
                compiler.lexical_scope_known = true;
                compiler
            });
        compiler.begin_reused_unit();
        compiler.static_class_hidden = self.current_class_is_hidden();
        let import_chain = self.eval_call_import_chain();
        compiler.seed_hidden_imports(match self.eval_scope_names() {
            [scope] => scope.imports_hidden_from(&import_chain),
            _ => Vec::new(),
        });
        compiler.seed_lexical_import_chain(import_chain);
        let in_routine = self.carrier_ambient_routineness(true);
        compiler.is_routine = in_routine;
        compiler.lexically_in_routine = in_routine;
        let package = self.carrier_package_context(true);
        compiler.enclosing_package = package.enclosing_package;
        compiler.set_current_package(package.scope);
        compiler.current_distribution = package.distribution;
        // The unit calls only operators, so it needs no other routine's binding.
        let operators: Vec<Symbol> = self
            .eval_scope_names()
            .iter()
            .flat_map(|scope| scope.routines.iter().copied())
            .filter(|name| name.with_str(|name| name.contains(":<")))
            .collect();
        compiler.reseed_enclosing_lexsubs(operators);
        let compiled = compiler.compile(stmts);
        COMPILER.with(|shared| *shared.borrow_mut() = Some(compiler));
        #[cfg(debug_assertions)]
        self.assert_lane_code_agrees(stmts, &compiled.0);
        Some(compiled)
    }

    // Cost: that of the unit's code.
    fn run_lane_code(
        &mut self,
        code: &CompiledCode,
        fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        self.block_scope_depth += 1;
        let ran = self.run_nested(code, fns);
        self.block_scope_depth -= 1;
        // The tail value travels on the VM stack (`unit_tail_on_stack`).
        ran.map(|value| value.unwrap_or(Value::NIL))
    }

    /// The lane compiles the parser's statements; the full path compiles what
    /// their RakuAST lowers to. They are the same statements (ADR-23291 D2).
    #[cfg(debug_assertions)]
    fn assert_lane_tree_agrees(&self, stmts: &[Stmt], op_names: &[String]) {
        let (_, world) = self.eval_world_names();
        let lowered = crate::rakuast::frontend::finish_eval_unit(
            stmts,
            crate::rakuast::frontend::eval_scope(world, Vec::new(), Vec::new(), op_names),
        )
        .map(|lowered| format!("{lowered:?}"));
        // A refused conversion (`None`) fails the comparison too.
        assert_eq!(
            Some(format!("{stmts:?}")),
            lowered.ok(),
            "the EVAL expression lane compiles other statements than RakuAST lowers to"
        );
    }

    /// The shared compiler emits what a fresh one does (ADR-23291 D4).
    #[cfg(debug_assertions)]
    fn assert_lane_code_agrees(&self, stmts: &[Stmt], code: &CompiledCode) {
        let (fresh, _) = self.compile_block_value_opts(stmts, true);
        // A folded `10 / 0e0` is a `Failure` constant: each compile makes its
        // own object, with its own id.
        let constant = |value: &Value| match value.view() {
            ValueView::Instance { class_name, .. } => format!("{class_name:?}"),
            _ => format!("{value:?}"),
        };
        let shape = |code: &CompiledCode| {
            let constants: Vec<String> = code.constants.iter().map(constant).collect();
            format!(
                "{:?} {:?} {:?} {:?} {:?}",
                code.ops, constants, code.op_lines, code.source_file, code.locals
            )
        };
        assert_eq!(
            shape(code),
            shape(&fresh),
            "the EVAL expression lane's compiler emitted other code than a fresh one"
        );
    }
}
