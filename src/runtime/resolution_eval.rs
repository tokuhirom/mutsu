use super::*;

/// Package facts shared by a carrier compile and its cache key.
pub(super) struct CarrierPackageContext {
    pub(super) scope: String,
    pub(super) enclosing_package: Option<String>,
    pub(super) distribution: Option<Value>,
}

/// The variables around a carrier's body that the body writes, by name.
#[derive(Default)]
pub(crate) struct ReportedWrites {
    pub(crate) names: Vec<String>,
    /// Those of `names` that may be bound to another container afterwards.
    pub(crate) rebound: Vec<String>,
}

/// What kind of body `eval_block_value_inner` runs, as far as its compile's
/// routine classification goes: an EVAL'd unit's mainline (ADR-0037) or an
/// body with no special EVAL activation (the ambient fallback).
#[derive(Clone, Copy)]
enum CarrierBody {
    EvalUnit,
    Unowned,
}

impl CarrierBody {
    fn is_eval_unit(self) -> bool {
        matches!(self, CarrierBody::EvalUnit)
    }
}

/// The names `&x` that `body` assigns to.
// Cost: O(n), n = size of `body`.
fn assigned_code_names(body: &[Stmt]) -> Vec<String> {
    use crate::ast_visit::{NameKind, Visit, walk_stmts};
    #[derive(Default)]
    struct Assigned(Vec<String>);
    impl<'ast> Visit<'ast> for Assigned {
        fn visit_name(&mut self, name: &str, kind: NameKind) {
            if matches!(kind, NameKind::AssignTarget) && name.starts_with('&') {
                self.0.push(name.to_string());
            }
        }
    }
    let mut assigned = Assigned::default();
    walk_stmts(&mut assigned, body);
    assigned.0
}

impl Interpreter {
    /// Whether `&name` in the running scope is a variable. A routine is bound
    /// under its own name.
    // Cost: O(1) expected.
    fn is_code_variable(&self, name: &str) -> bool {
        self.env.get(name).is_some_and(|value| {
            let value = value.deref_container();
            !matches!(value.view(), ValueView::Sub(code)
                if code.name.with_str(|own| Some(own) == name.strip_prefix('&'))
                    && self.resolve_function(&name[1..]).is_some())
        })
    }

    /// ADR-0037 §2.3: `in_routine` for an EVAL unit's mainline. Prefers the
    /// classification `builtin_eval` derived from an explicit `context => `
    /// argument's stamped routine identity; falls back to the ambient
    /// `enclosing_routine_exists()` when no `context` argument drove one (the
    /// unchanged, pre-ADR-0037 behavior — `sub f() { EVAL 'return 1' }` still
    /// returns from `f`).
    /// The `&`-lexicals an `EVAL` call site sees, for the EVAL compiler's
    /// `outer_code_var_names` (#11154): every plain user `&name` in the env
    /// whose callable is a lexical binding rather than the routine of that
    /// name (`env_callable_is_lexical_override` -- a `my &g = -> {...}`, a
    /// `&g` parameter) or sits in a cell, which only a variable does. EVAL resolves the caller's lexicals by name from the
    /// env, so the env is the call site's scope here.
    ///
    /// Cost: O(e), e = visible env names (one scan per EVAL compile).
    fn eval_site_amp_lexicals(&self) -> Vec<String> {
        let env = self.env();
        env.visible_user_keys_where(|k| k.starts_with('&') && crate::env::is_plain_user_lexical(k))
            .into_iter()
            .filter(|key| {
                env.get(key).is_some_and(|v| {
                    v.is_container_ref() || Self::env_callable_is_lexical_override(v, &key[1..])
                })
            })
            .collect()
    }

    fn eval_unit_in_routine(&self) -> bool {
        match self.eval.context_routine {
            Some(EvalContextRoutineState::Live(_)) => true,
            Some(EvalContextRoutineState::Mainline) | Some(EvalContextRoutineState::Dead) => false,
            // A block a routine merely calls (`law { EVAL 'return 5' }`) lies
            // in no routine unless one encloses it where it is written.
            None => {
                self.enclosing_routine_exists()
                    && self
                        .running_code()
                        .is_none_or(|code| code.is_routine || code.lexically_in_routine)
            }
        }
    }

    /// Compile a block with `eval_block_value`'s compiler context (routine
    /// scope, `$?PACKAGE`/`$?DISTRIBUTION`) without executing it. Pure
    /// compilation — touches no `env`, runs no user code — so the VM can call it
    /// (no env loan) and run the result in-place via `VM::run_nested` instead of
    /// the `mem::take`/`VM::new` ping-pong (CP-3 collapse).
    pub(crate) fn compile_block_value(
        &self,
        body: &[Stmt],
    ) -> (crate::opcode::CompiledCode, crate::opcode::CompiledFns) {
        self.compile_block_value_opts(body, false)
    }

    /// The `is_routine` / `lexically_in_routine` a carrier compile sets on its
    /// compiler: an EVAL unit's own answer (ADR-0037 §2.3), a regex literal's
    /// recorded definition-site answer when present, else whether any frame
    /// is live. Carrier bodies have no owning compiled code (regex code,
    /// fallback expressions, phasers and fallback routines). Narrowing the
    /// truly ad-hoc fallback to
    /// `enclosing_routine_exists()` would turn an anonymous `sub`'s legal
    /// `return` into a throw, since it pushes a block frame (ADR-0050 §3(a)).
    // Cost: O(1), plus `eval_unit_in_routine`'s frame walk for an EVAL unit.
    pub(super) fn carrier_ambient_routineness(&self, is_eval_unit: bool) -> bool {
        if is_eval_unit {
            self.eval_unit_in_routine()
        } else {
            self.env()
                .get_sym(Self::regex_routine_context_key())
                .map_or_else(|| !self.routine_stack.is_empty(), Value::truthy)
        }
    }

    /// The routines of the scopes around a regex literal that the literal holds
    /// bindings of (`regex_routines_key`): its code calls those.
    // Cost: O(d + n), d = env depth, n = the length of the name list.
    pub(super) fn carrier_regex_routines(&self, is_eval_unit: bool) -> Vec<Symbol> {
        if is_eval_unit {
            return Vec::new();
        }
        self.env()
            .get_sym(Self::regex_routines_key())
            .and_then(Value::as_str)
            .map(|names| {
                names
                    .split(' ')
                    .filter(|n| !n.is_empty())
                    .map(Symbol::intern)
                    .collect()
            })
            .unwrap_or_default()
    }

    /// The variables of a routine, or of a block of it, that the running regex
    /// literal closed over (`regex_own_names_key`).
    // Cost: O(d + n), d = env depth, n = the length of the name list.
    fn carrier_regex_own_names(&self, is_eval_unit: bool) -> Vec<Symbol> {
        if is_eval_unit {
            return Vec::new();
        }
        self.env()
            .get_sym(Self::regex_own_names_key())
            .and_then(Value::as_str)
            .map(|names| {
                let names = names.split(' ').filter(|n| !n.is_empty());
                names
                    .map(|n| Symbol::intern(n.trim_start_matches('=')))
                    .collect()
            })
            .unwrap_or_default()
    }

    /// The `CompiledCode::hides_held` of a unit about to run in the frame of
    /// the running code.
    // Cost: as `open_own_names`; for a code block of a regex as
    // `carrier_regex_own_names`.
    fn names_hiding_held(&self, is_eval_unit: bool) -> Vec<Symbol> {
        if is_eval_unit {
            return self
                .running_code()
                .map(|c| self.open_own_names(c))
                .unwrap_or_default();
        }
        self.env()
            .get_sym(Self::regex_own_names_key())
            .and_then(Value::as_str)
            .map(|names| {
                let marked = names.split(' ').filter_map(|n| n.strip_prefix('='));
                marked.map(Symbol::intern).collect()
            })
            .unwrap_or_default()
    }

    /// The variables that the running routine `code` declares around an `EVAL`
    /// call, or that the routine around it does when it is a unit of its own.
    // Cost: O(n * b), n = the names such a call can use, b = the open blocks.
    fn open_own_names(&self, code: &crate::opcode::CompiledCode) -> Vec<Symbol> {
        let names = code.eval_routine_scoped_names.iter();
        let own = names.filter(|sym| self.local_in_scope(code, **sym));
        own.chain(&code.hides_held).copied().collect()
    }

    /// Regex code belongs to its literal's package even when matched in a
    /// different caller. Other unowned bodies retain their dynamic package;
    /// EVAL uses its explicit context rule.
    // Cost: O(p), p = package name length.
    pub(super) fn carrier_package_context(&self, is_eval_unit: bool) -> CarrierPackageContext {
        if !is_eval_unit && let Some(package) = self.env().get_sym(Self::regex_package_key()) {
            let package = package.to_string_value();
            let distribution = self
                .env()
                .get_sym(Self::regex_distribution_key())
                .filter(|value| !value.is_nil())
                .cloned();
            return CarrierPackageContext {
                // Keep the active routine scope for lexical lookup; only the
                // enclosing package belongs to the stored regex literal.
                scope: self.routine_stack.last().map_or_else(
                    || package.clone(),
                    |frame| format!("{}::&{}", frame.package, frame.name),
                ),
                // Code of a composed role's rule names the class as its package,
                // not the role body's scope in it.
                enclosing_package: Some(match package.split_once("::&role:") {
                    Some((class, _)) => class.to_string(),
                    None => package,
                }),
                distribution,
            };
        }
        // A `load-source` unit is a compunit of its own: it is not written
        // inside the routine that called the loader.
        if is_eval_unit && self.module.standalone_eval_unit_depth == Some(self.routine_stack.len())
        {
            return CarrierPackageContext {
                scope: "GLOBAL".to_string(),
                enclosing_package: None,
                distribution: None,
            };
        }
        let current_package = self.current_package();
        // A `.map`/`.grep` block pulled by a routine of another package runs in
        // its own package without a frame: the innermost frame is not what an
        // `EVAL` in the block is written in.
        let frame = self.routine_stack.last().filter(|frame| {
            !is_eval_unit
                || self.eval.context_routine.is_some()
                || frame.package == self.current_package_sym()
                || frame.is_method && self.method_unit_package().is_none()
        });
        let (scope, enclosing_package) = if let Some(frame) = frame {
            (
                [frame.package.as_str(), "::&", frame.name.as_str()].concat(),
                Some(if is_eval_unit && self.eval.context_routine.is_some() {
                    current_package.clone()
                } else {
                    frame.package.resolve()
                }),
            )
        } else {
            (
                current_package.clone(),
                is_eval_unit.then(|| current_package.clone()),
            )
        };
        let distribution = self.module.current_distribution.clone().or_else(|| {
            self.module
                .world
                .package_distributions
                .read()
                .get(&current_package)
                .cloned()
        });
        CarrierPackageContext {
            scope,
            enclosing_package,
            distribution,
        }
    }

    /// The compiled chunk of the bytecode frame running now (the one calling
    /// `EVAL`), or `None` outside one.
    // Cost: O(1).
    pub(crate) fn running_code(&self) -> Option<&crate::opcode::CompiledCode> {
        if self.current_code == 0 {
            return None;
        }
        // SAFETY: `current_code` is the address of the live bytecode frame's
        // `CompiledCode`, kept alive for the whole frame by `vm_call_*`; the
        // reference does not outlive `&self`, during which the frame runs.
        Some(unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) })
    }

    /// The names the static scopes around the running `EVAL` call declare
    /// (`CompiledCode::eval_scopes`): those of the call's own scope, or of
    /// every scope the chunk calls `EVAL` in when the call did not say which.
    // Cost: O(1).
    pub(crate) fn eval_scope_names(&self) -> &[crate::opcode::EvalScope] {
        let Some(code) = self.running_code() else {
            return &[];
        };
        match self.eval.site {
            Some((chunk, scope)) if chunk == self.current_code => {
                let scope = scope as usize;
                code.eval_scopes.get(scope..=scope).unwrap_or(&[])
            }
            _ => &code.eval_scopes,
        }
    }

    /// A compiler for code nothing compiled owns, set up for the package and
    /// routine running now.
    // Cost: O(1), plus `carrier_package_context` and, for an EVAL unit, its
    // frame walk.
    fn carrier_compiler(&self, is_eval_unit: bool) -> crate::compiler::Compiler {
        let mut compiler = crate::compiler::Compiler::new();
        compiler.static_class_hidden = self.current_class_is_hidden();
        // For an EVAL'd compilation unit's mainline the question is whether a
        // *routine* lexically encloses the `EVAL` call — and a mainline
        // `{ ... }` block, a `for` body and a closure all push a `RoutineFrame`
        // too (`is_block: true`), so `!routine_stack.is_empty()` answers a
        // different one. Counting a block frame made an `EVAL` run from inside
        // such a block compile its snippet as "inside a routine", and a
        // `return` in the snippet's own pointy block then did a *non-local*
        // return — out of whatever sub later called that block — instead of
        // throwing `X::ControlFlow::Return`
        // (`roast/S04-statements/return.t` test 15). Both flags feed the same
        // decision (`compile_closure_body_of_kind` ORs them into a
        // nested block's own), so both ask the same question.
        //
        // For unowned fragments the live frame also answers their activation
        // scope. Owned closure bodies run their definition-site bytecode, so
        // there is no second, competing routineness to carry here.
        let ambient = self.carrier_ambient_routineness(is_eval_unit);
        compiler.is_routine = ambient;
        compiler.lexically_in_routine = ambient;
        let package = self.carrier_package_context(is_eval_unit);
        compiler.enclosing_package = package.enclosing_package;
        compiler.set_current_package(package.scope);
        compiler.current_distribution = package.distribution;
        if !is_eval_unit && !self.regex_state.hands_declarations_over.take() {
            // A regex code block, a `where` clause: nothing here tells which
            // variables the scopes around it declare (#25660).
            compiler.set_detached_from_scopes();
        }
        compiler
    }

    /// The compiled signature-time expressions of `pd`. A parameter a
    /// declaration compiled carries them already; one built at run time
    /// (introspection, `.assuming`) has them compiled here on the first
    /// request, once for all its clones.
    // Cost: O(1) once compiled; O(e) the first time, e = the size of the
    // parameter's expressions.
    pub(crate) fn param_chunks<'p>(
        &self,
        pd: &'p crate::ast::ParamDef,
    ) -> Option<&'p crate::param_code::ParamChunks> {
        use crate::param_code::ParamCode;
        if let Some(chunks) = pd.code.chunks() {
            return Some(chunks);
        }
        let _unit_file =
            crate::unit_source_file::UnitSourceFileGuard::enter(self.current_source_file_sym());
        let mut compiler = self.carrier_compiler(false);
        compiler.seed_lexical_import_chain(self.eval_lexical_import_chain());
        compiler.runtime_param_chunks(pd)
    }

    /// Compile a block, marking EVAL's mainline with its own activation scope.
    pub(crate) fn compile_block_value_opts(
        &self,
        body: &[Stmt],
        is_eval_unit: bool,
    ) -> (crate::opcode::CompiledCode, crate::opcode::CompiledFns) {
        // Entered before the compiler exists: `Compiler::new` builds the
        // top-level chunk, which takes its unit stamp from this guard (see
        // the ADR-0106 note at the compile below).
        let _unit_file =
            crate::unit_source_file::UnitSourceFileGuard::enter(self.current_source_file_sym());
        let mut compiler = self.carrier_compiler(is_eval_unit);
        let mut eval_routine_names: Vec<crate::symbol::Symbol> = Vec::new();
        if !is_eval_unit {
            // `my &x` around a regex or a `where` clause is a container that
            // its code may assign (#24508).
            let names = assigned_code_names(body);
            compiler.seed_eval_caller_code_vars(
                names
                    .iter()
                    .filter(|name| self.is_code_variable(name))
                    .map(String::as_str),
            );
        }
        if is_eval_unit {
            compiler.mark_as_eval_unit();
            compiler.eval_answers_value = self
                .module
                .evals_through_caller
                .last()
                .copied()
                .unwrap_or(false);
            if let [scope] = self.eval_scope_names()
                && crate::compiler::Compiler::names_outer_scope(body)
            {
                compiler.seed_outside_scopes(&scope.scopes, true);
            }
            // A closure's lexical outer may live in a parent env tier. The
            // EVAL compiler needs its term namespace there too when recording
            // argument sources for `is rw` calls (#19755).
            let pure_unit = crate::runtime::eval_pure_unit::is_pure_expression_unit(body);
            if pure_unit {
                compiler.mark_pure_expression_unit();
            }
            if !(pure_unit && crate::runtime::eval_pure_unit::calls_only_operators(body)) {
                let lexical_env = self.env().flattened_static_view();
                compiler.seed_eval_outer_term_names(lexical_env.iter().filter_map(|(key, _)| {
                    crate::term_names::term_spelling(key.as_str()).map(str::to_string)
                }));
                // `O::I` of a `my class O` around the unit. Which `O` that is,
                // the code of the call knows, where it declares one.
                let written = match self.eval_scope_names() {
                    [scope] => Some(scope),
                    _ => None,
                };
                let visible = lexical_env.iter().filter_map(|(key, value)| {
                    (matches!(value.view(), ValueView::Package(_))
                        && crate::symbol::may_have_lexical_storage(*key)
                        && !written.is_some_and(|scope| scope.declares_package(key.as_str())))
                    .then(|| Some((key.resolve(), self.lexical_package_storage(*key)?.resolve())))
                    .flatten()
                });
                // The spelling alone names the others.
                let hidden: Vec<_> = written
                    .map_or(&[][..], |scope| &scope.packages)
                    .iter()
                    .filter(|package| {
                        package.full != package.name
                            || lexical_env.get(&package.name).is_some_and(|value| {
                                !matches!(value.view(), ValueView::Package(ty)
                                    if ty.as_str() == package.name)
                            })
                    })
                    .cloned()
                    .collect();
                compiler.seed_outer_lexical_packages(visible, &hidden);
            }
            compiler.eval_unit_lax = body
                .iter()
                .any(|s| matches!(s, Stmt::No { module, .. } if module == "strict"));
            // An `EVAL` inside a block that `use`s a module sees what the
            // block imported (ADR-8751): its bareword calls read the sets of
            // the blocks running around it.
            let import_chain = self.eval_call_import_chain();
            compiler.seed_lexical_import_chain(import_chain.clone());
            // Every scope of the chunk stands for a call that did not say
            // which one it runs in: nothing is known then.
            if let [scope] = self.eval_scope_names() {
                compiler.seed_eval_nearest_code_vars(&scope.code_vars);
                compiler.seed_hidden_imports(scope.imports_hidden_from(&import_chain));
                compiler.seed_outside_eval_names(&scope.names);
                // A `\x` of the calling code is a variable, which a routine of
                // the unit closes over.
                let sigilless: Vec<String> = scope
                    .names
                    .iter()
                    .filter_map(|name| crate::term_names::term_spelling(name))
                    .map(str::to_string)
                    .collect();
                compiler.seed_enclosing_sigilless(&sigilless);
                compiler.seed_enclosing_type_terms(&scope.type_terms);
                compiler.seed_types_over_terms(&scope.types_over_terms);
                compiler.seed_constants_over_terms(&scope.constants_over_terms);
                compiler.seed_own_native_named_types(&scope.own_native_names);
            }
            // An `EVAL`'s own top-level `use` is lexical to the EVAL'd unit,
            // as a block's is to the block: it binds in an import set too.
            compiler.enter_eval_unit_lexical_uses(body);
            // The routines the unit declares are written inside its import
            // scope: what the unit's `use` imported is in their lexical outer.
            if let Some(region) = self.module.eval_unit_region {
                compiler.seed_import_region(region);
            }
            if let Some(code) = self.running_code() {
                compiler.seed_eval_caller_code_vars(
                    self.eval_scope_names()
                        .iter()
                        .flat_map(|scope| &scope.names)
                        .map(String::as_str),
                );
                compiler.seed_eval_lexsubs(
                    self.eval_scope_names()
                        .iter()
                        .flat_map(|scope| scope.routines.iter().copied()),
                    body,
                );
                // The routines around the `EVAL` call are around the unit too:
                // their bindings shadow a same-named class/package `my`, in the
                // unit's own code and in the closures it makes (#21673).
                let in_method = self.routine_stack().last().is_some_and(|f| f.is_method);
                compiler.seed_eval_our_beside_my(code, in_method, body);
                eval_routine_names = code.eval_routine_scoped_names.clone();
                // The list is the chunk's: a variable of a block that is over,
                // or still to come, is not around this call.
                eval_routine_names.retain(|sym| {
                    !code.local_hides_outer(*sym)
                        || code.is_routine_scoped_free(*sym)
                        || self.local_in_scope(code, *sym)
                });
                // Nor is a block's in the package's body, where the routine
                // has one of the name.
                let mut of_body_blocks = code.body_block_free.clone();
                of_body_blocks.retain(|sym| {
                    !code.is_routine_scoped_free(*sym) && !self.local_in_scope(code, *sym)
                });
                eval_routine_names.extend_from_slice(&of_body_blocks);
                compiler.seed_body_block_names(&of_body_blocks);
                compiler.routine_scoped_names.extend(
                    eval_routine_names
                        .iter()
                        .map(|sym| sym.as_str().to_string()),
                );
            }
        } else {
            // A body nothing owns (a regex code block, a `where` clause run by
            // name, a phaser) calls what the `use`s around the running code
            // imported. A built-in operator's fallback evaluation sees no
            // operator candidates (`builtin_op_fallback_depth`).
            compiler.seed_lexical_import_chain(self.eval_lexical_import_chain());
            let around = self.carrier_regex_routines(is_eval_unit);
            compiler.seed_routines_over_imports(&self.carrier_package_routines(body, &around));
            compiler.seed_enclosing_lexsubs(around);
            // `e++` of a `my \e` steps the variable.
            compiler.seed_enclosing_sigilless(&self.visible_sigilless_variables());
            // `my &x; / a {&x = {9}} /` stores in the variable (#24508).
            if let Some(code) = self.running_code() {
                compiler.seed_constants_over_terms(&code.constants_over_terms);
                // Its variables of a block in a class body are nearer than the
                // class's.
                eval_routine_names = code.body_block_free.clone();
                eval_routine_names.extend(self.carrier_regex_own_names(is_eval_unit));
                let slots = code.locals.iter().filter(|name| name.starts_with('&'));
                // A `sub` of the rule's package hides one of a scope around it.
                let vars = slots.chain(&code.outer_code_var_names);
                let package = self.current_package_sym();
                compiler.seed_enclosing_code_vars(vars.filter(|name| {
                    crate::qualified::is_global_package(package)
                        || code.package == Some(package)
                        || !self.package_declares_sub(package, &name[1..])
                }));
            }
        }
        // ADR-0037 §2.3: only meaningful together with `is_routine == false`
        // — see the field's doc comment on `Compiler`.
        compiler.eval_context_dead_routine =
            is_eval_unit && self.eval.context_routine == Some(EvalContextRoutineState::Dead);
        if is_eval_unit {
            compiler.seed_outer_code_var_names(self.eval_site_amp_lexicals());
            // The EVAL unit's enclosing scopes are the seeded names, so a
            // `&name` read that none of them binds names the unit's routine,
            // never a caller's `my &name` (#10997).
            compiler.lexical_scope_known = true;
        }
        if is_eval_unit {
            let package = self.carrier_package_context(true).scope;
            compiler.seed_eval_unit_package_ours(body, self.package_our_names(&package));
        }
        // ADR-0106 Slice 0: stamp the chunks this compile produces with the unit
        // they belong to. `?FILE` already names it in every case: the script or
        // module for an ordinary closure/sub body recompiled here, and the
        // EVAL's own synthesized unit name (`EVAL_<N>`, scoped around the
        // compile by `builtin_eval`) for an `EVAL`'d one. Deriving it from
        // `?FILE` rather than minting a second identity is what keeps
        // `location_at` agreeing with the file a backtrace reports.
        // The parse that read the unit's `use v6.x` has restored the calling
        // unit's revision by now; the compile sees the unit's own (a revision
        // gate such as 6.c's dynamic `Regex.Bool` topic).
        let unit_version = is_eval_unit
            .then(|| body.iter().find_map(crate::parser::language_version_of_use))
            .flatten();
        let saved_version = unit_version.as_ref().map(|version| {
            let saved = crate::parser::current_language_version();
            crate::parser::set_current_language_version(version);
            saved
        });
        // `$*RAKU.version` is the revision of the unit compiled last: the
        // EVAL's own `use v6.x`, else the calling unit's (#18867).
        if is_eval_unit {
            let version = unit_version
                .clone()
                .unwrap_or_else(crate::parser::current_language_version);
            crate::runtime::io_sysinfo::set_shared_raku_language_version(&version);
        }
        let (mut code, mut fns) = compiler.compile(body);
        if !eval_routine_names.is_empty() {
            code.routine_scoped_free = eval_routine_names;
        }
        code.hides_held = self.names_hiding_held(is_eval_unit);
        if is_eval_unit
            && code.body_block_free.is_empty()
            && let Some(caller) = self.running_code()
        {
            let hidden = |sym: &Symbol| {
                caller.is_routine_scoped_free(*sym) || self.local_in_scope(caller, *sym)
            };
            let names = caller.body_block_free.iter().filter(|sym| !hidden(sym));
            code.body_block_free = names.copied().collect();
        }
        // The enclosing package bodies of an EVAL are those of its caller.
        if is_eval_unit && let Some(caller) = self.running_code() {
            code.package_homes.clone_from(&caller.package_homes);
        }
        if let Some(saved) = saved_version {
            crate::parser::set_current_language_version(&saved);
        }
        self.lexicals
            .inherit_frame_lexical_for_body(body, &mut code, &mut fns);
        // ADR-0037 Slice 4: bake the resolved target callable id onto this
        // unit's own `CompiledCode` (not a `Compiler` field, and not an
        // `OpCode::Return` payload -- see the ADR's §5 Slice 4 note on the
        // opcode size guard) so every `OpCode::Return` this chunk's own
        // top-level statements emit targets the context routine specifically,
        // past any intervening routine boundary, instead of being caught by
        // the first one the signal reaches. A nested closure/sub compiled
        // from *inside* this body gets its own fresh `Compiler`/`CompiledCode`
        // (`compile_closure_body_of_kind`) that never sees this
        // field, so this only affects `return` written directly in the EVAL
        // unit's own mainline -- exactly `EVAL`'s own compilation unit, not
        // a routine the snippet itself declares.
        if is_eval_unit
            && let Some(EvalContextRoutineState::Live(Some(target_id))) = self.eval.context_routine
        {
            code.eval_context_target_callable_id = Some(target_id);
        }
        (code, fns)
    }

    pub(crate) fn eval_block_value(&mut self, body: &[Stmt]) -> Result<Value, RuntimeError> {
        self.eval_block_value_inner(body, CarrierBody::Unowned, false, None, None, None)
    }

    /// `eval_block_value`, but for a body that belongs to a specific,
    /// stable `SubData` instance (`cache_id`, its `.id`) — reuses a compiled
    /// chunk from a previous call with the same ambient compile context
    /// instead of recompiling the AST every time (see
    /// `todo/deep/eval-block-value-recompiles-every-call.md`). Safe to call
    /// repeatedly on the same `data.id`/`body` pair: a mismatched context
    /// (rare — the same block invoked from a differently-scoped call site)
    /// falls back to a fresh compile rather than serving a wrong result.
    pub(crate) fn eval_block_value_cached(
        &mut self,
        body: &[Stmt],
        cache_id: u64,
    ) -> Result<Value, RuntimeError> {
        self.eval_block_value_inner(
            body,
            CarrierBody::Unowned,
            false,
            Some(CarrierCacheKey::Id(cache_id)),
            None,
            None,
        )
    }

    /// [`Interpreter::eval_block_value_cached`] for declarations of a pattern
    /// (`:my \y = 5`), which leave their variables in the env.
    // Cost: as `eval_block_value_cached`.
    pub(crate) fn eval_pattern_declarations(
        &mut self,
        body: &[Stmt],
        cache_id: Option<u64>,
    ) -> Result<Value, RuntimeError> {
        self.regex_state.hands_declarations_over.set(true);
        match cache_id {
            Some(id) => self.eval_block_value_cached(body, id),
            None => self.eval_block_value(body),
        }
    }

    /// [`Interpreter::eval_block_value_cached`], keyed by the body's **parse
    /// site** rather than by a per-value id.
    ///
    /// This is the right key for a closure literal's body: every instantiation
    /// of one literal shares the pool-owned `Arc` (`closure_body_arc`), so the
    /// compiled chunk is reused across instantiations instead of being rebuilt
    /// for each one. See [`CarrierCacheKey`].
    ///
    pub(crate) fn eval_block_value_cached_for_site(
        &mut self,
        body: &std::sync::Arc<Vec<Stmt>>,
    ) -> Result<Value, RuntimeError> {
        self.eval_block_value_inner(
            body,
            CarrierBody::Unowned,
            false,
            Some(CarrierCacheKey::Site(std::sync::Arc::clone(body))),
            None,
            None,
        )
    }

    /// [`Interpreter::eval_block_value`] for the body of a registered
    /// `token`/`rule` declaration `def`: its compiled chunk is reused across
    /// evaluations, keyed by the registration (`decl_order`). A def built
    /// outside a registration path (`decl_order == 0`) is compiled afresh.
    // Cost: O(1) on a hit (one hash probe and a context-key compare);
    // O(b) on a miss, b = the body's size.
    pub(crate) fn eval_decl_body_value(
        &mut self,
        def: &crate::ast::FunctionDef,
    ) -> Result<Value, RuntimeError> {
        if def.decl_order == 0 {
            return self.eval_block_value(&def.body);
        }
        self.eval_block_value_inner(
            &def.body,
            CarrierBody::Unowned,
            false,
            Some(CarrierCacheKey::Decl(def.decl_order)),
            None,
            None,
        )
    }

    /// [`Interpreter::eval_block_value_cached`], additionally reporting the
    /// block's compile-time `free_var_writes` — the free variables the body
    /// *assigns* — into `free_var_writes_out`.
    ///
    /// The regex engine's `<?{ … }>` / `<!{ … }>` assertion path uses this to
    /// carry an assignment through to the caller's compiled local slot without
    /// the env snapshot + binding-identity diff a plain `{ … }` block pays
    /// (`eval_regex_code_block_body`): an assertion is evaluated at *every*
    /// cursor position, and ADR-0009 deliberately kept that path snapshot-free.
    /// The compiler already knows the exact set, so an assertion that assigns
    /// nothing reports nothing and costs nothing.
    pub(crate) fn eval_block_value_cached_reporting_writes(
        &mut self,
        body: &[Stmt],
        cache_id: u64,
        free_var_writes_out: &mut ReportedWrites,
    ) -> Result<Value, RuntimeError> {
        self.eval_block_value_inner(
            body,
            CarrierBody::Unowned,
            false,
            Some(CarrierCacheKey::Id(cache_id)),
            Some(free_var_writes_out),
            None,
        )
    }

    /// [`Interpreter::eval_block_value_cached_reporting_writes`] for a body
    /// that has no cache id.
    pub(crate) fn eval_block_value_reporting_writes(
        &mut self,
        body: &[Stmt],
        free_var_writes_out: &mut ReportedWrites,
    ) -> Result<Value, RuntimeError> {
        self.eval_block_value_inner(
            body,
            CarrierBody::Unowned,
            false,
            None,
            Some(free_var_writes_out),
            None,
        )
    }

    /// Run a chunk the compiler built from a signature expression (ADR-0133)
    /// with `eval_block_value`'s carrier semantics — topic restore, block
    /// scope, lexical registry/code-env undo, `let` restore — and without
    /// compiling anything.
    ///
    /// `record_free_var_writes` records the chunk's compile-time
    /// `free_var_writes` for the caller-slot writeback (retain-on-miss list).
    /// Code that runs by name — a `where` clause, notably — can mutate a
    /// caller lexical (`where { $t ~= 'a' }`). The write reaches `env`, but
    /// the owning caller *slot* is only refreshed if the name is recorded.
    /// The compiler already knows exactly which free variables the chunk
    /// writes, so record those and nothing else. (Diffing `env` before/after is
    /// not a usable substitute: `Env::iter` walks only this tier's overlay, and
    /// a nested call can flatten the parent chain into it mid-block, which
    /// makes every inherited lexical look brand-new — see PLAN 8.22.)
    pub(crate) fn eval_precompiled_block_value(
        &mut self,
        chunk: &crate::opcode::CompiledDeclExpr,
        record_free_var_writes: bool,
    ) -> Result<Value, RuntimeError> {
        self.eval_block_value_inner(
            &[],
            CarrierBody::Unowned,
            record_free_var_writes,
            None,
            None,
            Some(chunk),
        )
    }

    /// `eval_block_value` for an EVAL'd compilation unit's mainline (see
    /// `Compiler::mark_as_eval_unit`), also reporting the free variables the
    /// unit assigns into `free_var_writes_out` (topic and system names
    /// included; the caller filters).
    pub(crate) fn eval_unit_value(
        &mut self,
        body: &[Stmt],
        free_var_writes_out: &mut Vec<String>,
    ) -> Result<Value, RuntimeError> {
        // An EVAL'd unit records its free-variable writes for the same reason a
        // `where` clause does, and more urgently: `EVAL '$a = 32'` assigns to a
        // caller lexical whose NAME exists only in the snippet's source, so the
        // ENCLOSING frame's compiler never saw the write. Every compile-time filter
        // in that frame's exit writeback (`free_var_syms`, `free_var_writes`,
        // `captured_names`, "the caller env already has the key") therefore rejects
        // it, and the assignment died with the frame as soon as the EVAL ran one
        // closure-invocation or routine deep. The SNIPPET's own compiler does know
        // — `$a` is a free variable it writes — so record exactly that set; the
        // retain-on-miss list then refreshes the slot in whichever frame declares
        // the lexical, and `propagate_pending_caller_writes` carries the value
        // across each intervening frame exit.
        let mut writes = ReportedWrites::default();
        let result = self.eval_block_value_inner(
            body,
            CarrierBody::EvalUnit,
            true,
            None,
            Some(&mut writes),
            None,
        );
        free_var_writes_out.append(&mut writes.names);
        result
    }

    /// The context `compile_block_value_opts` folds into a fresh `Compiler`
    /// for `body` without actually
    /// compiling. Used as the carrier-compile cache's lookup/store key.
    /// Must stay in exact sync
    /// with `compile_block_value_opts`'s own derivation of `in_routine`,
    /// `scope`, and `compiler.current_distribution`; a divergence here would
    /// only cause spurious cache misses (safe), never a wrong cache hit,
    /// since a genuine wrong-key situation just means the two computations
    /// disagree and this key stops matching future identical calls — but
    /// keep them matching so the cache actually helps.
    fn carrier_compile_ctx_key(&self, is_eval_unit: bool) -> CarrierCompileCtxKey {
        let ambient = self.carrier_ambient_routineness(is_eval_unit);
        let package = self.carrier_package_context(is_eval_unit);
        CarrierCompileCtxKey {
            is_eval_unit,
            in_routine: ambient,
            scope: package.scope,
            import_chain: if !is_eval_unit {
                self.eval_lexical_import_chain()
            } else {
                Vec::new()
            },
            regex_routines: self.carrier_regex_routines(is_eval_unit),
            regex_own_names: self.carrier_regex_own_names(is_eval_unit),
            hides_held: self.names_hiding_held(is_eval_unit),
            distribution: package.distribution,
            eval_context_routine: if is_eval_unit {
                self.eval.context_routine
            } else {
                None
            },
        }
    }

    /// Compile `body` for `eval_block_value_inner`, reusing a previous
    /// compile for the same `(cache_id, ambient context)` pair when one
    /// exists. See `CarrierCompileCache`'s doc comment for why this is sound
    /// and why the `Arc` is what re-enables JIT hotness tracking (cloning a
    /// `CompiledCode` resets its `JitCodeState`; cloning the `Arc` does not).
    fn compile_block_value_cached(
        &mut self,
        body: &[Stmt],
        is_eval_unit: bool,
        cache_id: CarrierCacheKey,
    ) -> (
        std::sync::Arc<crate::opcode::CompiledCode>,
        std::sync::Arc<crate::opcode::CompiledFns>,
    ) {
        let key = self.carrier_compile_ctx_key(is_eval_unit);
        if let Some(entries) = self.caches.carrier_compile_cache.get(&cache_id)
            && let Some((_, code, fns)) = entries.iter().find(|(k, ..)| *k == key)
        {
            crate::vm::vm_stats::record_carrier_compile(true);
            return (code.clone(), fns.clone());
        }
        crate::vm::vm_stats::record_carrier_compile(false);
        let (code, fns) = self.compile_block_value_opts(body, is_eval_unit);
        let code = std::sync::Arc::new(code);
        let fns = std::sync::Arc::new(fns);
        let entries = self
            .caches
            .carrier_compile_cache
            .entry(cache_id)
            .or_default();
        if entries.len() >= CARRIER_COMPILE_CACHE_MAX_CONTEXTS_PER_ID {
            entries.remove(0);
        }
        entries.push((key, code.clone(), fns.clone()));
        (code, fns)
    }

    /// [`Self::eval_block_value_in_revision`], with an EVAL'd unit's own
    /// `use v6.x` as the revision in force while it runs when it is newer than
    /// the caller's: a `Str.AST` in it parses its string under that revision.
    // Cost: O(s) besides the run, s = statements of an EVAL'd unit.
    fn eval_block_value_inner(
        &mut self,
        body: &[Stmt],
        kind: CarrierBody,
        record_free_var_writes: bool,
        cache_id: Option<CarrierCacheKey>,
        free_var_writes_out: Option<&mut ReportedWrites>,
        precompiled: Option<&crate::opcode::CompiledDeclExpr>,
    ) -> Result<Value, RuntimeError> {
        let own_version = kind
            .is_eval_unit()
            .then(|| body.iter().find_map(crate::parser::language_version_of_use))
            .flatten();
        let caller_version = own_version.and_then(|version| {
            let caller = crate::parser::current_language_version();
            (version > caller).then(|| {
                crate::parser::set_current_language_version(&version);
                caller
            })
        });
        let result = self.eval_block_value_in_revision(
            body,
            kind,
            record_free_var_writes,
            cache_id,
            free_var_writes_out,
            precompiled,
        );
        if let Some(caller) = caller_version {
            crate::parser::set_current_language_version(&caller);
        }
        result
    }

    /// Read the unread Lists an `EVAL` unit that declared routines returns: the
    /// value itself, or the elements of a list. The unit's routines leave the
    /// registry as it ends, and a block that runs later finds them there by
    /// name, so `EVAL 'sub f {...}; (^3).map({ f $_ }).List'` runs its block now.
    // Cost: O(n) plus the elements read, n = elements of `value`.
    fn read_lists_of_ending_unit(&mut self, value: &Value) -> Result<(), RuntimeError> {
        if value.is_unread_list() {
            return self.reify_unread_lists(value);
        }
        for item in value.as_list_items().unwrap_or_default().to_vec() {
            if item.is_unread_list() {
                self.reify_unread_lists(&item)?;
            }
        }
        Ok(())
    }

    fn eval_block_value_in_revision(
        &mut self,
        body: &[Stmt],
        kind: CarrierBody,
        record_free_var_writes: bool,
        cache_id: Option<CarrierCacheKey>,
        free_var_writes_out: Option<&mut ReportedWrites>,
        precompiled: Option<&crate::opcode::CompiledDeclExpr>,
    ) -> Result<Value, RuntimeError> {
        let is_eval_unit = kind.is_eval_unit();
        if body.is_empty() && precompiled.is_none() {
            return Ok(Value::NIL);
        }
        let let_mark = self.control.let_saves_len();
        // Taken here, so a block the body itself evaluates restores its own.
        let keep_let_saves = std::mem::take(&mut self.regex_state.keep_let_saves);
        // All five snapshots are refcount bumps, not copies: every one of these
        // tables is a copy-on-write `Arc` (`Registry::functions`,
        // `Registry::proto_functions`, `Registry::proto_subs`, and the two
        // `Interpreter` operator tables), so the O(registered routines) copy
        // happens on the block's first registry *write* — and only if this
        // snapshot is still alive then. It used to be taken here unconditionally,
        // which cost 3% of a grammar-action workload's instructions in
        // `RawTable::clone` alone, all of it thrown away unused by the
        // declaration-free block the guarded restore below describes (#7887).
        let mut saved_functions = self.types.routines().functions.clone();
        let saved_proto_subs = self.types.routines().proto_subs_snapshot();
        let saved_proto_functions = self.types.routines().proto_functions.clone();
        let saved_operator_assoc = self.dispatch.operator_assoc.clone();
        let saved_user_declared_infix_ops = self.dispatch.user_declared_infix_ops.clone();
        // Sub/proto/operator declarations in block scope are lexical, so the
        // registry is snapshotted here and restored on block exit. The restore
        // reassigns the three registry maps through `registry_mut()`, which bumps
        // the per-interpreter snapshot generation (invalidating the #4408
        // regex/grammar snapshot cache). But the overwhelmingly common block —
        // a grammar `token` body that is just a regex literal, run ~55x/parse —
        // writes nothing to the registry, so that restore (and its generation
        // bump) is pure overhead. Every registry write goes through
        // `registry_mut()`, which bumps `registry_write_gen`; snapshot the
        // generation here and skip the restore entirely when it is unchanged
        // after the block (nothing was declared — including via a `require`/`use`
        // or any other call, since those bump the generation too). This is sound
        // regardless of what the block does: only an actual registry write can
        // change the generation.
        let registry_gen_before = self
            .types
            .registry_write_gen
            .load(std::sync::atomic::Ordering::Relaxed);
        // `&`-code vars and their `__mutsu_callable_id::` markers are lexical to
        // this block too; snapshot them so a block-local `sub`/`my &foo` binding
        // does not leak its env entries into the caller.
        //
        // Driven off `Env::code_env_keys`, the env's own index of those keys,
        // rather than a full overlay walk: a carrier block runs *per regex
        // cursor position* / per grammar `token` body, and the two O(env) scans
        // this pair used to cost were ~17% of a `<?{ … }>`-driven match (#7575).
        // The index is a superset, so read each key back through `overlay_get`.
        let code_keys = self.env.code_env_keys();
        let saved_code_env: std::collections::HashMap<Symbol, Value> = code_keys
            .iter()
            .filter_map(|k| self.env.overlay_get_sym(*k).map(|v| (*k, v.clone())))
            .collect();
        let (code, compiled_fns) = if let Some(chunk) = precompiled {
            // ADR-0133: compiled once by the compiler, in the declaring scope.
            (chunk.code.clone(), chunk.fns.clone())
        } else if let Some(id) = cache_id {
            self.compile_block_value_cached(body, is_eval_unit, id)
        } else {
            crate::vm::vm_stats::record_carrier_compile_uncached();
            let (code, fns) = self.compile_block_value_opts(body, is_eval_unit);
            (std::sync::Arc::new(code), std::sync::Arc::new(fns))
        };
        // A chunk that was compiled before took no notice of it.
        self.regex_state.hands_declarations_over.set(false);
        // An `EVAL` unit's `our sub`s close over their block's lexicals like the
        // program's own: seed the escaping names from the unit's compiled code, as the
        // mainline does at program start (#16356).
        if is_eval_unit {
            self.collect_escaping_our_lexical_names(&code);
        }
        // Multi-frame coherence (env_dirty-deletion path): box any captured-outer
        // scalar this carrier body writes into a shared cell across env + saved
        // frames, so the by-name write survives the owner frame's env restore.
        // No-op in the default build (gated on cell_boxing_active).
        self.box_carrier_free_var_writes(&code);
        // Report (rather than act on) the compile-time free-variable writes, for
        // a caller that owns the writeback policy itself — the regex assertion
        // path, which has to filter the regex's own scoped bindings out of the
        // set before it reaches the caller's slots.
        if let Some(out) = free_var_writes_out {
            out.names
                .extend(code.free_var_writes.iter().map(|sym| sym.resolve()));
            out.rebound
                .extend(code.free_var_rebinds.iter().map(|sym| sym.resolve()));
            // A closure this body creates and runs (`<x({ $calls++; 2 }())>`)
            // writes a variable of the swapped-in env that no frame gave a
            // cell: give it one here, so the closure's write reaches this env
            // through it (ADR-12529 §3, slice 46), and report the name so the
            // caller carries the value out like a direct write.
            // So does a routine it declares (`:my sub f { $calls++ }`); one of
            // an `EVAL` unit writes the variable by name.
            let by_routines: &[Symbol] = if is_eval_unit {
                &[]
            } else {
                &code.needs_cell_named_sub_free
            };
            for sym in code.needs_cell_free_vars.iter().chain(by_routines) {
                if sym.with_str(|s| s.starts_with(['@', '%', '&'])) {
                    continue;
                }
                if let Some(value) = self.env.get_sym(*sym).cloned()
                    && !value.is_container_ref()
                {
                    self.env.insert_sym(
                        *sym,
                        Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                            value,
                        ))),
                    );
                    if !code.free_var_writes.contains(sym) {
                        out.names.push(sym.resolve());
                        out.rebound.push(sym.resolve());
                    }
                }
            }
        }
        if record_free_var_writes {
            for sym in &code.free_var_writes {
                let name = sym.resolve();
                if name == "_" || name == "$_" || name == "@_" || name == "%_" {
                    continue;
                }
                if self.owner_slot_shares_cell(*sym) {
                    continue;
                }
                // Nor is one of a block in a package body: its cell has the
                // value.
                if is_eval_unit
                    && self
                        .running_code()
                        .is_some_and(|caller| caller.body_block_free.contains(sym))
                    && self.env.get_sym(*sym).is_some_and(Value::is_container_ref)
                {
                    continue;
                }
                // A package's own variable is no variable of a caller, and
                // neither is one that the sub or the closure around the
                // `EVAL` holds.
                if is_eval_unit && (self.means_package_variable(&name) || self.sub_holds_cell(*sym) || self.frame_held_cell(*sym).is_some())
                {
                    continue;
                }
                if is_eval_unit {
                    // An EVAL'd unit's write goes one step further than a `where`
                    // clause's: the target name exists only in the snippet's
                    // source, so the ENCLOSING frame's exit writeback (all of whose
                    // filters are compile-time) drops it. `record_runtime_name_write`
                    // both refreshes the owning slot and carries the value across
                    // each intervening frame exit. It also filters to plain user
                    // lexicals — a system name like `&?BLOCK` is per-frame and
                    // replaying it corrupts the caller's own binding.
                    self.record_runtime_name_write(&name);
                } else {
                    self.record_caller_var_writeback(&name);
                }
            }
        }
        // A closure an EVAL'd unit creates and lets escape names the caller's
        // lexicals by capture, and the caller may write them after the EVAL
        // returns: nothing in the snippet shows that, so each plain scalar it
        // captures becomes a shared cell here (ADR-0055 slice 2).
        if is_eval_unit {
            self.box_escaping_eval_captures(&code);
            self.publish_eval_outer_captures(&code);
        }
        self.block_scope_depth += 1;
        // A carrier block publishes its value through the topic (the compiler
        // ends every body with `SetTopic`, which `run_compiled_block` reads back)
        // — but the *caller's* `$_` must not change, because this entry point
        // runs a body that is not lexically the caller's: a role type argument,
        // a `where` clause, a regex code block. Leaking it made
        // `LinearArray[MYSQL_BIND].new(...)` inside a `with $!stmt { ... }` retopicalize
        // the block to `MYSQL_BIND`, so the next `.method` call ran on the wrong
        // invocant. `run_compiled_block` reads the value before this restores, so
        // the return value is unaffected.
        //
        // An EVAL'd compilation unit is the exception: it runs *in* the caller's
        // scope, so `EVAL '$_ = 3'` really does set the caller's topic (rakudo
        // agrees), and its own tail value is the topic the caller then sees.
        let saved_topic = if is_eval_unit {
            None
        } else {
            Some(self.env.get("_").cloned())
        };
        let hidden_by_state = is_eval_unit.then(|| self.hidden_by_state_variables(&code));
        let mut result = self.run_compiled_block(&code, &compiled_fns);
        // An assignment statement leaves nothing on the stack; its value is what
        // it assigned.
        if let Ok(value) = &mut result
            && (value.is_nil()
                || matches!(value.view(), ValueView::Package(name) if name == crate::sym!("Any")))
            && let Some(Stmt::Assign { name, .. }) = body.last()
            && let Some(assigned) = self.env.get(name).cloned()
        {
            *value = assigned;
        }
        if is_eval_unit
            && self
                .types
                .registry_write_gen
                .load(std::sync::atomic::Ordering::Relaxed)
                != registry_gen_before
            && let Ok(value) = &result
            && let Err(err) = self.read_lists_of_ending_unit(value)
        {
            result = Err(err);
        }
        if let Some(saved) = saved_topic {
            match saved {
                Some(topic) => {
                    self.env.insert("_".to_string(), topic);
                }
                None => {
                    self.env.remove("_");
                }
            }
        }
        let trailing_sub_value = match body.last() {
            Some(Stmt::SubDecl {
                name,
                params,
                param_defs,
                body,
                is_rw,
                return_type,
                ..
            }) => {
                // The routine's return type is its own, never the running
                // frame's: an `EVAL` in `sub f(--> Code:D)` called through its
                // code object runs with f's `__mutsu_return_type` in the env.
                // Same rule as closure creation (`vm_closure_build`).
                let mut env = self.env.clone();
                env.remove_sym(crate::symbol::well_known::return_type());
                if let Some(rt) = return_type {
                    env.insert_sym(
                        crate::symbol::well_known::return_type(),
                        Value::str_from(rt),
                    );
                }
                Some(Value::make_sub(
                    Symbol::intern(&self.current_package()),
                    *name,
                    params.clone(),
                    param_defs.clone(),
                    body.clone(),
                    *is_rw,
                    env,
                ))
            }
            // A trailing `class`/`role` declaration makes the block's value the
            // type object: `EVAL 'unit class UC0 is export; has $.x = 42;'`
            // answers the class, and `my $c = do { class :: { } }` the anonymous
            // one. Registration has already installed the (possibly mangled)
            // storage name in the env under the declared name, so read it back
            // instead of re-deriving the mangling here. Registration used to
            // publish it by writing `$_` — which is the block-value channel, but
            // also the *caller's topic*, so `for ^3 { class C { }; say $_ }`
            // printed the type object three times instead of 0, 1, 2.
            Some(Stmt::ClassDecl { name, .. }) | Some(Stmt::RoleDecl { name, .. }) => {
                self.env.get_sym(*name).cloned()
            }
            _ => None,
        };
        self.block_scope_depth = self.block_scope_depth.saturating_sub(1);
        // A REPL unit's scope is saved before it unwinds (runtime::repl_compiler).
        self.capture_eval_unit_scope(is_eval_unit);
        self.show_hidden_by_state_variables(hidden_by_state.unwrap_or_default());
        // Restore the routine registry only if the block actually wrote to it
        // (tracked by the monotonic `registry_write_gen`, bumped by every
        // `registry_mut()`). The common declaration-free block leaves the
        // generation unchanged, so it skips the whole restore — no lock
        // acquisition and, crucially, no generation bump that would invalidate
        // the #4408 snapshot cache. When it did change, one write guard restores
        // all three maps (one lock acquisition instead of three) — the moves
        // cannot re-enter user code, so holding the guard across them is safe.
        if self
            .types
            .registry_write_gen
            .load(std::sync::atomic::Ordering::Relaxed)
            != registry_gen_before
        {
            // A registry write elsewhere (a class table, a cache a call fills)
            // leaves the three routine tables the very `Arc`s saved above:
            // there is nothing to put back, and dropping every name-keyed
            // resolution would make each later call re-resolve in full, which
            // an `EVAL` calling its caller's sub paid on every run (#22586).
            let routines_unchanged = {
                let reg = self.types.routines();
                std::sync::Arc::ptr_eq(&reg.functions, &saved_functions)
                    && std::sync::Arc::ptr_eq(&reg.proto_subs_snapshot(), &saved_proto_subs)
                    && std::sync::Arc::ptr_eq(&reg.proto_functions, &saved_proto_functions)
            };
            if !routines_unchanged {
                // A `use` inside this block registered the module's own routines;
                // they outlive the block (`loaded_modules` does), so put them back
                // before the snapshot lands. See `reinstate_module_functions`.
                self.reinstate_module_functions(&mut saved_functions, is_eval_unit);
                // So do the EXPORT stash aliases an EVAL unit declared (#17944).
                if is_eval_unit {
                    let kept = super::our_scoped_restore::export_stash_entries(
                        &self.types.routines().functions,
                        &saved_functions,
                    );
                    if !kept.is_empty() {
                        crate::runtime::cow_table_mut(&mut saved_functions)
                            .map_mut()
                            .extend(kept);
                    }
                }
                // And its `our proto sub`s, as the scope restore of
                // `restore_routine_registry` does (#13877): a module first
                // `require`d inside this block keeps them (#22935).
                let module_protos = self.module_protos_missing_from(&saved_proto_functions);
                // And the `sub`s of the class bodies the block ran.
                let added = self.routine_keys_missing_from(&saved_functions);
                self.keep_global_our_protos(&saved_proto_functions);
                let class_body = self.class_body_routines_to_keep(
                    &added,
                    &saved_functions,
                    &saved_proto_functions,
                );
                if !class_body.functions.is_empty() {
                    crate::runtime::cow_table_mut(&mut saved_functions)
                        .map_mut()
                        .extend(class_body.functions);
                }
                {
                    let mut reg = self.types.routines_mut();
                    reg.functions = saved_functions;
                    reg.proto_subs_restore(saved_proto_subs);
                    reg.proto_functions = saved_proto_functions;
                    for (key, def) in module_protos.into_iter().chain(class_body.protos) {
                        reg.proto_subs_insert(key.resolve());
                        reg.proto_functions_mut().insert(key, def);
                    }
                }
                // Invalidate name-keyed resolution caches.
                self.invalidate_fn_resolution();
            }
            self.dispatch.operator_assoc = saved_operator_assoc;
            self.dispatch.user_declared_infix_ops = saved_user_declared_infix_ops;
        }
        // Undo the block's own code-var writes: drop every code entry the
        // overlay now holds that was not in the entry snapshot, then reinstate
        // the snapshot (a block may have *rebound* an existing name, not just
        // added one). `remove_overlay_sym`, not `remove_sym`: this filters THIS
        // tier the way the `retain` it replaces did, so an enclosing tier's
        // routine binding shadows back through instead of being tombstoned.
        //
        // A scope holding no routine bindings at all — the common carrier block,
        // and every block in the `<?{ … }>` benchmark of #7575 — skips the pair
        // entirely: there is nothing to drop and nothing to put back, so it also
        // leaves the frame-write log alone instead of invalidating it.
        let code_keys_after = self.env.code_env_keys();
        if !saved_code_env.is_empty()
            || code_keys_after
                .iter()
                .any(|k| self.env.overlay_get_sym(*k).is_some())
        {
            for k in code_keys_after.iter() {
                if saved_code_env.contains_key(k) {
                    continue;
                }
                let Some(dropped) = self.env.remove_overlay_sym(*k) else {
                    continue;
                };
                // A code entry this tier's overlay gained while the block ran
                // was not necessarily ADDED by the block: a nested call that
                // flattens the env chain (the `MAX_OVERLAY_DEPTH` collapse)
                // migrates the caller's own `&`-bindings into this tier. Dropping one of
                // those loses it outright, because a flattened env has no
                // parent tier for it to shadow back through — which is what
                // made an imported `&to-json` (and any `my &f`) vanish from a
                // sub's body as soon as one of its parameter defaults had to be
                // evaluated re-entrantly (`sub h($x, @k = $x.keys) { f() }`).
                // So put a still-needed binding back unless this block is the
                // one that declared the name.
                if self.env.get_sym(*k).is_none() && !block_declares_code_name(&code, *k) {
                    self.env.insert_sym(*k, dropped);
                }
            }
            for (k, v) in saved_code_env {
                // A code variable of an enclosing scope the body assigned
                // (`EVAL q[&h = { ... }]` on the caller's `my &h`) keeps the
                // new value (#13657).
                // So does one the unit gave a shared cell for a routine that
                // may assign to it later (#26017).
                let shared_since = || {
                    !v.is_container_ref()
                        && self.env.get_sym(k).is_some_and(Value::is_container_ref)
                };
                if (code.free_var_writes.contains(&k) || shared_since())
                    && !block_declares_code_name(&code, k)
                {
                    continue;
                }
                self.env.insert_sym(k, v);
            }
        }
        // Blocks are scope boundaries for temp/let saves.
        if keep_let_saves {
            self.regex_state.rule_let_saves = self.control.let_saves.split_off(let_mark);
        }
        self.restore_let_saves(let_mark);
        self.run_pending_instance_destroys()?;
        result.map(|value| {
            // When the block's last statement is a sub declaration, its value is
            // the declared sub — not a leftover topic/`$_` value from an earlier
            // statement (e.g. a Failure that propagated through a sink). Prefer
            // the trailing sub unconditionally in that case.
            if let Some(sub) = trailing_sub_value {
                return sub;
            }
            value
        })
    }

    /// What the env holds under the names of the `state` variables `code` of an
    /// `EVAL` declares. Their initializer stores them in the env by name, which
    /// the block around the `EVAL` reads for a variable of its own.
    // Cost: O(s) env probes, s = the unit's `state` variables.
    fn hidden_by_state_variables(
        &self,
        code: &crate::opcode::CompiledCode,
    ) -> Vec<(Symbol, Option<Value>)> {
        code.state_locals
            .iter()
            .map(|(slot, _)| Symbol::intern(&code.locals[*slot]))
            .filter(|name| !code.free_var_syms.contains(name))
            .map(|name| (name, self.env.get_sym(name).cloned()))
            .collect()
    }

    /// Put back what [`Self::hidden_by_state_variables`] found.
    // Cost: O(s) env stores.
    fn show_hidden_by_state_variables(&mut self, hidden: Vec<(Symbol, Option<Value>)>) {
        for (name, value) in hidden {
            match value {
                Some(value) => {
                    self.env.insert_sym(name, value);
                }
                None => {
                    self.env.remove_overlay_sym(name);
                }
            }
        }
    }

    /// Fast path for simple closures (e.g. sequence generators) that don't
    /// declare subs or modify proto registries. Takes pre-compiled bytecode
    /// to avoid recompilation on every call.
    pub(crate) fn eval_precompiled_block_fast(
        &mut self,
        code: &crate::opcode::CompiledCode,
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> Result<Value, RuntimeError> {
        self.block_scope_depth += 1;
        // CP-3 collapse: run the precompiled block re-entrantly in place.
        let result = self.run_nested(code, compiled_fns);
        for (slot, key) in code.frame_state_locals() {
            if let Some(name) = code.locals.get(*slot)
                && let Some(val) = self.env().get(name).cloned()
            {
                let scoped_key = self.lexicals.scoped_state_key(*key);
                self.sync_state_var(scoped_key, val);
            }
        }
        self.block_scope_depth = self.block_scope_depth.saturating_sub(1);
        result.map(|last_value| {
            last_value.unwrap_or_else(|| {
                self.env()
                    .get_sym(crate::symbol::wk::topic())
                    .cloned()
                    .unwrap_or(Value::NIL)
            })
        })
    }

    /// Run pre-compiled bytecode and return the `$_` topic value.
    fn run_compiled_block(
        &mut self,
        code: &crate::opcode::CompiledCode,
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> Result<Value, RuntimeError> {
        // CP-3 collapse: run the compiled block re-entrantly in place.
        let result = self.run_nested(code, compiled_fns);
        // Persist state variables for top-level compiled blocks too.
        for (slot, key) in code.frame_state_locals() {
            if let Some(name) = code.locals.get(*slot)
                && let Some(val) = self.env().get(name).cloned()
            {
                let scoped_key = self.lexicals.scoped_state_key(*key);
                self.sync_state_var(scoped_key, val);
            }
        }
        // Code that ends in a loop or a `use` has no value; the topic around it
        // is none of its own.
        result.map(|last_value| last_value.unwrap_or(Value::NIL))
    }
}

pub(crate) fn composed_result_to_args(value: Value, prefer_single: bool) -> Vec<Value> {
    if prefer_single {
        if let ValueView::Seq(items) = value.view() {
            return vec![Value::array(items.to_vec())];
        }
        if let ValueView::Slip(items) = value.view() {
            return vec![Value::array(items.to_vec())];
        }
        return vec![value];
    }
    let converted = match value.view() {
        ValueView::Array(items, _) => Some(items.to_vec()),
        ValueView::Seq(items) => Some(items.to_vec()),
        ValueView::Slip(items) => Some(items.to_vec()),
        ValueView::Capture { positional, named } => {
            let mut args = positional.clone();
            for (k, v) in named {
                args.push(Value::pair(k.clone(), v.clone()));
            }
            Some(args)
        }
        _ => None,
    };
    converted.unwrap_or_else(|| vec![value])
}

/// Whether `sym` is a code-env entry this block's own compiled chunk
/// declares — a `my &f` / `my sub f`, a `sub f`, or the
/// `__mutsu_callable_id::` marker that accompanies one. Consulted only on
/// the rare path where undoing the block's code-var writes would leave the
/// name unresolvable, so the walk over `sub_decl_plans` costs nothing in
/// the common case.
fn block_declares_code_name(code: &crate::opcode::CompiledCode, sym: Symbol) -> bool {
    if code.my_declared_sym.contains(&sym) {
        return true;
    }
    let name = sym.resolve();
    let bare = name
        .strip_prefix('&')
        .or_else(|| {
            crate::qualified::split_qualified(crate::qualified::known_symbol(&name))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
                .filter(|(head, _)| head.starts_with("__mutsu_callable_id::"))
                .map(|(_, tail)| tail)
        })
        .unwrap_or(&name);
    code.sub_decl_plans
        .iter()
        .any(|plan| plan.name.as_str() == bare)
}

impl Interpreter {
    /// The names of the variables `package` has declared `our` so far, spelled
    /// as a declaration spells them (`a`, `@b`). None for `GLOBAL`, whose
    /// variables are stored under their bare names.
    // Cost: O(1) for `GLOBAL`, else O(e), e = names visible in the env.
    fn package_our_names(&self, package: &str) -> HashSet<String> {
        if crate::qualified::is_global_name(package) {
            return HashSet::new();
        }
        let package_sym = crate::qualified::known_symbol(package);
        let own_name = |key: &str| {
            let (sigil, rest) = match key.as_bytes().first() {
                Some(b'@' | b'%' | b'&') => key.split_at(1),
                _ => ("", key),
            };
            let (owner, name) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(rest))?;
            (owner == package_sym).then(|| format!("{sigil}{name}"))
        };
        self.env
            .visible_keys_where(|key| own_name(key).is_some())
            .iter()
            .filter_map(|key| own_name(key))
            .collect()
    }

    /// Give the caller's plain scalar lexicals that an escaping closure of the
    /// EVAL'd unit `code` captures, or that a routine it declares writes, a
    /// shared cell in the swapped-in env.
    ///
    /// A method or a multi has no closure-creation op: it runs by name in a
    /// frame of its own, so only a cell carries its write back
    /// (`Compiler::bubble_method_body_captures` does the same for a unit's own
    /// lexicals, which get their cell at the declaration).
    // Cost: O(c * f + w), c = closures of the unit, f = their free variables,
    // w = the outer names its routines write or hand on by reference.
    fn box_escaping_eval_captures(&mut self, code: &CompiledCode) {
        for (i, nested) in code.closure_compiled_codes.iter().enumerate() {
            if code.closure_escapes.get(i).copied().unwrap_or(false) {
                self.box_eval_caller_lexicals(code, &nested.free_var_syms);
            }
        }
        self.box_eval_caller_lexicals(code, &code.container_ref_capture_syms);
        self.box_eval_caller_lexicals(code, &code.needs_cell_named_sub_free);
    }

    /// Give each of `syms` that is a plain scalar lexical of the EVAL's caller
    /// a shared cell in the swapped-in env.
    // Cost: O(n * l), n = names, l = locals of the unit.
    fn box_eval_caller_lexicals(&mut self, code: &CompiledCode, syms: &[Symbol]) {
        for sym in syms {
            if sym.with_str(|s| {
                !crate::env::is_plain_user_lexical(s)
                    || s.starts_with(['@', '%', '$'])
                    || code.locals.iter().any(|l| l == s)
            }) {
                continue;
            }
            // The unit reads its file's variable, and the env has the one of
            // that name a caller declared.
            if sym.with_str(|name| self.unit_lexical_container(name).is_some()) {
                continue;
            }
            if let Some(value) = self.env.get_sym(*sym).cloned()
                && !value.is_container_ref()
                && !self.code_value_without_container(*sym, &value)
            {
                self.box_eval_caller_variable(*sym, value);
            }
        }
    }
}

impl crate::runtime::slot_coherence::SlotCoherence {
    /// Slice F (env<->locals coherence): record an eager block-iteration's
    /// captured-outer free-var writes so the call-site method op drains each new
    /// value straight through to the caller's local slot, keeping it coherent
    /// without the reverse `sync_locals_from_env` pull.
    ///
    /// The eager `.map`/`.grep` loops (`(1,2,3).map({ $sum += $_ })`) run the
    /// block body via `run_reuse` rather than `call_compiled_closure_with_topic`,
    /// so they bypass the closure-dispatch recording (#3307): a mutated captured
    /// lexical lands in `env` but is never recorded for write-through. Replay the
    /// block's compile-time `free_var_writes` here. Topic/param names are
    /// loop-local (restored by the caller) and excluded.
    pub(crate) fn record_eager_block_free_var_writeback(
        &mut self,
        code: &crate::opcode::CompiledCode,
        params: &[String],
    ) {
        for sym in &code.free_var_writes {
            sym.with_str(|fname| {
                if fname != "_"
                    && fname != "$_"
                    && fname != "@_"
                    && fname != "%_"
                    && !params.iter().any(|p| p == fname)
                {
                    self.pending_rw_writeback_sources.push(fname.to_string());
                }
            });
        }
    }

    /// As [`Self::record_eager_block_free_var_writeback`], for a `gather` body
    /// that captured `captured`. A variable captured as its cell is not
    /// recorded: its own frame reads the write through the cell, and the frame
    /// that pulls may have an unrelated variable of the name (#24395).
    // Cost: O(w), w = the outer variables the body writes.
    pub(crate) fn record_gather_free_var_writeback(
        &mut self,
        code: &crate::opcode::CompiledCode,
        captured: &crate::env::Env,
    ) {
        for sym in &code.free_var_writes {
            if captured.get_sym(*sym).is_some_and(Value::is_container_ref) {
                continue;
            }
            sym.with_str(|name| {
                if !matches!(name, "_" | "$_" | "@_" | "%_") {
                    self.pending_rw_writeback_sources.push(name.to_string());
                }
            });
        }
    }
}
