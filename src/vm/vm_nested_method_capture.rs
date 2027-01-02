//! `OpCode::CaptureNestedMethodEnv`: the lexical capture of a `method`
//! declared in a nested block of a package body.
//!
//! The parser hoists such a declaration to the package body
//! (`rakuast::nested_methods`), so the package-body walk installs it
//! like any other method -- in the method table, with its return type,
//! private/submethod/multi status and traits intact. What the hoisted copy
//! cannot see is the block it was written in: a `sub helper` or a `my $y`
//! declared next to it. The block keeps a `Stmt::NestedMethodCapture` marker
//! in the declaration's place, which builds an anonymous method closure over
//! the same signature and body; the closure machinery computes the capture of
//! the block's variables, this op adds the block's routines, and files the
//! result for the hoisted method to take.

use crate::opcode::{CompiledCode, NestedMethodCaptureSpec};
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

impl Interpreter {
    // Cost: O(e + f + n * r + m), e = the closure's env entries, f = the
    // body's free variables, n = the enclosing blocks' routines, r = the cost
    // of one `&name` resolution (`resolve_code_var`), m = the package's
    // methods (only when the marker runs in a routine body, not the package
    // body).
    pub(super) fn exec_capture_nested_method_env_op(
        &mut self,
        marker: &CompiledCode,
        spec: &NestedMethodCaptureSpec,
    ) {
        let Some(closure) = self.stack.pop() else {
            return;
        };
        let ValueView::Sub(data) = closure.view() else {
            return;
        };
        let mut env = data.env.clone();
        // Keep only the user lexicals the body (and its signature) actually
        // reads: the closure env also carries the block's unrelated bindings,
        // and the capture is installed authoritatively on every call.
        if let Some(code) = &data.compiled_code {
            let mut reads: rustc_hash::FxHashSet<Symbol> =
                code.free_var_syms.iter().copied().collect();
            // A variable the body only writes (`$n++`, `$n = 5`) is just as
            // much the block's variable as one it reads.
            reads.extend(code.free_var_writes.iter().copied());
            // `EVAL` in the body may mean any variable around it.
            reads.extend(code.eval_routine_scoped_names.iter().copied());
            reads.extend(code.eval_reachable_syms());
            let compiler = crate::compiler::Compiler::new();
            reads.extend(compiler.decl_time_param_free_var_syms(&data.param_defs));
            // A typed lexical's `__mutsu_type::<name>` constraint travels with
            // it: without it the call sees the *caller's* same-named
            // constraint (`my Str $x` there, `my Foo $x` in the block).
            let type_keys: rustc_hash::FxHashSet<Symbol> = reads
                .iter()
                .filter(|sym| env.contains_key_sym(**sym))
                .map(|sym| crate::runtime::runtime_var_meta::type_meta_key_for_sym(*sym))
                .collect();
            env.retain(|sym, _| {
                type_keys.contains(sym)
                    || (reads.contains(sym)
                        && sym.with_str(|name| {
                            crate::env::is_plain_user_lexical(name)
                                || (name.starts_with(['@', '%', '&', '$', '\\'])
                                    && crate::env::is_user_variable_key(name))
                                || is_uppercase_scalar_key(name)
                        }))
            });
        }
        // The block's scalars become shared containers (#13044): every method
        // hoisted from the block, and every thread's copy of the method
        // table, reads and writes the same `$n`. A thread clone snapshots the
        // registry, so a value written back into this thread's `MethodDef`s
        // (`persist_nested_capture_writes`) never reached the others. The
        // group's first method creates the cells; the rest of the group take
        // them from its capture.
        let owner = self.lexicals.nested_capture_owners.last().copied();
        let group_cells = self.nested_capture_group_cells(owner, spec);
        // `@`/`%` variables are boxed too (#13056): the array value is a
        // copy-on-write node, so a thread whose `push` copied it would write
        // the copy back into its own snapshot of the method table and the
        // other threads would never see it. In a cell, the mutation goes
        // through the one shared container (`celled_array_mutate`). A `&`
        // value is a routine and a sigilless term is a binding.
        let boxed: Vec<Symbol> = env
            .iter()
            .filter(|(sym, v)| {
                !v.is_container_ref()
                    && sym.with_str(|name| {
                        (crate::env::is_plain_user_lexical(name)
                            && !name.starts_with('&')
                            && !name.starts_with(crate::term_names::TERM_PREFIX))
                            || (is_uppercase_scalar_key(name) && !is_type_or_code(v))
                    })
            })
            .map(|(sym, _)| *sym)
            .collect();
        for sym in boxed {
            let cell = group_cells
                .as_ref()
                .and_then(|cells| cells.get_sym(sym))
                .filter(|v| v.is_container_ref())
                .cloned();
            let value = env.get_sym(sym).cloned().unwrap_or(Value::NIL);
            let cell = cell.unwrap_or_else(|| {
                Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(value)))
            });
            if let Some(owner) = owner {
                self.lexicals
                    .nested_capture_cell_names
                    .entry(owner)
                    .or_default()
                    .insert(sym);
            }
            env.insert_sym(sym, cell);
        }
        // The block's `sub`s and `proto`s are captured too, as the `&name`
        // lexicals they are. They live in the routine registry rather than in
        // the closure env, and block exit restores the registry, so resolve
        // each one now, while the block is live. Both a bare call and a
        // `&name` read in the method body consult the `&name` binding ahead of
        // the registry.
        let mut own_routines: Vec<Symbol> = Vec::new();
        for routine in &spec.routines {
            let name = routine.as_str();
            let (key, value) = match name.strip_prefix('&') {
                // The closure took the variable from its slot.
                Some(bare) => {
                    let held = env.get_sym(*routine).cloned();
                    (
                        *routine,
                        held.unwrap_or_else(|| self.resolve_code_var(bare)),
                    )
                }
                // An `&name` the env shows may be one around the class.
                None => {
                    let own = self.resolve_code_var_unshadowed(name);
                    let value = match own.is_nil() {
                        true => self.resolve_code_var(name),
                        false => own,
                    };
                    (Symbol::intern(&format!("&{name}")), value)
                }
            };
            if !value.is_nil() {
                own_routines.push(key);
                env.insert_sym(key, value);
            }
        }
        for (key, idx) in &spec.constants {
            env.insert_sym(*key, marker.constants[*idx as usize].clone());
        }
        // And so are the ones a `use` of the blocks binds.
        if let Some(code) = data.compiled_code.as_deref()
            && !spec.import_sets.is_empty()
        {
            for (key, value) in self.imported_names_in(code, &spec.import_sets) {
                // One from around the class is further out.
                if !own_routines.contains(&key) && spec.constants.iter().all(|(k, _)| *k != key) {
                    env.insert_sym(key, value);
                }
            }
        }
        // Authoritative, like any declared method's capture: a same-named
        // lexical in the caller must not shadow the block's binding.
        env.insert_sym(
            crate::sym!("__mutsu_declared_method_capture"),
            Value::int(1),
        );
        env.insert_sym(
            crate::symbol::wk::nested_capture_group(),
            Value::int(i64::from(spec.group)),
        );
        let Some(owner) = owner else {
            // Not a package-body walk: the marker sits in the body of a
            // routine of the package (`method ^find_method { multi method
            // handler { ... $name ... } }`), and this is one of its calls.
            // The hoisted method is installed already; like rakudo, it closes
            // over the routine's latest invocation, so give it this capture.
            let owner = self.lexical_closure_package_sym();
            let index = spec.index;
            self.types
                .registry_mut()
                .map_user_methods_in_place(owner, |def| {
                    if def.nested_capture_index == Some(index) && def.role_origin.is_none() {
                        def.captured_env = Some(env.clone());
                    }
                });
            return;
        };
        self.lexicals
            .nested_method_captures
            .insert((owner, spec.index), env);
    }

    /// The routines and hook terms that `code` or a closure in it names and the
    /// lexical import `sets` bind, each under its `&name` or term key.
    // Cost: O(k * s) plus building the code objects, k = the constants of the
    // code, s = `sets`.
    fn imported_names_in(
        &self,
        code: &crate::opcode::CompiledCode,
        sets: &[Symbol],
    ) -> Vec<(Symbol, Value)> {
        let mut found: Vec<(Symbol, Value)> = Vec::new();
        let mut pending = vec![code];
        while let Some(code) = pending.pop() {
            pending.extend(code.closure_compiled_codes.iter().map(AsRef::as_ref));
            for constant in &code.constants {
                let ValueView::Str(name) = constant.view() else {
                    continue;
                };
                let key = Symbol::intern(&format!("&{}", name.as_str()));
                if found.iter().any(|(known, _)| *known == key) {
                    continue;
                }
                if let Some(value) =
                    self.lexical_import_code_object(sets, Symbol::intern(name.as_str()))
                {
                    found.push((key, value));
                }
                // A term of a `sub EXPORT` hook that its block does not declare
                // (`Compiler::bind_block_imported_vars` leaves out a name that
                // looks like a type's).
                let name = Symbol::intern(name.as_str());
                if let Some(value) = self.lexical_import_hook_term(sets, name) {
                    found.push((crate::term_names::term_key_sym(name), value));
                }
            }
        }
        found
    }

    /// The capture the first method of `spec`'s group got from this run of
    /// the block, whose scalar cells the rest of the group shares: still
    /// pending in `nested_method_captures` during a package-body walk, or
    /// already installed on the group's method when the marker runs in a
    /// routine body.
    // Cost: O(1) during a package-body walk; O(m) otherwise, m = the
    // package's methods.
    fn nested_capture_group_cells(
        &mut self,
        owner: Option<Symbol>,
        spec: &NestedMethodCaptureSpec,
    ) -> Option<crate::env::Env> {
        if spec.group == spec.index {
            return None;
        }
        if let Some(owner) = owner {
            return self
                .lexicals
                .nested_method_captures
                .get(&(owner, spec.group))
                .cloned();
        }
        let owner = self.lexical_closure_package_sym();
        let mut found = None;
        self.types
            .registry_mut()
            .map_user_methods_in_place(owner, |def| {
                if found.is_none() && def.nested_capture_index == Some(spec.group) {
                    found = def.capture_env();
                }
            });
        found
    }

    /// Give the captures a role body's nested blocks just filed (under
    /// `role`, see [`Self::exec_capture_nested_method_env_op`]) to the
    /// methods they belong to: the copies composed into `target_class`, and
    /// the role's own definitions, which a later mixin or copy reads.
    ///
    /// A role body runs again at every composition, so each composition
    /// gets its own capture (`role R[$n] { do { my $q = $n; method m { $q } } }`
    /// answers per parameterization). The captures are also kept for the
    /// composition, so a re-registration of `target_class` that the
    /// composition memo keeps from re-running the body gets them back
    /// ([`Self::reapply_composed_nested_method_captures`]).
    // Cost: O(c + m + k), c = pending captures, m = methods of `target_class`
    // and `role`, k = the role's candidates and their methods.
    pub(crate) fn apply_nested_method_captures(&mut self, role: &str, target_class: &str) {
        let role_sym = Symbol::intern(role);
        let mut captures: rustc_hash::FxHashMap<u32, crate::env::Env> =
            rustc_hash::FxHashMap::default();
        self.lexicals
            .nested_method_captures
            .retain(|(owner, index), env| {
                if *owner == role_sym {
                    captures.insert(*index, std::mem::take(env));
                    false
                } else {
                    true
                }
            });
        if captures.is_empty() {
            return;
        }
        self.types
            .give_nested_method_captures(role, target_class, &captures, true);
        self.lexicals
            .composed_nested_method_captures
            .insert((Symbol::intern(target_class), role_sym), captures);
    }

    /// Give `target_class`'s methods composed from `role` the captures the
    /// role body filed when this same composition first ran. A class
    /// registered again (the in-place registration of a nested declaration
    /// after its compile-time shell, or a redeclaration on every pass of a
    /// loop) rebuilds its composed methods, but the composition memo
    /// (`Registry::composed_role_bodies`) keeps the role body from running
    /// again, so nothing would file new captures for them.
    // Cost: O(c + m), c = the composition's captures, m = methods of
    // `target_class`.
    pub(crate) fn reapply_composed_nested_method_captures(
        &mut self,
        role: &str,
        target_class: &str,
    ) {
        let key = (Symbol::intern(target_class), Symbol::intern(role));
        let Some(captures) = self
            .lexicals
            .composed_nested_method_captures
            .get(&key)
            .cloned()
        else {
            return;
        };
        self.types
            .give_nested_method_captures(role, target_class, &captures, false);
    }
}

/// Whether `name` is an uppercase-initial sigil-less env key: a scalar
/// lexical (`my $Xb`, stored as `Xb`) or a type name. `is_plain_user_lexical`
/// classes them all as type/system names. A bareword type read is no free
/// variable (`GetBareWord` names none), so one the body's free variables list
/// is a variable it reads (#20866).
// Cost: O(|name|).
fn is_uppercase_scalar_key(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(|c| c.is_ascii_uppercase())
        && chars.all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
}

/// Whether `value` is a type object, a role or a routine: a binding the
/// nested-method capture keeps as it is rather than boxing it into a shared
/// scalar cell.
// Cost: O(1).
fn is_type_or_code(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Package(_)
            | ValueView::ParametricRole { .. }
            | ValueView::Sub(_)
            | ValueView::Routine { .. }
    )
}

impl crate::runtime::type_state::TypeState {
    /// A method hoisted out of a nested block of its package body reads the
    /// block's lexicals from its `captured_env`, which every call installs
    /// afresh. A write the call made to one of them (`my $i; method m { $i++ }`)
    /// has to outlive the call, or the next call starts from the declaration's
    /// value again: store the written values back into the registered method.
    /// `frame` is the dying call's env. A scalar shared as a cell (#13044) is
    /// written through the cell and needs nothing here.
    // Cost: O(1) for a method with no nested-capture group (every ordinary
    // method); otherwise O(c + m * w), c = captured entries, m = the package's
    // methods, w = the captured variables the call wrote (only when it wrote
    // one).
    pub(super) fn persist_nested_capture_writes(
        &mut self,
        owner: Symbol,
        method_def: &crate::runtime::MethodDef,
        frame: &crate::env::Env,
    ) {
        let Some(captured) = method_def.capture_env() else {
            return;
        };
        let group_key = crate::symbol::wk::nested_capture_group();
        let Some(group) = captured.get_sym(group_key).cloned() else {
            return;
        };
        let writes: Vec<(Symbol, Value)> = captured
            .iter()
            .filter(|(sym, old)| **sym != group_key && !old.is_container_ref())
            .filter_map(|(sym, old)| {
                let now = frame.get_sym(*sym)?;
                (!crate::vm::vm_method_dispatch::cheaply_unchanged(old, now))
                    .then(|| (*sym, now.clone()))
            })
            .collect();
        if writes.is_empty() {
            return;
        }
        self.registry_mut().map_user_methods_in_place(owner, |def| {
            if let Some(env) = def.captured_env.as_mut()
                && env.get_sym(group_key).is_some_and(|g| *g == group)
            {
                for (sym, v) in &writes {
                    if env.get_sym(*sym).is_some_and(|old| !old.is_container_ref()) {
                        env.insert_sym(*sym, v.clone());
                    }
                }
            }
        });
    }

    // Cost: O(c + m + k), as `apply_nested_method_captures`; k = 0 unless
    // `to_role` is set.
    fn give_nested_method_captures(
        &mut self,
        role: &str,
        target_class: &str,
        captures: &rustc_hash::FxHashMap<u32, crate::env::Env>,
        to_role: bool,
    ) {
        let declared_by_role = |def: &crate::runtime::MethodDef| {
            def.original_role
                .as_deref()
                .or(def.role_origin.as_deref())
                .is_none_or(|origin| origin == role)
        };
        let mut registry = self.registry_mut();
        registry.map_user_methods_in_place(Symbol::intern(target_class), |def| {
            if let Some(index) = def.nested_capture_index
                && def.role_origin.is_some()
                && declared_by_role(def)
                && let Some(env) = captures.get(&index)
            {
                def.captured_env = Some(env.clone());
            }
        });
        if !to_role {
            return;
        }
        let give_role_def = |role_def: &mut crate::runtime::RoleDef| {
            for defs in role_def.methods.values_mut() {
                for def in defs.iter_mut() {
                    if let Some(index) = def.nested_capture_index
                        && def.role_origin.is_none()
                        && let Some(env) = captures.get(&index)
                    {
                        def.captured_env = Some(env.clone());
                    }
                }
            }
        };
        let Some(role_id) = registry.roles.get_mut(role).map(|role_def| {
            give_role_def(role_def);
            role_def.role_id
        }) else {
            return;
        };
        // A mixin (`1 but R`) reads the role's methods from its
        // `role_candidates` entry (`role_def_for_mixin_role`), a separate copy
        // of the same `RoleDef`, so that copy needs the capture too.
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                if candidate.role_def.role_id == role_id {
                    give_role_def(&mut candidate.role_def);
                }
            }
        }
    }
}
