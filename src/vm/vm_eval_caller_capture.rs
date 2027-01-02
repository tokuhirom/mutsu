//! The variables around an `EVAL` call, captured by a routine the `EVAL`'d
//! unit declares (#24184).
//!
//! `my &g = { my $x = 5; EVAL q[sub m { $x }; m] }` declares `m` in a frame
//! that owns no slot of `$x`: the variable is the caller's, bound by name in
//! the env the unit runs in. A closure of the unit takes it from there when it
//! is created; a named routine or a method takes it when it is declared, so
//! that it does not depend on who calls it.

use super::*;

impl Interpreter {
    /// The caller's variable `sym` that a routine declared here, at the top
    /// level of the `EVAL` unit `code`, closes over: its shared cell,
    /// which a variable without one gets now.
    /// `None` when this is no such place, when the unit declares the name
    /// itself, and for a name that is not a variable of the caller. `owner` is
    /// the package of a method being declared.
    // Cost: O(l + d), l = `code`'s locals, d = env tiers probed.
    pub(super) fn eval_caller_capture(
        &mut self,
        code: &CompiledCode,
        sym: Symbol,
        owner: Option<&str>,
    ) -> Option<Value> {
        if !self.at_eval_unit_top_level()
            || (self.module.eval_unit_capture_key.is_none()
                && self.module.eval_package_capture_key.is_none())
            || self.module.module_load_active()
        {
            return None;
        }
        let name = sym.as_str();
        if !crate::env::is_user_variable_key(name)
            || crate::qualified::is_qualified(sym)
            || code.locals.iter().any(|local| local == name)
            || self.package_binds(owner, name)
        {
            return None;
        }
        let value = self.env().get_sym(sym)?.clone();
        if value.is_nil() {
            return None;
        }
        if value.is_container_ref() || name.starts_with('\\') {
            return Some(value);
        }
        // A routine, or a parameter that cannot be assigned to. (A `my &f` has
        // its cell from the declaration on: `Compiler::share_code_variable`.)
        if self.code_value_without_container(sym, &value) {
            return Some(value);
        }
        // The key of the scalar `$Local` is that of a type `Local` too.
        if let ValueView::Package(ty) = value.view()
            && crate::qualified::unqualified_part(Symbol::intern(
                &crate::value::user_facing_type_name(ty.as_str()),
            )) == sym
        {
            return None;
        }
        Some(self.box_eval_caller_variable(sym, value))
    }

    /// Whether `sym`, which holds `value`, is the `&f` of a routine or a
    /// parameter that cannot be assigned to: nothing that code of an `EVAL`
    /// would share with the caller.
    // Cost: O(1); for a `&f` as `name_is_readonly_binding_for`.
    pub(crate) fn code_value_without_container(&self, sym: Symbol, value: &Value) -> bool {
        sym.as_str().strip_prefix('&').is_some_and(|bare| {
            !Self::env_callable_is_lexical_override(value, bare)
                || self.name_is_readonly_binding_for(sym.as_str(), Some(sym))
        })
    }

    /// Give `body`, a sub `name` that a package body of an `EVAL` unit
    /// declares and that was registered ahead of the body, the variables of
    /// the code that called the `EVAL`.
    // Cost: O(v * (l + d)), v = the free variables of `body`, l and d as in
    // `eval_caller_capture`; O(1) outside such a package.
    pub(super) fn capture_eval_caller_in_package(
        &mut self,
        code: &CompiledCode,
        name: &str,
        body: &crate::opcode::CompiledFunction,
    ) {
        let Some(bucket) = self.module.eval_package_capture_key.clone() else {
            return;
        };
        let free = body
            .code
            .free_var_syms
            .iter()
            .chain(&body.code.free_var_writes)
            // The variable of a package around this one is in the store.
            .filter(|sym| body.code.package_home(**sym).is_none());
        let cells: Vec<(String, Value)> = free
            .filter_map(|sym| {
                let cell = self.eval_caller_capture(code, *sym, None)?;
                Some((sym.as_str().to_string(), cell))
            })
            .collect();
        if cells.is_empty() {
            return;
        }
        self.lexicals.unit_lexicals_write(|table| {
            table.entry(bucket.to_string()).or_default().extend(cells);
        });
        self.lexicals.note_bucket_owner(name, &bucket, body);
    }

    /// Whether the package whose member is being declared binds `name` itself:
    /// a variable of its body, of the class around it, or a parameter of the
    /// role. Each composition of a role has its own. `owner` is the package of
    /// a method; the subs of a role are declared in the role's package, or in
    /// the scope of one composition.
    // Cost: O(|package| + c * (p + b)), c = the role's candidates, p = the
    // parameters of one, b = the statements of its body.
    pub(super) fn package_binds(&self, owner: Option<&str>, name: &str) -> bool {
        let scope = self.current_package_sym();
        let composition =
            crate::runtime::registration_role_composition_scope::composer_and_role(scope);
        // The variables of the package `EVAL` was called in are around the
        // caller's own: a routine written in the string sees the caller's.
        let homes = match (owner, composition) {
            (_, Some((class, _))) => [Some(scope.as_str()), Some(class.as_str())],
            (owner, None) => [owner, None],
        };
        {
            let statics = self.lexicals.package_lexicals.read();
            if homes.iter().flatten().any(|home| {
                statics
                    .get(*home)
                    .is_some_and(|names| names.contains_key(name))
            }) {
                return true;
            }
        }
        let owner = owner.unwrap_or_else(|| composition.map_or(scope, |(_, role)| role).as_str());
        let bare = |spelled: &str| {
            spelled.trim_start_matches(['$', '\\']) == name.trim_start_matches('\\')
        };
        let registry = self.types.registry();
        registry
            .roles
            .get(owner)
            .is_some_and(|def| role_body_declares(def, bare))
            || registry
                .role_candidates
                .get(owner)
                .is_some_and(|candidates| {
                    candidates.iter().any(|one| {
                        one.type_param_defs
                            .iter()
                            .any(|param| bare(&param.name) || bare(&param.storage_name()))
                            || role_body_declares(&one.role_def, bare)
                    })
                })
    }

    /// `cell` is a fresh one around what the running env binds `sym` to: a
    /// sigilless term that is marked as bound to a value, by its declaration
    /// (`constant c = 4`) or in the env, stays a value in it.
    // Cost: O(1) for a variable; else a probe of the marks and one of the env.
    pub(super) fn mark_boxed_env_term(&self, sym: Symbol, cell: &Value) {
        if sym.as_str().starts_with(crate::term_names::TERM_PREFIX)
            && let ValueView::ContainerRef(inner) = cell.view()
            && (self.lexicals.readonly_kind(sym.as_str())
                == Some(crate::ast::ReadonlyKind::ImmutableValue)
                || matches!(
                    self.env()
                        .get_sym(crate::meta_ns::MetaNs::SigillessReadonly.key(sym))
                        .map(Value::view),
                    Some(ValueView::Bool(true))
                ))
            && !inner.load().is_proxy_value()
        {
            inner.set_binding_decision(Some(crate::ast::ReadonlyKind::ImmutableValue));
        }
    }

    /// Give the variable `sym` of the code that called the running `EVAL`,
    /// which holds the plain `value`, a shared cell in the env.
    // Cost: O(1) expected: one env write, and the probes for its type.
    pub(crate) fn box_eval_caller_variable(&mut self, sym: Symbol, value: Value) -> Value {
        let name = sym.as_str();
        let cell = value.into_container_ref();
        if let ValueView::ContainerRef(inner) = cell.view() {
            // The type of a slot of the calling code is in that code only.
            let constraint = (!name.starts_with(['@', '%']))
                .then(|| {
                    self.declared_scalar_type(name)
                        .or_else(|| self.caller_baked_scalar_type(name))
                })
                .flatten();
            self.seed_container_cell_constraint(&inner, name, constraint);
        }
        self.mark_boxed_env_term(sym, &cell);
        self.env_mut().insert_sym(sym, cell.clone());
        // The call site of the `EVAL` moves the cell into the caller's slot
        // (`writeback_carrier_writes`), keeping the env and the slot of one
        // mind (ADR-0097 §15, #20858).
        self.coherence.note_caller_env_write(name);
        // The cell of a `&f` outlives the `EVAL`, as a value it assigns does.
        if name.starts_with('&') {
            crate::runtime::registration_sub::note_eval_outer_amp_write(name);
        }
        cell
    }
}

/// Whether the body of the role `def` declares a variable whose spelled name
/// `is_it` accepts.
// Cost: O(b), b = the statements of the body.
fn role_body_declares(def: &crate::runtime::RoleDef, is_it: impl Fn(&str) -> bool) -> bool {
    def.deferred_body
        .iter()
        .flat_map(|op| crate::ast::scope_members(std::slice::from_ref(&op.raw)))
        .any(|stmt| matches!(stmt, crate::ast::Stmt::VarDecl { name, .. } if is_it(name)))
}
