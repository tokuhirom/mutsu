//! The variables of the scope around a class that the subs of its body name
//! (#24964): `sub f($x) { my class P { sub get { $x }; method m { get } } }`.
//!
//! A method takes them into its `captured_env`. A sub has none: it reads its
//! capture bucket (ADR-0024), and the subs of a class share one, filled where
//! the declaration of the class runs. As for the methods, the last run of the
//! declaration decides which variables they are.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::symbol::Symbol;

impl Interpreter {
    /// Give the subs that the body of `class` declares (`own`: its names) the
    /// variables of the running frame they name. `around` holds the frame's
    /// slots the body can see.
    // Cost: O(s * (k + v * (l + d))), s = `subs`, k = the routines of the program
    // with the name of one, v = its free variables, l = `around`, d = the env
    // tiers probed.
    pub(crate) fn capture_declared_class_subs(
        &mut self,
        code: &CompiledCode,
        class: &str,
        own: &crate::opcode::ClassBodyNames,
        around: &[(Symbol, u32)],
    ) {
        if own.subs.is_empty() {
            return;
        }
        let owner = Symbol::intern(class);
        let bucket = class_capture_bucket(class);
        let mut seen: Vec<Symbol> = Vec::new();
        for name in &own.subs {
            if seen.contains(name) {
                continue;
            }
            seen.push(*name);
            for body in self.bodies_of_type_sub(owner, *name) {
                self.capture_class_sub(code, (class, own), name.as_str(), &body, &bucket, around);
            }
        }
    }

    /// The compiled bodies of the sub `name` that the body of the class or role
    /// `owner` declares, those of a role's compositions included.
    // Cost: O(k * n), k = the routines of the program with that name, n = the
    // length of a composition scope's name.
    fn bodies_of_type_sub(
        &mut self,
        owner: Symbol,
        name: Symbol,
    ) -> Vec<std::sync::Arc<crate::opcode::CompiledFunction>> {
        let keys = self.fn_keys_for_base(name.as_str());
        let registry = self.types.routines();
        keys.iter()
            .filter_map(|key| registry.functions.get(key))
            .filter(|def| {
                def.name == name
                    && (def.package == owner || self.runs_in_composition_of(owner, def.package))
            })
            .filter_map(|def| def.compiled_fn().cloned())
            .collect()
    }

    /// The same for the subs in the body of `role`, whose declaration runs now.
    /// A composition declares them again; [`Self::share_role_sub_captures`]
    /// gives those the variables recorded here.
    // Cost: O(b + s * (k + v * (l + d))), b = the role's deferred statements,
    // the rest as `capture_declared_class_subs`.
    pub(crate) fn capture_declared_role_subs(
        &mut self,
        code: &CompiledCode,
        role: &str,
        type_params: &[crate::ast::ParamDef],
        around: &[(Symbol, u32)],
    ) {
        let (own, cells) = {
            let registry = self.types.registry();
            let Some(def) = registry.roles.get(role) else {
                return;
            };
            let mut own: Vec<Symbol> = def
                .deferred_body
                .iter()
                .flat_map(|op| op.declared_vars.iter().copied())
                .collect();
            own.extend(
                type_params
                    .iter()
                    .map(|param| Symbol::intern(&param.storage_name())),
            );
            let own = crate::opcode::ClassBodyNames {
                subs: role_sub_names(def),
                vars: own,
                ..Default::default()
            };
            (own, def.body_bind_cells.clone())
        };
        if own.subs.is_empty() {
            return;
        }
        let cells: Vec<(String, Value)> = cells
            .into_iter()
            .filter(|(name, _)| !own.vars.contains(name))
            .map(|(name, cell)| (name.as_str().to_string(), cell))
            .collect();
        if !cells.is_empty() {
            let bucket = class_capture_bucket(role);
            self.lexicals.unit_lexicals_write(|table| {
                table.entry(bucket).or_default().extend(cells);
            });
        }
        self.capture_declared_class_subs(code, role, &own, around);
        self.share_role_sub_captures(role);
    }

    /// Let the subs of `role`'s body, as declared so far, read the variables its
    /// declaration recorded.
    // Cost: O(s * k * n), s = the body's subs, k = the routines with the name of
    // one, n = the length of a composition scope's name.
    pub(crate) fn share_role_sub_captures(&mut self, role: &str) {
        let bucket = class_capture_bucket(role);
        if !self.lexicals.unit_lexicals.read().contains_key(&bucket) {
            return;
        }
        let subs = match self.types.registry().roles.get(role) {
            Some(def) => role_sub_names(def),
            None => return,
        };
        let owner = Symbol::intern(role);
        for name in subs {
            for body in self.bodies_of_type_sub(owner, name) {
                self.lexicals
                    .note_bucket_owner(name.as_str(), &bucket, &body);
            }
        }
    }

    /// Give the sub `name` of a `module` or `package` body in the program's
    /// mainline the variables of the file that `body` names: it reads those,
    /// not the ones of a block that calls it (#25924). `visible` holds the
    /// slots of `code` that the declaration can see, `own` those of the
    /// package's own variables, which are in the package store.
    // Cost: O(1) elsewhere; else O(d + v * l), d = the package's depth, v = the
    // free variables of `body`, l = `visible`.
    pub(super) fn capture_around_package(
        &mut self,
        code: &CompiledCode,
        name: &str,
        body: &crate::compiled_lazy::LazyFn,
        visible: &[(Symbol, u32)],
        own: &[u32],
    ) {
        let package = self.current_package_sym();
        if crate::qualified::is_global_package(package)
            || visible.is_empty()
            || !self.routine_stack().is_empty()
            || self.module.module_load_active()
            || self.io.is_thread_clone()
            || self
                .env()
                .get("__mutsu_in_eval")
                .is_some_and(|v| v.truthy())
        {
            return;
        }
        // A class or role takes the variables of its subs, and of the packages
        // in its body, where its own declaration runs.
        let in_type = {
            let registry = self.types.registry();
            crate::qualified::package_ancestors(package).any(|package| {
                registry.classes.contains_key(package.as_str())
                    || registry.roles.contains_key(package.as_str())
            })
        };
        if in_type {
            return;
        }
        let around: Vec<(Symbol, u32)> = visible
            .iter()
            .filter(|(name, slot)| {
                !own.contains(slot) && !self.package_declares_later(code, visible, name.as_str())
            })
            .copied()
            .collect();
        let body = body.get();
        // Per body: the candidates of a family can see different variables.
        let bucket = format!(
            "{}{} {name} {:x}>",
            crate::runtime::CLASS_CAPTURE_PREFIX,
            package.as_str(),
            std::sync::Arc::as_ptr(&body.code) as usize
        );
        let names = crate::opcode::ClassBodyNames::default();
        self.capture_class_sub(code, (package.as_str(), &names), name, body, &bucket, &around);
    }

    /// Let the sub `name`, declared by the running sub of a class or role body
    /// (`code`), read the variables that one reads. One that `code` has a
    /// variable of its own for is left out: `name` means that variable then, and
    /// gets a bucket without the other.
    // Cost: O(1) outside such a sub; in one O(v * l), v = the free variables of
    // `body`, l = the slots of `code`.
    pub(super) fn inherit_type_sub_captures(
        &mut self,
        code: &CompiledCode,
        name: &str,
        body: &crate::compiled_lazy::LazyFn,
    ) {
        let (bucket, own) = {
            let Some((key, cells)) = self.active_unit_lexical_entry() else {
                return;
            };
            if !key.starts_with(crate::runtime::CLASS_CAPTURE_PREFIX) {
                return;
            }
            // Read only here: a module's routines are registered outside any
            // class body, and their bodies stay encoded until called.
            let body = body.get();
            let held: Vec<(Symbol, &Value)> = body
                .code
                .free_var_syms
                .iter()
                .chain(&body.code.free_var_writes)
                .filter_map(|sym| Some((*sym, cells.get(sym.as_str())?)))
                .collect();
            let shadowed = |sym: &Symbol| code.locals_sym.contains(sym);
            if held.iter().any(|(sym, _)| shadowed(sym)) {
                let own: Vec<(String, Value)> = held
                    .iter()
                    .filter(|(sym, _)| !shadowed(sym))
                    .map(|(sym, cell)| (sym.as_str().to_string(), (*cell).clone()))
                    .collect();
                if own.is_empty() {
                    return;
                }
                (format!("{key}{name}>"), own)
            } else if held.is_empty() {
                return;
            } else {
                (key.to_string(), Vec::new())
            }
        };
        if !own.is_empty() {
            self.lexicals.unit_lexicals_write(|table| {
                table.entry(bucket.clone()).or_default().extend(own);
            });
        }
        self.lexicals.note_bucket_owner(name, &bucket, body.get());
    }

    /// [`Self::capture_declared_class_subs`] for the compiled `body` of one sub.
    // Cost: O(v * (l + d)), as above.
    fn capture_class_sub(
        &mut self,
        code: &CompiledCode,
        (class, own): (&str, &crate::opcode::ClassBodyNames),
        name: &str,
        body: &crate::opcode::CompiledFunction,
        bucket: &str,
        around: &[(Symbol, u32)],
    ) {
        let free: rustc_hash::FxHashSet<Symbol> = body
            .code
            .free_var_syms
            .iter()
            .chain(&body.code.free_var_writes)
            .chain(&body.code.free_var_rebinds)
            .copied()
            .chain(body.signature_free_vars())
            // Code that names variables by string can name each one in sight.
            .chain(
                around
                    .iter()
                    .filter(|_| body.code.static_name_lookup)
                    .map(|(sym, _)| *sym)
                    .filter(|sym| !body.code.locals_sym.contains(sym)),
            )
            .collect();
        let mut cells: Vec<(String, Value)> = Vec::new();
        for sym in free {
            let variable = sym.as_str();
            if !crate::env::is_user_variable_key(variable) || crate::qualified::is_qualified(sym) {
                continue;
            }
            if own.vars.contains(&sym)
                || own.ours.contains(&sym)
                || body.code.package_home(sym).is_some()
            {
                continue;
            }
            let slot = around.iter().find(|(outer, _)| *outer == sym);
            let cell = if let Some((_, slot)) = slot {
                let slot = *slot as usize;
                self.box_decl_local_cell_any_sigil(code, slot);
                let cell = self.locals.get(slot).cloned();
                // A rebind seats the new binding in the cell, so that all who
                // hold it see the new one (#9416).
                match cell {
                    Some(cell)
                        if (body.code.free_var_rebinds.contains(&sym)
                            || code.rebound_slots.contains(&(slot as u32)))
                            && !cell.is_nil()
                            && Self::binding_cell_of(&cell).is_none() =>
                    {
                        let cell = crate::vm::vm_register_ops::wrap_in_binding_cell(cell);
                        self.locals[slot] = cell.clone();
                        self.env_mut().insert(variable.to_string(), cell.clone());
                        Some(cell)
                    }
                    cell => cell,
                }
            } else {
                self.eval_caller_capture(code, sym, Some(class))
                    .or_else(|| self.captured_variable_of_owner(sym, class))
            };
            let Some(cell) = cell.filter(|cell| !cell.is_nil()) else {
                continue;
            };
            cells.push((variable.to_string(), cell));
        }
        if cells.is_empty() {
            return;
        }
        self.lexicals.unit_lexicals_write(|table| {
            table.entry(bucket.to_string()).or_default().extend(cells);
        });
        self.lexicals.note_bucket_owner(name, bucket, body);
    }
}

/// The capture bucket the subs in the body of the class or role `name` share.
// Cost: O(n), n = the length of the name.
fn class_capture_bucket(name: &str) -> String {
    format!("{}{name}>", crate::runtime::CLASS_CAPTURE_PREFIX)
}

/// The names of the subs the body of `role` declares.
// Cost: O(b), b = the body's deferred statements.
fn role_sub_names(role: &crate::runtime::RoleDef) -> Vec<Symbol> {
    let mut names: Vec<Symbol> = Vec::new();
    for op in role.deferred_body.iter() {
        if let crate::ast::Stmt::SubDecl { name, .. } = &op.raw
            && !names.contains(name)
        {
            names.push(*name);
        }
    }
    names
}
