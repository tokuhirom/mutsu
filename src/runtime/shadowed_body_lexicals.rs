//! A class body's own variables, while a statement of the body shadows them.
//!
//! ```raku
//! class C { my $q = 3; sub f { $q }; { my $q = 5; say f() } }   # raku: 3
//! ```
//!
//! The routines of a class or role body read its lexicals from the package
//! store, which the body fills when it ends. Until then they find them by name
//! in the env, where a block of the body that calls them has put its own `$q`.
//! For such a statement the body's variables are in the store while it runs
//! (`CompiledCode::shadowed_body_lexicals`, #23622).

use super::registration_class_body_exit::share_body_static_scalar;
use super::*;

/// The names of the variables declared in the code it walks.
#[derive(Default)]
struct OwnDeclarations(std::collections::HashSet<String>);

impl<'ast> crate::ast_visit::Visit<'ast> for OwnDeclarations {
    fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
        if matches!(kind, crate::ast_visit::NameKind::VarDecl) {
            self.0.insert(name.to_string());
        }
    }
}

/// The names that the code it walks binds (`:=`) where no block of that code
/// declares them: they stand for a variable around it.
#[derive(Default)]
struct OuterBinds {
    declared: Vec<std::collections::HashSet<String>>,
    bound: std::collections::HashSet<String>,
}

impl OuterBinds {
    fn note(&mut self, name: &str) {
        if !self.declared.iter().any(|names| names.contains(name)) {
            self.bound.insert(name.to_string());
        }
    }
}

impl<'ast> crate::ast_visit::Visit<'ast> for OuterBinds {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let declared = crate::ast::scope_members(body).filter_map(|stmt| match stmt {
            Stmt::VarDecl { name, .. } => Some(name.clone()),
            _ => None,
        });
        self.declared.push(declared.collect());
        crate::ast_visit::walk_stmts(self, body);
        self.declared.pop();
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Assign {
            name,
            op: crate::ast::AssignOp::Bind,
            ..
        } = stmt
        {
            self.note(name);
        }
        crate::ast_visit::walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::AssignExpr {
            name,
            is_bind: true,
            ..
        } = expr
        {
            self.note(name);
        }
        crate::ast_visit::walk_expr(self, expr);
    }
}

impl Interpreter {
    /// What the names of the variables that the blocks of `stmt`, a statement
    /// of a class body, declare are bound to around it. A block leaves its own
    /// under them, where the class's variable of the name is read from when the
    /// body ends, and the one of the code around the class afterwards:
    /// `class C { my $z = 4; { my $z = 7; our sub h { $z } }; method m { $z } }`.
    // Cost: O(1) for a statement without a block; else O(n * d + l), n = size of
    // the statement, d = the depth of its blocks, l = the chunk's locals.
    pub(super) fn bindings_hidden_by_block(
        &mut self,
        cx: &super::registration_class_body::ClassBodyCx<'_>,
        stmt: &Stmt,
        chunk: Option<&crate::opcode::CompiledDeclExpr>,
    ) -> Vec<(Symbol, Option<Value>)> {
        let Some(chunk) = chunk.filter(|_| {
            matches!(
                stmt,
                Stmt::Block(_)
                    | Stmt::If { .. }
                    | Stmt::For { .. }
                    | Stmt::While { .. }
                    | Stmt::Loop { .. }
                    | Stmt::Given { .. }
                    | Stmt::When { .. }
            )
        }) else {
            return Vec::new();
        };
        let mut own = OwnDeclarations::default();
        crate::ast::scope_scan::walk_stmt_own_scope(&mut own, stmt);
        // One it binds anew stays bound.
        let mut binds = OuterBinds::default();
        crate::ast_visit::Visit::visit_stmt(&mut binds, stmt);
        own.0.extend(binds.bound);
        (chunk.code.locals.iter())
            .filter(|name| !own.0.contains(name.as_str()))
            .filter(|name| crate::env::is_plain_user_lexical(name.trim_start_matches(['@', '%'])))
            .flat_map(|name| {
                let sym = Symbol::intern(name);
                let Some(mut binding) = self.env.get_sym(sym).cloned() else {
                    return vec![(sym, None)];
                };
                let around_class =
                    (cx.saved_env.get_sym(sym)).is_some_and(|around| around.same_binding(&binding));
                // What the block assigns before its own declaration stays. A
                // variable around the class may live in a slot, which would
                // not know of the cell.
                if !name.starts_with(['@', '%']) && !binding.is_container_ref() && !around_class {
                    binding = binding.into_container_ref();
                    self.env.insert_sym(sym, binding.clone());
                }
                // Its declared type goes with it.
                let type_key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym);
                let declared = self.env.get_sym(type_key).cloned();
                vec![(sym, Some(binding)), (type_key, declared)]
            })
            .collect()
    }

    /// Put the body's variables the statement `code` shadows in the package
    /// store, sharing their containers with the env. Returns the names put
    /// there: one the store already holds (a body run again) stays as it is.
    // Cost: O(s), s = `code.shadowed_body_lexicals`; 0 for nearly all code.
    pub(super) fn publish_shadowed_body_lexicals(&mut self, code: &CompiledCode) -> Vec<Symbol> {
        if code.shadowed_body_lexicals.is_empty() {
            return Vec::new();
        }
        let package = self.current_package();
        let mut published = Vec::new();
        for &name in &code.shadowed_body_lexicals {
            let bare = name.as_str();
            // An `our` variable is read from the package's own variables.
            if self.bare_name_is_our_var(
                crate::qualified::qualified_var(self.current_package_sym(), name).as_str(),
            ) {
                continue;
            }
            let Some(value) = self.env.get_sym(name).cloned() else {
                continue;
            };
            let shared = self.share_shadowed_lexical(bare, value);
            self.env.insert_sym(name, shared.clone());
            let added = self.lexicals.package_lexicals_write(|table| {
                let store = table.entry(package.clone()).or_default();
                let added = !store.contains_key(bare);
                if added {
                    store.insert(bare.to_string(), shared);
                }
                added
            });
            if added {
                published.push(name);
            }
        }
        published
    }

    /// The container of the body's variable `bare`, holding `value`, that the
    /// store gets. Whether it takes stores is settled on it: the statement may
    /// mark its own variable of the name read-only (`for 5 -> $q { f() }`).
    // Cost: O(1), one cell allocation for an unboxed scalar.
    fn share_shadowed_lexical(&self, bare: &str, value: Value) -> Value {
        let shared = share_body_static_scalar(bare, value, None);
        if let ValueView::ContainerRef(cell) = shared.view()
            && cell.binding_decision().is_none()
        {
            cell.set_binding_decision(self.lexicals.readonly_kind(bare));
        }
        shared
    }

    /// Take back what [`Self::publish_shadowed_body_lexicals`] put in the
    /// store: the body's exit records the final values.
    // Cost: O(p), p = `published`.
    pub(super) fn withdraw_shadowed_body_lexicals(&mut self, published: Vec<Symbol>) {
        if published.is_empty() {
            return;
        }
        let package = self.current_package();
        self.lexicals.package_lexicals_write(|table| {
            if let Some(store) = table.get_mut(&package) {
                for name in &published {
                    store.remove(name.as_str());
                }
            }
        });
    }

    /// `OpCode::ShadowedBodySlots`: the same for a statement of a package
    /// body, which holds the body's variables in slots of the running frame.
    // Cost: O(s), s = slots listed.
    pub(crate) fn exec_shadowed_body_slots_op(
        &mut self,
        code: &CompiledCode,
        slots_idx: u32,
        publish: bool,
    ) {
        let package = self.current_package();
        for slot in code.const_int_list(slots_idx) {
            let bare = &code.locals[slot];
            if !publish {
                self.lexicals.package_lexicals_write(|table| {
                    if let Some(store) = table.get_mut(&package) {
                        store.remove(bare);
                    }
                });
                continue;
            }
            // Declared further down.
            if self.locals[slot].is_nil() {
                continue;
            }
            let shared = self.share_shadowed_lexical(bare, self.locals[slot].clone());
            self.locals[slot] = shared.clone();
            self.env.insert(bare.clone(), shared.clone());
            self.lexicals.package_lexicals_write(|table| {
                table
                    .entry(package.clone())
                    .or_default()
                    .insert(bare.clone(), shared);
            });
        }
    }
}
