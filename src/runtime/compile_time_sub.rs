//! A `sub` declaration of the program's top level that parse-time code needs
//! (a `use M &name` handing it to the module's `sub EXPORT`) is installed then,
//! as rakudo has installed every routine by the time its parser goes on
//! (ADR-19959 slice 1). Installing a routine is observable only through code
//! that runs during the parse, so the others keep the unit's own install. The
//! unit adopts an installed routine when it runs: its registration of the same
//! declaration finds it in `parse_installed_subs` and keeps it.
//!
//! Only a closed routine is installed early: its body reaches nothing of the
//! unit but core names and the routines an earlier parse-time `use` imports,
//! so running it ahead of the unit's frame is unobservable. Anything else
//! keeps the prologue's install.

use super::*;
use crate::ast::{Expr, RoutineDeclarator, Stmt};

impl Interpreter {
    /// Install `decl`, a `sub` declaration of the unit's top level the parser
    /// just finished, when its body is closed (see the module docs). Whether
    /// it was installed.
    // Cost: O(n) for the analysis, n = size of the declaration; its
    // compilation and registration otherwise.
    pub(crate) fn install_parse_time_sub(&mut self, decl: &Stmt) -> bool {
        use crate::runtime::compile_time_begin::ParseKind;
        // The program's parse, and the parse of an `EVAL`'s code or a
        // `Str.AST` unit, whose `use M &name` hands the routine to the slang
        // `M` activates at parse time (ADR-17558 §7.20).
        let Some(kind @ (ParseKind::Program | ParseKind::Eval | ParseKind::AstUnit)) =
            crate::runtime::compile_time_begin::parse_kind()
        else {
            return false;
        };
        // A routine a parse-time `BEGIN` called is installed already (ADR-20166
        // slice 4); a later `use M &name` finds it in place.
        if let Stmt::SubDecl { name, .. } = decl
            && self
                .dispatch
                .parse_installed_subs
                .contains(&Symbol::intern(self.current_package_qualified(name.resolve())))
        {
            return true;
        }
        let no_reach = |_: &str| false;
        let Some((lowered, closed)) = analyze_parse_time_sub(decl, &no_reach, &no_reach, &no_reach)
        else {
            return false;
        };
        if !closed.unit_vars.is_empty() || !closed.unit_subs.is_empty() {
            return false;
        }
        self.install_lowered_parse_time_sub(kind, decl, &lowered)
    }

    /// The routine value of `decl`, a `sub` a block of the unit declares,
    /// when its body is closed, for a `use M &name` that hands it to the
    /// module (#20289). It is made on its own, as an `EVAL` of the
    /// declaration would make it, and registers nothing: the block's own
    /// declaration installs the `sub` where the unit runs it.
    // Cost: O(n) for the analysis, n = size of the declaration; its compile
    // and run otherwise.
    pub(crate) fn parse_time_scope_sub_value(&mut self, decl: &Stmt) -> Option<Value> {
        use crate::runtime::compile_time_begin::ParseKind;
        let Some(kind @ (ParseKind::Program | ParseKind::Eval | ParseKind::AstUnit)) =
            crate::runtime::compile_time_begin::parse_kind()
        else {
            return None;
        };
        let Stmt::SubDecl { name, .. } = decl else {
            return None;
        };
        let no_reach = |_: &str| false;
        let (mut lowered, closed) = analyze_parse_time_sub(decl, &no_reach, &no_reach, &no_reach)?;
        if !closed.unit_vars.is_empty() || !closed.unit_subs.is_empty() {
            return None;
        }
        let name = name.resolve().to_string();
        lowered.push(Stmt::Expr(Expr::CodeVar(name.clone())));
        let names = [name];
        let registered = self.snapshot_routine_names(&names);
        let suspended = crate::parser::unit_state::suspend();
        let (code, compiled_fns) = self.compile_program_fragment(&lowered, true, &[], &[], Vec::new(), None);
        let result = if kind == ParseKind::Program {
            self.run_program_mainline(|interp| interp.run_top(&code, &compiled_fns))
        } else {
            self.run_nested(&code, &compiled_fns)
        };
        drop(suspended);
        self.restore_routine_names(&names, registered);
        result
            .ok()
            .flatten()
            .filter(|value| matches!(value.view(), ValueView::Sub(_)))
    }


    /// Compile and register `lowered`, the lowering of `decl`, as the
    /// program's mainline registers it (see the module docs). Whether it was
    /// installed.
    // Cost: the compilation and registration of the declaration.
    pub(crate) fn install_lowered_parse_time_sub(
        &mut self,
        kind: crate::runtime::compile_time_begin::ParseKind,
        decl: &Stmt,
        lowered: &[Stmt],
    ) -> bool {
        use crate::runtime::compile_time_begin::ParseKind;
        let suspended = crate::parser::unit_state::suspend();
        let mut compiler = crate::compiler::Compiler::new();
        compiler.set_current_package(self.current_package());
        compiler.is_mainline = true;
        compiler.current_distribution = self.module.current_distribution.clone();
        let (code, compiled_fns) = compiler.compile(lowered);
        // Registered as the program's mainline registers it, so it is
        // indistinguishable from the unit's own install (its clone id lives off
        // the frame env, `toplevel_callable_ids`). An `EVAL` or a `Str.AST`
        // unit parses inside a running frame, which the install leaves as it
        // was.
        let result = if kind == ParseKind::Program {
            self.run_program_mainline(|interp| interp.run_top(&code, &compiled_fns))
        } else {
            self.run_nested(&code, &compiled_fns)
        };
        drop(suspended);
        if result.is_err() {
            return false;
        }
        if let Stmt::SubDecl { name, .. } = decl {
            let fq = Symbol::intern(self.current_package_qualified(name.resolve()));
            self.dispatch.parse_installed_subs.insert(fq);
        }
        true
    }

    /// Perform the import of `use_stmt`, a top-level `use` of the program the
    /// parse loaded, now (ADR-17558 §7.19): the statement runs as the prologue
    /// would run it, and its module is loaded already, so running it only
    /// imports. The prologue's run of the same `use` later finds the names in
    /// place.
    // Cost: the import.
    pub(crate) fn import_parse_time_use(&mut self, use_stmt: &Stmt) -> Result<(), RuntimeError> {
        if !crate::runtime::compile_time_begin::is_program_parse() {
            return Ok(());
        }
        let suspended = crate::parser::unit_state::suspend();
        let lowered = crate::rakuast::frontend::finish_unit(vec![use_stmt.clone()]);
        let Ok(lowered) = lowered else {
            return Ok(());
        };
        let (code, compiled_fns) = self.compile_program_fragment(&lowered, false, &[], &[], Vec::new(), None);
        let before: std::collections::HashSet<Symbol> = self.env.keys().copied().collect();
        let result = self.run_program_mainline(|interp| interp.run_top(&code, &compiled_fns));
        drop(suspended);
        // What the import added is the importing unit's: record it, so module
        // code never sees it (`hide_parse_time_imports`).
        let added: Vec<(Symbol, Value)> = self
            .env
            .iter()
            .filter(|(key, _)| !before.contains(key))
            .map(|(key, value)| (*key, value.clone()))
            .collect();
        self.module.parse_time_import_overlay.extend(added);
        result.map(|_| ())
    }

    /// Compile `stmts`, top-level statements of the program the parse runs
    /// ahead of the unit's run, as the unit's own compile does (`run_unit`):
    /// each top-level `use` fills the program unit's lexical import set, so
    /// the plain routines it imports bind there, for the unit's own code,
    /// rather than being aliased into the shared routine registry, where the
    /// code of every module loaded or run later would find them by name
    /// (ADR-17558 §7.19).
    /// With `begin_value`, `stmts` ends with a `BEGIN` statement whose value
    /// the run hands back.
    // Cost: the compilation of `stmts`.
    /// `package_scope` is the package whose body the fragment stands in,
    /// when the parse is inside one: `$?PACKAGE` names it, as in the
    /// package's own compile.
    pub(super) fn compile_program_fragment(
        &self,
        stmts: &[Stmt],
        begin_value: bool,
        unit_lexicals: &[String],
        outer_code_vars: &[String],
        outer_types: Vec<(String, String)>,
        package_scope: Option<&str>,
    ) -> (crate::opcode::CompiledCode, crate::opcode::CompiledFns) {
        let mut compiler = crate::compiler::Compiler::new();
        compiler.enclosing_package = package_scope.map(str::to_string);
        // The `&` variables of the scopes around a declaration the parse
        // composes: its methods read them as those scopes' variables.
        compiler.seed_outer_code_var_names(outer_code_vars.iter().cloned());
        let own_native_names: Vec<String> = outer_types
            .iter()
            .filter(|(spelled, _)| crate::native_types::is_core_native_type_name(spelled))
            .map(|(spelled, _)| spelled.clone())
            .collect();
        compiler.seed_own_native_named_types(&own_native_names);
        compiler.seed_scope_types(outer_types);
        compiler.set_current_package(self.current_package());
        // A BEGIN compiled before its unit exists still reads and writes the
        // unit's lexical pad by its bare name, even inside a package. Without
        // this, the compiler would qualify `$x` as `Package::x` and miss the
        // parse-time container handed to the unit's prologue.
        compiler.package_body_lexicals.extend(unit_lexicals.iter().cloned());
        compiler.is_mainline = true;
        // `$?DISTRIBUTION` is the distribution of the unit being parsed, as
        // in the unit's own compile: a module's `BEGIN` that runs at its
        // parse reads its `META6.json` (ADR-21056).
        compiler.current_distribution = self.module.current_distribution.clone();
        compiler.parse_time_begin_unit = begin_value;
        compiler.unit_tail_on_stack = begin_value;
        compiler.defer_unit_lexical_use_sets(stmts, false);
        compiler.compile(stmts)
    }

    /// Take the program's parse-time imports out of the env, for a module
    /// that loads during the parse: module code never sees its importer's
    /// imports (ADR-17558 §7.19). Hand the result to
    /// [`Self::restore_parse_time_imports`].
    // Cost: O(i), i = the entries the parse-time imports added.
    pub(crate) fn hide_parse_time_imports(&mut self) -> Vec<(Symbol, Value)> {
        let overlay = std::mem::take(&mut self.module.parse_time_import_overlay);
        for (key, _) in &overlay {
            self.env.remove_sym(*key);
        }
        overlay
    }

    /// Put back what [`Self::hide_parse_time_imports`] took out.
    // Cost: O(i), i = those entries.
    pub(crate) fn restore_parse_time_imports(&mut self, overlay: Vec<(Symbol, Value)>) {
        for (key, value) in &overlay {
            self.env.insert_sym(*key, value.clone());
        }
        self.module.parse_time_import_overlay = overlay;
    }

    /// Run `body` with the program's parse-time imports hidden: a module that
    /// loads in it never sees its importer's imports (ADR-17558 §7.19).
    // Cost: O(i) around `body`, i = the entries the parse-time imports added;
    // O(1) when there are none.
    pub(crate) fn with_parse_time_imports_hidden<T>(
        &mut self,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if self.module.parse_time_import_overlay.is_empty() {
            return body(self);
        }
        let hidden = self.hide_parse_time_imports();
        let result = body(self);
        self.restore_parse_time_imports(hidden);
        result
    }

    /// Drop the program's parse-time imports when its parse ends: the unit's
    /// run performs each `use`'s import into its mainline scope, where module
    /// code does not see it (ADR-17558 §7.19).
    // Cost: O(i), i = the entries the parse-time imports added.
    pub(crate) fn drop_parse_time_imports(&mut self) {
        drop(self.hide_parse_time_imports());
    }


    pub(crate) fn compose_parse_time_package(
        &mut self,
        decl: &Stmt,
        uses: &[Stmt],
        declarative: bool,
        role_index: usize,
    ) -> bool {
        use crate::runtime::compile_time_begin::ParseKind;
        let Some(kind) = crate::runtime::compile_time_begin::parse_kind() else {
            return false;
        };
        if declarative && kind != ParseKind::Program {
            return false;
        }
        // A lexical class (`my class K`) registers under its declaration-site
        // key (ADR-0047 D1), which the unit's declaration adopts; the name
        // it binds is the scope's, which the compose leaves unbound.
        let lexical_site = match decl {
            Stmt::ClassDecl {
                name,
                is_lexical: true,
                decl_id,
                name_expr: None,
                ..
            } if declarative && *decl_id != 0 => Some(format!("{}\u{0}{decl_id}", name.resolve())),
            Stmt::Package {
                name,
                is_my: true,
                decl_id,
                ..
            }
            // A `my subset` (ADR-20414).
            | Stmt::SubsetDecl {
                name,
                is_my: true,
                decl_id,
                ..
            } if declarative && *decl_id != 0 => Some(format!("{}\u{0}{decl_id}", name.resolve())),
            _ => None,
        };
        let name = match decl {
            Stmt::ClassDecl {
                name,
                is_lexical: false,
                name_expr: None,
                ..
            } => name,
            Stmt::ClassDecl { name, .. } if declarative && lexical_site.is_some() => name,
            // An empty `package` / `module` of the program (ADR-20414).
            Stmt::Package { name, is_my: false, .. } if declarative && kind == ParseKind::Program => name,
            Stmt::Package { name, .. } if declarative && lexical_site.is_some() => name,
            Stmt::SubsetDecl { name, .. }
                if declarative && lexical_site.is_some() && kind == ParseKind::Program =>
            {
                name
            }
            Stmt::RoleDecl {
                name,
                is_lexical: false,
                ..
            } if declarative && kind == ParseKind::Program => name,
            // A plain enum or subset of the program's top level (ADR-20414).
            Stmt::EnumDecl {
                name, is_my: false, ..
            }
            | Stmt::SubsetDecl {
                name, is_my: false, ..
            } if declarative && kind == ParseKind::Program => name,
            _ => return false,
        };
        // A module's compile runs in its importer's interpreter state: the
        // declaration registers in the module's package (ADR-19959 slice 4).
        // What its `use`s import lands in the shared env, which the module's
        // load hands to the module's own scope with the rest of its parse's
        // loads. An `EVAL`'s code runs in the package its caller runs in,
        // unless it declares its own (`unit module`).
        let package = match kind {
            // A `unit module M;` program declares `M::Name`.
            ParseKind::Program => {
                crate::parser::statement_package_name().map(|p| Symbol::intern(&p))
            }
            ParseKind::Module => Some(
                crate::parser::statement_package_name()
                    .map_or_else(crate::symbol::wk::global_package, |p| Symbol::intern(&p)),
            ),
            ParseKind::Eval | ParseKind::AstUnit => crate::parser::statement_package_name()
                .map(|p| Symbol::intern(&p)),
        };
        // The plain `our sub`s of a package body, installed in its stash by
        // the compose (ADR-20414 B1): each must be closed, so its parse-time
        // routine is the one the unit's run would make.
        let package_subs = package_our_sub_names(decl);
        // A method or initializer that reads the `@_` of a routine around the
        // declaration is judged with the whole unit.
        if crate::ast::stray_placeholders::find_stray_placeholder(std::slice::from_ref(decl))
            .is_some()
        {
            return false;
        }
        if !package_subs.is_empty() && !package_subs_closed(decl) {
            return false;
        }
        let saved_package = package.map(|package| {
            let saved = self.current_package_sym();
            self.set_current_package_sym(package);
            saved
        });
        // The operators the scopes around the declaration declare (a block's
        // `sub infix:«>»`): its code applies them, as the unit's own lowering
        // of it does (#20165). Read before the unit's parse is suspended.
        let operators = crate::parser::visible_user_infix_subs();
        // The `&` variables of those scopes, which its methods close over
        // (`sub mk(&f) { class C { method m { f() } } }`).
        let outer_code_vars = crate::parser::scope_code_var_names();
        // The parents and attribute types that are lexical classes of the
        // scopes around it the parse composed (`my class B {}; my class K is
        // B { has B @.x }`): their names are bound to their declaration-site
        // keys for the run, as a parse-time `BEGIN`'s are (ADR-20414;
        // ADR-0047 D1).
        let scope_types: Vec<(String, String)> = if declarative {
            let named = crate::parser::composed_type_names(decl);
            if named.is_empty() {
                Vec::new()
            } else {
                crate::parser::scope_lexical_types()
                    .into_iter()
                    .filter(|(known, _)| named.contains(known))
                    .collect()
            }
        } else {
            Vec::new()
        };
        let outer_types = self.composed_signature_types(decl);
        let suspended = crate::parser::unit_state::suspend();
        // The unit's parse-time `use`s run first, as the prologue runs them
        // ahead of the declaration: their modules are loaded, so running one
        // only imports (an `EXPORTHOW` declarator's HOW, the routines the
        // body calls).
        let mut program: Vec<Stmt> = uses.to_vec();
        program.push(if declarative {
            static_body_decl(decl)
        } else {
            decl.clone()
        });
        // The name and its type-only key (`bind_lexical_type_keys`).
        let lexical_binding: Vec<(String, Option<Value>)> = if lexical_site.is_some() {
            let short = name.resolve();
            [crate::term_names::lexical_type_key(&short), short]
                .into_iter()
                .map(|key| {
                    let previous = self.env.get(key.as_str()).cloned();
                    (key, previous)
                })
                .collect()
        } else {
            Vec::new()
        };
        let lowered = crate::rakuast::frontend::finish_composed_unit(program, &operators);
        let Ok(lowered) = lowered else {
            return false;
        };
        let (code, compiled_fns) =
            self.compile_program_fragment(&lowered, false, &[], &outer_code_vars, outer_types, None);
        // The run's topic, match and error are its own: the declaration's
        // value must not become the unit's `$_` (`{ say $_ }` after a block
        // whose lexical class composed here said the class).
        let saved_specials: Vec<(&str, Option<Value>)> = ["_", "/", "!"]
            .into_iter()
            .map(|name| (name, self.env.get(name).cloned()))
            .collect();
        let mut type_bindings: Vec<(String, Option<Value>)> = Vec::new();
        self.bind_parse_lexical_types(&scope_types, &mut type_bindings);
        // The program's parse runs before its frame exists; a module's compile
        // or an `EVAL`'s may run inside a running frame (a `require`, an
        // `EVAL` call), which the declaration's run must leave as it was.
        let result = match kind {
            ParseKind::Program => {
                self.run_program_mainline(|interp| interp.run_top(&code, &compiled_fns))
            }
            ParseKind::Module | ParseKind::Eval | ParseKind::AstUnit => {
                self.run_nested(&code, &compiled_fns)
            }
        };
        drop(suspended);
        for (name, previous) in saved_specials {
            match previous {
                Some(previous) => {
                    self.env.insert(name.to_string(), previous);
                }
                None => {
                    self.env.remove(name);
                }
            }
        }
        for (bound, previous) in lexical_binding.into_iter().chain(type_bindings.into_iter().rev()) {
            match previous {
                Some(previous) => {
                    self.env.insert(bound, previous);
                }
                None => {
                    self.env.remove(&bound);
                }
            }
        }
        let fq = if let Some(site) = &lexical_site {
            Symbol::intern(site)
        } else if self.current_package_is_global_name() {
            *name
        } else {
            Symbol::intern(self.current_package_qualified(name.resolve()))
        };
        if let Some(package) = saved_package {
            self.set_current_package_sym(package);
        }
        // TODO: let a cached module carry the packages its compile composed
        // (ADR-19959 §2.6); until then such a compile is not cached.
        if kind != ParseKind::Program {
            crate::compile_time_loader::note_uncacheable_parse_effect();
        }
        if result.is_err() {
            return false;
        }
        // `fq` is the name `RegisterDecl` registers it under: bare in `GLOBAL`.
        self.dispatch.parse_composed_packages.insert(fq);
        // The unit's registration of each `our sub` adopts the routine the
        // compose installed (`parse_installed_subs`), which a parse-time
        // `BEGIN` may have called by its qualified name.
        for sub in package_subs {
            let qualified = crate::qualified::qualified_text(fq, sub);
            self.dispatch.parse_installed_subs.insert(qualified);
            self.dispatch.parse_package_subs.insert(qualified);
        }
        if let Stmt::EnumDecl { variants, .. } = decl {
            self.dispatch
                .parse_composed_enum_values
                .extend(variants.iter().map(|(variant, _)| Symbol::intern(variant)));
        }
        if let Stmt::RoleDecl { decl_id, .. } = decl
            && let Some(role) = self.types.get_role_def(fq.as_str())
        {
            self.dispatch
                .parse_composed_role_decls
                .insert(*decl_id, (role.role_id, role_index));
        }
        if matches!(kind, ParseKind::Eval | ParseKind::AstUnit) {
            self.dispatch.eval_unit_composed.push(fq);
        }
        true
    }



    /// The routine `&name` resolves to at this point of the program's parse:
    /// one the unit installed at parse time, or one an earlier parse-time
    /// `use` imported.
    // Cost: O(1) besides `resolve_code_var`'s scope walk.
    pub(crate) fn parse_time_routine_value(&mut self, name: &str) -> Option<Value> {
        use crate::runtime::compile_time_begin::ParseKind;
        if !matches!(
            crate::runtime::compile_time_begin::parse_kind(),
            Some(ParseKind::Program | ParseKind::Eval | ParseKind::AstUnit)
        ) {
            return None;
        }
        Some(self.resolve_code_var(name)).filter(|value| matches!(value.view(), ValueView::Sub(_)))
    }
}

/// Lower `decl`, a `sub` declaration of the unit's top level, and analyse
/// what its body reaches (`closed_routine_names`): the unit variables
/// `unit_var` and the unit routines `unit_sub` answer for are allowed
/// (ADR-20166 slice 4), and so are the types and enum values `unit_type`
/// answers for, which the parse made (ADR-20414). `None` for a routine a
/// parse-time install does not
/// take, or one naming a core name the unit itself provides.
// Cost: O(n), n = size of the declaration.
pub(crate) fn analyze_parse_time_sub(
    decl: &Stmt,
    unit_var: &dyn Fn(&str) -> bool,
    unit_sub: &dyn Fn(&str) -> bool,
    unit_type: &dyn Fn(&str) -> bool,
) -> Option<(Vec<Stmt>, crate::runtime::begin_prologue::ClosedBegin)> {
    // The lowering and the install are not part of the unit's parse: a
    // parse they trigger must not see or disturb the unit's parser state.
    let unit_names = crate::parser::unit_names();
    let suspended = crate::parser::unit_state::suspend();
    let lowered = crate::rakuast::frontend::finish_parse_time_statements(vec![decl.clone()]);
    let closed = match lowered.as_deref() {
        Ok([sub @ (Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. })]) => {
            closed_routine_names(sub, &unit_names, unit_var, unit_sub, unit_type)
        }
        _ => None,
    };
    drop(suspended);
    let (Ok(lowered), Some(closed)) = (lowered, closed) else {
        return None;
    };
    if closed.core.iter().any(|name| crate::parser::unit_provides_name(name)) {
        return None;
    }
    Some((lowered, closed))
}

/// Declare and compose `decl`, a package declaration of the program, a
/// module or an `EVAL` the parser just closed whose body ran a declarator slang action in process
/// (ADR-19959 slice 2). It registers as the unit's own declaration would,
/// and the unit's `RegisterDecl` for it adopts the composed package
/// (`parse_composed_packages`). With `declarative`, `decl` ran no action
/// and is a purely declarative package of the program's top level
/// (#20243), which only the program's own parse composes. Whether it was
/// composed.
// Cost: the compilation and registration of the declaration.
/// `decl`, a declarative class the parse composes, with each `my`
/// variable of its body reduced to its static half: the compose declares
/// the variable in the package's static store, and its initializer runs
/// when the unit reaches the declaration, which re-enters the body
/// (ADR-19959 §2.2). A parse-time `BEGIN` sees the static value, as on
/// rakudo (`class C { my $c = 10 }` holds `Any` at `BEGIN` time).
// Cost: O(b), b = the body's top-level statements.
pub(super) fn static_body_decl(decl: &Stmt) -> Stmt {
    let mut decl = decl.clone();
    if let Stmt::ClassDecl { body, .. } = &mut decl {
        for stmt in body.iter_mut() {
            if matches!(stmt, Stmt::VarDecl { .. })
                && let Some((static_half, _)) = crate::runtime::phasers::split_var_decl(stmt)
            {
                *stmt = static_half;
            }
        }
    }
    decl
}

/// The names of the plain `our sub`s of `decl`'s body, when it is a
/// `package` or `module` (see `composes_at_parse`).
// Cost: O(b), b = the statements of the declaration's body.
fn package_our_sub_names(decl: &Stmt) -> Vec<String> {
    let Stmt::Package { body, .. } = decl else {
        return Vec::new();
    };
    body.iter()
        .filter_map(|stmt| match stmt {
            Stmt::SubDecl {
                name,
                scope: crate::ast::SubScope::Our,
                ..
            } => Some(name.resolve().to_string()),
            _ => None,
        })
        .collect()
}

/// Whether every `sub` of `decl`'s body is closed: it reaches nothing of
/// the unit but core names, as a parse-time install of a top-level `sub`
/// requires (`install_parse_time_sub`).
// Cost: O(n), n = size of the declaration.
fn package_subs_closed(decl: &Stmt) -> bool {
    let Stmt::Package { body, .. } = decl else {
        return false;
    };
    let no_reach = |_: &str| false;
    body.iter()
        .filter(|stmt| matches!(stmt, Stmt::SubDecl { .. }))
        .all(|sub| {
            analyze_parse_time_sub(sub, &no_reach, &no_reach, &no_reach)
                .is_some_and(|(_, closed)| closed.unit_vars.is_empty() && closed.unit_subs.is_empty())
        })
}

/// The core names the routine `sub` reaches, when its body reaches nothing
/// else of its unit: no unit variable, no routine the unit declares, nothing
/// reflective. The analysis is the one a closed parse-time `BEGIN` passes
/// (`begin_body_core_names`), over the routine as an anonymous one, so its
/// parameters are its own. `None` for a routine it does not take: a `multi`,
/// one with traits or a computed name, an operator.
// Cost: O(n), n = size of the declaration.
fn closed_routine_names(
    sub: &Stmt,
    unit_names: &crate::parser::UnitNames,
    unit_var: &dyn Fn(&str) -> bool,
    unit_sub: &dyn Fn(&str) -> bool,
    unit_type: &dyn Fn(&str) -> bool,
) -> Option<crate::runtime::begin_prologue::ClosedBegin> {
    // A `proto` of a scope's `multi` family (`begin_scope_multis`) reaches
    // what its body does; its `{*}` dispatches to the family's candidates,
    // which are installed with it.
    if let Stmt::ProtoDecl {
        params,
        param_defs,
        return_type,
        body,
        is_export: false,
        custom_traits,
        is_method: false,
        ..
    } = sub
    {
        if !custom_traits.is_empty() {
            return None;
        }
        let anon = anon_routine(params, param_defs, return_type, body, false, false);
        return closed_anon_names(&anon, unit_names, unit_var, unit_sub, unit_type);
    }
    // A `multi` candidate is one of a scope's family (`begin_scope_multis`);
    // the unit's own top-level routines are plain ones (`UNIT_SUB_NAMES`).
    let Stmt::SubDecl {
        name_expr: None,
        params,
        param_defs,
        return_type,
        precedence_trait: None,
        signature_alternates,
        body,
        is_rw,
        is_raw,
        custom_traits,
        ..
    } = sub
    else {
        return None;
    };
    // A stub (`{...}`) is completed by a later declaration, which the unit's
    // registration orders after it.
    // The installation-order stamp a top-level candidate carries
    // (`install_order`) is no trait of its own, nor is an operator's
    // precedence (`is assoc<right>`), which the install registers with it.
    if !signature_alternates.is_empty()
        || custom_traits.iter().any(|(name, _)| {
            !crate::compile_time_loader::is_parse_stamp_trait(name)
                && name != crate::op_prec::PREC_TRAIT
        })
        || crate::runtime::registration::is_stub_routine_body(body)
    {
        return None;
    }
    let anon = anon_routine(params, param_defs, return_type, body, *is_rw, *is_raw);
    closed_anon_names(&anon, unit_names, unit_var, unit_sub, unit_type)
}

/// An anonymous `sub` with a routine declaration's signature and body, whose
/// closedness is the declaration's.
// Cost: O(n), n = size of the signature and body (cloned).
fn anon_routine(
    params: &[String],
    param_defs: &[crate::ast::ParamDef],
    return_type: &Option<String>,
    body: &[Stmt],
    is_rw: bool,
    is_raw: bool,
) -> Stmt {
    Stmt::Expr(Expr::AnonSubParams {
        params: params.to_vec(),
        param_defs: param_defs.to_vec(),
        return_type: return_type.clone(),
        body: body.to_vec(),
        is_rw,
        is_raw,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator: RoutineDeclarator::Sub,
    })
}

/// What `anon`, a routine made by [`anon_routine`], reaches, if it is closed
/// over the unit pad (see [`closed_routine_names`]).
// Cost: O(n), n = size of `anon`.
fn closed_anon_names(
    anon: &Stmt,
    unit_names: &crate::parser::UnitNames,
    unit_var: &dyn Fn(&str) -> bool,
    unit_sub: &dyn Fn(&str) -> bool,
    unit_type: &dyn Fn(&str) -> bool,
) -> Option<crate::runtime::begin_prologue::ClosedBegin> {
    let no_import = |_: &str| false;
    let reach = crate::runtime::begin_prologue::UnitReach {
        imported: &no_import,
        unit_var,
        caller: &no_import,
        caller_var: &no_import,
        repo_unchanged: false,
        // Its unit variables are the program's unit-pad containers when a
        // parse-time `BEGIN` installs it (ADR-20166 §2.1).
        unit_pad: true,
        unit_sub,
        dynamic_reach_ok: false,
        literal_eval_ok: false,
        unit_type,
        package_var: &no_import,
        package_our: &no_import,
        unit_names,
        package_sub: &no_import,
        scope_our: &|_: &str| None,
        scope_declares_var: &no_import,
        scope_constant: &no_import,
        scope_token: &no_import,
        global_scope_sub: &no_import,
        compile_dynamics: false,
    };
    crate::runtime::begin_prologue::begin_body_core_names(std::slice::from_ref(anon), false, &reach)
}
