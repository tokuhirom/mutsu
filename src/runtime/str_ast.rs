//! `Str.AST` on the interpreter: the parse needs this interpreter's module
//! search paths and the names its running scope declares.

use crate::value::ItemValueExt;
use super::*;

impl Interpreter {
    /// `Str.AST`: parse source using this interpreter's module search paths.
    ///
    /// Module exports must be scanned while parsing the source, just as they
    /// are for a program being run by this interpreter. The pure builtin path
    /// has no access to those paths, so `.AST` is dispatched through this
    /// interpreter carrier. The names the calling scope declares are installed
    /// for the conversion (see [`Interpreter::str_ast_caller_terms`]).
    pub(crate) fn str_ast_with_paths(
        &mut self,
        source: &str,
        compunit: bool,
    ) -> Result<Value, RuntimeError> {
        self.set_parser_lib_paths_for_parse();
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        let scope = crate::rakuast::frontend::str_ast_scope(
            self.str_ast_caller_terms(),
            self.str_ast_caller_trait_types(),
        );
        // Rakudo's `.AST` compiles the source: its `use`s load their modules
        // as the parser reaches them, and the parse reads what they provide
        // (ADR-17558), exactly as for a program this interpreter runs. Its
        // unit-level `BEGIN`s run there too, on this interpreter, and stay in
        // the tree marked as run (ADR-18342). The source is a unit of its
        // own while `.AST` compiles it: such a `BEGIN` reads its pending
        // `$*CU` and queues check code on it (#20953).
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter(source);
        crate::unit_source_text::mark_ast_source_unit();
        let parsing = crate::unit_source_text::UnitParseGuard::enter(false);
        let experimental = crate::runtime::experimental_pragma::traits_enabled(self.executing_source_file_sym());
        let result = self.parse_ast_unit_with_loader(|| {
            crate::runtime::compile_time_use::parsing_for_ast(|| {
                crate::parser::set_eval_experimental(experimental);
                crate::rakuast::str_dot_ast_checked(&scope, source, &str_ast_unit_check)
            })
        });
        drop(parsing);
        crate::parser::clear_parser_lib_paths();
        // rakudo compiles the string's unit under its name joined onto
        // `$*CWD`, as an `EVAL`'s: a parse failure reports that file.
        let result = result.map_err(|mut e| {
            if e.code().is_some_and(|c| c.is_parse())
                && let (Some(file), Some(text)) = (e.source_file(), e.source_text())
                && !std::path::Path::new(file).is_absolute()
            {
                let (file, text) = (file.to_string(), text.to_string());
                let compile_name = self.absolutify_unit_name(&file);
                if let Some(ValueView::Instance { attributes, .. }) =
                    e.exception.as_ref().map(|exc| exc.view())
                {
                    for key in ["filename", "file"] {
                        let held = attributes.as_map().get(key).map(|v| v.to_string_value());
                        if held.as_deref() == Some(file.as_str()) {
                            attributes.insert(key.to_string(), Value::str(compile_name.clone()));
                        }
                    }
                }
                e.set_source_file_text(compile_name, text);
            }
            e
        });
        // The end of the compile runs the unit's CHECK phasers and queued
        // check code, which may rewrite the tree `.AST` returns (ADR-18342
        // D6).
        let warnings = crate::parser::take_parse_warnings();
        let result = result.and_then(|tree| {
            let tree = tree.to_value();
            self.check_str_ast_names(&tree)?;
            self.emit_parse_warnings(warnings);
            self.run_str_ast_check_phase(tree)
        });
        let caller_terms = std::cell::OnceCell::new();
        let result = result.and_then(|tree| {
            let tree = crate::rakuast::Item::from(tree);
            let tree = if compunit {
                crate::rakuast::str_dot_ast_compunit(tree, source)
            } else {
                tree
            };
            // Rakudo's `.AST` resolves the tree's lookups before handing it
            // out: a `<name>` assertion's `my regex` among them.
            let is_term = |name: &str| {
                !name.starts_with(['$', '@', '%', '&'])
                    && (self.compile_time_term(name).is_some()
                        || self.term_beside_lexical_package(Symbol::intern(name)).is_some()
                        || caller_terms
                            .get_or_init(|| self.eval_caller_enum_value_names())
                            .iter()
                            .any(|term| term == name))
            };
            let refused = std::cell::OnceCell::new();
            let annotated = crate::rakuast::annotate_str_ast(
                tree,
                &|routine| self.unit_routine_imported(routine),
                &|name| self.has_type_direct(name) || self.lexical_member_type(name).is_some(),
                crate::rakuast::Outer {
                    declares: &|name| self.scope_declares(name) || is_term(name),
                    // Not what `scope_declares` answers: the end of a block
                    // that has a `use` leaves a package object under the name
                    // of every routine it hides (`M::f`).
                    is_term: &is_term,
                    is_role: &|name| {
                        let lexical = self.lexical_member_type(name);
                        let key = lexical.as_ref().map_or(name, |key| key.as_str());
                        if self.types.is_role(key) {
                            return true;
                        }
                        if (lexical.is_some() || self.has_type_direct(name))
                            && self.is_non_parametric_type(key)
                        {
                            let _ = refused.set(Symbol::intern(name));
                        }
                        false
                    },
                },
            )
            .to_value();
            if let Some(name) = refused.into_inner() {
                let mut error = super::runtime_class_query::not_parametric_error(name);
                error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
                return Err(error);
            }
            Ok(annotated)
        });
        if let Ok(tree) = &result {
            crate::rakuast_model::declared_ahead::record_unit_layout(tree);
        }
        result
    }


    /// `Str.AST($slang)`: parse `source` under the localized surface syntax of
    /// the `L10N::<$slang>` distribution.
    ///
    /// Lives on the interpreter, like `EVAL`, because the sub-parse resolves a
    /// module: the parser's search-path list is only populated around a parse,
    /// so this installs this interpreter's paths for the duration exactly as
    /// `run_program` / `require` do. An undefined `$slang` (rakudo's `Mu
    /// $slang?` default) is the plain, unlocalized parse.
    pub(crate) fn str_ast_with_slang(
        &mut self,
        source: &str,
        slang: &Value,
    ) -> Result<Value, RuntimeError> {
        let slang = crate::runtime::types::value_is_defined(slang).then(|| slang.to_string_value());
        self.set_parser_lib_paths_for_parse();
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        let scope = crate::rakuast::frontend::str_ast_scope(
            self.str_ast_caller_terms(),
            self.str_ast_caller_trait_types(),
        );
        // A unit of its own, as for a plain `.AST`.
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter(source);
        crate::unit_source_text::mark_ast_source_unit();
        let parsing = crate::unit_source_text::UnitParseGuard::enter(false);
        let experimental = crate::runtime::experimental_pragma::traits_enabled(self.executing_source_file_sym());
        let result = self.parse_ast_unit_with_loader(|| {
            crate::runtime::compile_time_use::parsing_for_ast(|| {
                crate::parser::set_eval_experimental(experimental);
                crate::rakuast::str_dot_ast_with_slang(
                    &scope,
                    source,
                    slang.as_deref(),
                    &str_ast_unit_check,
                )
            })
        });
        drop(parsing);
        crate::parser::clear_parser_lib_paths();
        let warnings = crate::parser::take_parse_warnings();
        let result = result.and_then(|tree| {
            let tree = tree.to_value();
            self.check_str_ast_names(&tree)?;
            self.emit_parse_warnings(warnings);
            self.run_str_ast_check_phase(tree)
        });
        if let Ok(tree) = &result {
            crate::rakuast_model::declared_ahead::record_unit_layout(tree);
        }
        result
    }

    /// The type names the scope running `.AST` declares, for the `is NAME`
    /// traits of the declarations in its source. Unlike the caller *terms*, an
    /// environment entry only counts when the package it holds is the one its
    /// key names (`my class P`), not a variable that happens to hold a type
    /// object (`my $rw`, whose slot is the type object `Any`).
    // Cost: O(r + e + m + x*d), as [`Interpreter::eval_caller_type_names`].
    fn str_ast_caller_trait_types(&self) -> Vec<String> {
        let held_by_variable: std::collections::HashSet<String> = self
            .env
            .iter()
            .filter_map(|(key, value)| {
                let ValueView::Package(held) = value.view() else {
                    return None;
                };
                let key = key.resolve();
                let base = key.split('\u{0}').next().unwrap_or(&key);
                let held = held.resolve();
                (held.split('\u{0}').next().unwrap_or(&held) != base).then(|| base.to_string())
            })
            .collect();
        let mut types = self.eval_caller_type_names();
        types.retain(|name| !held_by_variable.contains(name));
        types
    }

    /// The names the scope running `.AST` declares, for the conversion of its
    /// source. Rakudo resolves the source's bare names against that scope and
    /// renders each as a `Term::Name` -- a class the caller declares too
    /// (measured on rakudo 2026.09); only the source's own and the setting's
    /// types are `Type::Simple`.
    // Cost: O(e + t), e = visible env entries scanned for constant markers,
    // t = registered user types and enum values.
    fn str_ast_caller_terms(&self) -> Vec<String> {
        let mut terms = self.eval_caller_type_names();
        terms.extend(self.eval_caller_enum_value_names());
        terms
    }
}

/// Whether a block of the unit `use`s a module. What it imports is lexical to
/// the block and gone when the parse ends, so the names of such a unit are not
/// judged (an `EVAL` runs the `use` first and reads what it bound).
#[derive(Default)]
struct NestedUse {
    found: bool,
    /// How many statement lists below the unit's own the walk is in.
    depth: usize,
}

impl<'ast> crate::ast_visit::Visit<'ast> for NestedUse {
    fn visit_stmts(&mut self, body: &'ast [crate::ast::Stmt]) {
        self.depth += 1;
        crate::ast_visit::walk_stmts(self, body);
        self.depth -= 1;
    }

    fn visit_stmt(&mut self, stmt: &'ast crate::ast::Stmt) {
        if let crate::ast::Stmt::Use { module, .. } = stmt {
            self.found |= self.depth > 0
                && !crate::runtime::undeclared_routines::module_imports_no_names(module);
        }
        if !self.found {
            crate::ast_visit::walk_stmt(self, stmt);
        }
    }
}

/// What `Str.AST` checks on the parsed unit beyond the frontend's own
/// checks: a term used before its declaration (ADR-15760 Amendment 1, 1c).
/// Nothing here knows what a loaded module brings in, so a unit with one is not
/// judged.
fn str_ast_unit_check(
    stmts: &[crate::ast::Stmt],
) -> Result<(), crate::ast::parse_failure::ParseFailure> {
    crate::runtime::undeclared_routines::check_terms_in_source_order(stmts, |_, _| true)
        .map_err(Into::into)
}

impl Interpreter {
    /// The CHECK-time errors an `EVAL` of the source of `tree` reports (an
    /// undeclared routine, variable or type), which `Str.AST` reports too,
    /// judged against the scope it is called in. A tree that does not lower is
    /// not judged.
    // Cost: O(n * l), n = nodes of the tree, l = cost of one registry/env lookup.
    fn check_str_ast_names(&mut self, tree: &Value) -> Result<(), RuntimeError> {
        let ValueView::RakuAst(list) = tree.view() else {
            return Ok(());
        };
        // The checks ask about any name: register what was deferred, as an
        // `EVAL` does.
        self.materialize_all_pending();
        // Lowering reads the unit's own `use v6.x`; the caller's revision is
        // what stays in force.
        let caller_version = crate::parser::current_language_version();
        let names = crate::rakuast::frontend::lower_scope(&self.collect_operator_sub_names());
        let checked = match crate::rakuast::lower(&names, list) {
            Ok(stmts) => {
                let mut nested = NestedUse::default();
                crate::ast_visit::walk_stmts(&mut nested, &stmts);
                let imports_unseen = nested.found
                    || crate::runtime::undeclared_routines::imports_follow_use_lib(&stmts)
                        || crate::unit_source_file::recompiling_unit_declaration();
                let judged = self.types.with_unit_preludes(&stmts);
                self.check_eval_all(&judged, imports_unseen).and_then(|()| {
                    if imports_unseen {
                        return Ok(());
                    }
                    self.check_eval_unknown_traits(&judged)
                })
            }
            Err(_) => Ok(()),
        };
        crate::parser::set_current_language_version(&caller_version);
        checked
    }
}
