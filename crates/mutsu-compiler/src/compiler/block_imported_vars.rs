//! A block-scoped `use` declares the variables it imports in the block
//! (ADR-8751 stage 1).
//!
//! Rakudo installs an imported `$x` in the lexical pad of the block that
//! holds the `use`: it hides an outer `$x` there, a closure taken in the block
//! keeps it, and a routine written outside the block never sees it. An
//! exported variable is always `our`-scoped, so the import is a binding of
//! the module's package variable: the compiler compiles `use M` as if the
//! block went on with `my $x := $M::x;`, for each variable the parse-time
//! scan found the `use` importing (`parser::scanned_exported_vars`). The
//! binding's source is the module's own container (`OpCode::GetImportedVar`),
//! not a by-name read of `$M::x`. The run-time import writes no env alias for
//! such a variable (`runtime::lexical_imports::BLOCK_VARS_MARK`).
//!
//! A `sub EXPORT` hook's export set is known only once the hook has run. The
//! names it spells as literal pair keys (`'$x' => ...`, `'vrai' => ...`) are
//! declared the same way, bound to the value the hook returned for the key:
//! the import stores it in the `use`'s lexical import set instead of an env
//! alias, and the binding reads it from there (`OpCode::GetHookExport`).
//! Whatever else a hook or an export stash under a computed key exports
//! keeps the run-time import.

use super::*;
use crate::rakuast::body_imports::variable_binding;

/// The sigil-less names of one frame, as they were before a package body.
pub(super) struct ImportedTerms {
    sigilless: std::collections::HashSet<String>,
    own: std::collections::HashSet<String>,
    body: std::collections::HashSet<String>,
}

impl Compiler {
    /// Declare in the enclosing block each variable the `use` of `module`
    /// with `tags` imports, bound to the module's package variable. Called
    /// right after the `UseModule` of a `use` below the unit's top level, so
    /// the package variable exists when the binding reads it.
    // Cost: O(v), v = the module's exported variables.
    pub(super) fn bind_block_imported_vars(
        &mut self,
        module: &str,
        tags: &[String],
        set_id: Symbol,
        set_idx: u32,
    ) {
        let module_idx = self.code.add_constant(Value::str(module.to_string()));
        // The set id lists what the block declares (a module unit leaves its
        // own names out, `module_unit_sets`).
        let text = set_id.resolve();
        let listed: Vec<&str> = text
            .split_once(crate::lexical_import_marks::BLOCK_VARS_MARK)
            .map(|(_, rest)| rest.split('\u{1}').next().unwrap_or_default())
            .unwrap_or_default()
            .split(',')
            .collect();
        for (key, source, hook, stmt) in Self::block_imported_var_bindings(module, tags) {
            if !listed.contains(&key.as_str()) {
                continue;
            }
            if let Some(term) = key.strip_prefix('\\') {
                self.imported_terms.insert(term.to_string());
            } else if !key.starts_with(['$', '@', '%', '&']) {
                self.imported_terms.insert(key.clone());
            }
            let name_idx = self
                .code
                .add_constant(Value::str(if hook { key } else { source }));
            self.imported_var_source = Some(if hook {
                ImportedVarSource::Hook { set_idx, name_idx }
            } else {
                ImportedVarSource::Module {
                    module_idx,
                    name_idx,
                }
            });
            self.compile_stmt(&stmt);
            self.imported_var_source = None;
        }
    }

    /// Whether `stmt` is a `use` that declares variables in the block that
    /// holds it ([`Self::bind_block_imported_vars`]).
    // Cost: as `block_lexical_use_set_id`.
    pub(super) fn use_declares_variables(stmt: &Stmt) -> bool {
        matches!(stmt, Stmt::Use { .. })
            && Self::block_lexical_use_set_id(stmt).is_some_and(|id| {
                id.as_str()
                    .contains(crate::lexical_import_marks::BLOCK_VARS_MARK)
            })
    }

    /// The sigil-less names of the code around a package body that is compiled
    /// inline, to give back to [`Self::leave_body_imported_terms`].
    // Cost: O(t), t = sigil-less names and imported terms of this frame.
    pub(super) fn imported_terms_around_body(&self) -> ImportedTerms {
        ImportedTerms {
            sigilless: self.sigilless_locals.clone(),
            own: self.imported_terms.clone(),
            body: self.body_imported_terms.clone(),
        }
    }

    /// End the package body `body`: what it declared, and what its own `use`s
    /// imported, is no term after it. The name may be a type there (`AT[Int]`).
    /// A term it exports stays one: an `import` of the package brings it back.
    // Cost: O(t + b), t = sigil-less names and imported terms of this frame,
    // b = statements of the body.
    pub(super) fn leave_body_imported_terms(&mut self, around: ImportedTerms, body: &[Stmt]) {
        let exported = body.iter().filter_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                is_export: true,
                ..
            } => self.sigilless_locals.get(name).cloned(),
            _ => None,
        });
        let mut sigilless = around.sigilless;
        sigilless.extend(exported);
        self.sigilless_locals = sigilless;
        self.imported_terms = around.own;
        self.body_imported_terms = around.body;
    }

    /// Enter a class or role body: the sigil-less constants its own `use`s
    /// bind are imported terms of its methods (`Pointer[uint8]` of one
    /// parameterizes the type), also where this frame has a sigil-less variable
    /// of the name. Returns the frame's own terms when there are any.
    // Cost: O(n), n = statements of `body`; plus a copy of the terms when it
    // imports one.
    pub(super) fn enter_type_body_imported_terms(
        &mut self,
        body: &[Stmt],
    ) -> Option<std::collections::HashSet<String>> {
        let mut saved = None;
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl { name, marks, .. } = stmt
                && marks.sigilless_decl
                && marks.imported_from.is_some()
            {
                saved.get_or_insert_with(|| self.imported_terms.clone());
                let bare = name.strip_prefix('\\').unwrap_or(name);
                self.imported_terms.insert(bare.to_string());
            }
        }
        saved
    }

    /// The binding declarations a `use` of `module` with `tags` adds to the
    /// scope holding it, by the parse-time scan: what an `EVAL`'s lexical
    /// cleanup counts among the snippet's own lexicals.
    // Cost: O(v), v = the module's exported variables.
    pub fn imported_var_decls(module: &str, tags: &[String]) -> Vec<Stmt> {
        Self::scanned_block_imported_var_bindings(module, tags)
            .into_iter()
            .map(|(.., stmt)| stmt)
            .collect()
    }

    /// The suffix of a lexical import set id that names the variables the
    /// block declares for the `use` of `module` with `tags`
    /// (`runtime::lexical_imports::BLOCK_VARS_MARK`); empty when there are
    /// none.
    // Cost: O(v), v = the module's exported variables.
    pub(super) fn block_imported_vars_id_suffix(module: &str, tags: &[String]) -> String {
        let names: Vec<String> = Self::block_imported_var_bindings(module, tags)
            .into_iter()
            .map(|(key, ..)| key)
            .collect();
        if names.is_empty() {
            return String::new();
        }
        format!(
            "{}{}",
            crate::lexical_import_marks::BLOCK_VARS_MARK,
            names.join(",")
        )
    }

    /// The key the binding is stored under, the name the module exports it
    /// by, whether a `sub EXPORT` hook returns it, and the binding
    /// declaration of each variable the `use` of `module` with `tags`
    /// imports, by the parse-time scan of the module.
    // Cost: O(v), v = the module's exported variables.
    #[allow(clippy::type_complexity)]
    fn block_imported_var_bindings(
        module: &str,
        tags: &[String],
    ) -> Vec<(String, String, bool, Stmt)> {
        super::compile_inputs::note_block_imported_vars(module, tags);
        Self::scanned_block_imported_var_bindings(module, tags)
    }

    /// What [`Self::block_imported_var_bindings`] answers, as one string a
    /// cached compile is validated against (`compile_inputs`).
    // Cost: O(v), v = the module's exported variables.
    pub fn block_imported_vars_fingerprint(module: &str, tags: &[String]) -> String {
        Self::scanned_block_imported_var_bindings(module, tags)
            .iter()
            .map(|(key, source, hook, _)| format!("{key}={source}{}", if *hook { "!" } else { "" }))
            .chain(
                crate::parser::scanned_hook_native_named_types(module)
                    .iter()
                    .flat_map(|types| types.iter().cloned()),
            )
            .collect::<Vec<_>>()
            .join(",")
    }

    // Cost: O(v), v = the module's exported variables.
    #[allow(clippy::type_complexity)]
    fn scanned_block_imported_var_bindings(
        module: &str,
        tags: &[String],
    ) -> Vec<(String, String, bool, Stmt)> {
        let mut bindings: Vec<(String, String, bool, Stmt)> =
            crate::parser::scanned_exported_vars(module)
                .iter()
                .flat_map(|vars| vars.iter())
                .filter(|var| var.imported_by(tags))
                .filter_map(|var| {
                    let key = var.export_key();
                    Some((key.clone(), key, var.hook, variable_binding(var, None)?))
                })
                .collect();
        // An exported type is a term of the block too (`my \Foo := M::Foo`),
        // whose value is the module's type object; its type positions in the
        // block were qualified at parse time (`parser::type_qualify`).
        for ty in crate::parser::scanned_exported_types(module)
            .iter()
            .flat_map(|types| types.iter())
            .filter(|ty| ty.imported_by(tags))
        {
            // A type a module declares outside any package is a `GLOBAL`
            // one; its binding's source is the type itself
            // (`exec_get_imported_var_op`).
            let package = ty
                .qualified
                .rsplit_once("::")
                .map_or(module, |(package, _)| package);
            let term = crate::parser::ExportedVar {
                name: ty.name.clone(),
                package: package.to_string(),
                tags: ty.tags.clone(),
                term: true,
                hook: false,
            };
            // Keyed by the term key the binding is stored under.
            let key = crate::term_names::term_key(&ty.name);
            if bindings.iter().any(|(k, ..)| *k == ty.name) {
                continue;
            }
            if let Some(stmt) = variable_binding(&term, None) {
                bindings.push((key, ty.name.clone(), false, stmt));
            }
        }
        bindings
    }

    /// The native types' names (`int8`) the `use` of `module` with `tags`
    /// binds to types of the module's own: a declaration of the scope means
    /// the imported type by the name, not the native one (#24726).
    // Cost: O(v), v = the module's exported variables and types.
    pub(super) fn imported_native_type_names(module: &str, tags: &[String]) -> Vec<String> {
        let names: Vec<String> = Self::scanned_block_imported_var_bindings(module, tags)
            .into_iter()
            .map(|(key, ..)| match crate::term_names::term_spelling(&key) {
                Some(spelled) => spelled.to_string(),
                None => key,
            })
            .chain(
                crate::parser::scanned_hook_native_named_types(module)
                    .iter()
                    .flat_map(|types| types.iter().cloned()),
            )
            .filter(|name| crate::native_types::is_core_native_type_name(name))
            .collect();
        if !names.is_empty() {
            super::compile_inputs::note_block_imported_vars(module, tags);
        }
        names
    }
}

/// Where the bind source of a block's import declaration comes from
/// (`Compiler::bind_block_imported_vars`).
#[derive(Clone, Copy)]
pub(super) enum ImportedVarSource {
    /// The module's package variable (`OpCode::GetImportedVar`).
    Module { module_idx: u32, name_idx: u32 },
    /// The value a `sub EXPORT` hook returned for the key, which the import
    /// stored in the lexical import set (`OpCode::GetHookExport`).
    Hook { set_idx: u32, name_idx: u32 },
}

/// Marks the id of the hook-value set a block's `require M <...>` fills
/// (`Compiler::compile_block_require`), which no `use`'s set id spells.
pub const REQUIRE_SET_MARK: &str = "\u{1}require:";

impl Compiler {
    /// The literal import list of a statement-level `require M <&f $x T>`.
    /// The module may be computed (`require ::($name) <&f>`, a path): only
    /// the list decides which names the statement binds.
    // Cost: O(s), s = listed symbols.
    pub fn static_require_import(expr: &Expr) -> Option<Vec<String>> {
        let Expr::Call { name, args, .. } = expr else {
            return None;
        };
        if name.resolve() != "require" {
            return None;
        }
        let [_module, rest @ ..] = args.as_slice() else {
            return None;
        };
        // `<&f>` is one string literal, `<&f $x>` a list of them.
        let literal_str = |item: &Expr| match item {
            Expr::Literal(v) => match v.view() {
                crate::ast::LitView::Str(s) => Some(s.to_string()),
                _ => None,
            },
            _ => None,
        };
        let mut symbols = Vec::new();
        for arg in rest {
            match arg {
                Expr::ArrayLiteral(items) => {
                    for item in items {
                        symbols.push(literal_str(item)?);
                    }
                }
                // The parser's own `__mutsu_require_*` adverbs.
                Expr::Binary {
                    left,
                    op: crate::token_kind::TokenKind::FatArrow,
                    ..
                } if literal_str(left).is_some_and(|k| k.starts_with("__mutsu_require")) => {}
                other => symbols.push(literal_str(other)?),
            }
        }
        (!symbols.is_empty()).then_some(symbols)
    }

    /// A `require M <&f $x T>` below the unit's top level (ADR-8751, #14140):
    /// the symbols it imports are bindings of the enclosing scope, as a
    /// block-scoped `use`'s are. The call stores the value of each listed
    /// symbol in a hook-value set (the `__mutsu_require_set` argument), and
    /// the block goes on with `my &f := ...; my $x := ...; my \T := ...`
    /// bound to those values (`OpCode::GetHookExport`), so a closure taken in
    /// the block keeps them after the block's import scope rolled back the
    /// run-time aliases.
    // Cost: O(s), s = listed symbols.
    pub(super) fn compile_block_require(&mut self, expr: &Expr, symbols: &[String]) {
        let Some((call, set_idx)) = self.block_require_call(expr, symbols) else {
            return;
        };
        let Expr::Call { name, .. } = &call else {
            return;
        };
        let name = *name;
        self.with_stmt_root(|c| c.compile_condition_expr(&call));
        self.emit_sink_pop_call(name);
        self.emit_require_bindings(symbols, set_idx);
    }

    /// `expr` with the `__mutsu_require_set` argument that makes the call
    /// store the listed symbols' values in a hook-value set, and the set's
    /// constant index for [`Self::emit_require_bindings`].
    // Cost: O(a + s), a = the call's arguments, s = listed symbols.
    fn block_require_call(&mut self, expr: &Expr, symbols: &[String]) -> Option<(Expr, u32)> {
        // The bindings read the set right after the call, so statements
        // listing the same names may share it.
        let set_id = format!("{REQUIRE_SET_MARK}{}", symbols.join(","));
        let set_idx = self.code.add_constant(Value::str(set_id.clone()));
        let Expr::Call { name, args, listop } = expr else {
            return None;
        };
        let mut args = args.clone();
        args.push(Expr::Literal(crate::ast::Literal::pair(
            "__mutsu_require_set".to_string(),
            crate::ast::Literal::str(set_id),
        )));
        Some((
            Expr::Call {
                name: *name,
                args,
                listop: *listop,
            },
            set_idx,
        ))
    }

    /// `my &f := ...; my $x := ...; my \T := ...` for each listed symbol,
    /// bound to the value the `require` stored in the hook-value set
    /// `set_idx` (`OpCode::GetHookExport`).
    // Cost: O(s), s = listed symbols.
    fn emit_require_bindings(&mut self, symbols: &[String], set_idx: u32) {
        for symbol in symbols {
            if Self::is_required_operator(symbol) {
                continue;
            }
            let Some(stmt) = Self::required_symbol_binding(symbol) else {
                continue;
            };
            let name_idx = self.code.add_constant(Value::str(symbol.clone()));
            self.imported_var_source = Some(ImportedVarSource::Hook { set_idx, name_idx });
            self.compile_stmt(&stmt);
            self.imported_var_source = None;
        }
    }

    /// Whether the listed `require` symbol is an operator routine
    /// (`&infix:<->`). Its candidates are installed for operator dispatch at
    /// run time, as a top-level `require`'s are, instead of being bound as a
    /// lexical: a module's `multi infix:<->(Telemetry, Telemetry)` adds
    /// candidates to the operator, and a lexical holding only the module's
    /// candidates would hide the core ones (`3 - 1` died after
    /// `try require ::('Telemetry') <&infix:<->>`, #22166).
    // TODO: a block-scoped `require`'s operator candidates stay installed
    // after the block; raku drops them with the block's lexical scope.
    // Cost: O(1).
    pub fn is_required_operator(symbol: &str) -> bool {
        symbol
            .strip_prefix('&')
            .is_some_and(Self::is_operator_routine_name)
    }

    /// Whether the routine name `name` (no sigil) is an operator's.
    pub fn is_operator_routine_name(name: &str) -> bool {
        [
            "infix:",
            "prefix:",
            "postfix:",
            "circumfix:",
            "postcircumfix:",
        ]
        .iter()
        .any(|category| name.starts_with(category))
    }

    /// The statement form `try require M <&f>` (also inside an expression,
    /// `(try require M <&f>) === Nil`): `try` takes a statement, not a block,
    /// so the symbols it imports are bindings of the scope the `try` is in,
    /// not of the `try` region. The call runs inside the region (a missing
    /// module is trapped); the bindings follow it (#22150).
    ///
    /// Returns false, compiling nothing, for any other `try`.
    // Cost: O(a + s), as `compile_block_require`.
    pub(super) fn compile_try_statement_require(
        &mut self,
        body: &[Stmt],
        catch: &Option<Vec<Stmt>>,
    ) -> bool {
        let [Stmt::Expr(expr)] = body else {
            return false;
        };
        if catch.is_some() || Self::require_has_set(expr) {
            return false;
        }
        let Some(symbols) = Self::static_require_import(expr) else {
            return false;
        };
        let Some((call, set_idx)) = self.block_require_call(expr, &symbols) else {
            return false;
        };
        self.compile_try(&[Stmt::Expr(call)], catch);
        self.emit_require_bindings(&symbols, set_idx);
        true
    }

    /// Whether the `require` call `expr` already carries its hook-value set
    /// argument ([`Self::block_require_call`] added it).
    // Cost: O(a), a = the call's arguments.
    pub(super) fn require_has_set(expr: &Expr) -> bool {
        let Expr::Call { args, .. } = expr else {
            return false;
        };
        args.iter().any(|arg| match arg {
            Expr::Literal(v) => {
                matches!(v.view(), crate::ast::LitView::Pair("__mutsu_require_set"))
            }
            _ => false,
        })
    }

    /// The binding declaration of the `require`d symbol `symbol` (`&f`,
    /// `$x`, `@a`, `%h`, or a bare type or term name), expanded as the parser
    /// expands a binding declaration. Its right-hand side only selects the
    /// bind shape: the value comes from `GetHookExport`.
    // Cost: O(|symbol|).
    fn required_symbol_binding(symbol: &str) -> Option<Stmt> {
        let (sigil, bare) = match symbol.chars().next()? {
            sigil @ ('$' | '@' | '%' | '&') => (Some(sigil), &symbol[1..]),
            _ => (None, symbol),
        };
        if bare.is_empty()
            || !bare.starts_with(|c: char| c.is_alphabetic() || c == '_')
            || crate::qualified::is_qualified_str(bare)
        {
            return None;
        }
        // Only the declaration's shape is read: its name in declaration
        // spelling (a scalar without the sigil) and whether it is a term.
        let var = crate::parser::ExportedVar {
            name: if sigil == Some('$') {
                bare.to_string()
            } else {
                symbol.to_string()
            },
            package: "GLOBAL".to_string(),
            tags: Vec::new(),
            term: sigil.is_none(),
            hook: true,
        };
        if sigil == Some('&') {
            let decl = Stmt::VarDecl {
                marks: Default::default(),
                anonymous: false,
                name: symbol.to_string(),
                expr: Expr::CodeVar(bare.to_string()),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                export_tags: Vec::new(),
                custom_traits: Vec::new(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: None,
            };
            return Some(crate::ast::var_marks::bound_decl_group(decl));
        }
        variable_binding(&var, None)
    }
}
