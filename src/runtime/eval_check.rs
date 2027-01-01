use super::eval_type_scans::{
    CaptureInheritance, Captures, DeclaredTypes, SubParamTypes, Trusts, TypeArgs, TypeDecls, UndeclaredTypeUse,
    UseLibDirs, scan,
};
use super::*;
use crate::ast::{PhaserKind, Stmt};

/// Type names a `use`d module declares, harvested straight from its source text.
///
/// The parameter-type pre-pass runs *before* the mainline executes, so a `use`
/// has not loaded anything yet and a class the module exports is invisible to
/// the runtime registry — `use URI; sub f(URI $u)` was rejected as an invalid
/// typename. Fully parsing every used module here would duplicate the load the
/// mainline is about to do, so this scans the source for declaration keywords
/// instead. Over-collecting is harmless (the set only ever *widens* what the
/// check accepts, and a genuine typo still will not appear in any module's
/// source); under-collecting just restores the old behaviour.
///
/// Returns whether the module computes its import set in a `sub EXPORT` hook:
/// what a `use` of it imports is decided by running the hook with the `use`'s
/// arguments, which no source scan can predict (#11062).
// Cost: O(m), m = size of the module's source.
fn collect_use_declared_type_names(
    interp: &Interpreter,
    module: &str,
    extra_dirs: &[String],
    exported_only: bool,
    out: &mut HashSet<String>,
) -> bool {
    // `use Foo:auth<zef:x>` carries its dist selectors appended to the module
    // name; the file lookup wants the bare name (Timezones::ZoneInfo's tests
    // `use Timezones::ZoneInfo::Time:auth<zef:guifa>` and then type a
    // parameter with the exported `Time` class).
    let (module, _) = Interpreter::split_dist_selectors(module);
    // The types its `sub EXPORT` hook hands out under literal keys
    // (`'MyAlias' => Int`), which no declarator below names.
    if let Some(keys) = crate::parser::scanned_hook_type_keys(module) {
        out.extend(keys.iter().cloned());
    }
    if let Some(keys) = crate::parser::scanned_hook_reexport_type_keys(module) {
        out.extend(keys.iter().cloned());
    }
    let path = module_source_in_dirs(module, extra_dirs)
        .or_else(|| interp.resolve_module_path(module).map(|(p, _)| p));
    let Some(path) = path else {
        return false;
    };
    let Ok(source) = std::fs::read_to_string(&path) else {
        return false;
    };
    const DECLARATORS: [&str; 5] = ["class", "role", "grammar", "enum", "subset"];
    let bytes: Vec<char> = source.chars().collect();
    let is_ident = |c: char| c.is_alphanumeric() || c == '_' || c == '-';
    let mut i = 0usize;
    while i < bytes.len() {
        // Every declarator starts with one of these; reject other positions on
        // one comparison before the (Unicode) identifier-boundary test.
        if !matches!(bytes[i], 'c' | 'r' | 'g' | 'e' | 's') || (i > 0 && is_ident(bytes[i - 1])) {
            i += 1;
            continue;
        }
        let Some(kw) = DECLARATORS.iter().find(|kw| {
            chars_start_with(&bytes[i..], kw) && !is_ident(*bytes.get(i + kw.len()).unwrap_or(&' '))
        }) else {
            i += 1;
            continue;
        };
        let mut j = i + kw.len();
        while j < bytes.len() && (bytes[j] == ' ' || bytes[j] == '\t') {
            j += 1;
        }
        let start = j;
        while j < bytes.len() && (is_ident(bytes[j]) || bytes[j] == ':') {
            j += 1;
        }
        if j > start {
            let name: String = bytes[start..j].iter().collect();
            // A module the EVAL's pre-run already loaded imported what it
            // exports and no more: a declaration without `is export` stays
            // unknown to the unit.
            let exported = !exported_only || {
                let mut k = j;
                while k < bytes.len() && !matches!(bytes[k], '{' | ';') {
                    k += 1;
                }
                let traits: String = bytes[j..k].iter().collect();
                traits.contains("is export")
            };
            if exported && name.starts_with(|c: char| c.is_ascii_uppercase()) {
                // `role A::Greeter is export` is imported as `Greeter`.
                let short = crate::qualified::last_segment(crate::symbol::Symbol::intern(&name));
                if short.as_str() != name && !short.as_str().is_empty() {
                    out.insert(short.as_str().to_string());
                }
                out.insert(name);
            }
        }
        i = (i + kw.len()).max(j);
    }
    collect_source_constant_names(&bytes, out);
    // Its enum values and value terms, which the parse that read the unit's
    // `use` already scanned (`use M :Tag; C`); like a `constant`, each is
    // usable as a term and as a value constraint.
    if let Some(terms) = crate::parser::scanned_module_value_terms(&path) {
        out.extend(terms);
    }
    crate::parser::source_declares_export_hook(&source)
}

/// Whether `module`'s source (found through the unit's `use lib` paths
/// `extra_dirs` too) declares a `sub EXPORT` hook, whose run decides part of
/// what a `use` of it imports. A module whose source is not found counts as
/// one: nothing is known about its import set.
// Cost: O(m), m = size of the module's source.
fn module_source_declares_export_hook(
    interp: &Interpreter,
    module: &str,
    extra_dirs: &[String],
) -> bool {
    let (module, _) = Interpreter::split_dist_selectors(module);
    module_source_in_dirs(module, extra_dirs)
        .or_else(|| interp.resolve_module_path(module).map(|(p, _)| p))
        .and_then(|path| std::fs::read_to_string(path).ok())
        .is_none_or(|source| crate::parser::source_declares_export_hook(&source))
}

/// Whether `chars` begins with the ASCII keyword `kw`, compared in place: the
/// declarator scan above tries five keywords at every source position, so it
/// must not build a `String` per position to ask.
// Cost: O(k), k = keyword length.
fn chars_start_with(chars: &[char], kw: &str) -> bool {
    kw.len() <= chars.len() && kw.bytes().zip(chars).all(|(b, &c)| c == char::from(b))
}

/// Record the `constant NAME = ...;` names a used module's source declares.
///
/// A `constant` bound to a bare type name aliases that type and is usable
/// wherever a type name is — `Gnome::N`'s `constant \GType is export = uint64`,
/// named by `sub g_value_init(N-GValue $value, GType $g_type)`. A `constant`
/// bound to a *value* (`constant G = Point.new(...)`) is usable there too, as a
/// value constraint (`multi f(G)`) — the same line the in-unit collector draws
/// for a `Stmt::VarDecl` constant — so every name is recorded.
///
/// This cannot ride the declarator loop above: the name may be spelled
/// sigillessly (`\GType`) with traits (`is export`) in between, and only a
/// `constant NAME ... =` declaration (not a stray `constant` word) counts.
fn collect_source_constant_names(bytes: &[char], out: &mut HashSet<String>) {
    let is_ident = |c: char| c.is_alphanumeric() || c == '_' || c == '-';
    let mut i = 0usize;
    while i < bytes.len() {
        if bytes[i] != 'c'
            || (i > 0 && is_ident(bytes[i - 1]))
            || !bytes[i..].starts_with(&['c', 'o', 'n', 's', 't', 'a', 'n', 't'])
            || bytes.get(i + 8).is_some_and(|c| is_ident(*c))
        {
            i += 1;
            continue;
        }
        let mut j = i + 8;
        while bytes.get(j).is_some_and(|c| c.is_whitespace()) {
            j += 1;
        }
        // A sigilless `constant \GType` names the same thing as `constant GType`.
        if bytes.get(j) == Some(&'\\') {
            j += 1;
        }
        let start = j;
        while bytes.get(j).is_some_and(|c| is_ident(*c)) {
            j += 1;
        }
        let name: String = bytes[start..j].iter().collect();
        // Everything between the name and `=` is traits (`is export`); stop at
        // the end of the statement so a runaway scan cannot pair a `constant`
        // with a later statement's `=`.
        while bytes
            .get(j)
            .is_some_and(|c| !matches!(c, '=' | ';' | '\n' | '{'))
        {
            j += 1;
        }
        if bytes.get(j) != Some(&'=') || bytes.get(j + 1) == Some(&'=') {
            i = (i + 8).max(j);
            continue;
        }
        if !name.is_empty() {
            out.insert(name);
        }
        i = (i + 8).max(j);
    }
}

/// Locate `module`'s source under one of `dirs` (or its `lib/` subdirectory).
/// Covers the `use lib '...'` paths, which the runtime has not registered yet
/// when this compile-time pre-pass runs.
fn module_source_in_dirs(module: &str, dirs: &[String]) -> Option<std::path::PathBuf> {
    let base = module.replace("::", "/");
    for dir in dirs {
        for ext in [".rakumod", ".pm6", ".pm"] {
            let name = format!("{}{}", base, ext);
            let root = std::path::Path::new(dir);
            for candidate in [root.join(&name), root.join("lib").join(&name)] {
                if candidate.is_file() {
                    return Some(candidate);
                }
            }
        }
    }
    None
}

impl Interpreter {
    /// Reject inheriting from a type capture in scope
    /// (`-> ::T { class C is T {} }`) and a `+$v` parameter at compile time,
    /// like rakudo.
    // Cost: O(n * k), n = size of the unit's AST, k = type captures in scope.
    pub(crate) fn check_type_capture_inheritance(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        match scan(CaptureInheritance::default(), stmts).error {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    /// Whether `module` computes its import set in a `sub EXPORT` hook (#13441).
    // Cost: O(m), m = size of the module's source.
    pub(super) fn module_imports_through_export_hook(&self, module: &str) -> bool {
        let file = self.env.get("?FILE").map(|v| v.to_string_value());
        let lib_dirs = scan(
            UseLibDirs {
                file: file.as_deref(),
                program: self.io.program_path.as_deref(),
                out: Vec::new(),
            },
            &[],
        )
        .out;
        collect_use_declared_type_names(self, module, &lib_dirs, false, &mut HashSet::new())
    }

    /// Every type name this unit declares, plus those its `use`d modules
    /// declare (found through the unit's own `use lib` paths too).
    // Cost: O(n + m), n = size of the unit's AST, m = size of the used
    // modules' sources.
    pub(super) fn eval_declared_types(&self, stmts: &[Stmt]) -> DeclaredTypes {
        let file = self.env.get("?FILE").map(|v| v.to_string_value());
        let lib_dirs = scan(
            UseLibDirs {
                file: file.as_deref(),
                program: self.io.program_path.as_deref(),
                out: Vec::new(),
            },
            stmts,
        )
        .out;
        let harvest = |module: &str, tags: Option<&[String]>, out: &mut HashSet<String>| {
            // A module that is already loaded (at parse time, or by the
            // EVAL's pre-run) answers what a `use` of it imports: its export
            // stashes under the `use`'s tags, including symbols code bound
            // into them and excluding declarations it does not export. A
            // `sub EXPORT` hook computes the rest of its import set, which
            // only its own run knows, so a hook module keeps the source scan.
            if let Some(tags) = tags
                && !module_source_declares_export_hook(self, module, &lib_dirs)
                && let Some(names) = self.loaded_module_export_terms(module, tags)
            {
                out.extend(names);
                return false;
            }
            // A `sub EXPORT` hook module the EVAL's pre-run already ran: its
            // import set is the maps the hook returned plus its stashes, read
            // from the run rather than predicted from the source (#13441).
            let preran = self.module.eval_prerun_modules.contains(module);
            if preran
                && let Some(names) =
                    self.preran_hook_import_names(module, tags.unwrap_or_default())
            {
                out.extend(names);
                return false;
            }
            // A `need` imports nothing: once its module is loaded, the
            // qualified names it declares are in the registry, where the
            // checks look them up.
            if tags.is_none() && self.module.is_module_loaded(Self::split_dist_selectors(module).0) {
                return false;
            }
            // TODO: a module not loaded before the check (a plain `use` or a
            // `need` past a BEGIN or a `use lib`, a `use` with arguments, a
            // mainline `use` the parse kept in the prologue) is
            // still predicted from its source; #13441 retires this once every
            // `use` runs ahead.
            // A module the EVAL's pre-run already loaded binds its exports in
            // an import region the registry's short-name lookup does not read
            // (`use NativeCall; sub f(Pointer $p)`), so the exported
            // declarations of its source count, and only those.
            // Its hook, if any, already ran: the import set is known.
            collect_use_declared_type_names(self, module, &lib_dirs, preran, out) && !preran
        };
        scan(
            TypeDecls {
                harvest: Some(&harvest),
                out: DeclaredTypes::default(),
            },
            stmts,
        )
        .out
    }

    /// Reject sub parameter types that name a type unknown to this compilation
    /// unit (e.g. `sub yoink(Junctoin $barf)`) -> X::Parameter::InvalidType.
    // Cost: O(n) plus one validation per sub, n = size of the unit's AST; plus
    // O(m), as `eval_declared_types`, once, if some routine names a type.
    pub(crate) fn check_eval_param_type_constraints(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        let checker = SubParamTypes {
            interp: self,
            unit: stmts,
            declared: std::cell::OnceCell::new(),
            own: std::cell::OnceCell::new(),
            captures: Captures::default(),
            error: None,
        };
        match scan(checker, stmts).error {
            Some(e) if !super::undeclared_names::begin_compiles_more(stmts) => Err(e),
            _ => Ok(()),
        }
    }


    /// Reject a type-parameter argument that names an undeclared type, e.g.
    /// `my Array[Numerix] $x` -> X::Undeclared::Symbols (gist mentions `Numerix`).
    /// Only the inner `[...]` arguments are checked here (the base type's
    /// parametric-ness is X::NotParametric, handled elsewhere). A type the unit
    /// declares is visible from its declaration (or a forward stub) on, as
    /// rakudo resolves the argument where it is written (#20084).
    // Cost: O(n * k), n = size of the unit's AST, k = type captures in scope.
    ///
    /// With `judge_declarations`, the type a variable or attribute declaration
    /// names is judged too (`my Foo $x`, #23416).
    pub(crate) fn check_eval_undeclared_types(
        &self,
        stmts: &[Stmt],
        judge_declarations: bool,
    ) -> Result<(), RuntimeError> {
        // The types the unit's own `use` statements bring in count too
        // (`use NativeCall; has Pointer[Pointer] $.p`): they have not run yet
        // when this check does, as for the undeclared-name check.
        let types = self.eval_declared_types(stmts);
        if types.imports_through_export_hook {
            return Ok(());
        }
        match self.first_undeclared_type_in(stmts, &types.types, judge_declarations) {
            Some(found) => Err(self.types.undeclared_type_error(found)),
            None => Ok(()),
        }
    }

    /// The first type of the unit that names nothing in `declared` nor a known
    /// type, with its line: a type argument (`my Array[Numerix] $x`) and, with
    /// `judge_declarations`, a declaration's own type (`my Foo $x`).
    // Cost: O(n * k), n = size of the unit's AST, k = type captures in scope.
    pub(crate) fn first_undeclared_type_in(
        &self,
        stmts: &[Stmt],
        declared: &HashSet<String>,
        judge_declarations: bool,
    ) -> Option<UndeclaredTypeUse> {
        let own = unit_declared_types(stmts);
        let mut types = TypeArgs::new(self, declared, own, judge_declarations);
        if judge_declarations {
            types = types.judging_eval_parents(stmts);
        }
        scan(types, stmts).found
    }

    /// If `tc` is `Base[arg, ...]`, return the first inner argument that names an
    /// undeclared type (an uppercase bareword that is neither declared nor a known
    /// built-in / resolvable type). `::T` capture args and lowercase/native args
    /// are ignored. A name in `pending` is the unit's own type, declared
    /// further down: not visible yet (#20084). `qualified_is_known` answers for
    /// a `::`-qualified name the registries do not have.
    pub(super) fn first_undeclared_type_arg(
        &self,
        tc: &str,
        declared: &HashSet<String>,
        pending: &HashSet<String>,
        captures: &Captures,
        qualified_is_known: impl Fn(&str) -> bool,
    ) -> Option<String> {
        let open = tc.find('[')?;
        let close = tc.rfind(']')?;
        if close <= open + 1 {
            return None;
        }
        let inner = &tc[open + 1..close];
        for raw in inner.split(',') {
            let mut arg = raw.trim();
            // Strip a trailing type smiley (`:D`/`:U`/`:_`) ONLY — must not split a
            // `::`-qualified name like `Ber::Meow` (which contains `:`).
            for smiley in [":D", ":U", ":_"] {
                if let Some(stripped) = arg.strip_suffix(smiley) {
                    arg = stripped;
                    break;
                }
            }
            let arg = arg.trim();
            if arg.is_empty() || crate::qualified::is_type_capture(arg) || captures.contains(arg) {
                continue;
            }
            // A value of the setting (`R[True]`, `R[Less]`).
            if matches!(arg, "True" | "False" | "Inf" | "NaN" | "Empty")
                || crate::builtin_enum_consts::is_variant(arg)
            {
                continue;
            }
            // Only consider a bare uppercase type identifier.
            if !arg.starts_with(|c: char| c.is_ascii_uppercase())
                || !arg
                    .chars()
                    .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-' || c == ':')
            {
                continue;
            }
            if !pending.contains(arg)
                && (declared.contains(arg) || self.has_type(arg) || self.is_resolvable_type(arg))
            {
                continue;
            }
            if crate::qualified::is_qualified_str(arg) && qualified_is_known(arg) {
                continue;
            }
            // A core type name the unit redeclares further down (`my constant
            // Int = Str` in a later block) is still the setting's type here
            // (#21606).
            if pending.contains(arg) && crate::known_types::is_known_type_constraint(arg) {
                continue;
            }
            return Some(arg.to_string());
        }
        None
    }

    /// Reject a `trusts T` declaration whose target type `T` is not declared
    /// anywhere in this compilation unit (nor a known built-in type)
    /// -> X::Undeclared (symbol => T, what => "Type"). Forward references are
    /// honored because all declared type names are collected first.
    // Cost: O(n), n = size of the unit's AST.
    pub(crate) fn check_eval_undeclared_trusts(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        let declared = unit_declared_types(stmts).types;
        let checker = Trusts {
            interp: self,
            declared: &declared,
            found: None,
        };
        if let Some(target) = scan(checker, stmts).found {
            let mut attrs = ValueMap::default();
            attrs.insert("symbol".to_string(), Value::str(target.clone()));
            attrs.insert("what".to_string(), Value::str("Type".to_string()));
            attrs.insert(
                "message".to_string(),
                Value::str(format!("Type '{}' is not declared", target)),
            );
            return Err(RuntimeError::typed("X::Undeclared", attrs));
        }
        Ok(())
    }

    /// Parse and run only BEGIN/CHECK phasers from EVAL'd code (`:check` mode).
    fn parse_and_check_only_with_operators(
        &mut self,
        src: &str,
        op_names: &[String],
        caller_operators: &crate::parser::CallerOperators,
    ) -> Result<Value, RuntimeError> {
        let user_sub_names = self.collect_eval_user_sub_names();
        let (user_type_names, world_names) = self.eval_world_names();
        let user_value_term_names = self.collect_eval_user_value_term_names();
        let scope_type_names = self.eval_caller_scope_type_names();
        match crate::parser::parse_program_with_operators_and_user_subs(
            src,
            op_names,
            caller_operators,
            &user_sub_names,
            &user_type_names,
            &user_value_term_names,
        ) {
            Ok((stmts, _)) => {
                let stmts = crate::rakuast::frontend::finish_eval_unit(
                    &stmts,
                    crate::rakuast::frontend::eval_scope(
                        world_names,
                        scope_type_names,
                        user_value_term_names.clone(),
                        op_names,
                    ),
                )?;
                self.check_eval_class_redeclarations(&stmts)?;
                self.check_eval_undeclared_trusts(&stmts)?;
                self.check_eval_undeclared_types(&stmts, true)?;
                self.check_eval_undeclared_vars(&stmts)?;
                crate::rakuast::post_declared::check(&stmts, &crate::scope::NameScope::default())?;
                self.check_eval_undeclared_names(&stmts)?;
                self.check_eval_terms_in_source_order(&stmts)?;
                self.check_eval_undeclared_routines(&stmts)?;
                let mut stmts = self.inject_eval_methods_into_class(stmts);
                crate::runtime::phasers::reorder_phasers_for_eval(&mut stmts);
                let phaser_stmts: Vec<Stmt> = stmts
                    .into_iter()
                    .filter(|s| {
                        matches!(
                            s,
                            Stmt::Phaser {
                                kind: PhaserKind::Begin,
                                ..
                            } | Stmt::Phaser {
                                kind: PhaserKind::Check,
                                ..
                            }
                        )
                    })
                    .collect();
                if !phaser_stmts.is_empty() {
                    self.eval_block_value(&phaser_stmts)?;
                }
                Ok(Value::NIL)
            }
            Err(parse_err) => {
                let (partial_stmts, _) =
                    crate::parser::parse_program_partial_with_operators(src, op_names, caller_operators);
                self.execute_begin_phasers(&partial_stmts, 0);
                Err(parse_err.into())
            }
        }
    }

    /// EVAL with :check -- parse, run BEGIN/CHECK phasers, skip main body.
    pub(super) fn eval_eval_string_check_only(
        &mut self,
        code: &str,
    ) -> Result<Value, RuntimeError> {
        let trimmed = code.trim();
        let saved_in_eval = self.env.get("__mutsu_in_eval").cloned();
        self.env.insert("__mutsu_in_eval".to_string(), Value::TRUE);
        let op_names = self.collect_operator_sub_names();
        let caller_operators = self.caller_operators();
        let result = self.parse_and_check_only_with_operators(trimmed, &op_names, &caller_operators);
        if let Some(saved) = saved_in_eval {
            self.env.insert("__mutsu_in_eval".to_string(), saved);
        } else {
            self.env.remove("__mutsu_in_eval");
        }
        result
    }
}

/// The type names this unit declares, without harvesting `use`d modules.
pub(super) fn unit_declared_types(stmts: &[Stmt]) -> DeclaredTypes {
    scan(
        TypeDecls {
            harvest: None,
            out: DeclaredTypes::default(),
        },
        stmts,
    )
    .out
}
