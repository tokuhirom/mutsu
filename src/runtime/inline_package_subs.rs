//! The CHECK-time prepass that installs a package's routines before the
//! package body runs (#10504).
//!
//! Rakudo installs an `our sub` declared in a package when the compunit is
//! compiled, wherever the package or the sub sits: at the top of the unit, in
//! a never-run branch, inside an uncalled routine, or in a nested block of the
//! package body. [`InlinePackageSubCollector`] finds those declarations and
//! [`Interpreter::preregister_inline_package_subs`] registers them.

use super::*;
use crate::ast_visit::{Visit, walk_expr, walk_stmt, walk_stmts};
use crate::compiler::signature_code::{
    body_with_own_signature_code, params_with_own_signature_code,
};
use crate::meta_ns::MetaNs;

/// Whether any `InlinePackageSub` pre-registration marker was ever written in
/// this process. The marker lookup of every `RegisterDecl` builds its key from
/// the package, name and site fingerprint; while no marker exists anywhere
/// (the usual script) that lookup can only miss, so it is skipped. Set before
/// the first marker is inserted and never cleared; a thread's reads need no
/// ordering beyond the env it reads the marker from.
pub(crate) static INLINE_PACKAGE_SUB_MARKERS: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

impl Interpreter {
    /// Register the routines declared by an inline package before CHECK
    /// phasers run.  Raku makes an inline package's interface available during
    /// compilation, but keeps the package body's procedural statements in
    /// their normal runtime order.  `reorder_phasers` therefore places a
    /// top-level `module` after CHECK; without this declaration-only pass an
    /// import from CHECK sees neither the package's routines nor its exports.
    ///
    /// This deliberately compiles only routine bodies.  Executing the package
    /// body here would change observable ordering (for example, a `say` in the
    /// module must still happen after CHECK), while the routine registry and
    /// export table are the compile-time interface needed by `import`.
    ///
    /// EVAL also preregisters inline modules for CHECK imports. The in-sequence
    /// pass consumes the marker and checks reopened package bodies (#13137).
    pub(crate) fn preregister_inline_package_subs(
        &mut self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        let mut collector = InlinePackageSubCollector::default();
        crate::ast_visit::walk_stmts(&mut collector, stmts);
        let unit_package = self.current_package();
        // Main and EVAL units use different set ids for their top-level `use`s.
        let unit_import_sets = if self.module.eval_unit_region.is_some() {
            crate::compiler::Compiler::eval_unit_use_set_ids(stmts)
                .into_iter()
                .flatten()
                .rev()
                .collect()
        } else {
            crate::compiler::Compiler::unit_use_set_ids(stmts)
        };
        let declarations: Vec<_> = collector
            .into_declarations()
            .into_iter()
            .map(|decl| (decl.package.clone().unwrap_or_else(|| unit_package.clone()), decl))
            .collect();

        // A loaded module may have deferred routines of these base names; they
        // register first, as in source order (ADR-21203: a write materializes
        // first).
        if self.types.routines().functions.has_pending() {
            for (_, InlinePackageDecl { stmt, .. }) in &declarations {
                if let Stmt::ProtoDecl { name, .. } | Stmt::SubDecl { name, .. } = stmt {
                    self.materialize_pending_base(
                        crate::runtime::function_table_pending::pending_base_of(*name),
                    );
                }
            }
        }

        // Protos first: a candidate's `our`-scope check reads `proto_subs`.
        // A second proto for the same package/name is a compile-time
        // redeclaration, even when it occurs in a later package body. Detect it
        // here before the shared marker can make both source declarations look
        // like the same pre-registration.
        let mut preregistered_protos = std::collections::HashSet::new();
        for (package, InlinePackageDecl { stmt, .. }) in &declarations {
            let Stmt::ProtoDecl {
                name,
                params,
                param_defs,
                return_type,
                body,
                is_method,
                is_our,
                ..
            } = stmt
            else {
                continue;
            };
            // A `proto method` is a METHOD-level proto (the class method table
            // owns it), never a package proto sub -- same exclusion the
            // `RegisterProtoSub` opcode makes.
            if *is_method {
                continue;
            }
            let name_str = name.resolve();
            if !preregistered_protos.insert((package.clone(), name_str.clone())) {
                return Err(RuntimeError::redeclaration_routine(&name_str));
            }
            let saved_package = self.current_package();
            self.set_current_package(package.clone());
            let result = self.register_proto_decl(
                &name_str,
                params,
                param_defs,
                return_type.as_ref(),
                body,
                *is_our,
                None,
                false,
                crate::ast::parsed::RoutineSite::default(),
            );
            // Tell the in-sequence `RegisterProtoSub` that this key's proto is
            // its OWN prepass registration and not a redeclaration -- the same
            // protocol `__mutsu_inline_package_sub_preregistered` already uses
            // for the candidates. Only set when the prepass actually installed
            // one, so a genuine duplicate `our proto` in the body still errors.
            if result.is_ok() {
                self.env.insert(
                    MetaNs::InlinePackageProto.owned_key_pair_for_strs(package, &name_str),
                    Value::TRUE,
                );
            }
            self.set_current_package(saved_package);
            // A declaration-only prepass must not turn a body-level problem
            // into a hard failure: leave any error to the in-sequence
            // registration, which has the real compiled routine.
            drop(result);
        }

        for (
            package,
            InlinePackageDecl {
                stmt,
                nested,
                in_class,
                outer_packages,
                ..
            },
        ) in declarations
        {
            let Stmt::SubDecl {
                name,
                params,
                param_defs,
                return_type,
                associativity,
                signature_alternates,
                body,
                multi,
                is_rw,
                is_raw,
                is_export,
                export_tags,
                is_test_assertion,
                is_hidden_from_backtrace,
                supersede,
                scope,
                custom_traits,
                ..
            } = stmt
            else {
                // A `ProtoDecl` from the same collector; handled in the pass above.
                continue;
            };

            // Declaration-only registration cannot safely apply a user trait:
            // its argument may need the package body (or a preceding `use`) to
            // have run. Leave those declarations to the normal package-body
            // registration pass. Built-in/internal traits below are fully
            // represented by the metadata passed to the registrar.
            if custom_traits.iter().any(|(trait_name, _)| {
                !trait_name.starts_with("__")
                    && trait_name != "default"
                    && !trait_name.starts_with("DEPRECATED")
                    && trait_name != "hidden-from-USAGE"
            }) {
                continue;
            }

            let saved_package = self.current_package();
            self.set_current_package(package.clone());

            let site_fingerprint = crate::ast::sub_registration_fingerprint(
                &params,
                &param_defs,
                &body,
                return_type.as_ref(),
                multi,
                is_rw,
                is_raw,
            );

            let metadata = crate::opcode::compiled_routine_metadata(
                &params,
                &param_defs,
                &body,
                crate::compiler::Compiler::definite_return_value(return_type.as_ref()),
                is_rw,
                is_raw,
                Default::default(),
            );
            // The unit's own compile knows the scopes around the declaration,
            // which its signature's defaults and `where`s read: this one must
            // not leave its code for them in the shared parameters.
            let own_defs = params_with_own_signature_code(&param_defs);
            // Nor in those of a routine declared in the body.
            let own_body = body_with_own_signature_code(&body);
            let compiled = self.compile_forward_declared_sub(
                name,
                &params,
                &own_defs,
                own_body.as_deref().unwrap_or(&body),
                is_rw,
                is_raw,
                &unit_import_sets,
            );
            let traits: Vec<(String, Option<crate::opcode::DeclTraitArg>)> = custom_traits
                .iter()
                .filter(|(trait_name, _)| {
                    trait_name.starts_with("__")
                        || *trait_name == "default"
                        || trait_name.starts_with("DEPRECATED")
                        || *trait_name == "hidden-from-USAGE"
                })
                .map(|(trait_name, _)| (trait_name.clone(), None))
                .collect();
            let result = (|| {
                let result = self.register_compiled_sub_decl(
                    name.as_str(),
                    &params,
                    &param_defs,
                    return_type.as_ref(),
                    associativity.as_ref(),
                    &[],
                    multi,
                    is_rw,
                    is_raw,
                    is_test_assertion,
                    is_hidden_from_backtrace,
                    supersede,
                    scope,
                    crate::ast::DeclPass::default(),
                    &traits,
                    Some(site_fingerprint),
                    &metadata,
                    Some(&crate::compiled_lazy::LazyFn::compiled_apart(compiled.clone())),
                    None,
                );

                if let Ok(crate::runtime::registration_sub::SubRegisterOutcome::Installed {
                    multi_keys,
                }) = &result
                {
                    if is_export && !self.module.suppress_exports {
                        // Rakudo's `is export` installs the symbol into the
                        // EXPORT package of every package lexically enclosing
                        // the declaration, not just the innermost one.
                        self.register_exported_multi_candidates(
                            &package,
                            name.as_str(),
                            &export_tags,
                            multi_keys,
                        );
                        for outer in &outer_packages {
                            self.export_nested_sub_into(
                                outer,
                                &package,
                                name.as_str(),
                                &export_tags,
                            );
                        }
                    } else if !self.module.suppress_exports
                        && scope == crate::ast::SubScope::Our
                    {
                        // An `our sub` of an `EXPORT::<tag>` package is
                        // exported by being there.
                        self.export_implicit_stash_sub(name.as_str(), multi);
                    }
                    if multi && !self.module.suppress_exports {
                        self.refresh_exported_multi_family(name.as_str(), multi_keys, None);
                    }
                    for (alt_params, alt_param_defs) in &signature_alternates {
                        let alt_metadata = crate::opcode::compiled_routine_metadata(
                            alt_params,
                            alt_param_defs,
                            &body,
                            crate::compiler::Compiler::definite_return_value(return_type.as_ref()),
                            is_rw,
                            is_raw,
                            Default::default(),
                        );
                        let alt_compiled = self.compile_forward_declared_sub(
                            name,
                            alt_params,
                            alt_param_defs,
                            own_body.as_deref().unwrap_or(&body),
                            is_rw,
                            is_raw,
                            &unit_import_sets,
                        );
                        let alt_outcome = self.register_sub_alternate_decl(
                            name.as_str(),
                            alt_params,
                            alt_param_defs,
                            return_type.as_ref(),
                            associativity.as_ref(),
                            &[],
                            multi,
                            is_rw,
                            is_raw,
                            is_test_assertion,
                            is_hidden_from_backtrace,
                            supersede,
                            scope,
                            crate::ast::DeclPass::default(),
                            &traits,
                            Some(&alt_metadata),
                            Some(&crate::compiled_lazy::LazyFn::compiled_apart(alt_compiled.clone())),
                        )?;
                        if multi
                            && !self.module.suppress_exports
                            && let crate::runtime::registration_sub::SubRegisterOutcome::Installed {
                                multi_keys,
                            } = &alt_outcome
                        {
                            self.refresh_exported_multi_family(name.as_str(), multi_keys, None);
                        }
                    }
                }
                result
            })();

            let installed = matches!(
                &result,
                Ok(crate::runtime::registration_sub::SubRegisterOutcome::Installed { .. })
            );
            self.set_current_package(saved_package);
            if installed && !multi {
                self.types.note_routine_ahead(Symbol::intern(&package), name, in_class);
            }
            // A routine nested below the package body's own statement list
            // closes over a block (or routine) that has not run yet, so the
            // in-sequence `RegisterDecl` must still install it, with the
            // declaring activation's bindings: no "already installed" marker.
            if installed && !nested {
                INLINE_PACKAGE_SUB_MARKERS.store(true, std::sync::atomic::Ordering::Relaxed);
                self.env_mut().insert(
                    MetaNs::InlinePackageSub.owned_key_from_parts(&[
                        &package,
                        name.as_str(),
                        &site_fingerprint.to_string(),
                    ]),
                    Value::TRUE,
                );
                // The same marker with an empty site says "some candidate of
                // this name was pre-registered", so the proto's registration
                // can ask by lookup instead of scanning every env key
                // (`register_proto_decl`).
                self.env_mut().insert(
                    MetaNs::InlinePackageSub.owned_key_from_parts(&[
                        &package,
                        name.as_str(),
                        "",
                    ]),
                    Value::TRUE,
                );
            }
            result?;
        }
        Ok(())
    }
}

impl Interpreter {
    /// Give the routine `name` of the current package that the prepass
    /// registered, the one whose body has the fingerprint `body`, the code
    /// `compiled` that the unit has for it. That code knows the scopes the
    /// routine is written in: the types it names are not those of its caller.
    /// With `only_apart` a routine that has such code already keeps it.
    // Cost: O(k), k = the registered candidates of the name.
    pub(crate) fn settle_package_sub(
        &mut self,
        name: &str,
        body: u64,
        compiled: &Arc<crate::compiled_lazy::LazyFn>,
        only_apart: bool,
    ) {
        use crate::compiled_lazy::RoutineBodySlot;
        let single = self.current_package_qualified(name).to_string();
        for key in self.fn_keys_for_base(name).iter() {
            let of_package = key
                .as_str()
                .strip_prefix(single.as_str())
                .is_some_and(|rest| rest.is_empty() || rest.starts_with('/'));
            if !of_package {
                continue;
            }
            if let Some(def) = self.types.routines().function_def(*key)
                && def.body_fingerprint() == body
                && let Some(installed) = def.routine_body()
            {
                if only_apart {
                    installed.settle_if_apart(compiled);
                } else {
                    installed.settle(compiled);
                }
            }
        }
    }
}

impl Interpreter {
    /// The routine under `key` stays, now that its declaration runs: when the
    /// prepass registered it, it takes the code the unit has for it. A routine
    /// of a loop or a branch in a class body meets its declaration this way.
    // Cost: O(1), a table probe.
    pub(crate) fn settle_ahead_registration(
        &self,
        key: Symbol,
        compiled: Option<&Arc<crate::compiled_lazy::LazyFn>>,
    ) {
        use crate::compiled_lazy::RoutineBodySlot;
        if let Some(compiled) = compiled
            && let Some(def) = self.types.routines().functions.get(&key)
            && let Some(installed) = def.routine_body()
        {
            installed.settle_if_apart(compiled);
        }
    }

    /// Export the routine `name`, registered in package `source`, from the
    /// lexically enclosing package `outer` too, under `tags` (and `ALL`).
    ///
    /// Rakudo's `is export` installs the symbol into the EXPORT package of
    /// every package enclosing the declaration, so `module M { module N {
    /// sub g is export { } } }; import M` imports `g` (#10543). `import`
    /// finds the routine through `outer`'s `EXPORT::ALL` alias, since no
    /// `outer::name` routine exists.
    ///
    /// Cost: O(f), f = registered routines (the scan for `name`'s multi
    /// candidates).
    pub(super) fn export_nested_sub_into(&mut self, outer: &str, source: &str, name: &str, tags: &[String]) {
        let mut tags = tags.to_vec();
        if tags.is_empty() {
            tags.push("DEFAULT".to_string());
        }
        let name_sym = Symbol::intern(name);
        let single = crate::qualified::qualified(Symbol::intern(source), name_sym);
        let prefix = format!("{}/", single.as_str());
        let entries: Vec<(Option<String>, Arc<FunctionDef>)> = self
            .types.routines()
            .functions
            .iter_all()
            .filter_map(|(key, def)| {
                if *key == single {
                    return Some((None, def.clone()));
                }
                key.as_str()
                    .strip_prefix(&prefix)
                    .map(|suffix| (Some(suffix.to_string()), def.clone()))
            })
            .collect();
        let export_pkg =
            crate::qualified::qualified(Symbol::intern(outer), crate::sym!("EXPORT"));
        for tag in tags
            .iter()
            .map(String::as_str)
            .chain(std::iter::once("ALL"))
        {
            let tag_pkg = crate::qualified::qualified(export_pkg, Symbol::intern(tag));
            for (suffix, def) in &entries {
                let member = match suffix {
                    Some(suffix) => Symbol::intern(&format!("{name}/{suffix}")),
                    None => name_sym,
                };
                self.types.routines_mut()
                    .functions_mut()
                    .entry(crate::qualified::qualified(tag_pkg, member))
                    .or_insert_with(|| def.clone());
            }
        }
        let mut exported_subs_w = self.module.world.exported_subs.write_guard();
        let entry = crate::runtime::cow_table_mut(&mut exported_subs_w)
            .entry(outer.to_string())
            .or_default()
            .entry(name.to_string())
            .or_default();
        entry.extend(tags);
    }
}

/// One routine declaration the prepass registers.
struct InlinePackageDecl {
    /// The fully-qualified package the routine is installed in; `None` for
    /// the package the unit is compiled in.
    package: Option<String>,
    /// The `Stmt::SubDecl` / `Stmt::ProtoDecl`.
    stmt: Stmt,
    /// Declared below the package body's own statement list -- in a nested
    /// block, a branch, a loop or a routine body -- rather than directly in it
    /// (through `SyntheticBlock`s and nested packages only).
    nested: bool,
    /// An `our` routine of a class body that nothing exports.
    in_class: bool,
    /// The packages lexically enclosing `package`, outermost first. An
    /// exported routine is exported from each of them too.
    outer_packages: Vec<String>,
}

/// Finds the routines [`Interpreter::preregister_inline_package_subs`]
/// installs.
///
/// Directly in a brace-scoped package body, every `sub` / `proto` is collected
/// (a plain `sub` there is callable from the whole body, before its textual
/// position). Below that -- in a nested block, a branch, a loop, a routine
/// body, or a package that itself sits in one -- only an `our` or an exported
/// routine is: a lexical one is visible to its own block alone, and that block
/// runs it in sequence, but `is export` puts the routine into the package's
/// EXPORT stash at compile time, wherever it sits (#10543).
///
/// An `enum` body is never entered. A `class` body is entered for its `our`
/// routines and its exported ones only: Rakudo exports them from the class and
/// from every package enclosing it.
#[derive(Default)]
struct InlinePackageSubCollector {
    /// The enclosing brace-scoped packages, outermost first; empty outside
    /// every package.
    packages: Vec<String>,
    /// The package a `unit package`/`unit module` declaration names, which
    /// qualifies an outermost brace-scoped package (`class Note` in
    /// `unit package P` is `P::Note`, #21786); `None` before one.
    unit_package: Option<String>,
    /// Below the statement list of the unit or of the enclosing package.
    nested: bool,
    /// Inside a class body: only `our` and exported routines are collected.
    exports_only: bool,
    /// Inside the body of a `sub` or `proto`.
    in_routine: bool,
    /// The `constant` names each enclosing package body declares directly,
    /// innermost last.
    package_constants: Vec<std::collections::HashSet<String>>,
    /// The `(package, name)` routine families left to the package body
    /// because a declaration of theirs names a package `constant`.
    deferred_families: std::collections::HashSet<(String, Symbol)>,
    out: Vec<InlinePackageDecl>,
}

impl InlinePackageSubCollector {
    /// The collected declarations, without the families left to the
    /// package body.
    // Cost: O(d), d = collected declarations.
    fn into_declarations(self) -> Vec<InlinePackageDecl> {
        let deferred = self.deferred_families;
        self.out
            .into_iter()
            .filter(|decl| {
                let name = match &decl.stmt {
                    Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => *name,
                    _ => return true,
                };
                decl.package
                    .as_ref()
                    .is_none_or(|package| !deferred.contains(&(package.clone(), name)))
            })
            .collect()
    }
}

/// Collects the `constant` names a package body declares at its own
/// statement level (through statement sequences, not nested blocks).
struct DirectConstantNames(std::collections::HashSet<String>);

impl<'ast> Visit<'ast> for DirectConstantNames {
    // Cost: O(1) per statement at that level.
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::VarDecl {
                name,
                constant: Some(_),
                ..
            } => {
                self.0
                    .insert(name.trim_start_matches(['$', '\\']).to_string());
            }
            crate::ast::sequence!(_) => walk_stmt(self, stmt),
            _ => {}
        }
    }
}

/// Whether a type spelling (`Thing:D`, `CArray[Thing]`) names one of
/// `constants`.
// Cost: O(|spelling|).
fn type_spelling_names_constant(
    spelling: &str,
    constants: &std::collections::HashSet<String>,
) -> bool {
    spelling
        .split(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-' || c == ':'))
        .map(|word| crate::runtime::types::strip_type_smiley(word).0)
        .any(|word| constants.contains(word))
}

/// Whether a parameter list or return type names one of `constants` in a type
/// position.
// Cost: O(p), p = parameters including nested signatures.
fn signature_names_constant(
    param_defs: &[crate::ast::ParamDef],
    return_type: Option<&str>,
    constants: &std::collections::HashSet<String>,
) -> bool {
    return_type.is_some_and(|rt| type_spelling_names_constant(rt, constants))
        || param_defs.iter().any(|pd| {
            pd.type_constraint
                .as_deref()
                .is_some_and(|tc| type_spelling_names_constant(tc, constants))
                || pd
                    .sub_signature
                    .as_deref()
                    .is_some_and(|sig| signature_names_constant(sig, None, constants))
                || pd.code_signature.as_ref().is_some_and(|(sig, ret)| {
                    signature_names_constant(sig, ret.as_deref(), constants)
                })
        })
}

impl InlinePackageSubCollector {
    // Cost: O(n), n = size of `body`'s subtree.
    fn in_package(&mut self, name: Symbol, body: &[Stmt], exports_only: bool) {
        let name = name.resolve();
        let package = if let Some(absolute) = name.strip_prefix("GLOBAL::") {
            absolute.to_string()
        } else {
            match self.packages.last().or(self.unit_package.as_ref()) {
                Some(parent) => {
                    crate::qualified::qualified(Symbol::intern(parent), Symbol::intern(&name))
                        .resolve()
                }
                None => name,
            }
        };
        self.packages.push(package);
        let mut constants = DirectConstantNames(std::collections::HashSet::new());
        walk_stmts(&mut constants, body);
        self.package_constants.push(constants.0);
        let saved = std::mem::replace(&mut self.exports_only, exports_only);
        walk_stmts(self, body);
        self.exports_only = saved;
        self.package_constants.pop();
        self.packages.pop();
    }

    fn collect(&mut self, stmt: &Stmt, is_our: bool, is_export: bool) {
        let Some((package, outer)) = self.packages.split_last() else {
            // Outside every package, an `our` routine nested in a routine
            // body installs into the unit's own package (`GLOBAL`, or an
            // EVAL's caller's package) (#13091). One directly in the unit's
            // statement list is registered by the unit itself, and one in a
            // bare block when the block runs, which binds the block's escaping
            // lexicals (`escaped_our_lexical_cells`). An `our multi` needs its
            // `our proto` registered first, which is left to the routine.
            let multi = matches!(stmt, Stmt::SubDecl { multi: true, .. });
            if self.in_routine && is_our && !multi {
                self.out.push(InlinePackageDecl {
                    package: None,
                    stmt: stmt.clone(),
                    nested: true,
                    in_class: false,
                    outer_packages: Vec::new(),
                });
            }
            return;
        };
        // An `our multi` needs its `our proto`, which is left to the class.
        let multi = matches!(stmt, Stmt::SubDecl { multi: true, .. });
        if self.exports_only && !is_export {
            // The routine is compiled apart from its class here, so one that
            // reads `$?CLASS` is left to the class too.
            let mut reads = ReadsClass(false);
            walk_stmt(&mut reads, stmt);
            if !is_our || multi || reads.0 {
                return;
            }
        }
        if self.nested && !is_our && !is_export {
            return;
        }
        // A signature naming a `constant` of an enclosing package body
        // (`my constant Thing = Inner::Thing; our sub g(Thing $x)`) means the
        // type the constant names, which only the package body's in-sequence
        // registration can resolve: the constant is not bound yet here, and a
        // spelling kept from this pass would be resolved later in whatever
        // scope asks (#21638). Leave such a declaration to the package body.
        let (param_defs, return_type) = match stmt {
            Stmt::SubDecl {
                param_defs,
                return_type,
                ..
            }
            | Stmt::ProtoDecl {
                param_defs,
                return_type,
                ..
            } => (param_defs.as_slice(), return_type.as_deref()),
            _ => (&[][..], None),
        };
        let name = match stmt {
            Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => Some(*name),
            _ => None,
        };
        if self
            .package_constants
            .iter()
            .any(|constants| signature_names_constant(param_defs, return_type, constants))
        {
            // The family's other candidates wait too, so the package body
            // registers them in source order.
            if let Some(name) = name {
                self.deferred_families.insert((package.clone(), name));
            }
            return;
        }
        self.out.push(InlinePackageDecl {
            package: Some(package.clone()),
            stmt: stmt.clone(),
            // A class body's routine is registered by the class itself.
            nested: self.nested || self.exports_only,
            in_class: self.exports_only && !is_export,
            outer_packages: outer.to_vec(),
        });
    }

    // Cost: O(n), n = size of `stmt`'s subtree.
    fn walk_nested(&mut self, stmt: &Stmt) {
        let saved = std::mem::replace(&mut self.nested, true);
        walk_stmt(self, stmt);
        self.nested = saved;
    }
}

/// Whether the code seen so far reads `$?CLASS`.
struct ReadsClass(bool);

impl<'ast> Visit<'ast> for ReadsClass {
    // Cost: O(n), n = size of `expr`; O(1) once found.
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.0 |= matches!(expr, Expr::Var(name) if name == "?CLASS");
        if !self.0 {
            walk_expr(self, expr);
        }
    }
}

impl<'ast> Visit<'ast> for InlinePackageSubCollector {
    // Cost: O(n), n = size of `stmt`'s subtree.
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::Package {
                name,
                body,
                is_unit: false,
                is_my: false,
                ..
            } => self.in_package(*name, body, false),
            // The run-time half of a package body the BEGIN prologue split
            // off (ADR-0134 §7): its bare statements, at the package body's
            // own level. The declaration half is visited where the prologue
            // keeps it.
            Stmt::PackageRuntimeBody {
                name,
                body,
                decl: crate::ast::PackageRuntimeDecl::Package,
                ..
            } => self.in_package(*name, body, false),
            // A named, package-scoped class (at the top of the unit or inside
            // a package): its `our` routines, and its exported ones, which the
            // enclosing packages export too.
            Stmt::ClassDecl {
                name,
                body,
                name_expr: None,
                is_lexical: false,
                is_unit: false,
                ..
            } => {
                let saved = std::mem::replace(&mut self.nested, false);
                self.in_package(*name, body, true);
                self.nested = saved;
            }
            // The run-time half of a package-scoped class body the BEGIN
            // prologue split off: a routine nested in one of its bare
            // statements (`class K { if True { sub g is export { } } }`) lives
            // only here, and is exported from the class like a direct one.
            Stmt::PackageRuntimeBody {
                name,
                body,
                decl:
                    crate::ast::PackageRuntimeDecl::Class {
                        is_lexical: false, ..
                    },
                ..
            } => {
                let saved = std::mem::replace(&mut self.nested, false);
                self.in_package(*name, body, true);
                self.nested = saved;
            }
            // A `unit package P;` / `unit module P;` makes `P` the package the
            // unit's later declarations are in.
            Stmt::Package {
                name,
                is_unit: true,
                is_my: false,
                ..
            } if self.packages.is_empty() => {
                self.unit_package = Some(name.resolve());
            }
            // A `my package`, a `unit package` and any other class-like body
            // are packages this pass does not install into.
            Stmt::Package { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::EnumDecl { .. }
            | Stmt::AugmentClass { .. } => {}
            crate::ast::sequence!(inner) => walk_stmts(self, inner),
            Stmt::SubDecl {
                scope, is_export, ..
            } => {
                let is_our = *scope == crate::ast::SubScope::Our;
                self.collect(stmt, is_our, *is_export);
                let saved = std::mem::replace(&mut self.in_routine, true);
                self.walk_nested(stmt);
                self.in_routine = saved;
            }
            Stmt::ProtoDecl {
                is_our, is_export, ..
            } => {
                // A class body's proto is left to the class registration:
                // the prepass's proto marker would make it skip its own.
                if !self.exports_only {
                    self.collect(stmt, *is_our, *is_export);
                }
                self.walk_nested(stmt);
            }
            _ => self.walk_nested(stmt),
        }
    }
}
