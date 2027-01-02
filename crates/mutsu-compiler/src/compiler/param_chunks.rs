//! Precompiling a signature's parameter expressions (ADR-0133).
//!
//! A `where` clause, a non-literal default and a shape dimension are evaluated
//! by the binder on every call. They used to reach it as AST and were compiled
//! there each time (`eval_block_value(&[Stmt::Expr(expr.clone())])`). They are
//! compiled here instead, once, when the routine or closure owning the
//! signature is compiled, and stored in the `ParamCode` slot every clone of the
//! parse node shares.
use super::my_over_our::sorted_symbols;
use super::*;
use crate::opcode::NamedPackage;
use crate::param_code::ParamCode;

/// Where a signature's chunks are compiled: the declaring package (for
/// `$?PACKAGE`) and the routine-scoped `Pkg::&name` the chunk runs in.
struct ParamChunkScope {
    package: String,
    scope: String,
    /// The names the whole signature binds: the scope `OUTER::` names from one
    /// of its expressions.
    bound: Vec<String>,
    /// The natively typed scalars among them, with their types.
    natives: Vec<(String, String)>,
}

impl Compiler {
    /// Compile the signature-time expressions of `param_defs` (recursively
    /// through sub-signatures) into their `ParamCode` slots.
    ///
    /// `self` is the compiler of the scope that DECLARES the routine: the
    /// chunks are standalone units rooted there, like the declaration-time
    /// chunks of ADR-0019 C5, so every name they read resolves through the env
    /// the binder prepares (the routine's captures, the parameters bound so
    /// far, `$_`). They are compiled as running inside `routine`, as the
    /// binder runs them: the chunk's package scope is the routine's own
    /// `Pkg::&routine`, the scope the runtime's `compile_block_value` gave
    /// these expressions, so a name the signature binds (`where { @x.elems }`)
    /// is read as the lexical it is instead of being package-qualified.
    pub(super) fn attach_param_chunks(&self, param_defs: &[crate::ast::ParamDef], routine: &str) {
        self.attach_param_chunks_in_package(param_defs, None, routine);
    }

    /// [`Compiler::attach_param_chunks`] for a method, whose signature belongs
    /// to `package` (the class being declared) rather than to this compiler's
    /// own current package.
    pub(super) fn attach_param_chunks_in_package(
        &self,
        param_defs: &[crate::ast::ParamDef],
        package: Option<&str>,
        routine: &str,
    ) {
        self.note_written_param_types(param_defs);
        if !param_defs.iter().any(Self::signature_needs_chunks) {
            return;
        }
        let package = package.map(str::to_string).unwrap_or_else(|| {
            self.enclosing_package
                .clone()
                .unwrap_or_else(|| self.current_package.clone())
        });
        let mut bound = Vec::new();
        Self::collect_signature_bound_names(param_defs, &mut bound);
        let scope = ParamChunkScope {
            scope: format!("{package}::&{routine}"),
            package,
            bound,
            natives: self.native_params(param_defs),
        };
        let mut sigilless = Vec::new();
        Self::collect_signature_sigilless(param_defs, &mut sigilless);
        self.attach_param_chunks_with(param_defs, &sigilless, &scope);
    }

    /// Record the type, or for a type-only parameter the enum key, each
    /// constraint of `param_defs` names in this scope, the one that declares
    /// the routine: a block that calls the routine may
    /// declare a type of the same spelling (#23111).
    // Cost: O(p * s), p = parameters at every depth, s = scope frames.
    fn note_written_param_types(&self, param_defs: &[crate::ast::ParamDef]) {
        for pd in param_defs {
            if let Some(constraint) = &pd.type_constraint {
                if pd.is_type_only()
                    && let Some(key) = self.written_enum_key(constraint)
                {
                    pd.code.set_written_type(&key);
                } else if let Some(registered) = self.written_param_type(constraint) {
                    pd.code.set_written_type(registered);
                } else if let Some(qualified) = self.written_qualified_type(
                    crate::value::missing_param::strip_type_smiley(constraint).0,
                ) {
                    pd.code.set_written_type(&qualified);
                } else if constraint.contains('[')
                    && let Some(written) = self.written_type_text(constraint, true)
                {
                    pd.code.set_written_type(&written);
                }
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                self.note_written_param_types(nested);
            }
        }
    }

    /// The registered name of the class or role a plain `constraint`
    /// (`C`, `C:D`) names in this scope, when its declaration was compiled.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_param_type(&self, constraint: &str) -> Option<&str> {
        let (base, _) = crate::value::missing_param::strip_type_smiley(constraint);
        // A role body's types may be per composition, and a type capture
        // binds the spelling itself.
        // `P::I` is a type a scope declares by that spelling (#24689).
        let head = base.split_once("::").map(|(head, _)| head);
        if self.in_role_body
            || base.contains(['\u{0}', '[', '(', '{', ' '])
            || base.replace("::", "").contains(':')
            || self.type_capture_locals.contains(base)
            || self.enclosing_type_captures.contains(base)
        {
            return None;
        }
        if let Some(registered) = self.class_body_type(base) {
            return registered;
        }
        self.local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            // The scopes around a declaration's own chunk (the default of an
            // attribute or a parameter).
            .chain(self.declaring_scopes.iter().rev())
            .find_map(|frame| match head {
                Some(_) if frame.names_type(base) => Some(frame.declared_type(base)),
                // A nearer `P` hides the one the outer `P::I` is in.
                Some(head) => frame.names_type(head).then_some(None),
                None => frame.type_in_scope(base),
            })
            .flatten()
    }

    /// Read the type the bare word `name` names here, a type of a scope around
    /// this frame; `false` when the compiler does not know it.
    // Cost: O(s), s = scope frames.
    pub(super) fn emit_written_type(&mut self, name: &str) -> bool {
        // `self` in a method is the invocant, whatever an enum outside calls
        // its keys; the run time tells the two apart.
        if name == "self" {
            return false;
        }
        let Some(registered) = self.written_type_word(name) else {
            return false;
        };
        let name_idx = self.add_written_word(name, &registered);
        // The env may bind the name, or its term key, to what the type is
        // nearer than. A hoisted declaration is compiled before the type
        // beside it is noted to hide a constant.
        if self.types_over_terms.contains(name)
            || self.outer_constant_names.contains(name)
            || self.enclosing_term_constants.contains(name)
            || self.enclosing_local_names.contains(name)
            || self
                .declaring_scopes
                .iter()
                .any(|frame| frame.contains_key(name))
        {
            self.emit_bare_word_over_scalar(name_idx);
        } else {
            self.emit_bare_word(name_idx);
        }
        true
    }

    /// The registered name of the qualified `name` (`P::I`) in code nested in
    /// the unit, when its head is nothing a scope around it declares as a
    /// lexical: the type the scope declares by that spelling, the one of the
    /// plain package `P` it declares, or the one of that name in `GLOBAL`. The caller may have a `my package P` (#24689).
    // Cost: O(s * |name|), s = scope frames.
    fn written_qualified_type(&self, name: &str) -> Option<String> {
        let (head, _) = name.split_once("::")?;
        // The `::` of `term:<Foo::Bar>` qualifies nothing.
        let identifiers = name
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, ':' | '_' | '-' | '\''));
        if !identifiers
            || head.is_empty()
            || self.names_sigilless_binding(head)
            || self.class_body_types.contains_key(head)
        {
            return None;
        }
        let mut frames = self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev());
        let term = crate::term_names::term_key(head);
        // The nearest scope that declares `P::I` or `P`.
        let Some(frame) = frames.find(|frame| {
            frame.names_type(name)
                || frame.names_type(head)
                || frame.lexical_package(head).is_some()
                || frame.contains_key(&term)
        }) else {
            // The running package may have its own under a longer name.
            let in_global = self.runtime_current_package() == "GLOBAL" && !self.in_unit_package;
            return in_global.then(|| name.to_string());
        };
        if let Some(registered) = frame.declared_type(name) {
            return Some(registered.to_string());
        }
        // A plain `package P` has its types under its full name, a lexical one
        // under its storage name.
        let package = frame
            .lexical_package(head)
            .or_else(|| frame.package_named(head))?;
        Some(format!("{package}{}", &name[head.len()..]))
    }

    /// Seed a recompile of `origin`'s body with the types its bare words, and
    /// those of the closures in it, name where they are written.
    // Cost: O(w), w = such words of `origin` and the closures in it.
    pub fn seed_written_types_from(&mut self, origin: &crate::opcode::CompiledCode) {
        let mut frame = super::lex_scope::ScopeFrame::new();
        note_written_types(origin, &[], &mut frame, &mut self.types_over_terms);
        self.declaring_scopes.push(std::rc::Rc::new(frame));
    }

    /// The registered name of the type of a package, or of a scope around
    /// this frame, that the bare word `name` names here
    /// (`CompiledCode::written_type_words`), with the smiley `name` is written
    /// with: `C:D` is a type of its own. A type this frame declares is bound
    /// in it when the word is read, and needs no record.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_type_word(&self, name: &str) -> Option<String> {
        let (base, smiley) = crate::value::missing_param::strip_type_smiley(name);
        // `A::N` is the `N` in whatever `A` names; a member that is no type
        // (an enum's key) is none the registry knows.
        if let Some((head, member)) = base.split_once("::") {
            // A parameterization (`A::N[Int]`) is evaluated, not looked up.
            if base.contains('[') {
                return None;
            }
            let owner = match self.written_type_word(head) {
                Some(owner) => format!("{owner}::{member}"),
                // A word of the mainline is read where nothing but its own
                // scopes can hide `A`.
                None if self.enclosing_scopes.is_empty() && self.declaring_scopes.is_empty() => {
                    return None;
                }
                None => self.written_qualified_type(base)?,
            };
            return Some(format!("{owner}{}", smiley.unwrap_or_default()));
        }
        // `Foo:D` is of the constant where `Foo` reads one.
        if smiley.is_some()
            && (self.term_constant_slot(base).is_some() || self.reads_outer_term_constant(base))
        {
            return None;
        }
        if let Some(key) = self.written_enum_key(name) {
            return Some(key);
        }
        let registered = self.written_param_type(name).filter(|registered| {
            crate::qualified::is_qualified_str(registered)
                || !self
                    .local_scopes
                    .iter()
                    .any(|frame| frame.type_in_scope(base).is_some())
        })?;
        let smiley = smiley.filter(|smiley| *smiley != ":_").unwrap_or_default();
        Some(format!("{registered}{smiley}"))
    }

    /// The member that the qualified `name` (`P::q`) means here, when `P` is a
    /// `my package` of a scope around this frame: its name in the package's
    /// own storage (`P\0<id>::q`). The caller of this code may declare another
    /// `P`. `None` for any other name, and for a `P` of this frame, which the
    /// env has when the name is read.
    // Cost: O(s * m + |name|), s = scope frames, m = the name's parts.
    pub(super) fn written_package_member(&self, name: &str) -> Option<String> {
        let (head, member) = name.split_once("::")?;
        if head.is_empty() {
            return None;
        }
        if self.class_body_types.contains_key(head) {
            return self.class_body_symbol(name, super::class_body_types::Written::Term);
        }
        if self
            .local_scopes
            .iter()
            .any(|frame| frame.type_in_scope(head).is_some())
        {
            return None;
        }
        let frame = self
            .enclosing_scopes
            .iter()
            .rev()
            .chain(self.declaring_scopes.iter().rev())
            .find(|frame| frame.type_in_scope(head).is_some())?;
        // A `my class P::q` beside the package is no member of its storage: it
        // is registered under that spelling, as `P::q::key` is of an enum.
        let declared_beside = name
            .match_indices("::")
            .skip(1)
            .map(|(at, _)| &name[..at])
            .chain([name])
            .any(|spelled| {
                self.enclosing_scopes
                    .iter()
                    .chain(&self.declaring_scopes)
                    .any(|frame| frame.names_type(spelled))
            });
        if declared_beside {
            return None;
        }
        Some(format!("{}::{member}", frame.lexical_package(head)?))
    }

    /// [`Self::written_param_type`] for a routine's return type
    /// (`CompiledCode::return_written_type`). Ask the compiler of the scope
    /// that declares the routine.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_return_type(&self, return_type: Option<&String>) -> Option<String> {
        let spec = return_type?;
        if spec.contains('[') {
            return self.written_type_text(spec, true);
        }
        self.written_param_type(spec)
            .map(str::to_string)
            .or_else(|| {
                let (base, _) = crate::value::missing_param::strip_type_smiley(spec);
                self.written_qualified_type(base)
            })
    }

    /// The registered name of the type `name` (`P::I`) names when the nearest
    /// scope that declares `P` has a `my package P`.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_lexical_member(&self, name: &str) -> Option<String> {
        let (head, member) = name.split_once("::")?;
        if head.is_empty() || member.contains(':') && !member.contains("::") {
            return None;
        }
        let frame = self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev())
            .find(|frame| frame.names_type(head) || frame.lexical_package(head).is_some())?;
        Some(format!("{}::{member}", frame.lexical_package(head)?))
    }

    /// Seed the compile of an `EVAL` with the packages around it: `visible`,
    /// the lexical ones (`my class O`, `my module M`) the running environment
    /// binds, by spelling and storage name, and `written`, those the code of
    /// the `EVAL` call declares around it. `O::I` in the unit names a member
    /// of that storage.
    // Cost: O(p), p = the packages.
    pub fn seed_outer_lexical_packages(
        &mut self,
        visible: impl IntoIterator<Item = (String, String)>,
        written: &[NamedPackage],
    ) {
        let mut visible = visible.into_iter().peekable();
        if visible.peek().is_none() && written.is_empty() {
            return;
        }
        let mut frame = super::lex_scope::ScopeFrame::new();
        for (name, storage) in visible {
            frame.note_lexical_package(&name, storage);
        }
        for NamedPackage {
            name,
            full,
            is_type,
        } in written
        {
            frame.note_type_ahead(name, is_type.then(|| full.clone()));
            match full.contains('\u{0}') {
                true => frame.note_lexical_package(name, full.clone()),
                false => frame.note_open_package(name, full.clone()),
            }
        }
        self.declaring_scopes.push(std::rc::Rc::new(frame));
    }

    /// Declare, in the unit's root scope, the types a declaration composed
    /// on its own at parse time sees around it: spelling and registered name.
    // Cost: O(t), t = `types`.
    pub fn seed_scope_types(&mut self, types: impl IntoIterator<Item = (String, String)>) {
        if let Some(frame) = self.local_scopes.first_mut().map(std::rc::Rc::make_mut) {
            for (spelled, registered) in types {
                frame.note_type_ahead(&spelled, Some(registered));
            }
        }
    }

    /// The parameters of `param_defs` that hold a native integer, with their
    /// types.
    // Cost: O(p), p = parameters.
    fn native_params(&self, param_defs: &[crate::ast::ParamDef]) -> Vec<(String, String)> {
        param_defs
            .iter()
            .filter(|pd| !pd.slurpy && !pd.double_slurpy && !pd.name.starts_with(['@', '%', '&']))
            .filter_map(|pd| Some((&pd.name, pd.type_constraint.as_deref()?)))
            .filter(|(_, ty)| self.is_native_type_constraint(ty))
            .map(|(name, ty)| (name.clone(), self.resolve_type_alias_constraint(ty)))
            .collect()
    }

    fn signature_needs_chunks(pd: &crate::ast::ParamDef) -> bool {
        (!pd.code.has_chunks() && Self::param_has_evaluated_exprs(pd))
            || [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
                .any(|nested| nested.iter().any(Self::signature_needs_chunks))
    }

    /// The compiled expressions of `pd`, a parameter the runtime built
    /// (introspection, `.assuming`), whose declaration no compiler visited.
    /// They are compiled on the first request and kept in the parameter's
    /// cell, so every clone of `pd` reuses them. `self` is a compiler for the
    /// context the binder runs in; its package scope is the routine's own.
    // Cost: O(1) once the cell is filled; O(e) the first time, e = the size of
    // the parameter's expressions.
    pub fn runtime_param_chunks<'p>(
        &self,
        pd: &'p crate::ast::ParamDef,
    ) -> Option<&'p crate::param_code::ParamChunks> {
        if !pd.code.has_chunks() {
            let mut bound = Vec::new();
            Self::collect_signature_bound_names(std::slice::from_ref(pd), &mut bound);
            let package = self
                .enclosing_package
                .clone()
                .unwrap_or_else(|| self.current_package.clone());
            // A parameter that an expression names is a lexical of the routine,
            // no variable of the package. So is that of a `token`, which is
            // compiled here only (#25975).
            let scope = match crate::qualified::is_routine_scoped_package(
                crate::symbol::Symbol::intern(&self.current_package),
            ) {
                true => self.current_package.clone(),
                false => format!("{package}::&<anon>"),
            };
            let scope = ParamChunkScope {
                bound,
                natives: self.native_params(std::slice::from_ref(pd)),
                package,
                scope,
            };
            let defs = std::slice::from_ref(pd);
            let mut sigilless = Vec::new();
            Self::collect_signature_sigilless(defs, &mut sigilless);
            self.attach_param_chunks_with(defs, &sigilless, &scope);
        }
        pd.code.chunks()
    }

    fn attach_param_chunks_with(
        &self,
        param_defs: &[crate::ast::ParamDef],
        sigilless: &[String],
        package: &ParamChunkScope,
    ) {
        for (nth, pd) in param_defs.iter().enumerate() {
            if !pd.code.has_chunks() && Self::param_has_evaluated_exprs(pd) {
                // The `&name` parameters bound so far, this one included.
                let own_amps: Vec<&str> = param_defs[..=nth]
                    .iter()
                    .map(|pd| pd.name.as_str())
                    .filter(|name| name.starts_with('&'))
                    .collect();
                let inline_where = pd
                    .where_constraint
                    .as_deref()
                    .and_then(Self::inline_where_predicate_body);
                let default_chunk = pd
                    .default
                    .as_ref()
                    .filter(|d| !Self::is_bound_without_evaluation(d))
                    .map(|d| {
                        let compile = |body: &[Stmt]| {
                            self.compile_param_chunk(
                                body,
                                sigilless,
                                package,
                                &own_amps,
                                1,
                                pd.binds_default_container().then_some(&param_defs[..nth]),
                            )
                        };
                        let chunk = compile(&[Stmt::Expr(d.clone())]);
                        // The name of `:d(:$dir)` is a key, not a variable.
                        let reads_itself = !pd.name.is_empty()
                            && pd.sub_signature.is_none()
                            && !pd.sigilless
                            && !pd.name.starts_with(['@', '%', '*', '!', '.'])
                            && match pd.name.strip_prefix('&') {
                                Some(routine) => Self::names_routine(d, routine),
                                None => {
                                    chunk.code.free_var_syms.contains(&Symbol::intern(&pd.name))
                                }
                            };
                        match reads_itself {
                            true => compile(&Self::self_reading_default(
                                &pd.name,
                                pd.type_constraint.as_deref(),
                                d,
                            )),
                            false => chunk,
                        }
                    });
                let default_run = default_chunk
                    .as_ref()
                    .map(|chunk| crate::param_code::DefaultRun::of(chunk, pd))
                    .unwrap_or_default();
                let default_shares = default_chunk
                    .as_ref()
                    .map(|chunk| crate::param_code::default_shares(chunk, &param_defs[..nth]))
                    .unwrap_or_default();
                let where_chunk = pd.where_constraint.as_deref().map(|w| {
                    let body = inline_where
                        .clone()
                        .unwrap_or_else(|| Self::where_chunk_body(w));
                    self.compile_param_chunk(&body, sigilless, package, &own_amps, 0, None)
                });
                pd.code.fill_chunks(|| crate::param_code::ParamChunks {
                    where_inline_predicate: inline_where.is_some(),
                    where_int_compare: inline_where.as_deref().and_then(|body| {
                        crate::predicate_shape::TopicIntCompare::of_body(body, "_")
                    }),
                    where_placeholders: Self::where_placeholders(pd),
                    where_may_read_param: where_chunk
                        .as_ref()
                        .is_some_and(|chunk| crate::param_code::where_may_read_param(chunk, pd)),
                    where_chunk,
                    default_chunk,
                    default_run,
                    default_shares,
                    default_constant: match &pd.default {
                        Some(Expr::BareWord(name)) => self.compile_time_constant(name).cloned(),
                        _ => None,
                    },
                    shape_chunks: pd
                        .shape_constraints
                        .as_deref()
                        .unwrap_or_default()
                        .iter()
                        .map(|dim| {
                            (!matches!(dim, Expr::Whatever | Expr::HyperWhatever)).then(|| {
                                self.compile_param_chunk(
                                    &[Stmt::Expr(dim.clone())],
                                    sigilless,
                                    package,
                                    &own_amps,
                                    0,
                                    None,
                                )
                            })
                        })
                        .collect(),
                });
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                self.attach_param_chunks_with(nested, sigilless, package);
            }
        }
    }

    /// The placeholders a `where { ... }` block of `pd` names, those it
    /// assigns included, without their sigils.
    // Cost: O(n log n), n = size of the block.
    fn where_placeholders(pd: &crate::ast::ParamDef) -> Vec<String> {
        let Some(Expr::AnonSub { body, .. }) = pd.where_constraint.as_deref() else {
            return Vec::new();
        };
        let mut names: Vec<String> = Vec::new();
        for name in crate::ast::collect_placeholders(body)
            .iter()
            .chain(&crate::ast::collect_where_assign_placeholders(body))
        {
            let name = name.trim_start_matches(['$', '@', '%', '&']);
            if !names.iter().any(|seen| seen == name) {
                names.push(name.to_string());
            }
        }
        names
    }

    /// The statements the binder evaluates for a `where` clause: a block's own
    /// statements (its placeholders are bound in the env first), otherwise the
    /// clause as one expression statement — a value the binder smartmatches
    /// against, or a truthy result for a `.method` on the topic.
    pub fn where_chunk_body(where_expr: &Expr) -> Vec<Stmt> {
        match where_expr {
            // The block is called with the value under test, not run in place,
            // so that its write to `$_` finds no container.
            Expr::AnonSub {
                body,
                is_block: true,
                ..
            } if super::body_scans::writes_topic(body) => vec![Stmt::Expr(Expr::CallOn {
                target: Box::new(where_expr.clone()),
                args: vec![Expr::MethodCall {
                    target: Box::new(Expr::Var("_".to_string())),
                    name: crate::sym!("self"),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                }],
            })],
            Expr::AnonSub { body, .. } => {
                let mut body = body.clone();
                // An assignment statement leaves no value: the clause goes by
                // what it assigned.
                if let Some(Stmt::Assign {
                    name,
                    target_is_sigilless,
                    ..
                }) = body.last()
                {
                    let assigned = if *target_is_sigilless {
                        Expr::BareWord(name.clone())
                    } else {
                        crate::ast::signature_decl::declared_var_read(name)
                    };
                    body.push(Stmt::Expr(assigned));
                }
                body
            }
            expr => vec![Stmt::Expr(expr.clone())],
        }
    }

    /// The body of a `where` clause that is a one-argument WhateverCode over
    /// the topic (`where * < 100`, `where *.defined`): the statements the
    /// curried closure would run with its sole parameter `$_` bound. The
    /// binder binds `$_` to the value under test before running a `where`, so
    /// running this body answers the predicate directly — the same answer as
    /// building the closure and smartmatching the value against it, minus the
    /// closure creation and call on every check.
    fn inline_where_predicate_body(where_expr: &Expr) -> Option<Vec<Stmt>> {
        let built;
        let lambda = match where_expr {
            Expr::WhateverCurry(curried, ..) => {
                built = crate::whatever_curry::build_closure(curried);
                &built
            }
            other => other,
        };
        match lambda {
            Expr::Lambda {
                param,
                body,
                is_whatever_code: true,
                ..
            } if param == "_" => Some(body.clone()),
            _ => None,
        }
    }

    /// A default the binder binds as-is, never evaluating it
    /// (`Interpreter::eval_param_default`'s immutable-scalar-literal shortcut).
    fn is_bound_without_evaluation(default: &Expr) -> bool {
        crate::opcode::CompiledFunction::constant_default_value(default).is_some()
    }

    fn param_has_evaluated_exprs(pd: &crate::ast::ParamDef) -> bool {
        pd.where_constraint.is_some()
            || pd
                .default
                .as_ref()
                .is_some_and(|d| !Self::is_bound_without_evaluation(d))
            || pd.shape_constraints.as_ref().is_some_and(|s| !s.is_empty())
    }

    /// Every sigilless name the signature binds (`\x`), so a later parameter's
    /// expression reads `x` as that lexical rather than as a bareword call.
    fn collect_signature_sigilless(param_defs: &[crate::ast::ParamDef], out: &mut Vec<String>) {
        for pd in param_defs {
            if pd.sigilless && !pd.name.is_empty() {
                out.push(pd.name.clone());
            }
            for nested in [&pd.sub_signature, &pd.outer_sub_signature]
                .into_iter()
                .flatten()
            {
                Self::collect_signature_sigilless(nested, out);
            }
        }
    }

    /// Make `chunk`, the compiler of the default `body` of a raw parameter,
    /// give the container the default names, as the last expression of an
    /// `is raw` routine does (#25411). A read-only parameter, one of `earlier`
    /// or of a routine around the declaration, gives a read-only one.
    // Cost: O(p + r), p = parameters of `earlier`, r = the read-only
    // parameters around the declaration.
    fn keep_default_container(
        &self,
        chunk: &mut Compiler,
        earlier: &[crate::ast::ParamDef],
        body: &[Stmt],
    ) {
        let is_scalar = |pd: &crate::ast::ParamDef| {
            !pd.name.is_empty() && !pd.sigilless && !pd.name.starts_with(['@', '%', '&', '!', '.'])
        };
        let (readonly, writable): (Vec<_>, Vec<_>) = earlier
            .iter()
            .filter(|pd| is_scalar(pd))
            .partition(|pd| pd.traits.is_empty());
        // A parameter of a type that holds no list is bound to the value
        // itself, with no container around it.
        if let [Stmt::Expr(default)] = body
            && let Expr::Var(name) = default.peel_parens()
            && readonly.iter().any(|pd| {
                &pd.name == name
                    && !super::readonly_return_params::param_type_itemizes(
                        pd.type_constraint.as_deref(),
                    )
            })
        {
            return;
        }
        chunk.rw_tail = true;
        chunk.unit_tail_on_stack = true;
        chunk.raw_default_tail = true;
        chunk.readonly_return_params = self
            .readonly_scalar_params
            .iter()
            .chain(&self.enclosing_readonly_scalar_params)
            .filter(|name| {
                *name != "_" && !self.local_map.contains_key(name.as_str())
                    || self.readonly_scalar_params.contains(*name)
            })
            .filter(|name| !writable.iter().any(|pd| pd.name == **name))
            .cloned()
            .chain(readonly.iter().map(|pd| pd.name.clone()))
            .collect();
    }

    /// The chunk of the signature expression `body`. `call_frames` counts the
    /// call frames Raku runs it in on top of the routine's: one for a default,
    /// so that `callframe(1)` there is the routine itself. `raw_after` holds
    /// the parameters before the one whose default `body` is, if that one binds
    /// the container its default names.
    fn compile_param_chunk(
        &self,
        body: &[Stmt],
        sigilless: &[String],
        package: &ParamChunkScope,
        own_amps: &[&str],
        call_frames: u32,
        raw_after: Option<&[crate::ast::ParamDef]>,
    ) -> crate::opcode::CompiledDeclExpr {
        let mut chunk_compiler = self.new_decl_chunk_compiler();
        if let Some(earlier) = raw_after {
            self.keep_default_container(&mut chunk_compiler, earlier, body);
        }
        chunk_compiler.callframe_block_depth = call_frames;
        chunk_compiler
            .class_body_types
            .clone_from(&self.class_body_types);
        // A `where &ok` reads the enclosing `&ok` as a free variable, which
        // the owning closure then captures (`force_param_chunk_captures`).
        self.inherit_outer_code_var_names(&mut chunk_compiler);
        // A closure in the expression captures an `&h` parameter likewise.
        chunk_compiler
            .code
            .outer_code_var_names
            .extend(own_amps.iter().map(|name| (*name).to_string()));
        if super::outer_ref::names_outer_scope(body) {
            self.seed_param_chunk_scopes(&mut chunk_compiler, &package.bound);
        }
        self.inherit_our_beside_my(&mut chunk_compiler);
        for name in &package.bound {
            chunk_compiler.our_over_my.remove(name);
            chunk_compiler.my_over_our.remove(name);
        }
        // A bare `h()` reaches a `my &h` visible at the declaration exactly as
        // it would in the routine's body: as the `&h(...)` call (#22041).
        chunk_compiler.param_chunk_visible_amps = self.visible_amp_call_targets();
        // A `&h` parameter too, from its own default on.
        chunk_compiler
            .param_chunk_visible_amps
            .extend(own_amps.iter().map(|name| (*name).to_string()));
        // And a routine of the scopes around the declaration as the binding
        // the owner holds (`note_param_chunk_lexsubs`).
        chunk_compiler.enclosing_lexsubs = self.lexsubs_for_methods();
        if self.signature_holds_none {
            self.leave_out_mainline_lexsubs(&mut chunk_compiler.enclosing_lexsubs);
        }
        chunk_compiler.lexical_rules.clone_from(&self.lexical_rules);
        chunk_compiler.enclosing_package = Some(package.package.clone());
        chunk_compiler.set_current_package(package.scope.clone());
        // The caller's package is still the current one while it runs.
        chunk_compiler.code.package = Some(chunk_compiler.compile_time_package_sym());
        chunk_compiler.is_routine = true;
        chunk_compiler.lexically_in_routine = true;
        // It runs before the routine's code does, so a `return` has nothing to
        // leave.
        chunk_compiler.in_routine_entry_phaser = true;
        chunk_compiler.seed_enclosing_sigilless(sigilless);
        chunk_compiler
            .enclosing_sigilless
            .extend(self.sigilless_locals.iter().cloned());
        chunk_compiler
            .enclosing_sigilless
            .extend(self.enclosing_sigilless.iter().cloned());
        // The expression has no line marker of its own: it runs on the line of
        // the routine's declaration, as in rakudo (#24260).
        chunk_compiler.last_source_line = self.last_source_line;
        if let Some(line) = self.last_source_line {
            chunk_compiler.code.set_emit_line(line);
        }
        // The parameters, and the variables of the routines around the code,
        // are nearer than a variable of the module's with the same name, which
        // a by-name read would find first.
        self.hand_down_routine_scoped_names(&mut chunk_compiler);
        chunk_compiler
            .routine_scoped_names
            .extend(package.bound.iter().cloned());
        chunk_compiler
            .local_types
            .extend(package.natives.iter().cloned());
        // A block's variable is nearer than the package body's too.
        self.inherit_body_block_names(&mut chunk_compiler);
        let block_names = std::mem::take(&mut chunk_compiler.body_block_names);
        let hands_out_container = chunk_compiler.raw_default_tail;
        let my_over_our = sorted_symbols(&chunk_compiler.my_over_our);
        let our_over_my = sorted_symbols(&chunk_compiler.our_over_my);
        let routine_names = chunk_compiler.routine_scoped_names.clone();
        let (mut code, fns) = chunk_compiler.compile(body);
        code.my_over_our = my_over_our;
        code.our_over_my = our_over_my;
        code.in_signature = true;
        // What a closure in it calls is held by the routine as well.
        code.inherit_child_lexsub_refs();
        // The routine can write to the variable it takes the container of, so
        // it captures that variable as one it writes.
        if hands_out_container {
            for &sym in &code.free_var_syms {
                // The topic may be the routine's own.
                if sym != crate::symbol::wk::topic() && !code.free_var_writes.contains(&sym) {
                    code.free_var_writes.push(sym);
                }
            }
        }
        Self::note_routine_scoped_free(&mut code, &routine_names);
        code.body_block_free = code
            .free_var_syms
            .iter()
            .filter(|sym| !code.routine_scoped_free.contains(sym))
            .filter(|sym| sym.with_str(|name| block_names.contains(name)))
            .copied()
            .collect();
        code.package_homes = self.param_chunk_homes(&package.bound);
        crate::opcode::CompiledDeclExpr {
            code: std::sync::Arc::new(code),
            fns: std::sync::Arc::new(fns),
            reads_attributes: true,
        }
    }

    /// Put `chunk`, the compiler of a signature expression, in the scopes it is
    /// written in: the one of the parameters, `bound`, and those around `self`.
    // Cost: O(s + b), s = scopes around the declaration, b = `bound`.
    fn seed_param_chunk_scopes(&self, chunk: &mut Compiler, bound: &[String]) {
        chunk.enclosing_scopes = self.full_scope_chain();
        let signature: super::lex_scope::ScopeFrame =
            bound.iter().map(|name| (name.clone(), None)).collect();
        chunk.enclosing_scopes.push(std::rc::Rc::new(signature));
        chunk.enclosing_unit_root = self.unit_root_index();
        chunk.outer_write_names = std::sync::Arc::clone(&self.outer_write_names);
    }

    /// The `&name` bindings a bare `name(...)` call written here reaches
    /// ([`Compiler::amp_binding_state`] answers `Visible`), keyed `&name`.
    // Cost: O(n * (s + r)), n = visible `&` names, as `amp_binding_state`.
    fn visible_amp_call_targets(&self) -> std::collections::HashSet<String> {
        self.visible_code_var_names()
            .into_iter()
            .filter(|key| {
                key.strip_prefix('&')
                    .is_some_and(|name| self.amp_binding_state(name) == super::AmpBinding::Visible)
            })
            .collect()
    }

    /// Mark `child` -- the compiler of the routine that owns `param_defs` --
    /// as naming lexicals by string when an expression of the signature does
    /// (`$x = EVAL q[$t]`): the binder runs it over the routine's captures,
    /// which must hold what the string may name.
    // Cost: O(c), c = chunks in the signature.
    pub(super) fn note_param_chunks_naming_lexicals(
        child: &mut Compiler,
        param_defs: &[crate::ast::ParamDef],
    ) {
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            child.code.static_name_lookup |= chunk.code.static_name_lookup;
        });
    }

    /// The names an `EVAL` in the signature `param_defs` may use
    /// ([`crate::opcode::CompiledCode::eval_reachable_syms`]).
    // Cost: O(c + n), c = chunks in the signature, n = those names.
    pub fn param_chunk_eval_syms(param_defs: &[crate::ast::ParamDef]) -> Vec<Symbol> {
        let mut syms = Vec::new();
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            syms.extend(chunk.code.eval_reachable_syms());
        });
        syms
    }

    /// Make `child` -- the compiler of the routine or closure that owns
    /// `param_defs` -- capture every outer name the signature's precompiled
    /// chunks read (a `where &ok`, a default `= $fallback`). The chunks run in
    /// the env the binder prepares from that closure's captures, so a name
    /// only they read has to be captured like one the body reads; otherwise
    /// a closure that outlives its creating scope (`sub mk { my &ok = ...;
    /// sub ($x where &ok) { } }`) no longer sees it (#18570). Names the
    /// signature binds itself, and the topic, are not outer names.
    // Cost: O(c * f), c = chunks in the signature, f = free names per chunk.
    pub(super) fn force_param_chunk_captures(
        child: &mut Compiler,
        param_defs: &[crate::ast::ParamDef],
    ) {
        let mut bound: Vec<String> = Vec::new();
        Self::collect_signature_bound_names(param_defs, &mut bound);
        let mut reads: Vec<(Symbol, bool)> = Vec::new();
        Self::collect_param_chunk_reads(param_defs, &mut reads);
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            child.absorb_outer_captures(&chunk.code);
        });
        for (sym, writes) in reads {
            let skip = sym.with_str(|name| name == "_" || bound.iter().any(|b| b == name));
            if !skip {
                sym.with_str(|name| child.note_forced_outer_scalar_capture(name, writes));
            }
        }
        // `-> $t is raw = $_ { ... }` writes to the topic around the block; a
        // routine has its own.
        let topic = crate::symbol::wk::topic();
        let hands_out_topic = param_defs.iter().any(|pd| {
            pd.binds_default_container()
                && pd.code.chunks().is_some_and(|chunks| {
                    chunks
                        .default_chunk
                        .as_ref()
                        .is_some_and(|chunk| chunk.code.free_var_syms.contains(&topic))
                })
        });
        if hands_out_topic && !child.is_routine {
            child.note_forced_outer_scalar_capture("_", true);
        }
    }

    /// Make `child`, the compiler of the method or closure that owns
    /// `param_defs`, hold the bindings of the enclosing scopes' routines that
    /// the signature's chunks call.
    // Cost: O(c * r), c = chunks in the signature, r = routines they call.
    pub(super) fn note_param_chunk_lexsubs(
        child: &mut Compiler,
        param_defs: &[crate::ast::ParamDef],
    ) {
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            for name in &chunk.code.lexsub_refs {
                child.note_lexsub_ref(*name);
            }
        });
    }

    // Cost: O(p), p = the parameters, sub-signatures included.
    pub(super) fn collect_signature_bound_names(
        param_defs: &[crate::ast::ParamDef],
        out: &mut Vec<String>,
    ) {
        for pd in param_defs {
            if !pd.name.is_empty() {
                out.push(pd.name.clone());
                out.push(pd.storage_name().into_owned());
                out.push(pd.name.trim_start_matches('$').to_string());
            }
            for nested in pd.sub_signature.iter().chain(&pd.outer_sub_signature) {
                Self::collect_signature_bound_names(nested, out);
            }
        }
    }

    // Cost: O(c * f), as `force_param_chunk_captures`.
    pub(super) fn collect_param_chunk_reads(
        param_defs: &[crate::ast::ParamDef],
        out: &mut Vec<(Symbol, bool)>,
    ) {
        Self::visit_param_chunks(param_defs, &mut |chunk| {
            for sym in &chunk.code.free_var_syms {
                let writes = chunk.code.free_var_writes.contains(sym);
                if !out.iter().any(|(s, _)| s == sym) {
                    out.push((*sym, writes));
                }
            }
        });
    }

    /// Run `f` on each compiled `where`, default and shape expression of
    /// `param_defs`, sub-signatures included.
    // Cost: O(p) calls of `f`, p = the parameters' chunks.
    pub(super) fn visit_param_chunks(
        param_defs: &[crate::ast::ParamDef],
        f: &mut impl FnMut(&crate::opcode::CompiledDeclExpr),
    ) {
        let mut pending: Vec<&crate::ast::ParamDef> = param_defs.iter().rev().collect();
        while let Some(pd) = pending.pop() {
            if let Some(chunks) = pd.code.chunks() {
                chunks
                    .where_chunk
                    .iter()
                    .chain(chunks.default_chunk.iter())
                    .chain(chunks.shape_chunks.iter().flatten())
                    .for_each(&mut *f);
            }
            pending.extend(pd.sub_signature.iter().flatten().rev());
            pending.extend(pd.outer_sub_signature.iter().flatten().rev());
        }
    }
}

/// Record in `frame` each type a bare word of `code`, or of a closure in it,
/// names, each package its qualified names start with, the keys it reads ahead of
/// their enum, and in `over_terms` those spelled like a variable or a constant
/// around it. A key of an enum that a closure declares means that enum in the
/// closure only: `inside` are the closures around `code`, itself included.
// Cost: O(w * d + o), w = such words, d = declarations of the closures around
// them, o = ops of the code.
fn note_written_types(
    code: &crate::opcode::CompiledCode,
    inside: &[&crate::opcode::CompiledCode],
    frame: &mut super::lex_scope::ScopeFrame,
    over_terms: &mut std::collections::HashSet<String>,
) {
    let of_inner_enum = |word: &str| {
        inside
            .iter()
            .any(|closure| declares_enum_key(closure, word))
    };
    for (idx, registered) in &code.written_type_words {
        if let Some(word) = code.constants[*idx as usize].as_str() {
            let (word, _) = crate::value::missing_param::strip_type_smiley(word);
            if of_inner_enum(word) {
                continue;
            }
            let (registered, _) = crate::value::missing_param::strip_type_smiley(registered);
            frame.record_type(word, registered.to_string());
        }
    }
    // A closure around that has the key comes along, unless it is the one that
    // declares it further on.
    let around = inside.split_last().map_or(&[][..], |(_, around)| around);
    for key in &code.keys_read_ahead {
        let own = code.written_type_words.iter().find_map(|(idx, full)| {
            let word = code.constants[*idx as usize].as_str()?;
            (word == key.as_str()).then(|| full.split(['\0', ':']).next().unwrap_or_default())
        });
        if around.iter().any(|closure| {
            enums_with_key(closure, key.as_str()).any(|name| Some(name.as_str()) != own)
        }) {
            continue;
        }
        // Which enum has the key further out does not matter.
        frame.note_enum_key(key.as_str(), key.as_str().to_string());
        frame.reach_enum_key(key.as_str());
    }
    if !code.written_type_words.is_empty() {
        for op in &code.ops {
            if let crate::opcode::OpCode::GetBareWordOverScalar(idx, _) = op
                && let Some(word) = code.constants[*idx as usize].as_str()
                && !of_inner_enum(word)
            {
                over_terms.insert(word.to_string());
            }
        }
    }
    for (head, full) in &code.written_packages {
        frame.note_type_ahead(head.as_str(), None);
        frame.note_open_package(head.as_str(), full.as_str().to_string());
    }
    for closure in &code.closure_compiled_codes {
        let inside: Vec<_> = inside.iter().copied().chain([&**closure]).collect();
        note_written_types(closure, &inside, frame, over_terms);
    }
}

/// Whether `code` declares an enum with the key `word`.
// Cost: as `enums_with_key`.
fn declares_enum_key(code: &crate::opcode::CompiledCode, word: &str) -> bool {
    enums_with_key(code, word).next().is_some()
}

/// The names of the enums `code` declares that have the key `word`.
// Cost: O(d + k), d = declarations of the code, k = the keys of its enums.
fn enums_with_key<'a>(
    code: &'a crate::opcode::CompiledCode,
    word: &'a str,
) -> impl Iterator<Item = crate::symbol::Symbol> + 'a {
    code.stmt_pool.iter().filter_map(move |stmt| match stmt {
        crate::ast::Stmt::EnumDecl { name, variants, .. }
            if variants.iter().any(|(key, _)| key.as_str() == word) =>
        {
            Some(*name)
        }
        _ => None,
    })
}
