//! Named phases of `register_class_decl` (ADR-0019 D0): the class-body
//! statement walk — attribute pre-scan, the per-statement dispatch, and the
//! small statement arms (code aliases, proto methods, generic statements).
//! Pure mechanical extraction from `registration_class_decl.rs` — no
//! behavior change.

use super::registration_class_site::ClassBodyRun;
use crate::value::{FunctionDefHostExt};
use super::registration_class::AttrValidationCtx;
use super::*;
use crate::symbol::Symbol;

/// What a deferred `compose` hook queued by `apply_attribute_traits` must
/// fire on, once `run_pending_attr_composes` drains it (#8845). A `does`
/// mixin carrying a `compose` method can live in either of two places, per
/// real Rakudo's own composition protocol: mixed into the composing class's
/// `.HOW` meta-object (AttrX::Lazy's mechanism: `$class.HOW does
/// LazyAttributeContainerHOW`), or mixed directly into the attribute itself
/// (Attribute::Lazy's simpler mechanism: `$attr does Builder[$block]`, with
/// no `.HOW` involved — `Attribute` has a native no-op `compose(Mu $package)`
/// every attribute's own mixed-in override polymorphically replaces).
#[derive(Clone)]
pub(crate) enum PendingAttrCompose {
    How(String),
    Attribute(String, String),
}

/// Shared state of the class-body walk, passed by `&mut` to the per-statement
/// arms instead of threading the individual locals (ADR-0019 D0).
pub(super) struct ClassBodyCx<'a> {
    pub(super) name: &'a str,
    pub(super) is_hidden: bool,
    pub(super) class_is_rw: bool,
    pub(super) class_lang_rev: &'a str,
    pub(super) saved_package: String,
    pub(super) saved_env: crate::env::Env,
    pub(super) class_def: ClassDef,
    /// Attribute names declared directly in this class body combined with
    /// role-composed attributes: the full set of attributes valid for
    /// `$!attr` access.
    pub(super) class_own_attrs: HashSet<String>,
    /// Precompiled typed descriptor for each of this class body's own
    /// attributes (ADR-0019 D2b remainder), keyed by attribute name; see
    /// `class_body_has_decl`.
    pub(super) attr_decls: &'a [(Symbol, crate::opcode::CompiledAttrDecl)],
    /// See `ClassDeclModifiers::attr_type_aliases`.
    pub(super) attr_type_aliases: &'a [(String, String)],
    /// Precompiled runtime-resolved-name chunk for each top-level `method`/
    /// `submethod` declaration in the body (ADR-0019 D3-1), read by position
    /// via `method_name_chunk_idx`; see `class_body_method_decl`.
    pub(super) method_name_chunks: &'a [Option<crate::opcode::CompiledDeclExpr>],
    /// Precompiled typed mirror of each top-level `method`/`submethod`
    /// declaration in the body (ADR-0019 D3-7), read by position via
    /// `method_name_chunk_idx`; see `class_body_method_decl`.
    pub(super) method_decls: &'a [crate::opcode::CompiledMethodDecl],
    /// Cursor into `method_name_chunks`/`method_decls`, advanced by one on
    /// every method statement `class_body_method_decl` processes.
    pub(super) method_name_chunk_idx: usize,
    /// The ambient program-wide compiled-function pool (ADR-0019 D3-8b); see
    /// `ClassDeclModifiers::compiled_fns`.
    pub(super) compiled_fns: &'a crate::opcode::CompiledFns,
    /// The names of the whole body: a role the body composes (`also does`) may
    /// run its own before a declaration that stands further down.
    pub(super) body_names: &'a crate::opcode::ClassBodyNames,
    /// See [`super::registration_class::ClassDeclModifiers::is_hoisted_shell`].
    pub(super) is_hoisted_shell: super::registration_class::HoistedShell,
    /// Deferred `compose` hooks queued by `apply_attribute_traits` (#8845) —
    /// see `Interpreter::run_pending_attr_composes`.
    pub(super) pending_attr_composes: Vec<PendingAttrCompose>,
    /// Sigilless `constant NAME = TypeName` aliases declared in this body, as
    /// `(NAME, TypeName)`. A method's qualified private call may name its
    /// owner through one (`$o!NAME::meth`); the constant has not run yet when
    /// the method is validated, so the alias is read off the body.
    pub(super) type_aliases: Vec<(String, String)>,
    /// A re-entry of a declaration that keeps its registered type (#18070):
    /// only the body's per-entry statements run, and nothing is registered
    /// or written back to the class.
    pub(super) per_entry: bool,
    /// Whether this run gives the class-level attributes (`my $.x = 1`) their
    /// initial values again ([`ClassBodyRun::Reentered`]).
    pub(super) resets_class_level_attrs: bool,
    /// The in-place registration of a nested declaration whose compile-time
    /// shell already ran the attribute traits it could (#21944): see
    /// `Registry::nested_shell_attr_traits`.
    pub(super) traits_ran_in_shell: bool,
}

impl ClassBodyCx<'_> {
    pub(super) fn attr_ctx(&self) -> AttrValidationCtx<'_> {
        AttrValidationCtx {
            attrs: &self.class_own_attrs,
            pkg_name: self.name,
            pkg_kind: "class",
        }
    }
}

/// The sigilless `constant NAME = TypeName` aliases a class body declares, as
/// `(NAME, TypeName)` -- see [`ClassBodyCx::type_aliases`].
// Cost: O(n), n = ops in the body plan.
pub(super) fn body_type_aliases(body_plan: &[crate::opcode::ClassBodyOp]) -> Vec<(String, String)> {
    body_plan
        .iter()
        .filter_map(|op| match op {
            crate::opcode::ClassBodyOp::Other {
                raw:
                    Stmt::VarDecl {
                        name,
                        expr: Expr::BareWord(target),
                        ..
                    },
                ..
            } if !name.starts_with(['$', '@', '%', '&']) => {
                Some((name.to_string(), target.to_string()))
            }
            _ => None,
        })
        .collect()
}

/// Whether a body-walk arm falls through to the per-statement registry
/// re-publication tail or skips it (the arm executed a `continue` in the
/// original single-function walk).
pub(super) enum ClassBodyFlow {
    RunTail,
    SkipTail,
}

/// A collected class-body-scoped LEAVE phaser (`will leave { ... }`),
/// carrying both its raw inner body (the pre-D6-3d execution source) and its
/// precompiled chunk (ADR-0019 D6-3c/d) — see `run_class_body_leave_phasers`.
pub(super) struct ClassBodyLeavePhaser {
    pub(super) body: Vec<Stmt>,
    pub(super) chunk: Option<crate::opcode::CompiledDeclExpr>,
}

impl ClassBodyCx<'_> {
    /// Whether running `op`, the next one of the walk, cannot change the class
    /// definition the walk builds: a line marker, or a method whose
    /// declaration delegates nothing (`handles`) and runs no user trait. The
    /// method itself goes into the registry's method table directly.
    // Cost: O(t), t = traits of the method.
    fn op_leaves_class_def(&self, op: &crate::opcode::ClassBodyOp) -> bool {
        match op {
            crate::opcode::ClassBodyOp::Other {
                raw: Stmt::SetLine(..),
                ..
            } => true,
            crate::opcode::ClassBodyOp::Method => self
                .method_decls
                .get(self.method_name_chunk_idx)
                .is_some_and(|decl| {
                    decl.name_expr.is_none()
                        && decl.handles.is_empty()
                        && decl.custom_traits.iter().all(|(name, _)| name.starts_with("__"))
                }),
            _ => false,
        }
    }
}

impl Interpreter {
    /// Execute the class body: make the class package current, walk every
    /// op in `body_plan` through the per-statement arms, then fire LEAVE
    /// phasers, persist class-body statics, and restore the enclosing
    /// package/lexical scope. Returns the final `ClassDef`.
    ///
    /// `body_plan` (ADR-0019 D6-3a-d) is the sole driver of this walk as of
    /// D6-4 — there is no separate raw `Vec<Stmt>` to zip it against any
    /// more. It is already `SyntheticBlock`-flattened and carries nested-sub
    /// `has` declarations as trailing `Attr` ops (`crate::opcode::class_body_plan`),
    /// so it needs no further preprocessing here. A registration path with
    /// no compiled plan (role-pun/mixin synthesis, `augment class`) passes
    /// an empty `body_plan`, and the loop below simply does nothing.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn run_class_body(
        &mut self,
        name: &str,
        class_def: ClassDef,
        is_hidden: bool,
        class_is_rw: bool,
        class_lang_rev: &str,
        own_attribute_names: &[Symbol],
        attr_decls: &[(Symbol, crate::opcode::CompiledAttrDecl)],
        attr_type_aliases: &[(String, String)],
        method_name_chunks: &[Option<crate::opcode::CompiledDeclExpr>],
        method_decls: &[crate::opcode::CompiledMethodDecl],
        declared_static_names: &[Symbol],
        body_names: &crate::opcode::ClassBodyNames,
        nested_decl_names: &[Symbol],
        compiled_fns: &crate::opcode::CompiledFns,
        body_plan: &[crate::opcode::ClassBodyOp],
        is_hoisted_shell: super::registration_class::HoistedShell,
        body_run: ClassBodyRun,
        traits_ran_in_shell: bool,
        also: &mut crate::vm::vm_class_traits::AlsoTraits<'_>,
    ) -> Result<ClassDef, RuntimeError> {
        let per_entry = body_run != ClassBodyRun::Registers;
        // Read before the body changes the package and scope.
        let defer_class_subs =
            !per_entry && !is_hoisted_shell.is_shell() && self.class_body_subs_may_defer();
        let saved_package = self.current_package();
        let saved_env = self.env.clone();
        // The body's lexical effects are kept on purpose (a class-scoped `my`
        // may be read by a later method), but the *topic* is not one of
        // them: each statement publishes its value through `$_` (mirroring
        // `compile_unit`'s tail-statement-becomes-topic treatment, meant for
        // a real routine/mainline return path), and class registration can
        // happen inside a `with`/`given` block, so the topic is restored
        // once the body has finished running — same fix already applied to
        // role/augment deferred-body execution in
        // `registration_class_compose_body.rs`/`registration_class_augment.rs`.
        let saved_topic = self.env.get("_").cloned();
        self.set_current_package(name.to_string());
        // An enum key declared in a class body is lexical to that class.  In
        // particular, two classes may each declare an `Error` member without
        // poisoning either class's bare `Error` term.
        self.types.push_enum_scope();
        // `$?CLASS` names this class only inside its body (ADR-12529): its
        // frame record is undone when the body finishes (ADR-14843).
        let fixtures_mark = self.begin_class_scope(Symbol::intern(name));
        // A body run again (a `my class` in a routine, per entry) declares its
        // `my`s afresh: the statics a previous run persisted must not answer a
        // read of this run's body, which `package_scope_lexical` consults
        // before the env its declarations write (#18088). The body's own exit
        // persists them again (`persist_class_body_statics`).
        self.lexicals.forget_persisted_class_body_statics(name, declared_static_names);
        // The set of attributes valid for $!attr access: names declared
        // directly in this class body (precomputed by the compiler at plan
        // lowering, ADR-0019 D2a — `own_attribute_names` already covers the
        // flattened top level plus any `has` nested inside a body `sub`)
        // combined with role-composed attributes already in class_def.attributes.
        let mut class_own_attrs: HashSet<String> = class_def
            .attributes
            .iter()
            .map(|a| a.name.clone())
            .collect();
        class_own_attrs.extend(own_attribute_names.iter().map(|s| s.resolve()));
        let mut cx = ClassBodyCx {
            name,
            is_hidden,
            class_is_rw,
            class_lang_rev,
            saved_package,
            saved_env,
            class_def,
            class_own_attrs,
            attr_decls,
            attr_type_aliases,
            method_name_chunks,
            method_decls,
            method_name_chunk_idx: 0,
            compiled_fns,
            body_names,
            is_hoisted_shell,
            pending_attr_composes: Vec::new(),
            type_aliases: body_type_aliases(body_plan),
            per_entry,
            resets_class_level_attrs: body_run == ClassBodyRun::Reentered,
            traits_ran_in_shell,
        };
        // The keys `publish_class_body_op` diffs after a `use`/`import` op, to
        // tell the routines the statement installed. A per-entry run publishes
        // nothing, so it skips this snapshot, whose size is every routine of
        // the program (#17639), as does a body without such an op (#18003).
        let saved_functions_keys: HashSet<String> = if per_entry
            || !body_plan.iter().any(crate::runtime::registration_class_body_tail::class_body_op_publishes_routines)
        {
            HashSet::new()
        } else {
            self.types.routines()
                .functions
                .keys_materialized()
                .map(|k| k.resolve())
                .collect()
        };
        // Hoist every `sub` this class body declares before running any of
        // its statements — Raku hoists a `sub`'s name to the top of its
        // enclosing scope at compile time regardless of what kind of scope
        // that is, so a class-body statement above the `sub`'s textual
        // position must already be able to call it (`Compiler::hoist_sub_decls`
        // does the same for a compilation unit's own top level, ADR-0041 §9).
        // `hoist_chunk` only *registers* the routine — it never runs the
        // routine's body — so pre-running it here is safe: the sub's own
        // in-sequence `chunk`, unmarked, still executes at its normal walk
        // position below and is what a later BEGIN-time reference sees as
        // "reached" (`mark_hoisted_decl_reached`).
        for op in body_plan {
            if let crate::opcode::ClassBodyOp::ClassSub {
                hoist_chunk: Some(chunk),
                ..
            } = op
            {
                self.run_class_sub_chunk(defer_class_subs, chunk, |this| {
                    this.run_compiled_block_raw(&chunk.code, &chunk.fns)
                })?;
            }
        }
        // LEAVE phasers declared at class-body scope (e.g. via
        // `my $x will leave { ... }`) must fire when the class body is left,
        // i.e. once all body statements have been processed. Collect them here
        // and run them (LIFO) after the loop instead of executing them inline.
        let mut class_leave_phasers: Vec<ClassBodyLeavePhaser> = Vec::new();
        // The whole walk below (the per-op loop, LEAVE phasers, statics) is
        // wrapped in this closure purely so every early exit -- success OR
        // any `?`-propagated error from deep inside a single op (a qualified
        // private-method-access check, an attribute validation, a duplicate
        // method definition, ...) -- funnels through ONE unconditional
        // cleanup below instead of relying on every call site to remember to
        // restore `current_package`/`env` itself before returning `Err`.
        // Without this, an error thrown midway (e.g. `validate_private_access_in_stmts`
        // rejecting a qualified private call to a not-yet-registered nested
        // class during a hoisted forward-reference shell's registration --
        // `t/nested-trusts-decl-qualifies-sibling-class-names.t`) left the
        // `self.set_current_package(name.to_string())` from the top of this
        // function permanently in effect: `exec_register_decl_op` swallows
        // the error for a hoisted shell and carries on, but the
        // interpreter's runtime package stayed wrongly set to this class for
        // the rest of the compilation unit, silently mis-qualifying every
        // class registered afterward (`Plain` inside `Outer.new()!Inner::secret()`'s
        // enclosing file reported `Outer::Plain` instead of `Plain`).
        self.lexicals
            .nested_capture_owners
            .push(Symbol::intern(name));
        let outer_role_arguments = self.narrow_role_body_arguments(cx.body_names);
        self.publish_role_body_arguments(name);
        // Whether the registry lacks something the walk put in `class_def`: the
        // table is published again only then, not after every op.
        let mut unpublished = true;
        // A constant of the body marks its name read-only until the body ends:
        // the mark is by name, and `$z` after the class is another variable.
        let readonly_scope = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        let walk_result: Result<(), RuntimeError> = (|| {
            for op in body_plan {
                if cx.per_entry
                    && !matches!(
                        op,
                        crate::opcode::ClassBodyOp::LeavePhaser { .. }
                            | crate::opcode::ClassBodyOp::ClassSub { .. }
                            | crate::opcode::ClassBodyOp::Other { .. }
                    )
                {
                    if let crate::opcode::ClassBodyOp::Attr { name, sigil } = op
                        && cx.resets_class_level_attrs
                    {
                        self.reset_class_level_attr(&cx, *name, *sigil)?;
                    }
                    continue;
                }
                let leaves_class_def = cx.op_leaves_class_def(op);
                match op {
                    crate::opcode::ClassBodyOp::LeavePhaser { chunk, raw } => {
                        let Stmt::Phaser { body, .. } = raw else {
                            unreachable!("LeavePhaser op's raw statement must be Stmt::Phaser");
                        };
                        class_leave_phasers.push(ClassBodyLeavePhaser {
                            body: body.clone(),
                            chunk: chunk.clone(),
                        });
                        continue;
                    }
                    crate::opcode::ClassBodyOp::Attr { name, sigil } => {
                        if matches!(
                            self.class_body_has_decl(&mut cx, *name, *sigil)?,
                            ClassBodyFlow::SkipTail
                        ) {
                            unpublished = true;
                            continue;
                        }
                    }
                    crate::opcode::ClassBodyOp::Method => {
                        self.class_body_method_decl(&mut cx)?;
                    }
                    crate::opcode::ClassBodyOp::Does {
                        name: role_name,
                        args,
                    } => {
                        if matches!(
                            self.class_body_does_decl(&mut cx, *role_name, args.as_deref())?,
                            ClassBodyFlow::SkipTail
                        ) {
                            unpublished = true;
                            continue;
                        }
                    }
                    crate::opcode::ClassBodyOp::AlsoIs {
                        name: written,
                        has_argument,
                    } => {
                        self.run_also_trait(name, written.as_str(), *has_argument, also)?;
                        if let Some(updated) = self.types.registry().classes.get(name).cloned() {
                            cx.class_def = updated.into_value();
                        }
                    }
                    // our &baz ::= &bar  — alias a method under a new name
                    crate::opcode::ClassBodyOp::CodeAlias { chunk, raw } => {
                        self.class_body_code_alias(&mut cx, raw, chunk.as_ref())?;
                    }
                    crate::opcode::ClassBodyOp::ProtoMethod { raw, .. } => {
                        self.class_body_proto_method_decl(&mut cx, raw)?;
                    }
                    crate::opcode::ClassBodyOp::TokenRule { plan } => {
                        let captured_body =
                            self.token_body_with_qq_thunks(&plan.raw_body, &plan.qq_thunk_chunks)?;
                        let with_lexicals = self.token_body_with_body_lexicals(
                            captured_body.as_deref().unwrap_or(&plan.raw_body),
                            declared_static_names,
                        );
                        let body = with_lexicals
                            .as_deref()
                            .or(captured_body.as_deref())
                            .unwrap_or(&plan.raw_body);
                        // A body's `my token` is its lexical, not a method, and
                        // so is its `our token` (#24695).
                        let register = if plan.is_my || plan.is_our {
                            Self::register_lexical_token_decl
                        } else {
                            Self::register_token_decl
                        };
                        register(
                            self,
                            plan.name.as_str(),
                            &plan.params,
                            &plan.param_defs,
                            body,
                            plan.multi,
                            plan.source_line,
                        )?;
                        // A nested `my grammar` the rule names (`<.In::t>`)
                        // stays reachable after the body's scope (#21471).
                        self.note_token_lexical_types(&plan.raw_body);
                        if plan.is_our {
                            self.note_our_token(plan.name.as_str());
                        }
                        // `my token ALPHA is export(:UC)` in a grammar body
                        // exports like a top-level one (#21393, US-ASCII).
                        if plan.is_export {
                            self.export_token_decl(plan.name.as_str(), &plan.export_tags, plan.is_my);
                        }
                        self.apply_regex_is_traits(super::regex_traits::TraitedRegex {
                            name: plan.name.as_str(),
                            body: &plan.raw_body,
                            source_line: plan.source_line,
                            traits: &plan.custom_traits,
                        })?;
                    }
                    crate::opcode::ClassBodyOp::ClassSub {
                        chunk: Some(chunk),
                        raw,
                        is_compile_time_phaser,
                        ..
                    } if defer_class_subs => {
                        self.run_class_sub_chunk(true, chunk, |this| {
                            this.class_body_other_stmt(
                                &mut cx,
                                raw,
                                Some(chunk),
                                *is_compile_time_phaser,
                            )
                        })?;
                    }
                    // A line marker declares nothing: it only says where the
                    // next statement is.
                    crate::opcode::ClassBodyOp::Other {
                        chunk,
                        raw: raw @ Stmt::SetLine(..),
                        ..
                    } => {
                        self.run_class_body_chunk_or_raw(
                            chunk.as_ref(),
                            std::slice::from_ref(raw),
                        )?;
                    }
                    crate::opcode::ClassBodyOp::ClassSub {
                        chunk,
                        raw,
                        is_compile_time_phaser,
                        ..
                    }
                    | crate::opcode::ClassBodyOp::Other {
                        chunk,
                        raw,
                        is_compile_time_phaser,
                        ..
                    } => {
                        self.class_body_other_stmt(
                            &mut cx,
                            raw,
                            chunk.as_ref(),
                            *is_compile_time_phaser,
                        )?;
                    }
                }
                if !cx.per_entry && (unpublished || !leaves_class_def) {
                    self.publish_class_body_op(&cx, op, &saved_functions_keys);
                    unpublished = false;
                }
            }
            // Rakudo specializes a role (running a user `specialize` mixed into
            // its HOW) before the role's attributes compose into the class, so
            // the hook can prepare the class HOW the attributes' `compose`
            // relies on (AttrX::Mooish mixes its ClassHOW role in there).
            // Once per class, at its real declaration: a forward or nested
            // shell's run would call the hook a second time, and a hook that
            // mixes a `compose` override into the class HOW (Method::Also's
            // `is also` on a class that does a role with an alias) would then
            // count as present before the class's own traits ran, so the
            // real declaration never queued the compose.
            if !cx.per_entry && cx.is_hoisted_shell.is_shell() {
                self.types.registry_mut()
                    .pending_role_specialize
                    .retain(|(class, _, _)| class != cx.name);
            }
            if !cx.per_entry {
                if !cx.is_hoisted_shell.is_shell() && !self.class_how_compose_hook(cx.name) {
                    self.drive_role_how_specialize(cx.name)?;
                }
                self.queue_role_attribute_composes(&mut cx, own_attribute_names);
                self.run_pending_attr_composes(&mut cx)?;
            }
            self.run_class_body_leave_phasers(&cx, &class_leave_phasers)?;
            self.persist_class_body_statics(&cx, declared_static_names, nested_decl_names);
            self.restore_class_body_our_aliases(&cx, body_plan);
            self.restore_nested_type_short_names(&cx);
            Ok(())
        })();
        drop(readonly_scope);
        // Unconditional cleanup (see the comment above `walk_result`): restore
        // the interpreter's runtime package no matter how the walk ended.
        self.lexicals.nested_capture_owners.pop();
        self.lexicals.role_body_arguments = outer_role_arguments;
        self.types.pop_enum_scope();
        if walk_result.is_err() {
            self.forget_hoisted_class_subs(body_plan);
        }
        self.set_current_package(cx.saved_package.clone());
        if let Err(e) = walk_result {
            // Mirror the class_own_attrs/BUILD-TWEAK early-return precedent
            // above: an aborted class body also rolls back any lexical env
            // mutations the partial walk made, not just the package.
            self.env = cx.saved_env.clone();
            self.end_scoped_fixtures(fixtures_mark);
            return Err(e);
        }
        // Restore the borrowed topic (see `saved_topic` above) now that the
        // body has finished running successfully; the error path above
        // already restores it as part of reverting the whole env.
        match saved_topic {
            Some(topic) => self.env.insert("_".to_string(), topic),
            None => self.env.remove("_"),
        };
        self.end_scoped_fixtures(fixtures_mark);
        Ok(cx.class_def)
    }

    /// Fire the `compose` hooks `apply_attribute_traits` queued while
    /// processing this class body's `has` declarations (#8845), now that
    /// every class-body statement -- attributes AND methods -- has
    /// registered. Mirrors the EXPORTHOW/DECLARE `pending_class_compose`
    /// drain in `vm_typedecl_ops.rs`: re-reads the owner's current HOW from
    /// the registry at call time (rather than the value captured when the
    /// mixin first happened) so a `compose` call after further mixins still
    /// sees the fully-composed HOW.
    fn run_pending_attr_composes(&mut self, cx: &mut ClassBodyCx<'_>) -> Result<(), RuntimeError> {
        self.run_attr_composes(std::mem::take(&mut cx.pending_attr_composes))?;
        if let Some(updated) = self.types.registry().classes.get(cx.name).cloned() {
            cx.class_def = updated.into_value();
        }
        Ok(())
    }

    /// Fire the queued `compose` hooks `pending`, each with its owner as the
    /// package (see [`Self::run_pending_attr_composes`]).
    // Cost: O(p) hook calls, p = pending hooks.
    pub(super) fn run_attr_composes(
        &mut self,
        pending: Vec<PendingAttrCompose>,
    ) -> Result<(), RuntimeError> {
        let mut hooked: Vec<String> = Vec::new();
        for pending in pending {
            // Real Rakudo hides a public attribute's auto-generated accessor
            // from `.^method_table` only up to the point a `compose`
            // override's own `callsame` reaches the native step that installs
            // it (verified against `raku`: `$package.^method_table<foo>:exists`
            // is False right before `callsame` and True right after, within
            // the SAME compose call). mutsu mirrors that for `$class.HOW`-level
            // hooks: the accessors are hidden from the start of the hook call
            // until its `callsame` reaches the native ClassHOW `compose` arm,
            // which lifts the gate (#8836's own case is the conflict/existence
            // checks AttrX::Lazy-shaped modules run ahead of `callsame`). An
            // attribute's own hook hides the accessors that are not composed
            // yet (`attribute_compose.rs`).
            let (owner, receiver, gate_accessors) = match &pending {
                PendingAttrCompose::How(owner) => {
                    let Some(how_val) = self.types.registry().class_how_values.get(owner).cloned() else {
                        continue;
                    };
                    (owner.clone(), how_val, true)
                }
                PendingAttrCompose::Attribute(owner, attr_name) => {
                    let Some(attr_val) = self
                        .types.registry()
                        .class_attribute_trait_objects
                        .get(&(owner.clone(), attr_name.clone()))
                        .cloned()
                    else {
                        continue;
                    };
                    (owner.clone(), attr_val, false)
                }
            };
            let type_obj = Value::package(Symbol::intern(&owner));
            if gate_accessors {
                self.types.classes_composing_accessors.insert(owner.clone());
            }
            if let PendingAttrCompose::Attribute(_, attr) = &pending {
                self.hide_accessors_from(&owner, attr, &hooked);
                hooked.push(attr.clone());
            }
            let result = self.call_method_with_values(receiver, "compose", vec![type_obj]);
            if let PendingAttrCompose::Attribute(..) = &pending {
                self.types.attributes_to_compose.pop();
            }
            if gate_accessors {
                self.types.classes_composing_accessors.remove(&owner);
                self.types.registry_mut().attr_trait_composed.insert(owner);
            }
            result?;
        }
        Ok(())
    }

    /// Run a class-body statement's side effects, using its precompiled
    /// `body_plan` chunk (ADR-0019 D6-3d) when available instead of
    /// on-the-fly compiling `stmts` via `run_block_raw` on every
    /// registration. Falls back to `run_block_raw(stmts)` for a statement
    /// kind D6-3b/c never compiles a chunk for (`token`/`rule`, the
    /// ADR-0009 carve-out) or a registration path with no compiled plan at
    /// all (role-pun/mixin synthesis, `augment class`).
    /// Whether the class body about to run belongs to the cache-served
    /// mainline whose registrations defer, at that unit's top level: its
    /// `sub`s may then defer too (ADR-21203 amendment A2.2).
    // Cost: O(1).
    fn class_body_subs_may_defer(&self) -> bool {
        self.module.registration_deferral.as_ref().is_some_and(|ctx| {
            ctx.class_sub_chunk.is_none()
                && self.current_code == Arc::as_ptr(&ctx.code) as usize
                && self.at_unit_top_level_for_deferral()
        })
    }

    /// Run `f`, which runs the class-body `sub` chunk `chunk`, with that chunk
    /// marked as one whose registration may defer when `defer` holds.
    // Cost: O(1) plus `f`.
    fn run_class_sub_chunk<T>(
        &mut self,
        defer: bool,
        chunk: &crate::opcode::CompiledDeclExpr,
        f: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        let marked = defer
            && self.module.registration_deferral.as_mut().is_some_and(|ctx| {
                ctx.class_sub_chunk = Some((chunk.code.clone(), chunk.fns.clone()));
                true
            });
        let result = f(self);
        if marked && let Some(ctx) = self.module.registration_deferral.as_mut() {
            ctx.class_sub_chunk = None;
        }
        result
    }

    pub(super) fn run_class_body_chunk_or_raw(
        &mut self,
        chunk: Option<&crate::opcode::CompiledDeclExpr>,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        // The subs of the body keep their variables in the package store, as
        // those of a module body.
        let unit_keys = self.module.enter_package_of_unit();
        let result = if let Some(chunk) = chunk {
            // The program's start collected these names from the code it holds,
            // which does not include a class body's.
            if !chunk.code.needs_cell_escaping_our_sub.is_empty() {
                self.collect_escaping_our_lexical_names(&chunk.code);
            }
            self.run_compiled_block_raw(&chunk.code, &chunk.fns)
        } else {
            self.run_block_raw(stmts)
        };
        self.module.leave_package_of_unit(unit_keys);
        result
    }

    /// `our &baz ::= &bar` in a class body — alias a method under a new name.
    fn class_body_code_alias(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        stmt: &Stmt,
        chunk: Option<&crate::opcode::CompiledDeclExpr>,
    ) -> Result<(), RuntimeError> {
        let Stmt::VarDecl {
            name: var_name,
            expr: Expr::CodeVar(source_name),
            ..
        } = stmt
        else {
            unreachable!("class_body_code_alias called on a non-CodeVar VarDecl");
        };
        let alias = var_name.trim_start_matches('&').to_string();
        // The `Option<Vec<MethodDef>>` must be bound to an owned local before
        // the `if let` so the `self.registry()` read guard drops before
        // `self.registry_mut()` below -- otherwise this is a same-thread
        // recursive `RwLock` acquisition (the R8 hazard: `if let Some(x) =
        // self.registry()....cloned() { ... self.registry_mut() ... }`).
        let overloads = self.types.registry().user_method_overloads(cx.name, source_name);
        if let Some(overloads) = overloads {
            self.types.registry_mut().set_user_methods(
                Symbol::intern(cx.name),
                Symbol::intern(&alias),
                overloads.to_vec(),
            );
        }
        // Also execute the statement so the code variable is set
        self.types.registry_mut()
            .classes
            .insert(cx.name.to_string(), cx.class_def.clone().into());
        self.types.registry_mut()
            .sync_accessor_entries(Symbol::intern(cx.name));
        self.run_class_body_chunk_or_raw(chunk, std::slice::from_ref(stmt))?;
        for outer_name in cx.saved_env.keys() {
            let class_scoped_name = crate::qualified::qualified_text(cx.name, outer_name)
                .as_str()
                .to_string();
            if let Some(updated) = self.env.get(&class_scoped_name).cloned() {
                self.env.insert_sym(*outer_name, updated);
            }
        }
        if let Some(updated) = self.types.registry().classes.get(cx.name).cloned() {
            cx.class_def = updated.into_value();
        }
        Ok(())
    }

    /// `proto method` declaration in a class body.
    fn class_body_proto_method_decl(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        stmt: &Stmt,
    ) -> Result<(), RuntimeError> {
        self.register_proto_method_decl(cx.name, cx.name, stmt, Some(cx.compiled_fns))?;
        self.adopt_attributes_added_by_traits(cx);
        Ok(())
    }

    /// The routine a `proto method` declaration `stmt` makes, whose body sees
    /// the lexicals of `lexical_package`.
    // Cost: O(p + b), p = parameters, b = size of the body.
    pub(super) fn proto_method_def(&self, lexical_package: &str, stmt: &Stmt) -> Option<FunctionDef> {
        let Stmt::ProtoDecl {
            name: proto_name,
            param_defs,
            return_type,
            body: proto_body,
            trait_args,
            custom_traits,
            is_hidden_from_backtrace,
            is_method: true,
            ..
        } = stmt
        else {
            return None;
        };
        let effective_param_defs =
            crate::method_signature_shared::effective_method_param_defs(param_defs, false);
        let effective_params: Vec<String> = effective_param_defs
            .iter()
            .map(|p| p.name.clone())
            .collect();
        // A proto a slang's action worked on at parse time keeps that
        // object's cell (ADR-19903, #19949).
        let cell = crate::runtime::minted_meta_objects::adopted_routine_cell(trait_args)
            .unwrap_or_default();
        cell.note_declared_traits(
            custom_traits.iter().map(String::as_str),
            *is_hidden_from_backtrace,
            None,
        );
        Some(FunctionDef {
            is_cached: false,
            package: Symbol::intern(lexical_package),
            name: *proto_name,
            params: effective_params.into(),
            param_defs: effective_param_defs.into(),
            body: proto_body.clone(),
            is_test_assertion: false,
            is_hidden_from_backtrace: false,
            is_rw: false,
            is_raw: false,
            declarator: crate::ast::RoutineDeclarator::Method,
            empty_sig: false,
            is_stub: crate::runtime::registration::is_stub_routine_body(proto_body),
            return_type: return_type.clone(),
            is_default: false,
            deprecated_message: None,
            op_prec: None,
            source_file: self.current_source_file(),
            source_line: None,
            decl_order: crate::runtime::resolution::next_decl_order(),
            scope_depth: 0,
            is_multi_rule: false,
            parse_order: None,
            compiled: Default::default(),
            dispatchee_host: Default::default(),
            body_fp_cache: std::sync::OnceLock::new(),
            captured_readonly_host: Default::default(),
            body_facts_cache: std::sync::OnceLock::new(),
            composed_role: None,
            routine_host: crate::value::routine_cell_slot(cell),
        })
    }

    /// Install a `proto method` as the dispatcher of `owner`'s `NAME`
    /// candidates -- the class's own, or a composed role's (the composing
    /// class owns the copy).
    pub(super) fn register_proto_method_decl(
        &mut self,
        owner: &str,
        // The package whose lexicals the proto body sees: the class itself for
        // its own proto, the declaring ROLE for a proto composed from one (its
        // `sub helper`s live there).
        lexical_package: &str,
        stmt: &Stmt,
        compiled_fns: Option<&crate::opcode::CompiledFns>,
    ) -> Result<(), RuntimeError> {
        let fdef = self.proto_method_def(lexical_package, stmt);
        let (Some(fdef), Stmt::ProtoDecl {
            name: proto_name,
            param_defs,
            return_type,
            body: proto_body,
            is_export,
            export_tags,
            trait_args,
            is_hidden_from_backtrace,
            is_method: true,
            ..
        }) = (fdef, stmt)
        else {
            unreachable!("class_body_proto_method_decl called on a non-proto-method statement");
        };
        let method_name = proto_name.resolve();
        let proto_params = fdef.params.clone();
        let proto_param_defs = fdef.param_defs.clone();
        let proto_cell = fdef.routine_cell().clone();
        // The body the main pass compiled in the class's lexical context (its
        // `use`d routines); without it `run_proto_method` compiles one from the
        // AST with no enclosing scope.
        let main_pass_body = compiled_fns.and_then(|fns| {
            let key = crate::compiler::method_body_key(
                owner,
                &method_name,
                param_defs,
                proto_body,
            );
            fns.get(&key).map(|cf| (cf.code.clone(), cf.compiled_fns.clone()))
        });
        // A proto composed from a role: the body the role's own main pass
        // compiled (see `role_body_deferred_proto_method`).
        let main_pass_body = main_pass_body.or_else(|| {
            (lexical_package != owner)
                .then(|| {
                    self.types.registry()
                        .get_proto_compiled(lexical_package, &method_name)
                })
                .flatten()
        });
        self.types.registry_mut()
            .set_proto_method(owner, &method_name, fdef);
        if let Some(compiled) = main_pass_body {
            self.types.registry_mut()
                .set_proto_compiled(owner, &method_name, compiled);
        }
        if *is_hidden_from_backtrace {
            self.types.registry_mut()
                .mark_proto_method_hidden(owner, &method_name);
        }
        if *is_export && !self.module.suppress_exports {
            let tags = if export_tags.is_empty() {
                vec!["DEFAULT".to_string()]
            } else {
                export_tags.clone()
            };
            self.register_exported_operator_method_sub(
                owner,
                &method_name,
                &proto_param_defs,
                tags,
            );
        }
        // A proto composed from a role had its traits applied once, when the
        // role declared it, with `$*PACKAGE` the role (#20001).
        if lexical_package != owner {
            return Ok(());
        }
        self.apply_method_is_traits(
            owner,
            &method_name,
            &proto_params,
            &proto_param_defs,
            proto_body,
            false,
            false,
            super::trait_dynamics::RoutineTraitDynamics::new("", "proto"),
            return_type.as_deref(),
            trait_args,
            &proto_cell,
            0,
        )
    }

    /// Whether the running code belongs to a class or role body, whose package
    /// can hold attributes. A method's code does not: rakudo rejects a `has`
    /// an `EVAL` in a method declares.
    // Cost: O(f), f = routine frames, plus two registry probes.
    pub(crate) fn package_body_accepts_attributes(&self) -> bool {
        let package = self.current_package();
        !crate::qualified::is_global_name(&package)
            && !self.routine_stack.iter().any(|frame| frame.is_method)
            && (self.types.has_class(&package) || self.types.has_role(&package))
    }

    /// What the names of the variables that a block of a class body declares
    /// are bound to around it. The block leaves its own under them, where the
    /// class's variable of the name is read from when the body ends:
    /// `class C { my $z = 4; { my $z = 7; our sub h { $z } }; method m { $z } }`.
    // Cost: O(l), l = locals of the block's chunk; two env probes for each.
    fn bindings_hidden_by_block(
        &mut self,
        stmt: &Stmt,
        chunk: Option<&crate::opcode::CompiledDeclExpr>,
    ) -> Vec<(Symbol, Option<Value>)> {
        let (Stmt::Block(..), Some(chunk)) = (stmt, chunk) else {
            return Vec::new();
        };
        chunk
            .code
            .locals
            .iter()
            .filter(|name| {
                crate::env::is_plain_user_lexical(name.trim_start_matches(['@', '%']))
            })
            .filter_map(|name| {
                let sym = Symbol::intern(name);
                let mut binding = self.env.get_sym(sym)?.clone();
                // What the block assigns before its own declaration stays.
                if !name.starts_with(['@', '%']) && !binding.is_container_ref() {
                    binding = binding.into_container_ref();
                    self.env.insert_sym(sym, binding.clone());
                }
                // Its declared type goes with it.
                let type_key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym);
                let declared = self.env.get_sym(type_key).cloned();
                Some([(sym, Some(binding)), (type_key, declared)])
            })
            .flatten()
            .collect()
    }

    /// Any other class-body statement: validate anonymous-method attribute
    /// references, then execute the statement with the class visible in the
    /// registry.
    fn class_body_other_stmt(
        &mut self,
        cx: &mut ClassBodyCx<'_>,
        stmt: &Stmt,
        chunk: Option<&crate::opcode::CompiledDeclExpr>,
        is_compile_time_phaser: bool,
    ) -> Result<(), RuntimeError> {
        // An anonymous method (`method { $!x }`) parses as an
        // `AnonSubParams` expression statement (with an implicit
        // `self` param), NOT a `MethodDecl`, so it bypasses the
        // named-method validation above. Validate its body too so an
        // undeclared attribute inside it still raises
        // X::Attribute::Undeclared at composition time.
        if let Stmt::Expr(Expr::AnonSubParams { params, body, .. }) = stmt
            && params.first().map(String::as_str) == Some("self")
        {
            crate::runtime::registration_class_attr::validate_attr_declared_in_class(&cx.attr_ctx(), body)?;
        }
        // A BEGIN phaser or an EVAL can declare into the class (`BEGIN EVAL
        // q[has $.x]`), so the class so far is in the registry while it runs.
        if !cx.per_entry {
            self.types.registry_mut()
                .classes
                .insert(cx.name.to_string(), cx.class_def.clone().into());
            self.types.registry_mut()
                .sync_accessor_entries(Symbol::intern(cx.name));
        }
        // Mark this class as "being defined" so a `has`-attribute
        // declaration executed by a *compile-time* phaser
        // (`class Foo { BEGIN EVAL q[has $.x] }`) attaches to it
        // instead of throwing X::Attribute::NoPackage. Restored (not
        // cleared) to support nested class-in-BEGIN definitions.
        // Only BEGIN/CHECK phasers qualify: a *plain* runtime `EVAL
        // q[has $.x]` runs after the class is composed, so its
        // attribute must NOT take (roast S12-attributes/class.t
        // test 21 asserts `.x` then throws X::Method::NotFound).
        // `is_compile_time_phaser` is precomputed the same way
        // (`crate::opcode::is_compile_time_phaser_stmt`).
        let saved_defining = if is_compile_time_phaser {
            Some(self.types.defining_class.replace(cx.name.to_string()))
        } else {
            None
        };
        // `$*PACKAGE` is bound to the package currently being compiled for
        // the duration of a BEGIN/CHECK phaser (and any other genuinely
        // compile-time code, e.g. a custom `trait_mod` handler) inside a
        // class/role body (#8790). Outside such a phase it stays unbound,
        // matching rakudo (a bare class-body statement or a method body
        // sees it undefined too).
        let saved_package_var = if is_compile_time_phaser {
            Some(self.env.get("*PACKAGE").cloned())
        } else {
            None
        };
        if is_compile_time_phaser {
            self.env.insert(
                "*PACKAGE".to_string(),
                Value::package(Symbol::intern(cx.name)),
            );
        }
        let hidden = self.bindings_hidden_by_block(stmt, chunk);
        let result = self.run_class_body_chunk_or_raw(chunk, std::slice::from_ref(stmt));
        for (name, binding) in hidden {
            match binding {
                Some(binding) => {
                    self.env.insert_sym(name, binding);
                }
                None => {
                    self.env.remove(name.as_str());
                }
            }
        }
        if let Some(saved) = saved_package_var {
            match saved {
                Some(v) => self.env.insert("*PACKAGE".to_string(), v),
                None => self.env.remove("*PACKAGE"),
            };
        }
        if let Some(saved) = saved_defining {
            self.types.defining_class = saved;
        }
        result?;
        self.note_body_lexical_type(Symbol::intern(cx.name), stmt);
        for outer_name in cx.saved_env.keys() {
            let class_scoped_name = crate::qualified::qualified_text(cx.name, outer_name)
                .as_str()
                .to_string();
            if let Some(updated) = self.env.get(&class_scoped_name).cloned() {
                self.env.insert_sym(*outer_name, updated);
            }
        }
        if let Some(updated) = self.types.registry().classes.get(cx.name).cloned() {
            cx.class_def = updated.into_value();
        }
        Ok(())
    }
}
