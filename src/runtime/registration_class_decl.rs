//! `register_class_decl` — the AST registration walker for `class`
//! declarations. ADR-0019 D0 split the former single ~2,500-line function
//! into named phase functions with explicit inputs, so the D1–D9 slices can
//! replace one phase at a time:
//!
//! - rollback snapshot / redeclaration and stub checks / parent validation /
//!   shell publication: `registration_class_validate.rs`
//! - role composition (header `does`/`is` roles): `registration_class_compose.rs`
//!   and `registration_class_compose_body.rs` (deferred role bodies, role
//!   parents, punning)
//! - the body walk: `registration_class_body.rs` (driver and small arms),
//!   `registration_class_body_attr.rs` (`has`), `registration_class_body_method.rs`
//!   (+ `_forms.rs`) (`method`), `registration_class_body_does.rs` (`also does`)
//! - body exit, finalization, and custom-HOW install:
//!   `registration_class_body_exit.rs`
//!
//! This file keeps the orchestrating entry point and the shared
//! builtin-parent table.

use super::registration_class::language_revision_letter;
use super::registration_class_compose::{RoleCompositionCx, RoleCompositionOutcome};
use super::registration_class_deferred_parents::DeferredParentCx;
use super::registration_class_parents::ParentValidation;
use super::registration_class_validate::ClassRegSnapshot;
use super::*;
use crate::vm::vm_class_traits::AlsoTraits;

pub(crate) use crate::compile_shared::BUILTIN_PARENT_TYPES;

/// Core types a user class may name as an `is` parent, but which mutsu models
/// natively rather than as an entry in `registry.classes`. They answer to
/// [`Interpreter::is_builtin_type`], most of them resolve as a type object
/// through `::('Name')`, and every one of them was checked against rakudo with
/// `class Zz is <Name> { }` — which compiles for all of them. Without this
/// list, `class ValueClass::Attribute is Attribute { }` (the `ValueClass`
/// distribution, and `Functional::Queue` / `Functional::Stack` through it),
/// `class CX::Warn::Timezones::UnknownID is CX::Warn { }` (`Timezones::
/// ZoneInfo`) and `class MetamodelX::Protocol is Metamodel::SubsetHOW { }`
/// (`Protocol`) all died as X::Inheritance::UnknownParent.
///
/// Deliberately SEPARATE from [`BUILTIN_PARENT_TYPES`] rather than folded
/// into it: that table also decides whether a `does` target is composable
/// (`registration_class_validate.rs`) and whether a `but`-mixin may take the
/// class-declaration path instead of the wrapper one
/// (`types::role_mixin_class`, which admits `Attribute` there on its own).
/// Only the `is`-parent existence check consults this list, so neither of
/// those decisions moves.
pub(crate) const BUILTIN_INHERITABLE_TYPES: &[&str] = &[
    "Allomorph",
    "Attribute",
    "CallFrame",
    "CompUnit",
    "CompUnit::DependencySpecification",
    "CompUnit::Repository::FileSystem",
    "CompUnit::Repository::Installation",
    // A user distribution class subclasses these (CompUnit::Repository::Lib's
    // `class Distribution::Lib is Distribution::Path`, #21914).
    "Distribution::Hash",
    "Distribution::Path",
    "CX::Return",
    "CX::Warn",
    "ComplexStr",
    "Cursor",
    "Deprecation",
    "Duration",
    "Instant",
    "IntStr",
    "Label",
    "NFC",
    "NFD",
    "NFKC",
    "NFKD",
    "NumStr",
    "ObjAt",
    "RatStr",
    "Scalar",
    "StrDistance",
    "Submethod",
    "Uni",
    "ValueObjAt",
    // The rest of the metamodel HOW family. `Metamodel::ClassHOW`,
    // `::GrammarHOW` and `::ParametricRoleHOW` are in `BUILTIN_PARENT_TYPES`
    // above because a subclass of those three also needs the metamodel
    // dispatch frame (`Interpreter::is_metamodel_class_name`); the ones here
    // have no native metamethods to inherit yet, so naming one as a parent
    // yields an ordinary class — but that is still much closer to rakudo than
    // refusing the declaration outright.
    "Metamodel::ConcreteRoleHOW",
    "Metamodel::CurriedRoleHOW",
    "Metamodel::EnumHOW",
    "Metamodel::ModuleHOW",
    "Metamodel::PackageHOW",
    "Metamodel::ParametricRoleGroupHOW",
    "Metamodel::SubsetHOW",
];

impl Interpreter {
    pub(crate) fn register_class_decl(
        &mut self,
        name: &str,
        parents: &[String],
        modifiers: ClassDeclModifiers<'_>,
    ) -> Result<Vec<String>, RuntimeError> {
        self.caches.clear_private_zeroarg_method_cache();
        self.types.clear_class_site_stamp(name);
        self.publish_same_named_outer_package(name);
        // Mark this as a user-declared class so its collected attribute list is
        // authoritative for accessor resolution (undeclared `.name` -> NotFound).
        crate::runtime::cow_table_mut(&mut self.types.user_declared_classes)
            .insert(name.to_string());
        // Loading a child module can vivify this namespace before the class
        // is declared. The class uses its own HOW from here on, including for
        // the `$*PACKAGE.HOW` its method traits see while the body registers.
        if self.types.registry().package_kinds.get(name) == Some(&crate::ast::PackageKind::Package) {
            self.types.registry_mut().package_kinds.remove(name);
        }
        let ClassDeclModifiers {
            type_traits,
            is_grammar,
            class_is_rw,
            is_hidden,
            is_lexical,
            hidden_parents,
            does_parents,
            body_parents,
            language_version: class_language_version,
            is_stub: is_stub_body,
            trusts,
            own_attribute_names,
            attr_decls,
            attr_type_aliases,
            method_name_chunks,
            method_decls,
            declared_static_names,
            body_names,
            nested_decl_names,
            parent_pre_args,
            compiled_fns,
            body_plan,
            is_hoisted_shell,
            traits_ran_in_shell,
        } = modifiers;
        let class_lang_rev = language_revision_letter(class_language_version);
        // Normalize parent names: strip leading `::` (indirect name lookup syntax).
        // `is ::Foo` means the same as `is Foo` in Raku.
        let strip_colons = |s: &str| {
            crate::qualified::type_capture_name(s)
                .unwrap_or(s)
                .to_string()
        };
        // Resolve generic type captures in parent names so a class nested in a
        // parametric role body (`class A is Array[T] {}`, composed with `T = Int`)
        // inherits from the concrete `Array[Int]`. Outside a role composition no
        // captures are bound, so `resolved_type_capture_name` is a no-op.
        // A role's pun class (`R\0pun`) composes exactly that role, the
        // registry entry its `does R` names: never a same-named lexical role
        // the running scope binds (`my role R` in the block that first calls a
        // method on the outer `R`, #18233).
        let pun_source = crate::runtime::role_plain_pun::plain_role_pun_source(name);
        let resolve_header_parent = |p: &String| {
            let p = strip_colons(p);
            // So does a class that composes the core role it is named after.
            // A parent still spelled `Grammar` is the core class every grammar
            // inherits, not an imported role of that name: the header's own
            // lookup has already replaced a written name that means another.
            if pun_source == Some(p.as_str())
                || (p == "Grammar" && !does_parents.contains(&p))
                || self.is_self_named_builtin_role_parent(name, &p, does_parents)
            {
                p
            } else {
                self.resolved_type_capture_name(&p)
            }
        };
        let parents: Vec<String> = parents.iter().map(resolve_header_parent).collect();
        // `does_parents` tells composition from punning by name equality with
        // `parents`, so it is resolved the same way: `does WC` of an imported
        // `constant WC = K::WC` names `K::WC` in both lists, or the role is
        // taken for an `is WC` pun and its stubs demand the class's own
        // methods (#21442).
        let does_parents: Vec<String> = does_parents.iter().map(resolve_header_parent).collect();
        // `is C[T]` of a class `C` whose `^parameterize` mixes a role in
        // (NativeCall's `CArray[int32]`): the parent is the class that mixin
        // type object constructs, which carries the role's methods (#22932).
        let parents: Vec<String> = parents
            .into_iter()
            .map(|p| {
                if does_parents.contains(&p) {
                    return Ok(p);
                }
                Ok(self.meta_parameterized_parent_class(&p)?.unwrap_or(p))
            })
            .collect::<Result<_, RuntimeError>>()?;
        // A stub's `does` roles wait for the real declaration (#21790): a role
        // may itself still be a stub there, and the real `class C { }`, which
        // names no role, still does them. A role with pre-evaluated bracket
        // arguments keeps composing at the stub.
        let (parents, does_parents, parent_pre_args) =
            self.types.carry_stub_class_does(name, is_stub_body, parents, does_parents, parent_pre_args);
        let (parents, does_parents, parent_pre_args, handled_does) =
            self.split_handled_does(name, parents, does_parents, parent_pre_args);
        let parent_pre_args = parent_pre_args.as_ref();
        // A declared class (not an `augment`) that shadows a built-in type's
        // name and names no parent class is an ordinary class: it inherits
        // from `Any`, not from the built-in's own parent, which the catalog
        // fallback of `compute_class_mro` would otherwise supply for it
        // (`class Instant {}` is `Instant, Any, Mu`; ADR-11276 §9.153).
        let parents: Vec<String> = if crate::builtin_types::catalog::builtin_type_info(name)
            .is_some()
            && !parents.iter().any(|p| {
                let base = p.split_once('[').map(|(b, _)| b).unwrap_or(p);
                !self.types.registry().roles.contains_key(base)
            }) {
            parents.iter().cloned().chain(["Any".to_string()]).collect()
        } else {
            parents
        };
        let parents = parents.as_slice();
        // A class over `Failure` (a mixin type or `is Failure`) is a Failure.
        crate::value::failure_class::note_class_parents(name, parents);
        // Source order of every parent, header and `also is` alike, before the
        // deferred ones are split off below.
        let source_parents = parents;
        let does_parents = does_parents.as_slice();
        let hidden_parents: Vec<String> = hidden_parents.iter().map(|p| strip_colons(p)).collect();
        let hidden_parents = hidden_parents.as_slice();
        // Snapshot the previous registry state for this class so a redefinition
        // can be rolled back if the new body fails.
        let snapshot = ClassRegSnapshot::capture(self, name);
        // Clear `is Type` trait entries for this class (they'll be re-populated from the body).
        self.types.registry_mut()
            .class_attribute_is_types
            .retain(|(cn, _), _| cn != name);

        // If this is a stub registration but the class already exists and is
        // NOT a stub (i.e., it was already filled in by a hoisted real
        // declaration), skip the stub registration to avoid overwriting the
        // real class definition.
        if is_stub_body
            && self.types.registry().classes.contains_key(name)
            && !self.types.registry().class_stubs.contains(name)
        {
            return Ok(Vec::new());
        }
        if !is_stub_body {
            self.types.registry_mut().composed_classes.remove(name);
        }

        // `Metamodel::AttributeContainer`'s `rw` flag: `class C is rw` is
        // the `set_rw` trait, read back by `.^rw`. Recorded in the same
        // `type_metadata` slot `.^set_rw` writes; a redeclaration without
        // `is rw` clears it (a stub keeps whatever the real body set).
        if class_is_rw {
            self.types.type_metadata_mut(name.to_string())
                .insert("rw".to_string(), Value::TRUE);
        } else if !is_stub_body
            && self
                .types
                .type_metadata
                .get(name)
                .is_some_and(|m| m.contains_key("rw"))
        {
            crate::runtime::cow_table_mut(&mut self.types.type_metadata)
                .get_mut(name)
                .map(|m| std::sync::Arc::make_mut(m).remove("rw"));
        }

        // Track whether this registry entry came from a `my`-scoped
        // declaration (see `Registry::lexical_classes`'s doc comment) so a
        // later bare-name `has_class` query can tell a real package-scope
        // class apart from a lexical one that is only still present because
        // mutsu has no scope-exit cleanup for `registry().classes`.
        if is_lexical {
            self.types.registry_mut().lexical_classes.insert(name.to_string());
            if self.declared_in_method_of_its_package(name) {
                self.types.registry_mut().method_local_types.insert(name.to_string());
            }
        } else {
            self.types.registry_mut().lexical_classes.remove(name);
        }
        if crate::runtime::method_type_decls::methods_declare_types(method_decls) {
            self.types.registry_mut()
                .classes_with_method_type_decls
                .insert(name.to_string());
        }
        self.note_compound_declared_type(name);

        let ParentValidation {
            non_inheritance_parents,
            mut deferred_custom_traits,
            deferred_body_parents,
        } =
            self.validate_class_parents(name, parents, does_parents, hidden_parents, body_parents)?;
        deferred_custom_traits.extend(handled_does);
        deferred_custom_traits.extend(self.handled_body_does(name, body_plan));
        // A deferred `also is` parent takes no part in the header phase (issue
        // #8099): it is re-resolved after the body has run. Drop it -- together
        // with its position-aligned bracket-argument chunks, so the two stay in
        // lockstep the way the auto-`Grammar` filter at the VM call site keeps
        // them -- and hand the rest to the header phase unchanged.
        let (held_parents, held_pre_args);
        let (parents, parent_pre_args) = if deferred_body_parents.is_empty() {
            (parents, parent_pre_args)
        } else {
            let keep: Vec<bool> = parents
                .iter()
                .map(|p| !deferred_body_parents.contains(p))
                .collect();
            held_parents = parents
                .iter()
                .zip(&keep)
                .filter(|(_, k)| **k)
                .map(|(p, _)| p.clone())
                .collect::<Vec<String>>();
            // `parent_pre_args` is empty for registration paths with no
            // compiled plan; only filter it when it is actually aligned.
            held_pre_args = if parent_pre_args.len() == keep.len() {
                parent_pre_args
                    .iter()
                    .zip(&keep)
                    .filter(|(_, k)| **k)
                    .map(|(a, _)| *a)
                    .collect::<Vec<_>>()
            } else {
                parent_pre_args.to_vec()
            };
            (held_parents.as_slice(), held_pre_args.as_slice())
        };
        let mut class_def = self.types.begin_class_def(
            name,
            parents,
            &non_inheritance_parents,
            is_hidden,
            hidden_parents,
        );
        // `grammar G is marked`: every `is` name was a trait, so the grammar
        // takes the default parent the parser adds only when no `is` clause is
        // written (#21410). Not while an `also is` parent waits for the body
        // (it is the parent), and not for a top-level `grammar Grammar`, which
        // IS that default.
        if is_grammar
            && class_def.parents.is_empty()
            && deferred_body_parents.is_empty()
            && name != "Grammar"
        {
            class_def.parents.push("Grammar".to_string());
        }
        // ADR-0019 F4c-9b: composition writes methods straight to the
        // registry now (there is no `ClassDef::methods` buffer for
        // `publish_class_shell` to later rebuild the table from), so a
        // redeclaration must start this owner's method rows from a clean
        // slate right here, before composition runs -- otherwise a stale
        // row from the PREVIOUS declaration would survive alongside the
        // freshly composed one (`push_user_method` appends, it does not
        // replace). Only `user_candidates` are cleared (the `builtin`/
        // `accessor`/`proto` columns are untouched, matching every other
        // mutator's liveness semantics). If composition itself fails,
        // restore from `snapshot` so the attempt does not leave the
        // still-valid previous class (whose `ClassDef` in `registry.
        // classes` is untouched at this point either way) methodless.
        self.types.registry_mut()
            .clear_user_methods_for_owner(crate::symbol::Symbol::intern(name));
        // The metaobject a `use`d module's EXPORTHOW mapping supplies exists
        // before roles compose: a composed role's attribute trait reaches
        // `$*PACKAGE.HOW` and may mix a role into it (AttrX::Mooish). Installed
        // first so it takes over the roles a hoisted pre-pass mixed into the
        // default HOW; what is still a bare mixin after that is stale.
        self.install_class_exporthow(name, parents)?;
        if !traits_ran_in_shell {
            self.types.clear_stale_how_mixin(name);
        }
        // Compose roles listed in the parents (from "does Role" or "is Role" in class header)
        let RoleCompositionOutcome {
            mut composed_roles_list,
            mut direct_composed_roles,
            punned_roles,
            hidden_punned_role_bases,
            class_role_param_bindings,
            deferred_role_bodies,
        } = {
            let mut cx = RoleCompositionCx {
                name,
                class_lang_rev: &class_lang_rev,
                class_def: &mut class_def,
                out: RoleCompositionOutcome::default(),
                is_hoisted_shell,
                pending_attrs: attr_decls,
                class_body_names: body_names,
                defer_role_bodies: true,
                class_body_ran: false,
            };
            if let Err(err) =
                self.compose_class_parent_roles(&mut cx, parents, does_parents, parent_pre_args)
            {
                snapshot.restore(self, name);
                return Err(err);
            }
            cx.out
        };
        if class_role_param_bindings.is_empty() {
            self.types.registry_mut().class_role_param_bindings.remove(name);
        } else {
            self.types.registry_mut()
                .class_role_param_bindings
                .insert(name.to_string(), class_role_param_bindings);
        }
        self.types.install_role_puns(&punned_roles, &hidden_punned_role_bases);
        self.types.record_class_composed_roles(
            name,
            &mut class_def,
            &composed_roles_list,
            &direct_composed_roles,
        );
        // A parent deferred to `trait_mod:<is>` may still turn out to be a
        // genuine unknown parent, and the dispatch that decides that runs in
        // `exec_register_class_op`, AFTER this function has published the
        // class shell (the trait handler has to be able to see the type
        // object). Hand `snapshot` on so that site can undo the declaration;
        // see `Interpreter::deferred_trait_class_rollback`.
        if !deferred_custom_traits.is_empty() {
            self.types.deferred_trait_class_rollback = Some((name.to_string(), snapshot.clone()));
        }
        // `trusts ALIAS` where `constant ALIAS = Type` names the trusted class
        // through the body's own type alias: record the class it stands for.
        let aliases = super::registration_class_body::body_type_aliases(body_plan);
        let trusts: Vec<Symbol> = trusts
            .iter()
            .map(|t| {
                aliases
                    .iter()
                    .find(|(alias, _)| alias == t.as_str())
                    .map_or(*t, |(_, target)| Symbol::intern(target))
            })
            .collect();
        if self.types.publish_class_shell(
            name,
            &trusts,
            &class_def,
            hidden_parents,
            does_parents,
            is_stub_body,
        )? {
            if let Err(err) =
                self.run_deferred_role_bodies(
                &mut RoleCompositionCx {
                    name,
                    class_lang_rev: &class_lang_rev,
                    class_def: &mut class_def,
                    out: RoleCompositionOutcome::default(),
                    is_hoisted_shell,
                    pending_attrs: attr_decls,
                    class_body_names: body_names,
                    defer_role_bodies: false,
                    class_body_ran: false,
                },
                deferred_role_bodies,
            )
            {
                snapshot.restore(self, name);
                return Err(err);
            }
            return Ok(deferred_custom_traits);
        }
        // Keep the visible header prefix through the body. The registration
        // tables already hold the entire declaration for method dispatch.
        let mut also = AlsoTraits::none();
        if let Some(traits) = type_traits {
            let mut names = deferred_body_parents.clone();
            deferred_custom_traits
                .extend(crate::vm::vm_class_traits::take_header_repeats(&mut names, body_parents));
            let (mut header, header_parents, body) =
                traits.split(body_plan, body_parents, names);
            header.parents = &header_parents;
            also = body;
            let run = self.run_class_header(name, &header, &deferred_custom_traits, does_parents);
            let undo = self.types.deferred_trait_class_rollback.take();
            if let Err(err) = run {
                self.types.class_headers.pop();
                self.rollback_deferred_trait_class_decl(undo);
                return Err(err);
            }
            deferred_custom_traits.clear();
            if let Some(updated) = self.types.registry().classes.get(name).cloned() {
                class_def = updated.into_value();
            }
        }
        let walked = self.run_class_body(
            name,
            class_def,
            is_hidden,
            class_is_rw,
            &class_lang_rev,
            own_attribute_names,
            attr_decls,
            attr_type_aliases,
            method_name_chunks,
            method_decls,
            declared_static_names,
            body_names,
            nested_decl_names,
            compiled_fns,
            body_plan,
            is_hoisted_shell,
            super::registration_class_site::ClassBodyRun::Registers,
            traits_ran_in_shell,
            &mut also,
        );
        if type_traits.is_some() {
            self.types.class_headers.pop();
        }
        let mut class_def = match walked {
            Ok(class_def) => class_def,
            Err(err) => {
                if also.refused {
                    self.rollback_deferred_trait_class_decl(Some((name.to_string(), snapshot)));
                }
                return Err(err);
            }
        };
        // The names left are types the body may have made.
        let late_parents = if type_traits.is_some() {
            also.into_names()
        } else {
            deferred_body_parents.clone()
        };
        // `also is Parent` applies at its position in the BODY, so its parent
        // is resolved here -- after the body has had its chance to introduce
        // it, and still before `finalize_class_registration` computes the C3
        // MRO (issue #8099).
        let final_parents: Vec<String> = if deferred_body_parents.is_empty() {
            parents.to_vec()
        } else {
            let outcome = match self.apply_deferred_body_parents(
                name,
                &mut class_def,
                &late_parents,
                DeferredParentCx {
                    source_parents,
                    class_lang_rev: &class_lang_rev,
                    is_hoisted_shell,
                    composed_roles_list: &mut composed_roles_list,
                    direct_composed_roles: &mut direct_composed_roles,
                },
            ) {
                Ok(outcome) => outcome,
                Err(err) => {
                    snapshot.restore(self, name);
                    return Err(err);
                }
            };
            // A name the body never introduced is not this pass's to reject:
            // it falls through to the same custom `trait_mod:<is>` dispatch an
            // unknown HEADER parent takes, which raises
            // X::Inheritance::UnknownParent itself when no candidate claims
            // it. The shell is already published by now, so arm the rollback
            // the dispatch site needs here too.
            if !outcome.unclaimed.is_empty() {
                deferred_custom_traits.extend(outcome.unclaimed);
                self.types.deferred_trait_class_rollback =
                    Some((name.to_string(), snapshot.clone()));
            }
            let mut resolved: Vec<String> =
                parents.iter().cloned().chain(outcome.parents).collect();
            // `grammar G { also is marked }`: the name was a trait, so the
            // grammar takes the default parent, as in the header form above.
            if is_grammar && class_def.parents.is_empty() && name != "Grammar" {
                class_def.parents.push("Grammar".to_string());
                resolved.push("Grammar".to_string());
            }
            resolved
        };
        if let Err(err) = self.run_deferred_role_bodies(
                &mut RoleCompositionCx {
                    name,
                    class_lang_rev: &class_lang_rev,
                    class_def: &mut class_def,
                    out: RoleCompositionOutcome::default(),
                    is_hoisted_shell,
                    pending_attrs: attr_decls,
                    class_body_names: body_names,
                    defer_role_bodies: false,
                    class_body_ran: true,
                },
                deferred_role_bodies,
            ) {
            snapshot.restore(self, name);
            return Err(err);
        }
        self.finalize_class_registration(
            name,
            &final_parents,
            class_def,
            &snapshot,
            is_hoisted_shell.is_shell(),
        )?;
        self.types.registry_mut().order_composed_multis(name);
        // Construction-time attribute defaults and BUILD parameter defaults
        // execute after this declaration, often from another compunit. Keep
        // the declaring unit so those evaluations can still see this file's
        // private top-level routines.
        let declaring_unit = self.io.unit_of_declaring_file(self.current_source_file().as_deref());
        crate::runtime::cow_table_mut(&mut self.module.world.class_declaring_units.write_guard())
            .insert(name.to_string(), declaring_unit);
        if !deferred_body_parents.is_empty() && !self.types.registry().class_how_values.contains_key(name)
        {
            // An `also is Grammar` of the body makes the class a grammar only now.
            self.install_class_exporthow(name, &final_parents)?;
        }
        Ok(deferred_custom_traits)
    }
}

/// A class's header parents, its `does` roles, and the bracket arguments
/// aligned with the parents.
type CarriedParents<'a> = (
    Vec<String>,
    Vec<String>,
    std::borrow::Cow<'a, [Option<&'a [crate::opcode::DeclTraitArg]>]>,
);

impl crate::runtime::type_state::TypeState {
    /// Hold a class stub's `does` roles until the real declaration, and give
    /// them back to it (#21790). rakudo only adds a stub's roles to the type;
    /// they compose with the real body. The stub's `is` parents are given to
    /// the real declaration as well (#21975).
    // Cost: O(p * d), p = the parents, d = the `does` roles; no allocation
    // for a class that is not and has not been a stub with roles.
    fn carry_stub_class_does<'a>(
        &mut self,
        name: &str,
        is_stub_body: bool,
        parents: Vec<String>,
        does_parents: Vec<String>,
        parent_pre_args: &'a [Option<&'a [crate::opcode::DeclTraitArg]>],
    ) -> CarriedParents<'a> {
        use std::borrow::Cow;
        let aligned = parent_pre_args.len() == parents.len();
        if is_stub_body {
            // The stub's `is` parents stay on the stub and are given to the
            // real declaration too (#21975). One with bracket arguments is
            // left to the stub alone.
            let is_parents: Vec<String> = parents
                .iter()
                .enumerate()
                .filter(|(i, p)| {
                    !does_parents.contains(p) && !(aligned && parent_pre_args[*i].is_some())
                })
                .map(|(_, p)| p.clone())
                .collect();
            if !is_parents.is_empty() {
                self.registry_mut()
                    .stub_class_pending_is
                    .insert(name.to_string(), is_parents);
            }
            if does_parents.is_empty() {
                return (parents, does_parents, Cow::Borrowed(parent_pre_args));
            }
            let deferred = |i: usize, p: &String| {
                does_parents.contains(p) && !(aligned && parent_pre_args[i].is_some())
            };
            let held: Vec<String> = parents
                .iter()
                .enumerate()
                .filter(|(i, p)| deferred(*i, p))
                .map(|(_, p)| p.clone())
                .collect();
            if held.is_empty() {
                return (parents, does_parents, Cow::Borrowed(parent_pre_args));
            }
            let pre_args: Vec<_> = if aligned {
                parent_pre_args
                    .iter()
                    .zip(&parents)
                    .enumerate()
                    .filter(|(i, (_, p))| !deferred(*i, p))
                    .map(|(_, (a, _))| *a)
                    .collect()
            } else {
                parent_pre_args.to_vec()
            };
            let kept_parents: Vec<String> = parents
                .iter()
                .filter(|p| !held.contains(p))
                .cloned()
                .collect();
            let kept_does: Vec<String> = does_parents
                .iter()
                .filter(|p| !held.contains(p))
                .cloned()
                .collect();
            self.registry_mut()
                .stub_class_pending_does
                .insert(name.to_string(), held);
            return (kept_parents, kept_does, Cow::Owned(pre_args));
        }
        // Kept, not taken: a hoisted shell and the real body both register.
        let pending = self.registry().stub_class_pending_does.get(name).cloned();
        let pending_is = self.registry().stub_class_pending_is.get(name).cloned();
        if pending.is_none() && pending_is.is_none() {
            return (parents, does_parents, Cow::Borrowed(parent_pre_args));
        }
        let (mut parents, mut does_parents) = (parents, does_parents);
        let mut pre_args = parent_pre_args.to_vec();
        // rakudo's MRO puts the stub's parents before the real declaration's
        // own (`class D is P { ... }; class D is Q { }` is `D P Q`).
        // A stub parent the real declaration already inherits through one of
        // its own (a grammar stub's default `Grammar`) is not added again.
        let stub_parents: Vec<String> = pending_is
            .unwrap_or_default()
            .into_iter()
            .filter(|p| {
                let sym = Symbol::intern(p);
                !parents.contains(p)
                    && !parents
                        .iter()
                        .any(|own| self.class_mro(own).iter().skip(1).any(|a| *a == sym))
            })
            .collect();
        if !stub_parents.is_empty() {
            if aligned {
                pre_args.splice(0..0, std::iter::repeat_n(None, stub_parents.len()));
            }
            parents.splice(0..0, stub_parents);
        }
        for role in pending.unwrap_or_default() {
            if does_parents.contains(&role) {
                continue;
            }
            if !parents.contains(&role) {
                parents.push(role.clone());
                if aligned {
                    pre_args.push(None);
                }
            }
            does_parents.push(role);
        }
        (parents, does_parents, Cow::Owned(pre_args))
    }
}

impl Interpreter {
    /// Whether the lexical type `storage` is being declared by a method of
    /// the package its name is under: the innermost routine running is a
    /// method whose package is that package (#22996).
    // Cost: O(r), r = frames on the routine stack.
    fn declared_in_method_of_its_package(&self, storage: &str) -> bool {
        let spelled = crate::value::user_facing_type_name(storage);
        let Some(pkg) = crate::qualified::package_parent(crate::symbol::Symbol::intern(&spelled))
        else {
            return false;
        };
        self.routine_stack
            .iter()
            .rev()
            .find(|f| !f.is_block)
            .is_some_and(|f| f.is_method && f.package == pkg)
    }
}
