//! A signature's type names, resolved in the scope that declares the routine.
//!
//! Rakudo stores a parameter's type and a routine's `--> T` as *type objects*,
//! looked up where the routine is declared. mutsu stores the spelling and
//! resolves it later, wherever the type is asked for. That is the same thing
//! unless the spelling is a `constant` alias of a type, which is exactly how
//! upstream `NativeCall` exports its C types:
//!
//! ```raku
//! my constant size_t is export(:types, :DEFAULT) = NativeCall::Types::size_t;
//! ```
//!
//! `sub strlen(Str --> size_t) is native {*}` then has to report
//! `NativeCall::Types::size_t` (REPR `P6int`) from `&strlen.returns`, read
//! inside the `NativeCall` module, where the importer's `size_t` alias is not
//! in scope. Kept as the bare spelling, mutsu answered a different, unrelated
//! type object (`size_t`, REPR `P6opaque`), and upstream's
//! `check_routine_sanity` rejected it (#11555).
//!
//! So registration rewrites each spelling that names a type alias to the
//! aliased type's own name, once, while the declaring scope is live.

use crate::value::{FunctionDefHostExt};
use super::*;

const VALUE_CONSTRAINT_SUFFIX: &str = "\u{0}constraint";

impl Interpreter {
    /// Storage name for a value constraint captured by a closure. The class
    /// provides the display name, and the instance id distinguishes values.
    pub(crate) fn captured_value_constraint_key(class: crate::symbol::Symbol, id: u64) -> String {
        format!("{}{VALUE_CONSTRAINT_SUFFIX}{id}", class.as_str())
    }

    /// The constant value a parameter's type spelling names in the current
    /// (declaring) scope: `C[Int]` for `P` under `my constant P = C[Int]`,
    /// where `C.^parameterize` returns an instance. `None` for a spelling
    /// that names a type, or nothing.
    // Cost: O(1) expected, one known-type probe and one term lookup.
    pub(crate) fn param_value_constraint(&self, spelling: &str) -> Option<Value> {
        if crate::known_types::is_known_type_constraint(spelling) {
            return None;
        }
        let value = self
            .term_binding_sym(crate::symbol::Symbol::lookup(spelling)?)?
            .deref_container();
        matches!(value.view(), ValueView::Instance { .. }).then_some(value)
    }

    /// Record on a named routine's cell the constant values its parameter
    /// type spellings name in the declaring scope, for `.signature` asked
    /// from any scope (#21092). Run by the in-sequence registration: the
    /// hoist pass precedes the `constant`'s assignment.
    // Cost: O(p), p = `param_defs`, each as `param_value_constraint`.
    pub(crate) fn note_routine_value_constraints(&self, name: &str, param_defs: &[ParamDef]) {
        let key = crate::symbol::Symbol::intern(self.current_package_qualified(name));
        if let Some(def) = self.types.routines().functions.get(&key) {
            self.note_value_constraints_on(def.routine_cell(), param_defs, true);
        }
    }

    /// Record `param_defs`' value constraints, as this scope resolves them, on
    /// `cell`. A routine mentioned (`&name`) before its in-sequence
    /// registration ran only has its hoisted twin, so the mentioning scope
    /// fills the cell then, as it does the return type; `replace` is false
    /// there, so a value the declaring scope recorded is kept.
    // Cost: O(p), p = `param_defs`, each as `param_value_constraint`.
    pub(crate) fn note_value_constraints_on(
        &self,
        cell: &crate::value::RoutineCell,
        param_defs: &[ParamDef],
        replace: bool,
    ) {
        if !replace && cell.has_value_constraints() {
            return;
        }
        let constraints: Vec<(crate::symbol::Symbol, Value)> = param_defs
            .iter()
            .filter_map(|param| {
                let spelling = param.type_constraint.as_deref()?;
                let value = self.param_value_constraint(spelling)?;
                Some((crate::symbol::Symbol::intern(spelling), value))
            })
            .collect();
        if !constraints.is_empty() {
            cell.note_value_constraints(constraints);
        }
    }


    /// The type a signature spelling denotes in the current (declaring) scope,
    /// when the spelling is an alias of another type: `Some("M::T::size_t:D")`
    /// for `size_t:D` under `constant size_t = M::T::size_t`. `None` when the
    /// spelling already names its own type, or names no type.
    // Cost: O(a), a = alias-chain links followed (at most 16), each one or two
    // env probes.
    pub(crate) fn declared_type_alias_target(&self, spelling: &str) -> Option<String> {
        self.declared_type_alias_target_with(spelling, &[])
    }

    /// [`Self::declared_type_alias_target`], also taking the declaring frame's
    /// own `(alias, type)` pairs, which a pad term the env does not hold is
    /// read from (`Interpreter::frame_signature_type_aliases`).
    // Cost: as `declared_type_alias_target`, plus O(f) per spelling, f = `frame`.
    pub(crate) fn declared_type_alias_target_with(
        &self,
        spelling: &str,
        frame: &[(String, String)],
    ) -> Option<String> {
        self.declared_type_alias_target_inner(spelling, frame, false)
    }

    fn declared_type_alias_target_inner(
        &self,
        spelling: &str,
        frame: &[(String, String)],
        direct_subset: bool,
    ) -> Option<String> {
        // `K()` / `K(L)`: both types of a coercion are such spellings.
        if let Some((target, source)) = crate::type_smiley::split_coercion(spelling) {
            let new_target = self.declared_type_alias_target_inner(target, frame, direct_subset);
            let new_source = self.declared_type_alias_target_inner(source, frame, direct_subset);
            if new_target.is_none() && new_source.is_none() {
                return None;
            }
            return Some(format!(
                "{}({})",
                new_target.as_deref().unwrap_or(target),
                new_source.as_deref().unwrap_or(source)
            ));
        }
        let (base, smiley) = crate::runtime::types::strip_type_smiley(spelling);
        // `CArray[int32]` / `Pointer[void]`: the base and each type argument
        // are looked up where the routine is declared, like any other type.
        if let Some((head, args)) = Self::parse_parametric_type_name(base) {
            // The parser above splits on every comma, so an argument with a
            // nested comma comes back unbalanced: leave that spelling as written.
            if args
                .iter()
                .any(|a| a.matches('[').count() != a.matches(']').count())
            {
                return None;
            }
            // Keep lexical subset arguments as source names. The user
            // parameterization resolves them in the declaring scope and
            // reflection looks up its result by this constraint spelling.
            let new_head = self.declared_type_alias_target_inner(&head, frame, false);
            let new_args: Vec<Option<String>> = args
                .iter()
                .map(|a| self.declared_type_alias_target_inner(a, frame, false))
                .collect();
            if new_head.is_none() && new_args.iter().all(Option::is_none) {
                return None;
            }
            let args = args
                .iter()
                .zip(new_args)
                .map(|(old, new)| new.unwrap_or_else(|| old.clone()))
                .collect::<Vec<_>>()
                .join(",");
            let head = new_head.unwrap_or(head);
            return Some(format!("{head}[{args}]{}", smiley.unwrap_or("")));
        }
        let target = if let Some((_, target)) = frame.iter().find(|(alias, _)| alias == base) {
            target.clone()
        } else {
            // An alias is declared under a plain identifier, and a spelling
            // nobody interned cannot be bound to anything.
            // A core native type's own name (`num`, `str`, `int32`) is the
            // type itself, never an alias of its boxed counterpart: rewriting
            // `multi f(num $x)` to `Num` merged it with `multi f(Num $x)`.
            // NativeCall's C-width names (`size_t`) are imported aliases.
            if crate::native_types::is_core_native_type_name(base) {
                return None;
            }
            let sym = crate::symbol::Symbol::lookup(base)?;
            if crate::qualified::is_qualified(sym) {
                // `parser::type_qualify` names an imported constant in full.
                let held = self.exported_lexical_type(sym)?;
                let ValueView::Package(target) = held.view() else {
                    return None;
                };
                return Some(format!("{target}{}", smiley.unwrap_or("")));
            }
            // A binding the loading code imported is not in the declaring
            // scope: a module loaded by `require` inside a routine registers
            // its routines against the requiring code's env (#20534).
            if self.env_key_imported_by_loader(sym) {
                return None;
            }
            // `T` of an enclosing `::T $x` is another type in each call, while
            // the compiled body of the declared routine is shared by all of
            // them: it stays the spelling, resolved where a call binds it.
            if self.has_type_capture_binding(base) {
                return None;
            }
            self.resolve_type_alias_chain(base)?
        };
        // Preserve subset identity across signature reflection: a lexical
        // subset's predicate and HOW live under its declaration-site key.
        // Other lexical types still resolve by their source spelling.
        if (target.contains('\u{0}')
            && !(direct_subset && self.types.registry().subsets.contains_key(&target)))
            || !(self.has_type(&target)
                || self.types.native_decl(&target).is_some()
                || crate::runtime::utils::is_known_type_constraint(&target)
                // `constant OidArray = CArray[Oid]` names a parameterization
                // of a registered type.
                || Self::parse_parametric_type_name(&target)
                    .is_some_and(|(head, _)| self.has_type(&head)))
        {
            return None;
        }
        Some(match smiley {
            Some(smiley) => format!("{target}{smiley}"),
            None => target,
        })
    }

    /// `defs` with every alias spelling in a type position (the parameter's
    /// own type, a sub-signature's, a `&callback (...)` signature's and its
    /// `--> T`) replaced by the aliased type's name. `None` when nothing
    /// changes, which is the overwhelming case and allocates nothing.
    // Cost: O(p * a), p = parameters including nested signatures, a = as
    // `declared_type_alias_target`.
    pub(crate) fn canonical_signature_param_types(
        &self,
        defs: &[ParamDef],
    ) -> Option<Vec<ParamDef>> {
        self.canonical_signature_param_types_with(defs, &[])
    }

    /// [`Self::canonical_signature_param_types`] with the declaring frame's
    /// own aliases ([`Self::declared_type_alias_target_with`]).
    // Cost: as `canonical_signature_param_types`, plus O(f) per spelling.
    pub(crate) fn canonical_signature_param_types_with(
        &self,
        defs: &[ParamDef],
        frame: &[(String, String)],
    ) -> Option<Vec<ParamDef>> {
        self.canonical_signature_param_types_inner(defs, frame, false)
    }

    /// Closures are created in their declaring scope after its subset is
    /// bound. Keep that subset's identity in the reflected signature.
    /// Named routine registration can hoist a signature before the subset
    /// is bound, so it keeps the same spelling in both registration passes.
    // Cost: as `canonical_signature_param_types`.
    pub(crate) fn canonical_closure_param_types(&self, defs: &[ParamDef]) -> Option<Vec<ParamDef>> {
        self.canonical_signature_param_types_inner(defs, &[], true)
    }

    fn canonical_signature_param_types_inner(
        &self,
        defs: &[ParamDef],
        frame: &[(String, String)],
        direct_subset: bool,
    ) -> Option<Vec<ParamDef>> {
        let mut out: Option<Vec<ParamDef>> = None;
        for (i, pd) in defs.iter().enumerate() {
            let type_constraint = pd
                .type_constraint
                .as_deref()
                .and_then(|tc| self.declared_type_alias_target_inner(tc, frame, direct_subset))
                // An import does not replace a `my` type of the scope.
                .filter(|target| {
                    target.contains('\u{0}')
                        || !crate::param_code::ParamCode::names_lexical_type(&pd.code)
                });
            let sub_signature = pd
                .sub_signature
                .as_deref()
                .and_then(|sig| self.canonical_signature_param_types_inner(sig, frame, direct_subset));
            let code_signature = pd.code_signature.as_ref().and_then(|(sig, ret)| {
                let params = self.canonical_signature_param_types_inner(sig, frame, direct_subset);
                let ret_target = ret
                    .as_deref()
                    .and_then(|r| self.declared_type_alias_target_with(r, frame));
                (params.is_some() || ret_target.is_some()).then(|| {
                    (
                        params.unwrap_or_else(|| sig.clone()),
                        ret_target.or_else(|| ret.clone()),
                    )
                })
            });
            if type_constraint.is_none() && sub_signature.is_none() && code_signature.is_none() {
                if let Some(out) = out.as_mut() {
                    out.push(pd.clone());
                }
                continue;
            }
            let out = out.get_or_insert_with(|| defs[..i].to_vec());
            let mut pd = pd.clone();
            if let Some(tc) = type_constraint {
                pd.type_constraint = Some(tc);
            }
            if let Some(sig) = sub_signature {
                pd.sub_signature = Some(sig);
            }
            if let Some(cs) = code_signature {
                pd.code_signature = Some(cs);
            }
            out.push(pd);
        }
        out
    }
}

pub(crate) fn captured_value_constraint(env: &crate::env::Env, key: &str) -> Option<Value> {
    if !key.contains(VALUE_CONSTRAINT_SUFFIX) {
        return None;
    }
    env.get(key)
        .filter(|value| matches!(value.view(), ValueView::Instance { .. }))
        .cloned()
}
